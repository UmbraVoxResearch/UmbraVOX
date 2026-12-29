-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.Protocol.Handshake
    ( handshakeInitiator, handshakeInitiatorPinned, handshakeInitiatorTo, handshakeInitiatorChecked
    , PinMismatch(..)
    , handshakeProbe
    , handshakeResponderWith, handshakeResponderOpen
    , KnockPolicy(..), openKnockPolicy, KnockTarget(..), KnockKind(..), InboundPeer(..)
    , knockRefused, noReplyWithoutKnock, closedUnanswered, untrustedRefusal
    , NearbyGate(..), handshakeInitiatorNearby
    , genIdentity, genSignedPreKey, genPQPreKey
    , serializeBundle, deserializeBundle
    , bundleVersion
    , handshakeTranscriptHash, identityBindingMessage
    , hs3Keys, aeadSeal, aeadOpen, recvFrameLimited
    , bsSlice, putW32BE, getW32BE, getW32BESafe, fingerprint, timestamp
    -- * MitM protection: key confirmation (M23.1.1j)
    , keyConfirmMAC
    , verifyKeyConfirmation
    ) where

import qualified Data.ByteString as BS
import Data.Bits (shiftL, shiftR, (.&.))
import Data.Word (Word8, Word32)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Control.Exception (Exception (..), IOException, SomeException, fromException, throwIO, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.Maybe (isNothing)
import System.IO.Error (ioeGetErrorString, isUserError)
import UmbraVox.Chat.Session (ChatSession, initChatSession, initChatSessionBob)
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.MLKEM.Types (MLKEMEncapKey(..), MLKEMDecapKey(..), MLKEMCiphertext(..))
import qualified UmbraVox.Crypto.Generated.FFI.MLKEM768 as MLKEMFFI
import UmbraVox.Crypto.Random (freshRandomBytes, randomBytes)
import UmbraVox.Crypto.Signal.PQXDH
    (PQPreKeyBundle(..), PQXDHResult(..), pqKeySignedMessage, pqxdhInitiate, pqxdhRespond)
import UmbraVox.Identity.Pin (Fingerprint, fingerprintsEqual, identityFingerprint)
import UmbraVox.Crypto.ChaChaPoly (chachaPolyEncrypt, chachaPolyDecrypt)
import UmbraVox.Crypto.SecureBytes (toByteString)
import qualified UmbraVox.Crypto.Generated.FFI.HMAC as HMACFFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Crypto.Signal.X3DH
    (KeyPair(..), IdentityKey(..), generateIdentityKey, generateKeyPair,
     signPreKey)
import UmbraVox.Network.TransportClass (AnyTransport, anySend, anyRecv)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.Knock

-- Helpers -----------------------------------------------------------------
timestamp :: IO String
timestamp = formatTime defaultTimeLocale "%H:%M" <$> getCurrentTime

fingerprint :: BS.ByteString -> String
fingerprint bs = concatMap hex2 (BS.unpack (BS.take 8 bs)) where
    hex2 w = [hexC (w `shiftR` 4), hexC (w .&. 0x0f), ':']
    hexC n | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
           | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

bsSlice :: Int -> Int -> BS.ByteString -> BS.ByteString
bsSlice off len = BS.take len . BS.drop off

putW32BE :: Word32 -> BS.ByteString
putW32BE w = BS.pack
    [ fromIntegral (w `shiftR` 24 .&. 0xff), fromIntegral (w `shiftR` 16 .&. 0xff)
    , fromIntegral (w `shiftR`  8 .&. 0xff), fromIntegral (w             .&. 0xff) ]

getW32BE :: BS.ByteString -> Word32
getW32BE bs = (fromIntegral (BS.index bs 0) `shiftL` 24)
    + (fromIntegral (BS.index bs 1) `shiftL` 16)
    + (fromIntegral (BS.index bs 2) `shiftL` 8)
    + fromIntegral (BS.index bs 3)

getW32BESafe :: BS.ByteString -> Maybe Word32
getW32BESafe bs
    | BS.length bs < 4 = Nothing
    | otherwise = Just (getW32BE bs)

-- PQXDH key generation ----------------------------------------------------
genIdentity :: IO IdentityKey
genIdentity = do
    edSec <- randomBytes 32; xSec <- randomBytes 32
    generateIdentityKey edSec xSec

genSignedPreKey :: IdentityKey -> IO (KeyPair, BS.ByteString)
genSignedPreKey ik = do
    spkSec <- freshRandomBytes 32
    spk <- generateKeyPair spkSec
    sig <- signPreKey ik (kpPublic spk)
    pure (spk, sig)

-- | Generate an ML-KEM-768 prekey pair through the generated FFI seam
-- (@FFI.MLKEM768@), never the reference module directly.
--
-- The seam runs mlkem-native's portable C (decision T13; see the module's
-- foreign imports).  The Haskell "UmbraVox.Crypto.MLKEM" is an oracle only.
-- Routing every production call through the seam is what lets one module be
-- replaced later.
genPQPreKey :: IO (MLKEMEncapKey, MLKEMDecapKey)
genPQPreKey = do
    d <- freshRandomBytes 32; z <- freshRandomBytes 32; MLKEMFFI.mlkemKeyGen d z

-- Prekey bundle wire format -----------------------------------------------
-- Layout (byte offsets):
--   0       Version byte (0x01)                    (1 byte, M23.2.3)
--   1..32   IK_x25519 pub  (32 bytes)
--  33..64   IK_ed25519 pub (32 bytes)
--  65..96   SPK pub        (32 bytes)
--  97..160  SPK sig        (64 bytes)
-- 161..164  PQ encap key length (Word32 BE)
-- 165..164+pqLen  PQ encap key bytes
-- 165+pqLen..164+pqLen+64  PQ key Ed25519 sig (64 bytes, M10.2.1)
-- 229+pqLen  OPK flag+data

-- | Current bundle wire-format version (M23.2.3).
-- | Version 2 (2026-12-17): the key-confirmation transcript covers the
-- bundle ('handshakeTranscriptHash'); a version-1 peer is refused here
-- instead of failing later at key confirmation.
-- Version 3 (2026-12-18, P7): the prekey signatures carry domain
-- labels ('spkSignedMessage', 'pqKeySignedMessage'); a version 2 bundle is
-- refused.
-- Version 4 (2026-12-23, L22-10): chat payloads are padded
-- ('UmbraVox.Chat.Wire.encodeInnerPayload'); a peer without padding is
-- refused here.
-- Version 5: the session secret is split for the post-quantum ratchet and
-- every frame carries its field and epoch ('UmbraVox.Chat.Session'); a peer
-- without it is refused here.
-- Version 6: the key confirmation has a key of its own ('keyConfirmMAC'); a
-- version 5 bundle is refused here instead of failing there as a possible MitM.
bundleVersion :: Word8
bundleVersion = 0x06

-- TODO(M15.9): CRITICAL — Multiple toByteString calls in this module (serializeBundle,
-- initiateHandshake, acceptHandshake) create plain ByteString GC-heap copies of
-- secret key material (edSec, ekSecretBS, dhSecret, wrapKey, xSecretBS,
-- spkSecretBS) that are never explicitly zeroed.  Blast radius: heap/swap dump
-- during or after a handshake exposes Ed25519 signing key, ephemeral X25519
-- secret, DH output, derived wrap key, and long-term X25519 identity secret.
-- Fix: replace toByteString calls with withSecurePtr / withSecureKey scoped
-- brackets so the secret never leaves the mlock'd allocation.  Requires
-- refactoring X25519FFI.x25519 and Ed25519FFI.ed25519Sign to accept raw
-- Ptr Word8 inputs (or a withSecureKey variant).  Coordinate with M15.7 (X3DH)
-- and M15.8 (PQXDH) which have the same structural problem.

serializeBundle :: IdentityKey -> BS.ByteString -> BS.ByteString
                -> MLKEMEncapKey -> Maybe BS.ByteString -> IO BS.ByteString
serializeBundle ik spkPub spkSig (MLKEMEncapKey pqpk) mOpk = do
    edSec <- toByteString (ikEd25519Secret ik)
    !pqSig <- Ed25519FFI.ed25519Sign edSec (pqKeySignedMessage (ikEd25519Public ik) pqpk)
    pure $ BS.concat
        [ BS.singleton bundleVersion
        , ikX25519Public ik, ikEd25519Public ik, spkPub, spkSig
        , putW32BE (fromIntegral (BS.length pqpk)), pqpk
        , pqSig
        , maybe (BS.singleton 0x00) (\k -> BS.singleton 0x01 <> k) mOpk ]

deserializeBundle :: BS.ByteString -> Maybe PQPreKeyBundle
deserializeBundle bs
    | BS.length bs < 166 = Nothing          -- 1 (version) + 165 minimum payload
    | BS.index bs 0 /= bundleVersion = Nothing  -- reject unknown version (M23.2.3)
    | otherwise =
        let !body     = BS.drop 1 bs        -- strip version byte
            !pqLen    = fromIntegral (getW32BE (bsSlice 160 4 body)) :: Int
        -- Validate pqLen before any arithmetic to prevent integer overflow.
        -- Required total: 164 (fixed header) + pqLen (PQ key) + 64 (PQ sig) + 1 (OPK flag)
        in if pqLen < 0 || pqLen > BS.length body - 164
              || BS.length body < 164 + pqLen + 64 + 1
           then Nothing
           else let !pqSigOff = 164 + pqLen
                    !opkOff   = pqSigOff + 64
                    !rest     = BS.drop opkOff body
                    -- M23.2.4: validate OPK length before extraction
                    decOpk r | BS.null r         = Nothing
                             | BS.index r 0 == 1 = if BS.length r >= 33
                                                   then Just (BS.take 32 (BS.drop 1 r))
                                                   else Nothing  -- truncated OPK
                             | otherwise         = Nothing
                in Just PQPreKeyBundle
               { pqpkbIdentityKey     = bsSlice 0   32 body
               , pqpkbIdentityEd25519 = bsSlice 32  32 body
               , pqpkbSignedPreKey    = bsSlice 64  32 body
               , pqpkbSPKSignature    = bsSlice 96  64 body
               , pqpkbPQPreKey        = MLKEMEncapKey (bsSlice 164 pqLen body)
               , pqpkbPQKeySignature  = bsSlice pqSigOff 64 body
               , pqpkbOneTimePreKey   = decOpk rest }

-- Maximum receive sizes (guard against allocation-bomb attacks) -----------
maxBundleSize :: Int
maxBundleSize = 2048  -- ML-KEM bundle is ~1400 bytes

-- | The responder's reply: its ephemeral key, the encrypted bundle, a tag.
maxReplySize :: Int
maxReplySize = 32 + maxBundleSize + 16

-- | The initiator's encrypted identity and PQXDH message.
maxIdentityMessageSize :: Int
maxIdentityMessageSize = 2048

-- Handshake version 3 -------------------------------------------------------
--
-- Owner decisions 2026-12-17 (F1, P2, P7) and 2026-12-18 (knock key option
-- A); specification doc/recovery/HANDSHAKE-V3.md.
--
-- Finding (privacy review 2026-12-17, F1): the responder sent its prekey
-- bundle, with both identity keys, in the clear before any check, so
-- anyone who connected, and every relay, learned its fingerprint and IP.
-- Fix: the initiator speaks first with a knock only a contact can make;
-- without one the responder closes without a byte (every setting of the
-- app requires a knock since MVP-S08; no app setting accepts a stranger);
-- the bundle and the initiator's identity travel encrypted under the
-- ephemeral-ephemeral key.
-- Verified: knock suite; tui-handshake-edge (version 3 cases).

-- | What a responder requires of the first message.
data KnockPolicy = KnockPolicy
    { kpRequired    :: !Bool
      -- ^ no matching knock: close without sending anything
    , kpEntries     :: IO [KnockEntry]
      -- ^ the contacts, read when the first message has arrived
    , kpReplay      :: !ReplayCache
    , kpCardReplay  :: !ReplayCache
      -- ^ card knocks: whoever holds the card must not use up the room in
      -- 'kpReplay' that the contacts' knocks need
    , kpStartMinute :: !Word32
      -- ^ the minute this process started: no older knock is accepted
    , kpNearby      :: IO (Maybe NearbyGate)
      -- ^ 'Just' only while requests from nearby users are taken from this
      -- source
    , kpAnswer      :: KnockEntry -> IO Bool
      -- ^ whether a matched knock is answered at all; if not, the caller is
      -- treated exactly as one without a matching knock
    }

-- | What answering a nearby request needs: the announced ID, and a last
-- check (rate and room), run only for a fresh matching knock.
data NearbyGate = NearbyGate
    { ngIdent :: !ByteString
    , ngAdmit :: IO Bool
    , ngReplay :: ReplayCache
      -- ^ remembered apart from contacts' and card knocks
    , ngGave :: IO ()
      -- ^ our identity was sent to this nearby device
    }

-- | No knock required: tests and development only (no setting of the app
-- uses it; a stranger is refused in every setting).
openKnockPolicy :: IO KnockPolicy
openKnockPolicy = do
    rc <- newReplayCache
    cards <- newReplayCache
    pure KnockPolicy { kpRequired = False, kpEntries = pure [], kpReplay = rc, kpCardReplay = cards
                     , kpStartMinute = 0
                     , kpNearby = pure Nothing, kpAnswer = \_ -> pure True }

-- | A contact to knock at: the pin and the knock key inputs.
data KnockTarget = KnockTarget
    { ktFingerprint :: !Fingerprint
    , ktX25519      :: !ByteString
      -- ^ the contact's X25519 identity key
    , ktSalt        :: !ByteString
      -- ^ the capability the contact issued to us, or empty
    , ktCardToken   :: !ByteString
      -- ^ a contact card's token: knock with the card knock key instead
      -- of the pair key (CONTACT-CARD.md); empty for a contact
    }

-- | How the initiator of an inbound handshake got in.
data KnockKind
    = KnockedAsContact   -- ^ a contact's knock (its identity checked)
    | KnockedWithCard    -- ^ the knock of our current contact card
    | KnockedNearby      -- ^ the knock of our announced nearby ID
    | NoKnock            -- ^ none (an open test responder only)
    deriving stock (Eq, Show)

-- | The initiator of an inbound handshake, as the responder learns it
-- before the PQXDH computation: its identity keys (bound by the P2
-- certificate) and how it knocked.
data InboundPeer = InboundPeer
    { ipX25519  :: !ByteString
    , ipEd25519 :: !ByteString
    , ipKnock   :: !KnockKind
    , ipCard    :: !(Maybe CardName)
      -- ^ the card of a card knock
    } deriving stock (Eq, Show)

-- | Unpinned initiator (a typed address): a random knock.
handshakeInitiator :: AnyTransport -> IdentityKey -> IO ChatSession
handshakeInitiator t aliceIK = initiatorV3 t aliceIK Nothing Nothing

-- | Initiator bound to an expected responder identity, without a knock key
-- (a random knock): the responder's fingerprint must match before the
-- initiator sends its identity.
handshakeInitiatorPinned :: AnyTransport -> IdentityKey -> Maybe Fingerprint -> IO ChatSession
handshakeInitiatorPinned t aliceIK mPinned = initiatorV3 t aliceIK mPinned Nothing

-- | Initiator to a contact: pinned, with the knock.
handshakeInitiatorTo :: AnyTransport -> IdentityKey -> KnockTarget -> IO ChatSession
handshakeInitiatorTo t aliceIK target = initiatorV3 t aliceIK (Just (ktFingerprint target)) (Just target)

-- | Initiator to an address that no single contact pins (random knock):
-- @accept@ decides on the identity the responder's reply claims, before
-- anything about us is sent ('PinMismatch' when it says no).  Also returns
-- the responder's identity keys (Ed25519, X25519), authenticated by the
-- handshake (the prekey signature and key confirmation), for trust on
-- first use (CONTACT-CARD.md W3).
handshakeInitiatorChecked :: AnyTransport -> IdentityKey -> (Fingerprint -> IO Bool)
                          -> IO (ChatSession, (ByteString, ByteString))
handshakeInitiatorChecked t aliceIK accept = initiatorV3Keys t aliceIK (Just accept) Nothing Nothing

-- | 'handshakeInitiatorChecked' to a nearby user: the knock of the ID they
-- announced.
handshakeInitiatorNearby :: AnyTransport -> IdentityKey -> ByteString -> (Fingerprint -> IO Bool)
                         -> IO (ChatSession, (ByteString, ByteString))
handshakeInitiatorNearby t aliceIK ident accept = initiatorV3Keys t aliceIK (Just accept) Nothing (Just ident)

-- | The responder's reply claims an identity the dial does not accept; the
-- fingerprint it claimed, when its keys are well formed.  It is a claim:
-- nothing of the reply proves the responder holds those keys.
newtype PinMismatch = PinMismatch (Maybe Fingerprint)

instance Show PinMismatch where
    show _ = "PQXDH: responder identity does not match the pinned contact"

instance Exception PinMismatch where
    displayException = show

-- | Whether a claimed identity is the pinned one.
pinnedTo :: Fingerprint -> Fingerprint -> IO Bool
pinnedTo expected = pure . fingerprintsEqual expected

initiatorV3 :: AnyTransport -> IdentityKey -> Maybe Fingerprint -> Maybe KnockTarget -> IO ChatSession
initiatorV3 t ik mPin mTarget = fst <$> initiatorV3Keys t ik (pinnedTo <$> mPin) mTarget Nothing

initiatorV3Keys :: AnyTransport -> IdentityKey -> Maybe (Fingerprint -> IO Bool) -> Maybe KnockTarget
                -> Maybe ByteString -> IO (ChatSession, (ByteString, ByteString))
initiatorV3Keys t ik mPin mTarget mNearby = do
    (eSec, msg1) <- firstMessage ik mTarget mNearby
    anySend t (encodeMessage msg1)
    -- A connection closed without a reply is what a peer does to a knock
    -- it does not know: say so when we sent none.
    msg2 <- recvFrameOr t maxReplySize "the responder's reply"
        (if isNothing mTarget && isNothing mNearby then noReplyWithoutKnock else noReplyToKnock)
    (opened, result) <- openReply ik eSec msg1 msg2 mPin
    let MLKEMCiphertext ctBS = pqxdhPQCiphertext result
    cert <- identityCert ik
    let !payload3 = BS.concat
            [ ikX25519Public ik, ikEd25519Public ik, cert, pqxdhEphemeralKey result
            , putW32BE (fromIntegral (BS.length ctBS)), ctBS ]
    anySend t (encodeMessage (aeadSeal (orK3 opened) (orH2 opened) payload3))
    -- M27.6.7: key confirmation over the whole transcript.
    !transcriptHash <- handshakeTranscriptHash msg1 (orMsg2 opened) payload3
    !ourMAC <- keyConfirmMAC (pqxdhSharedSecret result) "initiator" transcriptHash
    anySend t . encodeMessage $ ourMAC
    peerMAC <- recvResponderMAC t
    ok1 <- verifyKeyConfirmation (pqxdhSharedSecret result) "responder" transcriptHash peerMAC
    unless ok1 $ fail "PQXDH: key confirmation failed (possible MitM detected)"
    -- A fresh key: its public half stands unencrypted in the header of the
    -- first chat frames.  Until 2026-12-28 this was the identity key, which
    -- told everybody on the path who had started the chat.
    firstRatchetSecret <- freshRandomBytes 32
    mSession <- initChatSession (pqxdhSharedSecret result) transcriptHash firstRatchetSecret
        (pqpkbSignedPreKey (orBundle opened))
    session <- orFail "PQXDH: ratchet init DH returned all-zero (low-order point rejected)" mSession
    pure (session, (pqpkbIdentityEd25519 (orBundle opened), pqpkbIdentityKey (orBundle opened)))

-- | Whether a listener at this address is the identity @target@ pins
-- (WF-08, a learned address, CONTACT-CARD.md section 3): the handshake of
-- @ik@ through the responder's key confirmation, then 'Right'.  The
-- confirmation is what authenticates the responder (its identity, signed
-- prekey and PQ decap keys all enter the shared secret; the reply alone
-- could be a replayed bundle), so a server at a wrong address, or a peer
-- that answers for another identity, gives 'Left'.  No session is kept:
-- the caller closes the connection.  The responder sees a handshake of
-- @ik@ that ends after its confirmation; a listener recognising its own
-- identity in it registers nothing ("UmbraVox.Network.Listener.inboundDecision").
handshakeProbe :: AnyTransport -> IdentityKey -> KnockTarget -> IO (Either String ())
handshakeProbe t ik target = do
    r <- try body
    pure $ case r of
        Left e -> Left (probeError e)
        Right () -> Right ()
  where
    body = do
        (eSec, msg1) <- firstMessage ik (Just target) Nothing
        anySend t (encodeMessage msg1)
        msg2 <- recvFrameOr t maxReplySize "the responder's reply"
            "handshake: connection closed before the responder's reply"
        (opened, result) <- openReply ik eSec msg1 msg2 (Just (pinnedTo (ktFingerprint target)))
        let MLKEMCiphertext ctBS = pqxdhPQCiphertext result
        cert <- identityCert ik
        let !payload3 = BS.concat
                [ ikX25519Public ik, ikEd25519Public ik, cert, pqxdhEphemeralKey result
                , putW32BE (fromIntegral (BS.length ctBS)), ctBS ]
        anySend t (encodeMessage (aeadSeal (orK3 opened) (orH2 opened) payload3))
        !transcriptHash <- handshakeTranscriptHash msg1 (orMsg2 opened) payload3
        !ourMAC <- keyConfirmMAC (pqxdhSharedSecret result) "initiator" transcriptHash
        anySend t . encodeMessage $ ourMAC
        peerMAC <- recvResponderMAC t
        ok <- verifyKeyConfirmation (pqxdhSharedSecret result) "responder" transcriptHash peerMAC
        unless ok $ fail "PQXDH: key confirmation failed (possible MitM detected)"
    probeError e = case fromException e of
        Just ioErr | isUserError ioErr -> ioeGetErrorString ioErr
        _ -> displayException e

-- | The first message of a handshake, and the secret of the ephemeral key
-- it names: the knock of @mTarget@ under that key (a random one without a
-- target), or the nearby knock of @mNearby@.
firstMessage :: IdentityKey -> Maybe KnockTarget -> Maybe ByteString -> IO (ByteString, ByteString)
firstMessage ik mTarget mNearby = do
    eSec <- freshRandomBytes 32
    ePub <- orFail "handshake: ephemeral key generation failed"
                =<< X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
    minute <- currentMinute
    knock <- case mTarget of
        Nothing -> maybe (pure Nothing) (\ident -> nearbyKnock ident minute ePub) mNearby
                       >>= maybe (randomBytes 32) pure
        Just tg -> do
            xSec <- toByteString (ikX25519Secret ik)
            mK <- if BS.null (ktCardToken tg)
                then pairKnockKey xSec (ikX25519Public ik) (ktX25519 tg) (ktSalt tg)
                else cardKnockKey (ktCardToken tg) (ktX25519 tg)
            let xI = if BS.null (ktCardToken tg) then ikX25519Public ik else BS.empty
            maybe (randomBytes 32) (\k -> knockMac k xI (ktX25519 tg) minute ePub) mK
    pure (eSec, encodeKnockMsg (KnockMsg minute ePub knock))

-- | The responder's reply, once opened: its bundle, the key of the third
-- message and @h2@ (what that message is encrypted under), and the reply
-- itself (in the transcript).
data OpenedReply = OpenedReply
    { orBundle :: !PQPreKeyBundle
    , orK3     :: !ByteString
    , orH2     :: !ByteString
    , orMsg2   :: !ByteString
    }

-- | Open the responder's reply to @msg1@: the bundle must decrypt, be well
-- formed, carry the pinned identity (when one is given; a pinned initiator
-- sends nothing about itself to a wrong responder) and a signed prekey
-- signed by that identity; then the PQXDH up to the ciphertext.  Fails
-- otherwise.
openReply :: IdentityKey -> ByteString -> ByteString -> ByteString -> Maybe (Fingerprint -> IO Bool)
          -> IO (OpenedReply, PQXDHResult)
openReply ik eSec msg1 msg2 mPin = do
    when (BS.length msg2 < 32 + 16) $ fail "handshake: the responder's reply is too short"
    let (eR, encBundle) = BS.splitAt 32 msg2
    ee <- orFail "handshake: ephemeral DH returned all-zero" =<< X25519FFI.x25519 eSec eR
    (h1, k2, k3) <- hs3Keys msg1 ee
    bundleBS <- orFail "handshake: the responder's reply does not decrypt" (aeadOpen k2 h1 encBundle)
    unless (BS.take 1 bundleBS == BS.singleton bundleVersion) $
        fail "handshake: the other side runs another version of UmbraVOX; both need the same version"
    bundle <- orFail "PQXDH: malformed prekey bundle" (deserializeBundle bundleBS)
    case mPin of
        Nothing -> pure ()
        Just accept -> do
            mfp <- identityFingerprint (pqpkbIdentityEd25519 bundle) (pqpkbIdentityKey bundle)
            ok <- maybe (pure False) accept mfp
            unless ok (throwIO (PinMismatch mfp))
    ekRand <- freshRandomBytes 32; mlkemRand <- freshRandomBytes 32
    result <- orFail "PQXDH: SPK signature verification failed" =<< pqxdhInitiate ik bundle ekRand mlkemRand
    h2 <- SHA256FFI.sha256 (h1 <> msg2)
    pure (OpenedReply { orBundle = bundle, orK3 = k3, orH2 = h2, orMsg2 = msg2 }, result)

-- | Responder that requires no knock (tests and development only; the app
-- never runs it: every setting requires a knock).
handshakeResponderOpen :: AnyTransport -> IdentityKey -> (ByteString -> IO Bool) -> IO ChatSession
handshakeResponderOpen t bobIK trustCheck = do
    policy <- openKnockPolicy
    handshakeResponderWith t bobIK policy (trustCheck . ipX25519)

-- | Shown when an initiator without a knock key gets no reply: a peer
-- answers only its contacts' knocks (and, with requests set to card, its
-- card holders').
noReplyWithoutKnock :: String
noReplyWithoutKnock =
    "handshake: no reply (the peer answers only its contacts: connect to a contact by fingerprint)"

-- | A knock that got no reply.
noReplyToKnock :: String
noReplyToKnock = "handshake: connection closed before the responder's reply"

-- | Whether a dial failed because its knock got no reply.
closedUnanswered :: SomeException -> Bool
closedUnanswered e = case fromException e of
    Just ioErr -> isUserError ioErr && ioeGetErrorString ioErr == noReplyToKnock
    Nothing -> False

-- | Shown when a first message carries no knock of a contact.
knockRefused :: String
knockRefused = "handshake: no knock of a contact (closed without a reply)"

-- | The responder's refusal of an identity its own policy does not take.
untrustedRefusal :: String
untrustedRefusal = "Connection rejected: peer not trusted"

-- | The matched knock, unless it is a replay or the policy does not answer it.
answeredKnock :: KnockPolicy -> Word32 -> KnockMsg -> KnockEntry -> IO (Maybe KnockEntry)
answeredKnock policy now km e = do
    let cache = if isCardEntry e then kpCardReplay policy else kpReplay policy
        bucket = maybe BS.empty (\(CardName name) -> name) (entryCard e)
    fresh <- replayFreshFor cache bucket now (kmMinute km) (kmEphemeral km)
    answered <- if fresh then kpAnswer policy e else pure False
    pure (if answered then Just e else Nothing)

-- | Responder.  Without a matching knock under a policy that requires one,
-- it fails before sending anything (the caller closes the connection) and
-- before any expensive step.
handshakeResponderWith :: AnyTransport -> IdentityKey -> KnockPolicy -> (InboundPeer -> IO Bool) -> IO ChatSession
handshakeResponderWith t bobIK policy trustCheck = do
    msg1 <- recvFrameLimited t knockMsgLen "the first message"
    km <- orFail "handshake: malformed first message" (parseKnockMsg msg1)
    now <- currentMinute
    matched <- if not (minuteAcceptable (kpStartMinute policy) now (kmMinute km))
        then pure Nothing
        else do
            entries <- kpEntries policy
            hit <- scanKnock entries (ikX25519Public bobIK) km
            case hit of
                Nothing -> pure Nothing
                Just e -> answeredKnock policy now km e
    nearby <- if isNothing matched && minuteAcceptable (kpStartMinute policy) now (kmMinute km)
        then nearbyMatch policy now km
        else pure False
    when (kpRequired policy && isNothing matched && not nearby) $ fail knockRefused
    eSec <- freshRandomBytes 32
    ePub <- orFail "handshake: ephemeral key generation failed"
                =<< X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
    ee <- orFail "handshake: ephemeral DH returned all-zero" =<< X25519FFI.x25519 eSec (kmEphemeral km)
    (h1, k2, k3) <- hs3Keys msg1 ee
    (spk, spkSig) <- genSignedPreKey bobIK
    (pqEK, pqDK) <- genPQPreKey
    bundleBS <- serializeBundle bobIK (kpPublic spk) spkSig pqEK Nothing
    let !msg2 = ePub <> aeadSeal k2 h1 bundleBS
    anySend t (encodeMessage msg2)
    when nearby $ kpNearby policy >>= mapM_ ngGave
    h2 <- SHA256FFI.sha256 (h1 <> msg2)
    enc3 <- recvFrameLimited t maxIdentityMessageSize "the initiator's identity"
    payload3 <- orFail "handshake: the initiator's message does not decrypt" (aeadOpen k3 h2 enc3)
    (xI, edI, certI, ekI, pqCt) <- orFail "handshake: malformed initiator message" (parseIdentityMessage payload3)
    -- P2: the initiator's two identity keys belong together.
    certOk <- Ed25519FFI.ed25519Verify edI (identityBindingMessage edI xI) certI
    unless certOk $ fail "handshake: the initiator's identity certificate does not verify"
    -- The contact whose knock it was must be the identity that follows; a
    -- card knock names no identity.
    case matched of
        Just e | not (isCardEntry e)
               , not (constantEq xI (keX25519 e) && constantEq edI (keEd25519 e)) ->
            fail "handshake: the identity differs from the contact that knocked"
        _ -> pure ()
    trusted <- trustCheck (InboundPeer xI edI (if nearby then KnockedNearby else knockKindOf matched)
        (matched >>= entryCard))
    unless trusted $ fail untrustedRefusal
    spkSecretBS <- toByteString (kpSecret spk)
    shared <- orFail "PQXDH: DH returned all-zero (low-order point rejected)"
        =<< pqxdhRespond bobIK spkSecretBS Nothing pqDK xI ekI pqCt
    !transcriptHash <- handshakeTranscriptHash msg1 msg2 payload3
    peerMACMsg <- anyRecv t 36  -- 4-byte length + 32-byte MAC
    ok2 <- verifyKeyConfirmation shared "initiator" transcriptHash (BS.drop 4 peerMACMsg)
    unless ok2 $ fail "PQXDH: key confirmation failed (possible MitM detected)"
    !ourMAC <- keyConfirmMAC shared "responder" transcriptHash
    anySend t . encodeMessage $ ourMAC
    initChatSessionBob shared transcriptHash spkSecretBS

-- | Whether the first message is a nearby request we answer: the gate is
-- open, the knock is the announced ID's, it was not seen before, and the
-- rate and room checks pass.
nearbyMatch :: KnockPolicy -> Word32 -> KnockMsg -> IO Bool
nearbyMatch policy now km = kpNearby policy >>= maybe (pure False) check
  where
    check gate = do
        expected <- nearbyKnock (ngIdent gate) (kmMinute km) (kmEphemeral km)
        if not (maybe False (constantEq (kmKnock km)) expected) then pure False else do
            -- Rate and room first: only an admitted knock is remembered.
            admitted <- ngAdmit gate
            if admitted then replayFresh (ngReplay gate) now (kmMinute km) (kmEphemeral km)
            else pure False

knockKindOf :: Maybe KnockEntry -> KnockKind
knockKindOf Nothing = NoKnock
knockKindOf (Just e) = if isCardEntry e then KnockedWithCard else KnockedAsContact

-- | @X_I(32) || Ed_I(32) || cert(64) || EK(32) || ctLen(4) || ct@, exact.
parseIdentityMessage :: ByteString -> Maybe (ByteString, ByteString, ByteString, ByteString, MLKEMCiphertext)
parseIdentityMessage p
    | BS.length p < 164 = Nothing
    | otherwise = do
        ctLen <- fromIntegral <$> getW32BESafe (bsSlice 160 4 p)
        if BS.length p /= 164 + ctLen then Nothing
        else Just (bsSlice 0 32 p, bsSlice 32 32 p, bsSlice 64 64 p, bsSlice 128 32 p
                  , MLKEMCiphertext (BS.drop 164 p))

-- | P2 (owner decision 2026-12-17): the message the identity binding
-- certificate signs, @"UmbraVOX-identity-binding-v1" || Ed || X@.
identityBindingMessage :: ByteString -> ByteString -> ByteString
identityBindingMessage ed x = label "UmbraVOX-identity-binding-v1" <> ed <> x

-- | Our certificate binding our X25519 identity key to our Ed25519 key.
identityCert :: IdentityKey -> IO ByteString
identityCert ik = do
    edSec <- toByteString (ikEd25519Secret ik)
    Ed25519FFI.ed25519Sign edSec (identityBindingMessage (ikEd25519Public ik) (ikX25519Public ik))

-- | @h1 = SHA-256(label || msg1)@ and the two message keys from the
-- ephemeral-ephemeral DH: @k2 || k3 = HKDF-SHA256(h1, ee, label, 64)@.
hs3Keys :: ByteString -> ByteString -> IO (ByteString, ByteString, ByteString)
hs3Keys msg1 ee = do
    h1 <- SHA256FFI.sha256 (label "UmbraVOX-handshake-v3" <> msg1)
    ks <- HKDFFFI.hkdfSHA256 h1 ee (label "UmbraVOX-hs3-keys") 64
    pure (h1, BS.take 32 ks, BS.drop 32 ks)

-- | ChaCha20-Poly1305 under a key used for one message (nonce zero).
aeadSeal :: ByteString -> ByteString -> ByteString -> ByteString
aeadSeal k aad pt = let (c, tag) = chachaPolyEncrypt k (BS.replicate 12 0) aad pt in c <> tag

aeadOpen :: ByteString -> ByteString -> ByteString -> Maybe ByteString
aeadOpen k aad ct
    | BS.length ct < 16 = Nothing
    | otherwise = let n = BS.length ct - 16
                  in chachaPolyDecrypt k (BS.replicate 12 0) aad (BS.take n ct) (BS.drop n ct)

-- | The key-confirmation transcript hash (version 3):
-- @SHA-256(domain || msg1 || len(msg2) || msg2 || msg3 plaintext)@.
--
-- Finding (expert review 2026-12-17, P1): nothing bound the responder's
-- Ed25519 key; the transcript now covers every message as it crossed the
-- wire (the bundle inside msg2), so a changed message on either leg fails
-- the key confirmation on both sides.
handshakeTranscriptHash :: ByteString -> ByteString -> ByteString -> IO ByteString
handshakeTranscriptHash msg1 msg2 payload3 =
    SHA256FFI.sha256 $ BS.concat
        [ label "UmbraVOX-handshake-transcript-v3", msg1
        , putW32BE (fromIntegral (BS.length msg2)), msg2, payload3 ]

-- | One length-prefixed frame of at most @limit@ bytes, exactly.
recvFrameLimited :: AnyTransport -> Int -> String -> IO ByteString
recvFrameLimited t limit what = recvFrameOr t limit what ("handshake: connection closed before " ++ what)

-- | The MAC of the responder's confirmation frame (4-byte length, 32-byte
-- MAC).  A connection that ends before the whole frame is what a responder
-- that refuses does: said as that, not as a wrong MAC.
recvResponderMAC :: AnyTransport -> IO ByteString
recvResponderMAC t = do
    r <- try (anyRecv t 36) :: IO (Either IOException ByteString)
    case r of
        Right frame | BS.length frame == 36 -> pure (BS.drop 4 frame)
        _ -> fail "the other side closed the connection before confirming (it may already have your request)"

-- | 'recvFrameLimited' failing with @closed@ when the connection ends (or
-- fails) before the length prefix.
recvFrameOr :: AnyTransport -> Int -> String -> String -> IO ByteString
recvFrameOr t limit what closed = do
    rLen <- try (anyRecv t 4)
    case either (\(_ :: SomeException) -> Nothing) getW32BESafe rLen of
        Nothing -> fail closed
        Just len -> do
            let !n = fromIntegral len :: Int
            if n > limit
                then fail ("handshake: " ++ what ++ " exceeds " ++ show limit ++ " bytes")
                else do
                    payload <- anyRecv t n
                    if BS.length payload /= n
                        then fail ("handshake: " ++ what ++ " is truncated")
                        else pure payload

orFail :: String -> Maybe a -> IO a
orFail msg = maybe (fail msg) pure

label :: String -> ByteString
label = BS.pack . map (fromIntegral . fromEnum)

------------------------------------------------------------------------
-- MitM protection: key confirmation MAC (M23.1.1j)
------------------------------------------------------------------------

-- | Generate a key confirmation MAC after handshake completes.
--
-- Both sides exchange a confirmation MAC derived from the shared token
-- material, their role ("initiator" or "responder"), and the handshake
-- transcript hash.  A MitM who relays two independent handshakes will
-- produce different token material on each leg, so the confirmation
-- MACs will not match when compared by the legitimate peers.
--
-- @
--   confirmKey = HKDF-SHA-256(salt = zeros(32), ikm = tokenMaterial,
--       info = "UmbraVox_HS_v6 confirm" <> handshakeHash, 32)
--   confirmMAC = HMAC-SHA-256(confirmKey,
--       "UmbraVox_TokenConfirm_" <> role <> handshakeHash)
-- @
--
-- The session secret is thereby only ever an input of HKDF.
keyConfirmMAC :: BS.ByteString  -- ^ Token material (shared secret from handshake)
              -> BS.ByteString  -- ^ Role: "initiator" or "responder"
              -> BS.ByteString  -- ^ Handshake transcript hash
              -> IO BS.ByteString  -- ^ 32-byte confirmation MAC
keyConfirmMAC tokenMaterial role handshakeHash = do
    confirmKey <- HKDFFFI.hkdfSHA256 (BS.replicate 32 0) tokenMaterial
        ("UmbraVox_HS_v6 confirm" <> handshakeHash) 32
    HMACFFI.hmacSHA256 confirmKey ("UmbraVox_TokenConfirm_" <> role <> handshakeHash)

-- | Verify the peer's key confirmation MAC.
--
-- After sending our own confirmation MAC, we receive the peer's MAC and
-- recompute what it should be using the peer's role.  The comparison is
-- constant-time to prevent timing side-channels.
--
-- Returns 'True' if the peer's MAC matches (no MitM detected).
-- Returns 'False' if mismatch (MitM detected -- session must be rejected).
verifyKeyConfirmation :: BS.ByteString  -- ^ Token material
                      -> BS.ByteString  -- ^ Peer's role ("initiator" or "responder")
                      -> BS.ByteString  -- ^ Handshake transcript hash
                      -> BS.ByteString  -- ^ Received MAC from peer
                      -> IO Bool
verifyKeyConfirmation tokenMaterial peerRole handshakeHash receivedMAC = do
    !expectedMAC <- keyConfirmMAC tokenMaterial peerRole handshakeHash
    pure (constantEq expectedMAC receivedMAC)
