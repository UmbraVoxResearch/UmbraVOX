-- SPDX-License-Identifier: Apache-2.0
-- | The knock of the version 3 chat handshake (owner decision 2026-12-18,
-- option A with R1-R8 and A-1 to A-8; doc/recovery/HANDSHAKE-V3.md).
--
-- A knock proves, in the initiator's first message, that the sender is a
-- contact of the responder, under a key only the two of them can compute:
-- the pair key from their X25519 identity keys, with the contact
-- capability as the HKDF salt where the pair has one (A-4).  A responder
-- that finds no knock closes the connection without sending a byte (every
-- setting of the app requires one since MVP-S08).
module UmbraVox.Protocol.Knock
    ( -- * First message
      KnockMsg(..)
    , knockMsgVersion
    , knockMsgLen
    , encodeKnockMsg
    , parseKnockMsg
      -- * Keys and the knock
    , pairKnockKey
    , cardKnockKey
    , nearbyKnock
    , knockMac
      -- * Time window (R2)
    , currentMinute
    , knockWindowMinutes
    , minuteAcceptable
      -- * Replay cache (R3)
    , ReplayCache
    , newReplayCache
    , replayCacheMax
    , replayFresh
    , replayFreshFor
    , replaySize
      -- * Responder scan (R5)
    , KnockEntry(..)
    , isCardEntry
    , CardName(..)
    , entryCard
    , cardKnockEntry
    , scanKnock
    , scanKnockCounted
      -- * Per-process state
    , KnockState(..)
    , newKnockState
    ) where

import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word32)

import UmbraVox.Crypto.ConstantTime (constantEq)
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.HMAC as HMACFFI
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Identity.Cards (maxLiveCards)

------------------------------------------------------------------------
-- First message
------------------------------------------------------------------------

-- | The initiator's first message: @0x03 || minute(4) || e_I(32) || knock(32)@.
data KnockMsg = KnockMsg
    { kmMinute    :: !Word32      -- ^ floor(unix time / 60) at the initiator
    , kmEphemeral :: !ByteString  -- ^ the initiator's ephemeral X25519 key
    , kmKnock     :: !ByteString  -- ^ the knock, or 32 random bytes
    } deriving stock (Eq, Show)

knockMsgVersion :: Word8
knockMsgVersion = 0x03

knockMsgLen :: Int
knockMsgLen = 1 + 4 + 32 + 32

encodeKnockMsg :: KnockMsg -> ByteString
encodeKnockMsg m = BS.concat [BS.singleton knockMsgVersion, be32 (kmMinute m), kmEphemeral m, kmKnock m]

-- | Strict: exactly 'knockMsgLen' bytes of version 3.
parseKnockMsg :: ByteString -> Maybe KnockMsg
parseKnockMsg bs
    | BS.length bs /= knockMsgLen = Nothing
    | BS.head bs /= knockMsgVersion = Nothing
    | otherwise = Just KnockMsg
        { kmMinute = getBe32 (BS.take 4 (BS.drop 1 bs))
        , kmEphemeral = BS.take 32 (BS.drop 5 bs)
        , kmKnock = BS.drop 37 bs
        }

------------------------------------------------------------------------
-- Keys and the knock
------------------------------------------------------------------------

-- | The pair key with one contact:
-- @HKDF-SHA256(salt, X25519(x_self, X_c), label || min(X) || max(X), 32)@.
-- The DH output is used only here (R4, A-5).  'Nothing' when the DH is
-- all-zero (a low-order contact key, R6) or an input is malformed.
pairKnockKey
    :: ByteString   -- ^ our X25519 identity secret
    -> ByteString   -- ^ our X25519 identity public key
    -> ByteString   -- ^ the contact's X25519 identity public key
    -> ByteString   -- ^ salt: empty, or a 32-byte contact capability
    -> IO (Maybe ByteString)
pairKnockKey xSecret xSelf xContact salt
    | BS.length xSelf /= 32 || BS.length xContact /= 32 = pure Nothing
    | not (BS.null salt || BS.length salt == 32) = pure Nothing
    | otherwise = do
        mDh <- X25519FFI.x25519 xSecret xContact
        case mDh of
            Nothing -> pure Nothing
            Just dh -> Just <$> HKDFFFI.hkdfSHA256 salt dh
                (C8.pack "UmbraVOX-knock-key-v1" <> min xSelf xContact <> max xSelf xContact) 32

-- | The knock key of a contact card (owner decision 2026-12-18, option B;
-- doc/recovery/CONTACT-CARD.md): @HKDF-SHA256(X_R, token, label, 32)@.
-- Whoever holds the card can compute it: a card knock proves only that,
-- and the knock under it is made with an empty initiator key (the
-- responder does not know the holder yet).  'Nothing' on a malformed input.
cardKnockKey
    :: ByteString   -- ^ the card's 16-byte token
    -> ByteString   -- ^ the card owner's X25519 identity public key
    -> IO (Maybe ByteString)
cardKnockKey token xOwner
    | BS.length token /= 16 || BS.length xOwner /= 32 = pure Nothing
    | otherwise = Just <$> HKDFFFI.hkdfSHA256 xOwner token (C8.pack "UmbraVOX-card-knock-v1") 32

-- | The knock: @HMAC-SHA256(K, label || X_I || X_R || minute || e_I)@.
-- The initiator's key first makes it directional (R1, A-1).
knockMac :: ByteString -> ByteString -> ByteString -> Word32 -> ByteString -> IO ByteString
knockMac k xInitiator xResponder minute ephemeral =
    HMACFFI.hmacSHA256 k (BS.concat
        [C8.pack "UmbraVOX-knock-v1", xInitiator, xResponder, be32 minute, ephemeral])

-- | The knock of a request from a nearby user (A8, D22-39/40): under
-- @HKDF-SHA256(id, id, label, 32)@ of the random ID the responder announces
-- while Find Nearby runs, over the usual knock input with an empty
-- initiator key and the ID in the place of the responder's key (the
-- initiator does not know that key).  It proves only that the sender saw
-- the ID.  'Nothing' on a malformed ID.
nearbyKnock :: ByteString -> Word32 -> ByteString -> IO (Maybe ByteString)
nearbyKnock ident minute ephemeral
    | BS.length ident /= 32 = pure Nothing
    | otherwise = do
        k <- HKDFFFI.hkdfSHA256 ident ident (C8.pack "UmbraVOX-nearby-knock-v1") 32
        Just <$> knockMac k BS.empty ident minute ephemeral

------------------------------------------------------------------------
-- Time window (R2, A-2)
------------------------------------------------------------------------

currentMinute :: IO Word32
currentMinute = (\t -> fromIntegral (floor t `div` (60 :: Integer))) <$> getPOSIXTime

-- | Minutes a knock may be off the responder's clock either way.
knockWindowMinutes :: Word32
knockWindowMinutes = 10

-- | A knock's minute is accepted when it is within the window of now and
-- not before the responder's process started: a knock captured before a
-- restart is never accepted after it (A-2).
minuteAcceptable :: Word32 -> Word32 -> Word32 -> Bool
minuteAcceptable start now m =
    m >= start && (if m >= now then m - now else now - m) <= knockWindowMinutes

------------------------------------------------------------------------
-- Replay cache (R3)
------------------------------------------------------------------------

-- | Ephemeral keys of accepted knocks with their minute, each in a bucket:
-- one per card, so that one card's holder cannot use up another's room, and
-- the empty one for the rest.
newtype ReplayCache = ReplayCache (IORef (Map.Map (ByteString, ByteString) Word32))

newReplayCache :: IO ReplayCache
newReplayCache = ReplayCache <$> newIORef Map.empty

-- | At most this many accepted knocks are remembered in one bucket; a full
-- bucket refuses.
replayCacheMax :: Int
replayCacheMax = 4096

-- | 'True' when @e_I@ was not seen in the window: it is remembered from now
-- on.  'False' when it was seen, or when the cache is full after dropping
-- what has left the window (fail closed).
replayFresh :: ReplayCache -> Word32 -> Word32 -> ByteString -> IO Bool
replayFresh cache = replayFreshFor cache BS.empty

-- | 'replayFresh' in the bucket @bucket@.
replayFreshFor :: ReplayCache -> ByteString -> Word32 -> Word32 -> ByteString -> IO Bool
replayFreshFor (ReplayCache ref) bucket now minute ephemeral = atomicModifyIORef' ref $ \m ->
    let live = Map.filter (\t -> t + knockWindowMinutes >= now) m
        key = (bucket, ephemeral)
        used = Map.size (Map.filterWithKey (\(b, _) _ -> b == bucket) live)
    in if Map.member key live || used >= replayCacheMax
        then (live, False)
        else (Map.insert key minute live, True)

-- | How many knocks are remembered.
replaySize :: ReplayCache -> IO Int
replaySize (ReplayCache ref) = Map.size <$> readIORef ref

------------------------------------------------------------------------
-- Responder scan (R5, A-6)
------------------------------------------------------------------------

-- | A contact as the responder knows it: its identity keys and its knock
-- keys (one or two: empty salt, and the capability we issued to it).  The
-- entry of a contact card of ours has no X25519 key, the card's token in
-- the place of the Ed25519 key ('entryCard') and the card knock key: whoever
-- knocks with it is not known yet ('isCardEntry').
data KnockEntry = KnockEntry
    { keX25519  :: !ByteString
    , keEd25519 :: !ByteString
    , keKeys    :: ![ByteString]
    }

-- | Whether an entry is the contact card's (no identity keys).
isCardEntry :: KnockEntry -> Bool
isCardEntry e = BS.null (keX25519 e)

-- | A card's token, naming the card a knock came with.  It is a secret: it
-- is never shown.
newtype CardName = CardName ByteString
    deriving stock (Eq)

instance Show CardName where
    show _ = "CardName"

-- | The card of an entry; 'Nothing' for a contact's.
entryCard :: KnockEntry -> Maybe CardName
entryCard e = if isCardEntry e then Just (CardName (keEd25519 e)) else Nothing

-- | The entry of a contact card: one of our tokens, under our key.
-- 'Nothing' without a token.
cardKnockEntry :: ByteString -> ByteString -> IO (Maybe KnockEntry)
cardKnockEntry token xSelf =
    fmap (\k -> KnockEntry { keX25519 = BS.empty, keEd25519 = token, keKeys = [k] })
        <$> cardKnockKey token xSelf

-- | The contact or card whose knock this is, if any.  Every key of every
-- entry is computed and compared ('constantEq'), with no early exit, and at
-- least 'maxLiveCards' card comparisons are made however many card entries
-- there are: constant work in the number of contacts and cards (not proved
-- constant time).
scanKnock :: [KnockEntry] -> ByteString -> KnockMsg -> IO (Maybe KnockEntry)
scanKnock entries xSelf m = fst <$> scanKnockCounted entries xSelf m

-- | 'scanKnock', also telling how many card comparisons were made.
scanKnockCounted
    :: [KnockEntry] -> ByteString -> KnockMsg -> IO (Maybe KnockEntry, Int)
scanKnockCounted entries xSelf m = do
    hits <- mapM (\e -> or <$> mapM (knockMatches (keX25519 e) xSelf m) (keKeys e)) entries
    let cards = length (filter isCardEntry entries)
    padding <- mapM (const (knockMatches BS.empty xSelf m (BS.replicate 32 0))) [cards + 1 .. maxLiveCards]
    pure ( case [ e | (e, True) <- zip entries hits ] of
             (e : _) -> Just e
             [] -> Nothing
         , cards + length padding )

knockMatches :: ByteString -> ByteString -> KnockMsg -> ByteString -> IO Bool
knockMatches xInitiator xSelf m k = do
    expected <- knockMac k xInitiator xSelf (kmMinute m) (kmEphemeral m)
    pure (constantEq expected (kmKnock m))

------------------------------------------------------------------------
-- Per-process state
------------------------------------------------------------------------

-- | What a responder keeps for the run: the minute it started (no older
-- knock is accepted, A-2), the replay cache (R3) and the knock keys per
-- contact, keyed by the contact's @X25519 || Ed25519@ keys (R7: pruned to
-- the live contact list on every use, never logged; there is no lock
-- action, so they live until the process ends).
data KnockState = KnockState
    { ksStartMinute :: !Word32
    , ksReplay      :: !ReplayCache
    , ksKeys        :: !(IORef (Map.Map ByteString KnockEntry))
    , ksNearbyId    :: !(IORef (Maybe ByteString))
      -- ^ the ID announced while Find Nearby runs
    , ksNearbySeen  :: !(IORef [(Word32, String)])
      -- ^ nearby requests answered lately: minute and source address
    , ksNearbyUntil :: !(IORef Int)
      -- ^ POSIX seconds until which nearby requests are taken; 0 off
    , ksNearbyHeld  :: !(IORef Int)
      -- ^ places reserved by nearby handshakes still running
    , ksNearbyGiven :: !(IORef Int)
      -- ^ identities given with no request, since the switch was turned on
    , ksCardReplay  :: !ReplayCache
      -- ^ card knocks, apart from the contacts' room in 'ksReplay'
    , ksNearbyReplay :: !ReplayCache
      -- ^ nearby knocks, likewise
    }

newKnockState :: IO KnockState
newKnockState = KnockState <$> currentMinute <*> newReplayCache <*> newIORef Map.empty
    <*> newIORef Nothing <*> newIORef [] <*> newIORef 0 <*> newIORef 0 <*> newIORef 0
    <*> newReplayCache <*> newReplayCache

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

be32 :: Word32 -> ByteString
be32 w = BS.pack [ fromIntegral (w `shiftR` 24 .&. 0xff), fromIntegral (w `shiftR` 16 .&. 0xff)
                 , fromIntegral (w `shiftR` 8 .&. 0xff), fromIntegral (w .&. 0xff) ]

getBe32 :: ByteString -> Word32
getBe32 b = foldl (\acc x -> (acc `shiftL` 8) + fromIntegral x) 0 (BS.unpack b)
