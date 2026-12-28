-- SPDX-License-Identifier: Apache-2.0
-- Test-only oracle use of WARNING-annotated reference primitives; not production.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | The knock of handshake version 3 (owner decision 2026-12-18, option A;
-- doc/recovery/HANDSHAKE-V3.md, tests R8).
--
-- The pair key and the knock are checked against the pure-Haskell
-- references (HKDF, HMAC, Curve25519: different code from the runtime
-- FFI); the rest are the protocol's properties: directional, salted,
-- strict, time-bounded, single-use, and a responder that sends nothing to
-- a first message without a contact's knock.
module Test.Protocol.Knock (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, putMVar, swapMVar, takeMVar)
import Control.Exception (SomeException, fromException, try)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word32)
import System.IO.Error (ioeGetErrorString, isUserError)
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Chat.Session (ChatSession)
import qualified UmbraVox.Crypto.Curve25519 as RefX25519
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import qualified UmbraVox.Crypto.HKDF as RefHKDF
import qualified UmbraVox.Crypto.HMAC as RefHMAC
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint, identityFingerprint)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyRecv, anySend)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.Handshake
import UmbraVox.Protocol.Knock

runTests :: IO Bool
runTests = do
    putStrLn "Test.Protocol.Knock"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testPairKeyReference
        , testKnockMacReference
        , testSaltSeparates
        , testLowOrderRefused
        , testParseStrict
        , testMinuteWindow
        , testReplayCache
        , testDirectional
        , testContactCompletes
        , testStrangerGetsNothing
        , testSaltedKnock
        , testReplayedFirstMessage
        , testIdentityMismatch
        , testForgedCertificate
        , testKnockBeforeStart
        , testCardKeyReference
        , testCardKnockCompletes
        , testRevokedCardRefused
        ]
    pure (and results)

------------------------------------------------------------------------
-- Keys and the knock against the references
------------------------------------------------------------------------

-- | Both sides derive the same key, equal to HKDF(salt, X25519, label ||
-- min || max) computed by the pure-Haskell references.
testPairKeyReference :: IO Bool
testPairKeyReference = do
    a <- genIdentity
    b <- genIdentity
    cap <- randomBytes 32
    rs <- mapM (\salt -> do
        (aSec, bSec) <- secrets a b
        ka <- pairKnockKey aSec (ikX25519Public a) (ikX25519Public b) salt
        kb <- pairKnockKey bSec (ikX25519Public b) (ikX25519Public a) salt
        let xa = ikX25519Public a; xb = ikX25519Public b
            ref = do
                dh <- RefX25519.x25519 aSec xb
                pure (RefHKDF.hkdfSHA256 salt dh
                        (C8.pack "UmbraVOX-knock-key-v1" <> min xa xb <> max xa xb) 32)
        pure (ka == kb && ka == ref && fmap BS.length ka == Just 32)) [BS.empty, cap]
    assertEq "pair key: both sides equal, equal to the reference (empty and capability salt)"
        [True, True] rs

testKnockMacReference :: IO Bool
testKnockMacReference = do
    k <- randomBytes 32; xi <- randomBytes 32; xr <- randomBytes 32; e <- randomBytes 32
    let minute = 29150123 :: Word32
    mac <- knockMac k xi xr minute e
    let ref = RefHMAC.hmacSHA256 k (C8.pack "UmbraVOX-knock-v1" <> xi <> xr <> be32 minute <> e)
    assertEq "knock equals HMAC-SHA256 of the reference" ref mac

testSaltSeparates :: IO Bool
testSaltSeparates = do
    a <- genIdentity
    b <- genIdentity
    cap <- randomBytes 32
    (aSec, _) <- secrets a b
    k0 <- pairKnockKey aSec (ikX25519Public a) (ikX25519Public b) BS.empty
    k1 <- pairKnockKey aSec (ikX25519Public a) (ikX25519Public b) cap
    bad <- pairKnockKey aSec (ikX25519Public a) (ikX25519Public b) (BS.replicate 16 1)
    assertEq "a capability salt gives another key; a salt of another length is refused"
        (True, Nothing) (k0 /= k1, bad)

-- | R6: a low-order contact key (all zero) gives no key.
testLowOrderRefused :: IO Bool
testLowOrderRefused = do
    a <- genIdentity
    aSec <- toByteString (ikX25519Secret a)
    k <- pairKnockKey aSec (ikX25519Public a) (BS.replicate 32 0) BS.empty
    assertEq "a low-order contact key gives no knock key" Nothing k

------------------------------------------------------------------------
-- The message, the window, the replay cache
------------------------------------------------------------------------

testParseStrict :: IO Bool
testParseStrict = do
    e <- randomBytes 32; k <- randomBytes 32
    let m = KnockMsg 1234567 e k
        enc = encodeKnockMsg m
        rt = fmap (\x -> (kmMinute x, kmEphemeral x, kmKnock x)) (parseKnockMsg enc)
        v2 = BS.cons 0x02 (BS.drop 1 enc)
    assertEq "first message: 69 bytes, round trip; short, long and version 2 refused"
        (BS.length enc, rt, True, True, True)
        ( knockMsgLen, Just (1234567, e, k)
        , isNothingM (parseKnockMsg (BS.take 68 enc))
        , isNothingM (parseKnockMsg (enc <> BS.singleton 0))
        , isNothingM (parseKnockMsg v2) )

testMinuteWindow :: IO Bool
testMinuteWindow = do
    let now = 5000
    assertEq "minute window: +-10 accepted, 11 off refused, nothing before the start"
        [True, True, True, False, False, False]
        [ minuteAcceptable 0 now now
        , minuteAcceptable 0 now (now - 10)
        , minuteAcceptable 0 now (now + 10)
        , minuteAcceptable 0 now (now - 11)
        , minuteAcceptable 0 now (now + 11)
        , minuteAcceptable now now (now - 1) ]

testReplayCache :: IO Bool
testReplayCache = do
    rc <- newReplayCache
    now <- currentMinute
    e <- randomBytes 32
    first <- replayFresh rc now now e
    second <- replayFresh rc now now e
    -- Fill it: once full, a fresh knock is refused (never an eviction an
    -- attacker could force).
    rc2 <- newReplayCache
    fills <- mapM (\i -> replayFresh rc2 now now (be32 (fromIntegral i) <> BS.replicate 28 7))
                  [1 .. replayCacheMax]
    e2 <- randomBytes 32
    overflow <- replayFresh rc2 now now e2
    assertEq "replay cache: once only; full means refused"
        (True, False, True, False) (first, second, and fills, overflow)

------------------------------------------------------------------------
-- Matching
------------------------------------------------------------------------

-- | A knock Bob sends to Alice matches at Alice and never at Bob (A-1).
testDirectional :: IO Bool
testDirectional = do
    a <- genIdentity
    b <- genIdentity
    msg <- knockFrom b a BS.empty
    entryAtA <- entryFor a b
    entryAtB <- entryFor b a
    hitA <- scanKnock [entryAtA] (ikX25519Public a) msg
    hitB <- scanKnock [entryAtB] (ikX25519Public b) msg
    assertEq "a knock matches at its target only"
        (Just (ikX25519Public b), Nothing) (keX25519 <$> hitA, keX25519 <$> hitB)

------------------------------------------------------------------------
-- The handshake with a policy
------------------------------------------------------------------------

testContactCompletes :: IO Bool
testContactCompletes = do
    a <- genIdentity
    b <- genIdentity
    policy <- requiredPolicy <$> fmap pure (entryFor b a) <*> newReplayCache
    target <- targetOf b BS.empty
    r <- runHandshake (\t -> handshakeInitiatorTo t a target) (\t -> handshakeResponderWith t b policy trustAll)
    assertEq "a contact's knock completes the handshake on both sides" (Just (True, True)) (both r)

-- | Not a contact: the responder closes without sending a byte.  With a
-- knock key for the responder (it is not ours to it) and with none.
testStrangerGetsNothing :: IO Bool
testStrangerGetsNothing = do
    a <- genIdentity
    b <- genIdentity
    m <- genIdentity
    rc <- newReplayCache
    let policy = requiredPolicy [] rc
    entryA <- entryFor b a
    let policyA = requiredPolicy [entryA] rc
    target <- targetOf b BS.empty
    r1 <- runHandshake (\t -> handshakeInitiatorTo t m target) (\t -> handshakeResponderWith t b policyA trustAll)
    r2 <- runHandshake (\t -> handshakeInitiator t m) (\t -> handshakeResponderWith t b policy trustAll)
    let outcome r = case r of
            Just (Left ei, Left er) -> Just (userErr ei, userErr er)
            _ -> Nothing
    assertEq "a stranger is closed before any reply"
        ( Just (Just "handshake: connection closed before the responder's reply", Just knockRefused)
        , Just (Just noReplyWithoutKnock, Just knockRefused) )
        (outcome r1, outcome r2)

-- | A-4: an initiator that holds the capability the responder issued salts
-- with it; the responder knows both keys.  A responder that knows only the
-- unsalted key refuses it.
testSaltedKnock :: IO Bool
testSaltedKnock = do
    a <- genIdentity
    b <- genIdentity
    cap <- randomBytes 32
    (bSec, _) <- secrets b a
    k0 <- pairKnockKey bSec (ikX25519Public b) (ikX25519Public a) BS.empty
    k1 <- pairKnockKey bSec (ikX25519Public b) (ikX25519Public a) cap
    let entry ks = KnockEntry (ikX25519Public a) (ikEd25519Public a) ks
    rc <- newReplayCache
    target <- targetOf b cap
    rBoth <- runHandshake (\t -> handshakeInitiatorTo t a target)
        (\t -> handshakeResponderWith t b (requiredPolicy [entry (maybe [] pure k0 ++ maybe [] pure k1)] rc) trustAll)
    rc2 <- newReplayCache
    rOnly0 <- runHandshake (\t -> handshakeInitiatorTo t a target)
        (\t -> handshakeResponderWith t b (requiredPolicy [entry (maybe [] pure k0)] rc2) trustAll)
    let refused r = case r of
            Just (_, Left er) -> userErr er == Just knockRefused
            _ -> False
    assertEq "a capability-salted knock opens with that key only" (Just (True, True), True)
        (both rBoth, refused rOnly0)

-- | R3: the same first message twice: the second is refused.
testReplayedFirstMessage :: IO Bool
testReplayedFirstMessage = do
    a <- genIdentity
    b <- genIdentity
    msg <- encodeKnockMsg <$> knockFrom a b BS.empty
    rc <- newReplayCache
    entryA <- entryFor b a
    let policy = requiredPolicy [entryA] rc
        attempt = do
            (x, y) <- newLoopbackPair "knock-replay"
            let tx = AnyTransport x; ty = AnyTransport y
            done <- newEmptyMVar
            _ <- forkIO $ do
                r <- try (handshakeResponderWith ty b policy trustAll) :: IO (Either SomeException ChatSession)
                closeQuietly ty
                putMVar done r
            anySend tx (encodeMessage msg)
            reply <- timeout 5000000 (try (anyRecv tx 4) :: IO (Either SomeException BS.ByteString))
            closeQuietly tx
            r <- timeout 5000000 (takeMVar done)
            pure (maybe 0 (either (const 0) BS.length) reply, either userErr (const Nothing) <$> r)
    (n1, _) <- attempt
    (n2, e2) <- attempt
    assertEq "a replayed first message gets no reply the second time"
        (4, 0, Just (Just knockRefused)) (n1, n2, e2)

-- | The contact that knocked must be the identity that follows (its X25519
-- key opens the knock; a different Ed25519 key is refused).
testIdentityMismatch :: IO Bool
testIdentityMismatch = do
    a <- genIdentity
    b <- genIdentity
    m <- genIdentity
    entryA <- entryFor b a
    rc <- newReplayCache
    let policy = requiredPolicy [entryA { keEd25519 = ikEd25519Public m }] rc
    target <- targetOf b BS.empty
    r <- runHandshake (\t -> handshakeInitiatorTo t a target) (\t -> handshakeResponderWith t b policy trustAll)
    let refused = case r of
            Just (_, Left er) -> userErr er == Just "handshake: the identity differs from the contact that knocked"
            _ -> False
    assertEq "a knock opens only for the identity of that contact" True refused

-- | P2: an identity message whose certificate binds another X25519 key is
-- refused.
testForgedCertificate :: IO Bool
testForgedCertificate = do
    a <- genIdentity
    b <- genIdentity
    other <- randomBytes 32
    (x, y) <- newLoopbackPair "knock-cert"
    let tx = AnyTransport x; ty = AnyTransport y
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- try (handshakeResponderOpen ty b (\_ -> pure True)) :: IO (Either SomeException ChatSession)
        closeQuietly ty
        putMVar done r
    eSec <- randomBytes 32
    Just ePub <- X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
    minute <- currentMinute
    knock <- randomBytes 32
    let msg1 = encodeKnockMsg (KnockMsg minute ePub knock)
    anySend tx (encodeMessage msg1)
    lenBs <- anyRecv tx 4
    msg2 <- anyRecv tx (fromIntegral (getW32BE lenBs))
    Just ee <- X25519FFI.x25519 eSec (BS.take 32 msg2)
    (h1, _k2, k3) <- hs3Keys msg1 ee
    h2 <- sha256Of (h1 <> msg2)
    edSec <- toByteString (ikEd25519Secret a)
    forged <- Ed25519FFI.ed25519Sign edSec (identityBindingMessage (ikEd25519Public a) other)
    let payload3 = BS.concat [ ikX25519Public a, ikEd25519Public a, forged
                             , BS.replicate 32 9, putW32BE 0 ]
    anySend tx (encodeMessage (aeadSeal k3 h2 payload3))
    r <- timeout 5000000 (takeMVar done)
    closeQuietly tx
    assertEq "a certificate over another X25519 key is refused"
        (Just (Just "handshake: the initiator's identity certificate does not verify"))
        (either userErr (const Nothing) <$> r)

-- | A-2: a knock from before this process started is refused.
testKnockBeforeStart :: IO Bool
testKnockBeforeStart = do
    a <- genIdentity
    b <- genIdentity
    entryA <- entryFor b a
    rc <- newReplayCache
    now <- currentMinute
    let policy = (requiredPolicy [entryA] rc) { kpStartMinute = now + 1 }
    target <- targetOf b BS.empty
    r <- runHandshake (\t -> handshakeInitiatorTo t a target) (\t -> handshakeResponderWith t b policy trustAll)
    let refused = case r of
            Just (_, Left er) -> userErr er == Just knockRefused
            _ -> False
    assertEq "a knock older than the responder's start is refused" True refused

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

secrets :: IdentityKey -> IdentityKey -> IO (BS.ByteString, BS.ByteString)
secrets a b = (,) <$> toByteString (ikX25519Secret a) <*> toByteString (ikX25519Secret b)

-- | @self@'s entry for the contact @c@ (the unsalted key).
entryFor :: IdentityKey -> IdentityKey -> IO KnockEntry
entryFor self c = do
    sec <- toByteString (ikX25519Secret self)
    k <- pairKnockKey sec (ikX25519Public self) (ikX25519Public c) BS.empty
    pure (KnockEntry (ikX25519Public c) (ikEd25519Public c) (maybe [] pure k))

-- | The first message @from@ sends to @to@ now.
knockFrom :: IdentityKey -> IdentityKey -> BS.ByteString -> IO KnockMsg
knockFrom from to salt = do
    sec <- toByteString (ikX25519Secret from)
    Just k <- pairKnockKey sec (ikX25519Public from) (ikX25519Public to) salt
    eSec <- randomBytes 32
    Just ePub <- X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
    minute <- currentMinute
    KnockMsg minute ePub <$> knockMac k (ikX25519Public from) (ikX25519Public to) minute ePub

targetOf :: IdentityKey -> BS.ByteString -> IO KnockTarget
targetOf c salt = do
    Just fp <- fingerprintOf c
    pure KnockTarget { ktFingerprint = fp, ktX25519 = ikX25519Public c, ktSalt = salt, ktCardToken = BS.empty }

fingerprintOf :: IdentityKey -> IO (Maybe Fingerprint)
fingerprintOf c = identityFingerprint (ikEd25519Public c) (ikX25519Public c)

requiredPolicy :: [KnockEntry] -> ReplayCache -> KnockPolicy
requiredPolicy entries rc =
    KnockPolicy { kpRequired = True, kpEntries = pure entries, kpReplay = rc, kpCardReplay = rc, kpStartMinute = 0
               , kpNearby = pure Nothing, kpAnswer = \_ -> pure True }

trustAll :: InboundPeer -> IO Bool
trustAll _ = pure True

------------------------------------------------------------------------
-- Contact cards (owner decision 2026-12-18, CONTACT-CARD.md)
------------------------------------------------------------------------

-- | The card knock key is HKDF(X_owner, token, label) by the pure-Haskell
-- reference; a wrong token length or key length gives none.
testCardKeyReference :: IO Bool
testCardKeyReference = do
    b <- genIdentity
    token <- randomBytes 16
    k <- cardKnockKey token (ikX25519Public b)
    let ref = RefHKDF.hkdfSHA256 (ikX25519Public b) token (C8.pack "UmbraVOX-card-knock-v1") 32
    short <- cardKnockKey (BS.take 8 token) (ikX25519Public b)
    assertEq "card knock key equals the reference; malformed inputs give none"
        (Just ref, Nothing) (k, short)

-- | A stranger holding the card completes the handshake with a responder
-- that requires a knock; the responder learns the stranger's identity and
-- that it came with the card.
testCardKnockCompletes :: IO Bool
testCardKnockCompletes = do
    b <- genIdentity
    m <- genIdentity
    token <- randomBytes 16
    Just entry <- cardKnockEntry token (ikX25519Public b)
    policy <- requiredPolicy [entry] <$> newReplayCache
    target <- (\tg -> tg { ktCardToken = token }) <$> targetOf b BS.empty
    seen <- newMVar Nothing
    let record p = swapMVar seen (Just p) >> pure True
    r <- runHandshake (\t -> handshakeInitiatorTo t m target) (\t -> handshakeResponderWith t b policy record)
    p <- swapMVar seen Nothing
    assertEq "a card holder completes; the responder sees its key and a card knock"
        (Just (True, True), Just (ikX25519Public m, ikEd25519Public m, KnockedWithCard))
        (both r, fmap (\x -> (ipX25519 x, ipEd25519 x, ipKnock x)) p)

-- | A new card revokes the old: its holder is closed before any reply.
testRevokedCardRefused :: IO Bool
testRevokedCardRefused = do
    b <- genIdentity
    m <- genIdentity
    old <- randomBytes 16
    new <- randomBytes 16
    Just entry <- cardKnockEntry new (ikX25519Public b)
    policy <- requiredPolicy [entry] <$> newReplayCache
    target <- (\tg -> tg { ktCardToken = old }) <$> targetOf b BS.empty
    r <- runHandshake (\t -> handshakeInitiatorTo t m target) (\t -> handshakeResponderWith t b policy trustAll)
    assertEq "an old card's knock is refused like a stranger's"
        (Just (Just knockRefused)) (fmap (\(_, rr) -> either userErr (const Nothing) rr) r)

-- | Initiator and responder over a loopback pair; the responder closes its
-- side when it returns (as the listener does).
runHandshake :: (AnyTransport -> IO ChatSession) -> (AnyTransport -> IO ChatSession)
             -> IO (Maybe (Either SomeException ChatSession, Either SomeException ChatSession))
runHandshake ini resp = do
    (x, y) <- newLoopbackPair "knock-hs"
    let tx = AnyTransport x; ty = AnyTransport y
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- try (resp ty)
        case r of
            Left _ -> closeQuietly ty
            Right _ -> pure ()
        putMVar done r
    timeout 10000000 $ do
        ri <- try (ini tx)
        rr <- takeMVar done
        closeQuietly tx
        pure (ri, rr)

both :: Maybe (Either a b, Either c d) -> Maybe (Bool, Bool)
both = fmap (\(i, r) -> (isRight i, isRight r))
  where isRight = either (const False) (const True)

closeQuietly :: AnyTransport -> IO ()
closeQuietly t = do
    _ <- try (anySend t BS.empty) :: IO (Either SomeException ())
    _ <- try (anyClose t) :: IO (Either SomeException ())
    pure ()

userErr :: SomeException -> Maybe String
userErr e = case fromException e of
    Just ioErr | isUserError ioErr -> Just (ioeGetErrorString ioErr)
    _ -> Nothing

isNothingM :: Maybe a -> Bool
isNothingM = maybe True (const False)

be32 :: Word32 -> BS.ByteString
be32 w = BS.pack [fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0]]

sha256Of :: BS.ByteString -> IO BS.ByteString
sha256Of = SHA256.sha256
