-- SPDX-License-Identifier: Apache-2.0
-- | Failure-path / edge-case tests for the PQXDH handshake.
-- Exercises deserializeBundle with malformed input, transport-level faults,
-- concurrency isolation, the reply length limit and (handshake version 3,
-- doc/recovery/HANDSHAKE-V3.md) a full man in the middle on both legs.
module Test.TUI.HandshakeEdge (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, evaluate, fromException, try)
import Data.Bits (shiftL)
import Data.List (isInfixOf)
import Data.Word (Word32)
import qualified Data.ByteString as BS
import System.IO.Error (ioeGetErrorString, isUserError)
import System.Timeout (timeout)

import Test.Util (PRNG, assertEq, mkPRNG, nextBytes, nextWord32)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Crypto.MLKEM (MLKEMEncapKey(..))
import UmbraVox.Crypto.Signal.PQXDH (PQPreKeyBundle(..), pqKeySignedMessage)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), KeyPair(..), generateIdentityKey, spkSignedMessage)
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anySend, anyRecv)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Crypto.SecureBytes (toByteString)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Protocol.Handshake
    (KnockTarget(..), aeadOpen, aeadSeal, bundleVersion, handshakeProbe, hs3Keys)
import UmbraVox.TUI.Handshake
    ( serializeBundle, deserializeBundle, putW32BE
    , genIdentity, genSignedPreKey, genPQPreKey
    , handshakeInitiator, handshakeInitiatorPinned, handshakeResponderOpen, PinMismatch(..) )

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.HandshakeEdge"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testDeserializeEmpty
        , testDeserialize10Random
        , testDeserializeValidLenGarbage
        , testResponderSendsGarbage
        , testInitiatorSendsGarbage
        , testTransportClosedAfterBundle
        , testShortConfirmation
        , testWrongConfirmation
        , testSerializeDeserializeRoundTrip
        , propDeserializeRandomNeverCrashes
        , testRecvBundleHugeLengthPrefix
        , testTwoSimultaneousHandshakes
        , testInitiatorPinMismatchAborts
        , testEd25519SwapDetected
        ]
    pure (and results)

-- Helper: run an IO action with a 5-second timeout
withTimeout :: IO a -> IO (Maybe a)
withTimeout = timeout 5000000

------------------------------------------------------------------------
-- 1. deserializeBundle with empty bytes -> Nothing
------------------------------------------------------------------------

testDeserializeEmpty :: IO Bool
testDeserializeEmpty = do
    let result = deserializeBundle BS.empty
    case result of
        Nothing -> putStrLn "  PASS: deserializeBundle empty -> Nothing" >> pure True
        Just _  -> putStrLn "  FAIL: deserializeBundle empty (expected Nothing)" >> pure False

------------------------------------------------------------------------
-- 2. deserializeBundle with 10 random bytes -> Nothing
------------------------------------------------------------------------

testDeserialize10Random :: IO Bool
testDeserialize10Random = do
    let (randomBs, _) = nextBytes 10 (mkPRNG 99)
        result = deserializeBundle randomBs
    case result of
        Nothing -> putStrLn "  PASS: deserializeBundle 10 random bytes -> Nothing" >> pure True
        Just _  -> putStrLn "  FAIL: deserializeBundle 10 random bytes (expected Nothing)" >> pure False

------------------------------------------------------------------------
-- 3. deserializeBundle with valid-length but garbage -> does not crash
------------------------------------------------------------------------

testDeserializeValidLenGarbage :: IO Bool
testDeserializeValidLenGarbage = do
    -- Build a blob with version byte + valid-looking lengths but garbage data.
    -- Layout: version(1) + header(160) + lenField(4) + pqData(1184) + pqSig(64) + opkFlag(1)
    let pqLen = 1184 :: Int
        version = BS.singleton 0x01
        header = BS.replicate 160 0xAA
        lenField = putW32BE (fromIntegral pqLen)
        pqData = BS.replicate pqLen 0xBB
        pqSig  = BS.replicate 64 0xCC
        opkFlag = BS.singleton 0x00
        blob = BS.concat [version, header, lenField, pqData, pqSig, opkFlag]
    r <- try (evaluate (deserializeBundle blob)) :: IO (Either SomeException (Maybe PQPreKeyBundle))
    case r of
        Left ex -> do
            putStrLn $ "  FAIL: deserializeBundle valid-len garbage crashed: " ++ show ex
            pure False
        Right _ -> do
            putStrLn "  PASS: deserializeBundle valid-len garbage did not crash"
            pure True

------------------------------------------------------------------------
-- 4. Handshake: responder sends garbage instead of bundle ->
--    initiator fails gracefully
------------------------------------------------------------------------

testResponderSendsGarbage :: IO Bool
testResponderSendsGarbage = do
    (a, b) <- newLoopbackPair "garbage-bundle"
    let tA = AnyTransport a
        tB = AnyTransport b
    aliceIK <- genIdentity

    -- Send garbage wrapped in a length-prefixed message (corrupted bundle)
    let garbage = BS.replicate 50 0xFF
    anySend tB (encodeMessage garbage)

    r <- withTimeout (try (handshakeInitiator tA aliceIK) :: IO (Either SomeException ChatSession))
    case r of
        Nothing        -> putStrLn "  FAIL: initiator hung on garbage bundle" >> pure False
        Just (Left e)  -> expectHandshakeError "initiator rejects a garbage reply"
                              "handshake: the responder's reply does not decrypt" e
        Just (Right _) -> putStrLn "  FAIL: initiator should have failed on garbage bundle" >> pure False

------------------------------------------------------------------------
-- 5. Handshake: initiator sends garbage instead of initial message ->
--    responder fails gracefully
------------------------------------------------------------------------

testInitiatorSendsGarbage :: IO Bool
testInitiatorSendsGarbage = do
    (a, b) <- newLoopbackPair "garbage-init"
    let tA = AnyTransport a
        tB = AnyTransport b
    bobIK <- genIdentity

    -- Run the responder in a thread
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- try (handshakeResponderOpen tB bobIK (\_ -> pure True)) :: IO (Either SomeException ChatSession)
        putMVar done r

    -- Version 3: the initiator speaks first; garbage as the first message.
    let garbageMsg = BS.replicate 10 0xDE
    anySend tA (encodeMessage garbageMsg)

    r <- withTimeout (takeMVar done)
    case r of
        Nothing        -> putStrLn "  FAIL: responder timed out on garbage init msg" >> pure False
        Just (Left e)  -> expectHandshakeError "responder rejects garbage init msg"
                              "handshake: malformed first message" e
        Just (Right _) -> putStrLn "  FAIL: responder should have failed on garbage init msg" >> pure False

------------------------------------------------------------------------
-- 6. Close transport after responder sends bundle ->
--    initiator gets error
------------------------------------------------------------------------

testTransportClosedAfterBundle :: IO Bool
testTransportClosedAfterBundle =
    unconfirmed "closed before the confirmation" closedUnconfirmed (\t -> anySend t BS.empty)

-- | A frame cut short is a connection that ended, not a wrong MAC.
testShortConfirmation :: IO Bool
testShortConfirmation = unconfirmed "a short confirmation" closedUnconfirmed $ \t ->
    anySend t (BS.replicate 20 0) >> anySend t BS.empty

-- | A whole frame with a wrong MAC is still reported as before.
testWrongConfirmation :: IO Bool
testWrongConfirmation = unconfirmed "a wrong MAC"
    "PQXDH: key confirmation failed (possible MitM detected)"
    (\t -> anySend t (encodeMessage (BS.replicate 32 0)) >> anySend t BS.empty)

closedUnconfirmed :: String
closedUnconfirmed = "the other side closed the connection before confirming (it may already have your request)"

-- | The initiator and the probe against a responder that does @ending@
-- where its confirmation belongs: both fail with @said@, and send nothing
-- after their own confirmation.
unconfirmed :: String -> String -> (AnyTransport -> IO ()) -> IO Bool
unconfirmed what said ending = do
    (tA, _, tB) <- responderUpTo what ending
    aliceIK <- genIdentity
    r <- withTimeout (try (handshakeInitiator tA aliceIK) :: IO (Either SomeException ChatSession))
    a <- case r of
        Nothing        -> putStrLn ("  FAIL: initiator hung: " ++ what) >> pure False
        Just (Left e)  -> expectHandshakeError ("initiator, " ++ what) said e
        Just (Right _) -> putStrLn ("  FAIL: initiator completed: " ++ what) >> pure False
    b <- sentNothingMore tA tB
    (pA, probedIK, pB) <- responderUpTo what ending
    fp <- identityFingerprint (ikEd25519Public probedIK) (ikX25519Public probedIK)
        >>= maybe (ioError (userError "no fingerprint")) pure
    let target = KnockTarget { ktFingerprint = fp, ktX25519 = ikX25519Public probedIK
                             , ktSalt = BS.empty, ktCardToken = BS.empty }
    probed <- withTimeout (handshakeProbe pA aliceIK target)
    c <- assertEq ("probe, " ++ what) (Just (Left said)) probed
    d <- sentNothingMore pA pB
    pure (a && b && c && d)

-- | After the initiator's identity and confirmation: the end of the stream.
sentNothingMore :: AnyTransport -> AnyTransport -> IO Bool
sentNothingMore mine theirs = do
    anyClose mine
    frames <- withTimeout ((,,) <$> frameOf theirs <*> frameOf theirs <*> anyRecv theirs 1)
    assertEq "nothing is sent after the confirmation" (Just True) (fmap (\(_, _, rest) -> BS.null rest) frames)

-- | Bob's side by hand: a valid encrypted reply to the first message, then
-- @ending@.
responderUpTo :: String -> (AnyTransport -> IO ()) -> IO (AnyTransport, IdentityKey, AnyTransport)
responderUpTo what ending = do
    (a, b) <- newLoopbackPair what
    let tB = AnyTransport b
    bobIK <- genIdentity
    (spk, spkSig) <- genSignedPreKey bobIK
    (pqEK, _pqDK) <- genPQPreKey
    bundleBS <- serializeBundle bobIK (kpPublic spk) spkSig pqEK Nothing
    _ <- forkIO $ do
        msg1 <- frameOf tB
        eSec <- randomBytes 32
        Just ePub <- X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
        Just ee <- X25519FFI.x25519 eSec (BS.take 32 (BS.drop 5 msg1))
        (h1, k2, _k3) <- hs3Keys msg1 ee
        anySend tB (encodeMessage (ePub <> aeadSeal k2 h1 bundleBS))
        ending tB
    pure (AnyTransport a, bobIK, tB)

------------------------------------------------------------------------
-- 7. serializeBundle/deserializeBundle round-trip preserves all fields
------------------------------------------------------------------------

testSerializeDeserializeRoundTrip :: IO Bool
testSerializeDeserializeRoundTrip = do
    let g0 = mkPRNG 77
        (edSec, g1) = nextBytes 32 g0
        (xSec, g2)  = nextBytes 32 g1
        (spkPub, g3) = nextBytes 32 g2
        (spkSig, g4) = nextBytes 64 g3
        (pqKey, g5)  = nextBytes 1184 g4
        (opkKey, _)  = nextBytes 32 g5
    ik <- generateIdentityKey edSec xSec

    -- Without OPK
    blob1 <- serializeBundle ik spkPub spkSig (MLKEMEncapKey pqKey) Nothing
    case deserializeBundle blob1 of
        Nothing -> putStrLn "  FAIL: round-trip without OPK: Nothing" >> pure False
        Just b1 -> do
            let ok1 = pqpkbIdentityKey b1     == ikX25519Public ik
                   && pqpkbIdentityEd25519 b1 == ikEd25519Public ik
                   && pqpkbSignedPreKey b1     == spkPub
                   && pqpkbSPKSignature b1     == spkSig
                   && pqpkbOneTimePreKey b1    == Nothing
                   && pqpkbPQPreKey b1         == MLKEMEncapKey pqKey

            -- With OPK
            blob2 <- serializeBundle ik spkPub spkSig (MLKEMEncapKey pqKey) (Just opkKey)
            case deserializeBundle blob2 of
                Nothing -> putStrLn "  FAIL: round-trip with OPK: Nothing" >> pure False
                Just b2 -> do
                    let ok2 = pqpkbIdentityKey b2     == ikX25519Public ik
                           && pqpkbIdentityEd25519 b2 == ikEd25519Public ik
                           && pqpkbSignedPreKey b2     == spkPub
                           && pqpkbSPKSignature b2     == spkSig
                           && pqpkbOneTimePreKey b2    == Just opkKey
                           && pqpkbPQPreKey b2         == MLKEMEncapKey pqKey
                    if ok1 && ok2
                        then putStrLn "  PASS: serialize/deserialize round-trip all fields" >> pure True
                        else putStrLn "  FAIL: serialize/deserialize round-trip field mismatch" >> pure False

------------------------------------------------------------------------
-- 8. Property: deserializeBundle on random bytes never crashes (500 iters)
------------------------------------------------------------------------

propDeserializeRandomNeverCrashes :: IO Bool
propDeserializeRandomNeverCrashes = go 0 (mkPRNG 12345)
  where
    go :: Int -> PRNG -> IO Bool
    go !i !g
        | i >= 500 = do
            putStrLn "  PASS: deserializeBundle random never crashes (500 iterations)"
            pure True
        | otherwise = do
            let (w, g1) = nextWord32 g
                len = fromIntegral (w `mod` 2000) :: Int
                (bs, g2) = nextBytes len g1
            r <- try (evaluate (deserializeBundle bs)) :: IO (Either SomeException (Maybe PQPreKeyBundle))
            case r of
                Left ex -> do
                    putStrLn $ "  FAIL: deserializeBundle crashed at iteration " ++ show i
                              ++ ": " ++ show ex
                    pure False
                Right _ -> go (i + 1) g2

------------------------------------------------------------------------
-- 9. A reply length prefix claiming 1MB but only 10 bytes ->
--    error not hang
------------------------------------------------------------------------

testRecvBundleHugeLengthPrefix :: IO Bool
testRecvBundleHugeLengthPrefix = do
    (a, b) <- newLoopbackPair "huge-len"
    let tA = AnyTransport a
        tB = AnyTransport b

    -- The reply claims 1 MiB and carries 10 bytes, then end of stream.
    anySend tB (putW32BE (1024 * 1024))
    anySend tB (BS.replicate 10 0x42)
    anySend tB BS.empty

    aliceIK <- genIdentity
    r <- timeout 2000000 (try (handshakeInitiator tA aliceIK) :: IO (Either SomeException ChatSession))
    case r of
        Nothing        -> putStrLn "  FAIL: initiator hung on a huge length prefix (2s timeout)" >> pure False
        Just (Left e)  -> expectHandshakeError "the initiator refuses a 1 MiB reply length"
                              "handshake: the responder's reply exceeds 2096 bytes" e
        Just (Right _) -> putStrLn "  FAIL: initiator should not succeed with 10 bytes for 1MB" >> pure False

------------------------------------------------------------------------
-- 10. Two simultaneous handshakes on separate loopback pairs
--     don't interfere
------------------------------------------------------------------------

testTwoSimultaneousHandshakes :: IO Bool
testTwoSimultaneousHandshakes = do
    (a1, b1) <- newLoopbackPair "sim-hs-1"
    (a2, b2) <- newLoopbackPair "sim-hs-2"

    aliceIK1 <- genIdentity
    aliceIK2 <- genIdentity
    bobIK1   <- genIdentity
    bobIK2   <- genIdentity

    let tA1 = AnyTransport a1; tB1 = AnyTransport b1
        tA2 = AnyTransport a2; tB2 = AnyTransport b2

    -- Run both handshakes concurrently
    done1R <- newEmptyMVar
    done1I <- newEmptyMVar
    done2R <- newEmptyMVar
    done2I <- newEmptyMVar

    -- Handshake 1
    _ <- forkIO $ do
        r <- try (handshakeResponderOpen tB1 bobIK1 (\_ -> pure True)) :: IO (Either SomeException ChatSession)
        putMVar done1R r
    _ <- forkIO $ do
        r <- try (handshakeInitiator tA1 aliceIK1) :: IO (Either SomeException ChatSession)
        putMVar done1I r

    -- Handshake 2
    _ <- forkIO $ do
        r <- try (handshakeResponderOpen tB2 bobIK2 (\_ -> pure True)) :: IO (Either SomeException ChatSession)
        putMVar done2R r
    _ <- forkIO $ do
        r <- try (handshakeInitiator tA2 aliceIK2) :: IO (Either SomeException ChatSession)
        putMVar done2I r

    -- Wait for all four threads (with timeout)
    r <- withTimeout $ do
        r1r <- takeMVar done1R
        r1i <- takeMVar done1I
        r2r <- takeMVar done2R
        r2i <- takeMVar done2I
        pure (r1r, r1i, r2r, r2i)

    case r of
        Nothing -> do
            putStrLn "  FAIL: simultaneous handshakes timed out"
            pure False
        Just (r1r, r1i, r2r, r2i) -> do
            -- Both handshakes must complete on both sides (audit M2: the
            -- former version printed PASS whatever the outcome).
            let hs1ok = isRight r1r && isRight r1i
                hs2ok = isRight r2r && isRight r2i
                verdict = if hs1ok && hs2ok then "PASS" else "FAIL"
            putStrLn $ "  " ++ verdict ++ ": two simultaneous handshakes"
                    ++ " (hs1=" ++ showOutcome hs1ok
                    ++ ", hs2=" ++ showOutcome hs2ok ++ ")"
            pure (hs1ok && hs2ok)

testInitiatorPinMismatchAborts :: IO Bool
testInitiatorPinMismatchAborts = do
    aliceIK   <- genIdentity
    bobIK     <- genIdentity
    malloryIK <- genIdentity
    mBob <- identityFingerprint (ikEd25519Public bobIK) (ikX25519Public bobIK)
    mMal <- identityFingerprint (ikEd25519Public malloryIK) (ikX25519Public malloryIK)
    case (mBob, mMal) of
        (Just bobFp, Just malFp) -> do
            -- Negative: the responder is Bob but the initiator pins Mallory.
            (a1, b1) <- newLoopbackPair "pin-mismatch"
            let tA1 = AnyTransport a1
                tB1 = AnyTransport b1
            _ <- forkIO $ do
                _ <- try (handshakeResponderOpen tB1 bobIK (\_ -> pure True))
                        :: IO (Either SomeException ChatSession)
                pure ()
            rNeg <- withTimeout (try (handshakeInitiatorPinned tA1 aliceIK (Just malFp))
                    :: IO (Either SomeException ChatSession))
            anyClose tA1
            neg <- case rNeg of
                Nothing -> do
                    putStrLn "  FAIL: pinned initiator did not return"
                    pure False
                Just (Left e) -> assertEq "pin mismatch aborts before any key exchange"
                    True (isPinMismatch e)
                Just (Right _) -> do
                    putStrLn "  FAIL: pinned initiator completed with the wrong identity"
                    pure False
            -- Positive: the contact's own fingerprint completes the handshake.
            (a2, b2) <- newLoopbackPair "pin-match"
            let tA2 = AnyTransport a2
                tB2 = AnyTransport b2
            doneR <- newEmptyMVar
            _ <- forkIO $ do
                r <- try (handshakeResponderOpen tB2 bobIK (\_ -> pure True))
                        :: IO (Either SomeException ChatSession)
                putMVar doneR r
            rPos <- withTimeout $ do
                ri <- try (handshakeInitiatorPinned tA2 aliceIK (Just bobFp))
                        :: IO (Either SomeException ChatSession)
                rr <- takeMVar doneR
                pure (ri, rr)
            pos <- case rPos of
                Nothing -> do
                    putStrLn "  FAIL: pinned handshake timed out"
                    pure False
                Just (ri, rr) -> assertEq "correct pin completes both sides"
                    True (isRight ri && isRight rr)
            pure (neg && pos)
        _ -> do
            putStrLn "  FAIL: identity fingerprint computation failed"
            pure False

-- | The handshake rejected its input with exactly this error (the user
-- IOError of its 'fail'); any other exception or message fails, so a crash
-- or a different check cannot pass for the one under test (audit M1).
expectHandshakeError :: String -> String -> SomeException -> IO Bool
expectHandshakeError label expected e = case fromException e of
    Just ioErr | isUserError ioErr && ioeGetErrorString ioErr == expected -> do
        putStrLn ("  PASS: " ++ label)
        pure True
    _ -> do
        putStrLn ("  FAIL: " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show e)
        pure False

-- | The initiator's own abort, not some transport or crypto failure.
isPinMismatch :: SomeException -> Bool
isPinMismatch e = case fromException e of
    Just (PinMismatch _) -> True
    Nothing -> False

-- | Owner decision 2026-12-17 (handshake identity binding, finding P1),
-- version 3: Mallory sits on both legs.  She answers Alice with her own
-- ephemeral key and Bob's bundle with her Ed25519 key in it (prekeys signed
-- again with it), talks to Bob with another ephemeral key, and carries
-- Alice's identity message across, decrypted and encrypted again.  Every
-- message she sends is well formed, so only the transcript binding catches
-- her: both sides must fail key confirmation.
testEd25519SwapDetected :: IO Bool
testEd25519SwapDetected = do
    aliceIK   <- genIdentity
    bobIK     <- genIdentity
    malloryIK <- genIdentity
    (a, mA) <- newLoopbackPair "swap-alice"
    (mB, b) <- newLoopbackPair "swap-bob"
    let tA = AnyTransport a; tMA = AnyTransport mA
        tMB = AnyTransport mB; tB = AnyTransport b
        relay src dst = do
            r <- try (frameOf src) :: IO (Either SomeException BS.ByteString)
            case r of
                Right p | not (BS.null p) -> anySend dst (encodeMessage p) >> relay src dst
                _ -> anyClose dst
        ephemeral = do
            sec <- randomBytes 32
            Just pub <- X25519FFI.x25519 sec X25519FFI.x25519Basepoint
            pure (sec, pub)
    doneB <- newEmptyMVar
    _ <- forkIO $ do
        r <- try (handshakeResponderOpen tB bobIK (\_ -> pure True))
                :: IO (Either SomeException ChatSession)
        anyClose tB
        putMVar doneB r
    _ <- forkIO $ do
        msg1A <- frameOf tMA
        (mSec1, mPub1) <- ephemeral
        knock <- randomBytes 32
        let msg1M = BS.take 5 msg1A <> mPub1 <> knock
        anySend tMB (encodeMessage msg1M)
        msg2B <- frameOf tMB
        Just eeMB <- X25519FFI.x25519 mSec1 (BS.take 32 msg2B)
        (h1MB, k2MB, k3MB) <- hs3Keys msg1M eeMB
        case aeadOpen k2MB h1MB (BS.drop 32 msg2B) >>= deserializeBundle of
            Nothing -> anyClose tMA
            Just bundle -> do
                edSec <- toByteString (ikEd25519Secret malloryIK)
                let malEd = ikEd25519Public malloryIK
                    MLKEMEncapKey pqpk = pqpkbPQPreKey bundle
                spkSig <- Ed25519FFI.ed25519Sign edSec (spkSignedMessage malEd (pqpkbSignedPreKey bundle))
                pqSig <- Ed25519FFI.ed25519Sign edSec (pqKeySignedMessage malEd pqpk)
                let swapped = BS.concat
                        [ BS.singleton bundleVersion
                        , pqpkbIdentityKey bundle, malEd
                        , pqpkbSignedPreKey bundle, spkSig
                        , putW32BE (fromIntegral (BS.length pqpk)), pqpk
                        , pqSig, BS.singleton 0x00 ]
                (mSec2, mPub2) <- ephemeral
                Just eeAM <- X25519FFI.x25519 mSec2 (BS.take 32 (BS.drop 5 msg1A))
                (h1AM, k2AM, k3AM) <- hs3Keys msg1A eeAM
                let msg2M = mPub2 <> aeadSeal k2AM h1AM swapped
                anySend tMA (encodeMessage msg2M)
                h2AM <- SHA256FFI.sha256 (h1AM <> msg2M)
                h2MB <- SHA256FFI.sha256 (h1MB <> msg2B)
                enc3 <- frameOf tMA
                case aeadOpen k3AM h2AM enc3 of
                    Nothing -> anyClose tMB
                    Just payload3 -> do
                        anySend tMB (encodeMessage (aeadSeal k3MB h2MB payload3))
                        _ <- forkIO (relay tMB tMA)
                        relay tMA tMB
    rAlice <- withTimeout (try (handshakeInitiator tA aliceIK)
                :: IO (Either SomeException ChatSession))
    anyClose tA
    anyClose tMB
    rBob <- withTimeout (takeMVar doneB)
    -- Bob checks Alice's confirmation first and refuses; Alice then gets no
    -- confirmation and fails too.
    let bobRefused = case rBob of
            Just (Left e) -> "key confirmation failed" `isInfixOf` show e
            _ -> False
        aliceFailed = case rAlice of
            Just (Left _) -> True
            _ -> False
    assertEq "a man in the middle with a swapped Ed25519 key fails on both sides"
        (True, True) (bobRefused, aliceFailed)

-- | One length-prefixed frame.
frameOf :: AnyTransport -> IO BS.ByteString
frameOf src = do
    lenBs <- anyRecv src 4
    anyRecv src (fromIntegral (getW32BELocal lenBs))

------------------------------------------------------------------------
-- Local helpers
------------------------------------------------------------------------

getW32BELocal :: BS.ByteString -> Word32
getW32BELocal bs =
    (fromIntegral (BS.index bs 0) `shiftL` 24)
    + (fromIntegral (BS.index bs 1) `shiftL` 16)
    + (fromIntegral (BS.index bs 2) `shiftL` 8)
    + fromIntegral (BS.index bs 3)

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _         = False

showOutcome :: Bool -> String
showOutcome True  = "ok"
showOutcome False = "fail"
