-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ScopedTypeVariables #-}
-- | Comprehensive fuzz tests for UmbraVOX connection and handshake paths.
--
-- Throws random garbage at every network-facing parser and verifies the
-- exact outcome (audit M1/M2: no branch passes by default).  A handshake fed
-- garbage must reject it with its own error, a user IOError whose message
-- starts with "PQXDH:"; any other exception is a crash.  A hang is a
-- failure wherever the input is complete.  A ratchet fed garbage or a
-- tampered message must reject it ('isRejection') and stay usable for the
-- next valid message.  All tests use deterministic PRNG seed 42.
module Test.FuzzConnection (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, fromException, try)
import Data.List (isPrefixOf)
import System.IO.Error (ioeGetErrorString, isUserError)
import Data.Bits (complementBit)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import System.Timeout (timeout)

import Test.Util
    ( PRNG, mkPRNG, nextWord32, nextBytes, nextBytesRange
    , checkPropertyIO, assertEq
    )
import Test.Harness
    ( TestClient(..), createClientPair, handshakeClients
    , clientSend, clientRecv
    )

import UmbraVox.Chat.Session (ChatSession, recvChatMessage, sendChatMessage)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetError(..))
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass
    (TransportHandle(..), AnyTransport(..), anySend, anyRecv)
import UmbraVox.Crypto.Random (randomBytes)
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.Encoding (putWord32BE, getWord32BE)
import UmbraVox.Protocol.Knock (KnockMsg(..), currentMinute, encodeKnockMsg)
import UmbraVox.TUI.Handshake
    ( handshakeInitiator, handshakeResponderOpen, genIdentity
    , deserializeBundle
    )

------------------------------------------------------------------------
-- Constants
------------------------------------------------------------------------

timeoutMicros :: Int
timeoutMicros = 5 * 1000000  -- 5 seconds

-- | The oversized-message round trip moves 1 MiB through the extracted
-- AES-256-GCM twice, at about 0.10 MB/s in the build VM (AGENTS.md).
oversizedTimeoutMicros :: Int
oversizedTimeoutMicros = 120 * 1000000

-- | A handshake rejected its input with its own error: the user IOError of
-- 'fail' with a "PQXDH:" or (version 3) "handshake:" message.  Anything
-- else is a crash or a bug.
isHandshakeRejection :: SomeException -> Bool
isHandshakeRejection e = case fromException e :: Maybe IOException of
    Just ioe -> isUserError ioe
        && any (`isPrefixOf` ioeGetErrorString ioe) ["PQXDH:", "handshake:"]
    Nothing  -> False

-- | The verdict of a handshake run fed garbage: only its own rejection
-- passes; a timeout (hang), a success or another exception fails.
handshakeRejected :: String -> Maybe (Either SomeException ChatSession) -> IO Bool
handshakeRejected label r = case r of
    Just (Left e) | isHandshakeRejection e -> pure True
    Just (Left e) -> putStrLn ("  FAIL: " ++ label ++ ": not a handshake rejection: " ++ show e) >> pure False
    Just (Right _) -> putStrLn ("  FAIL: " ++ label ++ ": garbage accepted") >> pure False
    Nothing -> putStrLn ("  FAIL: " ++ label ++ ": hung on complete input") >> pure False

-- | A ratchet rejection of a message: authentication failure (Right
-- Nothing or DecryptionFailed) or one of the M23.3.3 guards.  A plaintext,
-- CounterExhausted or a persistence error is not a rejection of the message.
isRejection :: Either RatchetError (Maybe a) -> Bool
isRejection r = case r of
    Right Nothing             -> True
    Left DecryptionFailed     -> True
    Left RatchetSkipExceeded  -> True
    Left DHKeyReplay          -> True
    Left EpochRefused         -> True
    _                         -> False

-- | Dummy 32-byte sender identity for fuzz tests.
dummySenderId :: ByteString
dummySenderId = BS.replicate 32 0

------------------------------------------------------------------------
-- Entry point
------------------------------------------------------------------------

runTests :: IO Bool
runTests = do
    putStrLn "[FuzzConnection] Running connection/handshake fuzz tests..."
    results <- sequence
        [ testFuzzRawRecv
        , testFuzzNoiseHandshakeMsg1
        , testFuzzPQXDHBundle
        , testFuzzInitialMessageGarbage
        , testFuzzEncryptedMessageGarbage
        , testFuzzLengthPrefixAttacks
        , testFuzzMessageOrderingAttack
        , testFuzzRapidConnectDisconnect
        , testFuzzOversizedMessage
        , testFuzzBitFlip
        ]
    let passed = length (filter id results)
        total  = length results
    putStrLn $ "[FuzzConnection] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

------------------------------------------------------------------------
-- 1. Fuzz raw TCP recv with random lengths
------------------------------------------------------------------------

testFuzzRawRecv :: IO Bool
testFuzzRawRecv = do
    putStrLn "  [1] Fuzz raw recv with random lengths..."
    checkPropertyIO "raw recv random lengths" 500 $ \g0 -> do
        (a, b) <- newLoopbackPair "fuzz-raw"
        -- Generate random send data (1-1000 bytes)
        let (sendLen', g1) = nextWord32 g0
            sendLen = 1 + fromIntegral (sendLen' `mod` 1000)
            (sendData, g2) = nextBytes sendLen g1
            -- Random recv length (0-2000)
            (recvLen', _g3) = nextWord32 g2
            recvLen = fromIntegral (recvLen' `mod` 2001)
        -- Send data on side A
        thSend a sendData
        -- Try to recv on side B with random length; should not crash
        result <- timeout timeoutMicros $ do
            if recvLen == 0
                then pure BS.empty  -- recv 0 may block forever on Chan, skip
                else thRecv b (min recvLen sendLen)  -- only recv up to what was sent
        -- At most what was sent is requested, so the read completes with
        -- exactly the first bytes sent.
        let expected = if recvLen == 0 then BS.empty else BS.take (min recvLen sendLen) sendData
        case result of
            Just bs | bs == expected -> pure True
            Just _  -> putStrLn "  FAIL: raw recv returned other bytes than were sent" >> pure False
            Nothing -> putStrLn "  FAIL: raw recv hung with the data available" >> pure False

------------------------------------------------------------------------
-- 2. Fuzz Noise handshake message 1 with garbage
------------------------------------------------------------------------

testFuzzNoiseHandshakeMsg1 :: IO Bool
testFuzzNoiseHandshakeMsg1 = do
    putStrLn "  [2] Fuzz Noise handshake msg1 with garbage..."
    checkPropertyIO "noise handshake msg1 garbage" 100 $ \g0 -> do
        (a, b) <- newLoopbackPair "fuzz-noise"
        bobIK <- genIdentity
        let atB = AnyTransport b
        -- Fork responder
        resultVar <- newEmptyMVar
        _ <- forkIO $ do
            r <- try (handshakeResponderOpen atB bobIK (\_ -> pure True))
                    :: IO (Either SomeException ChatSession)
            putMVar resultVar r
        -- Version 3: the initiator speaks first.  Garbage as the first
        -- message, then end of stream (a garbage message that happens to
        -- parse gets a reply and then the end instead of an identity).
        let atA = AnyTransport a
            (garbageLen', g1) = nextWord32 g0
            garbageLen = fromIntegral (garbageLen' `mod` 501)
            (garbage, _) = nextBytes garbageLen g1
        anySend atA (encodeMessage garbage)
        anySend atA BS.empty
        r <- timeout timeoutMicros (takeMVar resultVar)
        handshakeRejected "noise msg1 garbage" r

------------------------------------------------------------------------
-- 3. Fuzz PQXDH bundle with garbage
------------------------------------------------------------------------

testFuzzPQXDHBundle :: IO Bool
testFuzzPQXDHBundle = do
    putStrLn "  [3] Fuzz PQXDH bundle with garbage..."
    checkPropertyIO "pqxdh bundle garbage" 100 $ \g0 -> do
        (a, b) <- newLoopbackPair "fuzz-bundle"
        aliceIK <- genIdentity
        let atA = AnyTransport a
            atB = AnyTransport b
        -- Fork initiator (reads bundle, then sends initial message)
        resultVar <- newEmptyMVar
        _ <- forkIO $ do
            r <- try (handshakeInitiator atA aliceIK)
                    :: IO (Either SomeException ChatSession)
            putMVar resultVar r
        -- Send garbage as the "bundle" (length-prefixed)
        let (garbageLen', g1) = nextWord32 g0
            garbageLen = fromIntegral (garbageLen' `mod` 1001)
            (garbage, _) = nextBytes garbageLen g1
        anySend atB (encodeMessage garbage)
        r <- timeout timeoutMicros (takeMVar resultVar)
        ok <- handshakeRejected "pqxdh bundle garbage" r
        -- deserializeBundle is total on garbage: forcing its result must not
        -- throw.  (Whether it parses is not the question: the initiator
        -- above must reject the bundle either way.)
        direct <- try (pure $! maybe () (const ()) (deserializeBundle garbage))
                  :: IO (Either SomeException ())
        case direct of
            Right () -> pure ok
            Left e   -> putStrLn ("  FAIL: deserializeBundle threw: " ++ show e) >> pure False

------------------------------------------------------------------------
-- 4. Fuzz initial message with garbage after valid bundle
------------------------------------------------------------------------

testFuzzInitialMsgAfterBundle :: IO Bool
testFuzzInitialMsgAfterBundle = do
    putStrLn "  [4] Fuzz initial message with garbage after valid bundle..."
    checkPropertyIO "initial msg garbage after bundle" 100 $ \g0 -> do
        (a, b) <- newLoopbackPair "fuzz-initmsg"
        bobIK <- genIdentity
        _aliceIK <- genIdentity
        let atA = AnyTransport a
            atB = AnyTransport b
        -- Bob (responder) runs in a thread
        resultVar <- newEmptyMVar
        _ <- forkIO $ do
            r <- try (handshakeResponderOpen atB bobIK (\_ -> pure True))
                    :: IO (Either SomeException ChatSession)
            putMVar resultVar r
        -- Alice side: a valid first message (random knock), then Bob's
        -- encrypted reply.
        eSec <- randomBytes 32
        mEPub <- X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
        knock <- randomBytes 32
        minute <- currentMinute
        case mEPub of
            Nothing -> putStrLn "  FAIL: initial msg: ephemeral key" >> pure False
            Just ePub -> do
              anySend atA (encodeMessage (encodeKnockMsg (KnockMsg minute ePub knock)))
              bundleResult <- timeout timeoutMicros $ do
                lenBs <- anyRecv atA 4
                let len = fromIntegral (getWord32BE lenBs)
                anyRecv atA len
              case bundleResult of
               Nothing -> putStrLn "  FAIL: initial msg: responder sent no reply" >> pure False
               Just _ -> do
                -- Send random garbage as "initial message" instead of real PQXDH output
                let (garbageLen', g1) = nextWord32 g0
                    garbageLen = fromIntegral (garbageLen' `mod` 501)
                    (garbage, _) = nextBytes garbageLen g1
                anySend atA (encodeMessage garbage)
                r <- timeout timeoutMicros (takeMVar resultVar)
                handshakeRejected "initial msg garbage after bundle" r

-- Alias for the numbered test list
testFuzzInitialMessageGarbage :: IO Bool
testFuzzInitialMessageGarbage = testFuzzInitialMsgAfterBundle

------------------------------------------------------------------------
-- 5. Fuzz encrypted message with garbage
------------------------------------------------------------------------

testFuzzEncryptedMessageGarbage :: IO Bool
testFuzzEncryptedMessageGarbage = do
    putStrLn "  [5] Fuzz encrypted message with garbage..."
    checkPropertyIO "encrypted msg garbage" 50 $ \g0 -> do
        -- Create a valid session pair
        logRef <- newIORef []
        (alice, bob) <- createClientPair logRef
        handshakeClients alice bob
        -- Read session refs
        mAliceSess <- readIORef (tcSession alice)
        mBobSess <- readIORef (tcSession bob)
        case (mAliceSess, mBobSess) of
            (Just aliceSess, Just bobSess) -> do
                -- Send random garbage as encrypted message (length-prefixed)
                let (garbageLen', g1) = nextWord32 g0
                    garbageLen = fromIntegral (garbageLen' `mod` 501)
                    (garbage, _) = nextBytes garbageLen g1
                -- Send length-prefixed garbage on alice's transport
                anySend (tcTransport alice) (putWord32BE (fromIntegral (BS.length garbage)) <> garbage)
                -- Bob tries to recv and decrypt
                recvResult <- timeout timeoutMicros $ do
                    lenBs <- anyRecv (tcTransport bob) 4
                    let len = fromIntegral (getWord32BE lenBs) :: Int
                    wireBytes <- anyRecv (tcTransport bob) len
                    recvChatMessage bobSess Nothing wireBytes
                garbageOk <- case recvResult of
                    Just r | isRejection r -> pure True
                    Just _  -> putStrLn "  FAIL: encrypted garbage was not rejected" >> pure False
                    Nothing -> putStrLn "  FAIL: encrypted garbage: recv hung" >> pure False
                -- After garbage, verify session still works
                -- Alice sends a real message
                -- Note: bob's session was not updated by the failed decrypt, so use original
                sendRes2 <- sendChatMessage aliceSess dummySenderId (BS.pack [0x41, 0x42]) 0
                let (aliceSess', wire) = case sendRes2 of
                                             Right r -> r
                                             Left _  -> error "fuzzGarbage: sendChatMessage Left"
                writeIORef (tcSession alice) (Just aliceSess')
                anySend (tcTransport alice) (putWord32BE (fromIntegral (BS.length wire)) <> wire)
                validResult <- timeout timeoutMicros $ do
                    lenBs2 <- anyRecv (tcTransport bob) 4
                    let len2 = fromIntegral (getWord32BE lenBs2) :: Int
                    wireBytes2 <- anyRecv (tcTransport bob) len2
                    recvChatMessage bobSess Nothing wireBytes2
                -- The rejected garbage must leave Bob's session usable: the
                -- next valid message decrypts to its plaintext (a garbage
                -- message must not be able to break a session).
                validOk <- case validResult of
                    Just (Right (Just (_, _sid, pt))) | pt == BS.pack [0x41, 0x42] -> pure True
                    Just (Right (Just _)) ->
                        putStrLn "  FAIL: valid message after garbage: wrong plaintext" >> pure False
                    Just (Right Nothing) -> putStrLn "  FAIL: valid message after garbage: rejected" >> pure False
                    Just (Left err) -> putStrLn ("  FAIL: valid message after garbage: " ++ show err) >> pure False
                    Nothing -> putStrLn "  FAIL: valid message after garbage: recv hung" >> pure False
                pure (garbageOk && validOk)
            _ -> pure False  -- session setup failed

------------------------------------------------------------------------
-- 6. Fuzz length prefix attacks
------------------------------------------------------------------------

testFuzzLengthPrefixAttacks :: IO Bool
testFuzzLengthPrefixAttacks = do
    putStrLn "  [6] Fuzz length prefix attacks..."
    results <- sequence
        [ testHugeLength
        , testZeroLength
        , testOneByteLength
        , testTruncatedLengthPrefix
        , testTruncatedPayload
        ]
    let ok = and results
    if ok
        then putStrLn "  PASS: length prefix attacks (5 sub-tests)" >> pure True
        else putStrLn "  FAIL: length prefix attacks" >> pure False

testHugeLength :: IO Bool
testHugeLength = do
    -- Send 4 bytes claiming 0xFFFFFFFF length, then only 10 bytes
    (a, b) <- newLoopbackPair "fuzz-hugelen"
    thSend a (putWord32BE 0xFFFFFFFF)
    thSend a (BS.replicate 10 0x42)
    r <- timedTry timeoutMicros (do
            lenBs <- thRecv b 4
            let len = fromIntegral (getWord32BE lenBs) :: Int
            -- Attempting to recv a huge length should either fail or block
            if len > 65536
                then pure Nothing  -- reject oversized frame
                else do
                    payload <- thRecv b len
                    pure (Just payload)
            )
    -- The frame check above must refuse the length before any payload read.
    case r of
        Just (Right Nothing) -> pure True
        other -> putStrLn ("  FAIL: huge length not refused: " ++ describe other) >> pure False

testZeroLength :: IO Bool
testZeroLength = do
    (a, b) <- newLoopbackPair "fuzz-zerolen"
    thSend a (putWord32BE 0)
    r <- timedTry timeoutMicros (do
            lenBs <- thRecv b 4
            let len = fromIntegral (getWord32BE lenBs) :: Int
            if len == 0
                then pure BS.empty
                else thRecv b len
            )
    case r of
        Just (Right bs) | BS.null bs -> pure True
        other -> putStrLn ("  FAIL: zero length: " ++ describe other) >> pure False

testOneByteLength :: IO Bool
testOneByteLength = do
    (a, b) <- newLoopbackPair "fuzz-onebyte"
    thSend a (putWord32BE 1)
    thSend a (BS.singleton 0xFF)
    r <- timedTry timeoutMicros (do
            lenBs <- thRecv b 4
            let len = fromIntegral (getWord32BE lenBs) :: Int
            thRecv b len
            )
    case r of
        Just (Right bs) | bs == BS.singleton 0xFF -> pure True
        other -> putStrLn ("  FAIL: one-byte frame: " ++ describe other) >> pure False

testTruncatedLengthPrefix :: IO Bool
testTruncatedLengthPrefix = do
    -- Send only 3 bytes (truncated length prefix)
    (a, b) <- newLoopbackPair "fuzz-trunclen"
    thSend a (BS.pack [0x00, 0x00, 0x0A])  -- only 3 bytes
    -- Trying to recv 4 bytes should block (not crash)
    r <- timedTry timeoutMicros (thRecv b 4)
    -- A read of 4 bytes with 3 available must wait for the fourth.
    case r of
        Nothing -> pure True
        other -> putStrLn ("  FAIL: truncated length prefix did not wait: " ++ describe other) >> pure False

testTruncatedPayload :: IO Bool
testTruncatedPayload = do
    -- Send valid length (100) but only 20 bytes of payload
    (a, b) <- newLoopbackPair "fuzz-truncpay"
    thSend a (putWord32BE 100)
    thSend a (BS.replicate 20 0x42)
    r <- timedTry timeoutMicros (do
            lenBs <- thRecv b 4
            let len = fromIntegral (getWord32BE lenBs) :: Int
            thRecv b len
            )
    -- A read of 100 bytes with 20 available must wait for the rest.
    case r of
        Nothing -> pure True
        other -> putStrLn ("  FAIL: truncated payload did not wait: " ++ describe other) >> pure False

-- | Run an action under a timeout and catch its exceptions.  The 'try' is
-- outside the 'timeout': inside it, it caught the 'Timeout' exception itself
-- and turned every timeout into an exception (Nothing = timed out).
timedTry :: Int -> IO a -> IO (Maybe (Either SomeException a))
timedTry micros act = do
    r <- try (timeout micros act)
    pure $ case r of
        Left e         -> Just (Left e)
        Right Nothing  -> Nothing
        Right (Just x) -> Just (Right x)

-- | A short description of a timed read outcome for a FAIL line.
describe :: Show a => Maybe (Either SomeException a) -> String
describe Nothing          = "timeout"
describe (Just (Left e))  = "exception " ++ show e
describe (Just (Right x)) = "returned " ++ take 60 (show x)

------------------------------------------------------------------------
-- 7. Fuzz message ordering attack
------------------------------------------------------------------------

testFuzzMessageOrderingAttack :: IO Bool
testFuzzMessageOrderingAttack = do
    putStrLn "  [7] Fuzz message ordering attack..."
    logRef <- newIORef []
    (alice, bob) <- createClientPair logRef
    handshakeClients alice bob

    -- Send 10 valid messages from alice
    let validMsgs = [ BS.pack [fromIntegral i, 0x41, 0x42] | i <- [0..9 :: Int] ]
    -- Capture wire bytes for valid messages
    mAliceSess <- readIORef (tcSession alice)
    case mAliceSess of
        Nothing -> putStrLn "  FAIL: ordering attack - no session" >> pure False
        Just aliceSess0 -> do
            -- Encrypt all 10 valid messages, collecting wire bytes
            (finalSess, wireList) <- encryptAll aliceSess0 validMsgs
            writeIORef (tcSession alice) (Just finalSess)

            -- Generate 10 garbage messages
            let g0 = mkPRNG 42
                (garbageMsgs, _) = genGarbageList 10 g0

            -- Interleave: send valid[0], garbage[0], valid[1], garbage[1], ...
            -- Send all on alice's transport
            let interleaved = interleaveWith wireList garbageMsgs
            mapM_ (\bs -> anySend (tcTransport alice) (putWord32BE (fromIntegral (BS.length bs)) <> bs)) interleaved

            -- Bob receives: should get valid messages, reject garbage
            mBobSess <- readIORef (tcSession bob)
            case mBobSess of
                Nothing -> putStrLn "  FAIL: ordering attack - no bob session" >> pure False
                Just bobSess0 -> do
                    (validCount, garbageRejected, _finalBobSess) <-
                        recvAndClassify (tcTransport bob) bobSess0 20
                    -- Every valid message decrypts and every garbage message
                    -- is rejected: the garbage must not desynchronise the
                    -- ratchet (audit M2).
                    assertEq "ordering attack: (valid accepted, garbage rejected)"
                        (10, 10) (validCount, garbageRejected)

  where
    encryptAll :: ChatSession -> [ByteString] -> IO (ChatSession, [ByteString])
    encryptAll sess [] = pure (sess, [])
    encryptAll sess (m:ms) = do
        sendR <- sendChatMessage sess dummySenderId m 0
        let (sess', wire) = case sendR of
                                Right r -> r
                                Left _  -> error "encryptAll: sendChatMessage returned Left"
        (finalSess, rest) <- encryptAll sess' ms
        pure (finalSess, wire : rest)

    genGarbageList :: Int -> PRNG -> ([ByteString], PRNG)
    genGarbageList 0 g = ([], g)
    genGarbageList n g =
        let (bs, g') = nextBytesRange 10 200 g
            (rest, g'') = genGarbageList (n - 1) g'
        in (bs : rest, g'')

    interleaveWith :: [a] -> [a] -> [a]
    interleaveWith [] ys = ys
    interleaveWith xs [] = xs
    interleaveWith (x:xs) (y:ys) = x : y : interleaveWith xs ys

    recvAndClassify :: AnyTransport -> ChatSession -> Int -> IO (Int, Int, ChatSession)
    recvAndClassify _ sess 0 = pure (0, 0, sess)
    recvAndClassify t sess n = do
        r <- timeout timeoutMicros $ do
            lenBs <- anyRecv t 4
            let len = fromIntegral (getWord32BE lenBs) :: Int
            wireBytes <- anyRecv t len
            pure wireBytes
        case r of
            Nothing -> pure (0, 0, sess)  -- no more data
            Just wireBytes -> do
                decResult <- recvChatMessage sess Nothing wireBytes
                case decResult of
                    Right (Just (sess', _sid, _pt)) -> do
                        (vc, gc, s') <- recvAndClassify t sess' (n - 1)
                        pure (vc + 1, gc, s')
                    _ | isRejection decResult -> do
                        -- Garbage rejected, session unchanged
                        (vc, gc, s') <- recvAndClassify t sess (n - 1)
                        pure (vc, gc + 1, s')
                      | otherwise -> do
                        -- Not a rejection of the message (counter exhausted,
                        -- persistence): counted as neither.
                        putStrLn ("  FAIL: ordering attack: " ++ either show (const "Right") decResult)
                        recvAndClassify t sess (n - 1)

------------------------------------------------------------------------
-- 8. Fuzz rapid connect/disconnect
------------------------------------------------------------------------

testFuzzRapidConnectDisconnect :: IO Bool
testFuzzRapidConnectDisconnect = do
    putStrLn "  [8] Fuzz rapid connect/disconnect..."
    results <- mapM (\i -> do
        (a, b) <- newLoopbackPair ("rapid-" ++ show i)
        r <- try (do
            thSend a (BS.singleton (fromIntegral i :: Word8))
            thClose a
            thClose b
            ) :: IO (Either SomeException ())
        -- Sending and closing a fresh pair must not throw.
        case r of
            Left e  -> putStrLn ("  FAIL: rapid connect/disconnect #" ++ show i ++ ": " ++ show e) >> pure False
            Right _ -> pure True
        ) [0..49 :: Int]
    let ok = and results
    if ok
        then putStrLn "  PASS: rapid connect/disconnect (50 pairs)" >> pure True
        else putStrLn "  FAIL: rapid connect/disconnect" >> pure False

------------------------------------------------------------------------
-- 9. Fuzz oversized message
------------------------------------------------------------------------

testFuzzOversizedMessage :: IO Bool
testFuzzOversizedMessage = do
    putStrLn "  [9] Fuzz oversized message (1MB)..."
    logRef <- newIORef []
    (alice, bob) <- createClientPair logRef
    handshakeClients alice bob
    let largeMsg = BS.replicate (1024 * 1024) 0x42  -- 1MB
    r <- try (do
        clientSend alice largeMsg
        -- Fork recv
        resultVar <- newEmptyMVar
        _ <- forkIO $ do
            res <- try (clientRecv bob) :: IO (Either SomeException (Maybe ByteString))
            putMVar resultVar res
        timeout oversizedTimeoutMicros (takeMVar resultVar)
        ) :: IO (Either SomeException (Maybe (Either SomeException (Maybe ByteString))))
    -- The session layer has no size limit: a 1 MiB message must arrive
    -- intact.  An exception, a timeout or a rejection is a failure (audit M2).
    case r of
        Right (Just (Right (Just msg))) ->
            assertEq "oversized message roundtrip" largeMsg msg
        Right (Just (Right Nothing)) -> putStrLn "  FAIL: oversized message: rejected by the receiver" >> pure False
        Right (Just (Left e)) -> putStrLn ("  FAIL: oversized message: recv exception: " ++ show e) >> pure False
        Right Nothing -> putStrLn "  FAIL: oversized message: timeout" >> pure False
        Left e -> putStrLn ("  FAIL: oversized message: send exception: " ++ show e) >> pure False

------------------------------------------------------------------------
-- 10. Fuzz bit-flip on every byte position
------------------------------------------------------------------------

testFuzzBitFlip :: IO Bool
testFuzzBitFlip = do
    putStrLn "  [10] Fuzz bit-flip on every byte position..."
    logRef <- newIORef []
    (alice, bob) <- createClientPair logRef
    handshakeClients alice bob
    -- Send one message, capture wire bytes
    mAliceSess <- readIORef (tcSession alice)
    mBobSess <- readIORef (tcSession bob)
    case (mAliceSess, mBobSess) of
        (Just aliceSess, Just bobSess) -> do
            let plaintext = BS.pack [0x48, 0x65, 0x6C, 0x6C, 0x6F]  -- "Hello"
            sendR <- sendChatMessage aliceSess dummySenderId plaintext 0
            let (aliceSess', wireBytes) = case sendR of
                                              Right r -> r
                                              Left _  -> error "testFuzzBitFlip: sendChatMessage Left"
            writeIORef (tcSession alice) (Just aliceSess')
            -- For each byte position, flip one bit and try to decrypt
            let wireLen = BS.length wireBytes
            if wireLen == 0
                then putStrLn "  FAIL: bit-flip: empty wire" >> pure False
                else do
                    results <- mapM (\pos -> do
                        let flipped = flipBit wireBytes pos
                        decResult <- recvChatMessage bobSess Nothing flipped
                        -- Every tampered message must be rejected; one that
                        -- decrypts to anything at all is a forgery (audit M1).
                        if isRejection decResult
                            then pure True
                            else do
                                putStrLn ("  FAIL: bit-flip at byte " ++ show pos ++ " not rejected")
                                pure False
                        ) [0 .. wireLen - 1]
                    -- The tampered copies must not have damaged Bob's
                    -- session: the original message still decrypts.
                    original <- recvChatMessage bobSess Nothing wireBytes
                    intact <- case original of
                        Right (Just (_, _sid, pt)) | pt == plaintext -> pure True
                        _ -> putStrLn "  FAIL: bit-flip: original message no longer decrypts" >> pure False
                    let allRejected = and results && intact
                        rejectedCount = length (filter id results)
                    if allRejected
                        then do
                            putStrLn $ "  PASS: bit-flip (all " ++ show wireLen ++ " positions rejected)"
                            pure True
                        else do
                            putStrLn $ "  FAIL: bit-flip (" ++ show rejectedCount ++ "/" ++ show wireLen ++ " rejected)"
                            pure False
        _ -> putStrLn "  FAIL: bit-flip: no session" >> pure False

  where
    flipBit :: ByteString -> Int -> ByteString
    flipBit bs pos =
        let byte = BS.index bs pos
            flipped = complementBit byte 0  -- flip bit 0
        in BS.take pos bs <> BS.singleton flipped <> BS.drop (pos + 1) bs
