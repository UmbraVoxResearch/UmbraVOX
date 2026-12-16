-- SPDX-License-Identifier: Apache-2.0
-- | UDP transport loopback test suite (F4.1).
--
-- Finding: UDP transport reliability layer (seq/ACK/retransmit) was
--   implemented but had no dedicated test coverage.
-- Vulnerability: Reliability bugs (lost ACKs, reordering, buffer overflow)
--   could cause message loss or corruption without detection.
-- Fix: Loopback tests verify round-trip delivery, multi-message ordering,
--   and exact byte preservation over the UDP reliability layer.
-- Verified: All tests pass on localhost loopback.
--
-- D5 (2026-12-15): a send to a peer that never acknowledges blocked
-- forever and a closed transport's receive loop spun; the last two tests
-- check that the send now fails within its bound and that a read after
-- close returns.  Each runs the call in its own thread and waits with a
-- deadline here, because a hang must be a named failure, not a stall.
--
-- D5 (2026-12-16): the round-trip tests used to close the listening socket
-- from the test thread while the server transport's receive loop still read
-- it, and to stop the server thread with a fixed delay.  The listening
-- socket now belongs to the server transport once 'udpAccept' returns, the
-- server thread closes it with 'thClose', and the test waits for the server
-- thread (bounded) and counts its result.  Two more tests: twenty round
-- trips on one port in a row, and 'thClose' returning with the port free.
--
-- Synchronization: the listening socket is bound before the server thread
-- starts, so a datagram the client sends before 'udpAccept' runs waits in
-- the kernel; no delay is needed.
module Test.Network.UDP (runTests) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, finally, try)
import Control.Monad (void)
import System.Timeout (timeout)
import qualified Data.ByteString as BS
import qualified Network.Socket as NS

import Test.Util
import UmbraVox.Network.Transport.UDP
    ( UDPTransport
    , udpConnect
    , udpListen
    , udpAccept
    )
import UmbraVox.Network.TransportClass (TransportHandle(..))

runTests :: IO Bool
runTests = do
    putStrLn "[UDP] Running UDP transport loopback tests..."
    results <- sequence
        [ testUDPLoopbackRoundTrip
        , testUDPExactBytes
        , testUDPMultipleMessages
        , testUDPLargePayload
        , testUDPMutePeerFails
        , testUDPRecvAfterClose
        , testUDPRoundTripsInARow
        , testUDPClosedPortIsFree
        ]
    let passed = length (filter id results)
        total  = length results
    putStrLn $ "[UDP] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

-- | Pick a high ephemeral port unlikely to conflict.
testPort :: Int
testPort = 19876

-- | Run one exchange: a server thread accepts on a fresh listening socket on
-- @port@ and runs @serve@, then closes its transport (which closes the
-- listening socket); the client side runs in this thread and returns what it
-- received.  The server must finish within 10 s and its part must succeed;
-- a late server is stopped.  Nothing means the exchange failed.
exchange :: Int -> (UDPTransport -> IO ()) -> (UDPTransport -> IO a) -> IO (Maybe a)
exchange port serve clientSide = do
    listenSock <- udpListen port
    done <- newEmptyMVar
    tid <- forkIO $ do
        r <- try (udpAccept listenSock)
        ok <- case r of
            Left (_ :: SomeException) -> do
                NS.close listenSock `catch` \(_ :: SomeException) -> pure ()
                pure False
            Right server -> do
                s <- try (serve server)
                thClose server
                pure (either (\(_ :: SomeException) -> False) (const True) s)
        putMVar done ok
    got <- finishesWithin 10000000 $ do
        client <- udpConnect "127.0.0.1" port
        clientSide client `finally` thClose client
    served <- timeout 10000000 (takeMVar done)
    case served of
        -- the kill reaches the server thread's 'try'; it then closes its
        -- socket itself, so this thread never closes a socket in use
        Nothing -> killThread tid >> void (timeout 5000000 (takeMVar done))
        Just _ -> pure ()
    pure $ case (got, served) of
        (Just (Right x), Just True) -> Just x
        _ -> Nothing

-- | Echo @n@ messages of @len@ bytes.
echo :: Int -> Int -> UDPTransport -> IO ()
echo n len server = mapM_ (const (thRecv server len >>= thSend server)) [1 .. n]

-- | Test 1: send a message from client to server and back.
testUDPLoopbackRoundTrip :: IO Bool
testUDPLoopbackRoundTrip = do
    let msg = strToBS "hello udp"
    r <- exchange testPort (echo 1 9) $ \client -> thSend client msg >> thRecv client 9
    assertEq "UDP loopback round-trip" (Just msg) r

-- | Test 2: verify exact bytes are preserved.
testUDPExactBytes :: IO Bool
testUDPExactBytes = do
    let msg = BS.pack [0x00, 0xFF, 0x80, 0x01, 0xFE, 0x7F]
    r <- exchange testPort (echo 1 (BS.length msg)) $ \client ->
        thSend client msg >> thRecv client (BS.length msg)
    assertEq "UDP exact bytes preserved" (Just msg) r

-- | Test 3: send multiple messages in sequence, verify ordering.
testUDPMultipleMessages :: IO Bool
testUDPMultipleMessages = do
    let msgs = [ strToBS (show i ++ "msg") | i <- [1..5 :: Int] ]
        padded = [ BS.take 4 (m <> BS.replicate 4 0x20) | m <- msgs ]
    r <- exchange testPort (echo 5 4) $ \client -> do
        mapM_ (thSend client) padded
        mapM (\_ -> thRecv client 4) padded
    assertEq "UDP multiple messages in order" (Just padded) r

-- | Test 4: send a larger payload (1KB).
testUDPLargePayload :: IO Bool
testUDPLargePayload = do
    let msg = BS.replicate 1024 0xAB
    r <- exchange testPort (echo 1 1024) $ \client -> thSend client msg >> thRecv client 1024
    assertEq "UDP large payload (1KB) round-trip" (Just msg) r

-- | Test 7: twenty exchanges on one port in a row, each with fresh sockets
-- (descriptor numbers are reused from one to the next, the D5 condition).
testUDPRoundTripsInARow :: IO Bool
testUDPRoundTripsInARow = do
    rs <- mapM (\i -> do
        let msg = strToBS (show (1000 + i :: Int))
        r <- exchange 19879 (echo 1 4) $ \client -> thSend client msg >> thRecv client 4
        pure (r == Just msg)) [1 .. 20]
    assertEq "UDP 20 round trips on one port in a row" 20 (length (filter id rs))

-- | Test 8: 'thClose' returns with the socket closed: the port can be bound
-- again at once by a socket without SO_REUSEADDR.
testUDPClosedPortIsFree :: IO Bool
testUDPClosedPortIsFree = do
    r <- exchange 19880 (echo 1 2) $ \client -> thSend client (strToBS "hi") >> thRecv client 2
    bound <- try $ do
        addr : _ <- NS.getAddrInfo
            (Just NS.defaultHints { NS.addrFlags = [NS.AI_PASSIVE], NS.addrSocketType = NS.Datagram
                                  , NS.addrFamily = NS.AF_INET })
            (Just "127.0.0.1") (Just "19880")
        sock <- NS.openSocket addr
        NS.bind sock (NS.addrAddress addr) `finally` NS.close sock
    assertEq "UDP port free after thClose" (Just (strToBS "hi"), "bound" :: String)
        (r, either (\(_ :: SomeException) -> "in use") (const "bound") bound)

-- | Run an action in its own thread and wait for it here, at most @us@
-- microseconds.  Nothing means it did not finish.
finishesWithin :: Int -> IO a -> IO (Maybe (Either SomeException a))
finishesWithin us act = do
    box <- newEmptyMVar
    _ <- forkIO (try act >>= putMVar box)
    timeout us (takeMVar box)

-- | Test 5: a send to a bound peer that never acknowledges fails with an
-- error inside its retransmission bound (about 3.2 s) instead of blocking.
testUDPMutePeerFails :: IO Bool
testUDPMutePeerFails = do
    mute <- udpListen 19877
    client <- udpConnect "127.0.0.1" 19877
    r <- finishesWithin 10000000 (thSend client (strToBS "ping"))
        `finally` (thClose client >> NS.close mute)
    assertEq "UDP send to a mute peer fails within its bound"
        "failed" (outcome r)
  where
    outcome :: Maybe (Either SomeException ()) -> String
    outcome Nothing = "hung"
    outcome (Just (Left _)) = "failed"
    outcome (Just (Right ())) = "returned without acknowledgement"

-- | Test 6: a read on a closed transport returns (the receive loop ends and
-- wakes the reader) instead of blocking.
testUDPRecvAfterClose :: IO Bool
testUDPRecvAfterClose = do
    client <- udpConnect "127.0.0.1" 19878
    thClose client
    r <- finishesWithin 2000000 (thRecv client 5)
    assertEq "UDP read after close returns empty"
        "returned empty" (outcome r)
  where
    outcome :: Maybe (Either SomeException BS.ByteString) -> String
    outcome Nothing = "hung"
    outcome (Just (Left _)) = "threw"
    outcome (Just (Right bs)) | BS.null bs = "returned empty"
                              | otherwise = "returned data"
