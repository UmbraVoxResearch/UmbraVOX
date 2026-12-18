-- SPDX-License-Identifier: Apache-2.0
-- | Live SOCKS5 proxy transport test (F4.3).
--
-- Finding: SOCKS5 transport was implemented but had no test coverage.
-- Vulnerability: Handshake, CONNECT, and data relay bugs could go undetected.
-- Fix: Loopback test spawns microsocks proxy, connects through it to a local
--   echo server, and verifies round-trip data delivery.
-- Verified: Round-trip through SOCKS5 proxy on localhost.
--
-- Requires `microsocks` in PATH (the dev VM image provides it, nix/tiers/dev.nix).
-- A missing proxy is a failure (audit M8: it used to be a SKIP that passed).
module Test.Network.Socks5Live (runTests) where

import Control.Concurrent (forkIO, threadDelay, killThread)
import Control.Exception (SomeException, bracket, catch, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Process (createProcess, proc, terminateProcess, waitForProcess)

import Test.Util
import UmbraVox.Network.Transport.Socks5 (socks5Connect)
import UmbraVox.Network.TransportClass (TransportHandle(..))

runTests :: IO Bool
runTests = do
    putStrLn "[SOCKS5-Live] Running SOCKS5 proxy loopback tests..."
    available <- microsocksAvailable
    if not available
        then do
            putStrLn "  FAIL: microsocks not found in PATH (the dev VM image provides it)"
            putStrLn "[SOCKS5-Live] 0/2 passed (proxy missing)."
            pure False
        else do
            results <- sequence
                [ testSocks5RoundTrip
                , testSocks5ExactBytes
                ]
            let passed = length (filter id results)
                total  = length results
            putStrLn $ "[SOCKS5-Live] " ++ show passed ++ "/" ++ show total ++ " passed."
            pure (and results)

-- | Check if microsocks is available.
microsocksAvailable :: IO Bool
microsocksAvailable = do
    result <- try go :: IO (Either SomeException Bool)
    case result of
        Left _  -> pure False
        Right b -> pure b
  where
    go = do
        (_, _, _, ph) <- createProcess (proc "microsocks" ["--help"])
        _ <- waitForProcess ph
        pure True

-- | Start microsocks on a given port, returning a cleanup action.
withMicrosocks :: Int -> IO a -> IO a
withMicrosocks port action = do
    (_, _, _, ph) <- createProcess (proc "microsocks" ["-p", show port])
    -- Finding (full ./uv test 2026-12-18): a fixed 200 ms wait for the
    -- proxy to bind was too short under load ("Connection refused").  The
    -- test now waits until the port accepts, at most 10 s; a proxy that
    -- never binds still fails the test.
    ready <- waitForListener port 200
    if ready then pure () else do
        terminateProcess ph >> void (waitForProcess ph)
        ioError (userError ("microsocks did not listen on port " ++ show port ++ " within 10 s"))
    -- Wait for the proxy to exit: the next test binds the same port, and a
    -- proxy still closing made it fail with "Address already in use"
    -- (finding 2026-12-17, full ./uv test).
    action `finally_` (terminateProcess ph >> void (waitForProcess ph))
  where
    finally_ act cleanup = do
        r <- act `catch` \(e :: SomeException) -> cleanup >> ioError (userError (show e))
        _ <- cleanup
        pure r

-- | Whether something accepts on 127.0.0.1:@port@ within @tries@ x 50 ms.
waitForListener :: Int -> Int -> IO Bool
waitForListener _ 0 = pure False
waitForListener port tries = do
    r <- try probe :: IO (Either SomeException ())
    case r of
        Right () -> pure True
        Left _ -> threadDelay 50000 >> waitForListener port (tries - 1)
  where
    probe = do
        addrs <- NS.getAddrInfo (Just NS.defaultHints { NS.addrSocketType = NS.Stream })
                    (Just "127.0.0.1") (Just (show port))
        case addrs of
            [] -> ioError (userError "no address")
            (addr : _) -> bracket (NS.openSocket addr) NS.close (\s -> NS.connect s (NS.addrAddress addr))

-- | Start a TCP echo server on a given port, returning cleanup action.
withEchoServer :: Int -> IO a -> IO a
withEchoServer port action = bracket startEcho stopEcho (const action)
  where
    startEcho = do
        let hints = NS.defaultHints { NS.addrSocketType = NS.Stream, NS.addrFlags = [NS.AI_PASSIVE] }
        addrs <- NS.getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
        case addrs of
            [] -> ioError (userError "no address for echo server")
            (addr:_) -> do
                sock <- NS.openSocket addr
                NS.setSocketOption sock NS.ReuseAddr 1
                NS.bind sock (NS.addrAddress addr)
                NS.listen sock 1
                tid <- forkIO $ echoLoop sock
                pure (sock, tid)
    stopEcho (sock, tid) = do
        killThread tid
        NS.close sock `catch` \(_ :: SomeException) -> pure ()
    echoLoop sock = do
        (client, _) <- NS.accept sock
        _ <- forkIO $ do
            let go = do
                    bs <- NSB.recv client 4096
                    if BS.null bs then NS.close client
                    else NSB.sendAll client bs >> go
            go `catch` \(_ :: SomeException) -> NS.close client `catch` \(_ :: SomeException) -> pure ()
        echoLoop sock
      `catch` \(_ :: SomeException) -> pure ()

proxyPort, echoPort :: Int
proxyPort = 11080
echoPort  = 11999

-- | Test 1: round-trip through SOCKS5 proxy.
testSocks5RoundTrip :: IO Bool
testSocks5RoundTrip =
    withMicrosocks proxyPort $
    withEchoServer echoPort $ do
        t <- socks5Connect ("127.0.0.1", proxyPort) "127.0.0.1" echoPort
        let msg = strToBS "hello socks5"
        thSend t msg
        reply <- thRecv t (BS.length msg)
        thClose t
        assertEq "SOCKS5 round-trip through proxy" msg reply

-- | Test 2: verify exact bytes preserved through proxy.
testSocks5ExactBytes :: IO Bool
testSocks5ExactBytes =
    withMicrosocks proxyPort $
    withEchoServer echoPort $ do
        t <- socks5Connect ("127.0.0.1", proxyPort) "127.0.0.1" echoPort
        let msg = BS.pack [0x00, 0xFF, 0x80, 0x01, 0xFE, 0x7F, 0xDE, 0xAD]
        thSend t msg
        reply <- thRecv t (BS.length msg)
        thClose t
        assertEq "SOCKS5 exact bytes through proxy" msg reply
