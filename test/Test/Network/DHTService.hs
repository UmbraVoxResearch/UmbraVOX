-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the running DHT node (DHT-NET M24.4.1 / M24.4.7):
-- address and bootstrap-spec parsing, hex codec, service lifecycle
-- (fail-closed configuration, idempotent stop, port reuse) and a real
-- TCP loopback RPC through Noise IK.
module Test.Network.DHTService (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forever)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.ByteString as BS
import System.Timeout (timeout)

import Test.Util (assertEq)
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.App.Defaults (connectTimeoutUs)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.RoutingTable (isConnected, lookupNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types (DHTMessage(..), DHTNode(..), deriveNodeId)

-- | Fixed loopback port for the live service test (suite convention).
servicePort :: Int
servicePort = 19206

runTests :: IO Bool
runTests = do
    putStrLn "[DHTService] Running DHT service tests..."
    results <- sequence
        [ testHostPort
        , testBootstrapSpec
        , testServiceLifecycle
        , testServiceRPCOverTCP
        , testRefusalDoesNotDelayAccept
        , testStartingNodeComesUpLater
        , testStartingNodesLeftAlone
        ]
    let passed = length (filter id results)
    putStrLn $ "[DHTService] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

testHostPort :: IO Bool
testHostPort = do
    a <- assertEq "plain host:port" (Just ("127.0.0.1", 9000))
            (parseHostPort "127.0.0.1:9000")
    b <- assertEq "bracketed IPv6" (Just ("::1", 9000)) (parseHostPort "[::1]:9000")
    c <- assertEq "bare IPv6 rejected" Nothing (parseHostPort "::1:9000")
    d <- assertEq "missing port rejected" Nothing (parseHostPort "host")
    e <- assertEq "zero port rejected" Nothing (parseHostPort "host:0")
    f <- assertEq "out-of-range port rejected" Nothing (parseHostPort "host:70000")
    g <- assertEq "non-numeric port rejected" Nothing (parseHostPort "host:abc")
    h <- assertEq "empty host rejected" Nothing (parseHostPort ":80")
    pure (a && b && c && d && e && f && g && h)

testBootstrapSpec :: IO Bool
testBootstrapSpec = do
    let key = BS.pack [1 .. 32]
        hex = encodeHex key
    a <- assertEq "hex round-trip" (Just key) (decodeHex hex)
    b <- assertEq "odd hex rejected" Nothing (decodeHex "abc")
    c <- assertEq "non-hex rejected" Nothing (decodeHex "zz")
    mNode <- parseBootstrapNode ("10.0.0.5:7854#" ++ hex)
    d <- case mNode of
        Nothing -> do
            putStrLn "  FAIL: valid bootstrap spec rejected"
            pure False
        Just node -> do
            nid <- deriveNodeId key
            d1 <- assertEq "bootstrap node id derived from key" nid (dhtNodeId node)
            d2 <- assertEq "bootstrap key" key (dhtPublicKey node)
            d3 <- assertEq "bootstrap address" "10.0.0.5:7854" (dhtAddress node)
            d4 <- assertEq "spec round-trip" ("10.0.0.5:7854#" ++ hex) (bootstrapNodeSpec node)
            pure (d1 && d2 && d3 && d4)
    e <- assertEq "short key rejected" Nothing
            =<< parseBootstrapNode "10.0.0.5:7854#abcd"
    f <- assertEq "missing key rejected" Nothing
            =<< parseBootstrapNode "10.0.0.5:7854"
    g <- assertEq "non-hex key rejected" Nothing
            =<< parseBootstrapNode "10.0.0.5:7854#zz"
    h <- assertEq "empty key rejected" Nothing
            =<< parseBootstrapNode "10.0.0.5:7854#"
    i <- assertEq "bad address rejected" Nothing
            =<< parseBootstrapNode ("10.0.0.5#" ++ hex)
    mIpv6 <- parseBootstrapNode ("[::1]:7854#" ++ hex)
    j <- assertEq "bracketed IPv6 spec accepted"
            (Just ("[::1]:7854#" ++ hex)) (bootstrapNodeSpec <$> mIpv6)
    pure (a && b && c && d && e && f && g && h && i && j)

testServiceLifecycle :: IO Bool
testServiceLifecycle = do
    let cfg = defaultDHTServiceConfig servicePort
    -- Bootstrap nodes configured but none parseable: fail closed.
    r0 <- startDHTService cfg { dscBootstrapNodes = ["not-a-node", "10.0.0.1:7854"] } Nothing
    a <- case r0 of
        Left _    -> pure True
        Right dsv -> do
            putStrLn "  FAIL: keyless bootstrap nodes were accepted"
            stopDHTService dsv >> pure False
    -- Unbindable port: fail closed, nothing left running.
    r1 <- startDHTService cfg { dscPort = 99999 } Nothing
    b <- case r1 of
        Left _    -> pure True
        Right dsv -> do
            putStrLn "  FAIL: an out-of-range port was accepted"
            stopDHTService dsv >> pure False
    -- Valid start.
    r2 <- startDHTService cfg Nothing
    c <- case r2 of
        Left e -> do
            putStrLn ("  FAIL: start failed: " ++ e)
            pure False
        Right dsv -> do
            c1 <- assertEq "state bound to identity" (niNodeId (dsvIdentity dsv))
                    (dhSelfId (dsvState dsv))
            c2 <- assertEq "node spec advertises port and key"
                    ("127.0.0.1:" ++ show servicePort ++ "#" ++ encodeHex (niPublic (dsvIdentity dsv)))
                    (serviceNodeSpec dsv "127.0.0.1")
            stopDHTService dsv
            stopDHTService dsv  -- idempotent
            pure (c1 && c2)
    -- Port is reusable after a clean stop.
    r3 <- startDHTService cfg Nothing
    d <- case r3 of
        Left e -> do
            putStrLn ("  FAIL: port not reusable after stop: " ++ e)
            pure False
        Right dsv -> stopDHTService dsv >> pure True
    -- A given identity is used as is (the client's key from the identity
    -- store, owner decision 2026-12-16): the same key and entry on every
    -- start.
    given <- genNodeIdentity
    r4 <- startDHTServiceWith (Just given) cfg Nothing
    e <- case r4 of
        Left err -> do
            putStrLn ("  FAIL: start with a given identity failed: " ++ err)
            pure False
        Right dsv -> do
            e1 <- assertEq "given identity used" given (dsvIdentity dsv)
            e2 <- assertEq "state bound to the given identity" (niNodeId given)
                    (dhSelfId (dsvState dsv))
            stopDHTService dsv
            r5 <- startDHTServiceWith (Just given) cfg Nothing
            e3 <- case r5 of
                Left err -> putStrLn ("  FAIL: restart: " ++ err) >> pure False
                Right dsv2 -> do
                    same <- assertEq "restart keeps the bootstrap entry"
                        (serviceNodeSpec dsv "192.0.2.1") (serviceNodeSpec dsv2 "192.0.2.1")
                    stopDHTService dsv2
                    pure same
            pure (e1 && e2 && e3)
    pure (a && b && c && d && e)

-- | Full stack over real TCP on loopback: TCP connect, Noise IK
-- handshake, framed DHT payload, server dispatch, response.
testServiceRPCOverTCP :: IO Bool
testServiceRPCOverTCP = do
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        cfg = (defaultDHTServiceConfig servicePort) { dscTransport = dtc }
    r <- startDHTService cfg Nothing
    case r of
        Left e -> do
            putStrLn ("  FAIL: service did not start: " ++ e)
            pure False
        Right dsv -> do
            clientIdent <- genNodeIdentity
            client <- newDHTTransport clientIdent (tcpConnector connectTimeoutUs) dtc
            let self = dhSelfId (dsvState dsv)
                server = DHTNode
                    { dhtNodeId    = self
                    , dhtPublicKey = niPublic (dsvIdentity dsv)
                    , dhtAddress   = "127.0.0.1:" ++ show servicePort
                    , dhtLastSeen  = 0
                    , dhtRTT       = Nothing
                    }
            p <- dhtSendRPC client server (Ping (niNodeId clientIdent))
            a <- assertEq "TCP Noise IK Ping/Pong" (Just (Pong self)) p
            learned <- lookupNode (dhRoutingTable (dsvState dsv)) (niNodeId clientIdent)
            b <- assertEq "server recorded client handshake key"
                    (Just (niPublic clientIdent)) (fmap dhtPublicKey learned)
            -- Our own advertised spec is a valid bootstrap entry for us.
            mNode <- parseBootstrapNode (serviceNodeSpec dsv "127.0.0.1")
            c <- case mNode of
                Nothing -> do
                    putStrLn "  FAIL: own node spec did not parse"
                    pure False
                Just node -> do
                    p2 <- dhtSendRPC client node (Ping (niNodeId clientIdent))
                    assertEq "own node spec dials back to service" (Just (Pong self)) p2
            closeDHTTransport client
            stopDHTService dsv
            pure (a && b && c)

-- | A connection over the inbound limit is closed without waiting for its
-- peer, so it delays no other accept (lane B, 2026-12-22).
testRefusalDoesNotDelayAccept :: IO Bool
testRefusalDoesNotDelayAccept = do
    r <- startDHTService (defaultDHTServiceConfig servicePort) { dscMaxInbound = 1 } Nothing
    case r of
        Left e -> do
            putStrLn ("  FAIL: service did not start: " ++ e)
            pure False
        Right dsv -> do
            let open = TCP.connect "127.0.0.1" servicePort
                closedWithin t = timeout 2000000 (try (TCP.recv t 1)) >>= \got -> pure $ case got of
                    Nothing -> False
                    Just (Left (_ :: IOException)) -> True
                    Just (Right bytes) -> BS.null bytes
            held <- open
            threadDelay 200000
            second <- open
            a <- closedWithin second
            third <- open
            b <- closedWithin third
            mapM_ TCP.close [held, second, third]
            threadDelay 500000
            -- With the place free again the node answers: a refusal never
            -- ends the accept loop.
            let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
                self = dhSelfId (dsvState dsv)
            clientIdent <- genNodeIdentity
            client <- newDHTTransport clientIdent (tcpConnector connectTimeoutUs) dtc
            pong <- dhtSendRPC client
                (DHTNode self (niPublic (dsvIdentity dsv)) ("127.0.0.1:" ++ show servicePort) 0 Nothing)
                (Ping (niNodeId clientIdent))
            closeDHTTransport client
            stopDHTService dsv
            x <- assertEq "a refused peer that never closes delays no other accept" (True, True) (a, b)
            y <- assertEq "the node still answers after refusing" (Just (Pong self)) pong
            pure (x && y)

-- | A node that counts the connections made to it and closes each one.
countingNode :: Int -> (IO Int -> IO a) -> IO a
countingNode port act = do
    dials <- newIORef (0 :: Int)
    bracket (TCP.listenOn port) TCP.closeListener $ \listener ->
        bracket (forkIO (forever (TCP.accept listener >>= \t -> do
                    atomicModifyIORef' dials (\n -> (n + 1, ()))
                    TCP.close t)))
            killThread (\_ -> act (readIORef dials))

-- | The starting entry for a node with this key on a loopback port.
entryFor :: DHTNodeIdentity -> Int -> String
entryFor ident port = "127.0.0.1:" ++ show port ++ "#" ++ encodeHex (niPublic ident)

fastRounds :: [String] -> DHTServiceConfig
fastRounds boot = (defaultDHTServiceConfig servicePort)
    { dscBootstrapNodes = boot, dscMaintainSeconds = 1
    , dscTransport = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 } }

waitFor :: Int -> IO Bool -> IO Bool
waitFor tries check = do
    ok <- check
    if ok || tries <= 0 then pure ok else threadDelay 100000 >> waitFor (tries - 1) check

withService :: Maybe DHTNodeIdentity -> DHTServiceConfig -> (DHTService -> IO Bool) -> IO Bool
withService ident cfg act = do
    r <- startDHTServiceWith ident cfg Nothing
    case r of
        Left e -> putStrLn ("  FAIL: service did not start: " ++ e) >> pure False
        Right dsv -> do
            ok <- act dsv
            stopDHTService dsv
            pure ok

-- | The only starting node is down at the start and comes up later with the
-- same key and port: the node joins without a restart.
testStartingNodeComesUpLater :: IO Bool
testStartingNodeComesUpLater = do
    ident <- genNodeIdentity
    let seedPort = servicePort + 1000
    withService Nothing (fastRounds [entryFor ident seedPort]) $ \joiner -> do
        let rt = dhRoutingTable (dsvState joiner)
        gone <- waitFor 80 (null <$> lookupNode rt (niNodeId ident))
        a <- assertEq "the silent starting node left the table" True gone
        b <- withService (Just ident) (defaultDHTServiceConfig seedPort) $ \_ -> do
            joined <- waitFor 80 (isConnected rt (niNodeId ident))
            assertEq "joined once the starting node came up" True joined
        pure (a && b)

-- | A starting node is dialled again only while the table has no node, and
-- never after the service stopped.
testStartingNodesLeftAlone :: IO Bool
testStartingNodesLeftAlone = do
    up <- genNodeIdentity
    silent <- genNodeIdentity
    let upPort = servicePort + 1000
        silentPort = servicePort + 1001
    countingNode silentPort $ \dials -> do
        a <- withService (Just up) (defaultDHTServiceConfig upPort) $ \_ ->
            withService Nothing (fastRounds [entryFor up upPort, entryFor silent silentPort]) $ \joiner -> do
                joined <- waitFor 80 (isConnected (dhRoutingTable (dsvState joiner)) (niNodeId up))
                threadDelay 2500000
                before <- dials
                threadDelay 3000000
                after <- dials
                assertEq "with an answering node the starting nodes stay out" (True, True, before)
                    (joined, before > 0, after)
        start <- dials
        again <- newIORef 0
        b <- withService Nothing (fastRounds [entryFor silent silentPort]) $ \_ -> do
            redialled <- waitFor 200 ((>= start + 8) <$> dials)
            assertEq "an empty table dials the starting node again" True redialled
        threadDelay 500000
        dials >>= \n -> atomicModifyIORef' again (const (n, ()))
        threadDelay 3000000
        stopped <- readIORef again
        c <- dials >>= assertEq "nothing dials after stop" stopped
        pure (a && b && c)
