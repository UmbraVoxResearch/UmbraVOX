-- SPDX-License-Identifier: Apache-2.0
-- | Presence publication/resolution across the DHT and rendezvous legs
-- (MVP-NET-DHT / MVP-NET-03), exercise through the real transports:
-- a Noise IK DHT service node over TCP and a rendezvous service over TCP.
module Test.Network.PresenceSync (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.Exit (ExitCode(..), exitWith)
import System.Timeout (timeout)

import Test.Network.StemNet (stemNetNodes, withStemNet)
import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.App.Defaults (connectTimeoutUs)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.DHT (DHTState(..), newDHTState)
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types (DHTMessage(..), DHTNode(..), defaultDHTConfig)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.PresenceHint (PresenceHint(..))
import UmbraVox.Network.PresenceSync
import UmbraVox.Network.Rendezvous
import qualified UmbraVox.Network.Rendezvous.Client as RClient (frameHeaderSize, parseFrameHeader)
import UmbraVox.Network.Rendezvous.Client (RendezvousTarget(..))
import UmbraVox.Network.Transport (TCPListener, TCPTransport, accept, close, closeListener, listenOn, recv, send)

dhtPort :: Int
dhtPort = 19207

rendezvousPort :: Int
rendezvousPort = 19208

-- | Publisher identity (32-byte Ed25519 seed).
ownerSecret :: BS.ByteString
ownerSecret = BS.pack [41 .. 72]

-- | A contact capability exactly as an invitation v2 carries it.
capability :: BS.ByteString
capability = BS.pack [7 .. 38]

ourEndpoints :: [InvEndpoint]
ourEndpoints = [InvEndpoint "203.0.113.7" 8443, InvEndpoint "198.51.100.4" 7854]

-- | Our hints: the endpoints and a relay that reaches us.
ourHints :: [PresenceHint]
ourHints = map DirectHint ourEndpoints
    ++ [ViaRelay (RelayEntry "relay.example" 7855 (BS.replicate 32 0x42))]

-- | Bound for one leg of the test: a hang is reported, not waited out.
legLimitUs :: Int
legLimitUs = 60 * 1000000

-- | Run one phase under 'legLimitUs', naming it in the output.
bounded :: String -> IO a -> IO (Maybe a)
bounded label act = do
    putStrLn ("  ...: " ++ label)
    r <- timeout legLimitUs act
    case r of
        Nothing -> do
            -- A leg that overruns is abandoned, not waited out: the suite
            -- fails at once so a runaway thread cannot exhaust VM memory.
            putStrLn ("  FAIL: " ++ label ++ " did not finish within the bound")
            exitWith (ExitFailure 1)
        Just _ -> putStrLn ("  ...: " ++ label ++ " done")
    pure r

runTests :: IO Bool
runTests = do
    -- Phase output must survive a SIGTERM from the harness's per-suite bound.
    hSetBuffering stdout LineBuffering
    putStrLn "Network.PresenceSync"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testDHTLeg
        , testRendezvousLeg
        , testNoLegs
        ]
    pure (and results)

serviceNode :: DHTService -> DHTNode
serviceNode dsv = DHTNode
    { dhtNodeId = dhSelfId (dsvState dsv)
    , dhtPublicKey = niPublic (dsvIdentity dsv)
    , dhtAddress = "127.0.0.1:" ++ show dhtPort
    , dhtLastSeen = 0
    , dhtRTT = Nothing
    }

isPong :: DHTMessage -> Bool
isPong Pong{} = True
isPong _ = False

-- | The DHT leg: a publisher stores a record under the contact slot via a
-- Noise IK service node; a second client resolves it with the same
-- capability and the pinned owner; a wrong owner pin yields nothing.
testDHTLeg :: IO Bool
testDHTLeg = do
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        cfg = (defaultDHTServiceConfig dhtPort) { dscTransport = dtc }
    r <- startDHTService cfg Nothing
    case r of
        Left e -> do
            putStrLn ("  FAIL: DHT service did not start: " ++ e)
            pure False
        Right dsv -> do
            pubIdent <- genNodeIdentity
            pubTransport <- newDHTTransport pubIdent (tcpConnector connectTimeoutUs) dtc
            resIdent <- genNodeIdentity
            resTransport <- newDHTTransport resIdent (tcpConnector connectTimeoutUs) dtc
            let server = serviceNode dsv
            stPub <- newDHTState defaultDHTConfig
                (niPublic pubIdent) Nothing
            stRes <- newDHTState defaultDHTConfig
                (niPublic resIdent) Nothing
            putStrLn "  ...: DHT service up"
            -- Transport-only probe (the path the dht-service suite uses),
            -- so a transport fault is told apart from a presence-logic one.
            mPong <- bounded "DHT ping" (dhtSendRPC pubTransport server (Ping (niNodeId pubIdent)))
            p <- case mPong of
                Nothing -> pure False
                Just mMsg -> assertEq "service answers Ping" True (maybe False isPong mMsg)
            -- Two more nodes: a record is published only through nodes of
            -- three networks (N2).
            ran <- withStemNet dsv (19214, 19215) cfg $ \services -> do
              mapM_ (\st -> mapM_ (insertNode (dhRoutingTable st)) (stemNetNodes services))
                  [stPub, stRes]
              owner <- Ed25519FFI.ed25519PublicKey ownerSecret
              let slot = ContactSlot { csOwner = owner, csCapability = capability }
              mN <- bounded "DHT publish" (publishPresenceRound (Just stPub) (Just pubTransport)
                      Nothing ownerSecret ourHints [capability, BS.pack [1 .. 15], capability])
              threadDelay 300000
              a <- case mN of
                  Nothing -> pure False
                  Just n -> assertEq "one slot announced (dedup, short capability skipped)" 1 n
              mRes <- bounded "DHT resolve" (resolveContactPresence (Just stRes)
                      (Just resTransport) Nothing slot)
              b <- case mRes of
                  Nothing -> pure False
                  Just res -> assertEq "resolved hints (endpoints and relay) via DHT" (PresenceHints ourHints) res
              mWrong <- bounded "DHT resolve (wrong owner)" (resolveContactPresence (Just stRes)
                      (Just resTransport) Nothing slot { csOwner = BS.replicate 32 0x99 })
              c <- case mWrong of
                  Nothing -> pure False
                  Just wrong -> assertEq "owner pin rejects substituted record" PresenceUnresolved wrong
              mUnknown <- bounded "DHT resolve (unknown slot)" (resolveContactPresence (Just stRes)
                      (Just resTransport) Nothing slot { csCapability = BS.replicate 32 0x05 })
              d <- case mUnknown of
                  Nothing -> pure False
                  Just unknown -> assertEq "unknown slot unresolved" PresenceUnresolved unknown
              pure (a && b && c && d)
            putStrLn "  ...: closing DHT legs"
            closeDHTTransport pubTransport
            closeDHTTransport resTransport
            stopDHTService dsv
            pure (p && ran == Just True)

-- | A minimal TCP rendezvous server: one bounded request frame per
-- connection, answered by 'handleRendezvous'.
serveRendezvous :: IO (TCPListener, TCPListener -> IO ())
serveRendezvous = do
    st <- newRendezvousService defaultRendezvousConfig
    listener <- listenOn rendezvousPort
    let loop l = do
            r <- try (accept l) :: IO (Either SomeException TCPTransport)
            case r of
                Left _ -> pure ()
                Right t -> do
                    _ <- forkIO $ (do
                        mReq <- recvOneFrame t
                        case mReq of
                            Nothing -> pure ()
                            Just req -> do
                                now <- floor <$> getPOSIXTime :: IO Word64
                                resp <- handleRendezvous st (BS.singleton 1) req now
                                _ <- try (send t resp) :: IO (Either SomeException ())
                                pure ()) `finally` (void (try (close t) :: IO (Either SomeException ())))
                    loop l
    pure (listener, loop)
  where
    -- One bounded frame: header, then exactly the announced payload length
    -- (capped at the protocol maximum).
    recvOneFrame t = do
        hdr <- recv t RClient.frameHeaderSize
        case RClient.parseFrameHeader hdr of
            Nothing -> pure Nothing
            Just (_, len)
                | len > rendezvousMaxMessageSize -> pure Nothing
                | otherwise -> do
                    body <- recv t len
                    pure (if BS.length body == len then Just (hdr <> body) else Nothing)

-- | The rendezvous leg: publish and resolve through a real TCP rendezvous
-- service without any DHT node.
testRendezvousLeg :: IO Bool
testRendezvousLeg = do
    (listener, loop) <- serveRendezvous
    putStrLn "  ...: rendezvous server listening"
    ready <- newEmptyMVar
    _ <- forkIO (putMVar ready () >> loop listener)
    _ <- takeMVar ready
    threadDelay 100000
    let target = RendezvousTarget
            { rtHost = "127.0.0.1"
            , rtPort = rendezvousPort
            , rtNamespace = rvNamespace defaultRendezvousConfig
            }
    owner <- Ed25519FFI.ed25519PublicKey ownerSecret
    let slot = ContactSlot { csOwner = owner, csCapability = capability }
    mN <- bounded "rendezvous publish" (publishPresenceRound Nothing Nothing (Just target)
            ownerSecret ourHints [capability])
    a <- case mN of
        Nothing -> pure False
        Just n -> assertEq "one slot announced via rendezvous" 1 n
    mRes <- bounded "rendezvous resolve" (resolveContactPresence Nothing Nothing (Just target) slot)
    b <- case mRes of
        Nothing -> pure False
        Just res -> assertEq "rendezvous carries the direct endpoints only"
            (PresenceHints (map DirectHint ourEndpoints)) res
    mWrong <- bounded "rendezvous resolve (wrong owner)" (resolveContactPresence Nothing Nothing
            (Just target) slot { csOwner = BS.replicate 32 0x99 })
    c <- case mWrong of
        Nothing -> pure False
        Just wrong -> assertEq "owner pin rejects substituted rendezvous record" PresenceUnresolved wrong
    _ <- try (closeListener listener) :: IO (Either SomeException ())
    pure (a && b && c)

-- | Nothing is published without an advertised endpoint, and no leg means
-- nothing can be resolved.
testNoLegs :: IO Bool
testNoLegs = do
    n0 <- publishPresenceRound Nothing Nothing Nothing ownerSecret [] [capability]
    a <- assertEq "no endpoints: nothing announced" 0 n0
    n1 <- publishPresenceRound Nothing Nothing Nothing ownerSecret ourHints [capability]
    b <- assertEq "no legs: nothing announced" 0 n1
    owner <- Ed25519FFI.ed25519PublicKey ownerSecret
    res <- resolveContactPresence Nothing Nothing Nothing
        ContactSlot { csOwner = owner, csCapability = capability }
    c <- assertEq "no legs: unresolved" PresenceUnresolved res
    pure (a && b && c)
