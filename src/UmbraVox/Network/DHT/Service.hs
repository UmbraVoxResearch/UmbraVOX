-- SPDX-License-Identifier: Apache-2.0
-- | Running DHT node: listener, outbound transport, bootstrap and
-- periodic maintenance (DHT-NET M24.4.1 / M24.4.7, MVP-NET-DHT).
--
-- The node's Noise IK identity is the one the caller passes
-- ('startDHTServiceWith'; the client keeps it in the identity store, owner
-- decision 2026-12-16, so its bootstrap entry stays valid across
-- restarts) or, without one, a fresh per-boot identity ('genNodeIdentity').
-- Its 'NodeId' is @SHA-256(static public key)@; the 'DHTState' is bound to
-- the same key so inbound 'serveDHTConnection' accepts it.
--
-- Bootstrap nodes are written @host:port#keyhex@ where @keyhex@ is the
-- 64-hex-character static X25519 public key of the node.  Noise IK
-- needs the responder's key before connecting, so a bare address is
-- not dialable and is rejected at parse time rather than inserted as
-- an unreachable placeholder.
--
-- Security notes: inbound connections are capped globally and served
-- under 'DHTServeLimits'; outbound connections use the transport's
-- fail-closed key binding.  Nothing here performs chat handshakes; the
-- DHT listener is a separate TCP port from the chat listener so a
-- DHT client can never be mistaken for a chat peer.
module UmbraVox.Network.DHT.Service
    ( -- * Bootstrap node specifications
      parseHostPort
    , parseBootstrapNode
    , bootstrapNodeSpec
    , encodeHex
    , decodeHex
      -- * TCP connector
    , tcpConnector
      -- * Service
    , DHTServiceConfig(..)
    , defaultDHTServiceConfig
    , DHTService(..)
    , Inbound(..)
    , admitInbound
    , releaseInbound
    , startDHTService
    , startDHTServiceWith
    , stopDHTService
    , serviceNodeSpec
    ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception (SomeException, catch, finally, try)
import Control.Monad (foldM, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isHexDigit)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Network.Socket as NS
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8)
import Numeric (showHex)

import UmbraVox.App.Defaults (connectTimeoutUs)
import UmbraVox.Network.DHT (DHTState(..), maintain, newDHTState)
import UmbraVox.Network.DHT.Address (parseHostPort, sockAddrPrefix)
import UmbraVox.Network.DHT.Lookup (iterativeFindNode)
import UmbraVox.Network.DHT.NodeExchange (exchangeNodes, recordAnswering)
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types (DHTConfig, DHTNode(..), defaultDHTConfig, deriveNodeId)
import UmbraVox.Network.Transport
    ( TCPListener
    , TCPTransport(..)
    , accept
    , closeListener
    , connectWithTimeoutUs
    , listenOn
    )
import UmbraVox.Network.TransportClass (AnyTransport(..))

------------------------------------------------------------------------
-- Hex helpers
------------------------------------------------------------------------

-- | Lowercase hexadecimal encoding.
encodeHex :: ByteString -> String
encodeHex = concatMap (\w -> let s = showHex w "" in if length s == 1 then '0' : s else s)
    . BS.unpack

-- | Strict hexadecimal decoding (either case, even length only).
decodeHex :: String -> Maybe ByteString
decodeHex []       = Just BS.empty
decodeHex (a:b:rs) = do
    hi <- hexVal a
    lo <- hexVal b
    rest <- decodeHex rs
    pure (BS.cons (hi * 16 + lo) rest)
decodeHex [_]      = Nothing

hexVal :: Char -> Maybe Word8
hexVal c
    | isHexDigit c = Just (fromIntegral (digitToInt c))
    | otherwise    = Nothing

------------------------------------------------------------------------
-- Address parsing
------------------------------------------------------------------------

-- | Render a host and port as a node address.
renderHostPort :: String -> Int -> String
renderHostPort host port
    | ':' `elem` host = "[" ++ host ++ "]:" ++ show port
    | otherwise       = host ++ ":" ++ show port

-- | Parse a bootstrap node specification @host:port#keyhex@.
--
-- Returns 'Nothing' unless the address is well-formed and the key is
-- exactly 32 bytes.  The node's 'NodeId' is derived from the key, so
-- the record is immediately dialable over Noise IK.
parseBootstrapNode :: String -> IO (Maybe DHTNode)
parseBootstrapNode spec =
    case break (== '#') spec of
        (addr, '#' : hex) -> case parseHostPort addr of
            Nothing -> pure Nothing
            Just (host, port) -> case decodeHex hex of
                Just key | BS.length key == 32 -> do
                    nid <- deriveNodeId key
                    pure (Just DHTNode
                        { dhtNodeId    = nid
                        , dhtPublicKey = key
                        , dhtAddress   = renderHostPort host port
                        , dhtLastSeen  = 0
                        , dhtRTT       = Nothing
                        })
                _ -> pure Nothing
        _ -> pure Nothing

-- | Render a dialable node as a bootstrap specification.
bootstrapNodeSpec :: DHTNode -> String
bootstrapNodeSpec node = dhtAddress node ++ "#" ++ encodeHex (dhtPublicKey node)

------------------------------------------------------------------------
-- TCP connector
------------------------------------------------------------------------

-- | Connect to a node address (@host:port@, optionally followed by
-- @#keyhex@ which is ignored here) and wrap it as an 'AnyTransport'.
tcpConnector :: Int -> String -> IO AnyTransport
tcpConnector timeoutUs addr =
    case parseHostPort (takeWhile (/= '#') addr) of
        Nothing           -> ioError (userError ("dht: bad node address: " ++ addr))
        Just (host, port) -> AnyTransport <$> connectWithTimeoutUs timeoutUs host port

------------------------------------------------------------------------
-- Service
------------------------------------------------------------------------

-- | Service configuration.
data DHTServiceConfig = DHTServiceConfig
    { dscPort             :: !Int               -- ^ DHT Noise IK listen port
    , dscBootstrapNodes   :: ![String]          -- ^ @host:port#keyhex@
    , dscMaintainSeconds  :: !Int               -- ^ maintenance period
    , dscAnnounceSeconds  :: !Int               -- ^ presence announce period
    , dscConnectTimeoutUs :: !Int               -- ^ outbound TCP connect timeout
    , dscMaxInbound       :: !Int               -- ^ concurrent inbound DHT connections
    , dscMaxInboundPerNet :: !Int               -- ^ of them from one network (/24, /48)
    , dscTransport        :: !DHTTransportConfig
    , dscServeLimits      :: !DHTServeLimits
    , dscDHT              :: !DHTConfig
    } deriving stock (Show, Eq)

-- | Defaults for the given listen port: 60 s maintenance, 15 min
-- announce, 128 inbound connections, 8 of them from one network (IPv4
-- /24, IPv6 /48; loopback counts only towards the 128).
defaultDHTServiceConfig :: Int -> DHTServiceConfig
defaultDHTServiceConfig port = DHTServiceConfig
    { dscPort             = port
    , dscBootstrapNodes   = []
    , dscMaintainSeconds  = 60
    , dscAnnounceSeconds  = 900
    , dscConnectTimeoutUs = connectTimeoutUs
    , dscMaxInbound       = 128
    , dscMaxInboundPerNet = 8
    , dscTransport        = defaultDHTTransportConfig
    , dscServeLimits      = defaultDHTServeLimits
    , dscDHT              = defaultDHTConfig
    }

-- | A running DHT node.
data DHTService = DHTService
    { dsvConfig    :: !DHTServiceConfig
    , dsvState     :: !DHTState
    , dsvIdentity  :: !DHTNodeIdentity
    , dsvTransport :: !DHTTransport
    , dsvThreads   :: ![ThreadId]
    , dsvListener  :: !TCPListener
    , dsvRunning   :: !(IORef Bool)
    , dsvInbound   :: !Inbound
    }

-- | Inbound connections open now: in all and per network.
data Inbound = Inbound
    { inTotal  :: !(TVar Int)
    , inPerNet :: !(TVar (Map.Map String Int))
    }

-- | Our own bootstrap specification (@host:port#keyhex@) for the given
-- advertised host, so a peer can add this node to its bootstrap list.
serviceNodeSpec :: DHTService -> String -> String
serviceNodeSpec dsv host =
    renderHostPort host (dscPort (dsvConfig dsv))
        ++ "#" ++ encodeHex (niPublic (dsvIdentity dsv))

-- | Start a DHT node.
--
-- Generates a per-boot identity, binds the 'DHTState' to it, seeds the
-- routing table with the parseable bootstrap nodes, opens the Noise IK
-- listener and launches the accept and maintenance threads.  Fails
-- with 'Left' (nothing left running) if bootstrap nodes were
-- configured but none parsed, or the listener cannot bind.
--
-- The optional announce hook runs once per announce period with the
-- state and transport, letting the application publish presence
-- records under its own capabilities.  The first maintenance round
-- runs immediately in the background so startup never blocks on the
-- network.
startDHTService
    :: DHTServiceConfig
    -> Maybe (DHTState -> DHTTransport -> IO ())
    -> IO (Either String DHTService)
startDHTService = startDHTServiceWith Nothing

-- | 'startDHTService' with the node identity to use ('Nothing': a fresh
-- per-boot identity).  The identity is a parameter, not a field of
-- 'DHTServiceConfig', which is shown in logs and holds no secret.
startDHTServiceWith
    :: Maybe DHTNodeIdentity
    -> DHTServiceConfig
    -> Maybe (DHTState -> DHTTransport -> IO ())
    -> IO (Either String DHTService)
startDHTServiceWith mIdent cfg mAnnounce = do
    ident <- maybe genNodeIdentity pure mIdent
    st <- newDHTState (dscDHT cfg) (niPublic ident) Nothing
    seeded <- foldM (seed st) (0 :: Int) (dscBootstrapNodes cfg)
    if not (null (dscBootstrapNodes cfg)) && seeded == 0
        then pure (Left "DHT: no bootstrap node parsed (expected host:port#keyhex)")
        else do
            transport <- newDHTTransport ident (tcpConnector (dscConnectTimeoutUs cfg))
                (dscTransport cfg)
            r <- try (listenOn (dscPort cfg))
            case r of
                Left (e :: SomeException) -> do
                    closeDHTTransport transport
                    pure (Left ("DHT listener failed on port " ++ show (dscPort cfg)
                        ++ ": " ++ show e))
                Right listener -> do
                    running <- newIORef True
                    inbound <- Inbound <$> newTVarIO 0 <*> newTVarIO Map.empty
                    acceptTid <- forkIO (acceptLoop st ident cfg listener running inbound)
                    maintainTid <- forkIO (maintainLoop st transport cfg mAnnounce running)
                    pure (Right DHTService
                        { dsvConfig    = cfg
                        , dsvState     = st
                        , dsvIdentity  = ident
                        , dsvTransport = transport
                        , dsvThreads   = [acceptTid, maintainTid]
                        , dsvListener  = listener
                        , dsvRunning   = running
                        , dsvInbound   = inbound
                        })
  where
    seed st n spec = do
        mNode <- parseBootstrapNode spec
        case mNode of
            Nothing   -> pure n
            Just node -> do
                _ <- insertNode (dhRoutingTable st) node
                pure (n + 1)

-- | Stop the node: threads are killed, the listener closed and every
-- pooled session dropped.  Idempotent.
stopDHTService :: DHTService -> IO ()
stopDHTService dsv = do
    wasRunning <- atomicModifyIORef' (dsvRunning dsv) (\was -> (False, was))
    when wasRunning $ do
        mapM_ (\tid -> void (try (killThread tid) :: IO (Either SomeException ())))
            (dsvThreads dsv)
        _ <- try (closeListener (dsvListener dsv)) :: IO (Either SomeException ())
        closeDHTTransport (dsvTransport dsv)

-- | Accept inbound Noise IK connections until stopped.
--
-- A connection over the total or per-network cap is closed at once (no
-- graceful close: that waits up to 5 s for a peer that never closes, and
-- the loop with it) and the loop goes on (security review 2026-12-18,
-- defect 2: before, the first connection over the cap ended the loop, and
-- the listener never accepted again).
acceptLoop :: DHTState -> DHTNodeIdentity -> DHTServiceConfig -> TCPListener
           -> IORef Bool -> Inbound -> IO ()
acceptLoop st ident cfg listener running inbound = do
    r <- try (accept listener)
    case r of
        Left (_ :: SomeException) -> pure ()  -- listener closed
        Right t -> do
            alive <- readIORef running
            let net = sockAddrPrefix (tAddr t)
            admitted <- if alive then atomically (admitInbound cfg inbound net) else pure False
            if admitted
                then void $ forkIO $
                    serveDHTConnection st ident (dscServeLimits cfg) net (AnyTransport t)
                    `finally` atomically (releaseInbound inbound net)
                else void (try (NS.close (tSocket t)) :: IO (Either SomeException ()))
            when alive (acceptLoop st ident cfg listener running inbound)

-- | Count a connection from a network in, unless the total or that
-- network's cap is reached ('Nothing', loopback, counts only in total).
admitInbound :: DHTServiceConfig -> Inbound -> Maybe String -> STM Bool
admitInbound cfg inbound mNet = do
    n <- readTVar (inTotal inbound)
    counts <- readTVar (inPerNet inbound)
    let fromNet = maybe 0 (\k -> Map.findWithDefault 0 k counts) mNet
    if n >= dscMaxInbound cfg || fromNet >= dscMaxInboundPerNet cfg
        then pure False
        else do
            writeTVar (inTotal inbound) (n + 1)
            mapM_ (\k -> writeTVar (inPerNet inbound) (Map.insertWith (+) k 1 counts)) mNet
            pure True

-- | Count a closed connection out.
releaseInbound :: Inbound -> Maybe String -> STM ()
releaseInbound inbound mNet = do
    modifyTVar' (inTotal inbound) (subtract 1)
    mapM_ (\k -> modifyTVar' (inPerNet inbound) (Map.update dec k)) mNet
  where
    dec c = if c <= 1 then Nothing else Just (c - 1)

-- | Periodic maintenance: refresh neighbours (FIND_NODE for our own
-- id), exchange nodes with a few random peers (NODE-EXCHANGE.md section
-- 3), expire stored values and evict stale routing entries, then run
-- the announce hook once per announce period.  Every node that answers
-- one of these requests is recorded with its address.  The first round runs
-- immediately so a freshly started node bootstraps before its first
-- lookup.
maintainLoop :: DHTState -> DHTTransport -> DHTServiceConfig
             -> Maybe (DHTState -> DHTTransport -> IO ()) -> IORef Bool -> IO ()
maintainLoop st transport cfg mAnnounce running = go (0 :: Int)
  where
    announceEvery = max 1 (dscAnnounceSeconds cfg `div` max 1 (dscMaintainSeconds cfg))
    go ticks = do
        alive <- readIORef running
        when alive $ do
            let sendRPC = recordAnswering (dhRoutingTable st) (dhtSendRPC transport)
            _ <- iterativeFindNode (dhRoutingTable st) (dhConfig st) sendRPC (dhSelfId st)
                    `catch` \(_ :: SomeException) -> pure []
            _ <- exchangeNodes (dhRoutingTable st) (dhFailedCandidates st) sendRPC
                    `catch` \(_ :: SomeException) -> pure 0
            now <- floor <$> getPOSIXTime
            _ <- maintain st now `catch` \(_ :: SomeException) -> pure (0, 0)
            case mAnnounce of
                Just announce | ticks `mod` announceEvery == 0 ->
                    announce st transport `catch` \(_ :: SomeException) -> pure ()
                _ -> pure ()
            threadDelay (max 1 (dscMaintainSeconds cfg) * 1000000)
            go (ticks + 1)
