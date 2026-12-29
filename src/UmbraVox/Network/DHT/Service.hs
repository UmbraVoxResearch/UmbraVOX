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
    , startDHTService
    , startDHTServiceWith
    , stopDHTService
    , serviceNodeSpec
    ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception (SomeException, catch, finally, try)
import Control.Monad (filterM, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.IORef
import Data.Maybe (catMaybes)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8)
import Numeric (showHex)

import UmbraVox.App.Defaults (connectTimeoutUs)
import UmbraVox.Network.DHT
    ( DHTState(..), maintain, newDHTState, publicationRetryDue, runDueFailSafes, dueChecks )
import UmbraVox.Network.DHT.Lookup (SendRPC, iterativeFindNode)
import UmbraVox.Network.DHT.NodeExchange (exchangeNodes, randomSample, recordAnswering)
import UmbraVox.Network.DHT.RoutingTable (insertNode, isConnected, noteConnected)
import UmbraVox.Network.DHT.SelfAnnounce (announceRound, installDialBack, installNetworkOf, setAnnouncePort)
import UmbraVox.Network.DHT.Stem
    ( dialableNodes, enoughNetworks, installStemSender, netgroupOfNode, noteOwnAddress, setVerifiedSource
    , sweepRelayClients, StemState(..) )
import UmbraVox.Network.DHT.StemCheck (stopChecks)
import UmbraVox.Network.DHT.Transport
    ( DHTNodeIdentity(..), DHTServeLimits(..), DHTTransport, DHTTransportConfig(..)
    , closeDHTTransport, defaultDHTServeLimits, defaultDHTTransportConfig, dhtSendRPC
    , genNodeIdentity, newDHTTransport, probeNode, setConnectedHook, observedAddrOf, serveDHTConnectionObserved )
import UmbraVox.Network.DHT.Types
    ( DHTConfig, DHTMessage(..), DHTNode(..), defaultDHTConfig, deriveNodeId )
import UmbraVox.Network.ProxyState (proxyInUse)
import UmbraVox.Network.Transport
    ( TCPListener
    , accept
    , close
    , closeListener
    , connectWithTimeoutUs
    , deafListener
    , listenOn
    , tAddr
    )
import UmbraVox.Network.TransportClass (AnyTransport(..), anyRefuse)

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

-- | Parse @host:port@ or @[v6]:port@ into host and port.
--
-- Rejects empty hosts, non-numeric or out-of-range ports, and bare
-- IPv6 addresses without brackets.
parseHostPort :: String -> Maybe (String, Int)
parseHostPort s =
    let (revPort, revHost) = break (== ':') (reverse s)
    in case revHost of
        []       -> Nothing
        (_:host) -> check (reverse host) (reverse revPort)
  where
    check host portStr
        | null host                     = Nothing
        | null portStr                  = Nothing
        | not (all isDigit portStr)     = Nothing
        | length portStr > 5            = Nothing
        -- A bare IPv6 literal (several colons, no brackets) is ambiguous
        -- and rejected; a bracketed "[v6]" is unambiguous and accepted.
        | ':' `elem` strippedHost && not (isBracketed host) = Nothing
        | otherwise =
            case reads portStr :: [(Int, String)] of
                [(port, "")]
                    | port >= 1 && port <= 65535 -> Just (strippedHost, port)
                _ -> Nothing
      where
        strippedHost = stripBrackets host
        isBracketed ('[':_) = True
        isBracketed _        = False
    stripBrackets ('[':rest) | not (null rest) && last rest == ']' = init rest
    stripBrackets h = h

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
    , dscTransport        :: !DHTTransportConfig
    , dscServeLimits      :: !DHTServeLimits
    , dscDHT              :: !DHTConfig
    } deriving stock (Show, Eq)

-- | Defaults for the given listen port: 60 s maintenance, 15 min
-- announce, 128 inbound connections.
defaultDHTServiceConfig :: Int -> DHTServiceConfig
defaultDHTServiceConfig port = DHTServiceConfig
    { dscPort             = port
    , dscBootstrapNodes   = []
    , dscMaintainSeconds  = 60
    , dscAnnounceSeconds  = 900
    , dscConnectTimeoutUs = connectTimeoutUs
    , dscMaxInbound       = 128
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
    , dsvInbound   :: !(TVar Int)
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
-- network.  The transport is also the node's own sender for the
-- Dandelion++ stem (forwarding, storing at the closest nodes) and a
-- thread runs the fail-safes of the records that passed through
-- ('stemLoop').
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
    starting <- catMaybes <$> mapM parseBootstrapNode (dscBootstrapNodes cfg)
    insertAll st starting
    if not (null (dscBootstrapNodes cfg)) && null starting
        then pure (Left "DHT: no bootstrap node parsed (expected host:port#keyhex)")
        else do
            transport <- newDHTTransport ident (tcpConnector (dscConnectTimeoutUs cfg))
                (dscTransport cfg)
            setConnectedHook transport $ \nid peer local -> do
                noteConnected (dhRoutingTable st) nid peer
                mapM_ (noteOwnAddress (dhStem st)) local
            -- Only a node that answered after its handshake counts (L22-01).
            setVerifiedSource (dhStem st) (isConnected (dhRoutingTable st))
            -- Behind a proxy the node asks but takes no connection.
            proxied <- proxyInUse
            r <- try (if proxied then deafListener else listenOn (dscPort cfg))
            case r of
                Left (e :: SomeException) -> do
                    closeDHTTransport transport
                    pure (Left ("DHT listener failed on port " ++ show (dscPort cfg)
                        ++ ": " ++ show e))
                Right listener -> do
                    running <- newIORef True
                    inbound <- newTVarIO 0
                    installStemSender (dhStem st) (ownSender st transport)
                    installDialBack (dhAnnouncer st) (probeNode transport)
                    installNetworkOf (dhAnnouncer st) (netgroupOfNode (dhStem st))
                    unless proxied $ setAnnouncePort (dhSelfAnnounce st) (dscPort cfg)
                    acceptTid <- forkIO (acceptLoop st ident cfg listener running inbound)
                    maintainTid <- forkIO (maintainLoop st transport cfg starting mAnnounce running)
                    stemTid <- forkIO (stemLoop st transport running)
                    pure (Right DHTService
                        { dsvConfig    = cfg
                        , dsvState     = st
                        , dsvIdentity  = ident
                        , dsvTransport = transport
                        , dsvThreads   = [acceptTid, maintainTid, stemTid]
                        , dsvListener  = listener
                        , dsvRunning   = running
                        , dsvInbound   = inbound
                        })

-- | Put nodes into the routing table (it refuses this node itself).
insertAll :: DHTState -> [DHTNode] -> IO ()
insertAll st = mapM_ (insertNode (dhRoutingTable st))

-- | With no dialable node left in the table, the starting nodes go in again,
-- so the round dials them as the first one did: a node that did not answer is
-- evicted by 'maintain', and nothing else would bring it back.
rejoin :: DHTState -> [DHTNode] -> IO ()
rejoin st starting = do
    nodes <- dialableNodes (dhRoutingTable st)
    when (null nodes) (insertAll st starting)

-- | Stop the node: threads are killed, the listener closed and every
-- pooled session dropped.  Idempotent.
stopDHTService :: DHTService -> IO ()
stopDHTService dsv = do
    wasRunning <- atomicModifyIORef' (dsvRunning dsv) (\was -> (False, was))
    when wasRunning $ do
        -- First: a publication under way asks this before each step, also
        -- one in a thread nobody kills (arrival checks).
        stopChecks (ssChecks (dhStem (dsvState dsv)))
        mapM_ (\tid -> void (try (killThread tid) :: IO (Either SomeException ())))
            (dsvThreads dsv)
        _ <- try (closeListener (dsvListener dsv)) :: IO (Either SomeException ())
        closeDHTTransport (dsvTransport dsv)

-- | Accept inbound Noise IK connections until stopped.
acceptLoop :: DHTState -> DHTNodeIdentity -> DHTServiceConfig -> TCPListener
           -> IORef Bool -> TVar Int -> IO ()
acceptLoop st ident cfg listener running inbound = do
    r <- try (accept listener)
    case r of
        -- 'accept' retries passing failures itself: the listener is closed.
        Left (_ :: SomeException) -> pure ()
        Right t -> do
            alive <- readIORef running
            if not alive
                then close t
                else do
                    admitted <- atomically $ do
                        n <- readTVar inbound
                        if n >= dscMaxInbound cfg
                            then pure False
                            else writeTVar inbound (n + 1) >> pure True
                    if not admitted
                        -- Not 'close': it waits for the peer, in this loop.
                        then anyRefuse (AnyTransport t)
                        else do
                            -- The peer's address (WF-08) answers an ObservedAddr
                            -- request; nothing else is told it.
                            let observed = observedAddrOf (tAddr t)
                            void $ forkIO $
                                serveDHTConnectionObserved st ident (dscServeLimits cfg) observed (AnyTransport t)
                                `finally` atomically (modifyTVar' inbound (subtract 1))
                    -- After a refusal too.
                    acceptLoop st ident cfg listener running inbound

-- | Periodic maintenance: 'rejoin', refresh neighbours (FIND_NODE for our own
-- id), exchange nodes with a few random peers (NODE-EXCHANGE.md section
-- 3), expire stored values and evict stale routing entries, then run
-- the announce hook once per announce period.  Every node that answers
-- one of these requests is recorded with its address.  The first round runs
-- immediately so a freshly started node bootstraps before its first
-- lookup.
maintainLoop :: DHTState -> DHTTransport -> DHTServiceConfig -> [DHTNode]
             -> Maybe (DHTState -> DHTTransport -> IO ()) -> IORef Bool -> IO ()
maintainLoop st transport cfg starting mAnnounce running = go (0 :: Int)
  where
    announceEvery = max 1 (dscAnnounceSeconds cfg `div` max 1 (dscMaintainSeconds cfg))
    go ticks = do
        alive <- readIORef running
        when alive $ do
            let sendRPC = recordAnswering (dhRoutingTable st) (dhtSendRPC transport)
            rejoin st starting `catch` \(_ :: SomeException) -> pure ()
            _ <- iterativeFindNode (dhRoutingTable st) (dhConfig st) sendRPC (dhSelfId st)
                    `catch` \(_ :: SomeException) -> pure []
            _ <- exchangeNodes (dhRoutingTable st) sendRPC
                    `catch` \(_ :: SomeException) -> pure 0
            verifyCandidates st sendRPC `catch` \(_ :: SomeException) -> pure ()
            now <- floor <$> getPOSIXTime
            announceRound (dhSelfAnnounce st) (dhRoutingTable st) sendRPC now
                `catch` \(_ :: SomeException) -> pure ()
            _ <- maintain st now `catch` \(_ :: SomeException) -> pure (0, 0)
            -- A record held back (N2) may be tried again before the next
            -- announce period ('publicationRetryDue'); the period's own
            -- round uses no early retry up.
            due <- if ticks `mod` announceEvery == 0
                then pure True
                else publicationRetryDue (fromIntegral (dscAnnounceSeconds cfg)) st
            case mAnnounce of
                Just announce | due ->
                    announce st transport `catch` \(_ :: SomeException) -> pure ()
                _ -> pure ()
            threadDelay (max 1 (dscMaintainSeconds cfg) * 1000000)
            go (ticks + 1)

-- | While too few networks count, ask some nodes that never answered: a
-- node heard of counts only after a handshake.
verifyCandidates :: DHTState -> SendRPC -> IO ()
verifyCandidates st send = do
    nodes <- dialableNodes (dhRoutingTable st)
    enough <- enoughNetworks (dhStem st) nodes
    unless enough $ do
        silent <- filterM (fmap not . isConnected (dhRoutingTable st) . dhtNodeId) nodes
        some <- randomSample verifyPerRound silent
        mapM_ (\n -> send n (Ping (dhSelfId st))) some
  where
    verifyPerRound = 8

-- | How the node sends an RPC of its own (Dandelion++: forwarding a stem,
-- storing at the closest nodes, checking a fail-safe): the outbound
-- transport, every node that answers recorded with its address.
ownSender :: DHTState -> DHTTransport -> SendRPC
ownSender st transport = recordAnswering (dhRoutingTable st) (dhtSendRPC transport)

-- | The fail-safes of the records this node published or relayed
-- (Dandelion++, NODE-EXCHANGE.md section 4): each second, a record whose
-- timer ended and is not found under its key is stored here and at the
-- closest nodes, so a stem node that drops records cannot hide a user.
stemLoop :: DHTState -> DHTTransport -> IORef Bool -> IO ()
stemLoop st transport running = do
    alive <- readIORef running
    when alive $ do
        now <- floor <$> getPOSIXTime
        sweepRelayClients (dhStem st)
        _ <- runDueFailSafes st (ownSender st transport) now
                `catch` \(_ :: SomeException) -> pure 0
        -- Own arrival checks wait for their answers: each in its thread.
        (mapM_ forkIO =<< dueChecks st (ownSender st transport) now)
                `catch` \(_ :: SomeException) -> pure ()
        threadDelay 1000000
        stemLoop st transport running
