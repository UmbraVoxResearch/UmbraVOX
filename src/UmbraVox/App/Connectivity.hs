-- SPDX-License-Identifier: Apache-2.0
-- | What is really happening with discovery, apart from what the user
-- switched on (A8 package 2, review finding R16): off, joining, joined or
-- unavailable with a reason, for Internet discovery and for the local
-- network.  Counts and reasons only, never anyone's address or key.
module UmbraVox.App.Connectivity
    ( NetState(..)
    , netStateText
    , internetState
    , localState
    , routeText
    ) where

import Control.Monad (filterM)
import Data.IORef (readIORef)
import Data.List (isPrefixOf, stripPrefix)
import GHC.Conc (ThreadStatus(..), threadStatus)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Nearby (nearbyPeers)
import UmbraVox.Network.LocalNet (LanState(..))
import UmbraVox.App.Types (SessionInfo(..))
import UmbraVox.BuildProfile (buildSupportsDiscovery)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.RoutingTable (findClosestAddressed, isConnected)
import UmbraVox.Network.DHT.Service (DHTService(..))
import UmbraVox.Network.DHT.Types (DHTNode(..))
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.Network.TransportClass (anyInfo)

data NetState
    = NetOff
    | NetJoining String
    | NetJoined String
    | NetUnavailable String
    deriving stock (Eq, Show)

netStateText :: NetState -> String
netStateText NetOff = "Off"
netStateText (NetJoining why) = "Joining: " ++ why
netStateText (NetJoined what) = "Joined: " ++ what
netStateText (NetUnavailable why) = "Unavailable: " ++ why

-- | Why nothing can run whatever is switched on.
blocked :: AppConfig -> IO (Maybe String)
blocked cfg = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    pure (lookup True
        [ (not buildSupportsDiscovery, "not in this build"), (offline, "offline")
        , (locked, "locked"), (relayOnly, "relay-only is on") ])

-- | @wanted@ is the user's switch; @running@ looks only when it may run.
whenWanted :: AppConfig -> Bool -> IO NetState -> IO NetState
whenWanted _ False _ = pure NetOff
whenWanted cfg True running = blocked cfg >>= maybe running (pure . NetUnavailable)

internetState :: AppConfig -> IO NetState
internetState cfg = do
    wanted <- readIORef (cfgWantDHT cfg)
    whenWanted cfg wanted $ do
        on <- readIORef (cfgDHTEnabled cfg)
        service <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
        case service of
            Just s | on -> do
                let table = dsvState s
                nodes <- findClosestAddressed (dhRoutingTable table) (dhSelfId table) 100
                -- A starting node is in the table before it has answered.
                answered <- filterM (isConnected (dhRoutingTable table) . dhtNodeId) nodes
                pure $ if null answered
                    then NetJoining "no other node reached yet"
                    else NetJoined (show (length nodes) ++ " node(s) known")
            _ -> pure (NetUnavailable "could not start")

localState :: AppConfig -> IO NetState
localState cfg = do
    wanted <- readIORef (cfgWantLAN cfg)
    view <- readIORef (lanView (cfgLan cfg))
    whenWanted cfg wanted $ either (pure . NetUnavailable . lanReason) (const running) view
  where
    running = do
        thread <- readIORef (cfgMDNSThread cfg)
        status <- traverse threadStatus thread
        case status of
            Just s | s /= ThreadFinished && s /= ThreadDied -> do
                found <- length <$> nearbyPeers cfg
                pure $ if found == 0
                    then NetJoining "announcing; no one heard yet"
                    else NetJoined (show found ++ " found")
            _ -> pure (NetUnavailable "could not start")

-- | The gate's reason without its heading.
lanReason :: String -> String
lanReason why = dropWhile (\c -> c == ':' || c == ' ') (maybe why id (stripPrefix "Find Nearby is off" why))

-- | How the selected conversation is connected.
routeText :: Maybe SessionInfo -> String
routeText selected = case selected >>= siTransport of
    Nothing -> "none"
    Just t
        | "relay:" `isPrefixOf` anyInfo t -> "through a relay"
        | "proxy:" `isPrefixOf` anyInfo t -> "through your proxy"
        | otherwise -> "direct"
