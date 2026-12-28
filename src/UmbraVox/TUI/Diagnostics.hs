-- SPDX-License-Identifier: Apache-2.0
-- | Network Diagnostics (A8 package 2): readiness, the route of the selected
-- conversation and counts.  No address, key, capability or name of anyone,
-- so the screen can be copied into a report.
module UmbraVox.TUI.Diagnostics
    ( openDiagnostics
    , selectedSession
    ) where

import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.IORef (readIORef, writeIORef)
import Data.List (nub)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Map.Strict as Map

import UmbraVox.App.Connectivity
import UmbraVox.App.Delivery (unconfirmed)
import UmbraVox.Chat.Contacts (Contact(..), contactListToList)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Identity.Store (ContactState(..))
import UmbraVox.TUI.Guides (troubleshooting)
import UmbraVox.App.Relays (relayCount)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.RuntimeNetwork
    (cardReachInputsUsing, redialContact, startDHTParticipation, stopDHTParticipation)
import UmbraVox.TUI.Types

-- | The conversation selected in the list, if any.
selectedSession :: AppState -> IO (Maybe SessionInfo)
selectedSession st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    sel <- readIORef (asSelected st)
    pure (listToMaybe (drop (max 0 sel) (Map.elems sessions)))

openDiagnostics :: AppState -> IO ()
openDiagnostics st = do
    let cfg = asConfig st
    internet <- internetState cfg
    local <- localState cfg
    selected <- selectedSession st
    listening <- isJust <$> readIORef (cfgListenerThread cfg)
    relays <- relayCount cfg
    sessions <- Map.elems <$> readIORef (cfgSessions cfg)
    -- Only whether it would be published is shown: no name is looked up on
    -- the interface's thread.
    -- Any relay in use is published, also a provisional one.
    let someRelay c = (\n -> [ RelayEntry "" 0 mempty | n > 0 ]) <$> relayCount c
    card <- cardReachInputsUsing someRelay cfg
    let routes = map (routeText . Just) sessions
        count r = show (length (filter (== r) routes))
    showModal st $ plainModal "diagnostics" "Network Diagnostics"
        [ "Internet discovery: " ++ netStateText internet
        , "Find Nearby: " ++ netStateText local
        , "Direct connections in: " ++ (if listening then "port open" else "none")
        , "Relays in use: " ++ show relays
        , "Conversations: " ++ count "direct" ++ " direct, " ++ count "through a relay"
            ++ " through a relay"
        , "Selected conversation: " ++ routeText selected
        , "Card published for requests: " ++ either ("no, " ++) (const "when discovery is joined") card ]
        [ ("Refresh", openDiagnostics st), ("Retry", retry st)
        , ("Help", writeIORef (asDialogScroll st) 0 >> writeIORef (asDialogMode st) (Just troubleshooting)) ]

-- | Try again now what is waiting, only as the settings already permit: the
-- selected conversation and those with unsent messages that are not
-- connected, pending requests, and the DHT join.
retry :: AppState -> IO ()
retry st = do
    let cfg = asConfig st
    offline <- readIORef (cfgOffline cfg)
    said <- if offline then pure "Retry: you are offline, nothing was tried" else do
        peers <- waitingPeers st
        mapM_ (redialContact st . Fingerprint) peers
        dht <- retryDHT st
        pure ("Retry: " ++ show (length peers) ++ " contact(s) tried" ++ dht)
    openDiagnostics st
    setStatus st said

waitingPeers :: AppState -> IO [ByteString]
waitingPeers st = do
    let cfg = asConfig st
    sessions <- Map.toList <$> readIORef (cfgSessions cfg)
    peers <- readIORef (cfgSessionPeers cfg)
    selected <- readIORef (asSelected st)
    waiting <- forM (zip [0 ..] sessions) $ \(i, (sid, si)) -> do
        status <- readIORef (siStatus si)
        unsent <- unconfirmed si
        pure [ sid | status == Offline, i == selected || unsent ]
    pending <- filter ((== ContactPending) . contactState) . contactListToList <$> readIORef (cfgContacts cfg)
    let ofSessions = mapMaybe (`Map.lookup` peers) (concat waiting)
        asked = [ fp | c <- pending, let Fingerprint fp = contactFingerprint c ]
    pure (nub (ofSessions ++ asked))

-- | Join again when discovery is wanted and nothing was reached.
retryDHT :: AppState -> IO String
retryDHT st = do
    let cfg = asConfig st
    wanted <- readIORef (cfgWantDHT cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    state <- internetState cfg
    case state of
        NetJoined _ -> pure ""
        _ | not wanted || relayOnly -> pure ""
        _ -> do
            stopDHTParticipation st
            started <- startDHTParticipation st
            pure (either ("; Internet discovery: " ++) (const "; joining Internet discovery again") started)
