-- SPDX-License-Identifier: Apache-2.0
-- | Network Diagnostics (A8 package 2): readiness, the route of the selected
-- conversation and counts.  No address, key, capability or name of anyone,
-- so the screen can be copied into a report.
module UmbraVox.TUI.Diagnostics
    ( openDiagnostics
    , selectedSession
    ) where

import Data.IORef (readIORef)
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Map.Strict as Map

import UmbraVox.App.Connectivity
import UmbraVox.App.Relays (hasRelay, relayCount)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.RuntimeNetwork (cardReachInputsUsing)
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
    let someRelay c = (\yes -> [ RelayEntry "" 0 mempty | yes ]) <$> hasRelay c
    card <- cardReachInputsUsing someRelay cfg
    let routes = map (routeText . Just) sessions
        count r = show (length (filter (== r) routes))
    showModal st $ plainModal "diagnostics" "Network Diagnostics"
        [ "Internet discovery: " ++ netStateText internet
        , "Find Nearby: " ++ netStateText local
        , "Direct connections in: " ++ (if listening then "port open" else "none")
        , "Relays configured: " ++ show relays
        , "Conversations: " ++ count "direct" ++ " direct, " ++ count "through a relay"
            ++ " through a relay"
        , "Selected conversation: " ++ routeText selected
        , "Card published for requests: " ++ either ("no, " ++) (const "when discovery is joined") card ]
        [ ("Refresh", openDiagnostics st) ]
