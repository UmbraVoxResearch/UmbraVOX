-- SPDX-License-Identifier: Apache-2.0
-- | The findable switch (D22-06): off by default; switching it on shows
-- first what it exposes, switching it off takes a new DHT key at once.
-- The state is read with 'UmbraVox.App.Findable.findableState'.
module UmbraVox.TUI.RuntimeFindable
    ( toggleFindable
    , setFindable
    , findableWarning
    ) where

import Control.Concurrent (forkIO)
import Control.Monad (void, when)
import Data.IORef (readIORef, writeIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Switches (findableKey, storeSwitch, withSaveNote)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.SelfAnnounce (announceRound)
import UmbraVox.Network.DHT.Service (DHTService(..))
import UmbraVox.Network.DHT.Transport (dhtSendRPC)
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.TUI.Contacts.View (plainModal, showModal)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (startDHTParticipation, stopDHTParticipation)
import UmbraVox.TUI.Types

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]

-- | What switching it on exposes.
findableWarning :: [String]
findableWarning =
    [ "Make this device a findable DHT node?"
    , "Other nodes learn this device's address and DHT"
    , "port, and that UmbraVOX runs there, and pass"
    , "them on. They can follow it while the DHT key"
    , "stays the same: a new key at each start, but the"
    , "address and port do not change with it."
    , "No name, contact or fingerprint is given."
    , "Switching off stops at once and takes a new DHT"
    , "key; others may keep the address about an hour,"
    , "and whoever noted it keeps it." ]

-- | The panel's key: off at once; on only after the warning.
toggleFindable :: AppState -> IO ()
toggleFindable st = do
    on <- readIORef (cfgFindable (asConfig st))
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    case (on, relayOnly) of
        (True, _) -> setFindable st False
        (False, True) -> status st "Relay-only: findable stays off (relays only)"
        (False, False) -> do
            showModal st (plainModal "findable" "Findable" findableWarning
                [ ("Switch on", setFindable st True >> back) ]) { mdClose = back }
  where
    back = writeIORef (asDialogMode st) (Just DlgPrivacy)

-- | Switch it and keep the setting.  The caller of 'True' has shown
-- 'findableWarning'.
setFindable :: AppState -> Bool -> IO ()
setFindable st on = do
    let cfg = asConfig st
    was <- readIORef (cfgFindable cfg)
    writeIORef (cfgFindable cfg) on
    kept <- storeSwitch cfg findableKey on
    logEvent cfg "settings.findable" [("enabled", show on)]
    dht <- readIORef (cfgDHTEnabled cfg)
    if on
        then do
            when dht (announceNow cfg)
            status st (withSaveNote kept
                (if dht then "Findable on: asking nodes to check this device's DHT port"
                 else "Findable on: takes effect when Internet discovery is on"))
        else do
            -- A new key: what others hold no longer answers, and goes
            -- stale.
            offline <- readIORef (cfgOffline cfg)
            restarted <- if was && dht && not offline
                then stopDHTParticipation st >> startDHTParticipation st
                else pure (Right ())
            status st (withSaveNote kept (either ("Findable off; DHT restart failed: " ++)
                (const "Findable off: address may remain for about an hour") restarted))

announceNow :: AppConfig -> IO ()
announceNow cfg = do
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    case mSvc of
        Nothing -> pure ()
        Just dsv -> do
            now <- floor <$> getPOSIXTime
            let st = dsvState dsv
            void . forkIO $ announceRound (dhSelfAnnounce st) (dhRoutingTable st)
                (dhtSendRPC (dsvTransport dsv)) now
