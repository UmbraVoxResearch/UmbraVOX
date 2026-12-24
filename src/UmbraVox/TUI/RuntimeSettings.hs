-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeSettings
    ( restartMDNS
    , stopMDNSManager
    , toggleMDNSSetting
    , togglePersistentStorage
    , closeCurrentDB
    , toggleSettingWithStatus
    , applyDisplayName
    , applyDBPath
    , applyRetentionSetting
    , applyRetentionDays
    , applyDebugLogPath
    , clearSelectedHistoryConfirmed
    ) where

import Control.Exception (SomeException, catch)
import Control.Monad (forM_)
import Data.IORef (IORef, atomicWriteIORef, readIORef, writeIORef, modifyIORef')
import UmbraVox.App.DisplayName (checkDisplayName, keepDisplayName)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (stopMDNSRuntime)
import UmbraVox.App.LanConsent (allowLan, lanShown, revokeLan)
import UmbraVox.App.Switches (withSaveNote)
import UmbraVox.BuildProfile
    ( BuildPluginId(..), pluginEnabled, pluginUnavailableStatus
    )
import UmbraVox.App.Startup (restorePersistentState, setPersistencePreference)
import UmbraVox.App.Nearby (endNearbyRequests)
import UmbraVox.Storage.Anthony (clearConversation, closeDB, pruneMessages)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.Network.LocalNet (LanState(..))
import UmbraVox.TUI.RuntimeNetwork (restartMDNS)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Draft (syncComposer)

emitStatus :: AppState -> String -> IO ()
emitStatus st msg = applyRuntimeEvents st [EventSetStatus msg]

toggleMDNSSetting :: AppState -> IO ()
toggleMDNSSetting st = do
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    here <- lanShown (asConfig st)
    if not (pluginEnabled PluginDiscovery)
        then emitStatus st (pluginUnavailableStatus PluginDiscovery)
        else if relayOnly && not here
        then emitStatus st "Relay-only: Find Nearby stays off (relays only)"
        else if here
        then turnLanOff st
        else turnLanOn st

-- | Off on this network (L22-17): it is forgotten.
turnLanOff :: AppState -> IO ()
turnLanOff st = do
    let cfg = asConfig st
    -- Read before the watcher goes (it clears the view); stopped before the
    -- network is forgotten, so that it cannot remember it again.
    running <- either (const Nothing) id <$> readIORef (lanView (cfgLan cfg))
    ended <- endNearbyRequests cfg
    writeIORef (cfgMDNSEnabled cfg) False
    stopMDNSManager st
    kept <- revokeLan cfg running
    -- Another network may still be remembered: keep watching for it.
    restartMDNS st
    logEvent cfg "settings.mdns" [("enabled", "False")]
    emitStatus st $ withSaveNote kept $
        "Find Nearby OFF" ++ (if ended then "; nearby requests ended" else "")

-- | On for this network: it is remembered, when it can be recognised.
turnLanOn :: AppState -> IO ()
turnLanOn st = do
    let cfg = asConfig st
    allowed <- allowLan cfg
    case allowed of
        Left why -> emitStatus st why
        Right kept -> do
            restartMDNS st
            on <- readIORef (cfgMDNSEnabled cfg)
            logEvent cfg "settings.mdns" [("enabled", show on)]
            offline <- readIORef (cfgOffline cfg)
            emitStatus st $ withSaveNote kept $
                if offline then "Find Nearby ON for this network: starts when you go online"
                else "Find Nearby ON: address visible to your network, with port and a random ID"

-- | The mDNS manager stops through 'stopMDNSRuntime' (App.Shutdown,
-- shared with the lock and Quit since WF-09).
stopMDNSManager :: AppState -> IO ()
stopMDNSManager = stopMDNSRuntime . asConfig

togglePersistentStorage :: AppState -> IO ()
togglePersistentStorage st = do
    if not (pluginEnabled PluginPersistentStorage)
        then emitStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else do
            currentlyEnabled <- readIORef (cfgDBEnabled (asConfig st))
            currentPreference <- readIORef (cfgPersistencePreference (asConfig st))
            let wantsPersistent = currentlyEnabled || currentPreference == Just True
            if wantsPersistent
                then do
                    closeCurrentDB st
                    writeIORef (cfgDBEnabled (asConfig st)) False
                    setPersistencePreference (asConfig st) False
                    emitStatus st "Persistent storage disabled and applied"
                    logEvent (asConfig st) "settings.db_enabled" [("enabled", "False")]
                else do
                    setPersistencePreference (asConfig st) True
                    restored <- restorePersistentState (asConfig st)
                    enabled <- readIORef (cfgDBEnabled (asConfig st))
                    if enabled
                        then emitStatus st ("Persistent storage enabled and applied (" ++ show restored ++ " restored)")
                        else emitStatus st "NOT SAVED: persistent storage unavailable"
                    logEvent (asConfig st) "settings.db_enabled" [("enabled", show enabled)]

closeCurrentDB :: AppState -> IO ()
closeCurrentDB st = do
    mDb <- readIORef (cfgAnthonyDB (asConfig st))
    case mDb of
        Nothing -> pure ()
        Just db -> closeDB db `catch` (\(_ :: SomeException) -> pure ())
    writeIORef (cfgAnthonyDB (asConfig st)) Nothing

toggleSettingWithStatus :: AppState -> String -> IORef Bool -> String -> String -> IO ()
toggleSettingWithStatus st eventName ref enabledMsg disabledMsg = do
    modifyIORef' ref not
    enabled <- readIORef ref
    logEvent (asConfig st) eventName [("enabled", show enabled)]
    emitStatus st (if enabled then enabledMsg else disabledMsg)

applyDisplayName :: AppState -> String -> IO ()
applyDisplayName st val = case checkDisplayName val of
    Left why -> emitStatus st ("Display name not changed: " ++ why)
    Right Nothing -> pure ()
    Right (Just name) -> setDisplayName st name

setDisplayName :: AppState -> String -> IO ()
setDisplayName st name = do
    writeIORef (cfgDisplayName (asConfig st)) name
    kept <- keepDisplayName (asConfig st)
    logEvent (asConfig st) "settings.display_name" [("updated", "true")]
    emitStatus st (either (\e -> "NOT SAVED: display name changed (" ++ e ++ ")") (const "Display name changed") kept)

applyDBPath :: AppState -> String -> IO ()
applyDBPath st val = do
    if not (pluginEnabled PluginPersistentStorage)
        then emitStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else do
            writeIORef (cfgDBPath (asConfig st)) val
            dbOn <- readIORef (cfgDBEnabled (asConfig st))
            if dbOn
                then do
                    closeCurrentDB st
                    restored <- restorePersistentState (asConfig st)
                    enabled <- readIORef (cfgDBEnabled (asConfig st))
                    if enabled
                        then emitStatus st ("Database path updated and applied (" ++ show restored ++ " restored)")
                        else emitStatus st "NOT SAVED: database path failed; switched to ephemeral mode"
                else emitStatus st "Database path updated"
            logEvent (asConfig st) "settings.db_path" [("path", val)]

applyRetentionSetting :: AppState -> Int -> IO ()
applyRetentionSetting st days = do
    if not (pluginEnabled PluginPersistentStorage)
        then emitStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else do
            let cfg = asConfig st
            mDb <- readIORef (cfgAnthonyDB cfg)
            case mDb of
                Nothing ->
                    emitStatus st ("Retention set to " ++ retentionLabel days ++ " (ephemeral mode)")
                Just db ->
                    if days <= 0
                        then emitStatus st "Retention set to forever and applied"
                        else do
                            pruneMessages db days `catch` \(_ :: SomeException) -> pure ()
                            emitStatus st ("Retention set to " ++ retentionLabel days ++ " and applied")
  where
    retentionLabel 0 = "forever"
    retentionLabel n = show n ++ " days"

applyRetentionDays :: AppState -> Int -> IO ()
applyRetentionDays st days = do
    if not (pluginEnabled PluginPersistentStorage)
        then emitStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else do
            writeIORef (cfgRetentionDays (asConfig st)) days
            applyRetentionSetting st days
            logEvent (asConfig st) "settings.retention_days" [("days", show days)]

applyDebugLogPath :: AppState -> FilePath -> IO ()
applyDebugLogPath st val = do
    if not (pluginEnabled PluginRuntimeLogging)
        then emitStatus st (pluginUnavailableStatus PluginRuntimeLogging)
        else do
            writeIORef (cfgDebugLogPath (asConfig st)) val
            logEvent (asConfig st) "settings.debug_log_path" [("path", val)]
            emitStatus st "Runtime log path updated"

clearSelectedHistoryConfirmed :: AppState -> IO ()
clearSelectedHistoryConfirmed st = do
    let cfg = asConfig st
    mDb <- readIORef (cfgAnthonyDB cfg)
    row <- syncComposer st
    forM_ row $ \(sid, si) -> do
        mapM_ (`clearConversation` sid) mDb
        atomicWriteIORef (siHistory si) []
        logEvent cfg "history.clear" [("session_id", show sid)]
