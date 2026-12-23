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

import Control.Concurrent (threadDelay, forkIO)
import Control.Exception (SomeException, bracket, catch)
import Control.Monad (forM_, forever)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicWriteIORef, readIORef, writeIORef, modifyIORef')
import UmbraVox.App.DisplayName (checkDisplayName, keepDisplayName)
import UmbraVox.App.Defaults (mdnsPollIntervalUs)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (stopMDNSRuntime)
import UmbraVox.App.Switches (lanKey, storeSwitch, withSaveNote)
import UmbraVox.BuildProfile
    ( BuildPluginId(..), pluginEnabled, pluginUnavailableStatus
    )
import UmbraVox.App.Startup (restorePersistentState, setPersistencePreference)
import UmbraVox.App.Nearby (endNearbyRequests)
import UmbraVox.Network.MDNS (startMDNS, stopMDNS, getDiscoveredPeers, newNearbyIdent)
import UmbraVox.Protocol.Knock (KnockState(..))
import UmbraVox.Storage.Anthony (clearConversation, closeDB, pruneMessages)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Draft (syncComposer)

emitStatus :: AppState -> String -> IO ()
emitStatus st msg = applyRuntimeEvents st [EventSetStatus msg]

toggleMDNSSetting :: AppState -> IO ()
toggleMDNSSetting st = do
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    on <- readIORef (cfgMDNSEnabled (asConfig st))
    if not (pluginEnabled PluginDiscovery)
        then emitStatus st (pluginUnavailableStatus PluginDiscovery)
        else if relayOnly && not on
        then emitStatus st "Relay-only: Find Nearby stays off (relays only)"
        else do
            -- The LAN switch (owner decision 2026-12-17): one record, kept
            -- in the identity store; 'cfgMDNSEnabled' is whether it runs.
            modifyIORef' (cfgMDNSEnabled (asConfig st)) not
            enabled <- readIORef (cfgMDNSEnabled (asConfig st))
            ended <- if enabled then pure False else endNearbyRequests (asConfig st)
            writeIORef (cfgWantLAN (asConfig st)) enabled
            kept <- storeSwitch (asConfig st) lanKey enabled
            if enabled
                then restartMDNS st
                else stopMDNSManager st
            logEvent (asConfig st) "settings.mdns" [("enabled", show enabled)]
            emitStatus st $ withSaveNote kept $
                (if enabled then "Find Nearby ON: address visible to your network, with port and a random ID"
                 else "Find Nearby OFF")
                ++ (if ended then "; nearby requests ended" else "")

restartMDNS :: AppState -> IO ()
restartMDNS st = do
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    if not (pluginEnabled PluginDiscovery) || relayOnly
        then pure ()
        else do
            stopMDNSManager st
            port <- readIORef (cfgListenPort (asConfig st))
            mIk <- readIORef (cfgIdentity (asConfig st))
            case mIk of
                Nothing -> pure ()
                Just _ -> do
                    -- A new random ID at each start (D22-39).
                    ident <- newNearbyIdent
                    writeIORef (ksNearbyId (cfgKnock (asConfig st))) (Just ident)
                    managerTid <- forkIO (mdnsManagerWorker st port ident)
                    writeIORef (cfgMDNSThread (asConfig st)) (Just managerTid)

-- | The mDNS manager stops through 'stopMDNSRuntime' (App.Shutdown,
-- shared with the lock and Quit since WF-09).
stopMDNSManager :: AppState -> IO ()
stopMDNSManager = stopMDNSRuntime . asConfig

mdnsManagerWorker :: AppState -> Int -> ByteString -> IO ()
mdnsManagerWorker st port ident =
    -- Security review 2026-12-17, L1: 'bracket' masks the start, so a kill
    -- (LAN turned off, a stop change) that arrives while mDNS starts still
    -- stops the announcing thread; with 'finally' after the start, a kill
    -- in between left it announcing.
    bracket (startMDNS port ident) (stopMDNS . snd) $ \(peersRef, _) ->
        forever $ do
            peers <- getDiscoveredPeers peersRef
            writeIORef (cfgMDNSPeers (asConfig st)) peers
            threadDelay mdnsPollIntervalUs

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
