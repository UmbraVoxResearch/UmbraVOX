-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeCommand
    ( RuntimeCommand(..)
    , commandForMenuItem
    , runRuntimeCommand
    , wrapSelectionMarkersLink, writeComposer
    ) where

import UmbraVox.TUI.ConnectionScreen (openConnection)
import UmbraVox.TUI.Invitations (openInvitations)
import UmbraVox.TUI.Invite (openInvite)
import UmbraVox.TUI.PasteInvite (openPaste)
import Data.Maybe (listToMaybe)
import UmbraVox.Edit.Markup (links)
import UmbraVox.TUI.Composer (whenComposer)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Draft (notePrompt, sameConversation)
import UmbraVox.App.Capabilities (requireCapability)
import UmbraVox.App.Shutdown (lockedRefused)
import UmbraVox.BuildProfile (BuildPluginId(..), pluginEnabled, pluginUnavailableStatus)
import UmbraVox.TUI.Constants (composerFullNote, fitsComposer)
import UmbraVox.TUI.Actions
    ( startExport, startImport, renameContact
    , sendCurrentMessage, confirmQuit, setStatus
    )
import Control.Monad (unless, void, when)
import Data.IORef (atomicModifyIORef', readIORef, writeIORef, modifyIORef')
import Data.Either (isRight)
import Data.List (nub)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Set as Set
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.Plugin.Registry
    ( resolveEnable, enablePlugin, disablePlugin )
import qualified UmbraVox.Plugin.Registry as Registry
import UmbraVox.Edit.Format
import UmbraVox.Edit.Picker (newPicker)
import UmbraVox.Edit.Line (Line(..), lineSpan)
import UmbraVox.TUI.Editing (composerLine, composerMask, putComposer)
import UmbraVox.TUI.RuntimeEvent
    ( RuntimeEvent(..), applyRuntimeEvents )
import UmbraVox.TUI.RuntimeSettings
    ( toggleMDNSSetting, togglePersistentStorage
    , toggleSettingWithStatus
    , applyDisplayName, applyDBPath, applyRetentionDays
    , applyDebugLogPath, clearSelectedHistoryConfirmed
    )
import UmbraVox.TUI.RuntimeNetwork
    ( applyListenPort, connectGroupTargets, connectToPeer, connectWithCard, dhtBootstrapEntry, startDHTParticipation
    , startListenerOnPort, stopDHTParticipation, getOrCreateIdentity, listAnnouncedRelays, syncListener )
import UmbraVox.TUI.Contacts.Blocked (openBlockedContacts)
import UmbraVox.TUI.Contacts.Nearby (openNearby)
import UmbraVox.TUI.BootstrapScreen (offerBootstrapNode, openBootstrap)
import UmbraVox.TUI.Contacts.Manage (openManageContacts, openRemoveContact)
import UmbraVox.TUI.Reconnect (openReconnect, reconnectAll)
import UmbraVox.TUI.Contacts.Share (openMyIdentity, openShareContact)
import UmbraVox.TUI.Guides (gettingStarted, troubleshooting)
import UmbraVox.TUI.Contacts.AddContact (openAddContact)
import UmbraVox.TUI.Contacts.NewConversation (openNewConversation)
import UmbraVox.TUI.Contacts.Requests (openRequests)
import UmbraVox.TUI.IdentityPayload (decodeIdentityHex)
import UmbraVox.TUI.Diagnostics (openDiagnostics)
import UmbraVox.TUI.RuntimeRelay (applyRelaySetting)
import UmbraVox.TUI.RuntimeFindable (toggleFindable)
import UmbraVox.TUI.RuntimeReach
    (toggleNearbyRequests, toggleOffline, togglePathMode, toggleRelayOnly, toggleRequestPolicy)
import UmbraVox.TUI.RuntimeLock (askResetPassphrase, lockedStatus)
import UmbraVox.TUI.Cover (coverScreen)
import UmbraVox.App.Switches (dhtKey, findableKey, storeSettings, storeSwitch, withSaveNote)
import UmbraVox.App.Startup
    ( refreshPackagedPluginCatalog
    , refreshTransportProviderCatalog
    )
import UmbraVox.Chat.Contacts
    ( Contact(..), contactListToList )
import UmbraVox.Chat.Groups
    ( createGroupWithContacts, inviteMember, rekeyGroup, removeMember )
import UmbraVox.Identity.Pin (Fingerprint, fromHex, parseFingerprint, toHex)
import UmbraVox.Protocol.Group
    ( GroupId(..), groupStateEpoch, groupStateGroupId, groupStateRoster
    , rosterSize )
import UmbraVox.Storage.Anthony (saveSetting)

-- | The command behind a menu item: the same list the menu renders
-- ('menuTabEntries'), so an item the profile refuses has no command to
-- reach by index either.
commandForMenuItem :: MenuTab -> Int -> Maybe RuntimeCommand
commandForMenuItem tab idx = case menuTabEntries tab !!? idx of
    Just (_, cmd) -> Just cmd
    Nothing -> Nothing

(!!?) :: [a] -> Int -> Maybe a
(!!?) [] _ = Nothing
(!!?) (x:_) 0 = Just x
(!!?) (_:xs) n = (!!?) xs (n - 1)

-- | Dispatch a runtime command to its top-level handler.
--
-- Every route (menu, shortcut, mouse click, prompt callback, toolbar)
-- comes through here, so this is where a capability the profile refuses
-- fails closed whatever path reached the command: the command's
-- capability ('commandCapability') is required before it runs, and the
-- refusal is the status line ('capabilityRefusal').  Rendering leaves the
-- same commands out ('menuTabEntries').
runRuntimeCommand :: AppState -> RuntimeCommand -> IO ()
runRuntimeCommand st cmd = do
    locked <- readIORef (cfgLocked (asConfig st))
    hidden <- behindCover st
    -- Behind the cover nothing else runs either.
    -- While locked (WF-09) nothing runs but Quit (the same teardown as the
    -- lock) and Lock itself (idempotent); the refusal is the locked
    -- screen's status line.
    if hidden && cmd /= CmdQuit && cmd /= CmdLock
        then when locked (lockedStatus st lockedRefused)
        else case maybe (Right ()) requireCapability (commandCapability cmd) of
            Left reason -> setStatus st reason
            Right () -> dispatchCommand st cmd

dispatchCommand :: AppState -> RuntimeCommand -> IO ()
dispatchCommand st cmd = case cmd of
    CmdOpenNewConversation -> openNewConversation st (openAddContact st)
    CmdOpenBrowse          -> openNearby st
    CmdOpenDiagnostics     -> openDiagnostics st
    CmdOpenVerify          -> applyRuntimeEvents st [EventSetDialog (Just DlgVerify)]
    CmdShowHelp            -> applyRuntimeEvents st [EventSetDialog (Just DlgHelp)]
    CmdShowAbout           -> applyRuntimeEvents st [EventSetDialog (Just DlgAbout)]
    CmdShowGettingStarted  -> applyRuntimeEvents st [EventSetDialog (Just gettingStarted)]
    CmdShowTroubleshooting -> applyRuntimeEvents st [EventSetDialog (Just troubleshooting)]
    CmdShowMyIdentity      -> openMyIdentity st (openFormatPrompt st "Set Display Name" (setName st))
    CmdEditDisplayName     -> openFormatPrompt st "Set Display Name" (setName st)
    CmdOpenSettings        -> openSettingsDialog st
    CmdOpenKeys            -> openKeysDialog st
    CmdRenameContact       -> renameContact st
    CmdToggleRichText      -> toggleRichTextSetting st
    CmdInsertBold          -> insertBoldMarker st
    CmdInsertItalic        -> insertItalicMarker st
    CmdInsertUnderline     -> insertUnderlineMarker st
    CmdInsertColor         -> insertColorMarker st
    CmdInsertLink          -> openLinkDialog st
    CmdInsertEmoji         -> openEmojiPickerDialog st
    CmdSendCurrentMessage  -> sendCurrentMessage st
    CmdClearInput          ->
        applyRuntimeEvents st [EventSetInput "", EventSetStatus "Input cleared"]
    CmdSetListenPort p     -> applyListenPort st p
    CmdStartListener p     -> startListenerOnPort st p "dialog"
    CmdConnectPeer h mPort -> connectToPeer st h mPort
    CmdConnectGroup peers  -> connectGroupTargets st peers
    CmdSetDisplayName val  -> applyDisplayName st val
    CmdSetDBPath val       -> applyDBPath st val
    CmdSetRetentionDays n  -> applyRetentionDays st n
    CmdSetDebugLogPath val -> applyDebugLogPath st val
    CmdClearSelectedHistory -> clearSelectedHistoryConfirmed st
    -- LAN on opens the listener, LAN off closes it unless an advertised
    -- endpoint keeps it open (privacy review F3/F4).
    CmdToggleMDNS          -> unlessOffline st (toggleMDNSSetting st >> void (syncListener st "settings"))
    CmdOpenPrivacy         -> do
        writeIORef (asDialogScroll st) 0
        writeIORef (asDialogMode st) (Just DlgPrivacy)
    CmdToggleRequests      -> toggleRequestPolicy st
    CmdToggleNearby        -> toggleNearbyRequests st
    CmdToggleRelayOnly     -> toggleRelayOnly st
    CmdOpenRequests        -> openRequests st
    CmdFindNearby          -> openNearby st
    CmdShowContactCard     -> openShareContact st
    CmdConnectCard uri     -> unlessOffline st (connectWithCard st [] uri)
    CmdToggleDHT           -> unlessOffline st (offeringNode st (toggleDiscoverySource st DiscDHT))
    CmdTogglePath          -> togglePathMode st
    -- Off works offline too (the lock has refused above); on does not.
    CmdToggleFindable      -> do
        on <- readIORef (cfgFindable (asConfig st))
        if on then toggleFindable st else unlessOffline st (toggleFindable st)
    CmdToggleOffline       -> toggleOffline st
    CmdLock                -> coverScreen st
    CmdSetRelays raw       -> getOrCreateIdentity (asConfig st) >>= \ik -> applyRelaySetting st ik raw
    -- N1: the dialog, and a listing unless one succeeded (it says what
    -- is off instead of listing; such a refusal or a failure may no
    -- longer hold, so it is not kept).
    CmdOpenAnnouncedRelays -> do
        writeIORef (asDialogScroll st) 0
        writeIORef (cfgAnnouncedRelaySel (asConfig st)) 0
        writeIORef (asDialogMode st) (Just DlgAnnouncedRelays)
        listed <- readIORef (cfgAnnouncedRelays (asConfig st))
        unless (maybe False isRight listed) $ do
            writeIORef (cfgAnnouncedRelays (asConfig st)) Nothing
            listAnnouncedRelays st
    CmdTogglePersistentStorage -> togglePersistentStorageSetting st
    CmdToggleAutoSave      -> toggleAutoSaveSetting st
    CmdToggleDebugLogging  -> toggleDebugLoggingSetting st
    CmdTogglePlugin pid    -> togglePluginById st pid
    CmdExportChat          -> exportChatWhenAvailable st
    CmdImportChat          -> runChatImport st
    CmdOpenRegenKey        -> askResetPassphrase st
    CmdOpenExportWarn      -> openExportWarnDialog st
    CmdOpenImportKey       -> openImportKeyDialog st
    CmdToggleKeyInfo       -> toggleKeyInfoDisplay st
    CmdAddContact          -> openAddContact st
    CmdInvite              -> openInvite st (openPaste st)
    CmdPasteInvite         -> openPaste st
    CmdInvitations         -> openInvitations st
    CmdConnection          -> openConnection st
    CmdOpenBootstrap       -> openBootstrap st
    CmdManageContacts      -> openManageContacts st
    CmdBlockedContacts     -> openBlockedContacts st
    CmdRemoveContact       -> openRemoveContact st
    CmdReconnect           -> openReconnect st
    CmdReconnectAll        -> reconnectAll st
    CmdCreateGroup         -> promptCreateGroup st
    CmdInviteGroupMember   -> promptInviteGroupMember st
    CmdRemoveGroupMember   -> promptRemoveGroupMember st
    CmdRekeyGroup          -> promptRekeyGroup st
    CmdNewBridgeChat       -> applyRuntimeEvents st [EventSetDialog (Just DlgBridgeSelect)]
    CmdToggleDiscoverySource srcIx ->
        unlessOffline st (offeringNode st (toggleDiscoverySourceByIndex st srcIx))
    CmdQuit                -> confirmQuit st

-- | Switch a discovery source; when that turned the DHT on without any node
-- to start from, offer to add one.
offeringNode :: AppState -> IO () -> IO ()
offeringNode st switch = do
    before <- readIORef (cfgDHTEnabled (asConfig st))
    switch
    void (syncListener st "settings")
    unless before (offerBootstrapNode st)

-- | The answer of the display name prompt; empty changes nothing.
setName :: AppState -> String -> IO ()
setName st val = unless (null val) (runRuntimeCommand st (CmdSetDisplayName val))

-- | Refresh the plugin and transport catalogs, then open the settings dialog.
openSettingsDialog :: AppState -> IO ()
openSettingsDialog st = do
    refreshPackagedPluginCatalog (asConfig st)
    refreshTransportProviderCatalog (asConfig st)
    applyRuntimeEvents st [EventSetDialogTab 0, EventSetDialog (Just DlgSettings)]

-- | Generate an identity key pair on demand and open the keys dialog.
openKeysDialog :: AppState -> IO ()
openKeysDialog st = do
    mIk <- readIORef (cfgIdentity (asConfig st))
    case mIk of
        Nothing -> do
            ik <- genIdentity
            writeIORef (cfgIdentity (asConfig st)) (Just ik)
        Just _  -> pure ()
    applyRuntimeEvents st [EventSetDialog (Just DlgKeys)]

-- | Toggle rich-text rendering and persist the new preference.
toggleRichTextSetting :: AppState -> IO ()
toggleRichTextSetting st = do
    enabled <- readIORef (asRichText st)
    let newEnabled = not enabled
    writeIORef (asRichText st) newEnabled
    mDb <- readIORef (cfgAnthonyDB (asConfig st))
    case mDb of
        Just db -> saveSetting db "rich_text" (if newEnabled then "on" else "off")
        Nothing -> pure ()
    setStatus st (if newEnabled then "Rich text enabled" else "Rich text disabled")

-- | Apply @f@ to the selection or the word at the cursor; with neither,
-- run @ask@ for a text.
formatOr :: AppState -> Format -> IO () -> IO ()
formatOr st f ask = do
    l <- composerLine st
    mask <- composerMask st (lnText l)
    case applyFormat f mask l of
        Right new -> whenComposer st $ do
            writeIORef (asRichText st) True
            putComposer st new
            applyRuntimeEvents st [EventSetStatus "Applied formatting"]
        Left _ -> ask

insertBoldMarker, insertItalicMarker, insertUnderlineMarker, insertColorMarker :: AppState -> IO ()
insertBoldMarker st = formatOr st Bold $
    openComposerPrompt st "Bold text" (\val -> wrapSnippet st ("**" ++ val ++ "**"))
insertItalicMarker st = formatOr st Italic $
    openComposerPrompt st "Italic text" (\val -> wrapSnippet st ("*" ++ val ++ "*"))
insertUnderlineMarker st = formatOr st Underline $
    openComposerPrompt st "Underline text" (\val -> wrapSnippet st ("<u>" ++ val ++ "</u>"))
insertColorMarker st = do
    target <- composerTarget st
    case target of
        Just _ -> openComposerPrompt st "Selection color" $ \colorName ->
            if null colorName
                then setStatus st "Color insert requires a color name"
                else formatOr st (Color colorName) (pure ())
        Nothing -> openComposerPrompt st "Color" $
            \val -> case break (== '|') val of
                ([], _) -> setStatus st "Color insert expects color|text"
                (_, []) -> setStatus st "Color insert expects color|text"
                (colorName, _:txt) ->
                    wrapSnippet st ("<font color=\"" ++ colorName ++ "\">" ++ txt ++ "</font>")

-- | The selection or word a format would act on, with its text.
composerTarget :: AppState -> IO (Maybe (Int, Int, String))
composerTarget st = do
    l <- composerLine st
    mask <- composerMask st (lnText l)
    pure $ fmap (\(a, b) -> (a, b, take (b - a) (drop a (lnText l)))) (formatTarget mask l)

-- | The link dialog, with the selection or word as its text.  On a text
-- that is a link already, with that link's text and address.
openLinkDialog :: AppState -> IO ()
openLinkDialog st = do
    l <- composerLine st
    mask <- composerMask st (lnText l)
    notePrompt st
    let open select txt url focus = do
            mapM_ (\(a, b) -> putComposer st l { lnCursor = b, lnAnchor = Just a }) select
            writeIORef (asLinkText st) txt
            writeIORef (asLinkUrl st) url
            writeIORef (asLinkFocus st) focus
            writeIORef (asDialogMode st) (Just DlgInsertLink)
            writeIORef (asDialogScroll st) 0
        -- The link the Link format would take off is the one to edit.
        existing = case applyFormat (Link "") mask l of
            Right off -> listToMaybe
                [ found | found@(a, b, label, _) <- links (lnText l)
                , take a (lnText l) ++ label ++ drop b (lnText l) == lnText off ]
            Left _ -> Nothing
    case existing of
        Just (a, b, label, url) -> open (Just (a, b)) label url 1
        Nothing -> do
            target <- composerTarget st
            let selText = maybe "" (\(_, _, s) -> s) target
            -- The word becomes the selection: what the link will replace.
            open (fmap (\(a, b, _) -> (a, b)) target) selText "" (if null selText then 0 else 1)

-- | Reset the emoji picker state and open the picker dialog.
openEmojiPickerDialog :: AppState -> IO ()
openEmojiPickerDialog st = do
    notePrompt st
    writeIORef (asPicker st) newPicker
    writeIORef (asEmojiSearch st) ""
    writeIORef (asEmojiCategory st) 0
    writeIORef (asEmojiPage st) 0
    applyRuntimeEvents st [EventSetDialog (Just DlgEmojiPicker)]

-- | Toggle persistent storage, reporting when the plugin is unavailable.
togglePersistentStorageSetting :: AppState -> IO ()
togglePersistentStorageSetting st =
    if not (pluginEnabled PluginPersistentStorage)
        then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginPersistentStorage)]
        else togglePersistentStorage st

-- | Toggle auto-save, reporting when the plugin is unavailable.
toggleAutoSaveSetting :: AppState -> IO ()
toggleAutoSaveSetting st =
    if not (pluginEnabled PluginPersistentStorage)
        then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginPersistentStorage)]
        else toggleSettingWithStatus st "settings.auto_save" (cfgAutoSaveMessages (asConfig st))
            "Auto-save messages enabled"
            "Auto-save messages disabled"

-- | Toggle runtime debug logging, reporting when the plugin is unavailable.
toggleDebugLoggingSetting :: AppState -> IO ()
toggleDebugLoggingSetting st =
    if not (pluginEnabled PluginRuntimeLogging)
        then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginRuntimeLogging)]
        else toggleSettingWithStatus st "settings.debug_logging" (cfgDebugLogging (asConfig st))
            "Runtime debug logging enabled"
            "Runtime debug logging disabled"

-- | Enable or disable a plugin, resolving its dependencies when enabling.
togglePluginById :: AppState -> String -> IO ()
togglePluginById st pid = do
    reg <- readIORef (cfgPluginRegistry (asConfig st))
    if Registry.pluginEnabled pid reg
        then do
            modifyIORef' (cfgPluginRegistry (asConfig st)) (disablePlugin pid)
            applyRuntimeEvents st [EventSetStatus ("Plugin disabled: " ++ pid)]
        else
            case resolveEnable pid reg of
                Left err ->
                    applyRuntimeEvents st [EventSetStatus ("Plugin error: " ++ err)]
                Right toEnable -> do
                    let newIds = filter (\p -> not (Registry.pluginEnabled p reg)) (nub toEnable)
                    modifyIORef' (cfgPluginRegistry (asConfig st))
                        (\r -> foldr enablePlugin r toEnable)
                    let msg = if null newIds || newIds == [pid]
                            then "Plugin enabled: " ++ pid
                            else "Plugin enabled: " ++ pid ++ " (+ " ++
                                 show (length newIds - 1) ++ " deps)"
                    applyRuntimeEvents st [EventSetStatus msg]

-- | Export the chat when the chat-transfer plugin is available.
exportChatWhenAvailable :: AppState -> IO ()
exportChatWhenAvailable st
    | pluginEnabled PluginChatTransfer = startExport st
    | otherwise = applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginChatTransfer)]

-- | Import a chat when the chat-transfer plugin is available.
runChatImport :: AppState -> IO ()
runChatImport st
    | pluginEnabled PluginChatTransfer = startImport st
    | otherwise = applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginChatTransfer)]

-- | Reset the export warning checkbox state and open the dialog.
openExportWarnDialog :: AppState -> IO ()
openExportWarnDialog st = do
    writeIORef (asRegenCheckbox st) False
    writeIORef (asDialogMode st) (Just DlgExportWarn)
    writeIORef (asDialogScroll st) 0

-- | Open the import-key prompt (development builds: the dispatcher
-- refused the command already in the strict profile).  A payload that
-- does not decode to a full identity key is refused and nothing changes.
openImportKeyDialog :: AppState -> IO ()
openImportKeyDialog st = openFormatPrompt st "Import Identity Key" $ \val -> do
    mIk <- decodeIdentityHex val
    case mIk of
        Just ik -> do
            writeIORef (cfgIdentity (asConfig st)) (Just ik)
            setStatus st "Identity key imported."
        Nothing -> setStatus st "Invalid key payload."

-- | Toggle the identity key info display.
toggleKeyInfoDisplay :: AppState -> IO ()
toggleKeyInfoDisplay st = do
    shown <- readIORef (asShowIdentity st)
    let newShown = not shown
    writeIORef (asShowIdentity st) newShown
    setStatus st (if newShown then "Key info shown" else "Key info hidden")

-- | Prompt for member fingerprints and create a group from them.
promptCreateGroup :: AppState -> IO ()
promptCreateGroup st =
    openFormatPrompt st "Create group" $
        \val -> createGroupFromPrompt st val

-- | Prompt for a group id and member fingerprint, then invite that member.
promptInviteGroupMember :: AppState -> IO ()
promptInviteGroupMember st =
    openFormatPrompt st "Invite to group" $ \val ->
        case parseGroupTarget val of
            Nothing -> setStatus st "Expected groupIdHex,fingerprint"
            Just (gid, fp) -> do
                r <- inviteMember (asConfig st) gid fp
                setStatus st (either (\e -> "Invite failed: " ++ show e)
                    (\gs -> "Invited; epoch " ++ show (groupStateEpoch gs)) r)

-- | Prompt for a group id and member fingerprint, then remove that member.
promptRemoveGroupMember :: AppState -> IO ()
promptRemoveGroupMember st =
    openFormatPrompt st "Remove from group" $ \val ->
        case parseGroupTarget val of
            Nothing -> setStatus st "Expected groupIdHex,fingerprint"
            Just (gid, fp) -> do
                r <- removeMember (asConfig st) gid fp
                setStatus st (either (\e -> "Remove failed: " ++ show e)
                    (\gs -> "Removed; epoch " ++ show (groupStateEpoch gs)) r)

-- | Prompt for a group id and rekey that group.
promptRekeyGroup :: AppState -> IO ()
promptRekeyGroup st =
    openFormatPrompt st "Rekey group" $ \val ->
        case parseGroupId val of
            Nothing -> setStatus st "Expected a 64-hex group id"
            Just gid -> do
                r <- rekeyGroup (asConfig st) gid
                setStatus st (either (\e -> "Rekey failed: " ++ show e)
                    (\gs -> "Rekeyed; epoch " ++ show (groupStateEpoch gs)) r)

-- | Toggle the discovery source at the given index in the bounded source list.
toggleDiscoverySourceByIndex :: AppState -> Int -> IO ()
toggleDiscoverySourceByIndex st srcIx = do
    let sources = [minBound .. maxBound] :: [DiscoverySource]
    if srcIx >= 0 && srcIx < length sources
        then toggleDiscoverySource st (sources !! srcIx)
        else pure ()

-- | Offline: the switches wait until the user goes online.
unlessOffline :: AppState -> IO () -> IO ()
unlessOffline st act = do
    -- Locked refuses first (WF-09): the dispatcher already refuses every
    -- command but Quit; this keeps the network-only paths closed whatever
    -- reaches them.
    locked <- readIORef (cfgLocked (asConfig st))
    offline <- readIORef (cfgOffline (asConfig st))
    if locked
        then applyRuntimeEvents st [EventSetStatus lockedRefused]
        else if offline
            then applyRuntimeEvents st [EventSetStatus "Offline: go online first (o in the Privacy panel, F5)"]
            else act

-- | Toggle one discovery source: the DHT entry starts or stops node
-- participation, every other entry flips its stored preference.
toggleDiscoverySource :: AppState -> DiscoverySource -> IO ()
toggleDiscoverySource st src = do
    let cfg = asConfig st
    currentlyEnabled <- Set.member src <$> readIORef (cfgDiscoverySources cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    if relayOnly && not currentlyEnabled && src `elem` [DiscDHT, DiscMDNS]
    then applyRuntimeEvents st [EventSetStatus ("Relay-only: discovery stays off (relays only)")]
    -- One record for LAN (owner decision 2026-12-17): the Discovery entry is
    -- the same switch as Settings > Simple > 3 and the Privacy panel.
    else if src == DiscMDNS then toggleMDNSSetting st
    else if src == DiscDHT
        then
            -- MVP-NET-DHT: the DHT source toggle runs the
            -- Noise IK node (listener, transport, maintenance).
            -- The DHT switch: kept in the identity store (owner decision
            -- 2026-12-17, "Slider names, defaults and switches").
            if currentlyEnabled
                then do
                    stopDHTParticipation st
                    writeIORef (cfgWantDHT cfg) False
                    writeIORef (cfgFindable cfg) False
                    kept <- storeSettings cfg [(dhtKey, "off"), (findableKey, "off")]
                    applyRuntimeEvents st [EventSetStatus (withSaveNote kept "Internet discovery OFF")]
                else do
                    -- MVP-NET-DHT: starts the Noise IK node with the
                    -- presence announce hook installed.
                    port <- readIORef (cfgDHTPort cfg)
                    r <- startDHTParticipation st
                    case r of
                        Left e -> applyRuntimeEvents st
                            [EventSetStatus ("Internet discovery could not start: " ++ e)]
                        Right () -> do
                            mEntry <- dhtBootstrapEntry st
                            writeIORef (cfgWantDHT cfg) True
                            kept <- storeSwitch cfg dhtKey True
                            applyRuntimeEvents st [EventSetStatus (withSaveNote kept
                                ("Nodes see your address: Internet discovery ON, port " ++ show port
                                 ++ maybe "" ("; bootstrap entry: " ++) mEntry))]
        else do
            atomicModifyIORef' (cfgDiscoverySources cfg) $ \s ->
                (if Set.member src s then Set.delete src s else Set.insert src s, ())
            newSet <- readIORef (cfgDiscoverySources cfg)
            let enabled = Set.member src newSet
                label = show src
            applyRuntimeEvents st
                [EventSetStatus (label ++ if enabled then " enabled" else " disabled")]

-- | A prompt whose answer goes into the draft of the conversation shown
-- now, and into no other.
openComposerPrompt :: AppState -> String -> (String -> IO ()) -> IO ()
openComposerPrompt st title cb = do
    guardIt <- sameConversation st
    openFormatPrompt st title (guardIt . cb)

-- | Open a single-line prompt dialog with an empty input buffer.
openFormatPrompt :: AppState -> String -> (String -> IO ()) -> IO ()
openFormatPrompt st title cb = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt title cb))

-- | Wrap selection as a markdown link with given URL.
--
-- @txt@ takes the place of the selection or word, if there is one.  Shared by the toolbar action and the
-- insert-link dialog ('submitInsertLink').
wrapSelectionMarkersLink :: AppState -> String -> String -> IO ()
wrapSelectionMarkersLink st txt url = whenComposer st $ do
    buf <- readIORef (asInputBuf st)
    l <- composerLine st
    target <- maybe (pure Nothing) (const (composerTarget st)) (lineSpan l)
    case target of
        Just (a, b, old) -> do
            let label = if null txt then old else txt
                new = take a buf ++ "[" ++ label ++ "](" ++ url ++ ")" ++ drop b buf
            writeComposer st buf new (a + length label + length url + 4) "Applied link formatting"
        Nothing -> wrapSnippet st ("[" ++ txt ++ "](" ++ url ++ ")")

-- | Put inserted markup into the message box, if it still fits.
writeComposer :: AppState -> String -> String -> Int -> String -> IO ()
writeComposer st old new cursor note
    | not (fitsComposer old new) = applyRuntimeEvents st [EventSetStatus composerFullNote]
    | otherwise = do
        writeIORef (asRichText st) True
        writeIORef (asInputBuf st) new
        writeIORef (asInputCursor st) cursor
        writeIORef (asSelectionStart st) Nothing
        writeIORef (asInputScroll st) 0
        applyRuntimeEvents st [EventSetStatus note]

wrapSnippet :: AppState -> String -> IO ()
wrapSnippet st snippet = whenComposer st $ do
    buf <- readIORef (asInputBuf st)
    cursor <- readIORef (asInputCursor st)
    let (lhs, rhs) = splitAt cursor buf
        newBuf = lhs ++ snippet ++ rhs
        newCursor = length lhs + length snippet
    writeComposer st buf newBuf newCursor "Inserted markdown snippet"

------------------------------------------------------------------------
-- Prompt input helpers
------------------------------------------------------------------------

-- | Trim leading and trailing spaces from prompt input.
trimSpaces :: String -> String
trimSpaces = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

------------------------------------------------------------------------
-- Live group journeys (MVP-07, MVP-GRP-01/02)
------------------------------------------------------------------------

-- | Split a comma-separated prompt value into trimmed, non-empty parts.
splitComma :: String -> [String]
splitComma raw =
    filter (not . null) (map trimSpaces (foldr step [[]] raw))
  where
    step ',' acc = [] : acc
    step c (current : rest) = (c : current) : rest
    step _ [] = [[]]

-- | Parse @groupIdHex,fingerprint@ from a prompt value.
parseGroupTarget :: String -> Maybe (GroupId, Fingerprint)
parseGroupTarget raw = case splitComma raw of
    [gidRaw, fpRaw] -> do
        gidBytes <- fromHex (C8.pack gidRaw)
        gid <- if BS.length gidBytes == 32 then Just (GroupId gidBytes) else Nothing
        fp <- parseFingerprint fpRaw
        Just (gid, fp)
    _ -> Nothing

-- | Parse a 64-hex-character group id.
parseGroupId :: String -> Maybe GroupId
parseGroupId raw = do
    gidBytes <- fromHex (C8.pack (trimSpaces raw))
    if BS.length gidBytes == 32 then Just (GroupId gidBytes) else Nothing

-- | Create a group from a comma-separated fingerprint list.
--
-- An empty input selects every verified contact; an explicit list must
-- contain only valid fingerprints of verified contacts.  The created group
-- is memory-only (MVP profile) and starts at epoch 0 with the local
-- identity as Owner.
createGroupFromPrompt :: AppState -> String -> IO ()
createGroupFromPrompt st raw = do
    let cfg = asConfig st
        parts = splitComma raw
    cl <- readIORef (cfgContacts cfg)
    let eFps :: Either String [Fingerprint]
        eFps
            | null parts = Right (map contactFingerprint
                (filter contactVerified (contactListToList cl)))
            | otherwise = case traverse parseFingerprint parts of
                Nothing -> Left "invalid fingerprint"
                Just fps -> Right fps
    case eFps of
        Left _ -> setStatus st "Invalid fingerprint in group member list"
        Right fps -> do
            r <- createGroupWithContacts cfg fps
            case r of
                Left e -> setStatus st ("Create group failed: " ++ show e)
                Right gs ->
                    let GroupId gid = groupStateGroupId gs
                    in setStatus st ("Group created: " ++ take 16 (toHex gid)
                        ++ "... (" ++ show (rosterSize (groupStateRoster gs))
                        ++ " members, epoch 0)")
