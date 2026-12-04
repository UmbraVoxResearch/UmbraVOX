-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeCommand
    ( RuntimeCommand(..)
    , commandForMenuItem
    , runRuntimeCommand
    , wrapSelectionMarkersLink
    ) where

import UmbraVox.TUI.Types
import UmbraVox.BuildProfile
    ( BuildPluginId(..), pluginEnabled
    , pluginUnavailableStatus
    )
import UmbraVox.TUI.Actions
    ( startExport, startImport, renameContact
    , sendCurrentMessage, quitApp, setStatus, openRegenKeyDialog
    )
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import Data.IORef (readIORef, writeIORef, modifyIORef')
import Data.List (nub)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Set as Set
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.Plugin.Registry
    ( resolveEnable, enablePlugin, disablePlugin )
import qualified UmbraVox.Plugin.Registry as Registry
import UmbraVox.TUI.RuntimeEvent
    ( RuntimeEvent(..), applyRuntimeEvents )
import UmbraVox.TUI.RuntimeSettings
    ( toggleMDNSSetting, togglePersistentStorage
    , toggleSettingWithStatus, cycleConnectionMode
    , applyDisplayName, applyDBPath, applyRetentionDays
    , applyDebugLogPath, clearSelectedHistoryConfirmed
    )
import UmbraVox.TUI.RuntimeNetwork
    ( applyListenPort, connectGroupTargets, connectToPeer, startDHTParticipation
    , startListenerOnPort, stopDHTParticipation )
import UmbraVox.App.Startup
    ( addPersistentContact, markPersistentContactVerified
    , refreshPackagedPluginCatalog
    , refreshTransportProviderCatalog
    , removePersistentContact
    )
import UmbraVox.Chat.Contacts
    ( contactFingerprint, contactListToList, contactVerified, lookupContact )
import UmbraVox.Chat.Groups
    ( createGroupWithContacts, inviteMember, rekeyGroup, removeMember )
import UmbraVox.Identity.Pin
    ( Fingerprint, fromHex, invCapability, invEd25519Public, invEndpoints, invName
    , invX25519Public, invitationFingerprint, parseFingerprint
    , parseInvitationURI, shortFingerprint, toHex, verifyInvitation
    , deriveInvitationCapability, invitationURI, signInvitationWith )
import UmbraVox.Identity.Store (StoredContact(..), identityStoreIdentity)
import UmbraVox.Protocol.Group
    ( GroupId(..), groupStateEpoch, groupStateGroupId, groupStateRoster
    , rosterSize )
import UmbraVox.Storage.Anthony (saveSetting)

data RuntimeCommand
    = CmdOpenNewConversation
    | CmdOpenBrowse
    | CmdOpenVerify
    | CmdShowHelp
    | CmdShowAbout
    | CmdOpenSettings
    | CmdOpenKeys
    | CmdRenameContact
    | CmdToggleRichText
    | CmdInsertBold
    | CmdInsertItalic
    | CmdInsertColor
    | CmdInsertLink
    | CmdInsertEmoji
    | CmdSendCurrentMessage
    | CmdClearInput
    | CmdSetListenPort Int
    | CmdStartListener Int
    | CmdConnectPeer String (Maybe Int)
    | CmdConnectGroup [String]
    | CmdSetDisplayName String
    | CmdSetDBPath FilePath
    | CmdSetRetentionDays Int
    | CmdSetDebugLogPath FilePath
    | CmdClearSelectedHistory
    | CmdToggleMDNS
    | CmdTogglePEX
    | CmdTogglePersistentStorage
    | CmdToggleAutoSave
    | CmdToggleDebugLogging
    | CmdCycleConnectionMode
    | CmdTogglePlugin String
    | CmdExportChat
    | CmdImportChat
    | CmdOpenRegenKey
    | CmdOpenExportWarn
    | CmdOpenImportKey
    | CmdToggleKeyInfo
    | CmdAddContact
    | CmdVerifyContact
    | CmdRemoveContact
    | CmdCreateInvitation
    | CmdCreateGroup
    | CmdInviteGroupMember
    | CmdRemoveGroupMember
    | CmdRekeyGroup
    | CmdNewBridgeChat
    | CmdExchangePeers
    | CmdToggleDiscoverySource Int
    | CmdQuit
    deriving stock (Eq, Show)

commandForMenuItem :: MenuTab -> Int -> Maybe RuntimeCommand
commandForMenuItem MenuHelp 0     = Just CmdShowHelp
commandForMenuItem MenuHelp 1     = Just CmdShowAbout
commandForMenuItem MenuIdentity 0 = Just CmdOpenRegenKey
commandForMenuItem MenuIdentity 1 = Just CmdOpenExportWarn
commandForMenuItem MenuIdentity 2 = Just CmdOpenImportKey
commandForMenuItem MenuIdentity 3 = Just CmdToggleKeyInfo
commandForMenuItem MenuIdentity 4 = Just CmdAddContact
commandForMenuItem MenuIdentity 5 = Just CmdVerifyContact
commandForMenuItem MenuIdentity 6 = Just CmdRemoveContact
commandForMenuItem MenuIdentity 7 = Just CmdCreateInvitation
commandForMenuItem MenuPrefs idx  = case menuPrefsCommands !!? idx of
    Just cmd -> Just cmd
    Nothing -> Nothing
commandForMenuItem MenuQuit 0     = Just CmdQuit
commandForMenuItem _ _            = Nothing

menuPrefsCommands :: [RuntimeCommand]
menuPrefsCommands =
    [CmdOpenSettings, CmdToggleRichText]
    ++ (if pluginEnabled PluginChatTransfer then [CmdExportChat, CmdImportChat] else [])
    ++ [ CmdNewBridgeChat, CmdCreateGroup, CmdInviteGroupMember
       , CmdRemoveGroupMember, CmdRekeyGroup ]

(!!?) :: [a] -> Int -> Maybe a
(!!?) [] _ = Nothing
(!!?) (x:_) 0 = Just x
(!!?) (_:xs) n = (!!?) xs (n - 1)

runRuntimeCommand :: AppState -> RuntimeCommand -> IO ()
runRuntimeCommand st cmd =
    case cmd of
        CmdOpenNewConversation ->
            applyRuntimeEvents st [EventSetDialog (Just DlgNewConn)]
        CmdOpenBrowse          ->
            applyRuntimeEvents st [EventResetBrowse, EventSetDialog (Just DlgBrowse)]
        CmdOpenVerify          ->
            applyRuntimeEvents st [EventSetDialog (Just DlgVerify)]
        CmdShowHelp            ->
            applyRuntimeEvents st [EventSetDialog (Just DlgHelp)]
        CmdShowAbout           ->
            applyRuntimeEvents st [EventSetDialog (Just DlgAbout)]
        CmdOpenSettings        -> do
            refreshPackagedPluginCatalog (asConfig st)
            refreshTransportProviderCatalog (asConfig st)
            applyRuntimeEvents st [EventSetDialogTab 0, EventSetDialog (Just DlgSettings)]
        CmdOpenKeys            -> do
            mIk <- readIORef (cfgIdentity (asConfig st))
            case mIk of
                Nothing -> do
                    ik <- genIdentity
                    writeIORef (cfgIdentity (asConfig st)) (Just ik)
                Just _  -> pure ()
            applyRuntimeEvents st [EventSetDialog (Just DlgKeys)]
        CmdRenameContact       -> renameContact st
        CmdToggleRichText      -> do
            enabled <- readIORef (asRichText st)
            let newEnabled = not enabled
            writeIORef (asRichText st) newEnabled
            mDb <- readIORef (cfgAnthonyDB (asConfig st))
            case mDb of
                Just db -> saveSetting db "rich_text" (if newEnabled then "on" else "off")
                Nothing -> pure ()
            setStatus st (if newEnabled then "Rich text enabled" else "Rich text disabled")
        CmdInsertBold          -> do
            mSel <- readIORef (asSelectionStart st)
            case mSel of
                Just _ -> wrapSelectionMarkers st "**" "**"
                Nothing -> openFormatPrompt st "Bold text" (\val -> wrapSnippet st ("**" ++ val ++ "**"))
        CmdInsertItalic        -> do
            mSel <- readIORef (asSelectionStart st)
            case mSel of
                Just _ -> wrapSelectionMarkers st "*" "*"
                Nothing -> openFormatPrompt st "Italic text" (\val -> wrapSnippet st ("*" ++ val ++ "*"))
        CmdInsertColor         -> do
            mSel <- readIORef (asSelectionStart st)
            case mSel of
                Just _ -> openFormatPrompt st "Color for selection (example: red)" $
                    \colorName ->
                        if null colorName
                            then setStatus st "Color insert requires a color name"
                            else wrapSelectionMarkersColor st colorName
                Nothing -> openFormatPrompt st "Color|text (example: red|warning)" $
                    \val -> case break (== '|') val of
                        ([], _) -> setStatus st "Color insert expects color|text"
                        (_, []) -> setStatus st "Color insert expects color|text"
                        (colorName, _:txt) ->
                            wrapSnippet st ("<font color=\"" ++ colorName ++ "\">" ++ txt ++ "</font>")
        CmdInsertLink          -> do
            buf    <- readIORef (asInputBuf st)
            cursor <- readIORef (asInputCursor st)
            mSel   <- readIORef (asSelectionStart st)
            let selText = case mSel of
                    Just selStart ->
                        let lo = min selStart cursor
                            hi = max selStart cursor
                        in take (hi - lo) (drop lo buf)
                    Nothing -> ""
            writeIORef (asLinkText st) selText
            writeIORef (asLinkUrl st) ""
            writeIORef (asLinkFocus st) (if null selText then 0 else 1)
            writeIORef (asDialogMode st) (Just DlgInsertLink)
            writeIORef (asDialogScroll st) 0
        CmdInsertEmoji         -> do
            writeIORef (asEmojiSearch st) ""
            writeIORef (asEmojiCategory st) 0
            writeIORef (asEmojiPage st) 0
            applyRuntimeEvents st [EventSetDialog (Just DlgEmojiPicker)]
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
        CmdToggleMDNS          -> toggleMDNSSetting st
        CmdTogglePEX           ->
            if not (pluginEnabled PluginPeerExchange)
                then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginPeerExchange)]
                else toggleSettingWithStatus st "settings.pex" (cfgPEXEnabled (asConfig st))
                    "Peer exchange enabled"
                    "Peer exchange disabled"
        CmdTogglePersistentStorage ->
            if not (pluginEnabled PluginPersistentStorage)
                then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginPersistentStorage)]
                else togglePersistentStorage st
        CmdToggleAutoSave      ->
            if not (pluginEnabled PluginPersistentStorage)
                then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginPersistentStorage)]
                else toggleSettingWithStatus st "settings.auto_save" (cfgAutoSaveMessages (asConfig st))
                    "Auto-save messages enabled"
                    "Auto-save messages disabled"
        CmdToggleDebugLogging  ->
            if not (pluginEnabled PluginRuntimeLogging)
                then applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginRuntimeLogging)]
                else toggleSettingWithStatus st "settings.debug_logging" (cfgDebugLogging (asConfig st))
                    "Runtime debug logging enabled"
                    "Runtime debug logging disabled"
        CmdCycleConnectionMode ->
            cycleConnectionMode st
        CmdTogglePlugin pid    -> do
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
        CmdExportChat
            | pluginEnabled PluginChatTransfer -> startExport st
            | otherwise -> applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginChatTransfer)]
        CmdImportChat
            | pluginEnabled PluginChatTransfer -> startImport st
            | otherwise -> applyRuntimeEvents st [EventSetStatus (pluginUnavailableStatus PluginChatTransfer)]
        CmdOpenRegenKey        -> openRegenKeyDialog st
        CmdOpenExportWarn      ->
            writeIORef (asRegenCheckbox st) False >>
            writeIORef (asDialogMode st) (Just DlgExportWarn) >>
            writeIORef (asDialogScroll st) 0
        CmdOpenImportKey       -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just DlgKeys)
            writeIORef (asDialogScroll st) 0
        CmdToggleKeyInfo       -> do
            shown <- readIORef (asShowIdentity st)
            let newShown = not shown
            writeIORef (asShowIdentity st) newShown
            setStatus st (if newShown then "Key info shown" else "Key info hidden")
        CmdAddContact          -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Add contact: invitation URI (umbravox://invite#...)" $ \val ->
                    addContactFromInvitation st val))
        CmdVerifyContact       -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Verify contact: paste the full fingerprint to confirm" $ \val ->
                    verifyContactByFingerprint st val))
        CmdRemoveContact       -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Remove contact: paste the full fingerprint" $ \val ->
                    removeContactByFingerprint st val))
        CmdCreateInvitation     -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Create invitation: contact full fingerprint (64 hex)" $ \val ->
                    createInvitationFor st val))
        CmdCreateGroup         -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Create group: contact fingerprints (comma-separated, empty = all verified)" $
                    \val -> createGroupFromPrompt st val))
        CmdInviteGroupMember   -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Invite to group: groupIdHex,fingerprint" $ \val ->
                    case parseGroupTarget val of
                        Nothing -> setStatus st "Expected groupIdHex,fingerprint"
                        Just (gid, fp) -> do
                            r <- inviteMember (asConfig st) gid fp
                            setStatus st (either (\e -> "Invite failed: " ++ show e)
                                (\gs -> "Invited; epoch " ++ show (groupStateEpoch gs)) r)))
        CmdRemoveGroupMember   -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Remove from group: groupIdHex,fingerprint" $ \val ->
                    case parseGroupTarget val of
                        Nothing -> setStatus st "Expected groupIdHex,fingerprint"
                        Just (gid, fp) -> do
                            r <- removeMember (asConfig st) gid fp
                            setStatus st (either (\e -> "Remove failed: " ++ show e)
                                (\gs -> "Removed; epoch " ++ show (groupStateEpoch gs)) r)))
        CmdRekeyGroup          -> do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt
                "Rekey group: groupIdHex" $ \val ->
                    case parseGroupId val of
                        Nothing -> setStatus st "Expected a 64-hex group id"
                        Just gid -> do
                            r <- rekeyGroup (asConfig st) gid
                            setStatus st (either (\e -> "Rekey failed: " ++ show e)
                                (\gs -> "Rekeyed; epoch " ++ show (groupStateEpoch gs)) r)))
        CmdNewBridgeChat       ->
            applyRuntimeEvents st [EventSetDialog (Just DlgBridgeSelect)]
        CmdExchangePeers       -> do
            connMode <- readIORef (cfgConnectionMode (asConfig st))
            if connMode /= Swing
                then applyRuntimeEvents st [EventSetStatus "Manual PEX exchange requires Swing mode"]
                else do
                    pexOn <- readIORef (cfgPEXEnabled (asConfig st))
                    if not pexOn
                        then do
                            writeIORef (cfgPEXEnabled (asConfig st)) True
                            applyRuntimeEvents st [EventSetStatus "PEX enabled; exchange initiated"]
                        else applyRuntimeEvents st [EventSetStatus "PEX exchange initiated"]
        CmdToggleDiscoverySource srcIx -> do
            let sources = [minBound .. maxBound] :: [DiscoverySource]
            if srcIx >= 0 && srcIx < length sources
                then do
                    let src = sources !! srcIx
                        cfg = asConfig st
                    currentlyEnabled <- Set.member src <$> readIORef (cfgDiscoverySources cfg)
                    if src == DiscDHT
                        then
                            -- MVP-NET-DHT: the DHT source toggle runs the
                            -- Noise IK node (listener, transport, maintenance).
                            if currentlyEnabled
                                then do
                                    stopDHTParticipation st
                                    applyRuntimeEvents st [EventSetStatus "DiscDHT disabled"]
                                else do
                                    -- MVP-NET-DHT: starts the Noise IK node with the
                                    -- presence announce hook installed.
                                    port <- readIORef (cfgDHTPort cfg)
                                    r <- startDHTParticipation st
                                    case r of
                                        Left e -> applyRuntimeEvents st
                                            [EventSetStatus ("DiscDHT start failed: " ++ e)]
                                        Right () -> applyRuntimeEvents st [EventSetStatus
                                                ("DiscDHT enabled on port " ++ show port)]
                        else do
                            modifyIORef' (cfgDiscoverySources cfg) $ \s ->
                                if Set.member src s then Set.delete src s else Set.insert src s
                            newSet <- readIORef (cfgDiscoverySources cfg)
                            let enabled = Set.member src newSet
                                label = show src
                            applyRuntimeEvents st
                                [EventSetStatus (label ++ if enabled then " enabled" else " disabled")]
                else pure ()
        CmdQuit                -> quitApp st

openFormatPrompt :: AppState -> String -> (String -> IO ()) -> IO ()
openFormatPrompt st title cb = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt title cb))

-- | Wrap the currently selected text with open/close markdown markers.
-- If no selection is active, insert empty markers at cursor.
wrapSelectionMarkers :: AppState -> String -> String -> IO ()
wrapSelectionMarkers st open close = do
    buf <- readIORef (asInputBuf st)
    cursor <- readIORef (asInputCursor st)
    mSel <- readIORef (asSelectionStart st)
    case mSel of
        Just selStart -> do
            let lo = min selStart cursor
                hi = max selStart cursor
                (pre, rest') = splitAt lo buf
                (mid, post) = splitAt (hi - lo) rest'
                newBuf = pre ++ open ++ mid ++ close ++ post
                newCursor = lo + length open + (hi - lo) + length close
            writeIORef (asRichText st) True
            writeIORef (asInputBuf st) newBuf
            writeIORef (asInputCursor st) newCursor
            writeIORef (asSelectionStart st) Nothing
            writeIORef (asInputScroll st) 0
            applyRuntimeEvents st [EventSetStatus "Applied formatting"]
        Nothing -> wrapSnippet st (open ++ close)

-- | Wrap selection with color font tag.
wrapSelectionMarkersColor :: AppState -> String -> IO ()
wrapSelectionMarkersColor st colorName =
    wrapSelectionMarkers st ("<font color=\"" ++ colorName ++ "\">") "</font>"

-- | Wrap selection as a markdown link with given URL.
--
-- A current selection becomes the link text; without one the supplied
-- fallback text is used.  Shared by the toolbar action and the
-- insert-link dialog ('submitInsertLink').
wrapSelectionMarkersLink :: AppState -> String -> String -> IO ()
wrapSelectionMarkersLink st txt url = do
    buf <- readIORef (asInputBuf st)
    cursor <- readIORef (asInputCursor st)
    mSel <- readIORef (asSelectionStart st)
    case mSel of
        Just selStart -> do
            let lo = min selStart cursor
                hi = max selStart cursor
                (pre, rest') = splitAt lo buf
                (mid, post) = splitAt (hi - lo) rest'
                newBuf = pre ++ "[" ++ mid ++ "](" ++ url ++ ")" ++ post
                newCursor = lo + 1 + (hi - lo) + 2 + length url + 1
            writeIORef (asRichText st) True
            writeIORef (asInputBuf st) newBuf
            writeIORef (asInputCursor st) newCursor
            writeIORef (asSelectionStart st) Nothing
            writeIORef (asInputScroll st) 0
            applyRuntimeEvents st [EventSetStatus "Applied link formatting"]
        Nothing -> wrapSnippet st ("[" ++ txt ++ "](" ++ url ++ ")")

wrapSnippet :: AppState -> String -> IO ()
wrapSnippet st snippet = do
    buf <- readIORef (asInputBuf st)
    cursor <- readIORef (asInputCursor st)
    let (lhs, rhs) = splitAt cursor buf
        newBuf = lhs ++ snippet ++ rhs
        newCursor = length lhs + length snippet
    writeIORef (asRichText st) True
    writeIORef (asInputBuf st) newBuf
    writeIORef (asInputCursor st) newCursor
    writeIORef (asSelectionStart st) Nothing
    writeIORef (asInputScroll st) 0
    applyRuntimeEvents st [EventSetStatus "Inserted markdown snippet"]

------------------------------------------------------------------------
-- Verified-contact journeys (MVP-07, MVP-ID-01/02)
------------------------------------------------------------------------

-- | Trim leading and trailing spaces from prompt input.
trimSpaces :: String -> String
trimSpaces = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

-- | Add a pending contact from a signed invitation URI.
--
-- The invitation signature is verified before anything is stored; a bad
-- signature, malformed URI or key/fingerprint mismatch fails closed.  The
-- contact is stored pending: verification requires the separate
-- 'CmdVerifyContact' journey after an out-of-band fingerprint comparison.
addContactFromInvitation :: AppState -> String -> IO ()
addContactFromInvitation st raw = do
    mInv <- parseInvitationURI (trimSpaces raw)
    case mInv of
        Nothing -> setStatus st "Invalid invitation URI"
        Just inv -> do
            ok <- verifyInvitation inv
            if not ok
                then setStatus st "Invitation signature verification failed"
                else do
                    mfp <- invitationFingerprint inv
                    case mfp of
                        Nothing -> setStatus st "Invitation identity keys are malformed"
                        Just fp -> do
                            let contact = StoredContact
                                    { scFingerprint = fp
                                    , scEd25519Public = invEd25519Public inv
                                    , scX25519Public = invX25519Public inv
                                    , scName = invName inv
                                    , scVerified = False
                                    , scEndpoints = invEndpoints inv
                                    , scCapability = invCapability inv
                                    }
                            r <- addPersistentContact (asConfig st) contact
                            case r of
                                Right () ->
                                    setStatus st ("Contact added (pending): "
                                        ++ shortFingerprint fp)
                                Left e -> setStatus st ("Add contact failed: " ++ show e)

-- | Create a version 2 invitation for a known invitee (MVP-ID-01).
--
-- The presence capability granted to the invitee is derived from our
-- Ed25519 seed and the invitee's full fingerprint, so that slot can always
-- be recomputed later when resolving the invitee's presence, without any
-- extra inviter-side state.  The fingerprint must have been compared over a
-- separate trusted channel first: an invitation made for a wrong
-- fingerprint merely grants a slot the real contact will never use.
createInvitationFor :: AppState -> String -> IO ()
createInvitationFor st raw =
    case parseFingerprint (trimSpaces raw) of
        Nothing -> setStatus st "Invalid contact fingerprint"
        Just fp -> do
            mStore <- readIORef (cfgIdentityStore (asConfig st))
            case mStore of
                Nothing -> setStatus st "Unlock the identity store first"
                Just store -> do
                    let ik = identityStoreIdentity store
                    edSec <- toByteString (ikEd25519Secret ik)
                    cap <- deriveInvitationCapability edSec fp
                    endpoints <- readIORef (cfgAdvertisedEndpoints (asConfig st))
                    name <- readIORef (cfgDisplayName (asConfig st))
                    let mName = if null name then Nothing else Just name
                    mInv <- signInvitationWith edSec (ikX25519Public ik) mName endpoints cap
                    case mInv >>= invitationURI of
                        Nothing -> setStatus st "Invitation creation failed"
                        Just uri -> do
                            writeIORef (asInvitationURI st) uri
                            writeIORef (asDialogMode st) (Just DlgInvitation)
                            setStatus st (if null endpoints
                                then "Invitation created (no advertised endpoint configured); \
                                     \share it through a separate channel"
                                else "Invitation created; share it through a separate channel")

-- | Mark an existing contact verified after the user re-enters the full
-- fingerprint they compared over a separate trusted channel.
--
-- Only an already-pinned contact can be verified; an unknown fingerprint is
-- rejected so verification can never introduce a new identity.
verifyContactByFingerprint :: AppState -> String -> IO ()
verifyContactByFingerprint st raw =
    case parseFingerprint (trimSpaces raw) of
        Nothing -> setStatus st "Invalid fingerprint"
        Just fp -> do
            cl <- readIORef (cfgContacts (asConfig st))
            case lookupContact fp cl of
                Nothing -> setStatus st
                    "No matching contact; add the invitation first"
                Just _ -> do
                    r <- markPersistentContactVerified (asConfig st) fp True
                    case r of
                        Right () ->
                            setStatus st ("Contact verified: " ++ shortFingerprint fp)
                        Left e -> setStatus st ("Verify failed: " ++ show e)

-- | Remove a contact by full fingerprint.
--
-- Removal is explicit and irreversible for the current store; the peer must
-- be re-added and re-verified to regain trust.
removeContactByFingerprint :: AppState -> String -> IO ()
removeContactByFingerprint st raw =
    case parseFingerprint (trimSpaces raw) of
        Nothing -> setStatus st "Invalid fingerprint"
        Just fp -> do
            cl <- readIORef (cfgContacts (asConfig st))
            case lookupContact fp cl of
                Nothing -> setStatus st "No matching contact"
                Just _ -> do
                    r <- removePersistentContact (asConfig st) fp
                    case r of
                        Right () ->
                            setStatus st ("Contact removed: " ++ shortFingerprint fp)
                        Left e -> setStatus st ("Remove failed: " ++ show e)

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
