-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Types
    ( EditUi(..), EditDrag(..), FieldCursor(..), Pick(..), emptyEdit, SecretEntry(..), noSecret,
      CoverUi(..), noCover, screenCovered, behindCover,
      SessionId
    , ContactStatus(..)
    , statusTag
    , SessionInfo(..)
    , HistoryEntry(..), Author(..), DeliveryState(..)
    , ownEntry, peerEntry, systemEntry, noteEntry, restoredEntry, importedEntry, entryPrefix
    , historyEntryLine, historyLines, addHistory
    , exportLine, deliveryWord, Delivery(..), Tracker(..), newTracker
    , SessionCrypto(..)
    , BridgeState(..)
    , Pane(..)
    , MenuTab(..)
    , menuTabLabel
    , menuTabUnderlineIndex
    , menuTabEntries
    , menuTabItems
    , menuRowLabels
    , menuBoxWidth
    , RuntimeCommand(..)
    , commandCapability
    , AppState(..)
    , asConfig
    , asRunning
    , ConvKey(..)
    , Draft(..)
    , ComposerState(..)
    , emptyComposer
    , DialogMode(..)
    , Modal(..)
    , Typed(..)
    , FullView(..)
    , IdentityWarning(..)
    , RequestPolicy(..)
    , ReachMode(..)
    , reachModeOf, currentReachMode
    , PathMode(..)
    , AppConfig(..)
    , PendingRequest(..)
    , Layout(..)
    , Rect(..)
    , rectContains
    , InputEvent(..)
    , Paint(..)
    , ScrollTarget(..)
    , quitDialogId, isQuitDialog
    ) where

import UmbraVox.App.SecretField (Secret)
import UmbraVox.App.StartFlow (Flow, Step)
import UmbraVox.App.Cover (Cover(..), Phase(..))
import UmbraVox.App.Erase (Outcome)
import UmbraVox.App.LockPrefs (LockPrefs, defaultLockPrefs)
import Data.Word (Word64)
import UmbraVox.Crypto.SecureBytes (SecureBytes)
import UmbraVox.Edit.Highlight (Look)
import UmbraVox.Edit.Picker (Picker)
import UmbraVox.Edit.Clicks (Click)
import UmbraVox.Edit.Pick (Pos)
import UmbraVox.Edit.Words (Span)
import qualified Data.ByteString as BS
import UmbraVox.TUI.ChatWrap (PaneCache)
import Data.IORef (IORef, readIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.App.Capabilities (Capability(..), capabilityAllowed)
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.TUI.Constants (minDropdownW)

-- Re-export domain types from their new neutral namespaces.
-- Existing imports of UmbraVox.TUI.Types continue to work unchanged.
import UmbraVox.App.Types
    ( ContactStatus(..), statusTag, SessionInfo(..), SessionCrypto(..), BridgeState(..)
    , HistoryEntry(..), Author(..), DeliveryState(..)
    , ownEntry, peerEntry, systemEntry, noteEntry, restoredEntry, importedEntry, entryPrefix
    , historyEntryLine, historyLines, addHistory
    , exportLine, deliveryWord, Delivery(..), Tracker(..), newTracker )
import UmbraVox.App.Config
    ( SessionId, RequestPolicy(..), ReachMode(..), reachModeOf, currentReachMode, PathMode(..), AppConfig(..)
    , PendingRequest(..), IdentityWarning(..) )
import UmbraVox.App.State
    ( CoreState(..) )

data Pane = ContactPane | ChatPane | IdentityPane deriving stock (Eq, Show, Enum, Bounded)

data MenuTab = MenuHelp | MenuPrefs | MenuIdentity | MenuContacts | MenuQuit
    deriving stock (Eq, Show, Enum, Bounded)

menuTabLabel :: MenuTab -> String
menuTabLabel MenuHelp     = " F1 Help "
menuTabLabel MenuPrefs    = " F2 Prefs "
menuTabLabel MenuIdentity = " F3 Identity "
menuTabLabel MenuContacts = " F4 Contacts "
menuTabLabel MenuQuit     = "  Quit  "

menuTabUnderlineIndex :: MenuTab -> Maybe Int
menuTabUnderlineIndex _ = Nothing

-- | Every menu item with the command it runs: one list per tab, so the
-- rendered label and the dispatched command can never disagree.  The
-- items the active profile refuses ('commandCapability') are left out here
-- and in 'menuTabItems' alike (one capability source of truth,
-- 'UmbraVox.App.Capabilities'; review of v0.7.0, R02/R04/R07).
menuTabEntries :: MenuTab -> [(String, RuntimeCommand)]
menuTabEntries tab =
    [(label, cmd) | (label, cmd) <- allMenuEntries tab, offered cmd]
  where
    offered cmd = maybe True capabilityAllowed (commandCapability cmd)

menuTabItems :: MenuTab -> [String]
menuTabItems = map fst . menuTabEntries

-- | The rows as drawn: Contact Requests carries the number of incoming
-- requests waiting.
menuRowLabels :: Int -> MenuTab -> [String]
menuRowLabels waiting tab = map row (menuTabEntries tab)
  where
    row (label, CmdOpenRequests) = label ++ " (" ++ show waiting ++ ")"
    row (label, _) = label

-- | The dropdown's width, the same for drawing and clicking whatever the
-- count.
menuBoxWidth :: MenuTab -> Int
menuBoxWidth tab = max minDropdownW (maximum (map length (menuRowLabels 99 tab)) + 4)

-- | Every item of every tab, whatever the profile.
allMenuEntries :: MenuTab -> [(String, RuntimeCommand)]
allMenuEntries MenuHelp =
    [ ("Getting Started", CmdShowGettingStarted), ("Keyboard and Mouse Controls", CmdShowHelp)
    , ("Troubleshooting", CmdShowTroubleshooting), ("About", CmdShowAbout)
    ]
allMenuEntries MenuPrefs =
    [ ("Settings", CmdOpenSettings), ("Toggle Rich Text", CmdToggleRichText)
    , ("Export Chat", CmdExportChat), ("Import Chat", CmdImportChat)
    , ("New Bridge Chat", CmdNewBridgeChat)
    , ("Create Group", CmdCreateGroup), ("Invite To Group", CmdInviteGroupMember)
    , ("Remove From Group", CmdRemoveGroupMember), ("Rekey Group", CmdRekeyGroup)
    , ("Privacy and Connectivity", CmdOpenPrivacy), ("Network Diagnostics", CmdOpenDiagnostics)
    , ("Bootstrap Peers and Relays", CmdOpenBootstrap)
    ]
allMenuEntries MenuIdentity =
    [ ("My Identity", CmdShowMyIdentity), ("Edit Display Name", CmdEditDisplayName)
    , ("Share My Card", CmdShowContactCard), ("Toggle Key Info", CmdToggleKeyInfo)
    , ("Lock screen", CmdLock)
      -- ^ Cover the screen (Ctrl+L, F3 > Lock screen, Privacy panel x);
      -- C C on the cover is the full lock.
    , ("Reset Identity", CmdOpenRegenKey), ("Export Keys", CmdOpenExportWarn)
    , ("Import Keys", CmdOpenImportKey)
    ]
allMenuEntries MenuContacts =
    [ ("Invite Someone", CmdInvite), ("I Have an Invitation or Code", CmdPasteInvite)
    , ("Invitations", CmdInvitations), ("Connection", CmdConnection)
    , ("Compare Safety Number", CmdOpenVerify), ("Add Contact", CmdAddContact)
    , ("Find Nearby", CmdFindNearby), ("Contact Requests", CmdOpenRequests)
    , ("Manage Contacts", CmdManageContacts), ("Blocked Contacts", CmdBlockedContacts)
    , ("Remove Contact", CmdRemoveContact), ("Reconnect Contacts", CmdReconnect)
    , ("Reconnect all", CmdReconnectAll)
    ]
allMenuEntries MenuQuit =
    [ ("Quit", CmdQuit) ]

-- | A command the interface dispatches (menu, shortcut, mouse, prompt).
data RuntimeCommand
    = CmdOpenNewConversation
    | CmdInvite
    | CmdPasteInvite
    | CmdInvitations
    | CmdConnection
    | CmdOpenBrowse
    | CmdOpenVerify
    | CmdShowHelp
    | CmdShowAbout
    | CmdShowGettingStarted
    | CmdShowTroubleshooting
    | CmdShowMyIdentity
    | CmdEditDisplayName
    | CmdOpenSettings
    | CmdOpenKeys
    | CmdRenameContact
    | CmdToggleRichText
    | CmdInsertBold
    | CmdInsertItalic
    | CmdInsertUnderline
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
    | CmdSetRelays String
    | CmdOpenAnnouncedRelays
      -- ^ List the relays announced in the DHT (N1) and open the dialog;
      -- none is used until the user adds one (Settings > Discovery > 6).
    | CmdOpenDiagnostics
      -- ^ Network Diagnostics (A8).
    | CmdOpenPrivacy
      -- ^ The Privacy panel (F5, a click on the status bar's privacy
      -- tag, Settings > Security > c).
    | CmdToggleNearby
      -- ^ Privacy panel n: requests from nearby users, for ten minutes
    | CmdToggleRequests
      -- ^ Privacy panel 1: who may send a request, none or card (kept in
      -- the identity store).
    | CmdToggleRelayOnly
      -- ^ Privacy panel 2: contacts through relays only (needs a relay).
    | CmdFindNearby
      -- ^ F4 > Find Nearby ("UmbraVox.TUI.Contacts.Nearby").
    | CmdOpenRequests
      -- ^ The pending contact requests (Privacy panel, r).
    | CmdShowContactCard
      -- ^ Share My Card: the user's own contact card (F3, Privacy
      -- panel k).
    | CmdConnectCard String
      -- ^ Connect with a contact card (the connect prompt).
    | CmdToggleDHT
    | CmdToggleFindable
    | CmdTogglePath
    | CmdToggleOffline
    | CmdLock
      -- ^ Lock screen (D25-07): cover it ("UmbraVox.TUI.Cover"); C C on
      -- the cover is the full lock (WF-09).
    | CmdTogglePersistentStorage
    | CmdToggleAutoSave
    | CmdToggleDebugLogging
    | CmdTogglePlugin String
    | CmdExportChat
    | CmdImportChat
    | CmdOpenRegenKey
    | CmdOpenExportWarn
    | CmdOpenImportKey
    | CmdToggleKeyInfo
    | CmdAddContact
    | CmdOpenBootstrap
      -- ^ Bootstrap Peers and Relays (F2).
    | CmdManageContacts
    | CmdBlockedContacts
    | CmdRemoveContact
    | CmdReconnect
    | CmdReconnectAll
    | CmdCreateGroup
    | CmdInviteGroupMember
    | CmdRemoveGroupMember
    | CmdRekeyGroup
    | CmdNewBridgeChat
    | CmdToggleDiscoverySource Int
      -- ^ The discovery source at the index in @[minBound .. maxBound]@ of
      -- 'DiscoverySource'.
    | CmdQuit
    deriving stock (Eq, Show)

-- | The capability a command needs, when it needs one.  This one table
-- decides what is rendered ('menuTabEntries', the Help and About text, the
-- Settings tabs, the keys dialog buttons) and what 'runRuntimeCommand'
-- dispatches; a command without a capability is offered in every profile.
commandCapability :: RuntimeCommand -> Maybe Capability
commandCapability cmd = case cmd of
    CmdOpenExportWarn -> Just CapIdentityExport
    CmdOpenImportKey -> Just CapIdentityExport
    CmdExportChat -> Just CapChatTransfer
    CmdImportChat -> Just CapChatTransfer
    CmdNewBridgeChat -> Just CapBridge
    CmdTogglePersistentStorage -> Just CapStorageSettings
    CmdToggleAutoSave -> Just CapStorageSettings
    CmdSetDBPath _ -> Just CapStorageSettings
    CmdSetRetentionDays _ -> Just CapStorageSettings
    CmdClearSelectedHistory -> Just CapStorageSettings
    CmdTogglePlugin _ -> Just CapPluginSettings
    CmdToggleDiscoverySource ix
        | ix == fromEnum DiscDNS -> Just CapDNSDiscovery
        | otherwise -> Nothing
    CmdConnectGroup _ -> Just CapGroups
    CmdCreateGroup -> Just CapGroups
    CmdInviteGroupMember -> Just CapGroups
    CmdRemoveGroupMember -> Just CapGroups
    CmdRekeyGroup -> Just CapGroups
    _ -> Nothing

-- | Full application state: domain state wrapped in 'CoreState' plus
-- TUI-only presentation fields.
--
-- Use 'asConfig' to reach the 'AppConfig' and 'asRunning' to reach the
-- lifecycle flag — both delegate to 'asCoreState'.  Existing code that
-- uses @asConfig st@ or @asRunning st@ continues to compile without change.
data AppState = AppState
    { asCoreState :: !CoreState
      -- ^ Domain state (config, sessions, DB handle, running flag).
      --   Shared with the headless runtime via 'UmbraVox.App.State.CoreState'.
    , asSelected :: IORef Int, asFocus :: IORef Pane
    , asInputBuf :: IORef String, asDialogBuf :: IORef String
    , asRichText :: IORef Bool
    , asInputCursor :: IORef Int
    , asChatScroll :: IORef Int
    , asInputScroll :: IORef Int
    , asStatusMsg :: IORef String
    , asDialogMode :: IORef (Maybe DialogMode)
    , asLayout :: IORef Layout
    , asContactScroll :: IORef Int
    , asTermSize :: IORef (Int, Int)
    , asMenuOpen :: IORef (Maybe MenuTab)
    , asMenuIndex :: IORef Int
    , asDialogTab :: IORef Int
    , asLastRenderToken :: IORef (Maybe String)
      -- ^ Strict: writers must evaluate the token with a bang pattern
      --   before storing (e.g. @let !tok = …; writeIORef ref (Just tok)@)
      --   to avoid IORef space leak.
    , asRegenCheckbox :: IORef Bool
      -- ^ Checkbox state for the key-regeneration confirmation dialog.
    , asDialogScroll :: !(IORef Int)
      -- ^ Scroll offset (in lines) within the currently open dialog overlay.
      --   Reset to 0 whenever a dialog is opened or closed.
    , asSelectionStart :: !(IORef (Maybe Int))
    , asShowIdentity :: !(IORef Bool)
      -- ^ Whether the identity panel (QR + fingerprints) is visible.
      --   Toggled via F5 Identity → "Toggle Key Info".
      -- ^ Raw buffer index where the current text selection began.
      --   Nothing means no active selection.
    , asLinkText :: !(IORef String)
      -- ^ "Text" field contents for the Insert Link modal.
    , asLinkUrl :: !(IORef String)
      -- ^ "URL" field contents for the Insert Link modal.
    , asLinkFocus :: !(IORef Int)
      -- ^ Which field/button is focused in DlgInsertLink:
      --   0 = Text, 1 = URL, 2 = Insert btn, 3 = Cancel btn.
    , asLook :: !(IORef Look)
    , asPicker :: !(IORef Picker)
    , asEmojiPage :: !(IORef Int)
      -- ^ Current page index in the emoji picker dialog (0-based).
    , asEmojiSearch :: !(IORef String)
      -- ^ Active search filter text in the emoji picker dialog.
    , asEmojiCategory :: !(IORef Int)
      -- ^ Current category index in the emoji picker dialog (0-based).
    , asComposer :: !(IORef ComposerState)
      -- ^ Which conversation the composer shows, and the drafts of the
      -- others ("UmbraVox.TUI.Draft").  Memory only.
    , asArrivals :: !(IORef [(SessionId, Maybe Int)])
      -- ^ Sessions made on background threads, with the ticket of the
      -- user's connect when there was one.  Only the UI thread takes them
      -- up, and only it changes the selection.
    , asPane :: !(IORef PaneCache)
      -- ^ The wrapped rows of the shown conversation ("UmbraVox.TUI.ChatWrap").
    , asDrawn :: !(IORef (Maybe Paint))
      -- ^ The dialog as last written: only its changed rows are written again.
    , asDrag :: !(IORef (Maybe (ScrollTarget, Int)))
      -- ^ The scrollbar thumb held by the mouse, and where on it.
    , asEdit :: !(IORef EditUi)
      -- ^ Selecting and copying ("UmbraVox.TUI.Editing").  Memory only.
    , asCover :: IORef CoverUi  -- ^ the covered and locked screens ("UmbraVox.TUI.Cover")
    }

-- | A conversation: the peer's fingerprint when known, so that a draft
-- survives a reconnect with a new session id, else the session.
data ConvKey = ConvPeer BS.ByteString | ConvRow SessionId
    deriving stock (Eq, Ord)

-- | What was typed for one conversation.
data Draft = Draft
    { drText      :: String
    , drCursor    :: Int
    , drScroll    :: Int
    , drSelection :: Maybe Int
    , drContact   :: Bool  -- ^ the peer was a contact: dropped when not
    }

data ComposerState = ComposerState
    { coIndex     :: Int
      -- ^ 'asSelected' as last resolved; another value is the user's choice.
    , coShown     :: Maybe (SessionId, ConvKey)
      -- ^ the conversation whose draft is on the screen
    , coContact   :: Bool  -- ^ its peer is a contact
    , coGone      :: Bool  -- ^ it disappeared: nothing is selected
    , coDrafts    :: Map.Map ConvKey Draft
    , coPromptFor :: Maybe (Maybe ConvKey)
      -- ^ the conversation an insert dialog was opened for
    , coActivity  :: Int
      -- ^ counts the user's keys and row choices; a connect's ticket
    , coSeen      :: Maybe SessionId
      -- ^ the newest session there was when the user chose the row
    }

emptyComposer :: ComposerState
emptyComposer = ComposerState 0 Nothing False False Map.empty Nothing 0 Nothing

-- | Accessor: domain configuration, delegating to 'asCoreState'.
-- Keeps all existing @asConfig st@ call sites working without modification.
asConfig :: AppState -> AppConfig
asConfig = csConfig . asCoreState

-- | Accessor: running flag, delegating to 'asCoreState'.
-- Keeps all existing @asRunning st@ call sites working without modification.
asRunning :: AppState -> IORef Bool
asRunning = csRunning . asCoreState

data DialogMode = DlgHelp | DlgAbout | DlgSettings | DlgVerify | DlgNewConn
    | DlgKeys | DlgRegenKey | DlgExportWarn | DlgExportKeys
    | DlgInsertLink | DlgEmojiPicker
    | DlgBridgeSelect | DlgBridgeAuth | DlgBridgeContacts
    | DlgPrivacy
    | DlgAnnouncedRelays
      -- ^ The relays announced in the DHT (N1, Settings > Discovery > 6):
      -- listed, never used until the user adds one (a, confirmed in the
      -- relays prompt).
    | DlgPrompt String (String -> IO ())
    | DlgGuide String [String]
      -- ^ A fixed text (title, lines) that scrolls; any other key closes it.
    | DlgPassphrase String (SecureBytes -> IO Bool)
      -- ^ A secret prompt (WF-09: the unlock, the passphrase check before
      -- Reset): the typed text is not echoed, only its length as dots.  The
      -- callback gets the typed text and returns whether what is open stays
      -- open as it is (a wrong passphrase keeps the prompt); 'False' closes
      -- the prompt.
    | DlgFlow Step (IORef Flow)
      -- ^ A passphrase flow inside the app; the step tells its views apart.
    | DlgModal Modal
    | DlgFull FullView

-- | The id of the quit question, which small terminals answer in text.
quitDialogId :: String
quitDialogId = "quit-confirm"

isQuitDialog :: DialogMode -> Bool
isQuitDialog (DlgModal m) = mdId m == quitDialogId
isQuitDialog _ = False

-- | A view that takes the whole screen, at any terminal size (Share My
-- Card's QR code, link and saving).  Esc closes it; its letters act.
data FullView = FullView
    { fvId   :: String                     -- ^ tells views apart
    , fvDraw :: Int -> Int -> [String]     -- ^ rows and columns to lines
    , fvKeys :: [(Char, IO ())]            -- ^ lower-case letters
    }

-- | A dialog that is its text and its actions ("UmbraVox.TUI.Modal"): a
-- fixed title, body lines and buttons after Close.  Keys and mouse go
-- through the same list.
data Modal = Modal
    { mdId       :: String          -- ^ which dialog and view
    , mdTitle    :: String          -- ^ fixed text, never a stored value
    , mdBody     :: [String]
    , mdActions  :: [(String, IO ())]
    , mdSelected :: Maybe Int       -- ^ keyboard selection (0 is Close)
    , mdClose    :: IO ()           -- ^ run when the dialog is closed
    , mdEdit     :: Maybe (Typed -> IO ())
      -- ^ set when the dialog has one text field: what typing does
    , mdRows     :: [(Int, IO ())]
      -- ^ body lines that can be chosen, and what choosing one does
    , mdJoined   :: [(Int, String)]
      -- ^ body lines that go on with the value of the line before, and
      --   what stands between them when the value is copied
    }

instance Eq DialogMode where
    DlgHelp       == DlgHelp       = True
    DlgAbout      == DlgAbout      = True
    DlgSettings   == DlgSettings   = True
    DlgVerify     == DlgVerify     = True
    DlgNewConn    == DlgNewConn    = True
    DlgKeys       == DlgKeys       = True
    DlgRegenKey   == DlgRegenKey   = True
    DlgExportWarn == DlgExportWarn = True
    DlgExportKeys == DlgExportKeys = True
    DlgInsertLink  == DlgInsertLink  = True
    DlgEmojiPicker == DlgEmojiPicker = True
    DlgBridgeSelect   == DlgBridgeSelect   = True
    DlgBridgeAuth     == DlgBridgeAuth     = True
    DlgBridgeContacts == DlgBridgeContacts = True
    DlgPrivacy        == DlgPrivacy        = True
    DlgAnnouncedRelays == DlgAnnouncedRelays = True
    DlgModal a == DlgModal b = mdId a == mdId b && mdSelected a == mdSelected b
    DlgFull a == DlgFull b = fvId a == fvId b
    DlgPrompt a _ == DlgPrompt b _ = a == b
    DlgGuide a _ == DlgGuide b _ = a == b
    DlgPassphrase a _ == DlgPassphrase b _ = a == b
    DlgFlow a _ == DlgFlow b _ = a == b
    _             == _             = False

instance Show DialogMode where
    show DlgHelp         = "DlgHelp"
    show DlgAbout        = "DlgAbout"
    show DlgSettings     = "DlgSettings"
    show DlgVerify       = "DlgVerify"
    show DlgNewConn      = "DlgNewConn"
    show DlgKeys         = "DlgKeys"
    show DlgRegenKey     = "DlgRegenKey"
    show DlgExportWarn   = "DlgExportWarn"
    show DlgExportKeys   = "DlgExportKeys"
    show DlgInsertLink   = "DlgInsertLink"
    show DlgEmojiPicker  = "DlgEmojiPicker"
    show DlgPrivacy      = "DlgPrivacy"
    show DlgAnnouncedRelays = "DlgAnnouncedRelays"
    show DlgBridgeSelect   = "DlgBridgeSelect"
    show DlgBridgeAuth     = "DlgBridgeAuth"
    show DlgBridgeContacts = "DlgBridgeContacts"
    show (DlgModal m) = "DlgModal " ++ show (mdId m)
    show (DlgFull v) = "DlgFull " ++ show (fvId v)
    show (DlgGuide s _) = "DlgGuide " ++ show s
    show (DlgPrompt s _) = "DlgPrompt " ++ show s ++ " <callback>"
    show (DlgPassphrase s _) = "DlgPassphrase " ++ show s ++ " <callback>"
    show (DlgFlow s _) = "DlgFlow " ++ show s

data Layout = Layout
    { lCols :: Int        -- ^ total terminal columns
    , lRows :: Int        -- ^ total terminal rows
    , lLeftW :: Int       -- ^ contacts pane width (including border)
    , lRightW :: Int      -- ^ chat pane width (including border)
    , lChatH :: Int       -- ^ number of content rows (between header and input)
    , lIdentityH :: Int   -- ^ height of the inline identity panel (rows, including separator)
    , lToolbarRow :: Int  -- ^ absolute terminal row of the editor toolbar (1-based)
    } deriving stock (Eq)

-- | Terminal-space rectangle used by input hit-testing and menu/dropdown geometry.
data Rect = Rect
    { rectTop :: Int
    , rectBottom :: Int
    , rectLeft :: Int
    , rectRight :: Int
    } deriving stock (Eq, Show)

rectContains :: Rect -> Int -> Int -> Bool
rectContains r row col =
    row >= rectTop r && row <= rectBottom r && col >= rectLeft r && col <= rectRight r

-- | A box as written to the screen: its bounds, and row, column and text
-- of each line.
data Paint = Paint
    { paintBox  :: (Int, Int, Int, Int)
    , paintRows :: [(Int, Int, String)]
    } deriving stock (Eq, Show)

-- | What a scrollbar moves.
data ScrollTarget = ScrollDialog | ScrollContacts | ScrollChat | ScrollInput
    deriving stock (Eq, Show)

-- | What goes into the text field of a 'Modal'.
data Typed = Typed String | Pasted String | Erased

data InputEvent = KeyPaste String | KeyPasteLost | KeyPasteEnd
    | KeyChar Char | KeyEnter | KeyTab | KeyBackspace | KeyEscape
    | KeyUp | KeyDown | KeyLeft | KeyRight | KeyHome | KeyEnd
    | KeyPageUp | KeyPageDown
    | KeyShiftLeft | KeyShiftRight | KeyShiftHome | KeyShiftEnd
    | KeyCtrlN | KeyCtrlG | KeyCtrlQ | KeyCtrlD
    | KeyCtrlB | KeyCtrlU | KeyCtrlK
    | KeyCtrlT | KeyCtrlR | KeyCtrlE | KeyCtrlX
      -- ^ Italic, Color, Emoji, Clear (the toolbar; Ctrl+I is Tab).
    | KeyDelete | KeyCtrlA | KeyCtrlC | KeyCtrlV
    | KeyWordLeft | KeyWordRight | KeyShiftWordLeft | KeyShiftWordRight
    | KeyShiftTab
    | KeyShiftUp | KeyShiftDown
    | KeyCtrlP
      -- ^ Compare the safety number.
    | KeyCtrlL
      -- ^ Ctrl+L: lock (WF-09; no other binding reads \x0C).
    | KeyMouseLeft Int Int        -- row, col (1-based terminal coordinates)
    | KeyMouseDrag Int Int        -- row, col (drag with button held)
    | KeyMouseRelease Int Int     -- row, col (mouse release)
    | KeyMouseRight Int Int       -- row, col (right button pressed)
    | KeyMouseScrollUp Int Int    -- row, col (wheel scroll up)
    | KeyMouseScrollDown Int Int  -- row, col (wheel scroll down)
    | KeyIgnored
    | KeyF1 | KeyF2 | KeyF3 | KeyF4 | KeyF5
    | KeyUnknown
    deriving stock (Eq)

-- | The editing state beside the message box's own cursor and selection
-- ('asInputCursor', 'asSelectionStart').
data EditUi = EditUi
    { euClip  :: String          -- ^ the last copy, for Ctrl+V
    , euClick :: Maybe Click
    , euDrag  :: Maybe EditDrag  -- ^ what the held button extends
    , euField :: FieldCursor
    , euPick  :: Maybe Pick      -- ^ selected messages or dialog text
    , euHeld  :: (Int, Int)      -- ^ where the dragging pointer is
    , euSecret :: SecretEntry    -- ^ the open passphrase field
    , euHome :: Int              -- ^ the chosen action of the empty main screen
    }

-- | A passphrase field ('UmbraVox.TUI.SecretEntry'); 'Nothing' is empty.
data SecretEntry = SecretEntry { seField :: Maybe Secret, seShown :: Bool }

noSecret :: SecretEntry
noSecret = SecretEntry Nothing False

-- | A drag in the message box or a field grows by characters (1), words
-- (2) or lines (3) from the span first taken; in shown text it starts at a
-- position.
data EditDrag = DragComposer Int Span | DragField Int Span | DragPick Pos

-- | Cursor and anchor of the dialog field named by @fcKey@.
data FieldCursor = FieldCursor
    { fcKey :: String, fcLen :: Int, fcCursor :: Int, fcAnchor :: Maybe Int }

-- | Selected text that is not edited: in session @Int@'s messages, whole
-- messages there (anchor, head), or in the open dialog.
data Pick = PickChat Int Pos Pos | PickMessages Int Int Int | PickDialog Pos Pos
    deriving stock (Eq, Show)

emptyEdit :: EditUi
emptyEdit = EditUi "" Nothing Nothing (FieldCursor "" 0 0 Nothing) Nothing (0, 0) noSecret 0

-- | The cover's state and its own passphrase field.
data CoverUi = CoverUi
    { cuCover :: Maybe Cover
    , cuSecret :: SecretEntry
    , cuPrefs :: LockPrefs   -- ^ read when covering; kept through the full lock
    , cuSeed :: Word64       -- ^ the screensaver's own randomness
    , cuSince :: Double      -- ^ when it was covered (monotonic seconds)
    , cuDrawn :: Maybe (Int, Int)  -- ^ where the screensaver's word stands
    , cuErased :: Maybe (FilePath, Outcome)
      -- ^ everything was deleted: the marker's path and what to say
    , cuCopied :: Bool       -- ^ something was copied to the clipboard
    }

noCover :: CoverUi
noCover = CoverUi Nothing noSecret defaultLockPrefs 0 0 Nothing Nothing False

-- | Whether the screen is covered (not the full lock: 'cfgLocked').
screenCovered :: AppState -> IO Bool
screenCovered st = maybe False ((== Covered) . cvPhase) . cuCover <$> readIORef (asCover st)

-- | Nothing of the client is on screen: covered or locked.
behindCover :: AppState -> IO Bool
behindCover st = (||) <$> readIORef (cfgLocked (asConfig st)) <*> screenCovered st
