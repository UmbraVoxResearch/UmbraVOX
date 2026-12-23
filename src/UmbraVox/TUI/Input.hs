-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Input
    ( readKey, readCSI, readSS3, drainSeq
    , eventLoop
    , handleNormal, handleContact, handleChat, handleDialog, handleMouseDrag
    , handleSettingsDlg, handleNewConnDlg, handlePrivacyDlg
    , handleLockedInput, handleLockedClick, openUnlockPrompt
    , closeDialog, scrollDialog, menuTabAtColumn
    , strip'
    ) where

import Control.Concurrent (threadDelay)
import Control.Monad (void, when, unless)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Char (isDigit, toLower, toUpper)
import Data.List (findIndex, intercalate, isPrefixOf, isInfixOf)
import Data.IORef (readIORef, writeIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import System.IO (stdin, hReady)
import UmbraVox.App.Capabilities (Capability(..), requireCapability)
import UmbraVox.BuildProfile
    ( BuildPluginId(..), buildChasteOnly, pluginEnabled, pluginUnavailableStatus )
import UmbraVox.TUI.Contacts.AddContact (isOldInviteLink, oldInviteRefusal)
import UmbraVox.TUI.IdentityWarning (openPendingWarning)
import UmbraVox.TUI.Modal (modalClick, modalKey, modalLines)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Draft (moveSelection, notePrompt, promptStillHere, selectRow, syncComposer, touched)
import UmbraVox.TUI.Composer (whenComposer)
import UmbraVox.TUI.Render (render, lockScreenLines, messagesSavedFlag)
import UmbraVox.TUI.Menu (toggleMenu, handleMenu, openMenu, closeMenu, executeMenuItem)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand, wrapSelectionMarkersLink)
import UmbraVox.TUI.PaginatedList (pageItemBySlot, pageMaxIndex, slicePage, psPage)
import UmbraVox.TUI.Dialog
    ( browseOverlayLines, overlayBounds, overlayButtonAtLine, overlayCloseBounds
    , overlayScrollbarBounds, settingsOverlayLines
    , helpOverlayLines, aboutOverlayLines, newConnOverlayLines
    , verifyOverlayLines, keysOverlayLines, promptOverlayLines
    , passphraseOverlayLines, lockedPassphraseLines, lockBoxLines, lockButtonAtLine
    , SettingsTab(..), settingsTabAt, settingsTabLabels
    , regenKeyOverlayLines, exportWarnOverlayLines, exportKeysOverlayLines
    , privacyOverlayLines
    , wrapOverlayLines, insertLinkOverlayLines, emojiPickerOverlayLines
    , bridgeSelectOverlayLines, bridgeAuthOverlayLines
    , bridgeContactsOverlayLines, announcedRelaysOverlayLines
    )
import UmbraVox.TUI.EmojiPicker
    ( emojiCategories, emojiByCategory, searchEmoji
    , emojiPage, emojiPageCount, selectorKeys
    )
import UmbraVox.TUI.Constants (maxInputLen, maxDialogBufLen)
import UmbraVox.TUI.Actions (addSecureNotes, sendCurrentMessage,
    setStatus, adjustContactScroll)
import UmbraVox.TUI.RuntimeLock (resetIdentityKey, tryUnlock)
import UmbraVox.TUI.Layout (dropdownCol, sizeValid)
import qualified UmbraVox.TUI.Layout as Layout
import UmbraVox.TUI.InputBuffer
    ( computeInputBufferLayout, clampInputCursor, cursorIndexForScreenOffset
    , cursorIndexForLineColumn, ensureCursorVisible, clampInputScroll, iblShowScrollbar, iblMaxScroll
    , iblBodyW )
import qualified UmbraVox.TUI.InputBuffer as InputBuffer
import UmbraVox.TUI.RichText
    ( computeRichInputLayout, richCursorIndexForLineColumn
    , richCursorIndexForScreenOffset
    , richEnsureCursorVisible, richClampCursor
    , richMoveCursorLeft, richMoveCursorRight
    , richShowScrollbar, richMaxScroll, richContentW
    , richCursorLineIndex, richCursorTextDisplayCol
    )
import qualified UmbraVox.TUI.RichText as RichText
import UmbraVox.Network.MDNS (MDNSPeer(..))
import UmbraVox.Protocol.Encoding (splitOn, parseHostPort)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry, renderRelayEntry)

data GridRegion = RegionContacts | RegionActions | RegionChat | RegionOverlay
    deriving stock (Eq, Show)

toolbarButtonSpecs :: Bool -> [(String, RuntimeCommand)]
toolbarButtonSpecs _richEnabled =
    [ ("[ Bold ]", CmdInsertBold)
    , ("[ Italic ]", CmdInsertItalic)
    , ("[ Color ]", CmdInsertColor)
    , ("[ Link ]", CmdInsertLink)
    , ("[ Emoji ]", CmdInsertEmoji)
    ]

contactsToolbarWideSpecs :: [(String, RuntimeCommand)]
contactsToolbarWideSpecs =
    [ ("[ New ]", CmdOpenNewConversation)
    , ("[ Rename ]", CmdRenameContact)
    , ("[ Browse ]", CmdOpenBrowse)
    , ("[ Verify ]", CmdOpenVerify)
    ]

contactsToolbarTopSpecs :: [(String, RuntimeCommand)]
contactsToolbarTopSpecs = take 2 contactsToolbarWideSpecs

contactsToolbarBottomSpecs :: [(String, RuntimeCommand)]
contactsToolbarBottomSpecs = drop 2 contactsToolbarWideSpecs

buttonRowText :: [(String, RuntimeCommand)] -> String
buttonRowText = unwords . map fst

buttonCenterOffset :: Int -> [(String, RuntimeCommand)] -> Int
buttonCenterOffset width specs = max 0 ((width - length (buttonRowText specs)) `div` 2)

buttonAtColumn :: [(String, RuntimeCommand)] -> Int -> Maybe RuntimeCommand
buttonAtColumn specs col0 = go col0 specs
  where
    go _ [] = Nothing
    go c ((label, cmd):rest)
        | c >= 0 && c <= length label - 1 = Just cmd
        | otherwise = go (c - length label - 1) rest

contactsToolbarButtonRows :: Int -> [[(String, RuntimeCommand)]]
contactsToolbarButtonRows width
    | width >= length (buttonRowText contactsToolbarWideSpecs) = [contactsToolbarWideSpecs]
    | otherwise = [contactsToolbarTopSpecs, contactsToolbarBottomSpecs]

contactsToolbarTotalRows :: Int -> Int
contactsToolbarTotalRows width = 1 + length (contactsToolbarButtonRows width)

-- Input handling ----------------------------------------------------------
readKey :: IO InputEvent
readKey = do
    c <- getChar
    case c of
        '\n'   -> pure KeyEnter
        '\r'   -> pure KeyEnter
        '\t'   -> pure KeyTab
        '\DEL' -> pure KeyBackspace
        '\x08' -> pure KeyBackspace
        '\x0E' -> pure KeyCtrlN
        '\x07' -> pure KeyCtrlG
        '\x11' -> pure KeyCtrlQ
        '\x04' -> pure KeyCtrlD
        '\x02' -> pure KeyCtrlB
        '\x0B' -> pure KeyCtrlK
        '\x0C' -> pure KeyCtrlL
        '\x15' -> pure KeyCtrlU
        '\ESC' -> do
            ready <- hReady stdin
            if not ready then pure KeyEscape else do
                c2 <- getChar
                case c2 of
                    '[' -> readCSI; 'O' -> readSS3; _ -> pure KeyEscape
        _ -> pure (KeyChar c)

readCSI :: IO InputEvent
readCSI = do
    c <- getChar
    case c of
        'A' -> pure KeyUp; 'B' -> pure KeyDown
        'C' -> pure KeyRight; 'D' -> pure KeyLeft
        'H' -> pure KeyHome; 'F' -> pure KeyEnd
        '<' -> readMouseCSI
        '5' -> drainTilde >> pure KeyPageUp
        '6' -> drainTilde >> pure KeyPageDown
        '1' -> readCSIExtended
        _ -> drainSeq >> pure KeyUnknown
  where drainTilde = hReady stdin >>= \r -> when r (void getChar)

-- | Read a CSI sequence after seeing '2' (shift modifier).
-- ESC[1;2A=Shift+Up, B=Shift+Down, C=Shift+Right, D=Shift+Left,
-- H=Shift+Home, F=Shift+End.  Others are drained.
readCSIShift :: IO InputEvent
readCSIShift = do
    c <- getChar
    case c of
        'A' -> pure KeyUp
        'B' -> pure KeyDown
        'C' -> pure KeyShiftRight
        'D' -> pure KeyShiftLeft
        'H' -> pure KeyShiftHome
        'F' -> pure KeyShiftEnd
        _ -> drainSeq >> pure KeyUnknown

-- | Handle extended CSI sequences like ESC[1x~ for F-keys and ESC[1;Nm for modifiers.
-- F1=ESC[11~, F2=ESC[12~, F3=ESC[13~, F4=ESC[14~, F5=ESC[15~
-- Shift+Arrow/Home/End = ESC[1;2x
readCSIExtended :: IO InputEvent
readCSIExtended = do
    c2 <- getChar
    case c2 of
        ';' -> do
            -- ESC[1;Nm — modifier sequence
            modChar <- getChar
            case modChar of
                '2' -> readCSIShift  -- shift modifier
                _   -> drainSeq >> pure KeyUnknown
        '1' -> drainTilde' >> pure KeyF1   -- ESC[11~
        '2' -> drainTilde' >> pure KeyF2   -- ESC[12~
        '3' -> drainTilde' >> pure KeyF3   -- ESC[13~
        '4' -> drainTilde' >> pure KeyF4   -- ESC[14~
        '5' -> drainTilde' >> pure KeyF5   -- ESC[15~
        _   -> drainSeq >> pure KeyUnknown
  where drainTilde' = hReady stdin >>= \r -> when r (void getChar)

readSS3 :: IO InputEvent
readSS3 = do
    c <- getChar
    case c of
        'P' -> pure KeyF1; 'Q' -> pure KeyF2
        'R' -> pure KeyF3; 'S' -> pure KeyF4
        _   -> pure KeyUnknown

drainSeq :: IO ()
drainSeq = hReady stdin >>= \r -> when r (void getChar >> drainSeq)

readMouseCSI :: IO InputEvent
readMouseCSI = do
    seqBody <- readMouseBody ""
    pure (parseMouseCSI seqBody)
  where
    readMouseBody acc = do
        ch <- getChar
        let acc' = acc ++ [ch]
        if ch == 'M' || ch == 'm'
            then pure acc'
            else readMouseBody acc'

parseMouseCSI :: String -> InputEvent
parseMouseCSI raw =
    case reverse raw of
        [] -> KeyUnknown
        (term:revBody) ->
            let body = reverse revBody
            in case splitOn ';' body of
                [bS, xS, yS] ->
                    case (reads bS :: [(Int, String)],
                          reads xS :: [(Int, String)],
                          reads yS :: [(Int, String)]) of
                        ([(b, "")], [(x, "")], [(y, "")]) -> mouseEventFromButton term b x y
                        _ -> KeyUnknown
                _ -> KeyUnknown

-- | Mouse event for a terminator byte with its decoded button, column and row numbers.
mouseEventFromButton :: Char -> Int -> Int -> Int -> InputEvent
mouseEventFromButton term b x y =
    let button = b .&. 3
        isWheel = (b .&. 64) /= 0
        isMotion = (b .&. 32) /= 0
        wheelUp = isWheel && button == 0
        wheelDown = isWheel && button == 1
    in if isWheel && term == 'M' && wheelUp
        then KeyMouseScrollUp y x
        else if isWheel && term == 'M' && wheelDown
            then KeyMouseScrollDown y x
            else if term == 'M' && isMotion && button == 0
                then KeyMouseDrag y x
                else if term == 'm' && button == 3
                    then KeyMouseRelease y x
                    else if term == 'M' && button == 0 && not isWheel && not isMotion
                        then KeyMouseLeft y x
                        else KeyIgnored

-- Main event loop ---------------------------------------------------------
uiTickMicros :: Int
uiTickMicros = 250000

eventLoop :: AppState -> IO ()
eventLoop st = do
    running <- readIORef (asRunning st)
    when running $ do
        ready <- hReady stdin
        if ready
            then do
                key <- readKey
                -- The locked screen (WF-09) takes every key and click: only
                -- Unlock and Quit.
                locked <- readIORef (cfgLocked (asConfig st))
                case key of
                    KeyIgnored -> pure ()
                    _ | locked -> handleLockedInput st key
                    KeyMouseLeft row col -> handleMouseClick st row col
                    KeyMouseDrag row col -> handleMouseDrag st row col
                    KeyMouseRelease _ _ -> pure ()
                    KeyMouseScrollUp row col -> do
                        dlg <- readIORef (asDialogMode st)
                        case dlg of
                            Just _ -> scrollDialog st (-3)
                            Nothing -> handlePaneMouseWheel st row col (-3)
                    KeyMouseScrollDown row col -> do
                        dlg <- readIORef (asDialogMode st)
                        case dlg of
                            Just _ -> scrollDialog st 3
                            Nothing -> handlePaneMouseWheel st row col 3
                    _ -> do
                        dlg <- readIORef (asDialogMode st)
                        case dlg of
                            Just _  -> handleDialog st key
                            Nothing -> do
                                mOpen <- readIORef (asMenuOpen st)
                                case mOpen of
                                    Just _  -> handleMenu st key
                                    Nothing -> handleNormal st key
            else threadDelay uiTickMicros
        readIORef (asRunning st) >>= \r -> when r (render st >> eventLoop st)

-- Normal key handling -----------------------------------------------------
handleNormal :: AppState -> InputEvent -> IO ()
handleNormal st key = do
    focus <- readIORef (asFocus st)
    case key of
        KeyMouseLeft row col -> handleMouseClick st row col
        KeyTab   -> modifyIORef' (asFocus st) (\p -> case p of
            ContactPane  -> ChatPane
            ChatPane     -> IdentityPane
            IdentityPane -> ContactPane)
        KeyCtrlN -> runRuntimeCommand st CmdOpenNewConversation
        KeyCtrlG -> startGroupPrompt st
        KeyCtrlQ -> runRuntimeCommand st CmdQuit
        KeyCtrlD -> runRuntimeCommand st CmdQuit
        KeyF1    -> toggleMenu st MenuHelp
        KeyF2    -> toggleMenu st MenuPrefs
        KeyF3    -> toggleMenu st MenuIdentity
        KeyF4    -> toggleMenu st MenuContacts
        -- The Privacy panel (owner decision 2026-12-17: one key from the
        -- main screen and a status-bar click).
        KeyF5    -> runRuntimeCommand st CmdOpenPrivacy
        KeyCtrlL -> runRuntimeCommand st CmdLock
        KeyEscape -> do
            dlg <- readIORef (asDialogMode st)
            case dlg of
                Just _  -> closeDialog st
                Nothing -> pure ()
        _ -> case focus of
            ContactPane  -> handleContact st key
            ChatPane     -> handleChat st key
            IdentityPane -> handleIdentity st key

dialogLineCount :: AppState -> DialogMode -> IO Int
dialogLineCount _ DlgHelp = pure (length helpOverlayLines)
dialogLineCount _ DlgAbout = pure (length aboutOverlayLines)
dialogLineCount st DlgSettings = length <$> settingsOverlayLines st
dialogLineCount st DlgVerify = length <$> verifyOverlayLines st
dialogLineCount _ (DlgModal m) = pure (length (modalLines m))
dialogLineCount _ (DlgFull _) = pure 0
dialogLineCount _ DlgNewConn = pure (length newConnOverlayLines)
dialogLineCount st DlgKeys = length <$> keysOverlayLines st
-- The wrapped lines, as drawn: page and wheel scrolling reach the buttons
-- on a narrow terminal too.
dialogLineCount st DlgAnnouncedRelays = do
    lay <- readIORef (asLayout st)
    length . dialogRenderedLines lay <$> announcedRelaysOverlayLines st
dialogLineCount st DlgBrowse = length <$> browseOverlayLines st
dialogLineCount st DlgRegenKey = do
    checked <- readIORef (asRegenCheckbox st)
    length <$> regenKeyOverlayLines checked
dialogLineCount _ DlgExportWarn = pure (length (exportWarnOverlayLines False))
dialogLineCount st DlgExportKeys = length <$> exportKeysOverlayLines st
dialogLineCount st DlgPrivacy = length <$> privacyOverlayLines st
dialogLineCount st DlgInsertLink = do
    txt   <- readIORef (asLinkText st)
    url   <- readIORef (asLinkUrl st)
    focus <- readIORef (asLinkFocus st)
    pure (length (insertLinkOverlayLines txt url focus))
dialogLineCount st DlgEmojiPicker = do
    q    <- readIORef (asEmojiSearch st)
    cat  <- readIORef (asEmojiCategory st)
    page <- readIORef (asEmojiPage st)
    pure (length (emojiPickerOverlayLines q cat page))
dialogLineCount _ DlgBridgeSelect = pure (length bridgeSelectOverlayLines)
dialogLineCount _ DlgBridgeAuth = pure (length bridgeAuthOverlayLines)
dialogLineCount _ DlgBridgeContacts = pure (length bridgeContactsOverlayLines)
dialogLineCount st (DlgPrompt title _) = do
    buf <- readIORef (asDialogBuf st)
    pure (length (promptOverlayLines title buf))
dialogLineCount st (DlgPassphrase title _) = do
    n <- length <$> readIORef (asDialogBuf st)
    pure (length (passphraseOverlayLines title n))

dialogLines :: AppState -> DialogMode -> IO [String]
dialogLines _  DlgHelp = pure helpOverlayLines
dialogLines _  DlgAbout = pure aboutOverlayLines
dialogLines st DlgSettings = settingsOverlayLines st
dialogLines st DlgVerify = verifyOverlayLines st
dialogLines _  (DlgModal m) = pure (modalLines m)
dialogLines _  (DlgFull _) = pure []
dialogLines _  DlgNewConn = pure newConnOverlayLines
dialogLines st DlgKeys = keysOverlayLines st
dialogLines st DlgAnnouncedRelays = announcedRelaysOverlayLines st
dialogLines st DlgBrowse = browseOverlayLines st
dialogLines st DlgRegenKey = do
    checked <- readIORef (asRegenCheckbox st)
    regenKeyOverlayLines checked
dialogLines st DlgExportWarn = do
    checked <- readIORef (asRegenCheckbox st)
    pure (exportWarnOverlayLines checked)
dialogLines st DlgExportKeys = exportKeysOverlayLines st
dialogLines st DlgPrivacy = privacyOverlayLines st
dialogLines st DlgInsertLink = do
    txt   <- readIORef (asLinkText st)
    url   <- readIORef (asLinkUrl st)
    focus <- readIORef (asLinkFocus st)
    pure (insertLinkOverlayLines txt url focus)
dialogLines st DlgEmojiPicker = do
    q    <- readIORef (asEmojiSearch st)
    cat  <- readIORef (asEmojiCategory st)
    page <- readIORef (asEmojiPage st)
    pure (emojiPickerOverlayLines q cat page)
dialogLines _  DlgBridgeSelect = pure bridgeSelectOverlayLines
dialogLines _  DlgBridgeAuth = pure bridgeAuthOverlayLines
dialogLines _  DlgBridgeContacts = pure bridgeContactsOverlayLines
dialogLines st (DlgPrompt title _) = do
    buf <- readIORef (asDialogBuf st)
    pure (promptOverlayLines title buf)
dialogLines st (DlgPassphrase title _) = do
    n <- length <$> readIORef (asDialogBuf st)
    pure (passphraseOverlayLines title n)

dialogRenderedLines :: Layout -> [String] -> [String]
dialogRenderedLines lay rawLines =
    let (_, _, w, _) = overlayBounds lay (length rawLines)
        wrapWidth = max 1 (w - 3)
    in wrapOverlayLines wrapWidth rawLines

gridRegionsFor :: Layout -> Maybe Rect -> [ (GridRegion, Rect) ]
gridRegionsFor lay mOverlay =
    maybe id (\ov -> ((RegionOverlay, ov):)) mOverlay
        [ (RegionContacts, contactsRect)
        , (RegionActions, actionsRect)
        , (RegionChat, chatRect)
        ]
  where
    (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
    (actionsRow0, actionsCol0, actionsW, _) = Layout.actionsPaneBounds lay
    (chatRow0, chatCol0, chatW, chatH) = Layout.chatPaneBounds lay
    (inputRow0, _, _, inputH) = Layout.inputEntryBounds lay
    -- Keep input hit-testing aligned with rendered compact lower-left box:
    -- 3 content rows + 1 closing border row.
    actionsH = 4
    contactsRect = Rect contactsRow0 (contactsRow0 + contactsH - 1) contactsCol0 (contactsCol0 + contactsW - 1)
    actionsRect = Rect actionsRow0 (actionsRow0 + actionsH - 1) actionsCol0 (actionsCol0 + actionsW - 1)
    -- Include the input box bottom border row (where Send/Clear buttons live)
    chatBottom = max (chatRow0 + chatH - 1) (inputRow0 + inputH)
    chatRect = Rect chatRow0 chatBottom chatCol0 (chatCol0 + chatW - 1)

gridRegionAt :: Layout -> Maybe Rect -> Int -> Int -> Maybe GridRegion
gridRegionAt lay mOverlay row col = go (gridRegionsFor lay mOverlay)
  where
    go [] = Nothing
    go ((k, r):rest)
        | rectContains r row col = Just k
        | otherwise = go rest

dropdownRect :: Layout -> MenuTab -> Rect
dropdownRect lay tab =
    Rect itemStartRow itemEndRow dropCol (dropCol + boxW - 1)
  where
    items = menuTabItems tab
    boxW = menuBoxWidth tab
    dropCol = dropdownCol (lCols lay) tab
    itemStartRow = 3
    itemEndRow = itemStartRow + length items - 1

dropdownRendered :: Layout -> MenuTab -> Bool
dropdownRendered lay tab =
    let items = menuTabItems tab
        boxW = menuBoxWidth tab
        col = dropdownCol (lCols lay) tab
        startRow = 2
    in startRow + length items + 1 < lRows lay && col + boxW <= lCols lay

dropdownItemIndexAt :: Layout -> MenuTab -> Int -> Int -> Maybe Int
dropdownItemIndexAt lay tab row col =
    let Rect r0 r1 c0 c1 = dropdownRect lay tab
        idx = row - r0
        maxIdx = length (menuTabItems tab) - 1
    in if dropdownRendered lay tab
        && row >= r0 && row <= r1
        && col >= c0 && col <= c1
        then Just (max 0 (min maxIdx idx))
        else Nothing

handleMouseClick :: AppState -> Int -> Int -> IO ()
handleMouseClick st row col = do
    lay <- readIORef (asLayout st)
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just mode -> do
            rawLines <- dialogLines st mode
            let rows = dialogRenderedLines lay rawLines
            handleDialogMouseClick st lay mode rows rawLines row col
        Nothing -> do
            if row == lRows lay
                -- A click on the status bar opens the Privacy panel.
                then runRuntimeCommand st CmdOpenPrivacy
            else if row == 1
                then handleMenuBarClick st lay col
                else do
                    mOpen <- readIORef (asMenuOpen st)
                    case mOpen of
                        Just tab -> do
                            let mDrop = if dropdownRendered lay tab then Just (dropdownRect lay tab) else Nothing
                                region = gridRegionAt lay mDrop row col
                            case region of
                                Just RegionOverlay -> do
                                    handled <- handleDropdownClick st lay tab row col
                                    unless handled (closeMenu st)
                                _ -> do
                                    closeMenu st
                                    handlePaneClick st lay row col
                        Nothing -> handlePaneClick st lay row col

handleMouseDrag :: AppState -> Int -> Int -> IO ()
handleMouseDrag st row col = do
    lay <- readIORef (asLayout st)
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just mode -> do
            rawLines <- dialogLines st mode
            let rows = dialogRenderedLines lay rawLines
            handleDialogDrag st lay rows row col
        Nothing -> handlePaneDrag st lay row col

handleDialogDrag :: AppState -> Layout -> [String] -> Int -> Int -> IO ()
handleDialogDrag st lay rows row col = do
    let lineCount = length rows
    scrollOff <- readIORef (asDialogScroll st)
    let mSb = overlayScrollbarBounds lay lineCount scrollOff
    case mSb of
        Just (sbCol, trackTop, trackBot)
            | col == sbCol && row >= trackTop && row <= trackBot -> do
                let trackH  = trackBot - trackTop + 1
                    maxOff  = max 0 (lineCount - trackH)
                    newOff
                        | row <= trackTop = 0
                        | row >= trackBot = maxOff
                        | otherwise = (row - trackTop) * maxOff `div` max 1 (trackH - 1)
                writeIORef (asDialogScroll st) (max 0 (min maxOff newOff))
            | otherwise -> pure ()
        Nothing -> pure ()

handleDialogMouseClick :: AppState -> Layout -> DialogMode -> [String] -> [String] -> Int -> Int -> IO ()
handleDialogMouseClick _ _ (DlgFull _) _ _ _ _ = pure ()  -- a full view has no buttons
handleDialogMouseClick st lay dlg rows rawLines row col = do
    let lineCount = length rows
    closedByX <- handleOverlayTopClose st lay lineCount row col
    unless closedByX $ do
        -- Check for a click on the scrollbar track and jump offset if so.
        scrollOff <- readIORef (asDialogScroll st)
        let mSb = overlayScrollbarBounds lay lineCount scrollOff
        sbHandled <- case mSb of
            Just (sbCol, trackTop, trackBot) | col == sbCol && row >= trackTop && row <= trackBot -> do
                let trackH  = trackBot - trackTop + 1
                    maxOff  = max 0 (lineCount - trackH)
                    newOff
                        | row <= trackTop = 0
                        | row >= trackBot = maxOff
                        | otherwise = (row - trackTop) * maxOff `div` max 1 (trackH - 1)
                writeIORef (asDialogScroll st) (max 0 (min maxOff newOff))
                pure True
            _ -> pure False
        unless sbHandled $
            case dlg of
                DlgModal m       -> modalClick st (closeDialog st) m lay rawLines row col
                DlgBrowse        -> handleDlgBrowseClick st lay lineCount rows rawLines row col
                DlgSettings      -> handleDlgSettingsClick st lay lineCount rows rawLines row col
                DlgNewConn       -> handleDlgNewConnClick st lay lineCount rows rawLines row col
                DlgKeys          -> handleDlgKeysClick st lay lineCount rows rawLines row col
                DlgAnnouncedRelays -> handleDlgAnnouncedRelaysClick st lay lineCount rows row col
                DlgPrompt title cb -> handleDlgPromptClick st lay lineCount rows rawLines row col title cb
                DlgPassphrase title cb -> handleDlgPassphraseClick st lay lineCount row col title cb
                DlgRegenKey      -> handleDlgRegenKeyClick st lay lineCount rows rawLines row col
                DlgExportWarn    -> handleDlgExportWarnClick st lay lineCount rows row col
                DlgExportKeys    -> handleDlgCloseOnly st lay DlgExportKeys lineCount rows rawLines row col
                DlgInsertLink    -> handleDlgInsertLinkClick st lay lineCount rows row col
                DlgEmojiPicker   -> handleDlgEmojiPickerClick st lay lineCount rows rawLines row col
                DlgBridgeSelect   -> handleDlgBridgeSelectClick st lay lineCount rows row col
                DlgBridgeAuth     -> handleDlgCloseOnly st lay DlgBridgeAuth lineCount rows rawLines row col
                DlgBridgeContacts -> handleDlgCloseOnly st lay DlgBridgeContacts lineCount rows rawLines row col
                _                -> handleDlgCloseOnly st lay dlg lineCount rows rawLines row col

handleDlgCloseOnly :: AppState -> Layout -> DialogMode -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgCloseOnly st lay dlg lineCount _rows _rawLines row col = do
    lines' <- closeOnlyLines st dlg
    when (overlayButtonHit lay lineCount row col (lineCount - 1) lines' "close") $
        closeDialog st

closeOnlyLines :: AppState -> DialogMode -> IO [String]
closeOnlyLines _  DlgHelp    = pure helpOverlayLines
closeOnlyLines _  DlgAbout   = pure aboutOverlayLines
closeOnlyLines st DlgKeys    = keysOverlayLines st
closeOnlyLines st DlgAnnouncedRelays = announcedRelaysOverlayLines st
closeOnlyLines st DlgVerify  = verifyOverlayLines st
closeOnlyLines st DlgRegenKey = do
    checked <- readIORef (asRegenCheckbox st)
    regenKeyOverlayLines checked
closeOnlyLines _  DlgExportWarn = pure (exportWarnOverlayLines False)
closeOnlyLines st DlgExportKeys = exportKeysOverlayLines st
closeOnlyLines st DlgPrivacy = privacyOverlayLines st
closeOnlyLines _  DlgBridgeAuth = pure bridgeAuthOverlayLines
closeOnlyLines _  DlgBridgeContacts = pure bridgeContactsOverlayLines
closeOnlyLines _  _          = pure []

handleDlgBrowseClick :: AppState -> Layout -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgBrowseClick st lay lineCount rows _rawLines row col = do
    let footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx rows
    case lookup True [ (btn "prev",   stepBrowsePage st (-1))
                     , (btn "next",   stepBrowsePage st 1)
                     , (btn "search", openBrowseSearchPrompt st)
                     , (btn "clear",  clearBrowseSearch st)
                     , (btn "close",  closeDialog st)
                     ] of
        Just action -> action
        Nothing -> case overlayContentLine lay lineCount row col of
            Just lineIx -> do
                let lineText = rows !! lineIx
                case lineOptionKey lineText of
                    Just c -> selectBrowsePeerByDigit st c
                    Nothing
                        | "Search:" `isInfixOf` lineText -> openBrowseSearchPrompt st
                        | otherwise -> pure ()
            Nothing -> pure ()

handleDlgSettingsClick :: AppState -> Layout -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgSettingsClick st lay lineCount _rows rawLines row col = do
    lines' <- settingsOverlayLines st
    case overlayButtonAtLine lay rawLines 0 row col of
        Just tabLabel -> handleSettingsTabClick st tabLabel
        Nothing -> handleSettingsBodyClick st lay lineCount lines' row col

handleSettingsTabClick :: AppState -> String -> IO ()
handleSettingsTabClick st tabLabel =
    case lookup (map toLower tabLabel) (zip (map (map toLower) settingsTabLabels) [0..]) of
        Just tabIx -> writeIORef (asDialogTab st) tabIx
        Nothing -> pure ()

handleSettingsBodyClick :: AppState -> Layout -> Int -> [String] -> Int -> Int -> IO ()
handleSettingsBodyClick st lay lineCount lines' row col =
    let footerIx = lineCount - 1
    in if overlayButtonHit lay lineCount row col footerIx lines' "close"
        then closeDialog st
        else case overlayContentLine lay lineCount row col of
            Just lineIx ->
                case lineOptionKey (lines' !! lineIx) of
                    Just key -> handleSettingsDlg st (KeyChar key)
                    Nothing -> pure ()
            Nothing -> pure ()

handleDlgNewConnClick :: AppState -> Layout -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgNewConnClick st lay lineCount rows _rawLines row col = do
    let footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx rows
    case lookup True [ (btn "private", handleNewConnDlg st (KeyChar '1'))
                     , (btn "single",  handleNewConnDlg st (KeyChar '2'))
                     , (btn "group",   handleNewConnDlg st (KeyChar '3'))
                     , (btn "cancel",  closeDialog st)
                     ] of
        Just action -> action
        Nothing -> case overlayContentLine lay lineCount row col of
            Just lineIx ->
                case lineOptionKey (rows !! lineIx) of
                    Just '1' -> handleNewConnDlg st (KeyChar '1')
                    Just '2' -> handleNewConnDlg st (KeyChar '2')
                    Just '3' -> handleNewConnDlg st (KeyChar '3')
                    _ -> pure ()
            _      -> pure ()

handleDlgKeysClick :: AppState -> Layout -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgKeysClick st lay lineCount _rows _rawLines row col = do
    let footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx _rows
    case lookup True
            [ (btn "regenerate (f5)", runRuntimeCommand st CmdOpenRegenKey)
            , (btn "export keys", runRuntimeCommand st CmdOpenExportWarn)
            , (btn "import keys", runRuntimeCommand st CmdOpenImportKey)
            , (btn "close", closeDialog st)
            ] of
        Just action -> action
        Nothing -> pure ()

handleDlgPromptClick :: AppState -> Layout -> Int -> [String] -> [String]
                     -> Int -> Int -> String -> (String -> IO ()) -> IO ()
handleDlgPromptClick st lay lineCount _rows _rawLines row col title cb = do
    buf <- readIORef (asDialogBuf st)
    let lines' = promptOverlayLines title buf
        footerIx = lineCount - 1
    if overlayButtonHit lay lineCount row col footerIx lines' "ok"
        then submitPrompt st cb
    else if overlayButtonHit lay lineCount row col footerIx lines' "cancel"
        then do
            writeIORef (asDialogBuf st) ""
            closeDialog st
    else pure ()

handleDlgRegenKeyClick :: AppState -> Layout -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgRegenKeyClick st lay lineCount rows _rawLines row col = do
    checked <- readIORef (asRegenCheckbox st)
    lns <- regenKeyOverlayLines checked
    let footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx lns
    -- Clicking the checkbox line toggles it
    case overlayContentLine lay lineCount row col of
        Just li ->
            let lineText = strip' (rows !! li)
            in if "[ ]" `isPrefixOf` lineText || "[x]" `isPrefixOf` lineText
                then modifyIORef' (asRegenCheckbox st) not
                else pure ()
        _ -> pure ()
    -- Buttons
    case lookup True [ (btn "yes, regenerate", resetIdentityKey st)
                     , (btn "cancel",          closeDialog st)
                     ] of
        Just action -> action
        Nothing     -> pure ()

handleDlgExportWarnClick :: AppState -> Layout -> Int -> [String] -> Int -> Int -> IO ()
handleDlgExportWarnClick st lay lineCount rows row col = do
    checked <- readIORef (asRegenCheckbox st)
    let lns = exportWarnOverlayLines checked
        footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx lns
    case overlayContentLine lay lineCount row col of
        Just li ->
            let lineText = strip' (rows !! li)
            in if "[ ]" `isPrefixOf` lineText || "[x]" `isPrefixOf` lineText
                then modifyIORef' (asRegenCheckbox st) not
                else pure ()
        _ -> pure ()
    case lookup True [ (btn "continue export", writeIORef (asDialogMode st) (Just DlgExportKeys))
                     , (btn "cancel", closeDialog st)
                     ] of
        Just action -> action
        Nothing -> pure ()

handleDlgInsertLinkClick :: AppState -> Layout -> Int -> [String] -> Int -> Int -> IO ()
handleDlgInsertLinkClick st lay lineCount _rows row col = do
    txt   <- readIORef (asLinkText st)
    url   <- readIORef (asLinkUrl st)
    focus <- readIORef (asLinkFocus st)
    let lns = insertLinkOverlayLines txt url focus
        footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx lns
    case lookup True [ (btn "insert", submitInsertLink st)
                     , (btn "cancel", closeDialog st)
                     ] of
        Just action -> action
        Nothing -> case overlayContentLine lay lineCount row col of
            Just lineIx ->
                -- Line 1 => Text field (0-indexed), line 2 => URL field
                if lineIx == 1 then writeIORef (asLinkFocus st) 0
                else if lineIx == 2 then writeIORef (asLinkFocus st) 1
                else pure ()
            Nothing -> pure ()

handleOverlayTopClose :: AppState -> Layout -> Int -> Int -> Int -> IO Bool
handleOverlayTopClose st lay lineCount row col = do
    let (closeRow, closeStart, closeEnd) = overlayCloseBounds lay lineCount
        hit = row == closeRow && col >= closeStart && col <= closeEnd
    when hit (closeDialog st)
    pure hit

overlayButtonHit :: Layout -> Int -> Int -> Int -> Int -> [String] -> String -> Bool
overlayButtonHit lay _lineCount row col lineIx lines' target =
    case overlayButtonAtLine lay lines' lineIx row col of
        Just label -> map toLower label == map toLower target
        Nothing -> False

submitPrompt :: AppState -> (String -> IO ()) -> IO ()
submitPrompt st cb = do
    b <- readIORef (asDialogBuf st)
    before <- readIORef (asDialogMode st)
    cb b
    writeIORef (asDialogBuf st) ""
    -- A callback that opened another dialog keeps that dialog; any
    -- other outcome closes the prompt as before.
    after <- readIORef (asDialogMode st)
    case after of
        Just _ | before /= after -> pure ()
        _ -> closeDialog st

overlayContentLine :: Layout -> Int -> Int -> Int -> Maybe Int
overlayContentLine lay lineCount row col =
    let (r0, c0, w, h) = overlayBounds lay lineCount
        insideRows = row > r0 && row < r0 + h - 1
        insideCols = col > c0 && col < c0 + w - 1
    in if insideRows && insideCols
        then Just (row - r0 - 1)
        else Nothing

lineOptionKey :: String -> Maybe Char
lineOptionKey line =
    case dropWhile (== ' ') line of
        key:'.':_ -> Just (toLower key)
        _ -> Nothing

handleMenuBarClick :: AppState -> Layout -> Int -> IO ()
handleMenuBarClick st lay col = do
    mOpen <- readIORef (asMenuOpen st)
    case menuTabAtColumn (lCols lay) col of
        Just MenuQuit -> closeMenu st >> runRuntimeCommand st CmdQuit
        Just tab ->
            if mOpen == Just tab
                then closeMenu st
                else openMenu st tab
        Nothing -> pure ()

handleDropdownClick :: AppState -> Layout -> MenuTab -> Int -> Int -> IO Bool
handleDropdownClick st lay tab row col = do
    case dropdownItemIndexAt lay tab row col of
        Just idx -> do
            closeMenu st
            executeMenuItem st tab idx
            pure True
        Nothing ->
            pure False

handlePaneClick :: AppState -> Layout -> Int -> Int -> IO ()
handlePaneClick st lay row col = do
    richEnabled <- readIORef (asRichText st)
    let (toolbarRow0, _, _, _) = Layout.inputToolbarBounds lay
    case gridRegionAt lay Nothing row col of
        Just RegionContacts -> handleContactsRegionClick st lay row col
        Just RegionActions -> pure ()  -- actions area is now blank
        Just RegionChat -> handleChatRegionClick st lay richEnabled row col toolbarRow0
        _ -> pure ()

-- | Handle a click inside the contacts region: toolbar buttons, a contact row or the identity panel.
handleContactsRegionClick :: AppState -> Layout -> Int -> Int -> IO ()
handleContactsRegionClick st lay row col = do
    lay' <- readIORef (asLayout st)
    let (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
        contactsBottom = contactsRow0 + contactsH - 1
        identSepRow = contactsBottom + 1
        contentBottom = contactsRow0 + lChatH lay - 1
        leftContentEnd = contactsCol0 + contactsW - 1
        innerW = lLeftW lay' - 2
        tbRows = contactsToolbarTotalRows innerW
        tbStart = contactsRow0 + max 0 (contactsH - tbRows)
    if col <= leftContentEnd && row >= tbStart && row < contactsRow0 + contactsH
        then handleContactsToolbarClick st lay' row col
        else if col <= leftContentEnd && row < tbStart
        then selectContactByRow st (row - contactsRow0)
        else if col <= leftContentEnd && row > identSepRow && row <= contentBottom
            then writeIORef (asFocus st) IdentityPane
            else pure ()

-- | Handle a click inside the chat region: editor toolbar, Send/Clear buttons or cursor placement.
handleChatRegionClick :: AppState -> Layout -> Bool -> Int -> Int -> Int -> IO ()
handleChatRegionClick st lay richEnabled row col toolbarRow0 = do
    writeIORef (asFocus st) ChatPane
    if row == toolbarRow0
        then handleToolbarClick st lay richEnabled col
        else do
            -- Check if click is on the bottom border Send/Clear buttons
            let (inputRow0, _, _, inputH) = Layout.inputEntryBounds lay
                rw = lRightW lay
                bottomRow = inputRow0 + inputH  -- the box bottom border row
                -- Buttons: " [Send] [Clear] " on the right side of bottom border
                btns :: String
                btns = " [Send] [Clear] "
                btnsStart = lLeftW lay + rw - length btns
            if row == bottomRow && col >= btnsStart && col < btnsStart + 7
                then runRuntimeCommand st CmdSendCurrentMessage
                else if row == bottomRow && col >= btnsStart + 8 && col < btnsStart + 15
                then runRuntimeCommand st CmdClearInput
                else placeInputCursorIfNeeded st lay row col

-- | Handle clicks on the contacts toolbar ([ Browse ] [ Verify ]).
-- The toolbar is in the left pane's first input-area row.
handleContactsToolbarClick :: AppState -> Layout -> Int -> Int -> IO ()
handleContactsToolbarClick st lay row col = do
    let (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
        tbStart = contactsRow0 + max 0 (contactsH - contactsToolbarTotalRows contactsW)
        relRow = row - tbStart
        buttonRows = contactsToolbarButtonRows contactsW
    case drop (relRow - 1) buttonRows of
        rowSpecs:_ | relRow > 0 -> do
            let relCol = col - contactsCol0 - buttonCenterOffset contactsW rowSpecs
            case buttonAtColumn rowSpecs relCol of
                Just cmd -> runRuntimeCommand st cmd
                Nothing -> pure ()
        _ -> pure ()

handleToolbarClick :: AppState -> Layout -> Bool -> Int -> IO ()
handleToolbarClick st lay richEnabled col =
    case toolbarButtonAtColumn richEnabled bodyW (col - toolbarCol0) of
        Just cmd -> runRuntimeCommand st cmd
        Nothing -> pure ()
  where
    (_, toolbarCol0, bodyW, _) = Layout.inputToolbarBounds lay

-- | Compute the centering offset for toolbar buttons within bodyW.
toolbarCenterOffset :: Int -> Int
toolbarCenterOffset bodyW =
    buttonCenterOffset bodyW (toolbarButtonSpecs False)

toolbarButtonAtColumn :: Bool -> Int -> Int -> Maybe RuntimeCommand
toolbarButtonAtColumn richEnabled bodyW relCol =
    let offset = toolbarCenterOffset bodyW
    in buttonAtColumn (toolbarButtonSpecs richEnabled) (relCol - offset)

placeInputCursorIfNeeded :: AppState -> Layout -> Int -> Int -> IO ()
placeInputCursorIfNeeded st lay row col = do
    let (inputRow0, inputCol0, _, inputH) = Layout.inputEntryBounds lay
    buf <- readIORef (asInputBuf st)
    richEnabled <- readIORef (asRichText st)
    let inputLayout = currentInputLayout lay buf
        richLayout = currentRichInputLayout lay buf
        contentRight
            | richEnabled = inputCol0 + richContentW' richLayout - 1
            | otherwise = inputCol0 + iblBodyW inputLayout - (if iblShowScrollbar inputLayout then 1 else 0) - 1
    when (row >= inputRow0 && row <= inputRow0 + inputH - 1 && col >= inputCol0 && col <= contentRight) $ do
        scrollOff <- readIORef (asInputScroll st)
        let rowOff = row - inputRow0
            colOff = col - inputCol0
            cursor
                | richEnabled = richCursorIndexForScreenOffset richLayout scrollOff rowOff colOff
                | otherwise = cursorIndexForScreenOffset inputLayout scrollOff rowOff colOff
            clampedCursor
                | richEnabled = richClampCursor richLayout cursor
                | otherwise = clampInputCursor buf cursor
            newScroll
                | richEnabled = richEnsureCursorVisible richLayout scrollOff clampedCursor
                | otherwise = ensureCursorVisible inputLayout scrollOff clampedCursor
        writeIORef (asInputCursor st) clampedCursor
        writeIORef (asInputScroll st) newScroll
        writeIORef (asSelectionStart st) Nothing

selectContactByRow :: AppState -> Int -> IO ()
selectContactByRow st rowOffset = do
    sessions <- readIORef (cfgSessions (asConfig st))
    cScroll <- readIORef (asContactScroll st)
    let n = Map.size sessions
        idx = cScroll + rowOffset
    when (idx >= 0 && idx < n) $ do
        selectRow st idx
        _ <- syncComposer st
        writeIORef (asFocus st) ContactPane

menuTabAtColumn :: Int -> Int -> Maybe MenuTab
menuTabAtColumn totalW col =
    go starts tabs
  where
    tabs = [minBound..maxBound] :: [MenuTab]
    labels = map menuTabLabel tabs
    tabsContentW = 1 + sum (map (\l -> length l + 1) labels)
    fillW = max 0 (totalW - tabsContentW - 2)
    starts = scanl (+) (3 + fillW) (map (\l -> length l + 1) labels)
    go [] _ = Nothing
    go _ [] = Nothing
    go (s:ss) (t:ts) =
        let w = length (menuTabLabel t)
        in if col >= s && col < s + w then Just t else go ss ts

-- Contact key handling ----------------------------------------------------

handleContact :: AppState -> InputEvent -> IO ()
handleContact st key = do
    touched st
    _ <- syncComposer st
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    lay <- readIORef (asLayout st)
    let visRows = lChatH lay - lIdentityH lay
    case key of
        KeyUp    -> do
            moveSelection st (\i -> max 0 (i-1))
            adjustContactScroll st visRows
        KeyDown  -> do
            moveSelection st (\i -> min (max 0 (n-1)) (i+1))
            adjustContactScroll st visRows
        KeyPageUp -> do
            moveSelection st (\i -> max 0 (i - max 1 visRows))
            adjustContactScroll st visRows
        KeyPageDown -> do
            moveSelection st (\i -> min (max 0 (n-1)) (i + max 1 visRows))
            adjustContactScroll st visRows
        KeyEnter -> writeIORef (asFocus st) ChatPane >> writeIORef (asChatScroll st) 0
        _ -> pure ()
    _ <- syncComposer st
    pure ()

handlePaneMouseWheel :: AppState -> Int -> Int -> Int -> IO ()
handlePaneMouseWheel st row col delta = do
    lay <- readIORef (asLayout st)
    sessions <- readIORef (cfgSessions (asConfig st))
    richEnabled <- readIORef (asRichText st)
    let contactsH = lChatH lay - lIdentityH lay
        inRect (Rect r0 r1 c0 c1) = row >= r0 && row <= r1 && col >= c0 && col <= c1
        (chatRow0, chatCol0, chatW, chatH) = Layout.chatPaneBounds lay
        chatRect = Rect chatRow0 (chatRow0 + chatH - 1) chatCol0 (chatCol0 + chatW - 1)
        (inputRow0, inputCol0, inputW, inputH) = Layout.inputEntryBounds lay
        inputRect = Rect inputRow0 (inputRow0 + inputH - 1) inputCol0 (inputCol0 + inputW - 1)
    if gridRegionAt lay Nothing row col == Just RegionContacts
        then do
            let total = Map.size sessions
                maxOff = max 0 (total - contactsH)
            modifyIORef' (asContactScroll st) (\off -> max 0 (min maxOff (off + delta)))
            -- Keep selected contact on-screen when wheel scrolling contacts.
            sel <- readIORef (asSelected st)
            off <- readIORef (asContactScroll st)
            let visTop = off
                visBot = off + max 0 (contactsH - 1)
            when (sel >= 0 && (sel < visTop || sel > visBot)) $
                selectRow st (max 0 (min (max 0 (total - 1)) visTop))
            _ <- syncComposer st
            pure ()
        else if inRect chatRect
            then do
                mSi <- fmap snd <$> syncComposer st
                total <- maybe (pure 0) (fmap length . readIORef . siHistory) mSi
                let maxOff = max 0 (total - lChatH lay)
                modifyIORef' (asChatScroll st) (\off -> max 0 (min maxOff (off + delta)))
            else if inRect inputRect
                then do
                    buf <- readIORef (asInputBuf st)
                    if richEnabled
                        then do
                            let inputLayout = currentRichInputLayout lay buf
                            modifyIORef' (asInputScroll st)
                                (\off -> max 0 (min (richMaxScroll inputLayout) (off + delta)))
                        else do
                            let inputLayout = currentInputLayout lay buf
                            modifyIORef' (asInputScroll st)
                                (\off -> max 0 (min (iblMaxScroll inputLayout) (off + delta)))
                else pure ()

handlePaneDrag :: AppState -> Layout -> Int -> Int -> IO ()
handlePaneDrag st lay row col = do
    sessions <- readIORef (cfgSessions (asConfig st))
    richEnabled <- readIORef (asRichText st)
    let totalContacts = Map.size sessions
        contactsH = max 1 (lChatH lay - lIdentityH lay)
        contactsMaxOff = max 0 (totalContacts - contactsH)
        contactsShowSb = totalContacts > contactsH
        (contactsRow0, _, _, _) = Layout.contactsPaneBounds lay
        contactsSbCol = lLeftW lay - 1
        chatH = max 1 (lChatH lay)
        chatRow0 = 2
        rightSbCol = lCols lay - 1

    when (contactsShowSb && col == contactsSbCol && row >= contactsRow0 && row <= contactsRow0 + contactsH - 1) $ do
        let trackH = contactsH
            rowOff = row - contactsRow0
            newOff = rowOff * contactsMaxOff `div` max 1 (trackH - 1)
        writeIORef (asContactScroll st) (max 0 (min contactsMaxOff newOff))

    mSi <- fmap snd <$> syncComposer st
    totalChat <- maybe (pure 0) (fmap length . readIORef . siHistory) mSi
    let chatMaxOff = max 0 (totalChat - chatH)
        chatShowSb = totalChat > chatH
    when (chatShowSb && col == rightSbCol && row >= chatRow0 && row <= chatRow0 + chatH - 1) $ do
        let trackH = chatH
            rowOff = row - chatRow0
            offFromTop = rowOff * chatMaxOff `div` max 1 (trackH - 1)
            newOff = chatMaxOff - offFromTop
        writeIORef (asChatScroll st) (max 0 (min chatMaxOff newOff))

    let (inputRow0, _, _, inputH) = Layout.inputEntryBounds lay
    buf <- readIORef (asInputBuf st)
    let inputLayout = currentInputLayout lay buf
        richLayout = currentRichInputLayout lay buf
        inputMaxOff = iblMaxScroll inputLayout
        richInputMaxOff = richMaxScroll richLayout
        inputShowSb = iblShowScrollbar inputLayout
        richInputShowSb = richShowScrollbar richLayout
    when (((not richEnabled && inputShowSb) || (richEnabled && richInputShowSb))
        && col == rightSbCol && row >= inputRow0 && row <= inputRow0 + inputH - 1) $ do
        let trackH = max 1 inputH
            rowOff = row - inputRow0
            maxOff = if richEnabled then richInputMaxOff else inputMaxOff
            offFromTop = rowOff * maxOff `div` max 1 (trackH - 1)
            newOff = maxOff - offFromTop
        writeIORef (asInputScroll st) (max 0 (min (if richEnabled then richInputMaxOff else inputMaxOff) newOff))

handleIdentity :: AppState -> InputEvent -> IO ()
handleIdentity st key = case key of
    KeyEnter -> runRuntimeCommand st CmdOpenRegenKey
    _        -> pure ()

currentInputLayout :: Layout -> String -> InputBuffer.InputBufferLayout
currentInputLayout lay buf =
    let (_, _, bodyW, entryRows) = Layout.inputEntryBounds lay
    in computeInputBufferLayout bodyW entryRows buf

currentRichInputLayout :: Layout -> String -> RichTextLayout
currentRichInputLayout lay buf =
    let (_, _, bodyW, entryRows) = Layout.inputEntryBounds lay
    in computeRichInputLayout bodyW entryRows buf

type RichTextLayout = RichText.RichInputLayout

richContentW' :: RichTextLayout -> Int
richContentW' = richContentW

handleChat :: AppState -> InputEvent -> IO ()
handleChat st key = do
    lay <- readIORef (asLayout st)
    let ch = lChatH lay
    touched st
    _ <- syncComposer st
    buf <- readIORef (asInputBuf st)
    richEnabled <- readIORef (asRichText st)
    cursor0 <- readIORef (asInputCursor st)
    scroll0 <- readIORef (asInputScroll st)
    let inputLayout = currentInputLayout lay buf
        richLayout = currentRichInputLayout lay buf
        cursor = clampInputCursor buf cursor0
        richCursor0 = richClampCursor richLayout cursor0
        scrollOff = clampInputScroll inputLayout scroll0
        richScrollOff = max 0 (min (richMaxScroll richLayout) scroll0)
        activeCursor = if richEnabled then richCursor0 else cursor
        syncScroll newCursor newScroll =
            if richEnabled
                then writeIORef (asInputCursor st) (richClampCursor richLayout newCursor)
                    >> writeIORef (asInputScroll st) (richEnsureCursorVisible richLayout newScroll newCursor)
                else writeIORef (asInputCursor st) newCursor
                    >> writeIORef (asInputScroll st) (ensureCursorVisible inputLayout newScroll newCursor)
        -- Clear selection and move cursor (non-shift movement)
        clearSelAndSync newCursor newScroll = do
            writeIORef (asSelectionStart st) Nothing
            syncScroll newCursor newScroll
        replaceBuffer newBuf newCursor = whenComposer st $ do
            let clampedCursor = clampInputCursor newBuf newCursor
                newLayout = currentInputLayout lay newBuf
                newRichLayout = currentRichInputLayout lay newBuf
            writeIORef (asInputBuf st) newBuf
            writeIORef (asSelectionStart st) Nothing
            if richEnabled
                then do
                    let richCursor' = richClampCursor newRichLayout clampedCursor
                    writeIORef (asInputCursor st) richCursor'
                    writeIORef (asInputScroll st) (richEnsureCursorVisible newRichLayout 0 richCursor')
                else do
                    writeIORef (asInputCursor st) clampedCursor
                    writeIORef (asInputScroll st) (ensureCursorVisible newLayout 0 clampedCursor)
        -- Extend selection: remember start if not set, then move cursor
        extendSel newCursor newScroll = do
            mSel <- readIORef (asSelectionStart st)
            case mSel of
                Nothing -> writeIORef (asSelectionStart st) (Just activeCursor)
                Just _ -> pure ()
            syncScroll newCursor newScroll
        -- Wrap selected text or insert empty markers at cursor
        insertFormatMarkers open close = do
            mSel <- readIORef (asSelectionStart st)
            case mSel of
                Just selStart -> do
                    let lo = min selStart activeCursor
                        hi = max selStart activeCursor
                        (pre, rest') = splitAt lo buf
                        (mid, post) = splitAt (hi - lo) rest'
                        newBuf = pre ++ open ++ mid ++ close ++ post
                        newCursor = lo + length open + (hi - lo) + length close
                    writeIORef (asRichText st) True
                    replaceBuffer newBuf newCursor
                Nothing -> do
                    let (lhs, rhs) = splitAt activeCursor buf
                        snippet = open ++ close
                        newBuf = lhs ++ snippet ++ rhs
                        newCursor = activeCursor + length open
                    writeIORef (asRichText st) True
                    replaceBuffer newBuf newCursor
    case key of
        KeyChar c
            | length buf >= maxInputLen -> pure ()
            | otherwise -> do
                let (lhs, rhs) = splitAt activeCursor buf
                replaceBuffer (lhs ++ [c] ++ rhs) (activeCursor + 1)
        KeyBackspace
            | richEnabled && richCursor0 <= 0 -> pure ()
            | not richEnabled && cursor <= 0 -> pure ()
            | otherwise -> do
                let (lhs, rhs) = splitAt activeCursor buf
                replaceBuffer (init lhs ++ rhs) (activeCursor - 1)
        KeyEnter     -> whenComposer st (sendCurrentMessage st >> writeIORef (asInputScroll st) 0
                            >> writeIORef (asInputCursor st) 0 >> writeIORef (asSelectionStart st) Nothing)
        KeyUp
            | richEnabled && length (RichText.rilWrapped richLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveRichInputCursorVertical st lay buf richCursor0 richScrollOff (-1)
            | not richEnabled && length (InputBuffer.iblRendered inputLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveInputCursorVertical st lay buf cursor scrollOff (-1)
            | otherwise
            -> writeIORef (asSelectionStart st) Nothing >> modifyIORef' (asChatScroll st) (+1)
        KeyDown
            | richEnabled && length (RichText.rilWrapped richLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveRichInputCursorVertical st lay buf richCursor0 richScrollOff 1
            | not richEnabled && length (InputBuffer.iblRendered inputLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveInputCursorVertical st lay buf cursor scrollOff 1
            | otherwise
            -> writeIORef (asSelectionStart st) Nothing >> modifyIORef' (asChatScroll st) (\s -> max 0 (s-1))
        KeyPageUp    -> modifyIORef' (asChatScroll st) (+ch)
        KeyPageDown  -> modifyIORef' (asChatScroll st) (\s -> max 0 (s-ch))
        KeyLeft
            | richEnabled && richCursor0 <= 0 -> writeIORef (asSelectionStart st) Nothing
            | richEnabled -> clearSelAndSync (richMoveCursorLeft richLayout richCursor0) richScrollOff
            | cursor <= 0 -> writeIORef (asSelectionStart st) Nothing
            | otherwise -> clearSelAndSync (cursor - 1) scrollOff
        KeyRight
            | richEnabled && richCursor0 >= length buf -> writeIORef (asSelectionStart st) Nothing
            | richEnabled -> clearSelAndSync (richMoveCursorRight richLayout richCursor0) richScrollOff
            | cursor >= length buf -> writeIORef (asSelectionStart st) Nothing
            | otherwise -> clearSelAndSync (cursor + 1) scrollOff
        KeyHome
            | richEnabled -> clearSelAndSync (richClampCursor richLayout 0) richScrollOff
            | otherwise -> clearSelAndSync 0 scrollOff
        KeyEnd
            | richEnabled -> clearSelAndSync (richClampCursor richLayout (length buf)) richScrollOff
            | otherwise -> clearSelAndSync (length buf) scrollOff
        -- Shift+Left/Right extend selection
        KeyShiftLeft
            | richEnabled && richCursor0 <= 0 -> pure ()
            | richEnabled -> extendSel (richMoveCursorLeft richLayout richCursor0) richScrollOff
            | cursor <= 0 -> pure ()
            | otherwise -> extendSel (cursor - 1) scrollOff
        KeyShiftRight
            | richEnabled && richCursor0 >= length buf -> pure ()
            | richEnabled -> extendSel (richMoveCursorRight richLayout richCursor0) richScrollOff
            | cursor >= length buf -> pure ()
            | otherwise -> extendSel (cursor + 1) scrollOff
        KeyShiftHome
            | richEnabled -> extendSel (richClampCursor richLayout 0) richScrollOff
            | otherwise -> extendSel 0 scrollOff
        KeyShiftEnd
            | richEnabled -> extendSel (richClampCursor richLayout (length buf)) richScrollOff
            | otherwise -> extendSel (length buf) scrollOff
        -- Formatting shortcuts
        KeyCtrlB -> insertFormatMarkers "**" "**"
        KeyCtrlI -> insertFormatMarkers "*" "*"
        KeyCtrlU -> insertFormatMarkers "<u>" "</u>"
        KeyCtrlK -> openInsertLinkDialog st buf activeCursor
        _            -> pure ()

moveInputCursorVertical :: AppState -> Layout -> String -> Int -> Int -> Int -> IO ()
moveInputCursorVertical st lay buf cursor scrollOff delta = do
    let inputLayout = currentInputLayout lay buf
        lineIx = InputBuffer.cursorLineIndex inputLayout cursor
        targetLine = max 0 (min (max 0 (length (InputBuffer.iblWrapped inputLayout) - 1)) (lineIx + delta))
        targetCursor = cursorForLineAndColumn inputLayout targetLine
            (InputBuffer.cursorTextDisplayCol inputLayout cursor)
        newScroll = ensureCursorVisible inputLayout scrollOff targetCursor
    writeIORef (asInputCursor st) targetCursor
    writeIORef (asInputScroll st) newScroll

moveRichInputCursorVertical :: AppState -> Layout -> String -> Int -> Int -> Int -> IO ()
moveRichInputCursorVertical st lay buf cursor scrollOff delta = do
    let inputLayout = currentRichInputLayout lay buf
        lineIx = richCursorLineIndex inputLayout cursor
        targetLine = max 0 (min (max 0 (length (RichText.rilWrapped inputLayout) - 1)) (lineIx + delta))
        targetCursor = richCursorIndexForLineColumn inputLayout targetLine
            (richCursorTextDisplayCol inputLayout cursor)
        newScroll = richEnsureCursorVisible inputLayout scrollOff targetCursor
    writeIORef (asInputCursor st) targetCursor
    writeIORef (asInputScroll st) newScroll

cursorForLineAndColumn :: InputBuffer.InputBufferLayout -> Int -> Int -> Int
cursorForLineAndColumn inputLayout lineIx textCol =
    cursorIndexForLineColumn inputLayout lineIx textCol

-- Dialogs -----------------------------------------------------------------

-- | Close the current dialog and reset the dialog scroll position.
closeDialog :: AppState -> IO ()
closeDialog st = do
    -- The typed passphrase never outlives its prompt (WF-09).
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgPassphrase _ _) -> writeIORef (asDialogBuf st) ""
        _ -> pure ()
    writeIORef (asDialogMode st) Nothing
    writeIORef (asDialogScroll st) 0
    case dlg of
        Just (DlgModal m) -> mdClose m
        _ -> pure ()
    -- A warning that could not open over this dialog opens now.
    openPendingWarning st

-- | Scroll the current dialog overlay by a given delta (positive = down).
-- Reads the current dialog's total line count to enforce the upper bound.
scrollDialog :: AppState -> Int -> IO ()
scrollDialog st delta = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Nothing -> pure ()
        Just mode -> do
            lay <- readIORef (asLayout st)
            totalLines <- dialogLineCount st mode
            let (_, _, _, h) = overlayBounds lay totalLines
                contentH = h - 2
                maxOff   = max 0 (totalLines - contentH)
            modifyIORef' (asDialogScroll st) (\off -> max 0 (min maxOff (off + delta)))

handleDialog :: AppState -> InputEvent -> IO ()
handleDialog st KeyEscape = closeDialog st
handleDialog st key = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        -- Read-only dialogs: arrow/page keys scroll; any other key closes.
        Just DlgHelp   -> handleScrollableReadOnly st key DlgHelp
        Just DlgAbout  -> handleScrollableReadOnly st key DlgAbout
        Just DlgKeys   -> handleScrollableInteractive st key (handleKeysDlg st key)
        Just DlgVerify -> handleScrollableReadOnly st key DlgVerify
        Just (DlgModal m) -> case key of
            KeyCtrlL -> runRuntimeCommand st CmdLock
            KeyCtrlQ -> runRuntimeCommand st CmdQuit
            KeyCtrlD -> runRuntimeCommand st CmdQuit
            KeyChar c | toLower c == 's' -> saveWhenSmall st m
            _ -> modalKey st (closeDialog st) m key
        Just (DlgFull view) -> case key of
            KeyCtrlL -> runRuntimeCommand st CmdLock
            KeyCtrlQ -> runRuntimeCommand st CmdQuit
            KeyCtrlD -> runRuntimeCommand st CmdQuit
            KeyChar c -> sequence_ (lookup (toLower c) (fvKeys view))
            _ -> pure ()
        -- Interactive dialogs: scroll keys are intercepted for Up/Down only;
        -- PageUp/PageDown are passed through to dialog-specific handlers.
        Just DlgBrowse   -> handleScrollableInteractive st key (handleBrowseDlg st key)
        Just DlgSettings -> handleScrollableInteractive st key (handleSettingsDlg st key)
        Just DlgNewConn  -> handleScrollableInteractive st key (handleNewConnDlg st key)
        Just DlgRegenKey -> handleScrollableInteractive st key (handleRegenKeyDlg st key)
        Just DlgExportWarn -> handleScrollableInteractive st key (handleExportWarnDlg st key)
        Just DlgExportKeys -> handleScrollableReadOnly st key DlgExportKeys
        Just DlgPrivacy    -> handleScrollableInteractive st key (handlePrivacyDlg st key)
        -- N1: Up/Down select an announced relay, so the dialog handles
        -- its own keys (page keys scroll).
        Just DlgAnnouncedRelays -> handleAnnouncedRelaysDlg st key
        Just DlgInsertLink   -> handleInsertLinkDlg st key
        Just DlgEmojiPicker  -> handleEmojiPickerDlg st key
        Just DlgBridgeSelect   -> handleBridgeSelectDlg st key
        Just DlgBridgeAuth     -> handleBridgeAuthDlg st key
        Just DlgBridgeContacts -> handleScrollableReadOnly st key DlgBridgeContacts
        Just (DlgPassphrase _ cb) -> handlePassphraseDlg st key cb
        Just (DlgPrompt _ cb) ->
            handleScrollableInteractive st key $ case key of
                KeyCtrlL     -> runRuntimeCommand st CmdLock
                KeyEnter     -> submitPrompt st cb
                KeyChar c    -> modifyIORef' (asDialogBuf st) (\s ->
                    if length s >= maxDialogBufLen then s else s ++ [c])
                KeyBackspace -> modifyIORef' (asDialogBuf st) (\s -> if null s then s else init s)
                _            -> pure ()
        _ -> closeDialog st

-- | Below 80x24 the Share My Card screen cannot be drawn, and its warning
-- offers S to save (D22-02).  At any other size a letter does nothing.
saveWhenSmall :: AppState -> Modal -> IO ()
saveWhenSmall st m = do
    (rows, cols) <- readIORef (asTermSize st)
    unless (sizeValid rows cols || not ("share-" `isPrefixOf` mdId m)) $
        sequence_ (lookup "Save" (mdActions m))

-- | The Privacy panel: 1 requests (none or card), 2 relay-only, d DHT,
-- l LAN, p path, r requests, k contact card, o Go offline/online, x Lock
-- (WF-09); Enter or q closes.  The panel stays open, showing the result.
handlePrivacyDlg :: AppState -> InputEvent -> IO ()
handlePrivacyDlg st key = case key of
    KeyChar c
        | c == 'x' -> runRuntimeCommand st CmdLock
        | c == '1' -> runRuntimeCommand st CmdToggleRequests
        | c == 'n' -> runRuntimeCommand st CmdToggleNearby
        | c == '2' -> runRuntimeCommand st CmdToggleRelayOnly
        | c == 'd' -> runRuntimeCommand st CmdToggleDHT
        | c == 'l' -> runRuntimeCommand st CmdToggleMDNS
        | c == 'p' -> runRuntimeCommand st CmdTogglePath
        | c == 'r' -> runRuntimeCommand st CmdOpenRequests
        | c == 'k' -> runRuntimeCommand st CmdShowContactCard
        | c == 'o' -> runRuntimeCommand st CmdToggleOffline
        | c == 'q' -> closeDialog st
    KeyEnter -> closeDialog st
    _ -> pure ()

-- | The locked screen (WF-09): q, Ctrl+Q or Ctrl+D quit (the same teardown
-- as the lock); Enter or u asks for the passphrase; every other key does
-- nothing.  With the passphrase prompt open its keys apply; Esc returns to
-- the locked screen.
handleLockedInput :: AppState -> InputEvent -> IO ()
handleLockedInput st key = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgPassphrase _ cb) -> handlePassphraseDlg st key cb
        Just _ -> do
            -- Nothing else opens while locked; a dialog of the unlocked
            -- screen left here is closed without running anything.
            writeIORef (asDialogBuf st) ""
            closeDialog st
        Nothing -> case key of
            KeyCtrlQ -> runRuntimeCommand st CmdQuit
            KeyCtrlD -> runRuntimeCommand st CmdQuit
            KeyChar c | c == 'q' || c == 'Q' -> runRuntimeCommand st CmdQuit
            KeyEnter -> openUnlockPrompt st
            KeyChar c | c == 'u' || c == 'U' -> openUnlockPrompt st
            KeyMouseLeft row col -> handleLockedClick st row col
            _ -> pure ()

-- | Open the unlock prompt on the locked screen: the typed text is not
-- echoed and goes only to the unlock.
openUnlockPrompt :: AppState -> IO ()
openUnlockPrompt st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) (Just (DlgPassphrase "Unlock: enter the passphrase"
        (\pass -> do
            stillLocked <- tryUnlock st pass
            pure stillLocked)))

-- | A click on the locked screen: Unlock asks for the passphrase, Quit
-- quits; the passphrase prompt's own buttons are handled like a dialog's.
handleLockedClick :: AppState -> Int -> Int -> IO ()
handleLockedClick st row col = do
    lay <- readIORef (asLayout st)
    saved <- messagesSavedFlag st
    let lns = lockScreenLines saved
        lineIx = length (lockBoxLines lay lns) - 1
    if lockButtonHit lay lns lineIx row col "unlock"
        then openUnlockPrompt st
        else when (lockButtonHit lay lns lineIx row col "quit") (runRuntimeCommand st CmdQuit)

lockButtonHit :: Layout -> [String] -> Int -> Int -> Int -> String -> Bool
lockButtonHit lay lns lineIx row col target =
    case lockButtonAtLine lay lns lineIx row col of
        Just label -> map toLower label == target
        Nothing -> False

-- | A secret prompt (WF-09): the typed text is kept in the dialog buffer
-- and shown as dots only.  Enter hands it to the callback, which says
-- whether what is open stays open (a wrong passphrase keeps the prompt;
-- 'False' closes it).  Esc closes the prompt and clears the buffer.
handlePassphraseDlg :: AppState -> InputEvent -> (String -> IO Bool) -> IO ()
handlePassphraseDlg st key cb = case key of
    KeyEnter -> do
        pass <- readIORef (asDialogBuf st)
        writeIORef (asDialogBuf st) ""
        keep <- cb pass
        unless keep (closeDialog st)
    KeyChar c
        | c == '\t' -> pure ()
        | otherwise -> modifyIORef' (asDialogBuf st) (\s ->
            if length s >= maxDialogBufLen then s else s ++ [c])
    KeyBackspace -> modifyIORef' (asDialogBuf st) (\s -> if null s then s else init s)
    KeyCtrlU -> writeIORef (asDialogBuf st) ""
    KeyEscape -> writeIORef (asDialogBuf st) "" >> closeDialog st
    KeyMouseLeft row col -> handleLockedPassphraseClick st row col
    _ -> pure ()

handleDlgPassphraseClick :: AppState -> Layout -> Int -> Int -> Int -> String -> (String -> IO Bool) -> IO ()
handleDlgPassphraseClick st lay lineCount row col title cb = do
    n <- length <$> readIORef (asDialogBuf st)
    let lns = passphraseOverlayLines title n
        footerIx = lineCount - 1
        hit = overlayButtonHit lay lineCount row col footerIx lns
    if hit "unlock" || hit "ok"
        then handlePassphraseDlg st KeyEnter cb
        else when (hit "cancel") $ do
            writeIORef (asDialogBuf st) ""
            closeDialog st

-- | A click on the passphrase prompt of the locked screen (the prompt's
-- own geometry, 'lockOverlayBounds').
handleLockedPassphraseClick :: AppState -> Int -> Int -> IO ()
handleLockedPassphraseClick st row col = do
    lay <- readIORef (asLayout st)
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgPassphrase title cb) -> do
            n <- length <$> readIORef (asDialogBuf st)
            let lns = lockedPassphraseLines title n
                lineIx = length (lockBoxLines lay lns) - 1
            if lockButtonHit lay lns lineIx row col "unlock"
                then handlePassphraseDlg st KeyEnter cb
                else when (lockButtonHit lay lns lineIx row col "cancel") $ do
                    writeIORef (asDialogBuf st) ""
                    closeDialog st
        _ -> pure ()

-- | Handle key input for a read-only scrollable dialog.
-- Scroll keys (Up/Down/PageUp/PageDown) scroll the overlay;
-- any other key closes the dialog.
handleScrollableReadOnly :: AppState -> InputEvent -> DialogMode -> IO ()
handleScrollableReadOnly st key mode = case key of
    KeyUp       -> scrollDialog st (-1)
    KeyDown     -> scrollDialog st 1
    KeyPageUp   -> scrollDialogPage st mode True
    KeyPageDown -> scrollDialogPage st mode False
    _           -> closeDialog st

-- | Handle key input for an interactive dialog.
-- Up/Down scroll the overlay; all other keys are passed to the given action.
handleScrollableInteractive :: AppState -> InputEvent -> IO () -> IO ()
handleScrollableInteractive st key action = case key of
    KeyUp   -> scrollDialog st (-1)
    KeyDown -> scrollDialog st 1
    _       -> action

-- | Scroll an overlay up or down by one full content-height page.
scrollDialogPage :: AppState -> DialogMode -> Bool -> IO ()
scrollDialogPage st mode upward = do
    lay <- readIORef (asLayout st)
    totalLines <- dialogLineCount st mode
    let (_, _, _, h) = overlayBounds lay totalLines
        contentH = h - 2
        delta = if upward then negate contentH else contentH
    scrollDialog st delta

handleRegenKeyDlg :: AppState -> InputEvent -> IO ()
handleRegenKeyDlg st (KeyChar ' ') =
    modifyIORef' (asRegenCheckbox st) not
handleRegenKeyDlg st (KeyChar 'x') =
    modifyIORef' (asRegenCheckbox st) not
handleRegenKeyDlg st (KeyChar 'X') =
    modifyIORef' (asRegenCheckbox st) not
handleRegenKeyDlg st KeyEnter = do
    checked <- readIORef (asRegenCheckbox st)
    when checked (resetIdentityKey st)
handleRegenKeyDlg _ _ = pure ()

-- | The keys dialog: regenerate, and export or import only where the
-- profile offers them.  The two go through the dispatcher, so the profile
-- refuses them here exactly as it refuses the menu item (D03-B in the
-- strict profile: the status line says so and nothing opens).
handleKeysDlg :: AppState -> InputEvent -> IO ()
handleKeysDlg st (KeyChar 'r') = runRuntimeCommand st CmdOpenRegenKey
handleKeysDlg st (KeyChar 'R') = runRuntimeCommand st CmdOpenRegenKey
handleKeysDlg st (KeyChar 'e') = runRuntimeCommand st CmdOpenExportWarn
handleKeysDlg st (KeyChar 'E') = handleKeysDlg st (KeyChar 'e')
handleKeysDlg st (KeyChar 'x') = closeDialog st
handleKeysDlg st (KeyChar 'X') = closeDialog st
handleKeysDlg st (KeyChar 'i') = runRuntimeCommand st CmdOpenImportKey
handleKeysDlg st (KeyChar 'I') = handleKeysDlg st (KeyChar 'i')
handleKeysDlg _ _ = pure ()

handleExportWarnDlg :: AppState -> InputEvent -> IO ()
handleExportWarnDlg st (KeyChar ' ') = modifyIORef' (asRegenCheckbox st) not
handleExportWarnDlg st (KeyChar 'x') = modifyIORef' (asRegenCheckbox st) not
handleExportWarnDlg st (KeyChar 'X') = modifyIORef' (asRegenCheckbox st) not
handleExportWarnDlg st KeyEnter = do
    checked <- readIORef (asRegenCheckbox st)
    when checked (writeIORef (asDialogMode st) (Just DlgExportKeys))
handleExportWarnDlg _ _ = pure ()

-- | Handle key input for the Insert Link modal dialog.
handleInsertLinkDlg :: AppState -> InputEvent -> IO ()
handleInsertLinkDlg st KeyEscape = closeDialog st
handleInsertLinkDlg st KeyTab = do
    modifyIORef' (asLinkFocus st) (\f -> (f + 1) `mod` 4)
handleInsertLinkDlg st KeyEnter = do
    focus <- readIORef (asLinkFocus st)
    case focus of
        2 -> submitInsertLink st
        3 -> closeDialog st
        _ -> modifyIORef' (asLinkFocus st) (\f -> (f + 1) `mod` 4)
handleInsertLinkDlg st KeyBackspace = do
    focus <- readIORef (asLinkFocus st)
    case focus of
        0 -> modifyIORef' (asLinkText st) (\s -> if null s then s else init s)
        1 -> modifyIORef' (asLinkUrl st)  (\s -> if null s then s else init s)
        _ -> pure ()
handleInsertLinkDlg st (KeyChar c) = do
    focus <- readIORef (asLinkFocus st)
    case focus of
        0 -> modifyIORef' (asLinkText st) (++ [c])
        1 -> modifyIORef' (asLinkUrl st)  (++ [c])
        _ -> pure ()
handleInsertLinkDlg _ _ = pure ()

-- | Open the Insert Link modal, pre-filling the Text field from any active selection.
openInsertLinkDialog :: AppState -> String -> Int -> IO ()
openInsertLinkDialog st buf activeCursor = do
    notePrompt st
    mSel <- readIORef (asSelectionStart st)
    let selText = case mSel of
            Just selStart ->
                let lo = min selStart activeCursor
                    hi = max selStart activeCursor
                in take (hi - lo) (drop lo buf)
            Nothing -> ""
    writeIORef (asLinkText st) selText
    writeIORef (asLinkUrl st) ""
    writeIORef (asLinkFocus st) (if null selText then 0 else 1)
    writeIORef (asDialogMode st) (Just DlgInsertLink)
    writeIORef (asDialogScroll st) 0

submitInsertLink :: AppState -> IO ()
submitInsertLink st = do
    txt <- readIORef (asLinkText st)
    url <- readIORef (asLinkUrl st)
    -- Shared with the toolbar formatting actions: a current selection becomes
    -- the link text, otherwise the dialog's text field is used.
    unless (null url) (promptStillHere st (wrapSelectionMarkersLink st txt url))
    closeDialog st

-- Emoji picker dialog handling --------------------------------------------

handleEmojiPickerDlg :: AppState -> InputEvent -> IO ()
handleEmojiPickerDlg st KeyEscape = closeDialog st
handleEmojiPickerDlg st KeyTab = do
    -- Tab cycles through categories (wraps around)
    let nCats = length emojiCategories
    modifyIORef' (asEmojiCategory st) (\c -> (c + 1) `mod` nCats)
    writeIORef (asEmojiPage st) 0
handleEmojiPickerDlg st KeyLeft = stepEmojiPage st (-1)
handleEmojiPickerDlg st KeyRight = stepEmojiPage st 1
handleEmojiPickerDlg st KeyPageUp = stepEmojiPage st (-1)
handleEmojiPickerDlg st KeyPageDown = stepEmojiPage st 1
handleEmojiPickerDlg _st KeyEnter = pure ()
handleEmojiPickerDlg st KeyBackspace = do
    modifyIORef' (asEmojiSearch st) (\s -> if null s then s else init s)
    writeIORef (asEmojiPage st) 0
handleEmojiPickerDlg st (KeyChar c)
    | c `elem` selectorKeys || (c >= 'a' && c <= 'z') = do
        -- A-Z or a-z: select emoji at that position
        selectEmojiByKey st (toUpper c)
    | otherwise = do
        -- Any other printable char: append to search
        modifyIORef' (asEmojiSearch st) (++ [c])
        writeIORef (asEmojiPage st) 0
handleEmojiPickerDlg _ _ = pure ()

stepEmojiPage :: AppState -> Int -> IO ()
stepEmojiPage st delta = do
    q    <- readIORef (asEmojiSearch st)
    cat  <- readIORef (asEmojiCategory st)
    page <- readIORef (asEmojiPage st)
    let entries = if null q then emojiByCategory cat else searchEmoji q
        total = emojiPageCount entries
    writeIORef (asEmojiPage st) (max 0 (min (total - 1) (page + delta)))

selectEmojiByKey :: AppState -> Char -> IO ()
selectEmojiByKey st key = do
    q    <- readIORef (asEmojiSearch st)
    cat  <- readIORef (asEmojiCategory st)
    page <- readIORef (asEmojiPage st)
    let entries = if null q then emojiByCategory cat else searchEmoji q
        pageEntries = emojiPage page entries
        mIdx = lookup key (zip selectorKeys [0 :: Int ..])
    case mIdx of
        Nothing -> pure ()
        Just idx ->
            if idx < length pageEntries
                then do
                    let (emoji, _) = pageEntries !! idx
                    insertEmojiIntoInput st emoji
                else pure ()

insertEmojiIntoInput :: AppState -> String -> IO ()
insertEmojiIntoInput st emoji =
    promptStillHere st (whenComposer st (insertEmoji st emoji)) >> closeDialog st

insertEmoji :: AppState -> String -> IO ()
insertEmoji st emoji = do
    buf    <- readIORef (asInputBuf st)
    cursor <- readIORef (asInputCursor st)
    let (lhs, rhs) = splitAt cursor buf
        newBuf = lhs ++ emoji ++ rhs
        newCursor = cursor + length emoji
    writeIORef (asInputBuf st) newBuf
    writeIORef (asInputCursor st) newCursor
    writeIORef (asSelectionStart st) Nothing

-- | Mouse click handler for the emoji picker overlay.
handleDlgEmojiPickerClick :: AppState -> Layout -> Int -> [String] -> [String] -> Int -> Int -> IO ()
handleDlgEmojiPickerClick st lay lineCount rows _rawLines row col = do
    -- Check for Close button
    let footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx rows
    if btn "close"
        then closeDialog st
        else do
            -- Check for a click on a content line that contains an emoji cell
            case overlayContentLine lay lineCount row col of
                Just _lineIx -> pure ()  -- cell-level click not yet implemented
                Nothing -> pure ()

-- Bridge dialogs -----------------------------------------------------------

handleDlgBridgeSelectClick :: AppState -> Layout -> Int -> [String] -> Int -> Int -> IO ()
handleDlgBridgeSelectClick st lay lineCount rows row col = do
    let footerIx = lineCount - 1
        btn = overlayButtonHit lay lineCount row col footerIx rows
    case lookup True [ (btn "select", handleBridgeSelectDlg st KeyEnter)
                     , (btn "cancel", closeDialog st)
                     ] of
        Just action -> action
        Nothing -> pure ()

handleBridgeAuthDlg :: AppState -> InputEvent -> IO ()
handleBridgeAuthDlg st KeyEnter = do
    writeIORef (asDialogMode st) (Just DlgBridgeContacts)
    writeIORef (asDialogScroll st) 0
handleBridgeAuthDlg st key = handleScrollableReadOnly st key DlgBridgeAuth

handleBridgeSelectDlg :: AppState -> InputEvent -> IO ()
handleBridgeSelectDlg st KeyEnter = do
    writeIORef (asDialogMode st) (Just DlgBridgeAuth)
    writeIORef (asDialogScroll st) 0
handleBridgeSelectDlg st (KeyChar '1') = do
    writeIORef (asDialogMode st) (Just DlgBridgeAuth)
    writeIORef (asDialogScroll st) 0
handleBridgeSelectDlg _ _ = pure ()

-- | The Preferences dialog.  A key acts on the tab shown; the tab comes
-- from 'settingsTabs', so a tab the profile does not offer (Storage,
-- Plugins in the strict profile) has no key to act on, and a command
-- behind a refused capability is refused again by the dispatcher.
handleSettingsDlg :: AppState -> InputEvent -> IO ()
handleSettingsDlg st KeyLeft = shiftSettingsTab st (-1)
handleSettingsDlg st KeyRight = shiftSettingsTab st 1
handleSettingsDlg st (KeyChar '1') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 0)  -- mDNS
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "key-persistence")
        _ -> promptListenPort st
handleSettingsDlg st (KeyChar '2') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> pure ()  -- was peer exchange (removed 2026-12-18, NODE-EXCHANGE.md)
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "message-storage")
        _ -> promptDisplayName st
handleSettingsDlg st (KeyChar '3') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 1)  -- DNS
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "ratchet-persistence")
        _ -> runRuntimeCommand st CmdToggleMDNS
handleSettingsDlg st (KeyChar '4') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 2)  -- peers option
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "runtime-logging")
        _ -> pure ()  -- was the peer-exchange switch (removed 2026-12-18)
handleSettingsDlg st (KeyChar '5') = do
    tab <- currentSettingsTab st
    case tab of
        TabSimple -> runRuntimeCommand st CmdToggleRichText
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 3)  -- DHT
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "full-persistence")
        _ -> runRuntimeCommand st CmdTogglePersistentStorage
handleSettingsDlg st (KeyChar '6') = do
    tab <- currentSettingsTab st
    -- Discovery tab: the relays announced in the DHT (N1; the row was the
    -- environment source's, removed by S2).
    if tab == TabDiscovery
        then runRuntimeCommand st CmdOpenAnnouncedRelays
        else if not (pluginEnabled PluginPersistentStorage)
        then setStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else promptDbPath st
handleSettingsDlg st (KeyChar '7') = do
    tab <- currentSettingsTab st
    if tab == TabDiscovery && not buildChasteOnly
        then promptRelays st
        else if not (pluginEnabled PluginPersistentStorage)
        then setStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else promptRetention st
handleSettingsDlg st (KeyChar '8') = do
    tab <- currentSettingsTab st
    if tab == TabDiscovery && not buildChasteOnly
        then promptContactRelayPort st
        else runRuntimeCommand st CmdToggleAutoSave
handleSettingsDlg st (KeyChar '9') =
    -- Message storage: offered only where the profile offers it; the
    -- command behind the prompt is refused again by the dispatcher.
    case requireCapability CapStorageSettings of
        Left reason -> setStatus st reason
        Right () -> promptClearHistory st
handleSettingsDlg st (KeyChar 'a') =
    runRuntimeCommand st CmdToggleDebugLogging
handleSettingsDlg st (KeyChar 'A') = handleSettingsDlg st (KeyChar 'a')
handleSettingsDlg st (KeyChar 'b') = do
    if not (pluginEnabled PluginRuntimeLogging)
        then setStatus st (pluginUnavailableStatus PluginRuntimeLogging)
        else do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt "Set Log Path" $ \val ->
                unless (null val) $
                    runRuntimeCommand st (CmdSetDebugLogPath val)))
handleSettingsDlg st (KeyChar 'B') = handleSettingsDlg st (KeyChar 'b')
handleSettingsDlg st (KeyChar 'c') = runRuntimeCommand st CmdOpenPrivacy
handleSettingsDlg st (KeyChar 'C') = handleSettingsDlg st (KeyChar 'c')
handleSettingsDlg _ _ = pure ()

-- | The tab the Preferences dialog shows (the stored index in the tabs
-- the profile offers).
currentSettingsTab :: AppState -> IO SettingsTab
currentSettingsTab st = settingsTabAt <$> readIORef (asDialogTab st)

promptListenPort :: AppState -> IO ()
promptListenPort st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Set Port" $ \val ->
        case reads val of
            [(p,_)] ->
                runRuntimeCommand st (CmdSetListenPort (p :: Int))
            _ -> pure ()))

promptDisplayName :: AppState -> IO ()
promptDisplayName st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Set Display Name" $ \val ->
        unless (null val) $
            runRuntimeCommand st (CmdSetDisplayName val)))

promptDbPath :: AppState -> IO ()
promptDbPath st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Set DB Path" $ \val ->
        unless (null val) $
            runRuntimeCommand st (CmdSetDBPath val)))

promptRelays :: AppState -> IO ()
promptRelays st = readIORef (cfgRelayEntries (asConfig st)) >>= promptRelaysWith st

-- | The relays prompt with @entries@ shown: what the user confirms is
-- what 'applyRelaySetting' stores (the only way a relay is added).
promptRelaysWith :: AppState -> [RelayEntry] -> IO ()
promptRelaysWith st entries = do
    writeIORef (asDialogBuf st) (intercalate "," (map renderRelayEntry entries))
    writeIORef (asDialogMode st) (Just (DlgPrompt
        "Relays (host:port#key, comma-separated; empty for none)"
        (runRuntimeCommand st . CmdSetRelays)))

-- | The Announced relays dialog (N1): Up/Down select an entry, a or Enter
-- adds the selected one through the relays prompt (the user confirms the
-- list; nothing is added here), r lists again ('listAnnouncedRelaysAgain',
-- the button too), Esc closes.
handleAnnouncedRelaysDlg :: AppState -> InputEvent -> IO ()
handleAnnouncedRelaysDlg st KeyUp = moveAnnouncedRelaySel st (-1)
handleAnnouncedRelaysDlg st KeyDown = moveAnnouncedRelaySel st 1
handleAnnouncedRelaysDlg st KeyPageUp = scrollDialogPage st DlgAnnouncedRelays True
handleAnnouncedRelaysDlg st KeyPageDown = scrollDialogPage st DlgAnnouncedRelays False
handleAnnouncedRelaysDlg st (KeyChar 'a') = addAnnouncedRelay st
handleAnnouncedRelaysDlg st (KeyChar 'A') = handleAnnouncedRelaysDlg st (KeyChar 'a')
handleAnnouncedRelaysDlg st KeyEnter = addAnnouncedRelay st
handleAnnouncedRelaysDlg st (KeyChar 'r') = listAnnouncedRelaysAgain st
handleAnnouncedRelaysDlg st (KeyChar 'R') = handleAnnouncedRelaysDlg st (KeyChar 'r')
handleAnnouncedRelaysDlg st KeyEscape = closeDialog st
handleAnnouncedRelaysDlg _ _ = pure ()

-- | List again (the r key and the dialog's button, the same action):
-- forget the last listing first, so 'CmdOpenAnnouncedRelays' asks anew
-- (it lists only when none was made yet; a dialog that shows a listing
-- would otherwise only reset its selection).
listAnnouncedRelaysAgain :: AppState -> IO ()
listAnnouncedRelaysAgain st = do
    writeIORef (cfgAnnouncedRelays (asConfig st)) Nothing
    runRuntimeCommand st CmdOpenAnnouncedRelays

-- | Move the selection by @delta@ entries, within the listed ones, and
-- keep it on the screen.
moveAnnouncedRelaySel :: AppState -> Int -> IO ()
moveAnnouncedRelaySel st delta = do
    let cfg = asConfig st
    listed <- readIORef (cfgAnnouncedRelays cfg)
    sel <- readIORef (cfgAnnouncedRelaySel cfg)
    let n = maybe 0 (either (const 0) length) listed
    when (n > 0) $ do
        writeIORef (cfgAnnouncedRelaySel cfg) (max 0 (min (n - 1) (sel + delta)))
        showAnnouncedRelaySel st

-- | Scroll so that the selected entry is drawn (its wrapped line and,
-- where there is room, the one below, which may continue it).
showAnnouncedRelaySel :: AppState -> IO ()
showAnnouncedRelaySel st = do
    lay <- readIORef (asLayout st)
    rows <- dialogRenderedLines lay <$> announcedRelaysOverlayLines st
    let (_, _, _, h) = overlayBounds lay (length rows)
        contentH = h - 2
        maxOff = max 0 (length rows - contentH)
        follow i off = max 0 (min maxOff (max (i + 2 - contentH) (min i off)))
    case findIndex (" > " `isPrefixOf`) rows of
        Just i -> modifyIORef' (asDialogScroll st) (follow i)
        Nothing -> pure ()

-- | Add the selected announced relay: it goes into the relays prompt
-- with the configured ones, and nothing is stored until the user confirms
-- that list (the prompt's callback is 'CmdSetRelays').
addAnnouncedRelay :: AppState -> IO ()
addAnnouncedRelay st = do
    let cfg = asConfig st
    listed <- readIORef (cfgAnnouncedRelays cfg)
    sel <- readIORef (cfgAnnouncedRelaySel cfg)
    configured <- readIORef (cfgRelayEntries cfg)
    let mEntry = listed >>= either (const Nothing) (entryAt sel)
    case mEntry of
        Nothing -> setStatus st "No announced relay is selected to add"
        Just e
            | e `elem` configured -> setStatus st "That relay is already in your relays"
            | otherwise -> promptRelaysWith st (configured ++ [e])

-- | The @sel@-th listed entry, bounds checked.
entryAt :: Int -> [RelayEntry] -> Maybe RelayEntry
entryAt sel es = if sel >= 0 && sel < length es then Just (es !! sel) else Nothing

-- | A click in the Announced relays dialog: its buttons, or an entry's
-- line (selected; a second click on the selected line adds it).  The
-- dialog may be scrolled, so the clicked line is the drawn one.
handleDlgAnnouncedRelaysClick :: AppState -> Layout -> Int -> [String] -> Int -> Int -> IO ()
handleDlgAnnouncedRelaysClick st lay lineCount rows row col = do
    lns <- announcedRelaysOverlayLines st
    scroll <- readIORef (asDialogScroll st)
    let (_, _, _, h) = overlayBounds lay lineCount
        off = max 0 (min (lineCount - (h - 2)) scroll)
        clicked = (+ off) <$> overlayContentLine lay lineCount row col
        footerIx = lineCount - 1
        btn label = clicked == Just footerIx
            && overlayButtonHit lay lineCount (row + off) col footerIx lns label
    case lookup True
            [ (btn "add selected", addAnnouncedRelay st)
            , (btn "list again", listAnnouncedRelaysAgain st)
            , (btn "close", closeDialog st)
            ] of
        Just action -> action
        Nothing -> case clicked of
            Just li | li < length rows -> clickEntry (rows !! li)
            _ -> pure ()
  where
    -- An entry line is " > 2. host:port ..." or "   2. host:port ...".
    clickEntry line = case dropWhile (== ' ') line of
        ('>' : ' ' : rest) -> selectEntry rest >> addAnnouncedRelay st
        (d : '.' : ' ' : _) -> selectEntry [d]
        _ -> pure ()
    selectEntry (d : _) | d >= '1' && d <= '9' =
        writeIORef (cfgAnnouncedRelaySel (asConfig st)) (fromEnum d - fromEnum '1')
    selectEntry _ = pure ()

promptRetention :: AppState -> IO ()
promptRetention st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Retention (days, 0=forever)" $ \val ->
        case reads val of
            [(d,_)] -> do
                let days = max 0 (d :: Int)
                runRuntimeCommand st (CmdSetRetentionDays days)
            _ -> pure () ))

promptContactRelayPort :: AppState -> IO ()
promptContactRelayPort st = do
    current <- readIORef (cfgContactRelayPort (asConfig st))
    writeIORef (asDialogBuf st) (maybe "" show current)
    writeIORef (asDialogMode st) (Just (DlgPrompt "Relay for contacts: port (empty for off)" $ \val ->
        runRuntimeCommand st (CmdSetContactRelayPort val)))

-- | The confirmation prompt of "Clear history": the command runs only on
-- an explicit YES, and the dispatcher refuses it where the profile does.
promptClearHistory :: AppState -> IO ()
promptClearHistory st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Clear history? Type YES to confirm" $ \val ->
        when (val == "YES") $ runRuntimeCommand st CmdClearSelectedHistory))

shiftSettingsTab :: AppState -> Int -> IO ()
shiftSettingsTab st delta = do
    let maxIx = length settingsTabLabels - 1
    modifyIORef' (asDialogTab st) (\ix -> max 0 (min maxIx (ix + delta)))

handleBrowseDlg :: AppState -> InputEvent -> IO ()
handleBrowseDlg st key = case key of
    KeyEscape -> closeDialog st
    KeyLeft -> stepBrowsePage st (-1)
    KeyRight -> stepBrowsePage st 1
    KeyPageUp -> stepBrowsePage st (-1)
    KeyPageDown -> stepBrowsePage st 1
    KeyChar '/' -> openBrowseSearchPrompt st
    KeyChar 's' -> openBrowseSearchPrompt st
    KeyChar 'S' -> openBrowseSearchPrompt st
    KeyChar 'c' -> clearBrowseSearch st
    KeyChar 'C' -> clearBrowseSearch st
    KeyChar c
        | isDigit c -> selectBrowsePeerByDigit st c
        | otherwise -> pure ()
    _ -> pure ()

handleNewConnDlg :: AppState -> InputEvent -> IO ()
-- 1 = Private (secure notes, local only)
handleNewConnDlg st (KeyChar '1') = do
    closeDialog st
    addSecureNotes st
-- 2 = Single (connect to one peer via host:port or listen)
handleNewConnDlg st (KeyChar '2') = do
    writeIORef (asDialogBuf st) ""
    let title = "host[:port], a contact card (umbravox://card#...), or 'listen' or 'listen:PORT'"
    writeIORef (asDialogMode st) (Just (DlgPrompt title $ \val ->
        if isOldInviteLink (dropWhile (== ' ') val)
            then setStatus st oldInviteRefusal
        else if "umbravox://card#" `isPrefixOf` dropWhile (== ' ') val
            then runRuntimeCommand st (CmdConnectCard val)
        else if val == "listen" || "listen:" `isPrefixOf` val then do
            port <- case break (== ':') val of
                (_, ':':p) -> case reads p of
                    [(n, _)] -> pure (n :: Int)
                    _        -> readIORef (cfgListenPort (asConfig st))
                _          -> readIORef (cfgListenPort (asConfig st))
            runRuntimeCommand st (CmdStartListener port)
        else do
            let (h, mPort) = parseHostPort val
            runRuntimeCommand st (CmdConnectPeer h mPort)
        ))
-- 3 = Group (multiple peers)
handleNewConnDlg st (KeyChar '3') = startGroupPrompt st
handleNewConnDlg _ _ = pure ()

-- | Groups are unreachable in the strict MVP profile (S1, release R3.1):
-- the capability gate refuses before any prompt opens.
startGroupPrompt :: AppState -> IO ()
startGroupPrompt st = case requireCapability CapGroups of
    Left reason -> closeDialog st >> setStatus st reason
    Right () -> openGroupPrompt st

openGroupPrompt :: AppState -> IO ()
openGroupPrompt st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Group: host[:port] (comma-separated)" $ \val -> do
        let peers = filter (not . null) $ splitOn ',' val
        runRuntimeCommand st (CmdConnectGroup peers)
        ))

strip' :: String -> String
strip' = dropWhile (== ' ')

browsePageSize :: Int
browsePageSize = 10

stepBrowsePage :: AppState -> Int -> IO ()
stepBrowsePage st delta = do
    page <- clampedBrowsePage st
    maxPage <- browseMaxPage st
    writeIORef (asBrowsePage st) (max 0 (min maxPage (page + delta)))

openBrowseSearchPrompt :: AppState -> IO ()
openBrowseSearchPrompt st = do
    current <- readIORef (asBrowseFilter st)
    writeIORef (asDialogBuf st) current
    writeIORef (asDialogMode st) (Just (DlgPrompt "Search peers (name and/or pubkey)" $ \val -> do
        writeIORef (asBrowseFilter st) val
        writeIORef (asBrowsePage st) 0
        writeIORef (asDialogMode st) (Just DlgBrowse)))

clearBrowseSearch :: AppState -> IO ()
clearBrowseSearch st = do
    writeIORef (asBrowseFilter st) ""
    writeIORef (asBrowsePage st) 0

selectBrowsePeerByDigit :: AppState -> Char -> IO ()
selectBrowsePeerByDigit st c = do
    let idx = fromEnum c - fromEnum '0'
    peers <- filteredBrowsePeers st
    page <- clampedBrowsePage st
    case pageItemBySlot browsePageSize page idx peers of
        Just peer -> do
            runRuntimeCommand st (CmdConnectPeer (mdnsIP peer) (Just (mdnsPort peer)))
            closeDialog st
        Nothing ->
            setStatus st ("No peer on slot " ++ [c] ++ " for the current page")

clampedBrowsePage :: AppState -> IO Int
clampedBrowsePage st = do
    page <- readIORef (asBrowsePage st)
    peers <- filteredBrowsePeers st
    let page' = psPage (slicePage browsePageSize page peers)
    when (page' /= page) $
        writeIORef (asBrowsePage st) page'
    pure page'

browseMaxPage :: AppState -> IO Int
browseMaxPage st = do
    peers <- filteredBrowsePeers st
    pure (pageMaxIndex browsePageSize peers)

filteredBrowsePeers :: AppState -> IO [MDNSPeer]
filteredBrowsePeers st = do
    peers <- readIORef (cfgMDNSPeers (asConfig st))
    needles <- queryTerms <$> readIORef (asBrowseFilter st)
    pure $
        if null needles
            then peers
            else filter (peerMatches needles) peers

peerMatches :: [String] -> MDNSPeer -> Bool
peerMatches needles peer =
    all (\needle -> any (contains needle) haystacks) needles
  where
    haystacks =
        [ map toLower (maybe "" id (mdnsName peer))
        , map toLower (hexLower (mdnsPubkey peer))
        ]
    contains sub s = any (isPrefixOf sub) (tails s)

    tails [] = [[]]
    tails xs@(_:rest) = xs : tails rest

    hexLower = concatMap byteHex . BS.unpack
    byteHex b =
        let digits = "0123456789abcdef"
            hi = digits !! fromIntegral (b `div` 16)
            lo = digits !! fromIntegral (b `mod` 16)
        in [hi, lo]

queryTerms :: String -> [String]
queryTerms =
    words . map normalize
  where
    normalize c
        | c `elem` [',', ':', ';'] = ' '
        | otherwise = toLower c
