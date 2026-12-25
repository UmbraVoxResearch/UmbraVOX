-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Render
    ( render
    , clearScreen, goto, showCursor, hideCursor, withRawMode
    , getTermSize, clampSize, sizeValid, calcLayout
    , showOverlay, padR, isPfx
    , statusBarConnTag, statusBarTags, statusBarText, sizeWarningLines
    , placedLines, smallScreenLines, smallScreenNow
    , privacyTag, sessionPathLabel
    , fullFingerprintLines
    , messagesSavedFlag, lockScreenLines, menuBarFill
    , paneNow
    ) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, forM_, when)
import GHC.Clock (getMonotonicTimeNSec)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import Data.List (find, intercalate, isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import UmbraVox.Identity.Pin (Fingerprint(..))
import qualified UmbraVox.Identity.Pin as Pin
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..), identityStoreContacts)
import UmbraVox.ReviewMark (reviewNoticeLines, reviewShortMark)
import UmbraVox.Network.TransportClass (anyInfo)
import qualified Data.Map.Strict as Map
import System.IO (hFlush, stdout)
import UmbraVox.TUI.ChatWrap
import UmbraVox.TUI.Composer
    ( composerBlock, notConfirmed, notConfirmedNotice, rowWaits, unconfirmedContacts, waitingForApp
    , waitingForWhom )
import UmbraVox.TUI.Types
import UmbraVox.TUI.EmptyPane (emptyPaneLines)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.App.SessionTrust
    ( clipShownName, contactLabelNow, contactShownName, isMarkedUnverified, markUnverified, nameSessions
    , sessionShownName )
import UmbraVox.TUI.Terminal (csi, goto, clearScreen, hideCursor, showCursor,
    setFg, resetSGR, bold, padR, getTermSize, withRawMode)
import UmbraVox.TUI.Layout (clampSize, sizeValid, calcLayout)
import qualified UmbraVox.TUI.Layout as Layout
import UmbraVox.TUI.Text (displayWidth, trimToWidth)
import UmbraVox.TUI.InputBuffer
    ( WrappedInputLine(..)
    , computeInputBufferLayout, visibleInputLines, visibleInputStart, cursorScreenOffset
    , clampInputScroll, iblShowScrollbar, iblContentW, iblMaxScroll, iblWrapped )
import UmbraVox.TUI.RichText
    ( RichChar(rcChar), computeRichInputLayout, richVisibleLines, richCursorScreenOffset
    , richShowScrollbar, richContentW, richMaxScroll
    , renderRichCharsPaddedSel, renderRichCharsPadded
    )
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.Dialog (privacySettingLabel, showOverlay, renderHelpOverlay,
    renderAboutOverlay, renderKeysOverlay, renderSettingsOverlay, renderNewConnOverlay, renderVerifyOverlay,
    renderPromptOverlay, renderRegenKeyOverlay, renderDropdown,
    helpOverlayLines, aboutOverlayLines, newConnOverlayLines, keysOverlayLines,
    verifyOverlayLines, promptOverlayLines, settingsOverlayLines,
    regenKeyOverlayLines, exportWarnOverlayLines, exportKeysOverlayLines,
    privacyOverlayLines, showOverlayScrolled, showOverlayColoredScrolled, showModalOverlay,
    announcedRelaysOverlayLines,
    insertLinkOverlayLines, renderInsertLinkOverlay,
    emojiPickerOverlayLines, renderEmojiPickerOverlay,
    bridgeSelectOverlayLines, renderBridgeSelectOverlay,
    bridgeAuthOverlayLines, renderBridgeAuthOverlay,
    bridgeContactsOverlayLines, renderBridgeContactsOverlay,
    lockOverlayBounds, lockBoxLines, passphraseOverlayLines, lockedPromptLines, showBareOverlay)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (formatFingerprint, identityFingerprint)
import UmbraVox.Version (versionFull)
import qualified Data.Set as Set
import UmbraVox.Network.ProviderCatalog (TransportProviderId(ProviderUmbraClaw))
import UmbraVox.Chat.OutboundQueue (queueSize)

clampInt :: Int -> Int -> Int -> Int
clampInt lo hi x = max lo (min hi x)

data RenderGrid = RenderGrid
    { gContentTop :: Int
    , gContentBottom :: Int
    , gSepRow :: Int
    , gInputTop :: Int
    , gInputBottom :: Int
    , gBottomBorderRow :: Int
    , gStatusRow :: Int
    }

mkRenderGrid :: Layout -> RenderGrid
mkRenderGrid lay =
    let contentTop = 2
        contentBottom = contentTop + lChatH lay - 1
        sepRow = contentBottom + 1
        inputTop = sepRow + 1
        inputBottom = inputTop + Layout.inputAreaRows - 1
        bottomBorderRow = inputBottom + 1
    in RenderGrid
        { gContentTop = contentTop
        , gContentBottom = contentBottom
        , gSepRow = sepRow
        , gInputTop = inputTop
        , gInputBottom = inputBottom
        , gBottomBorderRow = bottomBorderRow
        , gStatusRow = lRows lay
        }

-- | Prefix check — used by Actions.hs for input parsing.
isPfx :: String -> String -> Bool
isPfx [] _ = True; isPfx _ [] = False
isPfx (x:xs) (y:ys) = x == y && isPfx xs ys

-- Rendering ---------------------------------------------------------------
renderSizeWarning :: Int -> Int -> [String] -> IO ()
renderSizeWarning rows cols lns = do
    csi "2J"; csi "H"
    forM_ (placedLines rows cols lns) $ \(r, c, line) -> do
        goto r c; setFg 31; bold; putStr line; resetSGR
    hFlush stdout

-- | Where the small-terminal text is drawn: row, column and line.  The
-- mouse finds its hints with the same list.
placedLines :: Int -> Int -> [String] -> [(Int, Int, String)]
placedLines rows cols lns =
    [ (r, max 1 ((cols - displayWidth line) `div` 2 + 1), line) | (r, line) <- zip [first .. rows] lns ]
  where
    first = max 1 ((rows - length lns) `div` 2)

-- | The lines shown below the minimum size: the quit question when it is
-- open (no dialog can be drawn there), else the short help (F1) or the
-- warning.  @draft@: there is typed text.
smallScreenLines :: Int -> Int -> Bool -> Bool -> Maybe DialogMode -> [String]
smallScreenLines cols rows help draft dlg
    | maybe False isQuitDialog dlg = cut ["Unsent text or a chat would be lost.", "Q quits, Esc stays."]
    | help = cut
        [ "Make the window 80x24 or larger."
        , "Chats stay open while it is small."
        , "Ctrl+L locks."
        , "Esc close, Ctrl+Q quit" ]
    | otherwise = concatMap more (sizeWarningLines cols rows (maybe False isShareScreen dlg))
  where
    cut = map (trimToWidth cols)
    more line
        | line == "Ctrl+Q quit" = cut (["Your draft is kept." | draft] ++ ["F1 help, Ctrl+Q quit"])
        | otherwise = [line]

-- | The warning below the minimum size, in lines short enough for a narrow
-- terminal and cut to it.
sizeWarningLines :: Int -> Int -> Bool -> [String]
sizeWarningLines cols rows save =
    map (trimToWidth cols) $
        [ "Terminal size " ++ show cols ++ "x" ++ show rows ++ "."
        , "At least 80x24 is needed."
        , "Please resize (max 300x100).", "Ctrl+Q quit" ]
        ++ [ "S save QR, Esc close" | save ]

-- | Row 1: tabbed menu bar with separators, edge-to-edge.
renderMenuBar :: Layout -> Maybe MenuTab -> IO ()
renderMenuBar lay mOpen = do
    let totalW = lCols lay
        tabs = [minBound..maxBound] :: [MenuTab]
        tabLabels = map menuTabLabel tabs
        tabsContentW = 1 + sum (map (\l -> length l + 1) tabLabels)
        fillW = max 0 (totalW - tabsContentW - 2)
    goto 1 1; setFg 35; putStr "\x256D"
    let (dashes, mark) = menuBarFill fillW reviewShortMark
    resetSGR; setFg 35; putStr dashes
    bold; setFg 33; putStr mark; resetSGR; setFg 35
    putStr "\x2502"
    mapM_ (\tab -> do
        let label = menuTabLabel tab
        if mOpen == Just tab then do
            resetSGR; bold; setFg 37; csi "45m"  -- white on cyan
            renderUnderlinedLabel label (menuTabUnderlineIndex tab)
            resetSGR; setFg 35
        else do
            resetSGR; setFg 35
            renderUnderlinedLabel label (menuTabUnderlineIndex tab)
        putStr "\x2502"
        ) tabs
    putStr "\x256E"; resetSGR

-- | The menu bar's line left of the tabs, @width@ columns: dashes, then
-- the review mark (L22-02) when there is one, with a space on each side.
-- The mark takes only filler, so the tabs stay where the mouse finds them;
-- at the smallest size (80 columns) the filler is 19 and the mark fits.
menuBarFill :: Int -> Maybe String -> (String, String)
menuBarFill width mMark = case mMark of
    Just m | length m + 2 <= width -> (dashes (width - length m - 2), " " ++ m ++ " ")
    _ -> (dashes width, "")
  where
    dashes n = replicate n '\x2500'

renderUnderlinedLabel :: String -> Maybe Int -> IO ()
renderUnderlinedLabel label mIx =
    mapM_ renderChar (zip [0 :: Int ..] label)
  where
    renderChar (ix, ch)
        | mIx == Just ix = do
            csi "4m"
            putChar ch
            csi "24m"
        | otherwise = putChar ch

-- | Prefix for bridge sessions in the contact list and chat header.
sessionPrefix :: SessionCrypto -> String
sessionPrefix (RatchetCrypto _) = ""
sessionPrefix (BridgeCrypto bs)
    | isUmbraClawBridge bs = "[UC] "
    | otherwise            = "[B] "

-- | The path of a live session (T04 item 5, "with the path shown"): the
-- relay it runs through, or direct.  Empty for sessions without a
-- transport (restored or bridged).  A relay circuit's transport label is
-- @relay:host:port@ ('UmbraVox.Network.LiveRelay.Client').
sessionPathLabel :: SessionInfo -> String
sessionPathLabel si = case siTransport si of
    Nothing -> ""
    Just t -> case stripPrefix "relay:" (anyInfo t) of
        Just via -> "[via relay " ++ via ++ "]"
        Nothing -> "[direct]"

-- | The separator's mark of a session whose peer is not verified.
unverifiedLabel :: SessionInfo -> String
unverifiedLabel si = if isMarkedUnverified si then "[UNVERIFIED]" else ""

-- | Short contact-list mark of a relayed session.
sessionPathMark :: SessionInfo -> String
sessionPathMark si = case siTransport si of
    Just t | "relay:" `isPrefixOf` anyInfo t -> " [R]"
    _ -> ""

-- | Longer label for bridge sessions shown in the chat separator.
sessionCryptoLabel :: SessionCrypto -> String
sessionCryptoLabel (RatchetCrypto _) = ""
sessionCryptoLabel (BridgeCrypto bs)
    | isUmbraClawBridge bs = "[UmbraClaw Encryption]"
    | otherwise            = "[External Encryption]"

-- | Check whether a BridgeState represents an UmbraClaw provider.
isUmbraClawBridge :: BridgeState -> Bool
isUmbraClawBridge bs = bsProviderId bs == ProviderUmbraClaw

-- | Render a single contact row (left pane content)
renderContactCell :: Layout -> [(SessionId, SessionInfo)] -> [SessionId] -> Int -> Pane -> Int -> Int -> IO ()
renderContactCell lay entries quiet sel focus cScroll row = do
    let lw = lLeftW lay
        chatH' = lChatH lay
        contactsH = chatH' - lIdentityH lay
        total = length entries
        idx = row + cScroll
    let showScrollbar = total > contactsH
        scrollbarChar = contactScrollbarChar contactsH total cScroll row
    if idx >= 0 && idx < length entries
        then renderContactEntry lw idx sel focus showScrollbar scrollbarChar quiet (entries !! idx)
        else do
            let fillW = lw - (if showScrollbar then 3 else 2)
            putStr (replicate fillW ' ')
            when showScrollbar $ csi "2m" >> setFg 37 >> putChar scrollbarChar >> resetSGR

-- | Scrollbar character for one visible row of the contacts list.
contactScrollbarChar :: Int -> Int -> Int -> Int -> Char
contactScrollbarChar contactsH total cScroll row =
    let trackH = max 1 contactsH
        thumbSz = max 1 (trackH * contactsH `div` max 1 total)
        maxOff = max 0 (total - contactsH)
        thumbPos = if maxOff == 0 then 0 else cScroll * (trackH - thumbSz) `div` max 1 maxOff
    in if row >= thumbPos && row < thumbPos + thumbSz then '\x2588' else '\x2502'

-- | Draw one contact list entry: status tag, selection marker, pending count and scrollbar.
renderContactEntry :: Int -> Int -> Int -> Pane -> Bool -> Char -> [SessionId] -> (SessionId, SessionInfo)
                   -> IO ()
renderContactEntry lw idx sel focus showScrollbar scrollbarChar quiet (sid, si) = do
    online <- statusTag <$> readIORef (siStatus si)
    -- Half filled: no confirmation for a text (L22-23).
    let tag = if sid `elem` quiet then " \x25D0" else online
    pending <- queueSize (siOutboundQueue si)
    let pfx = sessionPrefix (siCrypto si)
        mk = if idx == sel then " \x25B8 " else "   "
        qTag = sessionPathMark si ++ (if pending > 0 then " (" ++ show pending ++ "q)" else "")
        sbW = if showScrollbar then 1 else 0
        nameW = max 0 (lw - 2 - displayWidth mk - displayWidth tag - displayWidth qTag - sbW)
        cell = mk ++ padR nameW (pfx ++ clipShownName (nameW - length pfx) (siPeerName si)) ++ qTag ++ tag
    when (idx == sel) $ if focus == ContactPane then bold >> setFg 34 else bold
    putStr cell
    resetSGR
    when showScrollbar $ csi "2m" >> setFg 37 >> putChar scrollbarChar >> resetSGR

-- | Build the lines for the inline identity panel given an optional IdentityKey.
-- Returns exactly 'identityH - 1' content lines (the separator row is drawn separately).
-- Layout (top to bottom):
--   1. The user's own name (none when none is set)
--   2. The full identity fingerprint
--   3. In ephemeral mode: warning "⚠ Ephemeral — verify fingerprint out-of-band"
--   No blank lines between sections.
--
-- No number and no QR code (L22-25): a number made of the user's own keys
-- only was taken for a contact's safety number.
--
-- Finding (MVP-07/AT-16, 2026-12-16): the panel showed the safety number and
-- the fingerprint of each key, but never the full identity fingerprint that
-- other screens ask for, so a user could not learn the value to give a
-- contact.
-- It now comes first (rows of up to four groups), so a short panel never
-- cuts it off.  The per-key fingerprints are in the keys window only.
identityPanelLines :: Layout -> Maybe IdentityKey -> String -> Maybe String -> Pane -> Bool -> [String]
identityPanelLines lay mIk name mFull _focus isEphemeral =
    let innerW   = lLeftW lay - 2
        available = lIdentityH lay - 1
        ephemeralWarn = padR innerW "\x26A0 Ephemeral \x2014 verify fingerprint out-of-band"
        noIdLines = padR innerW "No identity yet."
                  : (if isEphemeral
                        then [ephemeralWarn] ++ replicate (max 0 (available - 2)) (replicate innerW ' ')
                        else replicate (available - 1) (replicate innerW ' '))
        finalize body =
            let bodyWithWarn =
                    if isEphemeral
                        then body ++ [ephemeralWarn]
                        else body
            -- No padding — return exact content. Freed rows go to contacts.
            in take available bodyWithWarn
    in case mIk of
        Nothing -> noIdLines
        Just _ ->
            let named = ownNameLines innerW name
            in finalize (maybe named (panelFingerprint innerW available named) mFull)

-- | "Your name: Robin", cut with a mark; nothing without a name.
ownNameLines :: Int -> String -> [String]
ownNameLines _ "" = []
ownNameLines innerW name
    | displayWidth line <= innerW = [padR innerW line]
    | otherwise = [trimToWidth (innerW - 1) line ++ "\x2026"]
  where
    line = " Your name: " ++ name

-- | The fingerprint in a panel of @rows@ rows, under the name; where it does
-- not fit whole the panel collapses to where to see it.  Never a cut value.
panelFingerprint :: Int -> Int -> [String] -> String -> [String]
panelFingerprint innerW rows named formatted
    | length whole > rows = named ++ map (padR innerW) [" Your full", " fingerprint:", " F3, My Identity"]
    | otherwise = whole
  where
    whole = named ++ fullFingerprintLines innerW formatted

-- | The full identity fingerprint ("xxxx:xxxx:..."), headed, in rows of as
-- many four-digit groups as the panel width holds (at most four).
fullFingerprintLines :: Int -> String -> [String]
fullFingerprintLines innerW formatted =
    padR innerW " Your fingerprint:"
        : map (centerText innerW . intercalate ":") (groupN perRow groups)
  where
    groups = splitOnColon formatted
    perRow = max 1 (min 4 ((innerW + 1) `div` 5))
    splitOnColon str = case break (== ':') str of
        (g, [])       -> [g]
        (g, _ : rest) -> g : splitOnColon rest

centerText :: Int -> String -> String
centerText innerW s = centerTextOffset innerW 0 s

centerTextOffset :: Int -> Int -> String -> String
centerTextOffset innerW offset s =
        let w = length s
            room = max 0 (innerW - w)
            basePad = room `div` 2
            pad = max 0 (min room (basePad + offset))
        in padR innerW (replicate pad ' ' ++ s)

groupN :: Int -> [a] -> [[a]]
groupN _ [] = []
groupN n xs
    | n <= 0 = [xs]
    | otherwise =
        let (a, b) = splitAt n xs
        in a : groupN n b

-- | Render one content row: left contact + divider + right chat
renderPaneRow :: Layout -> RenderGrid -> [(SessionId, SessionInfo)] -> [SessionId] -> PaneView
              -> Int -> Bool -> Pane -> Int -> Int -> IO ()
renderPaneRow lay grid entries quiet view sel richEnabled focus cScroll row = do
    renderPaneRowLeft lay grid entries quiet sel focus cScroll row
    renderPaneRowRight lay grid view richEnabled focus row

-- | The shown conversation as rows, at the current scroll position.
paneNow :: AppState -> Layout -> Maybe (SessionId, SessionInfo) -> IO PaneView
paneNow st lay mSel = do
    rich <- readIORef (asRichText st)
    none <- Map.null <$> readIORef (cfgSessions (asConfig st))
    empty <- if none then emptyPaneLines (asConfig st) else pure []
    (sid, hist) <- case mSel of
        -- Bare lines, newest first; no markup is read in them.
        Nothing -> pure (-1, [ HistoryEntry Nothing ByPeer "" l Nothing Nothing | l <- reverse empty ])
        Just (sid, si) -> do
            entries <- readIORef (siHistory si)
            name <- sessionShownName (asConfig st) sid
            pure (sid, maybe entries (\n -> map (fromPeer n) entries) name)
    syncPane (asPane st) (asChatScroll st) sid hist
        (PaneShape (lRightW lay) (lChatH lay) (rich && not none))
  where
    -- The peer's lines carry the name the contact has now.
    fromPeer n e
        | heAuthor e == ByPeer && not (null (heName e)) = e { heName = n }
        | otherwise = e

renderPaneRowLeft :: Layout -> RenderGrid -> [(SessionId, SessionInfo)] -> [SessionId] -> Int -> Pane
                  -> Int -> Int -> IO ()
renderPaneRowLeft lay grid entries quiet sel focus cScroll row = do
    let contentRow = gContentTop grid + row
        chatH' = lChatH lay
        contactsH = chatH' - lIdentityH lay
        innerW = lLeftW lay - 2
        -- Contacts toolbar: separator line + 1-2 button rows
        toolbarRows = 1 + length (Layout.contactsToolbarLabels innerW)  -- 1 separator + button rows
        toolbarStart = max 0 (contactsH - toolbarRows)
        isContactRow = row < toolbarStart
        isToolbarRow = row >= toolbarStart && row < contactsH
    goto contentRow 1
    -- Left border
    if (isContactRow || isToolbarRow) && focus == ContactPane
        then bold >> setFg 34 >> putStr "\x2502" >> resetSGR
        else setFg 35 >> putStr "\x2502" >> resetSGR
    -- Content: contacts, then toolbar (with separator), then blank/identity rows
    if isContactRow
        then renderContactCell lay entries quiet sel focus cScroll row
        else if isToolbarRow
        then renderContactsToolbarRow innerW (row - toolbarStart)
        else putStr (replicate innerW ' ')
    -- Right border
    if (isContactRow || isToolbarRow) && focus == ContactPane
        then bold >> setFg 34 >> putStr "\x2502" >> resetSGR
        else setFg 35 >> putStr "\x2502" >> resetSGR

renderPaneRowRight :: Layout -> RenderGrid -> PaneView -> Bool -> Pane -> Int -> IO ()
renderPaneRowRight lay grid view richEnabled focus row = do
    let contentRow = gContentTop grid + row
        chatH' = lChatH lay
        total = pvTotal view
        msgW = pvText view
        line = case drop row (pvRows view) of
            (r : _) -> r
            [] -> []
    goto contentRow (lLeftW lay + 1)
    let scrollbarChar =
            let trackH = max 1 chatH'
                thumbSz = max 1 (trackH * chatH' `div` max 1 total)
                maxOff = max 0 (total - chatH')
                offFromTop = max 0 (maxOff - pvScroll view)
                thumbPos = if maxOff == 0 then 0 else offFromTop * (trackH - thumbSz) `div` max 1 maxOff
            in if row >= thumbPos && row < thumbPos + thumbSz then '\x2588' else '\x2502'
    if richEnabled
        then renderRichCharsPadded msgW Nothing line
        else putStr (padR msgW (map rcChar line))
    when (pvBar view) $ csi "2m" >> setFg 37 >> putChar scrollbarChar >> resetSGR
    -- Right border
    if focus == ChatPane
        then bold >> setFg 34 >> putStr "\x2502" >> resetSGR
        else setFg 35 >> putStr "\x2502" >> resetSGR

-- | Render the identity panel separator and content rows, left side only.
-- Called after renderPaneRow has already drawn all content rows (the right
-- pane chat messages in those rows are preserved).
renderIdentityPanel :: Layout -> RenderGrid -> AppState -> Maybe IdentityKey -> IO ()
renderIdentityPanel lay grid st mIk = do
    mFp <- case mIk of
        Nothing -> pure Nothing
        Just ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    let mFull = fmap formatFingerprint mFp
    focus <- readIORef (asFocus st)
    isEphemeral <- readIORef (cfgEphemeral (asConfig st))
    name <- readIORef (cfgDisplayName (asConfig st))
    let lw = lLeftW lay
        chatH' = lChatH lay
        contactsH = chatH' - lIdentityH lay
        sepRow = gContentTop grid + contactsH
        innerW = lw - 2
        panelLines = identityPanelLines lay mIk name mFull focus isEphemeral
        active = focus == IdentityPane
        withPanelFrame action =
            if active
                then bold >> setFg 34 >> action >> resetSGR
                else setFg 35 >> action >> resetSGR
    -- Separator between contacts and identity panel (left side only)
    goto sepRow 1
    withPanelFrame $
        putStr $ "\x251C" ++ replicate innerW '\x2500' ++ "\x2524"
    -- Identity panel content rows (left side only)
    forM_ (zip [0..] panelLines) $ \(i, line) -> do
        let panelRow = sepRow + 1 + i
        goto panelRow 1
        withPanelFrame (putStr "\x2502")
        when active (bold >> setFg 34)
        putStr line
        resetSGR
        goto panelRow lw
        withPanelFrame (putStr "\x2502")

-- | Mid-border separator between content and input row.
-- When the selected session uses bridge crypto, the right-pane portion
-- of this separator shows an "[External Encryption]" warning label.
renderMidBorder :: Layout -> RenderGrid -> String -> IO ()
renderMidBorder lay grid label = do
    let lw = lLeftW lay; rw = lRightW lay
        borderRow = gSepRow grid
        labelW = displayWidth label
        dashW = max 0 (rw - 1 - labelW)
    goto borderRow 1; setFg 35
    putStr $ "\x2502" ++ replicate (lw - 2) ' ' ++ "\x2502"
    if null label
        then putStr $ replicate (rw - 1) '\x2500' ++ "\x2524"
        else do
            putStr $ replicate dashW '\x2500'
            setFg 33; bold; putStr label; resetSGR; setFg 35
            putStr "\x2524"
    resetSGR

-- | The separator's label: the chat's name when its peer is known (cut to
-- what the marks leave), then the marks.
midLabel :: Layout -> Maybe String -> Maybe SessionInfo -> String
midLabel lay mName selSi = title ++ marks
  where
    marks = maybe "" (\si -> unverifiedLabel si ++ sessionCryptoLabel (siCrypto si) ++ sessionPathLabel si) selSi
    title = case mName of
        Just n | room > 0 -> " " ++ clipShownName room n ++ " "
        _ -> ""
    room = lRightW lay - 4 - displayWidth marks

-- | Input row: blank left pane, input field on right.
-- Row layout within inputAreaRows (0-based):
--   0            : toolbar row  │ [ Rich* ] [ Plain ] ... │
--   1            : text-entry box top border  ╭─...─╮
--   2..(rows-2)  : text content rows
--   rows-1       : text-entry box bottom border  ╰─...─╯
renderInputRow :: Layout -> RenderGrid -> Pane -> Bool -> String -> Int -> Int -> Maybe Int -> Maybe String -> IO ()
renderInputRow lay grid focus richEnabled buf inputCursor inputScroll mSelStart mWhy = do
    let lw = lLeftW lay; rw = lRightW lay
        inputTop = gInputTop grid
        inputRows = Layout.inputAreaRows
        toolbarRow = 0
        boxTopRow = 1
        rightEntryStart = 2
        rightEntryRows = max 1 (inputRows - 3)
        bodyW = max 0 (rw - 1)
        -- R1.8.1 safety note: inputLayout and richLayout both receive the
        -- same bodyW, but may compute different contentW values because
        -- their scrollbar decisions are independent.  This is correct:
        -- contentW is only used in the plain-text branch, richW only in
        -- the rich-text branch — they are never mixed.
        inputLayout = computeInputBufferLayout bodyW rightEntryRows buf
        richLayout = computeRichInputLayout bodyW rightEntryRows buf
        inputOff = clampInputScroll inputLayout inputScroll
        richOff = min (richMaxScroll richLayout) (max 0 inputScroll)
        visibleInput = visibleInputLines inputLayout inputOff
        visibleRich = richVisibleLines richLayout richOff
        showScrollbar = iblShowScrollbar inputLayout
        showRichScrollbar = richShowScrollbar richLayout
        contentW = iblContentW inputLayout
        richW = richContentW richLayout
        totalLines = rightEntryRows + iblMaxScroll inputLayout
        richTotalLines = rightEntryRows + richMaxScroll richLayout
        mCursor = cursorScreenOffset inputLayout inputOff inputCursor
        richCursor = richCursorScreenOffset richLayout richOff inputCursor
        inputScrollbarChar = entryScrollbarGlyph rightEntryRows totalLines (iblMaxScroll inputLayout) inputOff
        richScrollbarChar = entryScrollbarGlyph rightEntryRows richTotalLines (richMaxScroll richLayout) richOff
        -- Selection range in raw buffer indices [selLo, selHi)
        (mSelLo, mSelHi) = selectionRange inputCursor mSelStart
        -- Visible wrapped lines for plain-text selection highlighting
        visibleWrappedLines =
            let start = visibleInputStart inputLayout inputOff
            in take rightEntryRows (drop start (iblWrapped inputLayout))
        entry = InputEntryState
            { ieFocus = focus
            , ieRichEnabled = richEnabled
            , ieRichW = richW
            , ieContentW = contentW
            , ieSelLo = mSelLo
            , ieSelHi = mSelHi
            , ieRichCursor = richCursor
            , ieCursor = mCursor
            , ieVisibleRich = visibleRich
            , ieVisibleInput = visibleInput
            , ieVisibleWrapped = visibleWrappedLines
            , ieShowRichScrollbar = showRichScrollbar
            , ieShowScrollbar = showScrollbar
            , ieRichScrollbar = richScrollbarChar
            , ieInputScrollbar = inputScrollbarChar
            }
    forM_ [0..inputRows-1] $ \i -> do
        let inputRow = inputTop + i
        goto inputRow 1
        -- Left pane: blank rows (toolbar is now above the identity panel)
        setFg 35; putStr "\x2502"; resetSGR
        putStr (replicate (lw - 2) ' ')
        setFg 35; putStr "\x2502"; resetSGR
        -- Right pane
        if i == toolbarRow
            then renderInputToolbarLine bodyW richEnabled
        else if i == boxTopRow
            then renderInputTopBorder rw mWhy
        else if i >= rightEntryStart && i < rightEntryStart + rightEntryRows
            then renderInputEntryLine entry (i - rightEntryStart)
        else if i == rightEntryStart + rightEntryRows
            then renderInputBottomBorder rw
            else putStr (replicate bodyW ' ')

-- | Scrollbar character for one visible line of the text-entry box.
entryScrollbarGlyph :: Int -> Int -> Int -> Int -> Int -> Char
entryScrollbarGlyph entryRows totalLines maxScroll offset lineIx =
    let trackH = max 1 entryRows
        thumbSz = max 1 (trackH * entryRows `div` max 1 totalLines)
        offFromTop = max 0 (maxScroll - offset)
        thumbPos = if maxScroll == 0 then 0
            else offFromTop * (trackH - thumbSz) `div` max 1 maxScroll
    in if lineIx >= thumbPos && lineIx < thumbPos + thumbSz then '\x2588' else '\x2502'

-- | Selection range in raw buffer indices [lo, hi); both ends are 'Nothing' when the range is empty.
selectionRange :: Int -> Maybe Int -> (Maybe Int, Maybe Int)
selectionRange inputCursor mSelStart =
    case mSelStart of
        Nothing -> (Nothing, Nothing)
        Just selStart ->
            let lo = min selStart inputCursor
                hi = max selStart inputCursor
            in if lo == hi then (Nothing, Nothing) else (Just lo, Just hi)

-- | Derived per-render state shared by the text-entry row renderers.
data InputEntryState = InputEntryState
    { ieFocus :: Pane
    , ieRichEnabled :: Bool
    , ieRichW :: Int
    , ieContentW :: Int
    , ieSelLo :: Maybe Int
    , ieSelHi :: Maybe Int
    , ieRichCursor :: Maybe (Int, Int)
    , ieCursor :: Maybe (Int, Int)
    , ieVisibleRich :: [[RichChar]]
    , ieVisibleInput :: [String]
    , ieVisibleWrapped :: [WrappedInputLine]
    , ieShowRichScrollbar :: Bool
    , ieShowScrollbar :: Bool
    , ieRichScrollbar :: Int -> Char
    , ieInputScrollbar :: Int -> Char
    }

-- | Toolbar row of the text-entry box (rich-text buttons or blank), then the right border.
renderInputToolbarLine :: Int -> Bool -> IO ()
renderInputToolbarLine bodyW richEnabled = do
    if richEnabled
        then renderEditorToolbar bodyW richEnabled
        else putStr (replicate bodyW ' ')
    setFg 35 >> putStr "\x2502" >> resetSGR

-- | Top border of the text-entry box (rounded top corners).
-- A disabled composer says why in this border ('composerBlock').
renderInputTopBorder :: Int -> Maybe String -> IO ()
renderInputTopBorder rw mWhy = do
    setFg 35
    let why = trimToWidth (rw - 2) (maybe "" (\w -> "\x2500 " ++ w ++ " ") mWhy)
    if rw >= 2
        then putStr $ "\x256D" ++ why ++ replicate (rw - 2 - displayWidth why) '\x2500' ++ "\x256E"
        else putStr (replicate rw '\x2500')
    resetSGR

-- | One text-entry content line (rich or plain), then the right border.
renderInputEntryLine :: InputEntryState -> Int -> IO ()
renderInputEntryLine entry lineIx = do
    if ieRichEnabled entry
        then renderRichEntryLine entry lineIx
        else if ieFocus entry == ChatPane
            then renderPlainEntryLineFocused entry lineIx
            else renderPlainEntryLine entry lineIx
    setFg 35 >> putStr "\x2502" >> resetSGR

-- | One rich-text content line with its optional cursor, selection highlight and scrollbar.
renderRichEntryLine :: InputEntryState -> Int -> IO ()
renderRichEntryLine entry lineIx = do
    let focus = ieFocus entry
        visibleRich = ieVisibleRich entry
        chars = if lineIx < length visibleRich then visibleRich !! lineIx else []
        cursorCol = case ieRichCursor entry of
            Just (cursorRow, cursorCol')
                | focus == ChatPane && cursorRow == lineIx -> Just cursorCol'
            _ -> Nothing
    when (focus == ChatPane) (bold >> setFg 34)
    renderRichCharsPaddedSel (ieRichW entry) cursorCol (ieSelLo entry) (ieSelHi entry) chars
    resetSGR
    when (ieShowRichScrollbar entry) $
        csi "2m" >> setFg 37 >> putChar (ieRichScrollbar entry lineIx) >> resetSGR

-- | One plain-text content line while the chat pane has focus (cursor block and selection).
renderPlainEntryLineFocused :: InputEntryState -> Int -> IO ()
renderPlainEntryLineFocused entry lineIx = do
    bold; setFg 34
    let visibleInput = ieVisibleInput entry
        line = if lineIx < length visibleInput then visibleInput !! lineIx else ""
        wline = if lineIx < length (ieVisibleWrapped entry)
            then Just (ieVisibleWrapped entry !! lineIx)
            else Nothing
        lineStart = maybe 0 wilStart wline
        plainLine cursorCol =
            renderPlainLineSel (ieContentW entry) line cursorCol lineStart (ieSelLo entry) (ieSelHi entry)
    case ieCursor entry of
        Just (cursorRow, cursorCol)
            | cursorRow == lineIx -> plainLine cursorCol
        _ -> plainLine (-1)
    resetSGR
    when (ieShowScrollbar entry) $
        csi "2m" >> setFg 37 >> putChar (ieInputScrollbar entry lineIx) >> resetSGR

-- | One plain-text content line without a cursor (chat pane unfocused).
renderPlainEntryLine :: InputEntryState -> Int -> IO ()
renderPlainEntryLine entry lineIx = do
    let visibleInput = ieVisibleInput entry
        line = if lineIx < length visibleInput then visibleInput !! lineIx else ""
    putStr (padR (ieContentW entry) line)
    when (ieShowScrollbar entry) $
        csi "2m" >> setFg 37 >> putChar (ieInputScrollbar entry lineIx) >> resetSGR

-- | Bottom border of the text-entry box with the [Send] [Clear] buttons at its right end.
renderInputBottomBorder :: Int -> IO ()
renderInputBottomBorder rw = do
    setFg 35
    let btns = " [Send] [Clear] "
        btnsW = length btns
        dashW = max 0 (rw - 2 - btnsW)
    if rw >= 2
        then putStr $ "\x2570" ++ replicate dashW '\x2500' ++ btns ++ "\x256F"
        else putStr (replicate rw '\x2500')
    resetSGR

-- | Render one row of the contacts toolbar: row 0 is a thin separator line,
-- then the button rows ('Layout.contactsToolbarLabels'), centred.
renderContactsToolbarRow :: Int -> Int -> IO ()
renderContactsToolbarRow w row
    | row == 0 = do
        -- Thin separator line (\x2500 across the pane)
        setFg 35; putStr (replicate w '\x2500'); resetSGR
    | otherwise = do
        let text = maybe "" unwords (listToMaybe (drop (row - 1) (Layout.contactsToolbarLabels w)))
            padLeft = max 0 ((w - length text) `div` 2)
        setFg 35
        putStr (padR w (replicate padLeft ' ' ++ text))
        resetSGR

-- | Render the editor toolbar content (without the trailing border character).
-- 'bodyW' is the available width for toolbar text, excluding the right border.
-- Rich/Plain toggles are in Prefs; only formatting buttons are shown here, centered.
renderEditorToolbar :: Int -> Bool -> IO ()
renderEditorToolbar bodyW _richEnabled = do
    let buttons = ["[ Bold ]", "[ Italic ]", "[ Color ]", "[ Link ]", "[ Emoji ]"]
        toolbar = unwords buttons
        toolbarW = length toolbar
        padLeft = max 0 ((bodyW - toolbarW) `div` 2)
        centered = replicate padLeft ' ' ++ toolbar
    setFg 35
    putStr (padR bodyW centered)
    resetSGR

-- | Render a plain-text input line with optional cursor block and optional
-- selection highlight.  cursorCol < 0 means no cursor.  lineStart is the
-- buffer offset of the first character in this visible line.  mSelLo/mSelHi
-- are raw buffer indices [lo, hi).
--
-- R1.8.2 safety note: zero-width characters (combining marks, diacritics)
-- produce charW == 0, so 'col' doesn't advance for them.  This is correct
-- because cursorCol is computed by cursorTextDisplayCol (InputBuffer.hs)
-- which also uses displayWidth and therefore also treats zero-width chars
-- as width 0.  Both sides stay in sync.
renderPlainLineSel :: Int -> String -> Int -> Int -> Maybe Int -> Maybe Int -> IO ()
renderPlainLineSel width line cursorCol lineStart mSelLo mSelHi = do
    finalCol <- go 0 0 line
    -- Draw cursor at end-of-text if cursor is there
    let endCol = finalCol
    when (cursorCol >= 0 && cursorCol == endCol && endCol < width) $ do
        csi "7m"; putChar '\x2588'; resetSGR; bold; setFg 34
    let padStart = endCol + (if cursorCol >= 0 && cursorCol == endCol && endCol < width then 1 else 0)
    putStr (replicate (max 0 (width - padStart)) ' ')
  where
    inSel bufIdx = case (mSelLo, mSelHi) of
        (Just lo, Just hi) -> bufIdx >= lo && bufIdx < hi
        _ -> False
    go col _ [] = pure col
    go col bufOff (ch:rest)
        | col >= width = pure col
        | otherwise = do
            let charW = displayWidth [ch]
                bufIdx = lineStart + bufOff
                isCursor = cursorCol >= 0 && col == cursorCol
                isSel = inSel bufIdx
            if isCursor || isSel
                then do csi "7m"; putChar ch; resetSGR; bold; setFg 34
                else putChar ch
            go (col + charW) (bufOff + 1) rest

-- | Bottom border, edge-to-edge
renderBottomBorder :: Layout -> RenderGrid -> IO ()
renderBottomBorder lay grid = do
    let lw = lLeftW lay; rw = lRightW lay
        botRow = gBottomBorderRow grid
    goto botRow 1; setFg 35
    putStr $ "\x2570" ++ replicate (lw - 2) '\x2500' ++ "\x2534"
          ++ replicate (rw - 1) '\x2500' ++ "\x256F"
    resetSGR

-- | Short 4-byte hex fingerprint for ephemeral session identity display.
shortFingerprint :: BS.ByteString -> String
shortFingerprint bs = concatMap hex2 (BS.unpack (BS.take 4 padded))
  where
    padded = bs <> BS.replicate (max 0 (4 - BS.length bs)) 0
    hex2 w = [hexC (w `shiftR` 4), hexC (w .&. 0x0f)]
    hexC n | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
           | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- | The status bar's session, identity, storage, discovery and text tags.
-- The identity and the messages are two dimensions (review of v0.7.0,
-- R06; the one word EPHEMERAL said neither): IDENTITY STORED ON THIS
-- DEVICE or IDENTITY NOT STORED (a development build's ephemeral
-- identity), and MESSAGES SAVED or MESSAGES NOT SAVED (the auto-save
-- setting with an open database).  Locked is its own screen
-- ('renderLockedScreen').  The privacy part is 'privacyTag'.
statusBarConnTag :: Bool -> Bool -> Bool -> String -> Int -> Int -> String
statusBarConnTag identityStored messagesSaved richEnabled privacy nSessions discCount =
    sessionCount ++ modeTag ++ " \x25C6 " ++ privacy ++ discTag ++ richTag ++ " \x25C6 " ++ versionFull
  where
    sessionCount
        | nSessions > 0 = show nSessions ++ " session" ++ (if nSessions > 1 then "s" else "")
        | otherwise = "No sessions"
    modeTag = " \x25C6 " ++ (if identityStored then "IDENTITY STORED ON THIS DEVICE" else "IDENTITY NOT STORED")
        ++ " \x25C6 " ++ (if messagesSaved then "MESSAGES SAVED" else "MESSAGES NOT SAVED")
    discTag = " \x25C6 D:" ++ show discCount
    richTag
        | richEnabled = " \x25C6 RICH"
        | otherwise   = " \x25C6 PLAIN"

-- | The privacy settings, whether the DHT and LAN announcement run now,
-- and whether a port is open for direct connections in (IN; privacy review
-- 2026-12-17, L2), always shown (owner decision 2026-12-17): e.g.
-- @REQUESTS: NONE · DHT OFF · LAN OFF · IN OFF@, or @RELAY ONLY · ...@ with
-- relay-only on (MVP-S08); prefixed with @OFFLINE@ after Go offline.
privacyTag :: ReachMode -> Bool -> Bool -> Bool -> Bool -> String
privacyTag stop dhtOn lanOn inOn offline =
    (if offline then "OFFLINE \x00B7 " else "") ++ privacySettingLabel stop
        ++ " \x00B7 DHT " ++ onOff dhtOn ++ " \x00B7 LAN " ++ onOff lanOn
        ++ " \x00B7 IN " ++ onOff inOn
  where
    onOff b = if b then "ON" else "OFF"

-- | The right part of the status bar, fullest first.  When there is no room
-- the version goes first, then RICH/PLAIN, the discovery and session
-- counts, then the long wording, the identity and the message state.  The
-- privacy tag is never dropped.
statusBarTags :: Bool -> Bool -> Bool -> String -> Int -> Int -> [String]
statusBarTags identityStored messagesSaved richEnabled privacy nSessions discCount =
    [ full
    , join [sessions, identity, messages, privacy, disc, rich]
    , join [sessions, identity, messages, privacy, disc]
    , join [sessions, identity, messages, privacy]
    , join [identity, messages, privacy]
    , join [shortIdentity, shortMessages, privacy]
    , join [shortMessages, privacy]
    , join [privacy] ]
  where
    full = statusBarConnTag identityStored messagesSaved richEnabled privacy nSessions discCount
    join = intercalate " \x25C6 "
    sessions
        | nSessions > 0 = show nSessions ++ " session" ++ (if nSessions > 1 then "s" else "")
        | otherwise = "No sessions"
    identity = if identityStored then "IDENTITY STORED ON THIS DEVICE" else "IDENTITY NOT STORED"
    messages = if messagesSaved then "MESSAGES SAVED" else "MESSAGES NOT SAVED"
    shortIdentity = if identityStored then "ID STORED" else "ID NOT STORED"
    shortMessages = if messagesSaved then "MSGS SAVED" else "MSGS NOT SAVED"
    disc = "D:" ++ show discCount
    rich = if richEnabled then "RICH" else "PLAIN"

-- | One status line of exactly @width@ columns: the fullest tags that leave
-- the message whole, else the shortest (the privacy tag, never dropped): the
-- message wins over the tags.  A cut message ends in an ellipsis, so the cut
-- shows.
statusBarText :: Int -> String -> [String] -> String
statusBarText width left tags =
    padR width (shown ++ replicate gap ' ' ++ tag ++ " ")
  where
    fits need t = need + displayWidth t + 2 <= width
    tag = fromMaybe (last tags) (find (fits (displayWidth left)) tags)
    room = max 0 (width - displayWidth tag - 2)
    shown
        | displayWidth left <= room = left
        | otherwise = trimToWidth (max 0 (room - 1)) left ++ "\x2026"
    gap = max 1 (width - displayWidth shown - displayWidth tag - 1)

-- | Status bar: absolute last row, full width, inverted colors.
renderStatusBar :: Layout -> AppState -> String -> Bool -> Int -> IO ()
renderStatusBar lay st status richEnabled nSessions = do
    let totalW = lCols lay
        grid = mkRenderGrid lay
    goto (gStatusRow grid) 1; setFg 30; csi "47m"
    isEphemeral <- readIORef (cfgEphemeral (asConfig st))
    mIdentity <- readIORef (cfgIdentity (asConfig st))
    identityStored <- isJust <$> readIORef (cfgIdentityStore (asConfig st))
    messagesSaved <- messagesSavedFlag st
    discSources <- readIORef (cfgDiscoverySources (asConfig st))
    dhtOn <- readIORef (cfgDHTEnabled (asConfig st))
    lanOn <- readIORef (cfgMDNSEnabled (asConfig st))
    stop <- currentReachMode (asConfig st)
    inOn <- maybe False (const True) <$> readIORef (cfgListenerThread (asConfig st))
    offline <- readIORef (cfgOffline (asConfig st))
    let privacy = privacyTag stop dhtOn lanOn inOn offline
        -- M17.7.1: show session fingerprint in ephemeral mode when idle
        fpTag = case (isEphemeral, mIdentity) of
            (True, Just ik) -> " [" ++ shortFingerprint (ikX25519Public ik) ++ "]"
            _               -> ""
        leftInfo = if null status then " Ready" ++ fpTag else " " ++ status
        tags = statusBarTags identityStored messagesSaved richEnabled privacy nSessions (Set.size discSources)
    putStr (statusBarText totalW leftInfo tags)
    resetSGR

-- | The locked screen (WF-09) replaces everything; otherwise the usual
-- screen.  After an unlock the screen is cleared first (the locked screen's
-- box must not stay under the redraw).
render :: AppState -> IO ()
render st = do
    locked <- readIORef (cfgLocked (asConfig st))
    if locked then renderLockedScreen st else settleRequestStatus st >> renderUnlocked st

-- | Replace a status that no longer holds (L22-21: their notice is what
-- confirms).  Any other status is left alone.
settleRequestStatus :: AppState -> IO ()
settleRequestStatus st = do
    status <- readIORef (asStatusMsg st)
    settled <- settledStatus st status
    forM_ settled (writeIORef (asStatusMsg st))
    -- A name taken that no screen showed (L22-22) is said once, after that.
    atomicModifyIORef' (cfgNameNotice (asConfig st)) (\n -> (Nothing, n))
        >>= mapM_ (writeIORef (asStatusMsg st))

settledStatus :: AppState -> String -> IO (Maybe String)
settledStatus st status
    | status == waitingForApp = settledHeld st
    | Just short <- waitingForWhom status = settledAccept (asConfig st) short
    | Just rest <- stripPrefix "Request sent #" status
    , [(sid, _)] <- reads rest = settledSent (asConfig st) sid
    | otherwise = pure Nothing

-- | What the composer said goes once the selected chat no longer waits.
settledHeld :: AppState -> IO (Maybe String)
settledHeld st = do
    row <- syncComposer st
    waits <- maybe (pure False) (rowWaits (asConfig st)) row
    pure (if waits then Nothing else Just "")

-- | The status after Accept, once that contact's app has confirmed.
settledAccept :: AppConfig -> String -> IO (Maybe String)
settledAccept cfg short = do
    rows <- storedRows cfg
    waiting <- unconfirmedContacts cfg
    let theirs = [ c | c <- rows, scState c == ContactAccepted
                 , Pin.shortFingerprint (scFingerprint c) == short ]
        -- The safety words first: a long name cannot cut them.
        word = if all scVerified theirs then "Now contacts: " else "Confirmed, not verified: "
    names <- readIORef (cfgContacts cfg)
    let who = maybe short (contactShownName names . scFingerprint) (listToMaybe theirs)
    pure $ if null theirs || any ((`elem` waiting) . scFingerprint) theirs
        then Nothing
        else Just (word ++ who)

-- | "Request sent #N ...: pending until accepted" is replaced once the
-- contact of session N has accepted.
settledSent :: AppConfig -> SessionId -> IO (Maybe String)
settledSent cfg sid = do
    peer <- Map.lookup sid <$> readIORef (cfgSessionPeers cfg)
    rows <- storedRows cfg
    let accepted = [ scFingerprint c | c <- rows, scState c == ContactAccepted
                   , Just (scFingerprint c) == fmap Fingerprint peer ]
    mapM (\fp -> (++ " accepted your request") <$> contactLabelNow cfg fp) (listToMaybe accepted)

storedRows :: AppConfig -> IO [StoredContact]
storedRows cfg = readIORef (cfgIdentityStore cfg) >>= maybe (pure []) identityStoreContacts

renderUnlocked :: AppState -> IO ()
renderUnlocked st = do
    (rawRows, rawCols) <- readIORef (asTermSize st)
    lastToken <- readIORef (asLastRenderToken st)
    dlgNow <- readIORef (asDialogMode st)
    -- After the locked screen or a full view.  Not while a full view is
    -- open: 'renderFull' draws only on change, so a clear here left the
    -- screen blank.
    case lastToken of
        Just t | "lock|" `isPrefixOf` t || ("full|" `isPrefixOf` t && not (isFull dlgNow)) -> clearScreen
        _ -> pure ()
    case dlgNow of
        Just (DlgFull view) -> renderFull st view rawRows rawCols lastToken
        _ | not (sizeValid rawRows rawCols) -> do
            -- Share My Card can still be saved (D22-02).
            lns <- smallScreenNow st rawCols rawRows
            let warnToken = "warn|" ++ show (rawRows, rawCols, lns)
            when (lastToken /= Just warnToken) $ do
                writeIORef (asLastRenderToken st) (Just warnToken)
                renderSizeWarning rawRows rawCols lns
          | otherwise -> renderMain st rawRows rawCols lastToken

isFull :: Maybe DialogMode -> Bool
isFull (Just (DlgFull _)) = True
isFull _ = False

-- | 'smallScreenLines' for what is open now.
smallScreenNow :: AppState -> Int -> Int -> IO [String]
smallScreenNow st cols rows = do
    menu <- readIORef (asMenuOpen st)
    buf <- readIORef (asInputBuf st)
    dlg <- readIORef (asDialogMode st)
    pure (smallScreenLines cols rows (menu == Just MenuHelp) (not (null buf)) dlg)

isShareScreen :: DialogMode -> Bool
isShareScreen (DlgModal m) = "share-" `isPrefixOf` mdId m
isShareScreen _ = False

-- | A full-screen view: the screen is cleared and its lines drawn.
renderFull :: AppState -> FullView -> Int -> Int -> Maybe String -> IO ()
renderFull st view rows cols lastToken = do
    let drawn = take rows (fvDraw view rows cols)
        token = "full|" ++ show (fvId view, rows, cols, quickHash (unlines drawn))
    when (lastToken /= Just token) $ do
        writeIORef (asLastRenderToken st) (Just token)
        clearScreen
        forM_ (zip [1 ..] drawn) $ \(r, line) -> goto r 1 >> putStr line
        resetSGR
        hFlush stdout

renderMain :: AppState -> Int -> Int -> Maybe String -> IO ()
renderMain st rawRows rawCols lastToken = do
        let (rows, cols) = clampSize rawRows rawCols
        showIdentity <- readIORef (asShowIdentity st)
        let lay0 = calcLayout rows cols
            lay = if showIdentity then lay0 else lay0 { lIdentityH = 0 }
            grid = mkRenderGrid lay
        writeIORef (asLayout st) lay
        -- First: the selection follows its conversation, and the draft
        -- read below is that conversation's.
        shown <- syncComposer st
        focus <- readIORef (asFocus st); selected <- readIORef (asSelected st)
        -- Unverified peers are marked for display (CONTACT-CARD.md W6).
        sessions <- markUnverified (asConfig st)
            =<< nameSessions (asConfig st) =<< readIORef (cfgSessions (asConfig st))
        buf <- readIORef (asInputBuf st)
        inputCursor <- readIORef (asInputCursor st)
        richEnabled <- readIORef (asRichText st)
        inputScroll <- readIORef (asInputScroll st)
        mSelStart <- readIORef (asSelectionStart st)
        status <- readIORef (asStatusMsg st)
        cScroll <- readIORef (asContactScroll st)
        mOpen <- readIORef (asMenuOpen st)
        menuIdx <- readIORef (asMenuIndex st)
        dlg <- readIORef (asDialogMode st)
        dlgBuf <- readIORef (asDialogBuf st)
        mIk <- readIORef (cfgIdentity (asConfig st))
        ownName <- readIORef (cfgDisplayName (asConfig st))
        regenCb <- readIORef (asRegenCheckbox st)
        inOnNow <- maybe False (const True) <$> readIORef (cfgListenerThread (asConfig st))
        offlineNow <- readIORef (cfgOffline (asConfig st))
        dlgScroll <- readIORef (asDialogScroll st)
        dialogToken <- dialogTokenLines st dlgBuf regenCb dlg
        dhtOnNow <- readIORef (cfgDHTEnabled (asConfig st))
        lanOnNow <- readIORef (cfgMDNSEnabled (asConfig st))
        stopNow <- currentReachMode (asConfig st)
        let entries = Map.toList sessions
            -- The row drawn is the conversation the draft belongs to, also
            -- when a session entered the list since 'syncComposer' read it.
            sel = maybe selected id (shown >>= \(sid, _) -> Map.lookupIndex sid sessions)
            chatH' = lChatH lay
            contactsH = max 1 (chatH' - lIdentityH lay)
            nSessions = length entries
            selMax = max 0 (nSessions - 1)
            sel' = if sel < 0 then sel else clampInt 0 selMax sel
            contactMaxOff = max 0 (nSessions - contactsH)
            cScroll' = clampInt 0 contactMaxOff cScroll
            selectedEntry = if sel' >= 0 && sel' < nSessions then Just (entries !! sel') else Nothing
            selSi = snd <$> selectedEntry
            identityToken = maybe "nokey" (\ik -> show (ikX25519Public ik, ownName)) mIk
        view <- paneNow st lay ((,) <$> (fst <$> selectedEntry) <*> selSi)
        let scroll' = pvScroll view
        when (cScroll' /= cScroll) $
            writeIORef (asContactScroll st) cScroll'
        why <- composerBlock st
        sessionTokens <- mapM sessionRenderToken entries
        monotonic <- getMonotonicTimeNSec
        quiet <- map fst <$> filterM (notConfirmed (asConfig st) monotonic) entries
        title <- maybe (pure Nothing) (sessionShownName (asConfig st) . fst) selectedEntry
        let separator = midLabel lay title selSi
            -- The line above the message box; 'why' alone disables it.
            notice = why <|> if maybe False ((`elem` quiet) . fst) selectedEntry
                then Just notConfirmedNotice else Nothing
        let leftToken =
                show (rows, cols, focus, sel', cScroll', maybe False (const True) mIk, regenCb,
                      sessionTokens, showIdentity, quiet)
            rightToken =
                show (rows, cols, sel', scroll', inputScroll, inputCursor, focus, richEnabled, buf,
                      pvGen view, pvTotal view, mSelStart, why, notice)
            chromeToken =
                show (rows, cols, mOpen, menuIdx, dlg, dlgBuf, status, dialogToken, dlgScroll,
                      privacyTag stopNow dhtOnNow lanOnNow inOnNow offlineNow, separator)
            token =
                "ok|L:" ++ show (quickHash leftToken) ++ "|R:" ++ show (quickHash rightToken)
                ++ "|C:" ++ show (quickHash chromeToken) ++ "|I:" ++ show (quickHash identityToken)
        when (lastToken /= Just token) $ do
            writeIORef (asLastRenderToken st) (Just token)
            let (oldL, oldR, oldC, oldI) = parseRenderToken lastToken
                newL = quickHash leftToken
                newR = quickHash rightToken
                newC = quickHash chromeToken
                newI = quickHash identityToken
                leftChanged = oldL /= Just newL || oldI /= Just newI
                rightChanged = oldR /= Just newR
                chromeChanged = oldC /= Just newC
            if chromeChanged then do
                goto 1 1
                renderMenuBar lay mOpen
                forM_ [0..chatH'-1] $ \row ->
                    renderPaneRow lay grid entries quiet view sel' richEnabled focus cScroll' row
                when (lIdentityH lay > 0) $
                    renderIdentityPanel lay grid st mIk
                renderMidBorder lay grid separator
                renderInputRow lay grid focus richEnabled buf inputCursor inputScroll mSelStart notice
                renderBottomBorder lay grid
                renderStatusBar lay st status richEnabled nSessions
            else do
                when leftChanged $ do
                    forM_ [0..chatH'-1] $ \row ->
                        renderPaneRowLeft lay grid entries quiet sel' focus cScroll' row
                    when (lIdentityH lay > 0) $
                        renderIdentityPanel lay grid st mIk
                when rightChanged $ do
                    forM_ [0..chatH'-1] $ \row ->
                        renderPaneRowRight lay grid view richEnabled focus row
                    renderInputRow lay grid focus richEnabled buf inputCursor inputScroll mSelStart notice
            -- Dropdown menu (rendered on top of content)
            renderOpenDropdown st lay mOpen menuIdx
            -- Overlays
            renderOpenDialog st lay dlgBuf dlgScroll regenCb dlg
            hFlush stdout

-- | Whether messages are saved to the database now: the auto-save setting
-- with an open database (the status bar's and the locked screen's wording).
messagesSavedFlag :: AppState -> IO Bool
messagesSavedFlag st = do
    auto <- readIORef (cfgAutoSaveMessages (asConfig st))
    mDb <- readIORef (cfgAnthonyDB (asConfig st))
    pure (auto && isJust mDb)

-- | The locked screen's text (WF-09): what stopped, what the lock cannot
-- promise, the two ways out.  Nothing of the conversations, the contacts
-- or the identity is on it.
lockScreenLines :: Bool -> [String]
lockScreenLines saved =
    "The identity store is locked." : reviewNoticeLines ++
    [ ""
    , "Every session, request and dial is closed; the listener,"
    , "the DHT, LAN, presence and the relays are stopped.  The"
    , "identity's keys and the session keys are cleared from"
    , "memory as far as the program can (a copy may remain in"
    , "RAM, swap or the terminal's scrollback)."
    , ""
    , "  identity stored on this device"
    , "  " ++ (if saved then "messages saved to the database" else "messages not saved")
    , ""
    , "Enter or u: unlock with the passphrase     q: quit"
    , ""
    , "[ Unlock ]  [ Quit ]"
    ]

-- | The locked screen (WF-09): a cleared screen with one box centred on
-- it, the passphrase prompt in the same place when open, and a status bar
-- that says LOCKED.  Its render token is prefixed @lock|@, so the unlocked
-- screen redraws fully after an unlock.
renderLockedScreen :: AppState -> IO ()
renderLockedScreen st = do
    (rawRows, rawCols) <- readIORef (asTermSize st)
    lastToken <- readIORef (asLastRenderToken st)
    if not (sizeValid rawRows rawCols) then do
        let warnToken = "lock|warn|" ++ show rawRows ++ "|" ++ show rawCols
        when (lastToken /= Just warnToken) $ do
            writeIORef (asLastRenderToken st) (Just warnToken)
            renderSizeWarning rawRows rawCols (sizeWarningLines rawCols rawRows False)
    else do
        let (rows, cols) = clampSize rawRows rawCols
            lay = calcLayout rows cols
        writeIORef (asLayout st) lay
        status <- readIORef (asStatusMsg st)
        saved <- messagesSavedFlag st
        dlg <- readIORef (asDialogMode st)
        dlgBuf <- readIORef (asDialogBuf st)
        let lns = lockScreenLines saved
            boxLines = lockBoxLines lay lns
            !token = "lock|" ++ show (rows, cols, status, saved, dlg, length dlgBuf)
        when (lastToken /= Just token) $ do
            writeIORef (asLastRenderToken st) (Just token)
            clearScreen
            case dlg of
                Just (DlgPassphrase title _) ->
                    let unlockLines = lockedPromptLines status title (length dlgBuf)
                    in showBareOverlay (lockOverlayBounds lay (length unlockLines)) title unlockLines
                _ -> pure ()
            when (dlg == Nothing) $
                showBareOverlay (lockOverlayBounds lay (length boxLines)) "LOCKED" lns
            renderLockedStatusBar lay status saved
            hFlush stdout

-- | The locked screen's status bar: LOCKED and the status (the result of
-- the lock or of the last passphrase) on the left, the two storage words
-- on the right.
renderLockedStatusBar :: Layout -> String -> Bool -> IO ()
renderLockedStatusBar lay status saved = do
    let totalW = lCols lay
        grid = mkRenderGrid lay
        left = if null status then " LOCKED" else " LOCKED \x00B7 " ++ status
        right = "identity stored on this device \x00B7 "
            ++ (if saved then "messages saved" else "messages not saved")
        gap = max 1 (totalW - displayWidth left - displayWidth right - 1)
    goto (gStatusRow grid) 1; setFg 30; csi "47m"
    putStr (padR totalW (left ++ replicate gap ' ' ++ right ++ " "))
    resetSGR

-- | Overlay lines of the open dialog, used to build the chrome change token.
dialogTokenLines :: AppState -> String -> Bool -> Maybe DialogMode -> IO [String]
dialogTokenLines st dlgBuf regenCb dlg =
    case dlg of
        Just DlgHelp -> pure helpOverlayLines
        Just DlgAbout -> pure aboutOverlayLines
        Just DlgSettings -> settingsOverlayLines st
        Just DlgVerify -> verifyOverlayLines st
        Just (DlgModal m) -> pure (modalLines m)
        Just DlgNewConn -> pure newConnOverlayLines
        Just DlgKeys -> keysOverlayLines st
        Just DlgRegenKey -> regenKeyOverlayLines regenCb
        Just DlgExportWarn -> pure (exportWarnOverlayLines regenCb)
        Just DlgExportKeys -> exportKeysOverlayLines st
        Just DlgPrivacy -> privacyOverlayLines st
        Just DlgAnnouncedRelays -> announcedRelaysOverlayLines st
        Just DlgInsertLink -> do
            txt   <- readIORef (asLinkText st)
            url   <- readIORef (asLinkUrl st)
            lf    <- readIORef (asLinkFocus st)
            pure (insertLinkOverlayLines txt url lf)
        Just DlgEmojiPicker -> do
            q    <- readIORef (asEmojiSearch st)
            cat  <- readIORef (asEmojiCategory st)
            page <- readIORef (asEmojiPage st)
            pure (emojiPickerOverlayLines q cat page)
        Just DlgBridgeSelect -> pure bridgeSelectOverlayLines
        Just DlgBridgeAuth -> pure bridgeAuthOverlayLines
        Just DlgBridgeContacts -> pure bridgeContactsOverlayLines
        Just (DlgPrompt title _) -> pure (promptOverlayLines title dlgBuf)
        Just (DlgGuide _ lns) -> pure lns
        Just (DlgPassphrase title _) -> pure (passphraseOverlayLines title (length dlgBuf))
        Just (DlgFull _) -> pure []  -- drawn by 'renderFull', never here
        Nothing -> pure []

-- | Draw the open dropdown menu on top of the frame.
renderOpenDropdown :: AppState -> Layout -> Maybe MenuTab -> Int -> IO ()
renderOpenDropdown st lay mOpen menuIdx =
    case mOpen of
        Just tab -> do
            waiting <- Map.size <$> readIORef (cfgRequests (asConfig st))
            renderDropdown lay tab menuIdx waiting
        Nothing  -> pure ()

-- | Draw the open dialog overlay on top of the frame.
renderOpenDialog :: AppState -> Layout -> String -> Int -> Bool -> Maybe DialogMode -> IO ()
renderOpenDialog st lay dlgBuf dlgScroll regenCb dlg =
    case dlg of
        Just DlgHelp     -> renderHelpOverlay lay dlgScroll
        Just DlgAbout    -> renderAboutOverlay lay dlgScroll
        Just DlgKeys     -> renderKeysOverlay lay st dlgScroll
        Just DlgSettings -> renderSettingsOverlay lay st dlgScroll
        Just DlgNewConn  -> renderNewConnOverlay lay dlgScroll
        Just DlgVerify   -> renderVerifyOverlay lay st dlgScroll
        -- Red for the identity warning only.
        Just (DlgModal m)
            | "identity-" `isPrefixOf` mdId m -> showModalOverlay lay (mdTitle m) (modalLines m) dlgScroll 31
            | otherwise -> showModalOverlay lay (mdTitle m) (modalLines m) dlgScroll 35
        Just DlgRegenKey -> renderRegenKeyOverlay lay st dlgScroll
        Just DlgExportWarn ->
            showOverlayColoredScrolled lay "Export Warning" (exportWarnOverlayLines regenCb) dlgScroll 31
        Just DlgExportKeys -> do
            lns <- exportKeysOverlayLines st
            showOverlayScrolled lay "Export Identity Keys" lns dlgScroll
        Just DlgPrivacy -> do
            lns <- privacyOverlayLines st
            showOverlayScrolled lay "Privacy (F5)" lns dlgScroll
        Just DlgAnnouncedRelays -> do
            lns <- announcedRelaysOverlayLines st
            showOverlayScrolled lay "Announced relays" lns dlgScroll
        Just DlgInsertLink   -> renderInsertLinkOverlay lay st dlgScroll
        Just DlgEmojiPicker  -> renderEmojiPickerOverlay lay st dlgScroll
        Just DlgBridgeSelect   -> renderBridgeSelectOverlay lay dlgScroll
        Just DlgBridgeAuth     -> renderBridgeAuthOverlay lay dlgScroll
        Just DlgBridgeContacts -> renderBridgeContactsOverlay lay dlgScroll
        Just (DlgPrompt title _) ->
            renderPromptOverlay lay title dlgBuf dlgScroll
        Just (DlgGuide title lns) -> showOverlayScrolled lay title lns dlgScroll
        Just (DlgPassphrase title _) ->
            showOverlayScrolled lay title (passphraseOverlayLines title (length dlgBuf)) dlgScroll
        Just (DlgFull _) -> pure ()
        Nothing -> pure ()

sessionRenderToken :: (SessionId, SessionInfo) -> IO String
sessionRenderToken (sid, si) = do
    tag <- statusTag <$> readIORef (siStatus si)
    hist <- readIORef (siHistory si)
    pending <- queueSize (siOutboundQueue si)
    let msgCount = length hist
        newest = case hist of
            (m:_) -> historyEntryLine m
            [] -> ""
        cryptoTag = sessionPrefix (siCrypto si)
    pure (show sid ++ "|" ++ cryptoTag ++ siPeerName si ++ "|" ++ tag ++ "|"
        ++ show msgCount ++ "|" ++ newest ++ "|q" ++ show pending)

quickHash :: String -> Int
quickHash = foldl (\acc ch -> (acc * 33 + fromEnum ch) `mod` 2147483647) 5381

parseRenderToken :: Maybe String -> (Maybe Int, Maybe Int, Maybe Int, Maybe Int)
parseRenderToken Nothing = (Nothing, Nothing, Nothing, Nothing)
parseRenderToken (Just tok) =
    let parts = splitBy '|' tok
    in (findPref "L:" parts, findPref "R:" parts, findPref "C:" parts, findPref "I:" parts)

findPref :: String -> [String] -> Maybe Int
findPref _ [] = Nothing
findPref pfx (x:xs) = case stripPrefix pfx x of
    Just v -> readMaybeInt v
    Nothing -> findPref pfx xs

readMaybeInt :: String -> Maybe Int
readMaybeInt s = case reads s of
    [(x, "")] -> Just x
    _ -> Nothing

splitBy :: Char -> String -> [String]
splitBy _ [] = [""]
splitBy delim xs =
    let (a, b) = break (== delim) xs
    in case b of
        [] -> [a]
        (_:rest) -> a : splitBy delim rest
