-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Dialog
    ( overlayBounds
    , overlayCloseBounds
    , overlayButtonAt
    , overlayButtonAtLine
    , overlayContentLine, wrapWidth
    , lockOverlayBounds
    , lockBoxLines
    , lockButtonAtLine
    , showBareOverlay
    , passphraseOverlayLines, lockedPassphraseLines
    , overlayScrollbarBounds
    , wrapOverlayLines
    , SettingsTab(..)
    , settingsTabs
    , settingsTabAt
    , settingsTabLabels
    , showOverlay
    , showWarningOverlay
    , showOverlayScrolled, showOverlayColoredScrolled
    , DialogView(..), dialogView, viewLineAt, viewRowAt, viewButtonAt, viewFooterAt
    , helpOverlayLines, aboutOverlayLines, newConnOverlayLines
    , renderHelpOverlay, renderAboutOverlay, renderNewConnOverlay, renderVerifyOverlay
    , renderSettingsOverlay, renderKeysOverlay, renderBrowseOverlay
    , keysOverlayLines, verifyOverlayLines, promptOverlayLines
    , settingsOverlayLines, browseOverlayLines
    , regenKeyOverlayLines, renderRegenKeyOverlay
    , exportWarnOverlayLines, exportKeysOverlayLines
    , privacyOverlayLines, privacySettingLabel
    , announcedRelaysOverlayLines
    , renderPromptOverlay
    , renderDropdown
    , insertLinkOverlayLines
    , renderInsertLinkOverlay
    , emojiPickerOverlayLines
    , renderEmojiPickerOverlay
    , pluginsTabLines
    , bridgeSelectOverlayLines
    , renderBridgeSelectOverlay
    , bridgeAuthOverlayLines
    , renderBridgeAuthOverlay
    , bridgeContactsOverlayLines
    , renderBridgeContactsOverlay
    , discoverySourceLabel
    , peerSourceTag
    ) where

import Control.Monad (forM_, when)
import Data.IORef (readIORef)
import Data.Char (toLower, toUpper, isSpace)
import Data.List (dropWhileEnd, intercalate, isSuffixOf)
import Numeric (showHex)
import System.IO (hFlush, stdout)
import UmbraVox.App.Capabilities (Capability(..), capabilityAllowed)
import UmbraVox.ReviewMark (reviewNoticeLines)
import UmbraVox.BuildProfile
    ( BuildPluginId, PackagedPluginRuntime
    , bpId, bpName, buildChasteOnly, buildProfileName, disabledPlugins
    , enabledPlugins, pluginLoadStatusLabel
    , pluginName, pmStatusTag, pprLoadStatus, pprManifest, pprPlugin
    , releaseProfileName
    )
import UmbraVox.Plugin.Registry (pluginEnabled, resolveEnable)
import UmbraVox.Plugin.Types (PluginRegistry)
import UmbraVox.Network.ProviderCatalog
    ( CachedTransportProvider, ProviderClass(..), ctpInherits, ctpLoadStatus
    , ctpManifest, ctpProvider, pmfEndpointTag, pmfStatusTag
    , providerEndpointSchema, providerIdLabel, providerLoadStatusLabel
    , renderProviderEndpoint, tpClass, tpName
    )
import UmbraVox.Network.ProviderRuntime (activeRuntimeProvider)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.App.Findable (findableState, findableText)
import UmbraVox.Network.DHT.Service (DHTService(..))
import UmbraVox.Network.DHT.Stem (publicationHold, publishHoldText)
import UmbraVox.Network.Discovery (DiscoveryManager(..), DiscoverySource(..))
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.PeerManager (PeerInfo(..), PeerSource(..), getActivePeers)
import qualified Data.Set as Set
import qualified UmbraVox.Version
import UmbraVox.TUI.Types
import Data.Maybe (listToMaybe)
import UmbraVox.App.Connectivity (internetState, localState, netStateText, routeText)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.App.Nearby (nearbyRemaining, timeLeft)
import UmbraVox.TUI.Terminal (goto, setFg, resetSGR, bold, padR, csi)
import UmbraVox.TUI.Layout (dropdownCol)
import UmbraVox.TUI.Constants (maxOverlayW)
import UmbraVox.TUI.PaginatedList (slicePage, psItems, psPage, psTotalPages)
import UmbraVox.TUI.Text (displayWidth, trimToWidth, splitAtWidth)
import UmbraVox.Protocol.QRCode (generateSafetyNumber, renderSafetyNumber,
                                    renderFingerprint, generateQRCode, renderQRCode)
import UmbraVox.TUI.IdentityPayload (encodeIdentityHex, encodeIdentityNumeric)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.TUI.EmojiPicker
    ( emojiCategories, emojiByCategory, searchEmoji
    , emojiPage, emojiPageCount, selectorKeys
    )
import UmbraVox.Network.MDNS (MDNSPeer(..))
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import UmbraVox.Protocol.Encoding (renderHostPort)
import qualified UmbraVox.Chat.Contacts as Contacts
import UmbraVox.Chat.Contacts (contactFingerprint, contactState)
import UmbraVox.Identity.Store (ContactState(..))
import UmbraVox.Identity.Card (cardMaxEndpoints)
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint)

-- Overlays ----------------------------------------------------------------
-- | The box of a dialog: centred on the whole screen, so that at 80
-- columns it is 78 wide (A10: nothing is clipped).
overlayBounds :: Layout -> Int -> (Int, Int, Int, Int)
overlayBounds lay lineCount =
    let pageR0 = 2                 -- below menu bar
        pageH = max 1 (lRows lay - 2)  -- above status bar
        w = max 1 (min (max 1 (lCols lay - 2)) maxOverlayW)
        h = max 1 (min (pageH - 2) (lineCount + 4))
        r0 = pageR0 + max 0 ((pageH - h) `div` 2)
        c0 = 1 + max 0 ((lCols lay - w) `div` 2)
    in (r0, c0, w, h)

overlayCloseBounds :: Layout -> Int -> (Int, Int, Int)
overlayCloseBounds lay lineCount =
    let (r0, c0, w, _) = overlayBounds lay lineCount
        innerW = w - 2
        closeText = "[X]"
        startCol = c0 + 1 + max 0 (innerW - displayWidth closeText)
    in (r0, startCol, startCol + displayWidth closeText - 1)

-- | Return the terminal column and full track row range for a scrollable overlay.
-- Returns (col, trackTop, trackBot) where the track spans trackTop..trackBot.
-- Returns Nothing when the content fits on screen (no scrollbar needed).
overlayScrollbarBounds :: Layout -> Int -> Int -> Maybe (Int, Int, Int)
overlayScrollbarBounds lay totalLines _scrollOff =
    let (r0, c0, w, h) = overlayBounds lay totalLines
        contentH = h - 2
        sbCol    = c0 + w - 2   -- inside right content column
        trackTop = r0 + 1
        trackBot = r0 + h - 2
    in if totalLines <= contentH
        then Nothing
        else Just (sbCol, trackTop, trackBot)

-- | A dialog as it is drawn: its box, its wrapped lines (each with the
-- index of the line it was wrapped from) and the first line shown.  The
-- drawing and the hit testing both use this, so a click hits what is there.
data DialogView = DialogView
    { dvBox :: (Int, Int, Int, Int)
    , dvRows :: [(Int, String)]
    , dvOffset :: Int
    , dvLast :: Int  -- ^ index of the last unwrapped line (the buttons)
    }

viewOf :: (Int -> (Int, Int, Int, Int)) -> Int -> [String] -> Int -> DialogView
viewOf boundsFor width lns scroll =
    DialogView box wrapped (max 0 (min (length wrapped - (h - 2)) scroll)) (length lns - 1)
  where
    wrapped = [ (i, l) | (i, raw) <- zip [0 ..] lns, l <- wrapOverlayLine width raw ]
    box@(_, _, _, h) = boundsFor (length wrapped)

dialogView :: Layout -> [String] -> Int -> DialogView
dialogView lay = viewOf (overlayBounds lay) (wrapWidth lay)

-- | The wrapped line drawn at a screen position, if any.
viewLineAt :: DialogView -> Int -> Int -> Maybe Int
viewLineAt v row col
    | row > r0 && row < r0 + h - 1, col > c0 && col < c0 + w - 1, ix < length (dvRows v) = Just ix
    | otherwise = Nothing
  where
    (r0, c0, w, h) = dvBox v
    ix = row - r0 - 1 + dvOffset v

-- | The unwrapped line a click hit: its index and the wrapped part hit.
viewRowAt :: DialogView -> Int -> Int -> Maybe (Int, String)
viewRowAt v row col = (dvRows v !!) <$> viewLineAt v row col

-- | The button drawn at a screen position: its wrapped line and label.
viewButtonAt :: DialogView -> Int -> Int -> Maybe (Int, String)
viewButtonAt v row col = do
    ix <- viewLineAt v row col
    label <- buttonInLine (dvBox v) (snd (dvRows v !! ix)) col
    pure (ix, label)

-- | 'viewButtonAt' among the buttons of the dialog's last line, lower case:
-- body text may hold somebody else's words and does not act.
viewFooterAt :: DialogView -> Int -> Int -> Maybe String
viewFooterAt v row col = case viewButtonAt v row col of
    Just (ix, label) | fst (dvRows v !! ix) == dvLast v -> Just (map toLower label)
    _ -> Nothing

buttonInLine :: (Int, Int, Int, Int) -> String -> Int -> Maybe String
buttonInLine (_, c0, _, _) line col =
    case [ label | (label, from, to) <- lineButtons line, rel >= from, rel <= to ] of
        (label : _) -> Just label
        [] -> Nothing
  where
    rel = col - (c0 + 2)

overlayButtonAt :: Layout -> [String] -> Int -> Int -> Maybe String
overlayButtonAt lay lns row col = snd <$> viewButtonAt (dialogView lay lns 0) row col

-- | The button on wrapped line @lineIx@ of an unscrolled dialog.
overlayButtonAtLine :: Layout -> [String] -> Int -> Int -> Int -> Maybe String
overlayButtonAtLine lay lns lineIx row col = lineButtonAt (dialogView lay lns 0) lineIx row col

lineButtonAt :: DialogView -> Int -> Int -> Int -> Maybe String
lineButtonAt v lineIx row col
    | lineIx < 0 || lineIx >= length (dvRows v) || row /= r0 + 1 + lineIx = Nothing
    | otherwise = buttonInLine (dvBox v) (snd (dvRows v !! lineIx)) col
  where
    (r0, _, _, _) = dvBox v

-- | The box of the locked screen and of its passphrase prompt (WF-09).
lockOverlayBounds :: Layout -> Int -> (Int, Int, Int, Int)
lockOverlayBounds = overlayBounds

-- | The text width of the locked screen's box ('lockOverlayBounds').
lockTextWidth :: Layout -> Int
lockTextWidth = wrapWidth

-- | The locked screen's lines wrapped to its box ('showBareOverlay' draws
-- these; 'lockButtonAtLine' finds their buttons).  The line count for the
-- bounds is the length of this list.
lockBoxLines :: Layout -> [String] -> [String]
lockBoxLines lay = wrapOverlayLines (lockTextWidth lay)

-- | 'overlayButtonAtLine' for the locked screen's box ('lockOverlayBounds').
lockButtonAtLine :: Layout -> [String] -> Int -> Int -> Int -> Maybe String
lockButtonAtLine = overlayButtonAtLine

-- | The width text is wrapped to: the box without its borders, the scroll
-- marker column and the scrollbar.
wrapWidth :: Layout -> Int
wrapWidth lay =
    let (_, _, w, _) = overlayBounds lay 0
    in max 1 (w - 4)

overlayContentLine :: Layout -> Int -> Int -> Int -> Maybe Int
overlayContentLine lay lineCount row col =
    let (r0, c0, w, h) = overlayBounds lay lineCount
        insideRows = row > r0 && row < r0 + h - 1
        insideCols = col > c0 && col < c0 + w - 1
    in if insideRows && insideCols
        then Just (row - r0 - 1)
        else Nothing

lineButtons :: String -> [(String, Int, Int)]
lineButtons = go 0
  where
    go _ [] = []
    go col ('[':rest) =
        let (labelPart, suffix) = break (== ']') rest
            buttonText = "[" ++ labelPart ++ "]"
            buttonWidth = displayWidth buttonText
            label = trim labelPart
        in case suffix of
            ']':after ->
                (label, col, col + buttonWidth - 1) : go (col + buttonWidth) after
            _ ->
                go (col + 1) rest
    go col (ch:rest) = go (col + displayWidth [ch]) rest

    trim = dropWhile (== ' ') . dropWhileEnd (== ' ')

tabRowLine :: [String] -> Int -> String
tabRowLine labels activeIx =
    "Tabs: " ++ unwords (zipWith renderTab [0 :: Int ..] labels)
  where
    renderTab ix label
        | ix == activeIx = "*[" ++ label ++ "]*"
        | otherwise = "[" ++ label ++ "]"

-- | A tab of the Preferences dialog.
data SettingsTab
    = TabSimple
    | TabDiscovery
    | TabStorage
    | TabSecurity
    | TabAdvanced
    | TabPlugins
    deriving stock (Eq, Ord, Show, Enum, Bounded)

settingsTabLabel :: SettingsTab -> String
settingsTabLabel TabSimple = "Simple"
settingsTabLabel TabDiscovery = "Discovery"
settingsTabLabel TabStorage = "Storage"
settingsTabLabel TabSecurity = "Security"
settingsTabLabel TabAdvanced = "Advanced"
settingsTabLabel TabPlugins = "Plugins"

-- | The tabs the active profile offers.  The Storage tab needs the storage
-- settings and the Plugins tab the plugin settings
-- ('UmbraVox.App.Capabilities'): in the strict profile neither is offered,
-- so the Preferences dialog shows no storage or plugin item (review of
-- v0.7.0, R07; REV-03).  The chaste flavour keeps its three tabs.
settingsTabs :: [SettingsTab]
settingsTabs
    | buildChasteOnly = [TabSimple, TabSecurity, TabAdvanced]
    | otherwise =
        [TabSimple, TabDiscovery]
        ++ [TabStorage | capabilityAllowed CapStorageSettings]
        ++ [TabSecurity, TabAdvanced]
        ++ [TabPlugins | capabilityAllowed CapPluginSettings]

settingsTabLabels :: [String]
settingsTabLabels = map settingsTabLabel settingsTabs

-- | The tab at a stored index; an index past the end is the last tab.
settingsTabAt :: Int -> SettingsTab
settingsTabAt ix = settingsTabs !! min (max 0 ix) (length settingsTabs - 1)

showOverlay :: Layout -> String -> [String] -> IO ()
showOverlay lay title lns = showOverlayScrolled lay title lns 0

-- | Show a warning-styled overlay (red borders).
showWarningOverlay :: Layout -> String -> [String] -> IO ()
showWarningOverlay lay title lns = showOverlayColoredScrolled lay title lns 0 31

-- | Render a modal overlay dialog box with optional vertical scrolling.
-- 'scrollOff' is the number of content lines to skip from the top.
-- Scroll indicators (\x25b2/\x25bc) appear in the left border margin when
-- more content exists above or below the visible window.
-- A "Lines N-M of T" label is shown in the bottom border when the content
-- does not fit on screen.
-- When content exceeds the visible area a scrollbar track (│) and thumb (█)
-- are drawn on the rightmost content column inside the right border.
showOverlayScrolled :: Layout -> String -> [String] -> Int -> IO ()
showOverlayScrolled lay title lns scrollOff = showOverlayColoredScrolled lay title lns scrollOff 35

showOverlayColoredScrolled :: Layout -> String -> [String] -> Int -> Int -> IO ()
showOverlayColoredScrolled lay title lns scrollOff color = do
    let view = dialogView lay lns scrollOff
        wrapped = map snd (dvRows view)
        totalLines = length wrapped
        (r0, c0, w, h) = dvBox view
        innerW = w - 2
        contentH = h - 2  -- rows available for content (inside top/bottom borders)
        off = dvOffset view
        maxOff   = max 0 (totalLines - contentH)
        -- Slice the visible window
        visible  = take contentH (drop off wrapped ++ repeat "")
        -- Scroll indicator state
        canScrollUp   = off > 0
        canScrollDown = off + contentH < totalLines
        needsScrollbar = totalLines > contentH
        -- Scrollbar geometry
        trackH   = contentH
        thumbSz  = max 1 (trackH * contentH `div` max 1 totalLines)
        thumbPos = if maxOff == 0 then 0
                   else off * (trackH - thumbSz) `div` max 1 maxOff
        -- Text area is narrowed by 1 when the scrollbar is shown
        textW = if needsScrollbar then innerW - 2 else innerW - 1
        -- Top border: ┌─ Title ──────────[X]┐
        closeText = "[X]"
        titleSeg  = "\x2500 " ++ trimToWidth (max 0 (innerW - 7)) title ++ " "
        fillLen   = max 0 (innerW - displayWidth titleSeg - displayWidth closeText)
        top = "\x250C" ++ titleSeg
              ++ replicate fillLen '\x2500'
              ++ closeText ++ "\x2510"
        -- Bottom border: show position label when content exceeds dialog height
        bot = if totalLines > contentH
                then let posLabel = " Lines " ++ show (off + 1) ++ "-"
                                    ++ show (min totalLines (off + contentH))
                                    ++ " of " ++ show totalLines ++ " "
                         botFill  = max 0 (innerW - displayWidth posLabel)
                     in "\x2514" ++ replicate botFill '\x2500' ++ posLabel ++ "\x2518"
                else "\x2514" ++ replicate innerW '\x2500' ++ "\x2518"
        -- Content rows: indicator + text + scrollbar placeholder + right border
        mkRow i l =
            let indicator
                    | i == 0 && canScrollUp              = "\x25b2"  -- ▲
                    | i == contentH - 1 && canScrollDown = "\x25bc"  -- ▼
                    | otherwise                          = " "
                -- scrollbar column placeholder (overdrawn after the loop)
                sbPlaceholder = if needsScrollbar then " " else ""
            in "\x2502" ++ indicator ++ padR textW (trimToWidth textW l) ++ sbPlaceholder ++ "\x2502"
        ovRows = zipWith mkRow [0 :: Int ..] visible
    forM_ (zip [0..] (top : ovRows ++ [bot])) $ \(i,line) ->
        goto (r0+i) c0 >> setFg color >> bold >> putStr line >> resetSGR
    -- Overdraw the scrollbar column with distinct colours.
    when needsScrollbar $
        forM_ [0..contentH-1] $ \i -> do
            goto (r0 + 1 + i) (c0 + w - 2)
            if i >= thumbPos && i < thumbPos + thumbSz
                then setFg 37 >> bold >> putStr "\x2588" >> resetSGR  -- bright white thumb █
                else csi "2m" >> setFg 37 >> putStr "\x2502" >> resetSGR  -- dim track │
    hFlush stdout

-- | A box at @bounds@ without the [X] of a dialog (WF-09: the locked
-- screen has nothing to close; its ways out are Unlock and Quit).  The
-- lines are wrapped to the box as 'lockBoxLines' does, and the rows have
-- the overlay's geometry, so 'lockButtonAtLine' finds the buttons.
showBareOverlay :: (Int, Int, Int, Int) -> String -> [String] -> IO ()
showBareOverlay (r0, c0, w, h) title lns = do
    let innerW = w - 2
        textW = innerW - 1
        wrapped = wrapOverlayLines (max 1 (w - 3)) lns
        titleSeg = "\x2500 " ++ trimToWidth (max 0 (innerW - 4)) title ++ " "
        top = "\x250C" ++ titleSeg ++ replicate (max 0 (innerW - displayWidth titleSeg)) '\x2500' ++ "\x2510"
        bot = "\x2514" ++ replicate innerW '\x2500' ++ "\x2518"
        content = take (h - 2) (map (\l -> "\x2502 " ++ padR textW (trimToWidth textW l) ++ "\x2502")
                              (wrapped ++ repeat ""))
    forM_ (zip [0 :: Int ..] (top : content ++ [bot])) $ \(i, line) ->
        goto (r0 + i) c0 >> setFg 31 >> bold >> putStr line >> resetSGR
    hFlush stdout

wrapOverlayLines :: Int -> [String] -> [String]
wrapOverlayLines width = concatMap (wrapOverlayLine width)

wrapOverlayLine :: Int -> String -> [String]
wrapOverlayLine width line
    | width <= 0 = [""]
    | displayWidth line <= width = [line]
    | otherwise =
        let lead = takeWhile isSpace line
            indent = if displayWidth lead * 2 > width then "" else lead
            body = dropWhile isSpace line
            bodyW = max 1 (width - displayWidth indent)
        in map (indent ++) (if '[' `elem` body then packAtoms bodyW (atoms body) else wrapBody bodyW body)

-- | The words of a line, a bracketed label counting as one word, so that a
-- button is never broken across two lines.
atoms :: String -> [String]
atoms = join . words
  where
    join [] = []
    join (w : ws)
        | open w, (inside, end : rest) <- break (elem ']') ws = unwords (w : inside ++ [end]) : join rest
        | otherwise = w : join ws
    open w = '[' `elem` w && ']' `notElem` w

-- | Lines of at most @width@ columns from words, two spaces between buttons.
packAtoms :: Int -> [String] -> [String]
packAtoms width = go ""
  where
    go acc [] = [ acc | not (null acc) ]
    go "" (a : as)
        | displayWidth a <= width = go a as
        | otherwise = let (now, later) = splitAtWidth width a in now : go "" (later : as)
    go acc (a : as)
        | displayWidth joined <= width = go joined as
        | otherwise = acc : go "" (a : as)
      where
        joined = acc ++ (if "]" `isSuffixOf` acc || "]*" `isSuffixOf` acc then "  " else " ") ++ a

wrapBody :: Int -> String -> [String]
wrapBody _ [] = [""]
wrapBody width s = case breakLine width s of
    (chunk, "") -> [chunk]
    (chunk, rest) ->
        let rest' = dropWhile isSpace rest
        in chunk : wrapBody width rest'

breakLine :: Int -> String -> (String, String)
breakLine width s = go 0 [] Nothing s
  where
    go _ acc _ [] = (reverse acc, [])
    go curW acc lastSpace (ch:rest)
        | ch == ' ' =
            let nextW = curW + 1
            in if nextW > width
                then splitAtLastSpace acc lastSpace (ch:rest)
                else go nextW (ch:acc) (Just (length acc)) rest
        | otherwise =
            let chW = displayWidth [ch]
                nextW = curW + chW
            in if nextW > width
                then splitAtLastSpace acc lastSpace (ch:rest)
                else go nextW (ch:acc) lastSpace rest

    splitAtLastSpace acc Nothing rest =
        let (a, b) = splitAtWidth width (reverse acc ++ rest)
        in (a, b)
    splitAtLastSpace acc (Just spaceIx) rest =
        let full = reverse acc ++ rest
            (a, b) = splitAt spaceIx full
        in (trimRight a, dropWhile isSpace b)

    trimRight = dropWhileEnd isSpace

-- | The Help text lists only what the active profile offers (review of
-- v0.7.0, R07; REV-03 "Help accurate"): the group shortcut and the
-- identity export appear only where 'capabilityAllowed' offers them.
helpOverlayLines :: [String]
helpOverlayLines =
    map (" " ++) reviewNoticeLines ++
    [ " Navigation"
    , "   Tab              Switch focus: Contacts pane / Chat pane"
    , "   Up / Down        Move selection or scroll messages"
    , "   PgUp / PgDn      Scroll chat history one screen at a time"
    , "   Enter            Send message (Chat pane) / open session (Contacts pane)"
    , "   Backspace        Delete last character in input"
    , "   Esc              Close dialog, dismiss menu, or clear input"
    , ""
    , " Menu bar  (F-keys or underlined letter)"
    , "   F1 / H           Help overlay (this screen)"
    , "   F2 / P           Preferences  (settings, toggle rich text)"
    , "   F3 / I           " ++ identityMenuHelp
    , "   F4               Contacts menu  (add, requests, verify, remove)"
    , "   Q                Quit UmbraVOX"
    , ""
    , " Lock"
    , "   Ctrl+L / F3 > Lock / Privacy panel x"
    , "                    Stop the network, close every session and clear the"
    , "                    keys until the passphrase is entered again"
    , "   Left / Right     Navigate open menu items"
    , ""
    , " Keyboard shortcuts"
    , "   Ctrl+N           Start a new connection"
    ]
    ++ ["   Ctrl+G           Open group chat" | capabilityAllowed CapGroups]
    ++
    [ "   Ctrl+Q           Quit immediately"
    , ""
    , "[ Close ]" ]
  where
    identityMenuHelp
        | capabilityAllowed CapIdentityExport = "Identity menu  (my card, regen key, export, lock)"
        | otherwise = "Identity menu  (my card, my identity, regen key, lock)"

renderHelpOverlay :: Layout -> Int -> IO ()
renderHelpOverlay lay scrollOff = showOverlayScrolled lay "Help" helpOverlayLines scrollOff

-- | The About text claims only what the active profile offers (UX
-- contract, REV-D1: "claims limited to the strict profile"), and names the
-- release profile and the build flavour in those words.
aboutOverlayLines :: [String]
aboutOverlayLines =
    [ " UmbraVOX  \x2014  Post-Quantum Encrypted Messaging"
    , " " ++ UmbraVox.Version.versionFull
    , " Release profile: " ++ releaseProfileName
        ++ " (build flavour " ++ buildProfileName ++ ")"
    ] ++ map (" " ++) reviewNoticeLines ++
    [ ""
    , " Copyright (c) 2026 Cyanitol and the UmbraVOX contributors"
    , ""
    ] ++ featureLines ++
    [ ""
    ] ++ apacheLicenseLines ++
    [ ""
    , "[ Close ]" ]
  where
    featureLines
        | capabilityAllowed CapBridge =
            [ " Research-oriented encrypted messaging MVP featuring:"
            , "   \x2022  Signal Double Ratchet + ML-KEM-768 post-quantum key encapsulation"
            , "   \x2022  X3DH key agreement with Ed25519 / X25519 identity keys"
            , "   \x2022  Pluggable transport providers (direct, overlay, bridge)"
            , "   \x2022  Optional ephemeral-only mode  \x2014  no on-disk persistence"
            ]
        | otherwise =
            [ " Strict MVP profile featuring:"
            , "   \x2022  Signal Double Ratchet + ML-KEM-768 post-quantum key encapsulation"
            , "   \x2022  X3DH key agreement with Ed25519 / X25519 identity keys"
            , "   \x2022  Encrypted identity store and contacts on this device"
            , "   \x2022  Live one-to-one text; messages are not saved"
            , "   \x2022  LAN and DHT discovery (opt-in) and relay fallback"
            ]

-- | Full Apache 2.0 license text for display in the About overlay.
apacheLicenseLines :: [String]
apacheLicenseLines =
    [ "                          Apache License"
    , "                    Version 2.0, January 2004"
    , "                 http://www.apache.org/licenses/"
    , ""
    , "TERMS AND CONDITIONS FOR USE, REPRODUCTION, AND DISTRIBUTION"
    , ""
    , "1. Definitions."
    , ""
    , "   \"License\" shall mean the terms and conditions for use, reproduction,"
    , "   and distribution as defined by Sections 1 through 9 of this document."
    , ""
    , "   \"Licensor\" shall mean the copyright owner or entity authorized by"
    , "   the copyright owner that is granting the License."
    , ""
    , "   \"Legal Entity\" shall mean the union of the acting entity and all"
    , "   other entities that control, are controlled by, or are under common"
    , "   control with that entity. For the purposes of this definition,"
    , "   \"control\" means (i) the power, direct or indirect, to cause the"
    , "   direction or management of such entity, whether by contract or"
    , "   otherwise, or (ii) ownership of fifty percent (50%) or more of the"
    , "   outstanding shares, or (iii) beneficial ownership of such entity."
    , ""
    , "   \"You\" (or \"Your\") shall mean an individual or Legal Entity"
    , "   exercising permissions granted by this License."
    , ""
    , "   \"Source\" form shall mean the preferred form for making modifications,"
    , "   including but not limited to software source code, documentation"
    , "   source, and configuration files."
    , ""
    , "   \"Object\" form shall mean any form resulting from mechanical"
    , "   transformation or translation of a Source form, including but"
    , "   not limited to compiled object code, generated documentation,"
    , "   and conversions to other media types."
    , ""
    , "   \"Work\" shall mean the work of authorship, whether in Source or"
    , "   Object form, made available under the License, as indicated by a"
    , "   copyright notice that is included in or attached to the work."
    , ""
    , "   \"Derivative Works\" shall mean any work, whether in Source or Object"
    , "   form, that is based on (or derived from) the Work and for which the"
    , "   editorial revisions, annotations, elaborations, or other modifications"
    , "   represent, as a whole, an original work of authorship. For the purposes"
    , "   of this License, Derivative Works shall not include works that remain"
    , "   separable from, or merely link (or bind by name) to the interfaces of,"
    , "   the Work and Derivative Works thereof."
    , ""
    , "   \"Contribution\" shall mean any work of authorship, including the"
    , "   original version of the Work and any modifications or additions to that"
    , "   Work or Derivative Works thereof, that is intentionally submitted to"
    , "   Licensor for inclusion in the Work by the copyright owner or by an"
    , "   individual or Legal Entity authorized to submit on behalf of the"
    , "   copyright owner."
    , ""
    , "   \"Contributor\" shall mean Licensor and any individual or Legal Entity"
    , "   on behalf of whom a Contribution has been received by the Licensor and"
    , "   subsequently incorporated within the Work."
    , ""
    , "2. Grant of Copyright License. Subject to the terms and conditions of"
    , "   this License, each Contributor hereby grants to You a perpetual,"
    , "   worldwide, non-exclusive, no-charge, royalty-free, irrevocable"
    , "   copyright license to reproduce, prepare Derivative Works of,"
    , "   publicly display, publicly perform, sublicense, and distribute the"
    , "   Work and such Derivative Works in Source or Object form."
    , ""
    , "3. Grant of Patent License. Subject to the terms and conditions of"
    , "   this License, each Contributor hereby grants to You a perpetual,"
    , "   worldwide, non-exclusive, no-charge, royalty-free, irrevocable"
    , "   (except as stated in this section) patent license to make, have made,"
    , "   use, offer to sell, sell, import, and otherwise transfer the Work,"
    , "   where such license applies only to those patent claims licensable"
    , "   by such Contributor that are necessarily infringed by their"
    , "   Contribution(s) alone or by combination of their Contribution(s)"
    , "   with the Work to which such Contribution(s) was submitted. If You"
    , "   institute patent litigation against any entity (including a cross-claim"
    , "   or counterclaim in a lawsuit) alleging that the Work or a Contribution"
    , "   incorporated within the Work constitutes direct or contributory patent"
    , "   infringement, then any patent licenses granted to You under this"
    , "   License for that Work shall terminate as of the date such litigation"
    , "   is filed."
    , ""
    , "4. Redistribution. You may reproduce and distribute copies of the Work"
    , "   or Derivative Works thereof in any medium, with or without"
    , "   modifications, and in Source or Object form, provided that You meet"
    , "   the following conditions:"
    , ""
    , "   (a) You must give any other recipients of the Work or Derivative Works"
    , "       a copy of this License; and"
    , ""
    , "   (b) You must cause any modified files to carry prominent notices"
    , "       stating that You changed the files; and"
    , ""
    , "   (c) You must retain, in the Source form of any Derivative Works that"
    , "       You distribute, all copyright, patent, trademark, and attribution"
    , "       notices from the Source form of the Work, excluding those notices"
    , "       that do not pertain to any part of the Derivative Works; and"
    , ""
    , "   (d) If the Work includes a \"NOTICE\" text file as part of its"
    , "       distribution, then any Derivative Works that You distribute must"
    , "       include a readable copy of the attribution notices contained within"
    , "       such NOTICE file, excluding those notices that do not pertain to"
    , "       any part of the Derivative Works, in at least one of the following"
    , "       places: within a NOTICE text file distributed as part of the"
    , "       Derivative Works; within the Source form or documentation, if"
    , "       provided along with the Derivative Works; or, within a display"
    , "       generated by the Derivative Works, if and wherever such third-party"
    , "       notices normally appear. The contents of the NOTICE file are for"
    , "       informational purposes only and do not modify the License. You may"
    , "       add Your own attribution notices within Derivative Works that You"
    , "       distribute, alongside or as an addendum to the NOTICE text from"
    , "       the Work, provided that such additional attribution notices cannot"
    , "       be construed as modifying the License."
    , ""
    , "   You may add Your own copyright statement to Your modifications and may"
    , "   provide additional or different license terms and conditions for use,"
    , "   reproduction, or distribution of Your modifications, or for any such"
    , "   Derivative Works as a whole, provided Your use, reproduction, and"
    , "   distribution of the Work otherwise complies with the conditions stated"
    , "   in this License."
    , ""
    , "5. Submission of Contributions. Unless You explicitly state otherwise,"
    , "   any Contribution intentionally submitted for inclusion in the Work by"
    , "   You to the Licensor shall be under the terms and conditions of this"
    , "   License, without any additional terms or conditions. Notwithstanding"
    , "   the above, nothing herein shall supersede or modify the terms of any"
    , "   separate license agreement you may have executed with Licensor"
    , "   regarding such Contributions."
    , ""
    , "6. Trademarks. This License does not grant permission to use the trade"
    , "   names, trademarks, service marks, or product names of the Licensor,"
    , "   except as required for reasonable and customary use in describing the"
    , "   origin of the Work and reproducing the content of the NOTICE file."
    , ""
    , "7. Disclaimer of Warranty. Unless required by applicable law or agreed"
    , "   to in writing, Licensor provides the Work (and each Contributor"
    , "   provides its Contributions) on an \"AS IS\" BASIS, WITHOUT WARRANTIES"
    , "   OR CONDITIONS OF ANY KIND, either express or implied, including,"
    , "   without limitation, any warranties or conditions of TITLE,"
    , "   NON-INFRINGEMENT, MERCHANTABILITY, or FITNESS FOR A PARTICULAR"
    , "   PURPOSE. You are solely responsible for determining the"
    , "   appropriateness of using or redistributing the Work and assume any"
    , "   risks associated with Your exercise of permissions under this License."
    , ""
    , "8. Limitation of Liability. In no event and under no legal theory,"
    , "   whether in tort (including negligence), contract, or otherwise,"
    , "   unless required by applicable law (such as deliberate and grossly"
    , "   negligent acts) or agreed to in writing, shall any Contributor be"
    , "   liable to You for damages, including any direct, indirect, special,"
    , "   incidental, or consequential damages of any character arising as a"
    , "   result of this License or out of the use or inability to use the"
    , "   Work (including but not limited to damages for loss of goodwill,"
    , "   work stoppage, computer failure or malfunction, or any and all other"
    , "   commercial damages or losses), even if such Contributor has been"
    , "   advised of the possibility of such damages."
    , ""
    , "9. Accepting Warranty or Additional Liability. While redistributing the"
    , "   Work or Derivative Works thereof, You may choose to offer, and charge"
    , "   a fee for, acceptance of support, warranty, indemnity, or other"
    , "   liability obligations and/or rights consistent with this License."
    , "   However, in accepting such obligations, You may act only on Your own"
    , "   behalf and on Your sole responsibility, not on behalf of any other"
    , "   Contributor, and only if You agree to indemnify, defend, and hold each"
    , "   Contributor harmless for any liability incurred by, or claims asserted"
    , "   against, such Contributor by reason of your accepting any such"
    , "   warranty or additional liability."
    , ""
    , "END OF TERMS AND CONDITIONS"
    ]

renderAboutOverlay :: Layout -> Int -> IO ()
renderAboutOverlay lay scrollOff = showOverlayScrolled lay "About UmbraVOX" aboutOverlayLines scrollOff

-- | The group choice is offered only where the profile allows groups
-- (excluded from the strict MVP profile until release R3.1, S1).
newConnOverlayLines :: [String]
newConnOverlayLines =
    [ " Choose a conversation type:"
    , ""
    , "   1. Private   \x2014  local notes (no peer), not saved: gone when you quit"
    , "   2. Single    \x2014  end-to-end encrypted session with one remote peer"
    ] ++
    (if groupsOffered
        then [ "   3. Group     \x2014  multi-party encrypted conversation (Sender Keys)"
             , ""
             , "[ Private ]  [ Single ]  [ Group ]  [ Cancel ]" ]
        else [ ""
             , "[ Private ]  [ Single ]  [ Cancel ]" ])
  where
    groupsOffered = capabilityAllowed CapGroups

renderNewConnOverlay :: Layout -> Int -> IO ()
renderNewConnOverlay lay scrollOff = showOverlayScrolled lay "New Conversation" newConnOverlayLines scrollOff

verifyOverlayLines :: AppState -> IO [String]
verifyOverlayLines st = do
    row <- syncComposer st
    mIk <- readIORef (cfgIdentity (asConfig st))
    case row of
      Just (sid, si) ->
        case mIk of
            Nothing -> pure
                ["No identity generated yet.", "", "Press K to generate keys first.", "", "[ Close ]" ]
            Just ik -> case siCrypto si of
                BridgeCrypto _bs -> pure
                    ["Peer: " ++ siPeerName si, ""
                    , "Safety number unavailable: bridge session."
                    , "", "[ Close ]" ]
                RatchetCrypto _ -> verifyPinnedLines (asConfig st) ik sid (siPeerName si)
      Nothing -> pure ["No contact selected", ""
              , "Select an accepted contact's conversation on the left"
              , "(New Conversation opens one), then Verify.", "", "[ Close ]" ]

-- | The safety number of a session with a pinned contact.
--
-- Finding (A7 review, 2026-12-22): the number was made from our X25519
--   identity key and the session's current ratchet key.
-- Vulnerability: the two sides never saw the same number and it changed as
--   the ratchet stepped, so comparing it verified nothing.
-- Fix: it is made from the two long-term identities (the fingerprint of
--   each side's Ed25519 and X25519 keys, the peer's the pinned contact's);
--   'generateSafetyNumber' orders its arguments, so both sides agree.
--   Without a pinned identity there is no number.
-- Verified: identity-warning testSafetyNumberAgrees.
verifyPinnedLines :: AppConfig -> IdentityKey -> SessionId -> String -> IO [String]
verifyPinnedLines cfg ik sid peer = do
    peers <- readIORef (cfgSessionPeers cfg)
    contacts <- readIORef (cfgContacts cfg)
    ours <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    let pinned = Map.lookup sid peers >>= \b ->
            contactFingerprint <$> Contacts.lookupContact (Fingerprint b) contacts
    let waiting = maybe False ((== ContactPending) . contactState)
            (pinned >>= \fp -> Contacts.lookupContact fp contacts)
    pure $ case (ours, pinned) of
        _ | waiting ->
            ["Peer: " ++ peer, ""
            , "No safety number: this contact has not accepted you yet."
            , "", "[ Close ]" ]
        (Just (Fingerprint a), Just (Fingerprint b)) ->
            let safetyNum = generateSafetyNumber a b
            in ["Peer: " ++ peer, "", "Safety Number:"] ++ renderSafetyNumber safetyNum ++
               ["", "QR Code:"] ++ map ("  " ++) (renderQRCode (generateQRCode safetyNum)) ++
               ["", "Compare via a separate channel."
               , "To mark it verified: F4, Manage Contacts.", "", "[ Close ]" ]
        _ ->
            ["Peer: " ++ peer, ""
            , "Safety number unavailable: this session is not pinned to a contact."
            , "", "[ Close ]" ]

renderVerifyOverlay :: Layout -> AppState -> Int -> IO ()
renderVerifyOverlay lay st scrollOff = do
    lns <- verifyOverlayLines st
    showOverlayScrolled lay "Verify Keys" lns scrollOff

renderSettingsOverlay :: Layout -> AppState -> Int -> IO ()
renderSettingsOverlay lay st scrollOff = do
    lns <- settingsOverlayLines st
    showOverlayScrolled lay "Preferences" lns scrollOff

settingsOverlayLines :: AppState -> IO [String]
settingsOverlayLines st = do
    tabIx     <- readIORef (asDialogTab st)
    port      <- readIORef (cfgListenPort (asConfig st))
    name      <- readIORef (cfgDisplayName (asConfig st))
    mdns      <- readIORef (cfgMDNSEnabled (asConfig st))
    debugLog  <- readIORef (cfgDebugLogging (asConfig st))
    debugPath <- readIORef (cfgDebugLogPath (asConfig st))
    dbEnabled <- readIORef (cfgDBEnabled (asConfig st))
    mDb       <- readIORef (cfgAnthonyDB (asConfig st))
    richText  <- readIORef (asRichText st)
    pluginReg <- readIORef (cfgPluginRegistry (asConfig st))
    let tf True = "ON"; tf False = "OFF"
        ephemeral = case mDb of { Nothing -> True; Just _ -> False }
    storageLines <- settingsStorageLines st tf dbEnabled ephemeral
    reachMode <- currentReachMode (asConfig st)
    packagedPluginRuntimeCatalog <- readIORef (cfgPackagedPluginRuntimeCatalog (asConfig st))
    transportProviderRuntimeCatalog <- readIORef (cfgTransportProviderRuntimeCatalog (asConfig st))
    let modeLabel = privacySettingLabel reachMode
        tabLine = tabRowLine settingsTabLabels tabIx
        ctx = SettingsCtx port name mdns debugLog debugPath modeLabel storageLines
                packagedPluginRuntimeCatalog transportProviderRuntimeCatalog richText
                pluginReg (asConfig st)
        tab = settingsTabAt tabIx
    tabBody <-
        if buildChasteOnly
            then pure (settingsChasteTab ctx tab)
            else settingsFullTab ctx tab
    pure $
        [ tabLine
        , ""
        ] ++ tabBody ++
        [ ""
        , " Press Left/Right to switch tabs"
        , " Press 0-9/a/b/c to change, Esc to close"
        , "[ Close ]" ]

data SettingsCtx = SettingsCtx
    { sctxPort :: Int
    , sctxName :: String
    , sctxMdns :: Bool
    , sctxDebugLog :: Bool
    , sctxDebugPath :: String
    , sctxModeLabel :: String
    , sctxStorageLines :: [String]
    , sctxPackagedPlugins :: [PackagedPluginRuntime]
    , sctxTransportProviders :: [CachedTransportProvider]
    , sctxRichText :: Bool
    , sctxPluginRegistry :: PluginRegistry
    , sctxAppConfig :: AppConfig
    }

settingsStorageLines :: AppState -> (Bool -> String) -> Bool -> Bool -> IO [String]
settingsStorageLines st tf dbEnabled ephemeral =
    if ephemeral
        then pure
            [ " Storage"
            , "   5. Persistent DB: [" ++ tf dbEnabled ++ "]"
            , "   [EPHEMERAL MODE - no persistence]"
            , "   Messages exist only in memory."
            , "   9. Clear history..." ]
        else do
            dbPath'   <- readIORef (cfgDBPath (asConfig st))
            retention <- readIORef (cfgRetentionDays (asConfig st))
            autoSave  <- readIORef (cfgAutoSaveMessages (asConfig st))
            let retLabel = if retention == 0 then "forever"
                           else show retention ++ " days"
            pure [ " Storage"
                 , "   5. Persistent DB: [" ++ tf dbEnabled ++ "]"
                 , "   6. DB path:       " ++ dbPath'
                 , "   7. Retention:     " ++ retLabel
                 , "   8. Auto-save msgs: [" ++ tf autoSave ++ "]"
                 , "   9. Clear history..." ]

settingsChasteTab :: SettingsCtx -> SettingsTab -> [String]
settingsChasteTab ctx tab =
    let tf True = "ON"; tf False = "OFF"
    in case tab of
        TabSimple ->
            [ " Simple"
            , "   1. Listen port:    " ++ show (sctxPort ctx)
            , "   2. Display name:   " ++ sctxName ctx
            , "   5. Rich text:     [" ++ tf (sctxRichText ctx) ++ "]"
            , ""
            , " Discovery, storage, export/import, and logs"
            , " are compile-time disabled in this build."
            ]
        TabSecurity ->
            [ " Security"
            , "   Build profile:     CHASTE"
            , "   Privacy:          [" ++ sctxModeLabel ctx ++ "]"
            , ""
            , " Persistent storage is compile-time locked OFF."
            , " Mode changes are compile-time locked OFF."
            ]
        _ ->
            [ " Advanced"
            , "   Disabled built-ins:"
            ]
            ++ map renderDisabledPlugin disabledPluginIds
            ++ [ ""
               , " This build keeps all chats and identity state"
               , " in memory only."
               ]

settingsFullTab :: SettingsCtx -> SettingsTab -> IO [String]
settingsFullTab ctx tab =
    let tf True = "ON"; tf False = "OFF"
    in case tab of
        TabSimple ->
            pure
                [ " Simple"
                , "   1. Listen port:    " ++ show (sctxPort ctx)
                , "   2. Display name:   " ++ sctxName ctx
                , "   3. Find Nearby:   [" ++ tf (sctxMdns ctx) ++ "]"
                , "   5. Rich text:     [" ++ tf (sctxRichText ctx) ++ "]"
                , "   c. Privacy:       [" ++ sctxModeLabel ctx ++ "]"
                ]
        TabDiscovery -> settingsDiscoveryTab ctx
        TabStorage ->
            pure ([ " Storage" ] ++ drop 1 (sctxStorageLines ctx))
        TabSecurity ->
            pure
                [ " Security"
                , "   c. Privacy panel:  [" ++ sctxModeLabel ctx ++ "]   (also F5)"
                , "   Requests: none (default) or card; relay-only: off (default) or on"
                , ""
                , "   Requests card: contacts, plus requests from holders of your contact card (k);"
                , "             a request waits until you answer it; nothing is accepted for you"
                , "   Relay-only: contacts through relays only (needs a relay); your relay"
                , "             sees your address, contacts do not; no LAN, no DHT, no direct connection"
                , ""
                , " Turning requests off closes sessions that are not with a contact."
                , " DHT and LAN (Discovery tab, Privacy panel) stay off until you turn"
                , " them on; relay-only turns both off and refuses them."
                ]
        TabPlugins -> pure (pluginsTabLines (sctxPluginRegistry ctx))
        TabAdvanced -> settingsAdvancedTab ctx

-- | The Discovery tab: the sources the profile offers (the DNS SRV source
-- is refused in the strict profile, as by the configuration gate) and the
-- relays.
settingsDiscoveryTab :: SettingsCtx -> IO [String]
settingsDiscoveryTab ctx = do
    let tf True = "ON"; tf False = "OFF"
    discSources <- readIORef (cfgDiscoverySources (sctxAppConfig ctx))
    relays <- readIORef (cfgRelayEntries (sctxAppConfig ctx))
    relayOnly <- readIORef (cfgRelayOnly (sctxAppConfig ctx))
    relayPort <- readIORef (cfgContactRelayPort (sctxAppConfig ctx))
    let srcOn src = Set.member src discSources
        offered = [DiscMDNS] ++ [DiscDNS | capabilityAllowed CapDNSDiscovery]
            ++ [DiscConfigFile, DiscDHT]
        active = length (filter srcOn offered)
    pure $
        [ " Discovery Sources"
        , "   1. Find Nearby:   [" ++ tf (sctxMdns ctx) ++ "]"
        ]
        ++ ["   3. DNS SRV:       [" ++ tf (srcOn DiscDNS) ++ "]"
            | capabilityAllowed CapDNSDiscovery]
        ++
        [ "   4. Peers option:  [" ++ tf (srcOn DiscConfigFile) ++ "]"
        , "   5. DHT:           [" ++ tf (srcOn DiscDHT) ++ "]"
        , "   6. Announced relays: list the relays announced in the DHT (N1)"
        , ""
        , " Active: " ++ show active ++ " of " ++ show (length offered) ++ " sources"
        , ""
        , " Reaching contacts (" ++ sctxModeLabel ctx ++ ", Security tab)"
        , if relayOnly
            then "      relays only; your relay sees your address"
            else "      direct first, then relays"
        , "   7. Relays:        " ++ show (length relays) ++ " configured"
        , "   8. Relay for contacts: ["
            ++ maybe "OFF" (\p -> "ON, port " ++ show p) relayPort ++ "]"
        , ""
        , " Peer discovery and relays apply immediately."
        ]

-- | The Advanced tab: the runtime log (off by default; allowed in every
-- profile), the release profile in its own words, and, only where plugin
-- settings are offered, the compiled and packaged plugins and the
-- transport providers.
settingsAdvancedTab :: SettingsCtx -> IO [String]
settingsAdvancedTab ctx = do
    let tf True = "ON"; tf False = "OFF"
        headLines =
            [ " Advanced"
            , "   a. Debug logging:  [" ++ tf (sctxDebugLog ctx) ++ "]"
            , "   b. Log path:       " ++ sctxDebugPath ctx
            , ""
            , "   Release profile:  " ++ releaseProfileName
                ++ " (build flavour " ++ buildProfileName ++ ")"
            ]
    if not (capabilityAllowed CapPluginSettings)
        then pure headLines
        else do
            let packagedPluginLines = summarizePackagedPlugins (sctxPackagedPlugins ctx)
                providerLines = summarizeTransportProviders (sctxTransportProviders ctx)
            pure $
                headLines
                ++ [ ""
                   , "   Compiled built-ins:"
                   ]
                ++ summarizeBuiltInPlugins enabledPluginIds
                ++ [ ""
                   , "   Packaged feature slots:"
                   ]
                ++ packagedPluginLines
                ++ [ ""
                   , "   Transport providers:"
                   ]
                ++ providerLines
                ++ [ ""
                   , " Diagnostic controls stay off by default."
                   ]

enabledPluginIds :: [BuildPluginId]
enabledPluginIds = map bpId enabledPlugins

disabledPluginIds :: [BuildPluginId]
disabledPluginIds = map bpId disabledPlugins

renderDisabledPlugin :: BuildPluginId -> String
renderDisabledPlugin pid =
    "   - " ++ pluginName pid ++ ": [OFF]"

summarizeBuiltInPlugins :: [BuildPluginId] -> [String]
summarizeBuiltInPlugins [] =
    [ "   - none" ]
summarizeBuiltInPlugins pluginIds =
    map (\row -> "   - " ++ intercalate ", " (map pluginName row)) (chunkItems 3 pluginIds)

summarizePackagedPlugins :: [PackagedPluginRuntime] -> [String]
summarizePackagedPlugins [] =
    [ "   - none discovered" ]
summarizePackagedPlugins catalog =
    map (\row -> "   - " ++ intercalate ", " (map renderPackagedPlugin row)) (chunkItems 2 catalog)

renderPackagedPlugin :: PackagedPluginRuntime -> String
renderPackagedPlugin runtimeEntry =
    let plugin = pprPlugin runtimeEntry
        manifest = pprManifest runtimeEntry
        loadStatus = pprLoadStatus runtimeEntry
    in bpName plugin
        ++ " ("
        ++ pmStatusTag manifest
        ++ "/"
        ++ pluginLoadStatusLabel loadStatus
        ++ ")"

summarizeTransportProviders :: [CachedTransportProvider] -> [String]
summarizeTransportProviders [] =
    [ "   - none discovered" ]
summarizeTransportProviders catalog =
    renderProviderGroup ProviderDirectCarrier "   - Direct carriers" catalog
    ++ renderProviderGroup ProviderOverlayCarrier "   - Overlay carriers" catalog
    ++ renderProviderGroup ProviderOpenBridge "   - Open bridges" catalog
    ++ renderProviderGroup ProviderClosedBridge "   - Closed bridges" catalog

renderProviderGroup :: ProviderClass -> String -> [CachedTransportProvider] -> [String]
renderProviderGroup providerClass label catalog =
    let entries = filter ((== providerClass) . tpClass . ctpProvider) catalog
    in if null entries
        then []
        else [label ++ ": " ++ intercalate ", " (map renderProviderEntry entries)]

renderProviderEntry :: CachedTransportProvider -> String
renderProviderEntry runtimeEntry =
    let provider = ctpProvider runtimeEntry
        manifest = ctpManifest runtimeEntry
        inheritsLabel =
            case map providerIdLabel (ctpInherits runtimeEntry) of
                [] -> ""
                names -> "<-" ++ intercalate "+" names
    in tpName provider
        ++ "("
        ++ pmfStatusTag manifest
        ++ inheritsLabel
        ++ "/"
        ++ pmfEndpointTag manifest
        ++ "/"
        ++ providerLoadStatusLabel (ctpLoadStatus runtimeEntry)
        ++ ")"

chunkItems :: Int -> [a] -> [[a]]
chunkItems _ [] = []
chunkItems n xs =
    take n xs : chunkItems n (drop n xs)

-- | Render the Plugins tab lines for the preferences dialog.
-- Shows the five user-facing persistence plugins with their ON/OFF state.
-- Press 1-5 to toggle; Full Persistence (5) auto-enables all above.
pluginsTabLines :: PluginRegistry -> [String]
pluginsTabLines reg =
    let tf b = if b then "ON" else "OFF"
        st pid = tf (pluginEnabled pid reg)
        hasDeps pid =
            case resolveEnable pid reg of
                Right ds -> length ds > 1
                Left _   -> False
        depNote pid
            | hasDeps pid = " (+ deps)"
            | otherwise   = ""
    in [ " Plugins"
       , "   1. Key Persistence    [" ++ st "key-persistence"     ++ "]"
         ++ depNote "key-persistence"     ++ " \x2014 Ephemeral mode"
       , "   2. Message Storage    [" ++ st "message-storage"     ++ "]"
         ++ depNote "message-storage"     ++ " \x2014 Ephemeral mode"
       , "   3. Ratchet Safety     [" ++ st "ratchet-persistence" ++ "]"
         ++ depNote "ratchet-persistence" ++ " \x2014 Ephemeral mode"
       , "   4. Runtime Logging    [" ++ st "runtime-logging"     ++ "]"
         ++ depNote "runtime-logging"     ++ " \x2014 Ephemeral mode"
       , "   5. Full Persistence   [" ++ st "full-persistence"    ++ "]" ++ " \x2014 Enable all above"
       , ""
       , " Press 1-5 to toggle. Enabling auto-resolves dependencies."
       ]

renderKeysOverlay :: Layout -> AppState -> Int -> IO ()
renderKeysOverlay lay st scrollOff = do
    lns <- keysOverlayLines st
    showOverlayScrolled lay "Identity & Keys" lns scrollOff

keysOverlayLines :: AppState -> IO [String]
keysOverlayLines st = do
    mIk <- readIORef (cfgIdentity (asConfig st))
    case mIk of
        Nothing -> pure ["No identity generated yet.", "", "[ Close ]" ]
        Just ik -> do
            let x25519Lines  = renderFingerprint (ikX25519Public ik)
                ed25519Lines = renderFingerprint (ikEd25519Public ik)
                safetyNum = generateSafetyNumber (ikX25519Public ik) (ikX25519Public ik)
                qrLines = renderQRCode (generateQRCode safetyNum)
            pure $
                [ "X25519 fingerprint:" ] ++ x25519Lines ++
                [ "", "Ed25519 fingerprint:" ] ++ ed25519Lines ++
                [ "", "QR Code (X25519):" ] ++ map ("  " ++) qrLines ++
                [ "" ]
                ++ keysDialogActions

-- | The action row of the keys dialog: export and import only where the
-- profile offers them (D03-B: never in the strict profile).
keysDialogActions :: [String]
keysDialogActions
    | capabilityAllowed CapIdentityExport =
        ["[ Regenerate (F5) ]  [ Export Keys ]  [ Import Keys ]  [ Close ]"]
    | otherwise =
        ["[ Regenerate (F5) ]  [ Close ]"]

exportWarnOverlayLines :: Bool -> [String]
exportWarnOverlayLines checked =
    [ "WARNING: Exporting private keys can permanently compromise identity safety."
    , "Anyone with this material can impersonate this identity."
    , ""
    , if checked then "[x] I understand and accept this risk"
                 else "[ ] I understand and accept this risk"
    , ""
    , if checked then "[ Continue Export ]  [ Cancel ]"
                 else "  (check the box to enable)   [ Cancel ]"
    ]

exportKeysOverlayLines :: AppState -> IO [String]
exportKeysOverlayLines st = do
    mIk <- readIORef (cfgIdentity (asConfig st))
    case mIk of
        Nothing -> pure ["No identity generated yet.", "", "[ Close ]" ]
        Just ik -> do
            payload <- encodeIdentityHex ik
            let qrPayload = encodeIdentityNumeric payload
                qrLines = renderQRCode (generateQRCode qrPayload)
            pure $
                [ "Export Identity Keys (private + public)"
                , "Manual entry payload (hex):"
                , payload
                , ""
                , "QR payload (numeric):"
                , qrPayload
                , ""
                , "QR code:"
                ] ++ map ("  " ++) qrLines ++ ["", "[ Close ]"]

-- | The privacy settings as the status bar and the Settings tab show them
-- (owner decision MVP-S08): the two settings, never a stop name.
privacySettingLabel :: ReachMode -> String
privacySettingLabel Penumbra = "RELAY ONLY"
privacySettingLabel Dusk = "REQUESTS: NONE"
privacySettingLabel Twilight = "REQUESTS: CARD"

-- | The Privacy panel's line for what the running DHT node has not
-- published (N2), if anything.
heldPublication :: AppConfig -> IO [String]
heldPublication cfg = do
    mService <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    hold <- maybe (pure Nothing) (publicationHold . dhStem . dsvState) mService
    pure [ "               Now: " ++ publishHoldText why | Just why <- [hold] ]

-- | The Privacy panel (owner decisions 2026-12-17/18; MVP-S08; review-fix
-- list D): the two settings, changed by their number; the DHT and LAN
-- switches with what each reveals; the path setting; Go offline; the
-- listener; what your contact card carries.
privacyOverlayLines :: AppState -> IO [String]
privacyOverlayLines st = do
    let cfg = asConfig st
    policy <- readIORef (cfgRequestPolicy cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    stop <- currentReachMode cfg
    dhtOn <- readIORef (cfgWantDHT cfg)
    lanOn <- readIORef (cfgWantLAN cfg)
    internet <- internetState cfg
    local <- localState cfg
    sessions <- Map.elems <$> readIORef (cfgSessions cfg)
    selected <- readIORef (asSelected st)
    let route = routeText (listToMaybe (drop (max 0 selected) sessions))
    path <- readIORef (cfgPathMode cfg)
    offline <- readIORef (cfgOffline cfg)
    listening <- maybe False (const True) <$> readIORef (cfgListenerThread cfg)
    relays <- length <$> readIORef (cfgRelayEntries cfg)
    advertised <- length <$> readIORef (cfgAdvertisedEndpoints cfg)
    requests <- Map.size <$> readIORef (cfgRequests cfg)
    held <- heldPublication cfg
    nearby <- nearbyRemaining cfg
    findable <- findableText =<< findableState cfg
    let onOff = onOffLabel
        cardAddresses = if relayOnly then 0 else min cardMaxEndpoints advertised
    pure $
        [ (if offline then " OFFLINE.  " else " ") ++ "Privacy and Connectivity   (press or click a row; "
            ++ privacySettingLabel stop ++ ")" ]
        ++ [ requestsLine policy
           , relayOnlyLine relayOnly
           , nearbyLine nearby
           , "   Relay-only turns both discoveries off, refuses them and needs a relay."
           , ""
           , " [d] Internet discovery: " ++ onOff dhtOn ++ "  " ++ netStateText internet
           , "     Shows nodes your address, so contacts find you when it changes."
           ]
        ++ held
        ++ [ " [a] Findable  " ++ findable ]
        ++ [ " [l] Find Nearby: " ++ onOff lanOn ++ "  " ++ netStateText local
           , "     Your network sees your address, port and a random ID."
           , " Selected conversation: " ++ route
           , " [p] Path      " ++ privacyPathText stop path
           , " [r] Requests: " ++ show requests ++ " pending (accept, decline or block)"
           , " [k] Contact card: show it, or make a new one (its holders can send a request when requests are CARD)"
           , " [o] " ++ (if offline then "Go online" else "Go offline")
                ++ "   (offline: no listener, no connection, no relay; DHT and LAN paused)"
           , ""
           , " IN (listener) " ++ onOff listening
                ++ "  open only with an advertised endpoint or LAN on; never with relay-only on"
           , " Relays: " ++ show relays ++ " configured (Settings > Discovery > 7)"
           , " Your card carries your name, public keys, a request code and"
           , "   " ++ show cardAddresses ++ " address(es)."
           , ""
           , " [g] Network Diagnostics"
           , " [x] Lock   close everything and clear the keys until the passphrase is"
           , "               entered again (sessions and live messages are gone; Ctrl+L)"
           , ""
           , "[ Close ]" ]

onOffLabel :: Bool -> String
onOffLabel b = if b then "ON " else "OFF"

-- | The Announced relays dialog (N1, Settings > Discovery > 6): the
-- relays announced in the DHT, as the last listing found them, with the
-- warning that a listing is no trust and nothing is used until the user
-- adds one (a, confirmed in the relays prompt).  A host comes from a
-- record that was checked to hold ASCII letters, digits, '.', '-' and
-- ':' only, and is cut to fit; the key is shown short.
announcedRelaysOverlayLines :: AppState -> IO [String]
announcedRelaysOverlayLines st = do
    let cfg = asConfig st
    listed <- readIORef (cfgAnnouncedRelays cfg)
    sel <- readIORef (cfgAnnouncedRelaySel cfg)
    configured <- readIORef (cfgRelayEntries cfg)
    let body = case listed of
            Nothing -> [" Listing the relays announced in the DHT...", ""]
            Just (Left why) -> [" " ++ why, ""]
            Just (Right []) ->
                [ " No relay announced in the DHT was found.  Nodes keep an announcement"
                , " for an hour; a relay publishes one every 15 minutes.", "" ]
            Just (Right es) -> concatMap (entryLines configured sel) (zip [0 :: Int ..] es) ++ [""]
    pure $
        [ " Announced relays   (listed, never trusted: anyone may announce one)"
        , ""
        , " A relay sees who connects and when (not content).  None of these is"
        , " used until you add it: a adds the selected one to your relays and you"
        , " confirm that list (Settings, F2: Discovery, 7).  A relay is checked by"
        , " the handshake against the key it names when a client connects to it."
        , "" ]
        ++ body
        ++ [ " Up/Down select, a add the selected relay, r list again, Esc close."
           , ""
           , "[ Add selected ]  [ List again ]  [ Close ]" ]
  where
    entryLines configured sel (i, e) =
        let mark = if i == sel then ">" else " "
            -- A host is cut to fit; an IPv6 literal is bracketed.
            where_ = trimToWidth 44 (renderHostPort (reHost e) (rePort e))
            state = if e `elem` configured then "in your relays" else "key " ++ shortHex (reKey e)
        in [ " " ++ mark ++ " " ++ show (i + 1) ++ ". " ++ padR 46 where_ ++ state ]
    shortHex key = concatMap hex2 (BS.unpack (BS.take 8 key))
    hex2 w = let h = showHex w "" in if length h == 1 then '0' : h else h

-- | The panel's entry for a setting: its number, name, value and meaning.
panelSetting :: Int -> String -> String -> String -> String
panelSetting i name value text =
    " [" ++ show i ++ "] " ++ padTo 12 name ++ padTo 5 value ++ text
  where
    padTo n x = x ++ replicate (n - length x) ' '

-- | The panel's requests line (entry 1).
requestsLine :: RequestPolicy -> String
requestsLine RequestsNone = panelSetting 1 "Requests:" "NONE" "only your contacts can connect (default)"
requestsLine RequestsCard =
    panelSetting 1 "Requests:" "CARD" "contacts, plus requests from holders of your contact card (k)"

-- | The panel's row for nearby requests (n), with the time left.
nearbyLine :: Int -> String
nearbyLine 0 = " [n] Nearby requests: OFF  (10 minutes at a time; needs LAN on)"
nearbyLine left = " [n] Nearby requests: ON, " ++ timeLeft left ++ " left; devices here can get your identity"

-- | The panel's relay-only line (entry 2).
relayOnlyLine :: Bool -> String
relayOnlyLine True = panelSetting 2 "Relay-only:" "ON"
    "contacts through relays only; no LAN, no DHT, no direct connection (needs a relay)"
relayOnlyLine False = panelSetting 2 "Relay-only:" "OFF" "direct first, relays as a backup (default)"

privacyPathText :: ReachMode -> PathMode -> String
privacyPathText Penumbra _ = "relays only (relay-only)"
privacyPathText _ DirectFirst = "direct first, relays as backup"
privacyPathText _ DirectOnly = "direct only (no relay)"

browseOverlayLines :: AppState -> IO [String]
browseOverlayLines st = do
    peers <- readIORef (cfgMDNSPeers (asConfig st))
    query <- readIORef (asBrowseFilter st)
    page <- readIORef (asBrowsePage st)
    mdnsOn <- readIORef (cfgMDNSEnabled (asConfig st))
    discSources <- readIORef (cfgDiscoverySources (asConfig st))
    pmPeers <- getActivePeers (cfgPeerManager (asConfig st))
    let filtered = filter (browseMatches query) peers
        pageSlice = slicePage 10 page filtered
        page' = psPage pageSlice
        totalPages = psTotalPages pageSlice
        visible = psItems pageSlice
        runtimeProvider = activeRuntimeProvider
        discCount = Set.size discSources
    let header = [ "Discovered peers (D:" ++ show discCount ++ " sources active):"
                 , "  Provider: " ++ providerIdLabel runtimeProvider
                    ++ "  |  Endpoint: " ++ providerEndpointSchema runtimeProvider
                 , "  Find Nearby: " ++ (if mdnsOn then "ON" else "OFF")
                 , "  Search: " ++ if null query then "(none)" else query
                 , "  Page: " ++ show (page' + 1) ++ "/" ++ show totalPages
                 , "" ]
        peerLines = if null filtered && null pmPeers
            then ["  (no peers discovered yet)"
                 , ""
                 , "  Make sure Find Nearby is on,"
                 , "  or adjust the current search filter." ]
            else concatMap fmtPeer visible
                 ++ (if not (null pmPeers) then
                        ["", "  Managed peers:"]
                        ++ concatMap fmtManagedPeer (zip [0 :: Int ..] pmPeers)
                     else [])
        fmtPeer (i, p) =
            [ "  " ++ show i ++ ". "
                ++ peerDisplayName p
                ++ "  "
                ++ renderProviderEndpoint runtimeProvider (mdnsIP p) (mdnsPort p)
                ++ "  "
                ++ take 16 (pubkeyHex p)
                ++ "  [nearby]"
            ]
        fmtManagedPeer (_, pi') =
            [ "    " ++ piAddress pi'
                ++ "  " ++ peerSourceTag (piSource pi')
                ++ "  score:" ++ show (piScore pi')
            ]
    pure $
        header ++ peerLines ++
        [ ""
        , "  0-9 connect  / \8592/\8594 page"
        , "[ Prev ]  [ Next ]  [ Search ]  [ Clear ]  [ Close ]"
        ]

renderBrowseOverlay :: Layout -> AppState -> Int -> IO ()
renderBrowseOverlay lay st scrollOff = do
    lns <- browseOverlayLines st
    showOverlayScrolled lay "Browse Peers" lns scrollOff

browseMatches :: String -> MDNSPeer -> Bool
browseMatches raw peer =
    null needles
    || all (\needle -> any (contains needle) haystacks) needles
  where
    needles = queryTerms raw
    haystacks =
        [ map toLower (maybe "" id (mdnsName peer))
        , map toLower (pubkeyHex peer)
        ]
    contains sub s = any (sub `isPrefixOf`) (tails s)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails xs@(_:rest) = xs : tails rest

queryTerms :: String -> [String]
queryTerms =
    words . map normalize
  where
    normalize c
        | c `elem` [',', ':', ';'] = ' '
        | otherwise = toLower c

peerDisplayName :: MDNSPeer -> String
peerDisplayName peer = maybe "(unnamed)" id (mdnsName peer)

pubkeyHex :: MDNSPeer -> String
pubkeyHex = concatMap byteHex . BS.unpack . mdnsPubkey
  where
    byteHex b =
        let digits = "0123456789abcdef"
            hi = digits !! fromIntegral (b `div` 16)
            lo = digits !! fromIntegral (b `mod` 16)
        in [hi, lo]

promptOverlayLines :: String -> String -> [String]
promptOverlayLines _ buf =
    ["Enter value:", "\x25B8 " ++ shown ++ "\x2588", "", "[ OK ]  [ Cancel ]"]
  where
    -- The end of a long value: a pasted link must not push [ OK ] off screen.
    shown = if length buf > 500 then "..." ++ drop (length buf - 500) buf else buf

-- | A secret prompt (WF-09): the typed text is shown as one dot per
-- character (at most 32) and never echoed; the buttons are Unlock (OK)
-- and Cancel.
passphraseOverlayLines :: String -> Int -> [String]
passphraseOverlayLines _ n =
    [ "Enter the identity store passphrase (not shown):"
    , "\x25B8 " ++ replicate (min 32 n) '\x25CF' ++ "\x2588"
    , ""
    , "[ Unlock ]  [ Cancel ]" ]

-- | The locked screen's passphrase prompt: the review mark (L22-02) above
-- the prompt, so that the buttons stay the last line.
lockedPassphraseLines :: String -> Int -> [String]
lockedPassphraseLines title n = reviewNoticeLines ++ passphraseOverlayLines title n

renderPromptOverlay :: Layout -> String -> String -> Int -> IO ()
renderPromptOverlay lay title buf scrollOff =
    showOverlayScrolled lay title (promptOverlayLines title buf) scrollOff

-- | Lines for the key-regeneration confirmation dialog.
-- The checkbox state is shown inline; the "Yes" button is only labelled
-- actionable when the checkbox is checked.
regenKeyOverlayLines :: Bool -> IO [String]
regenKeyOverlayLines checked =
    pure
        [ "WARNING: This will generate a new identity key."
        , "All existing sessions will be invalidated."
        , ""
        , checkboxLine
        , ""
        , buttonLine
        ]
  where
    checkboxLine
        | checked   = "[x] I understand this action is irreversible"
        | otherwise = "[ ] I understand this action is irreversible"
    buttonLine
        | checked   = "[ Yes, Regenerate ]  [ Cancel ]"
        | otherwise = "  (check the box to enable)   [ Cancel ]"

renderRegenKeyOverlay :: Layout -> AppState -> Int -> IO ()
renderRegenKeyOverlay lay st scrollOff = do
    checked <- readIORef (asRegenCheckbox st)
    lns <- regenKeyOverlayLines checked
    showOverlayColoredScrolled lay "Regenerate Identity Key" lns scrollOff 31  -- red warning

-- | Lines for the Insert Link modal.
-- focusIx: 0=Text field, 1=URL field, 2=Insert btn, 3=Cancel btn.
insertLinkOverlayLines :: String -> String -> Int -> [String]
insertLinkOverlayLines linkText linkUrl focusIx =
    [ ""
    , "  Text: " ++ markField 0 linkText
    , "  URL:  " ++ markField 1 linkUrl
    , ""
    , "  " ++ markBtn 2 "[ Insert ]" ++ "  " ++ markBtn 3 "[ Cancel ]"
    , ""
    ]
  where
    markField fi val
        | fi == focusIx = "\x25B8 " ++ val ++ "\x2588"
        | otherwise     = val ++ "_"
    markBtn bi label
        | bi == focusIx = "*" ++ label ++ "*"
        | otherwise     = label

renderInsertLinkOverlay :: Layout -> AppState -> Int -> IO ()
renderInsertLinkOverlay lay st scrollOff = do
    txt   <- readIORef (asLinkText st)
    url   <- readIORef (asLinkUrl st)
    focus <- readIORef (asLinkFocus st)
    let lns = insertLinkOverlayLines txt url focus
    showOverlayScrolled lay "Insert Link" lns scrollOff

-- Emoji Picker ------------------------------------------------------------

-- | Build the display lines for the emoji picker overlay.
-- Layout:
--   blank line
--   Search: [query_____]
--   category tabs
--   blank line
--   6 rows of 6 emoji cells: "  K <emoji> ..."
--   blank line
--   page indicator + navigation hint
--   blank line
--   [ Close ]
emojiPickerOverlayLines :: String -> Int -> Int -> [String]
emojiPickerOverlayLines searchQuery catIx pageIx =
    let entries =
            if null searchQuery
                then emojiByCategory catIx
                else searchEmoji searchQuery
        totalPages = emojiPageCount entries
        page = max 0 (min (totalPages - 1) pageIx)
        pageEntries = emojiPage page entries
        -- Search bar
        searchLine = "  Search: [" ++ padRight 16 searchQuery ++ "]"
        -- Category tabs (only shown when no search query active)
        catLine = "  " ++ unwords (zipWith renderCatTab [0..] emojiCategories)
        renderCatTab i name
            | i == catIx && null searchQuery = "*[" ++ name ++ "]*"
            | otherwise = "[" ++ name ++ "]"
        -- Emoji grid: 6 rows × 6 cols = 36 cells
        gridLines = buildGrid pageEntries
        -- Page indicator
        pageLabel = "  Page " ++ show (page + 1) ++ "/" ++ show totalPages
                 ++ "  \x25C0 Left  Right \x25B6"
    in [ ""
       , searchLine
       , catLine
       , ""
       ] ++ gridLines ++
       [ ""
       , pageLabel
       , ""
       , "[ Close ]"
       ]
  where
    padRight n s =
        let s' = take n s
        in s' ++ replicate (n - length s') '_'

    buildGrid entries =
        let rows = chunkOf 6 (zip selectorKeys (entries ++ repeat ("", "")))
        in map renderRow rows

    chunkOf _ [] = []
    chunkOf n xs = take n xs : chunkOf n (drop n xs)

    renderRow cells =
        concatMap renderCell cells

    renderCell (key, (emoji, _)) =
        "  " ++ [toUpper key] ++ " " ++ emoji

renderEmojiPickerOverlay :: Layout -> AppState -> Int -> IO ()
renderEmojiPickerOverlay lay st scrollOff = do
    q    <- readIORef (asEmojiSearch st)
    cat  <- readIORef (asEmojiCategory st)
    page <- readIORef (asEmojiPage st)
    let lns = emojiPickerOverlayLines q cat page
    showOverlayScrolled lay "Emoji Picker" lns scrollOff

-- Bridge dialogs -----------------------------------------------------------

bridgeSelectOverlayLines :: [String]
bridgeSelectOverlayLines =
    [ " Select a bridge provider:"
    , ""
    , "   1. Signal Bridge"
    , ""
    , " Use Up/Down to browse, Enter to select."
    , ""
    , "[ Select ]  [ Cancel ]"
    ]

renderBridgeSelectOverlay :: Layout -> Int -> IO ()
renderBridgeSelectOverlay lay scrollOff =
    showOverlayScrolled lay "Bridge Provider" bridgeSelectOverlayLines scrollOff

bridgeAuthOverlayLines :: [String]
bridgeAuthOverlayLines =
    [ " Signal Bridge Authentication"
    , ""
    , " Linked device registration:"
    , "   1. Open Signal on your phone"
    , "   2. Go to Settings > Linked Devices"
    , "   3. Scan the QR code below"
    , ""
    , "   [QR code placeholder - not yet implemented]"
    , ""
    , " Press Escape to cancel"
    , ""
    , "[ Cancel ]"
    ]

renderBridgeAuthOverlay :: Layout -> Int -> IO ()
renderBridgeAuthOverlay lay scrollOff =
    showOverlayScrolled lay "Bridge Authentication" bridgeAuthOverlayLines scrollOff

bridgeContactsOverlayLines :: [String]
bridgeContactsOverlayLines =
    [ " Signal contacts not yet available"
    , ""
    , " Connect to Signal Server first."
    , " Contacts will appear here after auth."
    , ""
    , "[ Close ]"
    ]

renderBridgeContactsOverlay :: Layout -> Int -> IO ()
renderBridgeContactsOverlay lay scrollOff =
    showOverlayScrolled lay "Bridge Contacts" bridgeContactsOverlayLines scrollOff

-- | Short label for a DiscoverySource, used in settings and status displays.
discoverySourceLabel :: DiscoverySource -> String
discoverySourceLabel DiscMDNS       = "Find Nearby"
discoverySourceLabel DiscDNS        = "DNS"
discoverySourceLabel DiscConfigFile = "Config"
discoverySourceLabel DiscDHT        = "DHT"

-- | Short tag for a PeerSource, shown next to peers in the browse overlay.
peerSourceTag :: PeerSource -> String
peerSourceTag SourceMDNS      = "[nearby]"
peerSourceTag SourceBootstrap = "[Boot]"
peerSourceTag SourceManual    = "[Manual]"
peerSourceTag SourceDHT       = "[DHT]"
peerSourceTag SourceDNS       = "[DNS]"
peerSourceTag SourceConfig    = "[Cfg]"

-- | Render a dropdown menu below its tab position
renderDropdown :: Layout -> MenuTab -> Int -> Int -> IO ()
renderDropdown lay tab selIdx waiting = do
    let items = menuRowLabels waiting tab
        boxW = menuBoxWidth tab
        col = dropdownCol (lCols lay) tab
        startRow = 2
        topLine = "\x2554" ++ replicate (boxW - 2) '\x2550' ++ "\x2557"
        botLine = "\x255A" ++ replicate (boxW - 2) '\x2550' ++ "\x255D"
    when (startRow + length items + 1 < lRows lay && col + boxW <= lCols lay) $ do
        goto startRow col; setFg 35; bold; putStr topLine; resetSGR
        forM_ (zip [0..] items) $ \(i, label) -> do
            goto (startRow + 1 + i) col
            setFg 35; bold; putStr "\x2551"; resetSGR
            if i == selIdx then do
                csi "7m"  -- inverse video
                putStr (padR (boxW - 2) (" " ++ label))
                resetSGR
            else
                putStr (padR (boxW - 2) (" " ++ label))
            setFg 35; bold; putStr "\x2551"; resetSGR
        goto (startRow + 1 + length items) col
        setFg 35; bold; putStr botLine; resetSGR
