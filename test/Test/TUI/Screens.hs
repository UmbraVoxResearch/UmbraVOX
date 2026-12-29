-- SPDX-License-Identifier: Apache-2.0
-- | Every screen and dialog as drawn (A10): the output of 'render' is read
-- back into a screen of cells, at each size.  Nothing is drawn past an edge,
-- no dialog line is cut, hostile text reaches no control sequence, and a
-- click hits the row that is drawn there.
module Test.TUI.Screens (runTests, Screen, shot, reshot, screenLines, textAt, base, dialogs, sizes) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_)
import Data.Char (isDigit, isSpace)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Map.Strict as Map
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.IO

import Test.TUI.Sim.Util (addTestSession, mkTestState)
import UmbraVox.Protocol.Handshake (genIdentity)
import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.TUI.Dialog
import UmbraVox.TUI.Input (handleDialog, handleNormal)
import UmbraVox.TUI.Privacy (privacyRowKey)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.Render (render, statusBarTags, statusBarText)
import UmbraVox.TUI.Text (displayWidth, printable)
import UmbraVox.TUI.Types

sizes :: [(Int, Int)]
sizes = [(24, 80), (30, 100), (43, 132)]

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Screens"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testMainScreen, testDialogs, testTooSmall, testHostile, testStatusBar, testStatusMessages, testSettingsRows
        , testSettingsClickScrolled
        , testMenus, testNewScreens ]
    pure (and results)

-- A screen of cells --------------------------------------------------------

data Screen = Screen
    { scCells    :: Map.Map (Int, Int) Char
    , scOutside  :: Int     -- ^ characters drawn past an edge
    , scControls :: String  -- ^ control characters that are not ours
    }

-- | Read the output back: only the cursor moves, clearing and colours the
-- program writes are understood; anything else counts as foreign.
parse :: (Int, Int) -> String -> Screen
parse (rows, cols) = go (1, 1) (Screen Map.empty 0 "")
  where
    go _ sc [] = sc
    go pos sc ('\ESC' : '[' : rest) =
        let (params, after) = span (\c -> isDigit c || c `elem` [';', '?']) rest
        in case after of
            ('H' : more) -> go (home params) sc more
            ('J' : more) -> go pos sc { scCells = Map.empty } more
            (c : more) | c `elem` ['m', 'h', 'l', 'K'] -> go pos sc more
            _ -> go pos sc { scControls = '\ESC' : scControls sc } after
    go pos@(r, c) sc (ch : rest)
        | ch < ' ' || ch == '\DEL' = go pos sc { scControls = ch : scControls sc } rest
        | r < 1 || r > rows || c + w - 1 > cols = go (r, c + w) sc { scOutside = scOutside sc + 1 } rest
        | w == 0 = go pos sc rest
        | otherwise =
            let cells = Map.insert (r, c) ch (scCells sc)
                wide = if w == 2 then Map.insert (r, c + 1) '\0' cells else cells
            in go (r, c + w) sc { scCells = wide } rest
      where
        w = displayWidth [ch]
    home params = case break (== ';') params of
        ("", "") -> (1, 1)
        (a, b) -> (number a, number (drop 1 b))
    number s = if null s then 1 else read s

textAt :: Screen -> Int -> Int -> Int -> String
textAt sc r from to = filter (/= '\0') [ Map.findWithDefault ' ' (r, c) (scCells sc) | c <- [from .. to] ]

screenLines :: (Int, Int) -> Screen -> [String]
screenLines (rows, cols) sc = [ textAt sc r 1 cols | r <- [1 .. rows] ]

-- | What one 'render' writes, read as a screen of this size.
shot :: AppState -> (Int, Int) -> IO Screen
shot st size = writeIORef (asLastRenderToken st) Nothing >> reshot st size

-- | The next 'render' alone: only what it writes, over what was drawn.
reshot :: AppState -> (Int, Int) -> IO Screen
reshot st size@(rows, cols) = do
    writeIORef (asTermSize st) size
    writeIORef (asLayout st) (calcLayout rows cols)
    dir <- getProjectTmpDir
    let path = dir </> ("screen-" ++ show rows ++ "x" ++ show cols ++ ".txt")
    bracket (openFile path WriteMode) hClose $ \file -> do
        hSetEncoding file utf8
        hFlush stdout
        bracket (hDuplicate stdout) (\old -> hDuplicateTo old stdout >> hClose old) $ \_ -> do
            hDuplicateTo file stdout
            render st
            hFlush stdout
    out <- slurp path
    removeFile path
    pure (parse size out)
  where
    slurp path = withFile path ReadMode $ \h -> do
        hSetEncoding h utf8
        s <- hGetContents h
        length s `seq` pure s

-- Fixtures -----------------------------------------------------------------

hostileName :: String
hostileName = "Eve\ESC[2J\ESC[31m\r\n\x202E" ++ replicate 200 'W' ++ "漢漢"

base :: IO AppState
base = do
    st <- mkTestState
    identity <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just identity)
    sid <- addTestSession (asConfig st) hostileName
    sessions <- readIORef (cfgSessions (asConfig st))
    forM_ (Map.lookup sid sessions) $ \si -> do
        writeIORef (siStatus si) Offline
        modifyIORef' (siHistory si) (peerEntry "12:00" ("\ESC]0;x\a\ESC[H\t" ++ replicate 300 'm') :)
    writeIORef (asStatusMsg st) interrupted
    pure st

-- | Why nothing can be sent in the open chat.
interrupted :: String
interrupted = "Not connected: F4, Reconnect Contacts"

dialogs :: [(String, DialogMode)]
dialogs =
    [ ("help", DlgHelp), ("about", DlgAbout), ("settings", DlgSettings), ("verify", DlgVerify)
    , ("new conversation", DlgNewConn), ("keys", DlgKeys)
    , ("regenerate", DlgRegenKey), ("export warning", DlgExportWarn), ("export keys", DlgExportKeys)
    , ("privacy", DlgPrivacy), ("relays", DlgAnnouncedRelays), ("link", DlgInsertLink)
    , ("emoji", DlgEmojiPicker), ("bridge", DlgBridgeSelect), ("bridge auth", DlgBridgeAuth)
    , ("bridge contacts", DlgBridgeContacts)
    , ("prompt", DlgPrompt "Port" (\_ -> pure ()))
    , ("passphrase", DlgPassphrase "Unlock: enter the passphrase" (\_ -> pure False))
    , ("modal", DlgModal Modal
        { mdId = "t", mdTitle = "A modal", mdSelected = Nothing, mdClose = pure (), mdEdit = Nothing, mdJoined = []
        , mdRows = []
        , mdBody = [ "Fingerprint:", concat (replicate 15 "abcd:") ++ "abcd", "[not] " ++ hostileName ]
            ++ replicate 30 "another line of the body, long enough to need the whole width of the box here"
        , mdActions = [ ("First action", pure ()), ("Second action", pure ()) ] })
    ]

-- | The lines a dialog is made of, as the input side sees them.
linesOf :: AppState -> DialogMode -> IO [String]
linesOf st dlg = case dlg of
    DlgHelp -> pure helpOverlayLines
    DlgAbout -> pure aboutOverlayLines
    DlgSettings -> settingsOverlayLines st
    DlgVerify -> verifyOverlayLines st
    DlgNewConn -> pure newConnOverlayLines
    DlgKeys -> keysOverlayLines st
    DlgPrivacy -> privacyOverlayLines st
    DlgAnnouncedRelays -> announcedRelaysOverlayLines st
    DlgModal m -> pure (modalLines m)
    _ -> pure []

-- Tests --------------------------------------------------------------------

testMainScreen :: IO Bool
testMainScreen = do
    st <- base
    results <- forM sizes $ \size -> do
        sc <- shot st size
        let ls = screenLines size sc
            has t = any (t `isInfixOf`) ls
            -- 80 columns cut the copy in the last row, never the one above
            -- the message box.
            status | snd size < 100 = take 20 interrupted
                   | otherwise = interrupted
        x <- assertEq (show size ++ ": nothing past an edge, no foreign control") (0, "")
            (scOutside sc, scControls sc)
        y <- assertEq (show size ++ ": the reason, the status, the privacy tag and the fingerprint label are shown")
            (True, True, True, True, True)
            ( any (interrupted `isInfixOf`) (init ls), status `isInfixOf` last ls, has "DHT ", has "LAN "
            , has (if fst size < 30 then "F3, My Identity" else "Your fingerprint:"))
        z <- assertEq (show size ++ ": the last row is one row wide") True
            (displayWidth (last ls) == snd size)
        pure (x && y && z)
    pure (and results)

-- | Every dialog at every size: each page of its box, read back from the
-- screen, is the wrapped lines in full.
testDialogs :: IO Bool
testDialogs = do
    st <- base
    results <- forM [ (s, d) | s <- sizes, d <- dialogs ] $ \(size@(rows, cols), (name, dlg)) -> do
        writeIORef (asDialogMode st) (Just dlg)
        writeIORef (asDialogScroll st) 0
        raw <- linesOf st dlg
        first <- shot st size
        let lay = calcLayout rows cols
            view = dialogView lay raw 0
            (_, c0, w, h) = dvBox view
            total = length (dvRows view)
            offsets = [0, max 1 (h - 2) .. max 0 (total - 1)]
        pages <- forM offsets $ \off -> do
            writeIORef (asDialogScroll st) off
            sc <- shot st size
            let v = dialogView lay raw off
                (r0, _, _, _) = dvBox v
                drawn i = textAt sc (r0 + 1 + i) (c0 + 2) (c0 + w - 3)
                wanted = take (h - 2) (drop (dvOffset v) (map snd (dvRows v)))
                cut = [ (l, drawn i) | (i, l) <- zip [0 ..] wanted, squeeze (safe l) /= squeeze (drawn i) ]
            pure (cut, scOutside sc, scControls sc)
        let cut = concat [ c | (c, _, _) <- pages ]
            bad = [ (o, k) | (_, o, k) <- pages, o /= 0 || not (null k) ]
            title = any ("[X]" `isInfixOf`) (screenLines size first)
        x <- assertEq (show size ++ " " ++ name ++ ": no line is cut") [] (if null raw then [] else take 3 cut)
        y <- assertEq (show size ++ " " ++ name ++ ": inside the screen, with its close mark")
            (True, []) (title, take 1 bad)
        pure (x && y)
    pure (and results)
  where
    squeeze = filter (not . isSpace)
    safe = map printable

testTooSmall :: IO Bool
testTooSmall = do
    st <- base
    results <- forM [(20, 70), (10, 24)] $ \size -> do
        sc <- shot st size
        let text = unwords (screenLines size sc)
        assertEq (show size ++ ": the warning says what is needed, inside the screen") (True, 0)
            ("80x24" `isInfixOf` text, scOutside sc)
    pure (and results)

testHostile :: IO Bool
testHostile = do
    st <- base
    sc <- shot st (24, 80)
    assertEq "a peer's escape sequences are not sent to the terminal" (True, True)
        ( null (scControls sc) && scOutside sc == 0
        , any ("F3, My Identity" `isInfixOf`) (screenLines (24, 80) sc) )

testStatusBar :: IO Bool
testStatusBar = do
    let privacy = "OFFLINE \x00B7 Penumbra \x00B7 DHT OFF \x00B7 LAN OFF \x00B7 IN OFF"
        tags = statusBarTags False False True privacy 3 2
        line w msg = statusBarText w msg tags
        long = " " ++ replicate 200 'e'
    a <- assertEq "exactly one row at every width" [80, 100, 132, 300]
        [ displayWidth (line w long) | w <- [80, 100, 132, 300] ]
    b <- assertEq "the privacy tag is whole with a long message, and the cut shows" (True, True)
        (privacy `isInfixOf` line 80 long, "\x2026" `isInfixOf` line 80 long)
    c <- assertEq "at 80 columns a short message and the privacy tag are both whole" (True, True)
        (" Ready" `isInfixOf` line 80 " Ready", privacy `isInfixOf` line 80 " Ready")
    d <- assertEq "the version goes first, the identity wording stays where it fits" True
        ("IDENTITY NOT STORED" `isInfixOf` line 132 " Ready")
    pure (a && b && c && d)

-- | The status messages that warn (identity, verification, address
-- exposure, data not saved, something still on): the warning is what an
-- 80-column line keeps.  Each is (source file, its words there, a line it
-- makes, the warning that must show).
safetyMessages :: [(FilePath, String, String, String)]
safetyMessages =
    [ (tui "Composer.hs", "\"" ++ waits ++ "\"", waits, waits)
    , (tui "RuntimeNetwork.hs", "\"WARNING: identity changed at \"",
        "Failed: WARNING: identity changed at 192.168.100.200:19000", "WARNING: identity changed")
    , (tui "RuntimeNetwork.hs", "\"UNVERIFIED: \"",
        "UNVERIFIED: Connected #12 via 192.168.100.200:19000 (3dcd13aa: pinned on first use)", "UNVERIFIED")
    , (tui "IdentityWarning.hs", "\"WARNING: contact identity changed: ",
        "WARNING: contact identity changed: another identity answered at 192.168.1.2; refused",
        "WARNING: contact identity changed")
    , (tui "IdentityWarning.hs", "\"WARNING: another identity answered at \"",
        "WARNING: another identity answered at 192.168.1.2 and was not used. Connected to 3dcd13aa",
        "another identity answer")
    , ("src/UmbraVox/App/Nearby.hs", "\"A device got your identity, no request followed: \"",
        "A device got your identity, no request followed: 192.168.100.200", "got your identity")
    , (tui "RuntimeReach.hs", "\"Nearby requests ON: identity open to devices",
        "Nearby requests ON: identity open to devices on your network, 10 min", "identity open")
    , (tui "RuntimeReach.hs", "\"Publishing under your card's slot. \"",
        "Publishing under your card's slot. Still on: Internet discovery. REQUESTS: CARD",
        "Publishing under your card's slot")
    , (tui "RuntimeReach.hs", "\"Still on: \"",
        "Still on: Internet discovery, Find Nearby. REQUESTS: NONE: only your contacts", "Still on: Internet")
    , (tui "RuntimeSettings.hs", "\"Find Nearby ON: address visible to your network",
        "Find Nearby ON: address visible to your network, with port and a random ID", "address visible")
    , (tui "RuntimeSettings.hs", "\"NOT SAVED: display name changed (\"",
        "NOT SAVED: display name changed (disk full)", "NOT SAVED")
    , (tui "RuntimeSettings.hs", "\"NOT SAVED: persistent storage unavailable\"",
        "NOT SAVED: persistent storage unavailable", "NOT SAVED")
    , (tui "RuntimeSettings.hs", "\"NOT SAVED: database path failed",
        "NOT SAVED: database path failed; switched to ephemeral mode", "NOT SAVED")
    , ("src/UmbraVox/App/Switches.hs", "\"NOT SAVED: \"",
        "NOT SAVED: Internet discovery OFF (disk full; a restart would bring back the old setting)", "NOT SAVED")
    , (tui "RuntimeCommand.hs", "\"Nodes see your address: Internet discovery ON, port \"",
        "Nodes see your address: Internet discovery ON, port 6881", "Nodes see your address")
    , (tui "RuntimeFindable.hs", "\"Findable off: address may remain",
        "Findable off: address may remain for about an hour", "address may remain")
    , (tui "Contacts/ShareViews.hs", "\"Copy requested",
        "Copy requested (your terminal may ignore it). Other programs may read it.", "Copy requested")
    , (tui "Actions/Export.hs", "\"Passphrase printed to stderr",
        "Passphrase printed to stderr (BIP39 export ready)", "Passphrase printed")
    , (tui "Actions/Session.hs", "\"NOT SAVED: Private Notes",
        "NOT SAVED: Private Notes last this run only", "NOT SAVED")
    , (tui "Contacts/Blocked.hs", "\"Not verified, not a contact: unblocked \"",
        "Not verified, not a contact: unblocked 3dcd13aa", "Not verified")
    , ("src/UmbraVox/App/Capabilities.hs", "\"Messages are NOT SAVED (live only)",
        "Messages are NOT SAVED (live only): no storage settings in this build", "NOT SAVED") ]
  where
    tui = ("src/UmbraVox/TUI/" ++)
    waits = "Waiting for their app to confirm"

testStatusMessages :: IO Bool
testStatusMessages = do
    let privacy = "REQUESTS: CARD \x00B7 DHT OFF \x00B7 LAN OFF \x00B7 IN OFF"
        tags = statusBarTags True False True privacy 1 0
        line w msg = statusBarText w (' ' : msg) tags
        long = "Accepted 3dcd13aa as a contact (UNVERIFIED); 0 held message(s) shown; "
            ++ "compare the fingerprint to verify"
    a <- assertEq "a message too long for any tags gets all the room beside the privacy tag" (True, True)
        (take 80 long `isInfixOf` line 132 long, privacy `isInfixOf` line 132 long)
    accept <- forM [80, 100, 132] $ \w -> do
        let l = line w "UNVERIFIED: compare fingerprint"
        assertEq ("the accept message at " ++ show w) (True, True, w)
            ("UNVERIFIED: compare fingerprint" `isInfixOf` l, privacy `isInfixOf` l, displayWidth l)
    missing <- forM safetyMessages $ \(file, words', msg, warning) -> do
        source <- readFile file
        pure [ (file, msg) | not (words' `isInfixOf` source && warning `isInfixOf` line 80 msg) ]
    b <- assertEq "every warning shows at 80 columns, in the words of its source" [] (concat missing)
    pure (and (a : b : accept))

-- | A click must hit the row drawn there: on every Settings tab, at every
-- scroll offset, the screen row and the line the click resolves to agree.
testSettingsRows :: IO Bool
testSettingsRows = do
    st <- base
    writeIORef (asDialogMode st) (Just DlgSettings)
    results <- forM [ (s, t) | s <- [(24, 80), (16, 80)], t <- [0 .. length settingsTabs - 1] ] $
        \(size@(rows, cols), tab) -> do
            writeIORef (asDialogTab st) tab
            raw <- settingsOverlayLines st
            let lay = calcLayout rows cols
            wrong <- forM [0 .. length raw] $ \off -> do
                let v = dialogView lay raw off
                    (r0, c0, w, h) = dvBox v
                sc <- if rows >= 24 then Just <$> (writeIORef (asDialogScroll st) off >> shot st size)
                                    else pure Nothing
                pure [ r | r <- [r0 + 1 .. r0 + h - 2]
                         , Just (_, hit) <- [viewRowAt v r (c0 + 3)]
                         , Just screen <- [sc]
                         , strip (textAt screen r (c0 + 2) (c0 + w - 3)) /= strip hit ]
            assertEq (show size ++ " tab " ++ show tab ++ ": clicks and drawing agree") [] (concat wrong)
    pure (and results)
  where
    strip = filter (not . isSpace)

-- | A click on a tab of the tab row and on an option drawn in a scrolled
-- dialog acts for that row.
testSettingsClickScrolled :: IO Bool
testSettingsClickScrolled = do
    st <- base
    writeIORef (asDialogMode st) (Just DlgSettings)
    writeIORef (asDialogTab st) 0
    let size = (24, 80)
    before <- shot st size
    let at needle sc = fromMaybe (0, 0) $ listToMaybe
            [ (r, c) | (r, l) <- zip [1 ..] (screenLines size sc), Just c <- [findAt needle l] ]
        findAt n l = lookup True [ (n `isPrefixOf'` drop i l, i + 1) | i <- [0 .. length l - 1] ]
        isPrefixOf' n s = take (length n) s == n
        (tr, tc) = at "[Security]" before
    handleNormal st (KeyMouseLeft tr (tc + 1))
    tab <- readIORef (asDialogTab st)
    a <- assertEq "a click on a tab selects it" ("Security" :: String) (settingsTabName (settingsTabAt tab))
    writeIORef (asDialogTab st) 0
    again <- shot st size
    let (pr, pc) = at "1. " again
    handleNormal st (KeyMouseLeft pr (pc + 3))
    dlg <- readIORef (asDialogMode st)
    b <- assertEq "a click on the option row drawn acts for it" True
        (case dlg of Just (DlgPrompt _ _) -> True; _ -> False)
    pure (a && b)
  where
    settingsTabName t = case t of
        TabSimple -> "Simple"
        TabSecurity -> "Security"
        _ -> "other"

-- | F1 to F5 menus at 80x24: every entry is drawn whole.
testMenus :: IO Bool
testMenus = do
    st <- base
    results <- forM [minBound .. maxBound :: MenuTab] $ \tab -> do
        writeIORef (asMenuOpen st) (Just tab)
        sc <- shot st (24, 80)
        let ls = screenLines (24, 80) sc
            missing = [ l | l <- menuTabItems tab, tab /= MenuQuit, not (any (l `isInfixOf`) ls) ]
        assertEq (show tab ++ ": every menu entry is on the screen") [] missing
    pure (and results)

-- | Find Nearby (off and on), Network Diagnostics and Privacy and
-- Connectivity at 80x24: every button is reached by the keys and drawn
-- where a click finds it, and every Privacy row is clickable where drawn.
testNewScreens :: IO Bool
testNewScreens = do
    st <- base
    let size = (24, 80)
        lay = calcLayout 24 80
    modals <- forM [ (CmdFindNearby, False), (CmdFindNearby, True), (CmdOpenDiagnostics, False) ] $
        \(cmd, on) -> do
            writeIORef (cfgMDNSEnabled (asConfig st)) on
            runRuntimeCommand st cmd
            opened <- readIORef (asDialogMode st)
            case opened of
                Just (DlgModal m) -> do
                    let labels = "Close" : map fst (mdActions m)
                    reached <- forM labels $ \label -> do
                        handleDialog st KeyTab
                        sc <- shot st size
                        scroll <- readIORef (asDialogScroll st)
                        now <- readIORef (asDialogMode st)
                        let rows = screenLines size sc
                            mark = "*[ " ++ label ++ " ]*"
                            view = dialogView lay (maybe [] modalRows now) scroll
                            hits = [ found | (r, l) <- zip [1 ..] rows, Just c <- [column mark l]
                                           , Just (_, found) <- [viewButtonAt view r (c + 3)] ]
                        pure (label, hits)
                    assertEq (mdTitle m ++ ": each button is selected, drawn and clickable")
                        [ (l, [l]) | l <- labels ] reached
                _ -> assertEq "a dialog opened" True False
    writeIORef (asDialogMode st) (Just DlgPrivacy)
    raw <- privacyOverlayLines st
    keys <- forM [0 .. length raw] $ \off -> do
        writeIORef (asDialogScroll st) off
        sc <- shot st size
        let view = dialogView lay raw off
            (r0, c0, w, h) = dvBox view
        pure [ (key, squeeze (textAt sc r (c0 + 2) (c0 + w - 3)) == squeeze hit)
             | r <- [r0 + 1 .. r0 + h - 2], Just (ix, hit) <- [viewRowAt view r (c0 + 3)]
             , Just key <- [privacyRowKey (raw !! ix)] ]
    let seen = concat keys
    p <- assertEq "every Privacy row is drawn where its click lands" (True, True)
        (all snd seen, all (\k -> k `elem` map fst seen) [ k | Just k <- map privacyRowKey raw ])
    pure (and modals && p)
  where
    squeeze = filter (not . isSpace)
    modalRows (DlgModal m) = modalLines m
    modalRows _ = []
    column needle l = lookup True [ (needle == take (length needle) (drop i l), i + 1) | i <- [0 .. length l - 1] ]
