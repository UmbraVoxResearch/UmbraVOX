-- SPDX-License-Identifier: Apache-2.0
-- | The covered screen and the full lock behind it (D25-07, D25-17,
-- D25-18): Ctrl+L covers and keeps everything running, the cover shows
-- nothing, the passphrase uncovers, C C does the full lock, and a
-- passphrase field is wiped when it is replaced or locked away.
module Test.TUI.Cover (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, forM, forM_, when)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, nub, tails)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import System.IO
import System.Timeout (timeout)

import Test.TUI.Redraw (withStdinPipe, written)
import Test.TUI.Sim.Util
    (addTestSessionWithHistory, mkTestState, typedSecret)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Cover (Cover(..), Timer(..), WayOn(..), armTimer, newCover, timedOut)
import UmbraVox.App.LockPrefs
import UmbraVox.App.Switches (loadSwitches)
import UmbraVox.App.TitleChats (noteArrival, noteChatRead, setTitleWanted, unreadChats)
import UmbraVox.App.TitleSign
import UmbraVox.App.Options (Options(..), currentOptions, parseConfigText, setOptions)
import UmbraVox.App.Screensaver
import UmbraVox.App.SecretField (secretText)
import UmbraVox.App.StartFlow (Flow(..))
import UmbraVox.App.Startup (installUnlockedStore)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Identity.Store
    (createIdentityStore, identityStoreSetSettings, identityStoreSetting)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..))
import UmbraVox.Protocol.Handshake (genIdentity, handshakeInitiator, handshakeResponderOpen)
import UmbraVox.TUI.Actions.Session (addRequestSession, addSessionFor, sendCurrentMessage)
import UmbraVox.TUI.Dialog (SettingsTab(..), settingsTabs)
import UmbraVox.TUI.LockPrefs (toggleDeleteFree)
import UmbraVox.TUI.TitleTick (markRead, titleTick)
import UmbraVox.TUI.Input (eventLoop, handleEvent, pasteSource, readPasteWith)
import UmbraVox.TUI.PassphraseChange (openChangePassphrase)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeLock (lockApp, resetIdentityKey)
import UmbraVox.TUI.Terminal (withRawMode)
import UmbraVox.TUI.Cover (Hooks(..), coverExpire, coverNow)
import UmbraVox.TUI.IdentityWarning (raiseIdentityWarning)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[cover] covered screen and full lock"
    and <$> sequence
        [ testCoverKeeps, testCoverShowsNothing, testPassphrase, testQuietKeys, testEraseKeys
        , testEraseKeyCancels, testLockedQuiet, testQuitKeys, testNoIdentity, testBackground
        , testLockWipes, testEventWipes, testFlowWipe, testWaits, testAlternateScreen
        , testButtons, testResetWaits, testSaverPure, testSaverScreen, testPlainLooks, testArrived
        , testMinutes, testTimerPure, testTimerErases, testTimerInLoop, testTimerDefaultOff
        , testPrefsScreen, testSignLook, testHeldRequest, testDeleteFree, testNoConfig
        , testTitlePure, testTitleClient, testTitleSetting, testTitleKey, testListStar
        , testWarningSurvivesCover, testUnfinishedSequences, testEndlessPaste, testClipboardCleared ]

peerName, secretWords, draft :: String
peerName = "Zebedee-peer"
secretWords = "secret-message-text"
draft = "unsent-draft-text"

-- | A state with an unlocked store, one chat and a draft.
withCovered :: String -> (AppState -> String -> IO Bool) -> IO Bool
withCovered name test = do
    st <- mkTestState
    ik <- genIdentity
    tmp <- getProjectTmpDir
    let dir = tmp </> "cover"
        path = dir </> (name ++ ".store")
        pass = "cover passphrase " ++ name
    createDirectoryIfMissing True dir
    exists <- doesFileExist path
    when exists (removeFile path)
    pw <- fromByteString (strToBS pass)
    made <- createIdentityStore path pw ik
    saved <- currentOptions
    case made of
        Left _ -> putStrLn "  FAIL: cover test setup: no store" >> pure False
        Right store -> do
            _ <- installUnlockedStore (asConfig st) store
            setOptions saved { optIdentityStore = Just path, optPassphraseFile = Nothing }
            fill st
            test st pass `finally` setOptions saved

fill :: AppState -> IO ()
fill st = do
    _ <- addTestSessionWithHistory (asConfig st) peerName [secretWords]
    writeIORef (asFocus st) ChatPane
    writeIORef (asTermSize st) (24, 80)
    writeIORef (asInputBuf st) draft
    writeIORef (asStatusMsg st) "STATUS-MARK"

screen :: AppState -> IO String
screen st = written (render st)

type_ :: AppState -> String -> IO ()
type_ st = mapM_ (handleEvent st . KeyChar)

locked :: AppState -> IO Bool
locked st = readIORef (cfgLocked (asConfig st))

private :: [String]
private = [peerName, secretWords, draft, "STATUS-MARK", "testuser"]

leaks :: String -> [String]
leaks out = [ w | w <- private, w `isInfixOf` out ]

testCoverKeeps :: IO Bool
testCoverKeeps = withCovered "keeps" $ \st _ -> do
    handleEvent st KeyCtrlL
    l <- locked st
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    buf <- readIORef (asInputBuf st)
    assertEq "Ctrl+L: not locked, the chat and the draft stay" (False, 1, draft) (l, n, buf)

testCoverShowsNothing :: IO Bool
testCoverShowsNothing = and <$> forM [(24, 80), (10, 40)] (\size ->
    withCovered ("shows" ++ show (fst size)) $ \st _ -> do
        writeIORef (asTermSize st) size
        _ <- screen st
        handleEvent st KeyCtrlL
        first <- screen st
        a <- assertEq (show size ++ ": nothing private on the cover") [] (leaks first)
        b <- assertEq (show size ++ ": screen and scrollback cleared") (True, True)
            ("\ESC[3J" `isInfixOf` first, "\ESC[2J" `isInfixOf` first)
        c <- assertEq (show size ++ ": no hint before a key") False ("unlock" `isInfixOf` first)
        handleEvent st (KeyChar 'z')
        hint <- screen st
        d <- assertEq (show size ++ ": a key shows the hint, nothing else") (True, [])
            ("Enter: unlock   C C: erase" `isInfixOf` hint, leaks hint)
        pure (and [a, b, c, d]))

testPassphrase :: IO Bool
testPassphrase = withCovered "pass" $ \st pass -> do
    handleEvent st KeyCtrlL
    handleEvent st KeyEnter
    type_ st "nope"
    dots <- screen st
    a <- assertEq "dots, not the text" (True, False) ("\x25CF" `isInfixOf` dots, "nope" `isInfixOf` dots)
    handleEvent st KeyEnter
    wrong <- screen st
    b <- assertEq "wrong: said, still covered, nothing shown" (True, [], False)
        . (\l -> ("Wrong passphrase" `isInfixOf` wrong, leaks wrong, l)) =<< locked st
    type_ st pass
    handleEvent st KeyEnter
    open <- screen st
    c <- assertEq "right: the chat is back" True (peerName `isInfixOf` open)
    d <- assertEq "the draft is back" draft =<< readIORef (asInputBuf st)
    pure (and [a, b, c, d])

-- | Run the event loop while @drive@ types bytes into it.
looping :: AppState -> ((String -> IO ()) -> IO ()) -> IO ()
looping st drive = withStdinPipe $ \w -> do
    _ <- written $ do
        over <- newEmptyMVar
        _ <- forkIO (eventLoop st `finally` putMVar over ())
        drive (\s -> hPutStr w s >> hFlush w)
        writeIORef (asRunning st) False
        hPutStr w "z" >> hFlush w
        takeMVar over
    pure ()

pause :: Int -> IO ()
pause ms = threadDelay (ms * 1000)

testQuietKeys :: IO Bool
testQuietKeys = withCovered "quiet" $ \st _ -> do
    handleEvent st KeyCtrlL
    mapM_ (handleEvent st) [KeyChar 'q', KeyCtrlD, KeyCtrlC, KeyCtrlN, KeyTab, KeyF5, KeyMouseLeft 12 40]
    up <- readIORef (asRunning st)
    out <- screen st
    l <- locked st
    assertEq "q, Ctrl+D and the rest do nothing" (True, False, []) (up, l, leaks out)

testEraseKeys :: IO Bool
testEraseKeys = withCovered "erase" $ \st _ -> do
    seen <- newEmptyMVar
    looping st $ \send -> do
        send "\x0c"
        pause 200
        send "c"
        send "c"
        pause 300
        early <- locked st
        pause 900
        late <- locked st
        _ <- forkIO (putMVar seen (early, late))
        pure ()
    got <- takeMVar seen
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    a <- assertEq "C C: not at once, after the quiet time the full lock" ((False, True), 0) (got, n)
    -- The loop drew it already: draw it again, whole.
    writeIORef (asLastRenderToken st) Nothing
    writeIORef (asDrawn st) Nothing
    out <- screen st
    b <- assertEq "the screen says what is gone and offers unlock" (True, True, [])
        ("are gone" `isInfixOf` out, "unlock with the passphrase" `isInfixOf` out
        , leaks out `without` "STATUS-MARK")
    pure (a && b)
  where
    without xs x = filter (/= x) xs

testEraseKeyCancels :: IO Bool
testEraseKeyCancels = do
    let cases =
            [ ("c x c", ["c", "x", "c"]), ("pasted cc", ["\ESC[200~cc\ESC[201~"])
            , ("accordion", ["accordion"]), ("a byte after C C", ["c", "c", "\ESC[A"])
            , ("a third C", ["ccc"]), ("Ctrl+C twice", ["\ETX\ETX"]) ]
    and <$> forM (zip [0 :: Int ..] cases) (\(i, (name, sends)) ->
        withCovered ("cancel" ++ show i) $ \st _ -> do
            seen <- newEmptyMVar
            looping st $ \send -> do
                send "\x0c"
                pause 200
                forM_ sends $ \s -> send s >> pause 100
                pause 1100
                l <- locked st
                _ <- forkIO (putMVar seen l)
                pure ()
            l <- takeMVar seen
            assertEq (name ++ " does not erase") False l)

testLockedQuiet :: IO Bool
testLockedQuiet = withCovered "after" $ \st pass -> do
    seen <- newEmptyMVar
    looping st $ \send -> do
        send "\x0c"
        pause 200
        send "cc"
        pause 1100
        send ("\r" ++ pass ++ "\r")
        pause 300
        early <- locked st
        pause 1000
        send "q"
        pause 100
        up <- readIORef (asRunning st)
        send ("\r" ++ pass ++ "\r")
        pause 1500
        l <- locked st
        _ <- forkIO (putMVar seen (early, up, l))
        pure ()
    got <- takeMVar seen
    assertEq "a second of no input, q does not quit, Enter and the passphrase unlock"
        (True, True, False) got

testQuitKeys :: IO Bool
testQuitKeys = withCovered "quit" $ \st _ -> do
    handleEvent st KeyCtrlL
    handleEvent st KeyCtrlQ
    up <- readIORef (asRunning st)
    dlg <- readIORef (asDialogMode st)
    assertEq "Ctrl+Q on the cover quits at once, no question" (False, Nothing) (up, dlg)

testNoIdentity :: IO Bool
testNoIdentity = do
    st <- mkTestState
    fill st
    handleEvent st KeyCtrlL
    asked <- screen st
    a <- assertEq "without a saved identity: the question comes first" True ("Erase and quit" `isInfixOf` asked)
    mapM_ (handleEvent st) [KeyTab, KeyTab, KeyEnter]
    cover <- screen st
    b <- assertEq "then the cover" [] (leaks cover)
    mapM_ (handleEvent st) [KeyEnter, KeyChar 'x', KeyEscape]
    stays <- screen st
    c <- assertEq "no key uncovers it; only erase and quit is offered" ([], True)
        (leaks stays, "C C: erase and quit" `isInfixOf` stays)
    seen <- newEmptyMVar
    looping st $ \send -> do
        send "cc"
        pause 1300
        up <- readIORef (asRunning st)
        _ <- forkIO (putMVar seen up)
        pure ()
    up <- takeMVar seen
    d <- assertEq "C C ends the program" False up
    pure (and [a, b, c, d])

testBackground :: IO Bool
testBackground = withCovered "background" $ \st _ -> do
    handleEvent st KeyCtrlL
    handleEvent st KeyEnter
    _ <- screen st
    applyRuntimeEvents st
        [ EventSetStatus ("late " ++ peerName)
        , EventSetDialog (Just (DlgPrompt peerName (\_ -> pure ()))) ]
    sid <- Map.keys <$> readIORef (cfgSessions (asConfig st))
    rows <- readIORef (cfgSessions (asConfig st))
    forM_ sid $ \s -> mapM_ (\si -> modifyIORef' (siHistory si) (peerEntry "2" secretWords :))
        (Map.lookup s rows)
    writeIORef (asTermSize st) (30, 90)
    out <- screen st
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    a <- assertEq "nothing late reaches the cover" ([], Nothing, "") (leaks out, dlg, status)
    type_ st "abc"
    b <- assertEq "the field still takes the typing" True . isInfixOf "\x25CF\x25CF\x25CF" =<< screen st
    pure (a && b)

testLockWipes :: IO Bool
testLockWipes = withCovered "lockwipe" $ \st _ -> do
    writeIORef (asDialogMode st) (Just (DlgPassphrase "Current passphrase" (\_ -> pure True)))
    handleEvent st (KeyPaste "typed-secret")
    held <- seField . euSecret <$> readIORef (asEdit st)
    lockApp st
    a <- assertEq "lockApp from elsewhere empties the open field" "" =<< typedSecret st
    zeroed <- maybe (pure False) (fmap (all (== '\0')) . secretText) held
    b <- assertEq "and its buffer is zeroed" True zeroed
    pure (a && b)

testEventWipes :: IO Bool
testEventWipes = withCovered "eventwipe" $ \st _ -> do
    writeIORef (asDialogMode st) (Just (DlgPassphrase "Current passphrase" (\_ -> pure True)))
    handleEvent st (KeyPaste "typed-secret")
    applyRuntimeEvents st [EventSetDialog (Just DlgHelp)]
    assertEq "a dialog from another thread wipes the field" "" =<< typedSecret st

testFlowWipe :: IO Bool
testFlowWipe = do
    a <- flowWiped "flowcover" "covering" (\st -> handleEvent st KeyCtrlL)
    b <- flowWiped "flowlock" "lockApp from elsewhere" lockApp
    pure (a && b)

flowWiped :: String -> String -> (AppState -> IO ()) -> IO Bool
flowWiped name what leave = withCovered name $ \st pass -> do
    openChangePassphrase st
    handleEvent st (KeyPaste pass)
    handleEvent st KeyEnter
    readIORef (asDialogMode st) >>= \m -> case m of
        Just (DlgFlow _ ref) -> do
            mapM_ (handleEvent st) [KeyTab, KeyEnter, KeyPaste "new typed secret"]
            before <- secretText . flPass =<< readIORef ref
            a <- assertEq (what ++ ": the flow holds the typing") "new typed secret" before
            leave st
            after <- secretText . flPass =<< readIORef ref
            b <- assertEq (what ++ " wipes it") True (all (== '\0') after)
            c <- assertEq (what ++ " closes the dialog") Nothing =<< readIORef (asDialogMode st)
            pure (a && b && c)
        _ -> assertEq "the flow opens" True False

testWaits :: IO Bool
testWaits = withCovered "waits" $ \st pass -> do
    handleEvent st KeyCtrlL
    handleEvent st KeyEnter
    forM_ [1 :: Int .. 3] $ \_ -> type_ st "bad" >> handleEvent st KeyEnter
    said <- screen st
    a <- assertEq "after three misses a wait is shown" True ("Wait 1 s" `isInfixOf` said)
    type_ st pass
    handleEvent st KeyEnter
    b <- assertEq "nothing is taken during the wait; nothing is erased" (False, True)
        . (\(l, s) -> (l, not (peerName `isInfixOf` s))) =<< ((,) <$> locked st <*> screen st)
    pause 1200
    type_ st pass
    handleEvent st KeyEnter
    c <- assertEq "after it, the right one uncovers" True . isInfixOf peerName =<< screen st
    pure (a && b && c)

testAlternateScreen :: IO Bool
testAlternateScreen = withStdinPipe $ \_ -> do
    -- Every screen of the app is made by withRawMode.
    out <- written (() <$ (try (withRawMode (putStr "INSIDE")) :: IO (Either SomeException ())))
    let at needle = length (takeWhile (not . (needle `isPrefixOf`)) (tails out))
    assertEq "the app draws on the alternate screen and leaves it again" (True, True)
        ( at "\ESC[?1049h" < at "INSIDE", at "INSIDE" < at "\ESC[?1049l" && at "\ESC[?1049l" < length out )

-- Looks and time (D25-10, D25-19, D25-45) -----------------------------------

-- | Where @needle@ was last drawn: row and column.
located :: String -> String -> Maybe (Int, Int)
located out needle = lastOf [ p | chunk <- chunks (noColours out), Just p <- [at chunk] ]
  where
    -- A colour code moves nothing: the text after it stands where it was.
    noColours ('\ESC' : '[' : rest)
        | (_, 'm' : more) <- span (\ch -> isDigit ch || ch == ';') rest = noColours more
    noColours (c : more) = c : noColours more
    noColours [] = []
    lastOf [] = Nothing
    lastOf xs = Just (last xs)
    chunks str = case breakOn "\ESC[" str of
        (a, Nothing) -> [a]
        (a, Just rest) -> a : chunks rest
    breakOn mark str = go "" str
      where
        go acc rest
            | mark `isPrefixOf` rest = (reverse acc, Just (drop (length mark) rest))
            | (c : more) <- rest = go (c : acc) more
            | otherwise = (reverse acc, Nothing)
    at chunk = do
        (row, ';' : rest) <- pure (span isDigit chunk)
        (col, 'H' : text) <- pure (span isDigit rest)
        before <- prefixBefore needle text
        if null row || null col then Nothing else Just (read row, read col + before)
    prefixBefore n = go (0 :: Int)
      where
        go k t | n `isPrefixOf` t = Just k
        go _ [] = Nothing
        go k (_ : t) = go (k + 1) t

-- | Draw the whole screen again and give it.
redraw :: AppState -> IO String
redraw st = do
    writeIORef (asLastRenderToken st) Nothing
    writeIORef (asDrawn st) Nothing
    screen st

clickOn :: AppState -> String -> IO Bool
clickOn st label = do
    out <- redraw st
    case located out label of
        Just (row, col) -> handleEvent st (KeyMouseLeft row (col + 2)) >> pure True
        Nothing -> pure False

buttonsShown :: String -> [Bool]
buttonsShown out = [ b `isInfixOf` out | b <- ["[ Show ]", "[ Unlock ]", "[ Back ]"] ]

testButtons :: IO Bool
testButtons = withCovered "buttons" $ \st pass -> do
    handleEvent st KeyCtrlL
    handleEvent st (KeyChar 'z')
    closed <- redraw st
    a <- assertEq "no button while the field is closed" [False, False, False] (buttonsShown closed)
    handleEvent st KeyEnter
    open <- redraw st
    b <- assertEq "the three buttons with the field" [True, True, True] (buttonsShown open)
    type_ st "shown-text"
    _ <- clickOn st "[ Show ]"
    shown <- redraw st
    c <- assertEq "Show shows, and reads Hide" (True, True)
        ("shown-text" `isInfixOf` shown, "[ Hide ]" `isInfixOf` shown)
    _ <- clickOn st "[ Back ]"
    back <- redraw st
    d <- assertEq "Back closes the field" [False, False, False] (buttonsShown back)
    handleEvent st KeyEnter
    type_ st pass
    _ <- clickOn st "[ Unlock ]"
    e <- assertEq "Unlock uncovers" True . isInfixOf peerName =<< redraw st
    pure (and [a, b, c, d, e])

testResetWaits :: IO Bool
testResetWaits = withCovered "resetwait" $ \st pass -> do
    let ask = runRuntimeCommand st CmdOpenRegenKey
        give p = handleEvent st (KeyPaste p) >> handleEvent st KeyEnter
    ask
    forM_ [1 :: Int .. 3] $ \_ -> give "bad"
    give pass
    dlg <- readIORef (asDialogMode st)
    said <- readIORef (asStatusMsg st)
    a <- assertEq "after three misses the right one waits too" (False, True)
        (dlg == Just DlgRegenKey, "wait" `isInfixOf` said)
    handleEvent st KeyEscape
    handleEvent st KeyCtrlL
    handleEvent st KeyEnter
    b <- assertEq "the cover shares the wait" True . isInfixOf "Wait " =<< redraw st
    pause 1200
    handleEvent st KeyEscape
    writeIORef (asCover st) noCover
    ask
    give pass
    c <- assertEq "after it, the right one opens the reset dialog" (Just DlgRegenKey)
        =<< readIORef (asDialogMode st)
    pure (a && b && c)

testSaverPure :: IO Bool
testSaverPure = do
    let sizes = [(24, 80), (10, 40), (2, 5), (1, 1), (60, 200)]
        inside width (rows, cols) (r, c) = r >= 1 && r <= max 1 (rows - 1)
            && c >= 1 && c <= max 1 (cols - width)
    a <- assertEq "the word stays on the screen, off the hint row" []
        [ (width, size, p) | width <- map length [saverWord, saverSign], size <- sizes, n <- [0 .. 200]
        , let p = saverAt 7 n width size, not (inside width size p) ]
    b <- assertEq "it moves" True (length (nub [ saverAt 7 n 8 (24, 80) | n <- [0 .. 20] ]) > 10)
    c <- assertEq "another seed, other places" True
        (map (\n -> saverAt 7 n 8 (24, 80)) [0 .. 9] /= map (\n -> saverAt 8 n 8 (24, 80)) [0 .. 9])
    d <- assertEq "a step every three seconds" [0, 0, 1, 2] (map saverStep [0, 2.9, 3, 6.5])
    pure (and [a, b, c, d])

-- | Move the start of the cover @s@ seconds into the past.
age :: AppState -> Double -> IO ()
age st s = modifyIORef' (asCover st) $ \u -> u
    { cuSince = cuSince u - s
    , cuCover = fmap (\c -> c { cvTimer = fmap back (cvTimer c) }) (cuCover u) }
  where
    back t = t { tmMono = tmMono t - s, tmWall = tmWall t - s }

testSaverScreen :: IO Bool
testSaverScreen = and <$> forM [((24, 80), False), ((10, 40), False), ((24, 80), True)] (\(size, ascii) ->
    withCovered ("saver" ++ show (fst size) ++ show ascii) $ \st _ -> do
        opts <- currentOptions
        setOptions opts { optAscii = Just ascii }
        writeIORef (asTermSize st) size
        handleEvent st KeyCtrlL
        first <- screen st
        a <- assertEq (show size ++ ": the word, nothing private") (True, [])
            (saverWord `isInfixOf` first, leaks first)
        positions <- forM [1 :: Int .. 6] $ \_ -> do
            age st 3
            out <- screen st
            pure (out, located out saverWord)
        b <- assertEq (show size ++ ": each step under 100 bytes, no clearing") []
            [ length o | (o, _) <- positions, length o >= 100 || "\ESC[2J" `isInfixOf` o ]
        c <- assertEq (show size ++ ": it moves") True (length (nub (map snd positions)) > 1)
        d <- assertEq (show size ++ ": plain ASCII") True (all (all ((< 128) . fromEnum) . fst) positions)
        still <- screen st
        e <- assertEq (show size ++ ": nothing between steps") "" still
        pure (and [a, b, c, d, e]))

setPref :: AppState -> String -> String -> IO ()
setPref st key value = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    forM_ mStore $ \store -> identityStoreSetSettings store [(key, Just (strToBS value))]

getPref :: AppState -> String -> IO (Maybe String)
getPref st key = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    maybe (pure Nothing) (\s -> fmap (map (toEnum . fromIntegral) . BS.unpack)
        <$> identityStoreSetting s key) mStore

newLine :: String
newLine = "There are new messages."

testPlainLooks :: IO Bool
testPlainLooks = and <$> forM [("plain", False), ("news", True)] (\(look, news) ->
    withCovered ("look-" ++ look) $ \st _ -> do
        setPref st lookKey look
        writeIORef (cfgArrived (asConfig st)) True
        handleEvent st KeyCtrlL
        first <- redraw st
        a <- assertEq (look ++ ": no word; what arrived before covering does not count")
            (False, False) (saverWord `isInfixOf` first, newLine `isInfixOf` first)
        applyRuntimeEvents st [EventSetStatus "x", EventSetDialog (Just DlgHelp)]
        writeIORef (cfgArrived (asConfig st)) True
        later <- redraw st
        b <- assertEq (look ++ ": the line only with that look") (news, [])
            (newLine `isInfixOf` later, leaks later)
        pure (a && b))

-- | A message over a loopback pair to a covered client.
testArrived :: IO Bool
testArrived = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    (la, lb) <- newLoopbackPair "cover-arrived"
    bobDone <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen (AnyTransport lb) bobIk (const (pure True)) >>= putMVar bobDone)
    mA <- timeout 20000000 (handshakeInitiator (AnyTransport la) aliceIk)
    mB <- timeout 20000000 (takeMVar bobDone)
    case (mA, mB) of
        (Just aSession, Just bSession) -> do
            _ <- addSessionFor (asConfig bob) (AnyTransport lb) bSession "alice" Nothing
            _ <- addSessionFor (asConfig alice) (AnyTransport la) aSession "bob" Nothing
            writeIORef (asSelected alice) 0
            writeIORef (asInputBuf alice) "hello"
            sendCurrentMessage alice
            let wait n = do
                    ok <- readIORef (cfgArrived (asConfig bob))
                    if ok || n <= (0 :: Int) then pure ok else pause 50 >> wait (n - 1)
            a <- assertEq "a received message is noted" True =<< wait 200
            let marked n = do
                    ok <- not . Set.null . tsUnread <$> readIORef (cfgTitle (asConfig bob))
                    if ok || n <= (0 :: Int) then pure ok else pause 50 >> marked (n - 1)
            b <- assertEq "and marked for the window title" True =<< marked 200
            pure (a && b)
        _ -> assertEq "handshake over the loopback pair" True False

testMinutes :: IO Bool
testMinutes = assertEq "1 to 1440 whole minutes"
    [Just 1, Just 1440, Just 90, Nothing, Nothing, Nothing, Nothing, Nothing]
    (map parseMinutes ["1", "1440", " 90 ", "0", "1441", "5m", "-3", "99999999999999999999"])

testTimerPure :: IO Bool
testTimerPure = do
    let c = armTimer 100 1000 (Just 5) (newCover Passphrase)
    a <- assertEq "not before the time" False (timedOut 399 1299 c)
    b <- assertEq "due by the monotonic clock" True (timedOut 400 1000 c)
    d <- assertEq "due by the wall clock (suspend)" True (timedOut 101 1300 c)
    e <- assertEq "a wall clock set back does not delay" True (timedOut 400 0 c)
    f <- assertEq "off: never" False (timedOut 1e9 1e9 (armTimer 100 1000 Nothing (newCover Passphrase)))
    g <- assertEq "without a passphrase: never" False
        (timedOut 1e9 1e9 (armTimer 100 1000 (Just 5) (newCover EraseAndQuit)))
    pure (and [a, b, d, e, f, g])

testTimerErases :: IO Bool
testTimerErases = withCovered "timer" $ \st pass -> do
    setPref st eraseKey "5"
    handleEvent st KeyCtrlL
    handleEvent st KeyEnter
    age st 299
    forM_ [1 :: Int .. 2] $ \_ -> type_ st "bad" >> handleEvent st KeyEnter
    a <- assertEq "keys and misses do not erase early" False =<< locked st
    age st 2
    type_ st pass
    handleEvent st KeyEnter
    l <- locked st
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    b <- assertEq "keys and misses did not move it: the right passphrase too late erases" (True, 0) (l, n)
    pure (a && b)

testTimerInLoop :: IO Bool
testTimerInLoop = and <$> forM [False, True] (\typing ->
    withCovered ("loop" ++ show typing) $ \st _ -> do
        setPref st eraseKey "5"
        seen <- newEmptyMVar
        looping st $ \send -> do
            send "\x0c"
            pause 200
            age st 301
            forM_ [1 :: Int .. 8] $ \_ -> (when typing (send "x")) >> pause 100
            l <- locked st
            _ <- forkIO (putMVar seen l)
            pure ()
        l <- takeMVar seen
        assertEq ("the loop erases when due, typing " ++ show typing) True l)

testTimerDefaultOff :: IO Bool
testTimerDefaultOff = withCovered "off" $ \st pass -> do
    handleEvent st KeyCtrlL
    age st (100 * 86400)
    handleEvent st KeyEnter
    type_ st pass
    handleEvent st KeyEnter
    assertEq "off by default: it never erases by itself" False =<< locked st

currentModal :: AppState -> IO (Maybe Modal)
currentModal st = readIORef (asDialogMode st) >>= \m -> pure $ case m of
    Just (DlgModal modal) -> Just modal
    _ -> Nothing

chooseRow :: AppState -> Int -> IO ()
chooseRow st i = currentModal st >>= mapM_ (\m -> mapM_ snd (take 1 (drop i (mdRows m))))

press :: AppState -> String -> IO ()
press st label = currentModal st >>= mapM_ (\m -> sequence_ (lookup label (mdActions m)))

body :: AppState -> IO String
body st = maybe "" (unlines . mdBody) <$> currentModal st

openPreferences :: AppState -> IO ()
openPreferences st = applyRuntimeEvents st [EventSetDialogTab 0, EventSetDialog (Just DlgSettings)]

testPrefsScreen :: IO Bool
testPrefsScreen = withCovered "prefs" $ \st _ -> do
    openPreferences st
    listed <- redraw st
    simple <- assertEq "not on the Simple tab, and v does nothing there" (False, True)
        . (,) ("v. Lock screen" `isInfixOf` listed)
        =<< (handleEvent st (KeyChar 'v') >> ((== Just DlgSettings) <$> readIORef (asDialogMode st)))
    openSecurity st
    security <- redraw st
    a <- assertEq "the Security tab has the row" True ("v. Lock screen" `isInfixOf` security)
    clicked <- clickOn st "v. Lock screen"
    k <- assertEq "the row can be clicked" (True, Just "lock-prefs")
        . (,) clicked . fmap mdId =<< currentModal st
    openSecurity st
    handleEvent st (KeyChar 'v')
    first <- body st
    b <- assertEq "the defaults; the delete switch is off and says what it means" (True, True, True)
        ( "Moving name (UmbraVOX)" `isInfixOf` first
        , "Delete without the passphrase: Off" `isInfixOf` first
        , "can delete your identity" `isInfixOf` first )
    chooseRow st 0
    c <- assertEq "the look is stored; the sign comes after the name" (Just "sign") =<< getPref st lookKey
    later <- forM [1 :: Int .. 3] $ \_ -> chooseRow st 0 >> getPref st lookKey
    d <- assertEq "and goes round" [Just "plain", Just "news", Just "saver"] later
    chooseRow st 1
    press st "15"
    e <- assertEq "a listed time is stored" (Just "15") =<< getPref st eraseKey
    chooseRow st 1
    press st "Own number"
    type_ st "1441"
    handleEvent st KeyEnter
    f <- assertEq "out of range: the old one stays" (Just "15") =<< getPref st eraseKey
    openSecurity st
    handleEvent st (KeyChar 'v')
    chooseRow st 1
    press st "Own number"
    type_ st "42"
    handleEvent st KeyEnter
    g <- assertEq "an own number is stored and shown" (Just "42", True)
        =<< ((,) <$> getPref st eraseKey <*> (isInfixOf "42 minutes" <$> body st))
    chooseRow st 1
    press st "Off"
    h <- assertEq "off again" False . (== Just "42") =<< getPref st eraseKey
    none <- mkTestState
    openSecurity none
    without <- redraw none
    i <- assertEq "without a saved identity there is no row" False ("v. Lock screen" `isInfixOf` without)
    pure (and [simple, a, k, b, c, d, e, f, g, h, i])

openSecurity :: AppState -> IO ()
openSecurity st = applyRuntimeEvents st
    [ EventSetDialogTab (length (takeWhile (/= TabSecurity) settingsTabs)), EventSetDialog (Just DlgSettings) ]

testSignLook :: IO Bool
testSignLook = and <$> forM [(24, 80), (10, 40)] (\size ->
    withCovered ("sign" ++ show (fst size)) $ \st _ -> do
        writeIORef (asTermSize st) size
        setPref st lookKey "sign"
        handleEvent st KeyCtrlL
        stored <- getPref st lookKey
        first <- redraw st
        steps <- forM [1 :: Int .. 6] $ \_ -> age st 3 >> screen st
        let places = map (`located` saverSign) steps
        a <- assertEq (show size ++ ": the sign, read back from the store") (Just "sign", True)
            (stored, saverSign `isInfixOf` first)
        b <- assertEq (show size ++ ": it moves and stays on the screen") (True, True)
            ( length (nub places) > 1
            , and [ r >= 1 && r < fst size && c >= 1 && c + length saverSign <= snd size
                  | Just (r, c) <- places ] )
        handleEvent st KeyEnter
        open <- redraw st
        c <- assertEq (show size ++ ": the name is nowhere") []
            [ o | o <- first : open : steps, saverWord `isInfixOf` o ]
        pure (and [a, b, c]))

-- | A message held for a contact request is no new message.
testHeldRequest :: IO Bool
testHeldRequest = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    (la, lb) <- newLoopbackPair "cover-held"
    bobDone <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen (AnyTransport lb) bobIk (const (pure True)) >>= putMVar bobDone)
    mA <- timeout 20000000 (handshakeInitiator (AnyTransport la) aliceIk)
    mB <- timeout 20000000 (takeMVar bobDone)
    case (mA, mB) of
        (Just aSession, Just bSession) -> do
            _ <- addRequestSession (asConfig bob) (AnyTransport lb) bSession "alice"
                (PendingRequest (BS.replicate 32 7) (BS.replicate 32 8) "alice" 0 False False Nothing Nothing)
            _ <- addSessionFor (asConfig alice) (AnyTransport la) aSession "bob" Nothing
            writeIORef (asSelected alice) 0
            writeIORef (asInputBuf alice) "hello"
            sendCurrentMessage alice
            let held = readIORef (cfgRequests (asConfig bob))
                    >>= fmap (any (not . null)) . mapM (readIORef . siHistory . prSession) . Map.elems
                wait n = held >>= \ok -> if ok || n <= (0 :: Int) then pure ok else pause 50 >> wait (n - 1)
            got <- wait 200
            arrived <- readIORef (cfgArrived (asConfig bob))
            assertEq "the message is held and not noted as arrived" (True, False) (got, arrived)
        _ -> assertEq "handshake over the loopback pair" True False

testDeleteFree :: IO Bool
testDeleteFree = withCovered "free" $ \st pass -> do
    let stored = (== Just "on") <$> getPref st deleteFreeKey
        give p = handleEvent st (KeyPaste p) >> handleEvent st KeyEnter
    toggleDeleteFree st
    a <- assertEq "switching on asks first" False =<< stored
    give "bad"
    b <- assertEq "a wrong passphrase switches nothing on" False =<< stored
    toggleDeleteFree st
    give pass
    c <- assertEq "the right one does" True =<< stored
    toggleDeleteFree st
    let asking = readIORef (asDialogMode st) >>= \m -> pure $ case m of
            Just (DlgPassphrase _ _) -> True
            _ -> False
    d <- assertEq "off asks nothing" (False, False) =<< ((,) <$> stored <*> asking)
    toggleDeleteFree st
    give pass
    resetIdentityKey st
    e <- assertEq "Reset identity switches it off" False =<< stored
    pure (and [a, b, c, d, e])

testNoConfig :: IO Bool
testNoConfig = assertEq "the settings are no config option" [True, True, True]
    [ either (const True) (const False) (parseConfigText (key ++ " = 1")) | key <- [lookKey, eraseKey, deleteFreeKey] ]

-- Review fixes --------------------------------------------------------------

warningOpen :: AppState -> IO Bool
warningOpen st = maybe False (isPrefixOf "identity-" . mdId) <$> currentModal st

waiting :: AppState -> IO Int
waiting st = length <$> readIORef (cfgIdentityWarnings (asConfig st))

testWarningSurvivesCover :: IO Bool
testWarningSurvivesCover = and <$> forM
    [ ("Ctrl+L", \st -> handleEvent st KeyCtrlL), ("Ctrl+Q", \st -> handleEvent st KeyCtrlQ)
    , ("Lock screen", \st -> runRuntimeCommand st CmdLock) ] (\(what, leave) ->
    withCovered ("warned" ++ filter (/= ' ') what) $ \st pass -> do
        g <- readIORef (cfgLockGeneration (asConfig st))
        raiseIdentityWarning st g [Fingerprint (strToBS (replicate 32 'f'))] "192.0.2.7:1" Nothing
        a <- assertEq (what ++ ": the warning is open") True =<< warningOpen st
        leave st
        b <- assertEq (what ++ ": it stays waiting") 1 =<< waiting st
        covered <- screen st
        c <- assertEq (what ++ ": nothing of it on the cover") False ("192.0.2.7" `isInfixOf` covered)
        shown <- (/= Nothing) <$> coverNow st
        if shown
            then handleEvent st KeyEnter >> type_ st pass >> handleEvent st KeyEnter
            else handleEvent st KeyEscape
        d <- assertEq (what ++ ": and opens again") True =<< warningOpen st
        handleEvent st KeyEscape
        e <- assertEq (what ++ ": the user's own Esc dismisses it") (0, False)
            =<< ((,) <$> waiting st <*> warningOpen st)
        pure (and [a, b, c, d, e]))

-- | A sequence that never ends must not keep the timed erase waiting.
testUnfinishedSequences :: IO Bool
testUnfinishedSequences = and <$> forM (zip [0 :: Int ..] sequences) (\(i, begun) ->
    withCovered ("unfinished" ++ show i) $ \st _ -> do
        setPref st eraseKey "5"
        seen <- newEmptyMVar
        looping st $ \send -> do
            send "\x0c"
            pause 200
            send begun
            pause 200
            age st 301
            done <- waitUntil 60 (locked st)
            putMVar' seen done
        ok <- takeMVar seen
        assertEq ("after " ++ show begun ++ " the erase still comes") True ok)
  where
    sequences = ["\ESC[", "\ESCO", "\ESC[<0;1", "\ESC[1;", "\ESC[3", "\ESC[2", "\ESC[200~abc"]
    putMVar' v x = () <$ forkIO (putMVar v x)
    -- A tenth of a second a step.
    waitUntil :: Int -> IO Bool -> IO Bool
    waitUntil n done = done >>= \ok ->
        if ok || n == 0 then pure ok else pause 100 >> waitUntil (n - 1) done

-- | A paste that goes on without an end is given up at its limit.
testEndlessPaste :: IO Bool
testEndlessPaste = withStdinPipe $ \w -> do
    feeding <- forkIO (forever (hPutStr w "a" >> hFlush w >> pause 50))
    next <- pasteSource 500000
    got <- timeout 10000000 (readPasteWith next) `finally` killThread feeding
    assertEq "it ends, and nothing of it is used" (Just Nothing) got

clipboardEmptied :: String -> Bool
clipboardEmptied = isInfixOf "\ESC]52;c;\a"

copyOne :: AppState -> IO ()
copyOne st = do
    writeIORef (asInputBuf st) ""
    render st
    mapM_ (handleEvent st) [KeyShiftUp, KeyCtrlC]

testClipboardCleared :: IO Bool
testClipboardCleared = do
    let after name copying leave = withCovered ("clip" ++ name) $ \st _ -> do
            out <- written $ do
                when copying (copyOne st)
                leave st
            assertEq (name ++ ": the clipboard is emptied") copying (clipboardEmptied out)
        timed st = do
            setPref st eraseKey "5"
            handleEvent st KeyCtrlL
            age st 301
            _ <- coverExpire (Hooks (lockApp st) (\_ -> pure True) (pure ())) st
            pure ()
    a <- after "lock" True lockApp
    b <- after "unused" False lockApp
    c <- after "timed" True timed
    pure (and [a, b, c])

testTitlePure :: IO Bool
testTitlePure = do
    let new = arrivedIn (Left 1) (arrivedIn (Left 2) initialTitle)
        (on, first) = titleStep False new
        (_, same) = titleStep False on
        (_, covered) = titleStep True on
        (_, off) = titleStep False on { tsWanted = False }
        (_, one) = titleStep False (readChat (Left 1) on)
        (_, both) = titleStep False (readChat (Left 2) (readChat (Left 1) on))
    a <- assertEq "on once; off when covered or switched off; on until every chat is read"
        [signOn, "", signOff, signOff, "", signOff] [first, same, covered, off, one, both]
    b <- assertEq "no bell" False ('\a' `elem` (signOn ++ signOff))
    pure (a && b)

-- | A message arrived in the one chat: the sign, nothing else; the cover
-- takes it out, reading the chat too, and leaving the program as well.
testTitleClient :: IO Bool
testTitleClient = withCovered "title" $ \st _ -> do
    let cfg = asConfig st
        tick = written (titleTick st)
    sid <- maybe 0 fst . Map.lookupMin <$> readIORef (cfgSessions cfg)
    noteArrival cfg sid
    a <- assertEq "the sign, without name or text" signOn =<< tick
    writeIORef (asRunning st) False
    out <- written (eventLoop st)
    b <- assertEq "leaving the program restores the title" True (signOff `isInfixOf` out)
    _ <- tick
    handleEvent st KeyCtrlL
    markRead st
    c <- assertEq "nothing while covered" signOff =<< tick
    pure (a && b && c)

testTitleSetting :: IO Bool
testTitleSetting = withCovered "title-setting" $ \st _ -> do
    let cfg = asConfig st
    sid <- maybe 0 fst . Map.lookupMin <$> readIORef (cfgSessions cfg)
    noteArrival cfg sid
    markRead st
    a <- assertEq "a read chat: no sign" "" =<< written (titleTick st)
    runRuntimeCommand st CmdOpenSettings
    handleEvent st (KeyChar 't')
    noteArrival cfg sid
    b <- assertEq "switched off: no sign" "" =<< written (titleTick st)
    writeIORef (cfgTitle cfg) initialTitle
    _ <- loadSwitches cfg
    c <- assertEq "kept in the store" False . tsWanted =<< readIORef (cfgTitle cfg)
    handleEvent st (KeyChar 'n')
    d <- assertEq "Settings leads to the Connection page" "connection" =<< dialogId st
    pure (a && b && c && d)
  where
    dialogId st = readIORef (asDialogMode st) >>= \m -> pure $ case m of
        Just (DlgModal md) -> mdId md
        _ -> ""

-- | The star beside a chat with a new message, with the title sign switched
-- off too; gone once the chat is read, and nothing of it while covered.
testListStar :: IO Bool
testListStar = withCovered "list-star" $ \st _ -> do
    let cfg = asConfig st
        starred = (" * " `isInfixOf`) <$> (writeIORef (asLastRenderToken st) Nothing >> screen st)
    sid <- maybe 0 fst . Map.lookupMin <$> readIORef (cfgSessions cfg)
    setTitleWanted cfg False
    before <- starred
    noteArrival cfg sid
    arrived <- starred
    handleEvent st KeyCtrlL
    covered <- starred
    unread <- unreadChats cfg [sid]
    noteChatRead cfg sid
    gone <- unreadChats cfg [sid]
    assertEq "before, new message, covered; unread, then read" (False, True, False, [sid], [])
        (before, arrived, covered, unread, gone)

-- | A key taken by the event loop reads the chat in view.
testTitleKey :: IO Bool
testTitleKey = withCovered "title-key" $ \st _ -> do
    let cfg = asConfig st
        unread = Set.size . tsUnread <$> readIORef (cfgTitle cfg)
        readNow n = do
            left <- unread
            if left == 0 || n <= (0 :: Int) then pure left else pause 50 >> readNow (n - 1)
    sid <- maybe 0 fst . Map.lookupMin <$> readIORef (cfgSessions cfg)
    noteArrival cfg sid
    before <- unread
    seen <- newEmptyMVar
    looping st $ \send -> do
        send "x"
        left <- readNow 200
        _ <- forkIO (putMVar seen left)
        pure ()
    after <- takeMVar seen
    assertEq "unread before the key, read after it" (1, 0) (before, after)
