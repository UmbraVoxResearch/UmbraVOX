-- SPDX-License-Identifier: Apache-2.0
-- | The covered screen and the full lock behind it (D25-07, D25-17,
-- D25-18): Ctrl+L covers and keeps everything running, the cover shows
-- nothing, the passphrase uncovers, C C does the full lock, and a
-- passphrase field is wiped when it is replaced or locked away.
module Test.TUI.Cover (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM, forM_, when)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import System.IO

import Test.TUI.Redraw (withStdinPipe, written)
import Test.TUI.Sim.Util
    (addTestSessionWithHistory, mkTestState, typedSecret)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.SecretField (secretText)
import UmbraVox.App.StartFlow (Flow(..))
import UmbraVox.App.Startup (installUnlockedStore)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Identity.Store (createIdentityStore)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Input (eventLoop, handleEvent)
import UmbraVox.TUI.PassphraseChange (openChangePassphrase)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeLock (lockApp)
import UmbraVox.TUI.Terminal (alternateScreen)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[cover] covered screen and full lock"
    and <$> sequence
        [ testCoverKeeps, testCoverShowsNothing, testPassphrase, testQuietKeys, testEraseKeys
        , testEraseKeyCancels, testLockedQuiet, testQuitKeys, testNoIdentity, testBackground
        , testLockWipes, testEventWipes, testFlowWipe, testWaits, testAlternateScreen ]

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
    a <- assertEq "nothing late reaches the cover" ([], Nothing) (leaks out, dlg)
    type_ st "abc"
    b <- assertEq "the field still takes the typing" True . isInfixOf "\x25CF\x25CF\x25CF" =<< screen st
    pure (a && b)

testLockWipes :: IO Bool
testLockWipes = withCovered "lockwipe" $ \st _ -> do
    writeIORef (asDialogMode st) (Just (DlgPassphrase "Current passphrase" (\_ -> pure True)))
    handleEvent st (KeyPaste "typed-secret")
    lockApp st
    assertEq "lockApp from elsewhere wipes the open field" "" =<< typedSecret st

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
testAlternateScreen = do
    out <- written (alternateScreen (pure ()))
    assertEq "the app's screen is the alternate one, left again afterwards" (True, True)
        ("\ESC[?1049h" `isInfixOf` out, "\ESC[?1049l" `isInfixOf` out)
