-- SPDX-License-Identifier: Apache-2.0
-- | Deleting everything (D25-08, D25-14): the question on the locked screen,
-- the passphrase, what is removed and what stays, the marker and the next
-- start.  Every test deletes only inside a folder it has made under the test
-- folder, and refuses to run when any path of the delete is outside it.
module Test.TUI.Erase (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Maybe (isJust)
import GHC.Clock (getMonotonicTime)
import System.Directory
    ( createDirectory, createDirectoryIfMissing, doesPathExist, listDirectory
    , makeAbsolute, removeFile )
import System.FilePath (addTrailingPathSeparator, (</>))
import System.IO (hClose, hFlush, hPutStr, openBinaryTempFile)
import System.Posix.Files (createLink, createSymbolicLink)

import Test.TUI.Redraw (withStdinPipe, written)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Cover (Asking(..), Cover(..), Phase(..))
import UmbraVox.App.Erase
import UmbraVox.App.InstanceLock (lockFiles, lockPaths)
import UmbraVox.App.LockPrefs (saveDeleteFree)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.RuntimeLog (logEvent, runtimeLoggingEnabled)
import UmbraVox.App.DurableFile (Steps(..), realSteps)
import Foreign.C.Error (Errno(..), eACCES, eDQUOT, eNOSPC)
import GHC.IO.Exception (IOErrorType(..), IOException(..))
import UmbraVox.App.Startup (installUnlockedStore)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Identity.Store (createIdentityStore, identityStoreSetSettings)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Cover (waitLeft)
import UmbraVox.TUI.Input (eventLoop, handleEvent)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[erase] delete everything"
    and <$> sequence
        [ testOffered, testWarning, testNo, testPassphrase, testFree, testFreeCancels
        , testHidden, testQuiet, testText, testScope, testSalt, testLinks, testStuck
        , testNothingRecreated, testFullDisk, testRestored, testFinish, testOtherStore, testStray, testNames ]

-- | A folder of this test alone and the options that point into it.
withFolder :: (FilePath -> IO Bool) -> IO Bool
withFolder test = do
    tmp <- getProjectTmpDir
    tag <- randomBytes 8
    base <- makeAbsolute (tmp </> "erase")
    let dir = base </> concatMap (show . fromEnum) (BS.unpack tag)
    createDirectoryIfMissing True dir
    saved <- currentOptions
    setOptions saved
        { optData = Just dir, optIdentityStore = Just (dir </> "identity.store")
        , optConfig = Nothing, optPassphraseFile = Just (dir </> "pass.txt") }
    test dir `finally` setOptions saved

-- | Refuse to delete when any path of the delete is outside @dir@.
guarded :: FilePath -> [FilePath] -> IO Bool -> IO Bool
guarded dir inUse act = do
    opts <- currentOptions
    t <- targetsFor opts (maybe "/" id (optIdentityStore opts)) inUse
    let all' = [ tgData t, tgStore t, tgConfig t ] ++ tgFiles t
        inside p = p == dir || addTrailingPathSeparator dir `isPrefixOf` p
        outside = filter (not . inside) all'
    if maybe False inside (optData opts) && null outside
        then act
        else assertEq "refused: a path is outside the test folder" [] outside

pass :: String
pass = "erase test passphrase"

-- | The files the program makes, and two that are not its own.
own, foreign' :: [FilePath]
own = [ "umbravox.db", "umbravox.db-wal", "umbravox.db.salt", "umbravox.db.pref", "umbravox.log"
      , "config", "shared/card-own-2027-01-08.png", "shared/card-0a1b2c3d-2027-01-08.txt" ]
foreign' = [ "pass.txt", "notes.txt", "shared/holiday.png", "sub/umbravox.db" ]

fill :: FilePath -> IO ()
fill dir = do
    createDirectoryIfMissing True (dir </> "shared")
    createDirectoryIfMissing True (dir </> "sub")
    forM_ (own ++ foreign') $ \f -> writeFile (dir </> f) "x"

there :: FilePath -> [FilePath] -> IO [FilePath]
there dir = fmap concat . mapM (\f -> (\e -> [ f | e ]) <$> doesPathExist (dir </> f))

-- | A client with an unlocked store in @dir@, a full set of files and the
-- full lock done through the cover.
withClient :: Bool -> (AppState -> FilePath -> IO Bool) -> IO Bool
withClient free test = withFolder $ \dir -> do
    st <- mkTestState
    let cfg = asConfig st
    writeIORef (cfgDBPath cfg) (dir </> "umbravox.db")
    writeIORef (cfgDebugLogPath cfg) (dir </> "umbravox.log")
    writeIORef (asTermSize st) (24, 80)
    ik <- genIdentity
    pw <- fromByteString (strToBS pass)
    made <- createIdentityStore (dir </> "identity.store") pw ik
    case made of
        Left e -> assertEq ("store: " ++ show e) True False
        Right store -> do
            _ <- installUnlockedStore cfg store
            fill dir
            _ <- if free then saveDeleteFree cfg True else pure (Right ())
            guarded dir [dir </> "umbravox.db", dir </> "umbravox.log"] $ do
                locked <- fullLockNow st
                if locked then test st dir else assertEq "the full lock came" True False

-- | Ctrl+L, C, C, and the event loop until the locked screen takes input.
-- The quiet time starts only when the lock has done its work; the screen says
-- locked before that, with no quiet time set yet.
fullLockNow :: AppState -> IO Bool
fullLockNow st = do
    handleEvent st KeyCtrlL
    handleEvent st (KeyChar 'c')
    handleEvent st (KeyChar 'c')
    loopUntil st $ do
        now <- getMonotonicTime
        c <- cuCover <$> readIORef (asCover st)
        pure (maybe False (\v -> cvPhase v == Locked && cvQuietUntil v > 0 && now >= cvQuietUntil v) c)

-- | Run the event loop until @done@, for at most ten seconds.
loopUntil :: AppState -> IO Bool -> IO Bool
loopUntil st done = fst <$> loopOutput st done

-- | 'loopUntil', and what was written.
loopOutput :: AppState -> IO Bool -> IO (Bool, String)
loopOutput st done = do
    result <- newEmptyMVar
    out <- withStdinPipe $ \w ->
        written $ do
            over <- newEmptyMVar
            _ <- forkIO (eventLoop st `finally` putMVar over ())
            ok <- waitFor done
            running <- readIORef (asRunning st)
            writeIORef (asRunning st) False
            hPutStr w "\ESC[I" >> hFlush w
            takeMVar over
            writeIORef (asRunning st) running
            putMVar result ok
    (,) <$> takeMVar result <*> pure out

-- | Ask @done@ again and again, for at most ten seconds.
waitFor :: IO Bool -> IO Bool
waitFor done = go (500 :: Int)
  where
    go n = done >>= \ok -> if ok || n == 0 then pure ok else threadDelay 20000 >> go (n - 1)

press :: AppState -> String -> IO ()
press st = mapM_ (handleEvent st . KeyChar)

asking :: AppState -> IO (Maybe (Asking, Bool))
asking st = fmap (\c -> (cvAsk c, cvPrompt c)) . cuCover <$> readIORef (asCover st)

screen :: AppState -> IO String
screen st = do
    writeIORef (asLastRenderToken st) Nothing
    writeIORef (asDrawn st) Nothing
    written (render st)

intact :: FilePath -> IO Bool
intact dir = do
    left <- there dir ("identity.store" : own ++ foreign')
    assertEq "nothing was deleted" (sort ("identity.store" : own ++ foreign')) (sort left)

testOffered :: IO Bool
testOffered = withClient False $ \st _ -> do
    out <- screen st
    assertEq "the locked screen offers delete, by key and button" (True, True, True)
        ( "D: delete everything" `isInfixOf` out, "[ Delete ]" `isInfixOf` out
        , "unlock with the passphrase" `isInfixOf` out )

testWarning :: IO Bool
testWarning = withClient False $ \st dir -> do
    press st "d"
    out <- screen st
    a <- assertEq "the warning, its question and buttons at 80x24" (True, True, True, True)
        ( "SSD" `isInfixOf` out, "y/N" `isInfixOf` out, "[ Yes, delete ]" `isInfixOf` out
        , "[ No ]" `isInfixOf` out )
    b <- intact dir
    pure (a && b)

testNo :: IO Bool
testNo = withClient False $ \st dir -> do
    answers <- forM [KeyEnter, KeyChar 'n', KeyEscape, KeyChar 'x', KeyPaste "y"] $ \k -> do
        press st "d"
        handleEvent st k
        asking st
    a <- assertEq "Enter and everything but y is no" (replicate 5 (Just (NotAsked, False))) answers
    handleEvent st (KeyPaste "dy")
    b <- assertEq "a paste asks nothing" (Just (NotAsked, False)) =<< asking st
    c <- intact dir
    pure (a && b && c)

testPassphrase :: IO Bool
testPassphrase = withClient False $ \st dir -> do
    press st "dy"
    a <- assertEq "y asks for the passphrase" (Just (Confirming, True)) =<< asking st
    forM_ [1 :: Int .. 3] $ \_ -> press st "wrong" >> handleEvent st KeyEnter
    said <- screen st
    b <- assertEq "misses are said and share the wait" (True, True)
        ("Nothing was deleted" `isInfixOf` said, "Wait " `isInfixOf` said)
    press st pass
    handleEvent st KeyEnter
    c <- intact dir
    over <- waitFor ((== 0) <$> waitLeft st)
    unless over (putStrLn "  FAIL: the wait did not end")
    -- Nothing was taken into the field during the wait.
    press st pass
    handleEvent st KeyEnter
    left <- there dir ("identity.store" : "erasing" : own)
    d <- assertEq "the right one deletes every file of the program" [] left
    kept <- there dir foreign'
    e <- assertEq "other files and the passphrase file stay" foreign' kept
    running <- readIORef (asRunning st)
    said' <- cuErased <$> readIORef (asCover st)
    let lines' = maybe [] (uncurry outcomeLines) said'
    f <- assertEq "the program ends and names what stays" (False, True, Just [])
        (running, any ((dir </> "pass.txt") `isInfixOf`) lines', ocLeft . snd <$> said')
    pure (and [a, b, c, d, e, f])

testFree :: IO Bool
testFree = withClient True $ \st dir -> do
    press st "dy"
    a <- assertEq "no passphrase is asked" (Just (Warned, False)) =<< asking st
    b <- intact dir
    -- Something was copied since the lock.
    modifyIORef' (asCover st) (\u -> u { cuCopied = True })
    (done, out) <- loopOutput st (isJust . cuErased <$> readIORef (asCover st))
    left <- there dir ("identity.store" : own)
    c <- assertEq "after the quiet time everything is deleted" (True, []) (done, left)
    d <- assertEq "and the clipboard is emptied" True ("\ESC]52;c;\a" `isInfixOf` out)
    pure (a && b && c && d)

testFreeCancels :: IO Bool
testFreeCancels = withClient True $ \st dir -> do
    press st "dy"
    press st "y"
    a <- assertEq "any further key cancels" (Just (NotAsked, False)) =<< asking st
    press st "dy"
    handleEvent st (KeyMouseDrag 1 1)
    b <- assertEq "any other input cancels too" (Just (NotAsked, False)) =<< asking st
    c <- intact dir
    pure (a && b && c)

testHidden :: IO Bool
testHidden = withClient True $ \st dir -> do
    writeIORef (asTermSize st) (10, 40)
    press st "dy"
    a <- assertEq "below 80x24 the warning cannot show: nothing is taken"
        (Just (NotAsked, False)) =<< asking st
    b <- intact dir
    pure (a && b)

-- | In the second after the full lock nothing is taken, Ctrl+Q and D
-- included; after it q does not quit.
testQuiet :: IO Bool
testQuiet = withFolder $ \dir -> do
    st <- mkTestState
    writeIORef (asTermSize st) (24, 80)
    ik <- genIdentity
    pw <- fromByteString (strToBS pass)
    made <- createIdentityStore (dir </> "identity.store") pw ik
    either (const (pure ())) (\s -> installUnlockedStore (asConfig st) s >> pure ()) made
    handleEvent st KeyCtrlL
    press st "cc"
    _ <- loopUntil st (readIORef (cfgLocked (asConfig st)))
    press st "dy"
    handleEvent st KeyCtrlQ
    quiet <- (,) <$> readIORef (asRunning st) <*> asking st
    a <- assertEq "nothing is taken" (True, Just (NotAsked, False)) quiet
    later <- loopUntil st $ do
        now <- getMonotonicTime
        maybe False ((now >=) . cvQuietUntil) . cuCover <$> readIORef (asCover st)
    press st "q"
    handleEvent st KeyCtrlD
    b <- assertEq "q and Ctrl+D do not quit" (True, True) . (,) later =<< readIORef (asRunning st)
    handleEvent st KeyCtrlQ
    c <- assertEq "Ctrl+Q does" False =<< readIORef (asRunning st)
    pure (a && b && c)

testText :: IO Bool
testText = assertEq "the warning claims no secure erasure" []
    [ w | w <- [ "cannot remove", "copies", "backups", "snapshots", "exported elsewhere"
               , "scrollback", "swap", "SSD", "only by your passphrase", "not told" ]
        , not (w `isInfixOf` warningText) ]

-- | A state without the cover, for the delete itself.
withStore :: (AppState -> FilePath -> IO Bool) -> IO Bool
withStore test = withFolder $ \dir -> do
    st <- mkTestState
    let cfg = asConfig st
    writeIORef (cfgDBPath cfg) (dir </> "umbravox.db")
    writeIORef (cfgDebugLogPath cfg) (dir </> "umbravox.log")
    ik <- genIdentity
    pw <- fromByteString (strToBS pass)
    made <- createIdentityStore (dir </> "identity.store") pw ik
    case made of
        Left e -> assertEq ("store: " ++ show e) True False
        Right store -> do
            _ <- installUnlockedStore cfg store
            fill dir
            guarded dir [dir </> "umbravox.db", dir </> "umbravox.log"] (test st dir)

leftOf :: Either String (FilePath, Outcome) -> Maybe [FilePath]
leftOf = either (const Nothing) (Just . map fst . ocLeft . snd)

testScope :: IO Bool
testScope = withStore $ \st dir -> do
    (temp, h) <- openBinaryTempFile dir "identity-store.tmp"
    hClose h
    held <- lockFiles (lockPaths dir (Just (dir </> "identity.store")))
    either (putStrLn . ("  FAIL: " ++)) pure held
    r <- eraseAll (asConfig st)
    a <- assertEq "nothing left over" (Just []) (leftOf r)
    b <- assertEq "the temporary file of a save went too" False =<< doesPathExist temp
    rest <- listDirectory dir
    c <- assertEq "only what is not the program's stays (no recursive delete)"
        ["notes.txt", "pass.txt", "shared", "sub"] (sort rest)
    d <- assertEq "the folder's other files stay" (["holiday.png"], ["umbravox.db"])
        =<< ((,) <$> listDirectory (dir </> "shared") <*> listDirectory (dir </> "sub"))
    pure (and [a, b, c, d])

testSalt :: IO Bool
testSalt = withStore $ \st dir -> do
    createLink (dir </> "identity.store") (dir </> "copy")
    before <- BS.readFile (dir </> "copy")
    _ <- eraseAll (asConfig st)
    after <- BS.readFile (dir </> "copy")
    assertEq "the salt was written over in place, nothing else"
        (BS.replicate 32 0, BS.take 9 before, BS.drop 41 before)
        (BS.take 32 (BS.drop 9 after), BS.take 9 after, BS.drop 41 after)

testLinks :: IO Bool
testLinks = withStore $ \st dir -> do
    let outside = dir </> "sub"
    BS.writeFile (outside </> "card-own-2027-01-08.png") (C8.pack "keep")
    BS.writeFile (outside </> "target") (C8.pack "keep")
    createDirectory (dir </> "linked")
    opts <- currentOptions
    setOptions opts { optData = Just (dir </> "linked") }
    createSymbolicLink outside (dir </> "linked" </> "shared")
    createSymbolicLink (outside </> "target") (dir </> "linked" </> "umbravox.log")
    r <- guarded dir [] (do
        r <- eraseWith (asConfig st) =<< (\o -> targetsFor o (dir </> "identity.store") []) =<< currentOptions
        assertEq "links are named, not followed"
            (Just [dir </> "linked" </> "umbravox.log", dir </> "linked" </> "shared"]) (leftOf r))
    a <- assertEq "what they point to is untouched" (C8.pack "keep", C8.pack "keep")
        =<< ((,) <$> BS.readFile (outside </> "target")
                 <*> BS.readFile (outside </> "card-own-2027-01-08.png"))
    pure (r && a)

testStuck :: IO Bool
testStuck = withStore $ \st dir -> do
    createDirectory (dir </> "umbravox.db-journal")
    r <- eraseAll (asConfig st)
    a <- assertEq "it is named" (Just [dir </> "umbravox.db-journal"]) (leftOf r)
    left <- there dir ["identity.store", "umbravox.db", "config", "erasing"]
    b <- assertEq "the rest went; configuration and marker stay" ["config", "erasing"] left
    let said = either (const []) (uncurry outcomeLines) r
    c <- assertEq "the message does not claim success" True
        (any ("NOT everything" `isInfixOf`) said)
    pure (a && b && c)

-- | A late save and a late log line after the delete make no file.
testNothingRecreated :: IO Bool
testNothingRecreated = withStore $ \st dir -> do
    let cfg = asConfig st
    opts <- currentOptions
    setOptions opts { optDebugLog = Just True }
    writeIORef (cfgEphemeral cfg) False
    removeFile (dir </> "umbravox.log")
    -- Without this the check of the log below says nothing.
    logEvent cfg "early.line" []
    written' <- there dir ["umbravox.log"]
    logs <- runtimeLoggingEnabled cfg
    control <- assertEq "the log is written where this build logs at all" logs (not (null written'))
    held <- readIORef (cfgIdentityStore cfg)
    _ <- eraseAll cfg
    logEvent cfg "late.line" []
    forM_ held $ \s -> identityStoreSetSettings s [("late", Just (strToBS "1"))]
    gone <- assertEq "neither the log nor the store came back" [] =<< there dir ["umbravox.log", "identity.store"]
    pure (control && gone)

-- | A disk with no room for the marker: the data goes all the same (D25-63).
testFullDisk :: IO Bool
testFullDisk = fmap and $ forM [(eNOSPC, True), (eDQUOT, True), (eACCES, False)] $ \(code, goes) ->
    withStore $ \st dir -> do
        opts <- currentOptions
        t <- targetsFor opts (dir </> "identity.store") []
        let refused = IOError Nothing ResourceExhausted "sync" "refused" (Just (number code)) Nothing
            number (Errno n) = n
            full = realSteps { stepSyncFile = \_ _ -> ioError refused }
        r <- eraseWithSteps full (asConfig st) t
        left <- there dir ["identity.store", "umbravox.db", "erasing"]
        if goes
            then do
                a <- assertEq "the data is gone, and no marker" [] left
                b <- assertEq "it says a cut-off would not have been finished" True $ case r of
                    Right (m, o) -> any ("could not be recorded" `isInfixOf`) (outcomeLines m o)
                    Left _ -> False
                pure (a && b)
            else assertEq "another failure removes nothing" ["identity.store", "umbravox.db"] left

-- | A delete that left something over keeps its marker.  An identity file
-- put back after that (a restored backup) is not deleted unasked.
testRestored :: IO Bool
testRestored = withStore $ \st dir -> do
    let store = dir </> "identity.store"
        back = [ "identity.store", "identity-store12-0.tmp", "umbravox.log" ]
        held = mapM (BS.readFile . (dir </>)) back
    copy <- BS.readFile store
    createDirectory (dir </> "umbravox.db-journal")
    _ <- eraseAll (asConfig st)
    a <- assertEq "the store went, the marker stays" [markerPath dir]
        . map (dir </>) =<< there dir ["identity.store", "erasing"]
    BS.writeFile store copy
    forM_ (drop 1 back) $ \f -> BS.writeFile (dir </> f) (C8.pack f)
    before <- held
    guarded dir [] $ do
        refused <- finishPending
        b <- assertEq "refused, and it says how to keep the identity" (True, True) $ case refused of
            Refused why -> (True, "remove the marker and start again" `isInfixOf` why)
            _ -> (False, False)
        c <- assertEq "the identity file and the others are as they were" before =<< held
        removeFile (markerPath dir)
        next <- finishPending
        d <- assertEq "without the marker the start is ordinary" NothingPending next
        e <- assertEq "and the files are still there" before =<< held
        pure (and [a, b, c, d, e])

record :: FilePath -> [FilePath] -> IO ()
record dir names = writeFile (markerPath dir) (unlines (map (dir </>) names))

-- | A delete stopped after any step is finished by the next start.
testFinish :: IO Bool
testFinish = fmap and $ forM [0 :: Int .. 3] $ \done -> withFolder $ \dir -> do
    fill dir
    writeFile (dir </> "identity.store") "x"
    record dir ["identity.store", "config"]
    let gone = take done [["identity.store"], ["umbravox.db", "umbravox.log"], ["config"]]
    guarded dir [] $ do
        mapM_ (removeFile . (dir </>)) (concat gone)
        first <- finishPending
        second <- finishPending
        left <- there dir ("identity.store" : "erasing" : own)
        assertEq ("stopped after step " ++ show done)
            (Just [], NothingPending, [])
            (finishedLeft first, second, left)
  where
    finishedLeft (Finished o) = Just (ocLeft o)
    finishedLeft _ = Nothing

-- | A start set up for another identity store deletes nothing.
testOtherStore :: IO Bool
testOtherStore = withFolder $ \dir -> do
    fill dir
    writeFile (dir </> "identity.store") "x"
    record dir ["another.store"]
    guarded dir [] $ do
        r <- finishPending
        left <- there dir ("identity.store" : own)
        assertEq "refused, nothing removed" (True, sort ("identity.store" : own))
            (refused r, sort left)
  where
    refused (Refused _) = True
    refused _ = False

-- | The marker's text never chooses a file.
testStray :: IO Bool
testStray = withFolder $ \dir -> do
    fill dir
    record dir ["identity.store", "notes.txt"]
    guarded dir [] $ do
        r <- finishPending
        left <- there dir ["notes.txt", "erasing"]
        assertEq "a listed file of no kind of ours stays and is named"
            (Just [dir </> "notes.txt"], ["notes.txt", "erasing"]) (named r, left)
  where
    named (Finished o) = Just (map fst (ocLeft o))
    named _ = Nothing

testNames :: IO Bool
testNames = (&&)
    <$> assertEq "a path of any script reads back as written"
        ["/home/\1102\1088\1072/identity.store", "/tmp/\252/config"]
        (decodePaths (encodePaths ["/home/\1102\1088\1072/identity.store", "/tmp/\252/config"]))
    <*> assertEq "only the program's own names match"
    ([True, True, True, False, False, False], [True, False, False, False])
    ( map isSharedName
        [ "card-own-2027-01-08.png", "card-0a1b2c3d-2027-01-08.txt"
        , ".new-0123456789abcdef01234567", "card-anna-2027-01-08.png", "card-own-2027.png", "holiday.png" ]
    , map isStoreTemp ["identity-store1234-0.tmp", "identity-store", "identity-store-old.tmp", "x.tmp"] )
