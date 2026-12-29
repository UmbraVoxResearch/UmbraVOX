-- SPDX-License-Identifier: Apache-2.0
-- | The helper process: its frames, the real child (this test program again,
-- as @relay --child@), how it ends, and the app's side against false children.
module Test.App.HelperChild (runTests, holdHelper) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, finally, try)
import Control.Monad (void, when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Unsafe as BSU
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import Foreign.Ptr (castPtr)
import System.Directory
    ( createDirectoryIfMissing, doesFileExist, findExecutable, getPermissions, listDirectory, removePathForcibly
    , setOwnerExecutable, setPermissions )
import System.Environment (getExecutablePath)
import System.FilePath ((</>))
import System.IO (BufferMode(..), Handle, hClose, hFlush, hGetLine, hSetBuffering, stdout)
import System.Posix.Files (readSymbolicLink)
import qualified System.Posix.IO as Posix
import System.Process
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.Util (assertEq, getProjectTmpDir, hexEncode)
import UmbraVox.App.HelperProcess
import UmbraVox.App.OpenLink (openAddress)
import UmbraVox.BuildProfile (mvpStrictProfile)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client (openFresh)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
    ( RelayLimits(..), defaultRelayLimits, homeRelayLimits, newRelayServer, setExtendRule, startRelayService
    , stopRelayService )
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.Runtime.HelperChild (childServer)
import UmbraVox.Runtime.HelperFrames

runTests :: IO Bool
runTests = do
    putStrLn "[helper-child] the helper as a process of the app"
    and <$> sequence
        [ testSettingsFrame, testOwnAddresses, testChildFrames, testLoader, testChild, testInput, testFullOutput
        , testAppKilled, testEnds, testStableRuns, testOtherVersion, testGarbageFromChild
        , testIgnoresEnd, testStoppedChild, testStopWhileEnding, testHalfList ]

------------------------------------------------------------------------
-- Frames
------------------------------------------------------------------------

settingsFor :: DHTNodeIdentity -> Int -> HelperSettings
settingsFor ident port = HelperSettings (niSecret ident) (fromIntegral port) homeRelayLimits [] []

payload :: BS.ByteString -> BS.ByteString
payload = BS.drop 2

testSettingsFrame :: IO Bool
testSettingsFrame = do
    ident <- genNodeIdentity
    let named = HelperEntry (BS.pack [8, 8, 8, 8]) 7855 (BS.replicate 32 3) Nothing
        s = (settingsFor ident 20000)
            { hsLimits = homeRelayLimits { rlCircuitsTotal = 2 }, hsRelays = [named], hsOwn = [BS.pack [8, 8, 4, 4]] }
        good = payload (encodeSettings s)
        bad = Left BadFrame
        flipped at = BS.take at good <> BS.map (`xor` 0x40) (BS.take 1 (BS.drop at good))
            <> BS.drop (at + 1) good
    a <- assertEq "settings go through" (Right s) (decodeSettings good)
    b <- assertEq "another version is told apart" (Left OtherProgram) (decodeSettings (flipped 0))
    c <- assertEq "another code, cut short, more behind, limits above home, a low port"
        (replicate 5 bad) (map decodeSettings
            [ flipped 1, BS.take 60 good, good <> "x"
            , payload (encodeSettings s { hsLimits = defaultRelayLimits })
            , payload (encodeSettings s { hsPort = 80 }) ])
    d <- assertEq "the key is not shown" False (hexEncode (niSecret ident) `isInfixOf` show s)
    pure (and [a, b, c, d])

-- | The addresses in the settings reach the child's EXTEND rule.  The rule
-- here lets a target through only when it is told the marker.
testOwnAddresses :: IO Bool
testOwnAddresses = do
    first <- genNodeIdentity
    second <- genNodeIdentity
    let marker = BS.pack [8, 8, 4, 4]
        target = ExtendTarget (BS.pack [127, 0, 0, 1]) 19796 (niPublic second)
        limits = homeRelayLimits { rlExtendDeadlineUs = 1000000 }
        ask own = do
            rs <- childServer first (settingsFor first 19795) { hsLimits = limits, hsOwn = own }
            setExtendRule rs (\told _ -> marker `elem` told)
            startRelayService rs 19795 >>= \case
                Left _ -> pure Nothing
                Right svc -> extendVia (RelayEntry "127.0.0.1" 19795 (niPublic first)) target
                    `finally` stopRelayService svc
    far <- newRelayServer second defaultRelayLimits (pure [])
    startRelayService far 19796 >>= \case
        Left e -> assertEq "second relay" "" e
        Right svc -> (`finally` stopRelayService svc) $ do
            told <- ask [marker]
            untold <- ask []
            assertEq "extends only when the settings' address arrived"
                (Just Extended, Just (Refused RefuseUnavailable)) (told, untold)

extendVia :: RelayEntry -> ExtendTarget -> IO (Maybe RelayMsg)
extendVia entry target = openFresh entry >>= \case
    Left _ -> pure Nothing
    Right ch -> (sendFirstMsg ch (Extend target) >> recvMsg ch) `finally` closeChannel ch

testChildFrames :: IO Bool
testChildFrames = do
    let good = [Ready, Helped 0, Helped helpedMax, Failed ChildPortTaken]
    a <- assertEq "what the child says goes through" (map Right good)
        (map (decodeFromChild . payload . encodeFromChild) good)
    b <- assertEq "unknown code, long, short, too many, unknown reason, empty"
        (replicate 6 (Left BadFrame)) (map (decodeFromChild . BS.pack)
            [ [2, 0x99], [2, 0x81, 0], [2, 0x82, 0, 0, 1], [2, 0x82, 0xff, 0xff, 0xff, 0xff]
            , [2, 0x83, 9], [] ])
    pure (a && b)

testLoader :: IO Bool
testLoader = assertEq "the loader's arguments, up to the program"
    ( Just ["--inhibit-cache", "--library-path", "/p/lib", "--argv0", "u", "/p/libexec/umbravox"]
    , Nothing )
    ( loaderPrefix ["--inhibit-cache", "--library-path", "/p/lib", "--argv0", "u"
        , "/p/libexec/umbravox", "--port", "1"]
    , loaderPrefix ["--library-path"] )

------------------------------------------------------------------------
-- The real child
------------------------------------------------------------------------

childCommand :: IO (FilePath, [String])
childCommand = do
    exe <- getExecutablePath
    pure (exe, ["relay", "--child", "+RTS", "-N1", "-M256m", "-RTS"])

testEnv :: HelperEnv
testEnv = defaultHelperEnv { heCommand = childCommand }

withHelper :: HelperEnv -> (Helper -> IO a) -> IO a
withHelper how act = newHelper how >>= \h -> act h `finally` stopHelper h

waitState :: Helper -> HelperState -> IO Bool
waitState h want = waitFor ((== want) <$> helperState h)

-- | Whether the process still runs (a finished one not yet reaped does not).
alive :: String -> IO Bool
alive pid = either (\(_ :: IOException) -> False) running
    <$> try (C8.readFile ("/proc" </> pid </> "stat"))
  where
    -- The state follows the name, which ends at the last ')'.
    running = (/= " Z") . C8.take 2 . snd . C8.breakEnd (== ')')

goneSoon :: String -> IO Bool
goneSoon pid = waitFor (not <$> alive pid)

testChild :: IO Bool
testChild = do
    ident <- genNodeIdentity
    let entry = RelayEntry "127.0.0.1" 19790 (niPublic ident)
    withHelper testEnv $ \h -> do
        startHelper h (settingsFor ident 19790)
        up <- waitState h (HelperRunning 0)
        a <- assertEq "it listens with the key it was given" True up
        own <- elem (niPublic ident) <$> helperKeys
        b <- assertEq "its key is one of the app's own" True own
        pid <- maybe "none" show <$> helperPid h
        c <- assertInside pid ident
        d <- assertRelays h entry
        stopHelper h
        stopped <- helperState h
        gone <- goneSoon pid
        e <- assertEq "stopped, and the process is gone" (HelperStopped, True) (stopped, gone)
        pure (and [a, b, c, d, e])

assertRelays :: Helper -> RelayEntry -> IO Bool
assertRelays h entry = parkAt entry [BS.replicate 32 0x61] >>= \case
    Left e -> assertEq "park at the child" "" (show e)
    Right p -> do
        met <- meet entry p [BS.replicate 32 0x61]
        mapM_ (\(x, y) -> anyClose x >> anyClose y) met
        counted <- waitState h (HelperRunning 1)
        unparkAt p
        assertEq "a chat through it is counted" True counted

-- | Arguments, environment, limits and open files of the running child.
assertInside :: String -> DHTNodeIdentity -> IO Bool
assertInside pid ident = do
    let procDir = "/proc" </> pid
        secret = niSecret ident
    args <- BS.readFile (procDir </> "cmdline")
    a <- assertEq "the key is in no argument" (False, False)
        (secret `BS.isInfixOf` args, C8.pack (hexEncode secret) `BS.isInfixOf` args)
    limits <- lines . C8.unpack <$> BS.readFile (procDir </> "limits")
    let soft name = [ take 2 (words (drop (length name) l)) | l <- limits, name `isPrefixOf` l ]
    b <- assertEq "no core file, no byte to any file" ([["0", "0"]], [["0", "0"]])
        (soft "Max core file size", soft "Max file size")
    c <- if mvpStrictProfile then assertClosedToUs procDir else assertEmpty procDir
    pure (and [a, b, c])

-- | The strict child is not dumpable: its environment cannot be read at all.
assertClosedToUs :: FilePath -> IO Bool
assertClosedToUs procDir = do
    r <- try (BS.readFile (procDir </> "environ"))
    assertEq "not readable by others" True (either (\(_ :: IOException) -> True) (const False) r)

assertEmpty :: FilePath -> IO Bool
assertEmpty procDir = do
    environment <- BS.readFile (procDir </> "environ")
    fds <- listDirectory (procDir </> "fd")
    targets <- mapM (\fd -> try (readSymbolicLink (procDir </> "fd" </> fd))) fds
    let other t = not (t == "/dev/null" || any (`isPrefixOf` t) ["pipe:", "socket:", "anon_inode:"])
        files = [ t | Right t <- targets :: [Either IOException FilePath], other t ]
    a <- assertEq "no environment" BS.empty environment
    b <- assertEq "no file open" [] files
    pure (a && b)

-- | A child driven by hand: (its input, its output, the process).
rawChild :: StdStream -> IO (Handle, Maybe Handle, ProcessHandle)
rawChild out = do
    (exe, args) <- childCommand
    (Just input, output, _, ph) <- createProcess (proc exe args)
        { std_in = CreatePipe, std_out = out, std_err = NoStream, close_fds = True }
    hSetBuffering input NoBuffering
    pure (input, output, ph)

ended :: ProcessHandle -> IO Bool
ended ph = do
    done <- waitFor (isJust <$> getProcessExitCode ph)
    when (not done) $ terminateProcess ph >> void (waitForProcess ph)
    pure done

quietly :: IO () -> IO ()
quietly act = void (try act :: IO (Either IOException ()))

-- | Give the child @bytes@, then close its input when @close@; whether it ended.
endsAfter :: BS.ByteString -> Bool -> IO Bool
endsAfter bytes close = do
    (input, output, ph) <- rawChild CreatePipe
    quietly (BS.hPut input bytes)
    when close $ hClose input
    done <- ended ph
    mapM_ hClose output
    quietly (hClose input)
    pure done

testInput :: IO Bool
testInput = do
    ident <- genNodeIdentity
    let start = encodeSettings (settingsFor ident 19791)
    nothing <- endsAfter BS.empty True
    long <- endsAfter (BS.pack [0xff, 0xff]) False
    junk <- endsAfter (BS.pack [0, 3, 1, 9, 9]) False
    closed <- endsAfter start True
    more <- endsAfter (start <> "x") False
    assertEq "ends at end of input, a long frame, junk, and anything after the start"
        (replicate 5 True) [nothing, long, junk, closed, more]

-- | A pipe nobody reads, full: its reading and its writing end.  Written below
-- the 'Handle's, whose buffer would be flushed into it at the child's start.
fullPipe :: IO (Handle, Handle)
fullPipe = do
    (out, into) <- Posix.createPipe
    mapM_ (\fd -> Posix.setFdOption fd Posix.CloseOnExec True) [out, into]
    Posix.setFdOption into Posix.NonBlockingRead True
    mapM_ (fill into) [4096, 1]
    (,) <$> Posix.fdToHandle out <*> Posix.fdToHandle into
  where
    fill fd size = do
        wrote <- try (BSU.unsafeUseAsCString (BS.replicate size 0) $ \p ->
            Posix.fdWriteBuf fd (castPtr p) (fromIntegral size))
        either (\(_ :: IOException) -> pure ()) (const (fill fd size)) wrote

testFullOutput :: IO Bool
testFullOutput = do
    ident <- genNodeIdentity
    (unread, full) <- fullPipe
    (input, _, ph) <- rawChild (UseHandle full)
    BS.hPut input (encodeSettings (settingsFor ident 19792))
    let entry = RelayEntry "127.0.0.1" 19792 (niPublic ident)
        parks = parkAt entry [BS.replicate 32 0x62] >>= either (const (pure False))
            (\p -> unparkAt p >> pure True)
    served <- waitFor parks
    a <- assertEq "it serves though nobody reads what it says" True served
    hClose input
    done <- ended ph
    hClose unread
    b <- assertEq "and still ends with its input" True done
    pure (a && b)

------------------------------------------------------------------------
-- The app killed
------------------------------------------------------------------------

-- | The app's part in 'testAppKilled': a helper, then another program started
-- as the app starts one; say the helper's process and wait.
holdHelper :: FilePath -> IO Bool
holdHelper dir = do
    ident <- genNodeIdentity
    withHelper testEnv $ \h -> do
        startHelper h (settingsFor ident 19793)
        up <- waitState h (HelperRunning 0)
        opened <- openAddress (dir </> "opener") "https://example.org/"
        started <- waitFor (doesFileExist (dir </> "opener.pid"))
        pid <- helperPid h
        putStrLn (if up && started then maybe "none" show pid else "failed " ++ show opened)
        hFlush stdout
        _ <- getLine
        pure True

-- | An opener that stays, and notes its own process.
writeOpener :: FilePath -> IO ()
writeOpener dir = do
    let script = dir </> "opener"
        note = show (dir </> "opener.tmp")
    writeFile script ("#!/bin/sh\necho $$ > " ++ note ++ "\nmv " ++ note ++ " "
        ++ show (dir </> "opener.pid") ++ "\nexec sleep 120\n")
    getPermissions script >>= setPermissions script . setOwnerExecutable True

killHard :: String -> IO ()
killHard pid = callProcess "kill" ["-KILL", pid]

testAppKilled :: IO Bool
testAppKilled = do
    dir <- (</> "helper-child") <$> getProjectTmpDir
    removePathForcibly dir
    createDirectoryIfMissing True dir
    writeOpener dir
    exe <- getExecutablePath
    (Just input, Just output, _, app) <- createProcess (proc exe ["helper-app", dir])
        { std_in = CreatePipe, std_out = CreatePipe, close_fds = True }
    said <- timeout (3 * stepUs) (hGetLine output)
    let pid = mfilterDigits said
    a <- assertEq "a helper and another program run" True (isJust pid)
    getPid app >>= mapM_ (killHard . show)
    _ <- waitForProcess app
    gone <- maybe (pure False) goneSoon pid
    other <- C8.unpack . C8.takeWhile (/= '\n') <$> BS.readFile (dir </> "opener.pid")
    still <- alive other
    b <- assertEq "the helper is gone with the app, the other program is not" (True, True) (gone, still)
    killHard other
    hClose input
    hClose output
    pure (a && b)
  where
    mfilterDigits = maybe Nothing (\l -> if null l || any (`notElem` ['0' .. '9']) l then Nothing else Just l)

------------------------------------------------------------------------
-- False children
------------------------------------------------------------------------

-- | A helper whose child is a shell script; the starts and pauses are noted.
scripted :: String -> IO Double -> (Helper -> IO [Double] -> IO Int -> IO a) -> IO a
scripted script clock act = do
    starts <- newIORef (0 :: Int)
    pauses <- newIORef []
    let how = HelperEnv
            { heCommand = modifyIORef' starts (+ 1) >> pure ("/bin/sh", ["-c", script])
            , heClock = clock
            , heSleep = \s -> modifyIORef' pauses (s :) >> threadDelay 1000
            , heRandom = pure 0 }
    withHelper how $ \h -> act h (reverse <$> readIORef pauses) (readIORef starts)

anySettings :: IO HelperSettings
anySettings = (`settingsFor` 19794) <$> genNodeIdentity

testEnds :: IO Bool
testEnds = do
    s <- anySettings
    scripted "exit 1" (pure 0) $ \h pauses starts -> do
        startHelper h s
        off <- waitState h (HelperOff TooManyEnds)
        startHelper h s
        stopHelper h
        final <- helperState h
        seen <- (,) <$> pauses <*> starts
        assertEq "four ends, growing pauses, then off for good"
            (True, HelperOff TooManyEnds, ([5, 30, 180], 4)) (off, final, seen)

testStableRuns :: IO Bool
testStableRuns = do
    s <- anySettings
    now <- newIORef 0
    scripted "exit 1" (atomicModifyIORef' now (\t -> (t + 700, t))) $ \h _ starts -> do
        startHelper h s
        on <- waitFor ((> 6) <$> starts)
        assertEq "ends far apart never turn it off" True on

testOtherVersion :: IO Bool
testOtherVersion = do
    s <- anySettings
    scripted "printf '\\000\\002\\003\\201'; while read -r x; do :; done" (pure 0) $ \h _ starts -> do
        startHelper h s
        off <- waitState h (HelperOff ProgramChanged)
        n <- starts
        assertEq "another version: off at once" (True, 1) (off, n)

testGarbageFromChild :: IO Bool
testGarbageFromChild = do
    s <- anySettings
    let ends script = scripted (script ++ "; while read -r x; do :; done") (pure 0) $ \h _ _ -> do
            startHelper h s
            waitState h (HelperOff TooManyEnds)
    long <- ends "printf '\\377\\377'"
    junk <- ends "printf '\\000\\003\\002\\231x'"
    assertEq "a long or unknown frame ends the child" (True, True) (long, junk)

------------------------------------------------------------------------
-- Children that do not end
------------------------------------------------------------------------

-- | Whether 'stopHelper' comes back and the process is gone; one that is not
-- is killed, so that the test ends.
stops :: Helper -> String -> IO Bool
stops h pid = do
    done <- newEmptyMVar
    _ <- forkIO (stopHelper h >> putMVar done ())
    back <- isJust <$> timeout (30 * 1000000) (takeMVar done)
    gone <- goneSoon pid
    when (not gone) $ killHard pid
    pure (back && gone)

pidOf :: Helper -> IO String
pidOf h = maybe "none" show <$> helperPid h

saysReady :: String
saysReady = "printf '\\000\\002\\002\\201'; "

forEver :: String
forEver = "while :; do sleep 1; done"

testIgnoresEnd :: IO Bool
testIgnoresEnd = do
    s <- anySettings
    scripted ("trap '' TERM; " ++ saysReady ++ forEver) (pure 0) $ \h _ _ -> do
        startHelper h s
        up <- waitState h (HelperRunning 0)
        ok <- pidOf h >>= stops h
        assertEq "a child that ignores its end and SIGTERM is killed" (True, True) (up, ok)

testStoppedChild :: IO Bool
testStoppedChild = do
    s <- anySettings
    scripted (saysReady ++ "while read -r x; do :; done") (pure 0) $ \h _ _ -> do
        startHelper h s
        up <- waitState h (HelperRunning 0)
        pid <- pidOf h
        callProcess "kill" ["-STOP", pid]
        ok <- stops h pid
        assertEq "a stopped child is killed" (True, True) (up, ok)

-- | The child says a bad frame, so its end has begun when it sees the end of
-- its input; then comes the stop.
testStopWhileEnding :: IO Bool
testStopWhileEnding = do
    s <- anySettings
    marker <- (</> "helper-child-ending") <$> getProjectTmpDir
    removePathForcibly marker
    let script = "trap '' TERM; printf '\\377\\377'; while read -r x; do :; done; : > "
            ++ show marker ++ "; " ++ forEver
    scripted script (pure 0) $ \h _ _ -> do
        startHelper h s
        ending <- waitFor (doesFileExist marker)
        ok <- pidOf h >>= stops h
        assertEq "a stop while its end is under way still kills it" (True, True) (ending, ok)

-- | Each start gets a part of the list.
testHalfList :: IO Bool
testHalfList = do
    low <- halfOf (pure 0) [1 .. 5 :: Int]
    high <- halfOf (pure 0.99) [1 .. 5 :: Int]
    none <- halfOf (pure 0) ([] :: [Int])
    one <- halfOf (pure 0.5) [7 :: Int]
    many <- halfOf (pure 0.5) [1 .. 40 :: Int]
    a <- assertEq "half, at least one, at most 16, by chance" ([1, 2], [5, 4], [], [7], 16)
        (low, high, none, one, length many)
    s <- anySettings
    sent <- (</> "helper-child-settings") <$> getProjectTmpDir
    removePathForcibly sent
    let entry n = HelperEntry (BS.pack [8, 8, 8, n]) 7855 (BS.replicate 32 n) Nothing
        given = either (const Nothing) (Just . length . hsRelays) . decodeSettings . payload
        arrived = doesFileExist sent >>= \there ->
            if there then isJust . given <$> BS.readFile sent else pure False
    -- The child has no PATH.
    cat <- maybe (ioError (userError "no cat")) pure =<< findExecutable "cat"
    scripted (cat ++ " > " ++ show sent) (pure 0) $ \h _ _ -> do
        startHelper h s { hsRelays = map entry [1 .. 16] }
        whole <- waitFor arrived
        count <- if whole then given <$> BS.readFile sent else pure Nothing
        b <- assertEq "the child gets half of the list" (Just 8) count
        pure (a && b)
