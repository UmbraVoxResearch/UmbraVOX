-- SPDX-License-Identifier: Apache-2.0
-- | One program at a time on a data folder and identity (D25-61), shown with
-- a second process: this test program again, told to hold the locks.
module Test.App.InstanceLock (runTests, holdLocks) where

import Control.Exception (finally)
import System.Directory (createDirectoryIfMissing, doesFileExist, removePathForcibly)
import System.Environment (getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hFlush, hGetLine, stdout)
import System.Process

import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.App.InstanceLock

-- | The child: take the locks of @dir@ and its store, say how that went, and
-- hold them until the input ends.
holdLocks :: FilePath -> IO Bool
holdLocks dir = do
    r <- lockFiles (lockPaths dir (Just (dir </> "identity.store")))
    putStrLn (either id (const "held") r)
    hFlush stdout
    either (const exitFailure) (const (() <$ getLine)) r
    pure True

-- | Start a second process on @dir@, give its first line to @act@, then end it
-- with @stop@.
other :: FilePath -> (ProcessHandle -> IO ()) -> (String -> IO a) -> IO a
other dir stop act = do
    exe <- getExecutablePath
    (Just input, Just output, _, ph) <- createProcess (proc exe ["hold-instance-lock", dir])
        { std_in = CreatePipe, std_out = CreatePipe }
    said <- hGetLine output
    act said `finally` (stop ph >> waitForProcess ph >> seq input (pure ()))

-- | As a crash ends it: nothing of the program runs.
kill :: ProcessHandle -> IO ()
kill ph = getPid ph >>= mapM_ (\pid -> callProcess "kill" ["-KILL", show pid])

runTests :: IO Bool
runTests = do
    putStrLn "[instance-lock] one program per data folder and identity"
    tmp <- getProjectTmpDir
    let dir = tmp </> "instance-lock"
        elsewhere = tmp </> "instance-lock-other"
    removePathForcibly dir
    removePathForcibly elsewhere
    createDirectoryIfMissing True elsewhere
    a <- other dir kill $ \first -> do
        a1 <- assertEq "the first one starts" "held" first
        a2 <- other dir kill $ \second ->
            assertEq "a second process is refused" alreadyRunning second
        a3 <- other elsewhere kill $ \second ->
            assertEq "another folder is free" "held" second
        a4 <- assertEq "the same identity from another folder is refused" (Left alreadyRunning)
            =<< lockFiles (lockPaths (elsewhere </> "x") (Just (dir </> "identity.store")))
        pure (and [a1, a2, a3, a4])
    b <- assertEq "the file is left behind after a killed program" True =<< doesFileExist (dir </> "lock")
    c <- other dir kill $ \next -> assertEq "and does not keep the next one out" "held" next
    d <- assertEq "nor this process" (Right ()) =<< lockFiles (lockPaths dir Nothing)
    e <- other dir kill $ \late -> assertEq "which holds it from now on" alreadyRunning late
    removeLockFiles
    f <- assertEq "the delete takes the files away" False =<< doesFileExist (dir </> "lock")
    pure (and [a, b, c, d, e, f])
