-- SPDX-License-Identifier: Apache-2.0
-- | One program at a time on a data folder and on an identity (D25-61): a
-- second one would write its older state over the first one's.  Each holds an
-- operating system lock on a small file for as long as the process lives.
-- The system frees it when the process ends, however it ends, so a file left
-- behind never keeps anything from starting.  The lock is never given up
-- while the program runs, not by the full lock either.
module UmbraVox.App.InstanceLock
    ( lockPaths
    , lockFiles
    , removeLockFiles
    , alreadyRunning
    ) where

import Control.Exception (IOException, onException, try)
import Control.Monad (unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, makeAbsolute, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (SeekMode(..))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files
    ( deviceID, fileID, getFdStatus, getSymbolicLinkStatus, ownerModes, ownerReadMode, ownerWriteMode
    , setFileMode, unionFileModes )
import System.Posix.IO
    ( LockRequest(..), OpenFileFlags(..), OpenMode(..), closeFd, defaultFileFlags, openFd, setLock )
import System.Posix.Types (Fd)

alreadyRunning :: String
alreadyRunning = "UmbraVOX is already running with this data folder or identity. "
    ++ "Use that one, or close it and start again."

-- | The lock files of a run: of its data folder, and beside its identity
-- store, which may be somewhere else.
lockPaths :: FilePath -> Maybe FilePath -> [FilePath]
lockPaths dataDir store = (dataDir </> "lock") : maybe [] (\s -> [s ++ ".lock"]) store

-- | The files this process holds; the descriptors stay open.
held :: IORef [(FilePath, Fd)]
held = unsafePerformIO (newIORef [])
{-# NOINLINE held #-}

-- | Take every lock, or say why not.
lockFiles :: [FilePath] -> IO (Either String ())
lockFiles [] = pure (Right ())
lockFiles (path : more) = do
    taken <- try (lockOne path)
    case taken of
        Left (e :: IOException) -> pure (Left ("cannot lock " ++ path ++ ": " ++ show e))
        Right False -> pure (Left alreadyRunning)
        Right True -> lockFiles more

-- | 'False' when another process has it.  A file that was removed between
-- the opening and the lock is opened again.
lockOne :: FilePath -> IO Bool
lockOne given = do
    path <- makeAbsolute given
    mine <- map fst <$> readIORef held
    if path `elem` mine then pure True else do
        makeFolder (takeDirectory path)
        fd <- openFd path ReadWrite defaultFileFlags
            { creat = Just (ownerReadMode `unionFileModes` ownerWriteMode), nofollow = True, cloexec = True }
        got <- try (setLock fd (WriteLock, AbsoluteSeek, 0, 0)) `onException` closeFd fd
        case got of
            Left (_ :: IOException) -> False <$ closeFd fd
            Right () -> do
                still <- sameFile fd path
                if still
                    then True <$ atomicModifyIORef' held (\l -> ((path, fd) : l, ()))
                    else closeFd fd >> lockOne path

sameFile :: Fd -> FilePath -> IO Bool
sameFile fd path = do
    opened <- getFdStatus fd
    named <- try (getSymbolicLinkStatus path)
    pure $ case named of
        Left (_ :: IOException) -> False
        Right s -> (deviceID s, fileID s) == (deviceID opened, fileID opened)

-- | A folder that is missing is made for its owner alone.
makeFolder :: FilePath -> IO ()
makeFolder dir = do
    there <- doesDirectoryExist dir
    unless there $ do
        createDirectoryIfMissing True dir
        setFileMode dir ownerModes

-- | The last thing of a delete: the files go, the locks stay held until the
-- program ends.
removeLockFiles :: IO ()
removeLockFiles = readIORef held >>= mapM_ (remove . fst)
  where
    remove path = either (\(_ :: IOException) -> ()) id <$> try (removeFile path)
