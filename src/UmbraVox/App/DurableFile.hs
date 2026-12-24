-- SPDX-License-Identifier: Apache-2.0
-- | A file write that is done only when a power cut cannot undo it
-- (L22-13): a new owner-only temporary file, synced, moved into place, and
-- the directory synced.  Without the last step a rename that was reported
-- can be undone for some seconds, and the old file is back.
--
-- A failure of any step is a failed write (an exception).  A failure after
-- the move (the directory sync) leaves the new file in place when an old
-- one was replaced: it is complete, but not known to stay.
--
-- The steps are parameters so that the tests can show their order and fail
-- one; the program always uses 'realSteps'.
module UmbraVox.App.DurableFile
    ( Steps(..)
    , realSteps
    , syncDirectoryWith
    , replaceFile
    , createFile
    ) where

import Control.Exception (IOException, bracketOnError, catch, finally, onException, throwIO, try)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Foreign.C.Error (Errno(..), eINVAL, eNOTSUP, eOPNOTSUPP)
import GHC.IO.Exception (IOException(ioe_errno))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, removeFile, renameFile)
import System.FilePath (dropTrailingPathSeparator, takeDirectory)
import System.IO (hClose, hFlush, openBinaryTempFile)
import System.Posix.Files (createLink, ownerModes, ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import System.Posix.IO (OpenMode(..), closeFd, defaultFileFlags, handleToFd, openFd)
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise)

-- | The steps after the bytes are written.
data Steps = Steps
    { stepSyncFile :: FilePath -> Fd -> IO ()  -- ^ the temporary file
    , stepRename   :: FilePath -> FilePath -> IO ()
    , stepSyncDir  :: FilePath -> IO ()
    }

realSteps :: Steps
realSteps = Steps
    { stepSyncFile = \_ fd -> fileSynchronise fd
    , stepRename = renameFile
    , stepSyncDir = syncDirectory
    }

syncDirectory :: FilePath -> IO ()
syncDirectory = syncDirectoryWith fileSynchronise

-- | Sync a directory with @sync@.  A file system that cannot sync a
-- directory (EINVAL, ENOTSUP) is not a failure.
syncDirectoryWith :: (Fd -> IO ()) -> FilePath -> IO ()
syncDirectoryWith sync dir = do
    fd <- openFd dir ReadOnly defaultFileFlags
    (sync fd `catch` unsupported) `finally` closeFd fd
  where
    unsupported :: IOException -> IO ()
    unsupported e = unless (cannotSync (ioe_errno e)) (throwIO e)
    cannotSync = maybe False ((`elem` [eINVAL, eNOTSUP, eOPNOTSUPP]) . Errno)

-- | Write @bytes@ to @path@ (mode @0600@), replacing what is there.
--
-- A missing parent directory is created @0700@; an existing one is never
-- re-permissioned.
replaceFile :: Steps -> String -> FilePath -> ByteString -> IO ()
replaceFile steps template path bytes = do
    made <- makeDirectory (takeDirectory path)
    writeAside steps template path bytes (\tmp -> stepRename steps tmp path) made (pure ())

-- | 'replaceFile' for a file that must not exist yet, in a directory that
-- must: nothing is ever overwritten, and after a failure the file is not
-- there.
createFile :: Steps -> String -> FilePath -> ByteString -> IO ()
createFile steps template path bytes =
    writeAside steps template path bytes (\tmp -> createLink tmp path >> quietly (removeFile tmp))
        [] (quietly (removeFile path))

-- | Write and sync the temporary file, put it in place, sync the
-- directory of @path@ and then @above@.  @undo@ runs when such a sync fails.
writeAside
    :: Steps -> String -> FilePath -> ByteString -> (FilePath -> IO ()) -> [FilePath] -> IO () -> IO ()
writeAside steps template path bytes place above undo = do
    let dir = takeDirectory path
    -- A write that fails (a full disk) leaves no temporary file behind; the
    -- target is touched only by @place@, and the first error is the one
    -- reported.
    bracketOnError (openBinaryTempFile dir template) discard $ \(tmp, h) -> do
        BS.hPut h bytes
        hFlush h
        fd <- handleToFd h
        stepSyncFile steps tmp fd `finally` closeFd fd
        setFileMode tmp (ownerReadMode `unionFileModes` ownerWriteMode)
        place tmp
    mapM_ (stepSyncDir steps) (dir : above) `onException` undo
  where
    discard (tmp, h) = quietly (hClose h) >> quietly (removeFile tmp)

-- | Create @dir@ if it is missing.  The answer is the directories whose new
-- entries must be synced besides @dir@ itself: the parent of every
-- directory created, from the deepest up.
makeDirectory :: FilePath -> IO [FilePath]
makeDirectory dir = do
    missing <- missingFrom (dropTrailingPathSeparator dir)
    case missing of
        [] -> pure []
        _ -> do
            createDirectoryIfMissing True dir
            setFileMode dir ownerModes
            pure (map takeDirectory missing)
  where
    missingFrom d = do
        there <- doesDirectoryExist d
        if there || takeDirectory d == d
            then pure []
            else (d :) <$> missingFrom (takeDirectory d)

quietly :: IO () -> IO ()
quietly act = void (try act :: IO (Either IOException ()))
