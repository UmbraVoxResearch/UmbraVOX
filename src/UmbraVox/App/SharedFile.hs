-- SPDX-License-Identifier: Apache-2.0
-- | Files the user saves to give to others (D22-34): one folder,
-- @DATA/shared@.  A file is made under a new name with owner-only
-- permissions and then moved into place, so nothing is written through a
-- symbolic link and no partial file is left.  An existing file is replaced
-- only when the caller says so.
module UmbraVox.App.SharedFile
    ( SaveResult(..)
    , saveShared
    ) where

import Control.Exception (IOException, bracketOnError, catch, onException, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
    ( FileStatus, createLink, getSymbolicLinkStatus, isDirectory, isRegularFile, removeLink, rename
    , setFileMode )
import System.Posix.IO (OpenFileFlags(..), OpenMode(..), closeFd, defaultFileFlags, fdToHandle, openFd)
import Text.Printf (printf)

import UmbraVox.App.Options (currentOptions, dataDirectory)
import UmbraVox.Crypto.Random (randomBytes)

data SaveResult
    = SavedFiles [FilePath]  -- ^ written: the full paths
    | FilesExist [FilePath]  -- ^ nothing written: these are there already
    | SaveFailed String
    deriving stock (Eq, Show)

-- | Save each @(extension, contents)@ as @base ++ extension@ in the folder.
saveShared :: Bool -> String -> [(String, BS.ByteString)] -> IO SaveResult
saveShared replace base files = run `catch` \(e :: IOException) -> pure (SaveFailed (show e))
  where
    run = do
        folder <- makeAbsolute . (</> "shared") =<< dataDirectory =<< currentOptions
        createDirectoryIfMissing True (takeDirectory folder)
        ready <- ensureFolder folder
        let targets = [ (folder </> (base ++ ext), body) | (ext, body) <- files ]
        states <- mapM (statusOf . fst) targets
        if not ready then pure (SaveFailed (folder ++ " is not a folder (a link is refused)"))
        else case [ p | ((p, _), Just s) <- zip targets states, not (isRegularFile s) ] of
            (p : _) -> pure (SaveFailed (p ++ " is not a plain file (a link is refused)"))
            [] -> do
                present <- filterM (fmap (maybe False (const True)) . statusOf) (map fst targets)
                if not replace && not (null present) then pure (FilesExist present) else do
                    writeAll replace folder targets
                    pure (SavedFiles (map fst targets))

statusOf :: FilePath -> IO (Maybe FileStatus)
statusOf path = (Just <$> getSymbolicLinkStatus path) `catch` \e ->
    if isDoesNotExistError e then pure Nothing else throwIO e

-- | Make the folder if missing; 'False' when something else has its name.
ensureFolder :: FilePath -> IO Bool
ensureFolder folder = do
    found <- statusOf folder
    case found of
        Just s -> pure (isDirectory s)
        Nothing -> do
            createDirectoryIfMissing False folder
            setFileMode folder 0o700
            pure True

-- | Write every file aside first, then move each into place; on a failure
-- the files made aside (and, without @replace@, those already moved) go.
writeAll :: Bool -> FilePath -> [(FilePath, BS.ByteString)] -> IO ()
writeAll replace folder targets = do
    names <- forM targets $ \_ -> do
        tag <- randomBytes 12
        pure (folder </> (".new-" ++ concatMap (printf "%02x") (BS.unpack tag)))
    let aside = zip names targets
    (forM_ aside (\(temp, (_, body)) -> writeNew temp body) >> place [] aside)
        `onException` mapM_ remove names
  where
    place _ [] = pure ()
    place done ((temp, (path, _)) : rest) = do
        unless replace (createLink temp path `onException` mapM_ remove done)
        if replace then rename temp path else removeLink temp
        place (path : done) rest
    remove p = (try (removeLink p) :: IO (Either IOException ())) >> pure ()

writeNew :: FilePath -> BS.ByteString -> IO ()
writeNew path body = bracketOnError
    (openFd path WriteOnly defaultFileFlags { creat = Just 0o600, exclusive = True, nofollow = True }
        >>= \fd -> fdToHandle fd `onException` closeFd fd)
    hClose
    (\h -> BS.hPut h body >> hClose h)
