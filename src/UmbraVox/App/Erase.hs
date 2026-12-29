-- SPDX-License-Identifier: Apache-2.0
-- | Deleting everything (D25-08, D25-14): the identity store and its
-- temporary files, the message database with its side files, the preference
-- file, the log, the files the program saved in @DATA\/shared@ and
-- @DATA\/config@.
--
-- Only files the program names itself are removed: there is no recursive
-- delete, and nothing is opened or removed through a symbolic link.  A
-- marker (@DATA\/erasing@) is written first and removed last; a start that
-- finds it finishes the job ('finishPending').  The paths always come from
-- the program's own path functions.  The marker's text never chooses a file
-- to delete; it only stops a start that finds an identity file the marker
-- does not list: one of another setup, or one put back after the listed one
-- was deleted (the store's line is then taken out of the marker).
--
-- This is not a secure erasure ('warningText').
module UmbraVox.App.Erase
    ( Targets(..)
    , targetsFor
    , Outcome(..)
    , Pending(..)
    , eraseAll
    , eraseWith
    , eraseWithSteps
    , finishPending
    , markerPath
    , outcomeLines
    , warningText
    , isStoreTemp
    , isSharedName
    , encodePaths
    , decodePaths
    ) where

import Control.Concurrent.MVar (withMVar)
import Control.Exception (IOException, onException, try)
import Control.Monad (filterM, void, when)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Foreign.C.Error (Errno(..), eDQUOT, eNOSPC)
import GHC.IO.Exception (IOException(ioe_errno))
import Data.Char (isDigit, isHexDigit)
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import Data.List (isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe, maybeToList)
import System.Directory (getHomeDirectory, listDirectory, makeAbsolute, removeDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO (SeekMode(..), hFlush, hSeek)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
    (FileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, removeLink)
import System.Posix.IO
    (OpenFileFlags(..), OpenMode(..), closeFd, defaultFileFlags, fdToHandle, handleToFd, openFd)
import System.Posix.Unistd (fileSynchronise)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.InstanceLock (removeLockFiles)
import UmbraVox.App.DurableFile (Steps(..), realSteps, replaceFile, syncDirectoryWith)
import UmbraVox.App.Options (Options(..), configPath, currentOptions, dataDirectory)
import UmbraVox.App.Shutdown (releaseSecrets, shutdownNetworking)
import UmbraVox.App.Startup (expandHome, identityStorePathFromOptions)
import UmbraVox.Storage.Anthony (closeDB)

-- | What a delete removes and what it leaves, all as absolute paths.
data Targets = Targets
    { tgData :: FilePath
    , tgStore :: FilePath
    , tgFiles :: [FilePath]  -- ^ database, side files and log
    , tgConfig :: FilePath
    , tgKeep :: [FilePath]   -- ^ never removed: named at the end
    } deriving stock (Eq, Show)

-- | @inUse@ are the database and log paths the run uses: one that is not
-- the program's usual one is left and named.
targetsFor :: Options -> FilePath -> [FilePath] -> IO Targets
targetsFor opts store inUse = do
    dir <- makeAbsolute =<< dataDirectory opts
    store' <- makeAbsolute store
    configFile <- makeAbsolute =<< configPath opts
    used <- mapM makeAbsolute inUse
    passphrase <- mapM makeAbsolute (maybeToList (optPassphraseFile opts))
    let database = dir </> "umbravox.db"
        files = [ database ++ side | side <- ["", "-wal", "-shm", "-journal", ".salt", ".pref"] ]
            ++ [ dir </> "umbravox.log" ]
        config = dir </> "config"
        elsewhere = [ p | p <- configFile : used, p `notElem` (config : files) ]
    pure Targets
        { tgData = dir, tgStore = store', tgFiles = files, tgConfig = config
        , tgKeep = passphrase ++ elsewhere }

-- | What was not removed (with the reason) and what was left on purpose.
data Outcome = Outcome
    { ocLeft :: [(FilePath, String)]
    , ocKept :: [FilePath]
    , ocUnrecorded :: Bool
      -- ^ no marker could be written (the disk is full): a delete cut off
      -- or left incomplete is not finished by a later start
    } deriving stock (Eq, Show)

data Pending
    = NothingPending
    | Refused String    -- ^ nothing was removed
    | Finished Outcome
    deriving stock (Eq, Show)

markerPath :: FilePath -> FilePath
markerPath dir = dir </> "erasing"

-- | What the warning says before anything is removed.
warningText :: String
warningText =
    "Removes UmbraVOX's identity, contacts and its files in the data folder. It cannot "
    ++ "remove copies, backups, snapshots, files you saved or exported elsewhere, terminal "
    ++ "scrollback or swap, and an SSD may keep old blocks. A surviving copy of the identity "
    ++ "file is protected only by your passphrase. Your contacts are not told and keep your "
    ++ "name and keys. Text you copied is cleared from the clipboard, which not every "
    ++ "terminal allows."

-- | What the program says last.
outcomeLines :: FilePath -> Outcome -> [String]
outcomeLines marker (Outcome left kept unrecorded) =
    headline
    ++ [ "The disk was full, so the delete could not be recorded: had it been cut off,"
       | unrecorded ]
    ++ [ "no later start would have finished it." | unrecorded ]
    ++ [ "Left in place:" | not (null kept) ]
    ++ map ("  " ++) kept
    ++ [ "Files you saved or exported elsewhere are not touched." ]
  where
    headline
        | null left = [ "UmbraVOX deleted its identity, contacts and files." ]
        | otherwise =
            "NOT everything was deleted:"
            : [ "  " ++ path ++ " (" ++ why ++ ")" | (path, why) <- left ]
            ++ [ if unrecorded then "No later start removes these: remove them yourself."
                 else "The next start tries again. To stop that, remove " ++ marker ++ "." ]

-- | Stop the network, release the store, stop the log, then remove the
-- files.  'Left': the delete could not be recorded and no file was removed.
eraseAll :: AppConfig -> IO (Either String (FilePath, Outcome))
eraseAll cfg = do
    opts <- currentOptions
    stored <- identityStorePathFromOptions
    home <- getHomeDirectory
    database <- readIORef (cfgDBPath cfg)
    logFile <- readIORef (cfgDebugLogPath cfg)
    case stored of
        Nothing -> pure (Left "there is no identity store")
        Just store -> do
            done <- targetsFor opts store (map (expandHome home) [database, logFile]) >>= eraseWith cfg
            -- Nothing left over: the lock files go too, last.
            either (const (pure ())) (\(_, outcome) -> when (null (ocLeft outcome)) removeLockFiles) done
            pure done

eraseWith :: AppConfig -> Targets -> IO (Either String (FilePath, Outcome))
eraseWith = eraseWithSteps realSteps

-- | 'eraseWith', the marker written through @steps@ (a test fills the disk).
eraseWithSteps :: Steps -> AppConfig -> Targets -> IO (Either String (FilePath, Outcome))
eraseWithSteps steps cfg targets = do
    _ <- shutdownNetworking cfg "Session closed: delete"
    _ <- releaseSecrets cfg
    -- After the store is gone, so that nothing starts the helper again.
    readIORef (cfgHelp cfg) >>= mapM_ hcEnd
    logging <- silenceLog cfg
    closeDatabase cfg
    recorded <- try (writeMarker steps targets)
    -- A full disk does not keep the data (D25-63): the files are removed
    -- without a marker, which removing needs no room for.
    let go unrecorded = do
            outcome <- removeAll unrecorded targets
            done <- if unrecorded then pure outcome { ocUnrecorded = True } else dropMarker targets outcome
            pure (Right (markerPath (tgData targets), done))
    case recorded of
        Left (e :: IOException)
            | diskFull e -> exists (markerPath (tgData targets)) >>= go . not
            | otherwise -> do
                writeIORef (cfgEphemeral cfg) logging
                pure (Left ("the delete could not be recorded: " ++ show e))
        Right () -> go False

-- | No room, or no quota, for another file.
diskFull :: IOException -> Bool
diskFull e = maybe False ((`elem` [eNOSPC, eDQUOT]) . Errno) (ioe_errno e)

-- | No further line is logged: the switch, then a wait for a line that is
-- being written.  Gives the switch as it was.
silenceLog :: AppConfig -> IO Bool
silenceLog cfg = do
    before <- readIORef (cfgEphemeral cfg)
    writeIORef (cfgEphemeral cfg) True
    withMVar (cfgLogLock cfg) (\_ -> pure ())
    pure before

closeDatabase :: AppConfig -> IO ()
closeDatabase cfg = do
    open <- atomicModifyIORef' (cfgAnthonyDB cfg) (\db -> (Nothing, db))
    writeIORef (cfgDBEnabled cfg) False
    mapM_ (\db -> void (try (closeDB db) :: IO (Either IOException ()))) open

-- | The marker lists what is about to go, synced before anything does.
writeMarker :: Steps -> Targets -> IO ()
writeMarker steps t = putMarker steps t (tgStore t : tgFiles t ++ [tgConfig t])

putMarker :: Steps -> Targets -> [FilePath] -> IO ()
putMarker steps t = replaceFile steps "erasing.tmp" (markerPath (tgData t)) . encodePaths

readMarker :: FilePath -> IO [FilePath]
readMarker dir = decodePaths <$> BS.readFile (markerPath dir)

-- | One path on a line, in UTF-8.
encodePaths :: [FilePath] -> BS.ByteString
encodePaths = TE.encodeUtf8 . T.pack . unlines

decodePaths :: BS.ByteString -> [FilePath]
decodePaths = lines . T.unpack . TE.decodeUtf8With TE.lenientDecode

-- | Once the identity store is gone the marker no longer lists it, so that
-- a file put back there (a restored backup) is not deleted unasked.
unlistStore :: Targets -> IO [(FilePath, String)]
unlistStore t = either failed (const []) <$> try rewrite
  where
    rewrite = readMarker (tgData t) >>= putMarker realSteps t . filter (/= tgStore t)
    failed (e :: IOException) =
        [(markerPath (tgData t), "it still lists the identity file: " ++ show e)]

-- | At the start of the program, before anything else: finish a delete
-- that was begun.
finishPending :: IO Pending
finishPending = do
    opts <- currentOptions
    dir <- makeAbsolute =<< dataDirectory opts
    there <- statusOf (markerPath dir)
    case there of
        Right Nothing -> pure NothingPending
        Right (Just s) | isRegularFile s -> do
            stored <- identityStorePathFromOptions
            targets <- targetsFor opts (fromMaybe (dir </> "identity.store") stored) []
            finishWith targets =<< readMarker dir
        _ -> pure (Refused (markerPath dir ++ " is not a plain file; remove it to start."))

finishWith :: Targets -> [FilePath] -> IO Pending
finishWith t recorded = do
    other <- (&& tgStore t `notElem` recorded) <$> exists (tgStore t)
    if other
        then pure (Refused ("A delete was begun and not finished (" ++ markerPath (tgData t)
            ++ "). It does not cover the identity file found now (" ++ tgStore t
            ++ "). Nothing was removed. To keep this identity, remove the marker and start again. "
            ++ "If the start was set up differently then, start as before to finish it."))
        else do
            outcome <- removeAll False t
            stray <- filterM exists
                [ p | p <- recorded, p `notElem` tgKeep t, p `notElem` map fst (ocLeft outcome) ]
            let named = [ (p, "recorded for deletion, but this start does not use it") | p <- stray ]
            Finished <$> dropMarker t outcome { ocLeft = ocLeft outcome ++ named }

-- | The marker goes last, and only when nothing was left.
dropMarker :: Targets -> Outcome -> IO Outcome
dropMarker t outcome
    | null (ocLeft outcome) = do
        left <- removeNamed (markerPath (tgData t))
        synced <- syncFolder (tgData t)
        pure outcome { ocLeft = left ++ synced }
    | otherwise = pure outcome

-- | The store first; the configuration file only when all else went, so
-- that a second try is set up as the first.
removeAll :: Bool -> Targets -> IO Outcome
removeAll unrecorded t = do
    let kept = tgKeep t
        mine = filter (`notElem` kept)
    storeLeft <- removeStore kept (tgStore t)
    unlisted <- if null storeLeft && not unrecorded then unlistStore t else pure []
    filesLeft <- concat <$> mapM removeNamed (mine (tgFiles t))
    markerTemps <- removeMatching isMarkerTemp (tgData t)
    sharedLeft <- removeShared kept (tgData t </> "shared")
    let first = storeLeft ++ unlisted ++ filesLeft ++ markerTemps ++ sharedLeft
    configLeft <- if null first
        then concat <$> mapM removeNamed (mine [tgConfig t])
        else pure []
    synced <- syncFolder (tgData t)
    keptThere <- filterM exists kept
    pure (Outcome (first ++ configLeft ++ synced) keptThere False)

-- | The store and what a failed save left beside it: the salt is written
-- over and synced before each is removed, then the folder is synced.
removeStore :: [FilePath] -> FilePath -> IO [(FilePath, String)]
removeStore kept store = do
    let folder = takeDirectory store
    main' <- if store `elem` kept then pure [] else removeSalted store
    names <- namesIn folder
    temps <- case names of
        Left why -> pure [(folder, why)]
        Right found -> concat <$> mapM removeSalted
            [ p | n <- found, isStoreTemp n, let p = folder </> n, p `notElem` kept ]
    synced <- syncFolder folder
    pure (main' ++ temps ++ synced)

removeSalted :: FilePath -> IO [(FilePath, String)]
removeSalted path = statusOf path >>= \there -> case there of
    Right (Just s) | isRegularFile s -> do
        over <- try (overwriteSalt path)
        gone <- removeNamed path
        pure $ gone ++ case over of
            Left (e :: IOException) -> [(path, "its salt could not be written over: " ++ show e)]
            Right () -> []
    _ -> removeNamed path

-- | Zeros over the salt (after the 8 magic bytes and the version byte), in
-- place and synced.  A link is refused.
overwriteSalt :: FilePath -> IO ()
overwriteSalt path = do
    fd <- openFd path WriteOnly defaultFileFlags { nofollow = True }
    h <- fdToHandle fd `onException` closeFd fd
    hSeek h AbsoluteSeek 9
    BS.hPut h (BS.replicate 32 0)
    hFlush h
    synced <- handleToFd h
    fileSynchronise synced `onException` closeFd synced
    closeFd synced

removeShared :: [FilePath] -> FilePath -> IO [(FilePath, String)]
removeShared kept folder = statusOf folder >>= \there -> case there of
    Right Nothing -> pure []
    Right (Just s) | isDirectory s -> do
        names <- namesIn folder
        left <- case names of
            Left why -> pure [(folder, why)]
            Right found -> concat <$> mapM removeNamed
                [ p | n <- found, isSharedName n, let p = folder </> n, p `notElem` kept ]
        -- Only an empty folder goes; other files stay with it.
        _ <- try (removeDirectory folder) :: IO (Either IOException ())
        pure left
    _ -> pure [(folder, "not a folder (a link is not followed)")]

removeMatching :: (FilePath -> Bool) -> FilePath -> IO [(FilePath, String)]
removeMatching wanted folder = namesIn folder >>= \names -> case names of
    Left why -> pure [(folder, why)]
    Right found -> concat <$> mapM (removeNamed . (folder </>)) (filter wanted found)

-- | Remove one plain file.  A missing one is fine; anything else under the
-- name stays and is named.
removeNamed :: FilePath -> IO [(FilePath, String)]
removeNamed path = statusOf path >>= \there -> case there of
    Left why -> pure [(path, why)]
    Right Nothing -> pure []
    Right (Just s)
        | not (isRegularFile s) -> pure [(path, "not a plain file (a link is not followed)")]
        | otherwise -> either (\(e :: IOException) -> [(path, show e)]) (const []) <$> try (removeLink path)

statusOf :: FilePath -> IO (Either String (Maybe FileStatus))
statusOf path = try (getSymbolicLinkStatus path) >>= \r -> pure $ case r of
    Right s -> Right (Just s)
    Left (e :: IOException)
        | isDoesNotExistError e -> Right Nothing
        | otherwise -> Left (show e)

exists :: FilePath -> IO Bool
exists path = statusOf path >>= \there -> pure $ case there of
    Right Nothing -> False
    _ -> True

-- | The names in a folder; none when there is no folder.
namesIn :: FilePath -> IO (Either String [FilePath])
namesIn folder = try (listDirectory folder) >>= \r -> pure $ case r of
    Right names -> Right names
    Left (e :: IOException)
        | isDoesNotExistError e -> Right []
        | otherwise -> Left (show e)

syncFolder :: FilePath -> IO [(FilePath, String)]
syncFolder folder = exists folder >>= \there ->
    if not there
        then pure []
        else either (\(e :: IOException) -> [(folder, "not synced: " ++ show e)]) (const [])
            <$> try (syncDirectoryWith fileSynchronise folder)

-- | A temporary file of an identity store save ('replaceFile' with
-- @identity-store.tmp@ puts a number inside the name).
isStoreTemp :: FilePath -> Bool
isStoreTemp = numbered "identity-store"

isMarkerTemp :: FilePath -> Bool
isMarkerTemp = numbered "erasing"

numbered :: String -> String -> Bool
numbered stem name = case stripPrefix stem name of
    Just rest | ".tmp" `isSuffixOf` rest ->
        all (\c -> isHexDigit c || c == '-') (take (length rest - 4) rest)
    _ -> False

-- | A file the program saves in @DATA\/shared@: a card's picture or text
-- (@card-own-DATE@ or @card-XXXXXXXX-DATE@), or one written aside.
isSharedName :: FilePath -> Bool
isSharedName name
    | Just tag <- stripPrefix ".new-" name = length tag == 24 && all isHexDigit tag
    | Just rest <- stripPrefix "card-" name = any (cardRest rest) [".png", ".txt"]
    | otherwise = False
  where
    cardRest rest ext = ext `isSuffixOf` rest && cardStem (take (length rest - length ext) rest)
    cardStem stem = case break (== '-') stem of
        (who, '-' : date) -> (who == "own" || length who == 8 && all isHexDigit who) && isDay date
        _ -> False
    isDay date = length date == 10 && and (zipWith daySign "dddd-dd-dd" date)
    daySign 'd' c = isDigit c
    daySign _ c = c == '-'
