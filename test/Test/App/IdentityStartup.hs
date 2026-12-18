-- SPDX-License-Identifier: Apache-2.0
-- | Tests for encrypted persistent identity startup (MVP-ID-02, AT-08).
--
-- Exercises the exact startup path: first launch creates the store, a
-- restart unlocks the same identity and contacts, and a wrong passphrase
-- fails closed (the process would exit).
module Test.App.IdentityStartup (runTests) where

import Control.Exception (SomeException, try)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import System.Directory
    ( createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive )
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files
    ( ownerReadMode, ownerWriteMode, setFileMode, unionFileModes )

import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Startup
    ( addPersistentContact, confirmNewPassphrase, identityStorePassphraseGuidance
    , initializePersistentIdentity
    , markPersistentContactVerified, newDefaultAppConfig
    , removePersistentContact )
import UmbraVox.Chat.Contacts (contactCount, verifiedContacts)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..), identityStoreContacts)

runTests :: IO Bool
runTests = do
    putStrLn "App.IdentityStartup"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "identity-startup-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
    createDirectoryIfMissing True dir
    let storePath = dir </> "identity.store"
        pwPath = dir </> "passphrase"
    C8.writeFile pwPath "correct horse battery staple\n"
    setFileMode pwPath (ownerReadMode `unionFileModes` ownerWriteMode)
    saved <- currentOptions
    setOptions saved { optIdentityStore = Just storePath, optPassphraseFile = Just pwPath }
    results <- withCleanup (sequence
        [ testFirstLaunch storePath
        , testRestartPreservesIdentity storePath
        , testContactPersistence storePath
        , testWrongPassphrase pwPath dir
        , testPassphraseGuidance
        , testConfirmNewPassphrase
        ]) (cleanup saved dir)
    pure (and results)
  where
    withCleanup action cleanupAction = do
        r <- try action :: IO (Either SomeException [Bool])
        _ <- cleanupAction
        case r of
            Left e -> do
                putStrLn ("  FAIL: exception: " ++ show e)
                pure [False]
            Right xs -> pure xs
    cleanup saved dir = do
        setOptions saved
        _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
        pure ()

-- | First launch creates the store and installs the identity.
testFirstLaunch :: FilePath -> IO Bool
testFirstLaunch storePath = do
    cfg <- newDefaultAppConfig
    identity <- initializePersistentIdentity cfg
    mStore <- readIORef (cfgIdentityStore cfg)
    a <- assertEq "store handle installed" True (maybe False (const True) mStore)
    mIdentity <- readIORef (cfgIdentity cfg)
    b <- assertEq "identity installed" True
        (maybe False (\ik -> ikEd25519Public ik == ikEd25519Public identity) mIdentity)
    exists <- doesFileExist storePath
    c <- assertEq "store file exists" True exists
    case mStore of
        Nothing -> pure (a && b && c)
        Just store -> do
            contacts <- identityStoreContacts store
            d <- assertEq "fresh store has no contacts" 0 (length contacts)
            pure (a && b && c && d)

-- | A restart unlocks the same identity (public keys unchanged).
testRestartPreservesIdentity :: FilePath -> IO Bool
testRestartPreservesIdentity _storePath = do
    cfg1 <- newDefaultAppConfig
    identity1 <- initializePersistentIdentity cfg1
    cfg2 <- newDefaultAppConfig
    identity2 <- initializePersistentIdentity cfg2
    a <- assertEq "Ed25519 public key survives restart"
        (ikEd25519Public identity1) (ikEd25519Public identity2)
    b <- assertEq "X25519 public key survives restart"
        (ikX25519Public identity1) (ikX25519Public identity2)
    pure (a && b)

-- | Contacts added in one process survive a restart with their verified
-- flag, and removal persists too.
testContactPersistence :: FilePath -> IO Bool
testContactPersistence _storePath = do
    cfg <- newDefaultAppConfig
    _ <- initializePersistentIdentity cfg
    -- Build a syntactically valid contact with a matching fingerprint.
    let edPub = C8.pack (replicate 32 'a')
        xPub = C8.pack (replicate 32 'b')
    mfp <- identityFingerprint edPub xPub
    case mfp of
        Nothing -> do
            putStrLn "  FAIL: contact fingerprint"
            pure False
        Just fp -> do
            let contact = StoredContact
                    { scFingerprint = fp
                    , scEd25519Public = edPub
                    , scX25519Public = xPub
                    , scName = Just "bob"
                    , scVerified = False
                    , scEndpoints = [InvEndpoint "198.51.100.9" 8443]
                    , scCapability = BS.empty
                    , scRelays = []
                    , scState = ContactAccepted, scCardToken = BS.empty
                    }
            eAdd <- addPersistentContact cfg contact
            a <- case eAdd of
                Right () -> pure True
                Left e -> do
                    putStrLn ("  FAIL: add contact: " ++ show e)
                    pure False
            eVer <- markPersistentContactVerified cfg fp True
            b <- case eVer of
                Right () -> pure True
                Left e -> do
                    putStrLn ("  FAIL: verify contact: " ++ show e)
                    pure False
            -- Restart: contacts and the verified flag must come back.
            cfg2 <- newDefaultAppConfig
            _ <- initializePersistentIdentity cfg2
            cl2 <- readIORef (cfgContacts cfg2)
            c <- assertEq "contact survives restart" 1 (contactCount cl2)
            d <- assertEq "verified flag survives restart" 1 (length (verifiedContacts cl2))
            eRem <- removePersistentContact cfg2 fp
            e <- case eRem of
                Right () -> pure True
                Left err -> do
                    putStrLn ("  FAIL: remove contact: " ++ show err)
                    pure False
            cfg3 <- newDefaultAppConfig
            _ <- initializePersistentIdentity cfg3
            cl3 <- readIORef (cfgContacts cfg3)
            f <- assertEq "removal survives restart" 0 (contactCount cl3)
            pure (a && b && c && d && e && f)

-- | A wrong passphrase fails closed: the startup path exits instead of
-- silently generating a new identity.
testWrongPassphrase :: FilePath -> FilePath -> IO Bool
testWrongPassphrase pwPath dir = do
    let badPw = dir </> "bad-passphrase"
    C8.writeFile badPw "wrong passphrase\n"
    setFileMode badPw (ownerReadMode `unionFileModes` ownerWriteMode)
    good <- currentOptions
    setOptions good { optPassphraseFile = Just badPw }
    cfg <- newDefaultAppConfig
    result <- try (initializePersistentIdentity cfg)
        :: IO (Either ExitCode IdentityKey)
    setOptions good { optPassphraseFile = Just pwPath }
    case result of
        Left (ExitFailure _) -> do
            putStrLn "  PASS: wrong passphrase fails closed"
            pure True
        Left ExitSuccess -> do
            putStrLn "  FAIL: wrong passphrase exited successfully"
            pure False
        Right _ -> do
            putStrLn "  FAIL: wrong passphrase unlocked the store"
            pure False

-- | T15 / M36E.10: the guidance shown before a new store is created states
-- the known weakness (fast offline guessing of a copied store file), what
-- passphrase to choose, and that it cannot be recovered.
testPassphraseGuidance :: IO Bool
testPassphraseGuidance = do
    let text = unwords (words (unlines identityStorePassphraseGuidance))
        has sub = sub `isInfixOf` text
    assertEq "passphrase guidance states weakness, choice and loss" True
        (has "offline" && has "copies the store file" && has "six random diceware words"
            && has "cannot be recovered")

-- | MVP-07 / M36E.10: a new store's passphrase is read twice.  Equal
-- entries give the passphrase; a mismatch asks again; three mismatches, an
-- empty entry or an unreadable terminal give Nothing (fail closed).
testConfirmNewPassphrase :: IO Bool
testConfirmNewPassphrase = do
    let run answers = do
            ref <- newIORef answers
            asked <- newIORef (0 :: Int)
            let prompt = do
                    atomicModifyIORef' asked (\n -> (n + 1, ()))
                    next <- atomicModifyIORef' ref (\xs -> case xs of
                        (x : rest) -> (rest, x)
                        []         -> ([], Nothing))
                    traverse (fromByteString . C8.pack) next
            r <- confirmNewPassphrase 3 prompt (const (pure ()))
            n <- readIORef asked
            v <- traverse toByteString r
            pure (v, n)
    a <- run [Just "correct horse", Just "correct horse"]
    t1 <- assertEq "equal entries accepted" (Just (C8.pack "correct horse"), 2) a
    b <- run [Just "secret one", Just "secret 0ne", Just "secret one", Just "secret one"]
    t2 <- assertEq "a mismatch asks again" (Just (C8.pack "secret one"), 4) b
    c <- run (concat (replicate 3 [Just "aaaa", Just "bbbb"]) ++ [Just "aaaa", Just "aaaa"])
    t3 <- assertEq "three mismatches give no passphrase" (Nothing, 6) c
    d <- run [Just "only once", Nothing]
    t4 <- assertEq "an unreadable confirmation gives no passphrase" (Nothing, 2) d
    pure (and [t1, t2, t3, t4])
