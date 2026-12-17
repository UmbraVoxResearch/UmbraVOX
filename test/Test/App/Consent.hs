-- SPDX-License-Identifier: Apache-2.0
-- | The first-run DHT question (owner decisions 2026-12-17): asked only
-- with an identity store and no stored answer; no store, no terminal or
-- end of input means no and is not kept; a typed answer is kept in the
-- encrypted store; only y or yes means yes; a stored answer is used
-- without asking.
module Test.App.Consent (runTests) where

import Control.Exception (IOException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Consent (readDHTConsent, resolveDHTConsent, writeDHTConsent)
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (generateIdentityKey)
import UmbraVox.Identity.Store (createIdentityStore, unlockIdentityStore)

runTests :: IO Bool
runTests = do
    putStrLn "App.Consent"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "consent-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    results <- sequence
        [ testNoStore
        , testAnswers dir
        ]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    pure (and results)

-- | A reader that counts how often it is asked and gives @answer@.
countingReader :: Maybe String -> IO (IORef Int, IO (Maybe String))
countingReader answer = do
    n <- newIORef (0 :: Int)
    pure (n, modifyIORef' n (+ 1) >> pure answer)

-- | Without an identity store nothing is asked and the DHT stays off.
testNoStore :: IO Bool
testNoStore = do
    cfg <- newDefaultAppConfig
    writeIORef (cfgIdentityStore cfg) Nothing
    (n, reader) <- countingReader (Just "yes")
    on <- resolveDHTConsent cfg reader
    asked <- readIORef n
    kept <- writeDHTConsent cfg True
    assertEq "no store: not asked, off, nothing kept" (False, 0, True)
        (on, asked, either (const True) (const False) kept)

-- | One fresh store per case.
withStore :: FilePath -> String -> (AppConfig -> IO Bool) -> IO Bool
withStore dir name act = do
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    pw <- fromByteString (strToBS "consent test passphrase")
    e <- createIdentityStore (dir </> name) pw identity
    case e of
        Left err -> putStrLn ("  FAIL: consent store create: " ++ show err) >> pure False
        Right store -> do
            cfg <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg) (Just store)
            act cfg

testAnswers :: FilePath -> IO Bool
testAnswers dir = do
    a <- withStore dir "none.store" $ \cfg -> do
        (n, reader) <- countingReader Nothing
        on <- resolveDHTConsent cfg reader
        asked <- readIORef n
        stored <- readDHTConsent cfg
        assertEq "no terminal or end of input: asked once, off, not kept" (False, 1, Nothing)
            (on, asked, stored)
    b <- withStore dir "yes.store" $ \cfg -> do
        (_, reader) <- countingReader (Just "  Yes ")
        on <- resolveDHTConsent cfg reader
        stored <- readDHTConsent cfg
        (n2, reader2) <- countingReader (Just "no")
        again <- resolveDHTConsent cfg reader2
        asked2 <- readIORef n2
        assertEq "yes is kept and used next time without asking" (True, Just True, True, 0)
            (on, stored, again, asked2)
    c <- withStore dir "other.store" $ \cfg -> do
        (_, reader) <- countingReader (Just "sure")
        on <- resolveDHTConsent cfg reader
        stored <- readDHTConsent cfg
        assertEq "any answer but y or yes is no, and is kept" (False, Just False) (on, stored)
    d <- withStore dir "empty.store" $ \cfg -> do
        (_, reader) <- countingReader (Just "")
        on <- resolveDHTConsent cfg reader
        stored <- readDHTConsent cfg
        assertEq "an empty answer (Enter) is no, and is kept" (False, Just False) (on, stored)
    e <- withStore dir "unlock.store" $ \cfg -> do
        _ <- writeDHTConsent cfg True
        pw <- fromByteString (strToBS "consent test passphrase")
        r <- unlockIdentityStore (dir </> "unlock.store") pw
        case r of
            Left err -> putStrLn ("  FAIL: consent store unlock: " ++ show err) >> pure False
            Right store2 -> do
                cfg2 <- newDefaultAppConfig
                writeIORef (cfgIdentityStore cfg2) (Just store2)
                stored <- readDHTConsent cfg2
                assertEq "the answer survives an unlock" (Just True) stored
    pure (and [a, b, c, d, e])
