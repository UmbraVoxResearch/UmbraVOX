-- SPDX-License-Identifier: Apache-2.0
-- | The display name (D22-41, review R20): asked before the passphrase of
-- a new store, optional, stored, the same over restarts, refused when it
-- holds control characters or is too long.
module Test.App.DisplayName (runTests) where

import Control.Exception (finally)
import Control.Monad (void)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.DisplayName
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.Startup
    ( PassphraseEntry(..), initializeIdentityWith, newDefaultAppConfig )
import UmbraVox.Crypto.SecureBytes (fromByteString)
import qualified Data.ByteString.Char8 as C8

runTests :: IO Bool
runTests = do
    putStrLn "Test.App.DisplayName"
    putStrLn (replicate 40 '-')
    a <- testCheck
    b <- testChoose
    c <- testFirstStartAndRestart
    pure (a && b && c)

testCheck :: IO Bool
testCheck = do
    let ok = either (const False) (const True) . checkDisplayName
    x <- assertEq "trimmed; empty is allowed" (Right (Just "Ada B"), Right Nothing)
        (checkDisplayName "  Ada B ", checkDisplayName "   ")
    y <- assertEq "control characters, escape, non-ASCII and over-long are refused"
        [False, False, False, False, False]
        (map ok ["a\tb", "a\ESC[2J", "a\DEL", "caf\233", replicate 65 'n'])
    z <- assertEq "64 characters are allowed" True (ok (replicate 64 'n'))
    pure (x && y && z)

testChoose :: IO Bool
testChoose = do
    answers <- newIORef ["a\tb", "Ada"]
    said <- newIORef (0 :: Int)
    let next = atomicModifyIORef' answers (\as -> (drop 1 as, concat (take 1 as)))
        entry = fmap (\x -> if null x then Nothing else Just x) next
    r <- chooseDisplayName 3 entry (\_ -> modifyIORef' said (+ 1))
    n <- readIORef said
    a <- assertEq "a refused entry is said and asked again" (Just "Ada", 1) (r, n)
    b <- chooseDisplayName 3 (pure Nothing) (\_ -> pure ()) >>= assertEq "no terminal: random name" Nothing
    c <- chooseDisplayName 2 (pure (Just "x\ay")) (\_ -> pure ())
        >>= assertEq "after the attempts: random name" Nothing
    pure (a && b && c)

passphrase :: String
passphrase = "correct horse battery staple orbit lantern"

testFirstStartAndRestart :: IO Bool
testFirstStartAndRestart = do
    tmp <- getProjectTmpDir
    let dir = tmp </> "display-name-test"
    removePathForcibly dir
    createDirectoryIfMissing True dir
    saved <- currentOptions
    setOptions saved { optIdentityStore = Just (dir </> "identity.store"), optPassphraseFile = Nothing }
    body dir `finally` (setOptions saved >> removePathForcibly dir)
  where
    body _ = do
        asked <- newIORef ([] :: [String])
        let typed = Just . TypedPassphrase <$> fromByteString (C8.pack passphrase)
            pass = modifyIORef' asked (++ ["passphrase"]) >> typed
            name = askDisplayName (modifyIORef' asked (++ ["name"]) >> pure (Just "Ada")) (\_ -> pure ())
            start onNew = do
                cfg <- newDefaultAppConfig
                void (initializeIdentityWith onNew cfg (Just pass))
                _ <- keepDisplayName cfg
                pure cfg
        first <- start name >>= readIORef . cfgDisplayName
        order <- readIORef asked
        writeIORef asked []
        again <- start name >>= readIORef . cfgDisplayName
        later <- readIORef asked
        a <- assertEq "first start: the name is asked before the passphrase" ("Ada", ["name"])
            (first, take 1 order)
        b <- assertEq "restart: same name, not asked again" ("Ada", ["passphrase"]) (again, later)
        -- A run-only change is not written.
        cfg <- start name
        writeIORef (cfgEphemeral cfg) True
        writeIORef (cfgDisplayName cfg) "Passing"
        _ <- keepDisplayName cfg
        kept <- start name >>= readIORef . cfgDisplayName
        c <- assertEq "an ephemeral run keeps the stored name" "Ada" kept
        pure (a && b && c)
