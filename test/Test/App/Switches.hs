-- SPDX-License-Identifier: Apache-2.0
-- | The privacy switches (owner decisions 2026-12-17, "Slider names,
-- defaults and switches"): everything off by default and Dusk; the stop,
-- DHT and LAN kept in the encrypted identity store and read back; a stored
-- stop the build does not allow, and values this version did not write,
-- are ignored; old stop names are not accepted.
module Test.App.Switches (runTests) where

import Control.Exception (IOException, try)
import Data.IORef (readIORef, writeIORef)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Config (AppConfig(..), ReachMode(..))
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.App.Switches
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (generateIdentityKey)
import UmbraVox.Identity.Store
    ( IdentityStore, createIdentityStore, identityStoreSetSetting, identityStoreSetting )
import UmbraVox.TUI.RuntimeReach (setReachMode, setReachModeFor)
import UmbraVox.TUI.Types (asConfig)
import Test.TUI.Sim.Util (mkTestState)

runTests :: IO Bool
runTests = do
    putStrLn "App.Switches"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "switches-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    results <- sequence
        [testDefaults, testNames, testNoStore, testRoundTrip dir, testIgnored dir, testEnvThisRunOnly dir]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    pure (and results)

testDefaults :: IO Bool
testDefaults = do
    cfg <- newDefaultAppConfig
    v <- (,,,) <$> readIORef (cfgReachMode cfg) <*> readIORef (cfgWantLAN cfg)
              <*> readIORef (cfgMDNSEnabled cfg) <*> readIORef (cfgWantDHT cfg)
    assertEq "defaults: Dusk, LAN off (switch and running), DHT switch off" (Dusk, False, False, False) v

testNames :: IO Bool
testNames = assertEq "stop names round trip; old names and Umbra refused"
    (map Just [minBound .. maxBound], [Nothing, Nothing, Nothing, Nothing, Nothing])
    ( map (parseReachModeName . reachModeName) [minBound .. maxBound :: ReachMode]
    , map parseReachModeName ["chaste", "selective", "private", "promiscuous", "umbra"] )

-- | Without a store nothing is loaded and a change lasts for this run only.
testNoStore :: IO Bool
testNoStore = do
    cfg <- newDefaultAppConfig
    writeIORef (cfgIdentityStore cfg) Nothing
    (loaded, notice) <- loadSwitches cfg [minBound .. maxBound]
    r <- storeSwitch cfg dhtKey True
    assertEq "no store: nothing loaded, nothing kept, no notice" (True, Left NoStore, Nothing)
        (null loaded, r, notice)

newStore :: FilePath -> String -> IO (Maybe IdentityStore)
newStore dir name = do
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    pw <- fromByteString (strToBS "switches test passphrase")
    e <- createIdentityStore (dir </> name) pw identity
    either (\err -> putStrLn ("  FAIL: store create: " ++ show err) >> pure Nothing) (pure . Just) e

-- | What one run stores, the next run (a fresh configuration on the same
-- store) reads back.
testRoundTrip :: FilePath -> IO Bool
testRoundTrip dir = do
    mStore <- newStore dir "round.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            cfg <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg) (Just store)
            rs <- sequence [storeReachMode cfg Penumbra, storeSwitch cfg dhtKey True, storeSwitch cfg lanKey False]
            cfg2 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg2) (Just store)
            _ <- loadSwitches cfg2 [Penumbra, Dusk, Twilight]
            v <- (,,) <$> readIORef (cfgReachMode cfg2) <*> readIORef (cfgWantDHT cfg2) <*> readIORef (cfgWantLAN cfg2)
            assertEq "stored stop and switches are read back" (True, (Penumbra, True, False))
                (all (either (const False) (const True)) rs, v)

-- | Security review 2026-12-17, M6: a stored stop the build does not offer
-- gives Dusk (narrower); a stop this version cannot read gives the
-- strictest stop offered, never a wider one; both with a notice.  Unknown
-- switch values are ignored (off stays).
testIgnored :: FilePath -> IO Bool
testIgnored dir = do
    mStore <- newStore dir "ignored.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            cfg <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg) (Just store)
            _ <- storeReachMode cfg Daylight
            _ <- identityStoreSetSetting store dhtKey (Just (C8.pack "maybe"))
            _ <- identityStoreSetSetting store lanKey (Just (C8.pack "ON"))
            (_, n1) <- loadSwitches cfg [Penumbra, Dusk, Twilight]
            v <- (,,) <$> readIORef (cfgReachMode cfg) <*> readIORef (cfgWantDHT cfg) <*> readIORef (cfgWantLAN cfg)
            a <- assertEq "a stop the build does not offer gives Dusk, with a notice; unknown switches off"
                ((Dusk, False, False), True) (v, maybe False (const True) n1)
            _ <- identityStoreSetSetting store reachKey (Just (C8.pack "umbra"))
            cfg2 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg2) (Just store)
            (_, n2) <- loadSwitches cfg2 [Penumbra, Dusk, Twilight]
            m2 <- readIORef (cfgReachMode cfg2)
            b <- assertEq "an unreadable stored stop gives the strictest offered, with a notice"
                (Penumbra, True) (m2, maybe False (const True) n2)
            pure (a && b)

-- | Security review 2026-12-17, M4: UMBRAVOX_REACH applies for this run
-- only (setReachModeFor False): the stored stop and switches stay.
testEnvThisRunOnly :: FilePath -> IO Bool
testEnvThisRunOnly dir = do
    mStore <- newStore dir "env.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            st <- mkTestState
            let cfg = asConfig st
            writeIORef (cfgIdentityStore cfg) (Just store)
            _ <- storeReachMode cfg Dusk
            _ <- storeSwitch cfg dhtKey True
            r <- setReachModeFor False st Twilight
            now <- readIORef (cfgReachMode cfg)
            reach <- identityStoreSetting store reachKey
            dht <- identityStoreSetting store dhtKey
            a <- assertEq "a run-only stop changes the stop, not the store"
                (True, Twilight, Just (C8.pack "dusk"), Just (C8.pack "on"))
                (either (const False) (const True) r, now, reach, dht)
            r2 <- setReachMode st Dusk
            reach2 <- identityStoreSetting store reachKey
            dht2 <- identityStoreSetting store dhtKey
            b <- assertEq "a stop the user selects is stored, and the switches stored off"
                (True, Just (C8.pack "dusk"), Just (C8.pack "off"))
                (either (const False) (const True) r2, reach2, dht2)
            pure (a && b)
