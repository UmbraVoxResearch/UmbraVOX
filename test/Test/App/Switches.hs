-- SPDX-License-Identifier: Apache-2.0
-- | The privacy switches (owner decisions 2026-12-17, "Slider names,
-- defaults and switches"): everything off by default and Dusk; the stop,
-- DHT and LAN kept in the encrypted identity store and read back; a stored
-- stop the build does not allow, and values this version did not write,
-- are ignored; old stop names are not accepted.
module Test.App.Switches (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.IORef (readIORef, writeIORef)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Config (AppConfig(..), PathMode(..), ReachMode(..))
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.App.Switches
import UmbraVox.BuildProfile (buildSupportsDiscovery)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (generateIdentityKey)
import UmbraVox.Identity.Store
    ( IdentityStore, createIdentityStore, identityStoreSetSetting, identityStoreSetSettings
    , identityStoreSetting, identityStoreSettings, unlockIdentityStore )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Dialog (invitationCarries)
import UmbraVox.Identity.Pin (InvEndpoint(..), InvRelay(..), Invitation(..))
import UmbraVox.TUI.RuntimeReach (selectableReachModes, setReachMode, setReachModeFor)
import UmbraVox.TUI.RuntimeRelay (applyRelaySetting)
import UmbraVox.TUI.StartupPrivacy (StartupEnv(..), applyStartupPrivacy, noStartupEnv)
import UmbraVox.TUI.Types (AppState, asConfig, asStatusMsg)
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
        [ testDefaults, testNames, testNoStore, testRoundTrip dir, testIgnored dir, testEnvThisRunOnly dir
        , testConcurrentSaves dir, testAllOrNothing dir, testRelaysKept dir, testStartupOrder dir
        , testPanelStops, testPathKept dir, testInvitationCarries ]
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
            -- F7 in part: one-byte values; a code this version does not
            -- know is unreadable (strictest); the names earlier builds
            -- stored are still read.
            _ <- identityStoreSetSetting store reachKey (Just (BS.singleton 9))
            cfg3 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg3) (Just store)
            (_, n3) <- loadSwitches cfg3 [Dusk, Twilight]
            m3 <- readIORef (cfgReachMode cfg3)
            _ <- identityStoreSetSetting store reachKey (Just (C8.pack "twilight"))
            _ <- identityStoreSetSetting store dhtKey (Just (C8.pack "on"))
            cfg4 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg4) (Just store)
            _ <- loadSwitches cfg4 [Penumbra, Dusk, Twilight]
            v4 <- (,) <$> readIORef (cfgReachMode cfg4) <*> readIORef (cfgWantDHT cfg4)
            c <- assertEq "an unknown code gives the strictest; earlier text values still read"
                ((Dusk, True), (Twilight, True)) ((m3, maybe False (const True) n3), v4)
            -- A stored Glare starts as Daylight, with a notice (CONTACT-CARD.md 5).
            _ <- identityStoreSetSetting store reachKey (Just (BS.singleton 5))
            cfg5 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg5) (Just store)
            (_, n5) <- loadSwitches cfg5 [Penumbra, Dusk, Twilight, Daylight, Glare]
            m5 <- readIORef (cfgReachMode cfg5)
            e <- assertEq "a stored Glare (code 5) starts as Daylight, with a notice"
                (Daylight, True) (m5, maybe False ("Glare is not restored" `isPrefixOf`) n5)
            d <- assertEq "values are one byte: stop, switches, path"
                [BS.singleton 1, BS.singleton 2, BS.singleton 0, BS.singleton 1, BS.singleton 1]
                [ settingBytes reachKey "penumbra", settingBytes reachKey "dusk"
                , settingBytes dhtKey "off", settingBytes lanKey "on", settingBytes pathKey "direct-only" ]
            pure (a && b && c && d && e)

-- | Security review 2026-12-17, M4: the reach option applies for this run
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
                (True, Twilight, Just (BS.singleton 2), Just (BS.singleton 1))
                (either (const False) (const True) r, now, reach, dht)
            r2 <- setReachMode st Dusk
            reach2 <- identityStoreSetting store reachKey
            dht2 <- identityStoreSetting store dhtKey
            b <- assertEq "a stop the user selects is stored, and the switches stored off"
                (True, Just (BS.singleton 2), Just (BS.singleton 0))
                (either (const False) (const True) r2, reach2, dht2)
            pure (a && b)

-- | Security review 2026-12-17, M3: saves from several threads at once
-- all reach the disk; none is lost to another writer.
testConcurrentSaves :: FilePath -> IO Bool
testConcurrentSaves dir = do
    mStore <- newStore dir "concurrent.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            let keys = [ "k" ++ show i | i <- [0 .. 7 :: Int] ]
            dones <- forM keys $ \k -> do
                done <- newEmptyMVar
                _ <- forkIO $ do
                    rs <- forM [1 .. 4 :: Int] $ \n ->
                        identityStoreSetSetting store k (Just (C8.pack (show n)))
                    putMVar done (all (either (const False) (const True)) rs)
                pure done
            oks <- mapM takeMVar dones
            pw <- fromByteString (strToBS "switches test passphrase")
            reopened <- unlockIdentityStore (dir </> "concurrent.store") pw
            onDisk <- case reopened of
                Left e -> putStrLn ("  FAIL: reopen: " ++ show e) >> pure Map.empty
                Right s2 -> identityStoreSettings s2
            assertEq "concurrent saves all reach the disk"
                (True, Map.fromList [ (k, C8.pack "4") | k <- keys ])
                (and oks, onDisk)

-- | Several settings in one write are kept together or not at all: one
-- invalid key refuses the whole change (M3).
testAllOrNothing :: FilePath -> IO Bool
testAllOrNothing dir = do
    mStore <- newStore dir "batch.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            ok <- identityStoreSetSettings store [(reachKey, Just (C8.pack "dusk")), (dhtKey, Just (C8.pack "on"))]
            bad <- identityStoreSetSettings store [(lanKey, Just (C8.pack "on")), ("Bad Key", Just (C8.pack "x"))]
            after <- identityStoreSettings store
            assertEq "a batch is written whole, and refused whole"
                (True, True, Map.fromList [(dhtKey, C8.pack "on"), (reachKey, C8.pack "dusk")])
                (either (const False) (const True) ok, either (const True) (const False) bad, after)

-- | Security review 2026-12-17, M5/F6: the configured relays are kept in
-- the store and read back; a stored Penumbra without a relay stays
-- Penumbra with a notice; Penumbra's last relay cannot be removed.
testRelaysKept :: FilePath -> IO Bool
testRelaysKept dir = do
    mStore <- newStore dir "relays.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            k1 <- niPublic <$> genNodeIdentity
            let relay = RelayEntry "127.0.0.1" 19464 k1
            cfg <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg) (Just store)
            saved <- storeRelays cfg [relay]
            _ <- storeReachMode cfg Penumbra
            cfg2 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg2) (Just store)
            writeIORef (cfgRelayEntries cfg2) []
            (_, n1) <- loadSwitches cfg2 [Penumbra, Dusk, Twilight]
            back <- readIORef (cfgRelayEntries cfg2)
            a <- assertEq "stored relays are read back, no notice"
                (Right (), [relay], Nothing) (saved, back, n1)
            _ <- storeRelays cfg []
            cfg3 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg3) (Just store)
            writeIORef (cfgRelayEntries cfg3) []
            (_, n2) <- loadSwitches cfg3 [Penumbra, Dusk, Twilight]
            m3 <- readIORef (cfgReachMode cfg3)
            b <- assertEq "a stored Penumbra without a relay stays Penumbra, with a notice"
                (Penumbra, True) (m3, maybe False ("Penumbra without a relay" `isPrefixOf`) n2)
            st <- mkTestState
            ik <- genIdentity
            writeIORef (cfgIdentity (asConfig st)) (Just ik)
            writeIORef (cfgRelayEntries (asConfig st)) [relay]
            _ <- setReachMode st Penumbra
            applyRelaySetting st ik ""
            kept <- readIORef (cfgRelayEntries (asConfig st))
            msg <- readIORef (asStatusMsg st)
            c <- assertEq "Penumbra keeps its last relay"
                ([relay], True) (kept, "Penumbra needs a relay" `isPrefixOf` msg)
            pure (a && b && c)

-- | Review-fix list C: the start-up privacy sequence as a library
-- function.  Nothing stored and no variable: Dusk, DHT and LAN off, no
-- listener, no notice.  The stored settings are applied, the reach option
-- changes the stop for this run only (and turns DHT and LAN off for it),
-- and every bad value stops the start instead of widening anything.
testStartupOrder :: FilePath -> IO Bool
testStartupOrder dir = do
    fresh <- mkTestState
    r0 <- applyStartupPrivacy fresh noStartupEnv
    v0 <- snapshot fresh
    a <- assertEq "nothing stored, no variable: Dusk, all off, nothing open"
        (Right Nothing, (Dusk, False, False, False)) (r0, v0)
    mStore <- newStore dir "startup.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            k1 <- niPublic <$> genNodeIdentity
            let relay = RelayEntry "127.0.0.1" 19468 k1
            seed <- newDefaultAppConfig
            writeIORef (cfgIdentityStore seed) (Just store)
            _ <- storeRelays seed [relay]
            _ <- storeSettings seed [(reachKey, "twilight"), (dhtKey, "on"), (lanKey, "on")]
            let withStoreSt = do
                    st <- mkTestState
                    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
                    writeIORef (cfgRelayEntries (asConfig st)) []
                    pure st
            st1 <- withStoreSt
            r1 <- applyStartupPrivacy st1 noStartupEnv
            v1 <- snapshot st1
            b <- assertEq "stored stop and switches applied (both may run in Twilight)"
                (Right Nothing, (Twilight, buildSupportsDiscovery, buildSupportsDiscovery, False)) (r1, v1)
            st2 <- withStoreSt
            r2 <- applyStartupPrivacy st2 noStartupEnv { seReach = Just "dusk" }
            v2 <- snapshot st2
            kept <- identityStoreSetting store reachKey
            c <- assertEq "reach option: this run only, DHT and LAN off for it"
                (Right Nothing, (Dusk, False, False, False), Just (BS.singleton 3)) (r2, v2, kept)
            bad <- mapM (\e -> withStoreSt >>= \st -> applyStartupPrivacy st e)
                [ noStartupEnv { seReach = Just "chaste" }
                , noStartupEnv { seReach = Just "daylight-please" }
                , noStartupEnv { seRelays = Just "relay.example:7855#zz" } ]
            d <- assertEq "an unknown stop or a malformed relay stops the start"
                [True, True, True] (map (either (const True) (const False)) bad)
            noRelay <- mkTestState
            r5 <- applyStartupPrivacy noRelay noStartupEnv { seReach = Just "penumbra" }
            e <- assertEq "reach = penumbra without a relay stops the start"
                True (either (const True) (const False) r5)
            pure (a && b && c && d && e)
  where
    snapshot :: AppState -> IO (ReachMode, Bool, Bool, Bool)
    snapshot st = do
        let cfg = asConfig st
        (,,,) <$> readIORef (cfgReachMode cfg) <*> readIORef (cfgDHTEnabled cfg)
              <*> readIORef (cfgMDNSEnabled cfg)
              <*> (maybe False (const True) <$> readIORef (cfgListenerThread cfg))

-- | Owner decisions 2026-12-18 (list D; contact cards): the panel offers
-- the build's stops without Twilight and Daylight (until requests exist),
-- strictest first; every build offers all five stops.
testPanelStops :: IO Bool
testPanelStops = assertEq "the panel's stops: the build's, without Twilight and Daylight, strictest first"
    ( filter (`notElem` [Twilight, Daylight]) selectableReachModes, [Penumbra]
    , [Penumbra, Dusk, Twilight, Daylight, Glare] )
    (panelReachModes, take 1 panelReachModes, selectableReachModes)

-- | The path setting is kept and read back; the default is direct first.
testPathKept :: FilePath -> IO Bool
testPathKept dir = do
    mStore <- newStore dir "path.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            cfg <- newDefaultAppConfig
            d0 <- readIORef (cfgPathMode cfg)
            writeIORef (cfgIdentityStore cfg) (Just store)
            saved <- storePathMode cfg DirectOnly
            cfg2 <- newDefaultAppConfig
            writeIORef (cfgIdentityStore cfg2) (Just store)
            _ <- loadSwitches cfg2 [Penumbra, Dusk, Twilight]
            back <- readIORef (cfgPathMode cfg2)
            assertEq "path: direct first by default; direct only kept and read back"
                (DirectFirst, Right (), DirectOnly, [Just DirectFirst, Just DirectOnly, Nothing])
                (d0, saved, back, map parsePathModeName ["direct-first", "direct-only", "relay-only"])

-- | Privacy review 2026-12-17, F10: the invitation dialog says what an
-- invitation carries.
testInvitationCarries :: IO Bool
testInvitationCarries = do
    let inv n eps rs = Invitation (BS.replicate 32 1) (BS.replicate 32 2) n eps (BS.replicate 32 3) rs BS.empty
        text = unwords . invitationCarries
        relay = InvRelay "127.0.0.1" 19469 (BS.replicate 32 4)
    assertEq "an invitation says its name, addresses and relays"
        (True, True, True)
        ( "no addresses and 1 relay" `isInfix` text (inv Nothing [] [relay])
        , "your name (ann)" `isInfix` text (inv (Just "ann") [InvEndpoint "198.51.100.7" 7853] [])
        , "1 address (where you can be reached) and no relays"
            `isInfix` text (inv Nothing [InvEndpoint "198.51.100.7" 7853] []) )
  where
    isInfix needle hay = any (needle `isPrefixOf`) (tails' hay)
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

