-- SPDX-License-Identifier: Apache-2.0
-- | The settings kept in the encrypted identity store (owner decisions
-- 2026-12-17, "Slider names, defaults and switches"; MVP-S08, 2026-12-18:
-- named stops replaced by simple settings): everything off by default and
-- requests none; the two privacy settings, DHT and LAN kept in the store
-- and read back; values this version did not write are ignored (the
-- default stays); the stop an earlier build stored migrates once, as the
-- two settings, never turning a discovery switch on.
module Test.App.Switches (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.IORef (readIORef, writeIORef)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Lan (homeLan)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Config (AppConfig(..), PathMode(..), ReachMode(..), RequestPolicy(..), reachModeOf)
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.App.LanConsent (allowLan)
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
import UmbraVox.TUI.Dialog (privacyOverlayLines)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.TUI.RuntimeReach (setPrivacyFor, setRelayOnly, setRequestPolicy)
import UmbraVox.TUI.RuntimeRelay (applyRelaySetting)
import UmbraVox.TUI.StartupPrivacy (StartupEnv(..), applyStartupPrivacy, noStartupEnv)
import UmbraVox.TUI.Types (AppState, asConfig, asStatusMsg, currentReachMode)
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
        [ testDefaults, testNames, testNoStore, testRoundTrip dir, testUnreadable dir
        , testMigration dir, testOptionsThisRunOnly dir
        , testConcurrentSaves dir, testAllOrNothing dir, testRelaysKept dir, testStartupOrder dir
        , testPathKept dir, testCardCarries ]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    pure (and results)

-- | What the configuration holds for the privacy settings.
snapshot :: AppConfig -> IO (RequestPolicy, Bool, ReachMode)
snapshot cfg = (,,) <$> readIORef (cfgRequestPolicy cfg) <*> readIORef (cfgRelayOnly cfg)
    <*> currentReachMode cfg

testDefaults :: IO Bool
testDefaults = do
    cfg <- newDefaultAppConfig
    v <- (,,,) <$> snapshot cfg <*> readIORef (cfgWantLAN cfg)
              <*> readIORef (cfgMDNSEnabled cfg) <*> readIORef (cfgWantDHT cfg)
    assertEq "defaults: requests none, relay-only off (Dusk), LAN off (switch and running), DHT switch off"
        ((RequestsNone, False, Dusk), False, False, False) v

testNames :: IO Bool
testNames = do
    a <- assertEq "setting names round trip; old stop names are not settings"
        ([Just RequestsNone, Just RequestsCard, Just RequestsNone, Just RequestsCard]
            ++ replicate 5 Nothing)
        (map parseRequestPolicyName ["none", "card", "NONE", "Card", "twilight", "penumbra", "glare", "umbra", ""])
    b <- assertEq "the settings are exactly two; the reach mode they mean"
        ([RequestsNone, RequestsCard], [Dusk, Twilight, Penumbra, Penumbra])
        ([minBound .. maxBound], [reachModeOf p r | r <- [False, True], p <- [minBound .. maxBound]])
    pure (a && b)

-- | Without a store nothing is loaded and a change lasts for this run only.
testNoStore :: IO Bool
testNoStore = do
    cfg <- newDefaultAppConfig
    writeIORef (cfgIdentityStore cfg) Nothing
    (loaded, notice) <- loadSwitches cfg
    r <- storeSwitch cfg dhtKey True
    p <- storePrivacy cfg RequestsCard True
    assertEq "no store: nothing loaded, nothing kept, no notice" (True, Left NoStore, Left NoStore, Nothing)
        (null loaded, r, p, notice)

newStore :: FilePath -> String -> IO (Maybe IdentityStore)
newStore dir name = do
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    pw <- fromByteString (strToBS "switches test passphrase")
    e <- createIdentityStore (dir </> name) pw identity
    either (\err -> putStrLn ("  FAIL: store create: " ++ show err) >> pure Nothing) (pure . Just) e

-- | A configuration on a store that has nothing yet, as a fresh start.
freshOn :: IdentityStore -> IO AppConfig
freshOn store = do
    cfg <- newDefaultAppConfig
    writeIORef (cfgIdentityStore cfg) (Just store)
    pure cfg

-- | What one run stores, the next run (a fresh configuration on the same
-- store) reads back.
testRoundTrip :: FilePath -> IO Bool
testRoundTrip dir = do
    mStore <- newStore dir "round.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            cfg <- freshOn store
            rs <- sequence [ storePrivacy cfg RequestsCard False, storeSwitch cfg dhtKey True
                           , storeSwitch cfg lanKey False ]
            cfg2 <- freshOn store
            (loaded, n) <- loadSwitches cfg2
            v <- (,,) <$> snapshot cfg2 <*> readIORef (cfgWantDHT cfg2) <*> readIORef (cfgWantLAN cfg2)
            a <- assertEq "stored settings and switches are read back, no notice"
                (True, ((RequestsCard, False, Twilight), True, False), Nothing, True)
                (all (either (const False) (const True)) rs, v, n, (requestsKey, "card") `elem` loaded)
            _ <- storePrivacy cfg RequestsNone True
            cfg3 <- freshOn store
            _ <- loadSwitches cfg3
            m <- snapshot cfg3
            b <- assertEq "relay-only on is read back as the Penumbra reach mode" (RequestsNone, True, Penumbra) m
            pure (a && b)

-- | Security review 2026-12-17, M6, as it applies to settings: a value this
-- version cannot read gives the default (never a wider setting) with a
-- notice; unknown switch values are ignored (off stays).  One-byte codes
-- (F7 in part): a code this version does not know is unreadable.
testUnreadable :: FilePath -> IO Bool
testUnreadable dir = do
    mStore <- newStore dir "unreadable.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            _ <- identityStoreSetSetting store requestsKey (Just (C8.pack "maybe"))
            _ <- identityStoreSetSetting store relayOnlyKey (Just (C8.pack "perhaps"))
            _ <- identityStoreSetSetting store dhtKey (Just (C8.pack "maybe"))
            _ <- identityStoreSetSetting store lanKey (Just (C8.pack "ON"))
            cfg <- freshOn store
            (_, n1) <- loadSwitches cfg
            v <- (,,) <$> snapshot cfg <*> readIORef (cfgWantDHT cfg) <*> readIORef (cfgWantLAN cfg)
            a <- assertEq "unreadable settings give the default, with a notice; unknown switches off"
                (((RequestsNone, False, Dusk), False, False), True)
                (v, maybe False (const True) n1)
            _ <- identityStoreSetSetting store requestsKey (Just (BS.singleton 9))
            cfgCode <- freshOn store
            (_, n2) <- loadSwitches cfgCode
            m2 <- snapshot cfgCode
            b <- assertEq "an unknown code reads as no name this version knows: the default, with a notice"
                ((RequestsNone, False, Dusk), True) (m2, maybe False (const True) n2)
            c <- assertEq "values are one byte: settings, switches, path; the old stop's codes kept for the migration"
                [ BS.singleton 0, BS.singleton 1, BS.singleton 0, BS.singleton 1, BS.singleton 0
                , BS.singleton 1, BS.singleton 1, BS.singleton 1, BS.singleton 2, BS.singleton 3
                , BS.singleton 4, BS.singleton 5 ]
                [ settingBytes requestsKey "none", settingBytes requestsKey "card"
                , settingBytes relayOnlyKey "off", settingBytes relayOnlyKey "on"
                , settingBytes dhtKey "off", settingBytes lanKey "on", settingBytes pathKey "direct-only"
                , settingBytes legacyReachKey "penumbra", settingBytes legacyReachKey "dusk"
                , settingBytes legacyReachKey "twilight", settingBytes legacyReachKey "daylight"
                , settingBytes legacyReachKey "glare" ]
            d <- assertEq "the names of stored values"
                (["none", "card", "on", "off", "twilight", "code 9"], ["none", "twilight"])
                ( map (uncurry settingText)
                    [ (requestsKey, BS.singleton 0), (requestsKey, BS.singleton 1), (relayOnlyKey, BS.singleton 1)
                    , (relayOnlyKey, BS.singleton 0), (legacyReachKey, BS.singleton 3), (requestsKey, BS.singleton 9) ]
                , [ settingText requestsKey (C8.pack "none"), settingText legacyReachKey (C8.pack "twilight") ] )
            pure (a && b && c && d)

-- | Owner decision MVP-S08 (FINISH-PRODUCTION-MVP.md section 8): the stop
-- an earlier build stored is read once, while neither new key is there,
-- and written as the two settings.  penumbra -> relay-only on, requests
-- none; dusk -> none; twilight -> card; daylight and glare -> none, with a
-- notice that requests from anyone are no longer offered; unknown -> the
-- default with a notice.  A discovery switch is never turned on, and once
-- migrated the old key is not read again.
testMigration :: FilePath -> IO Bool
testMigration dir = do
    mStore <- newStore dir "migrate.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            -- Code 1 (penumbra): relay-only on; the new keys are written;
            -- the stored switches are not touched.
            _ <- identityStoreSetSetting store legacyReachKey (Just (settingBytes legacyReachKey "penumbra"))
            _ <- identityStoreSetSetting store dhtKey (Just (C8.pack "off"))
            cfg <- freshOn store
            (loaded, n1) <- loadSwitches cfg
            v <- snapshot cfg
            written <- identityStoreSettings store
            -- No relay is stored here, so the relay-only notice comes with
            -- it (it is given whenever relay-only is on without a relay).
            a <- assertEq "stored penumbra (code 1): relay-only on, requests none, both keys written; \
                           \the relay-only notice (no relay stored)"
                ((RequestsNone, True, Penumbra), True, True)
                (v, noticeSays "Relay-only without a relay" n1
                , allIn [(requestsKey, "none"), (relayOnlyKey, "on")] loaded)
            a2 <- assertEq "the store afterwards: the old stop, the switch as it was, the two new keys"
                (Map.fromList [ (legacyReachKey, BS.singleton 1), (dhtKey, C8.pack "off")
                              , (requestsKey, BS.singleton 0), (relayOnlyKey, BS.singleton 1) ])
                written
            -- A stored stop by itself, with nothing else: what it becomes.
            let migrate raw = do
                    _ <- identityStoreSetSettings store
                        [ (requestsKey, Nothing), (relayOnlyKey, Nothing), (legacyReachKey, Just raw) ]
                    c <- freshOn store
                    (_, n) <- loadSwitches c
                    v' <- snapshot c
                    pure (v', n)
            (dusk, nDusk) <- migrate (C8.pack "dusk")
            (twilight, nTwilight) <- migrate (settingBytes legacyReachKey "twilight")
            b <- assertEq "stored dusk (text) -> requests none; stored twilight (code 3) -> requests card; no notices"
                ((RequestsNone, False, Dusk), Nothing, (RequestsCard, False, Twilight), Nothing)
                (dusk, nDusk, twilight, nTwilight)
            -- Daylight (code 4) and glare (code 5): requests none, with the notice.
            (daylight, nDaylight) <- migrate (settingBytes legacyReachKey "daylight")
            (glare, nGlare) <- migrate (settingBytes legacyReachKey "glare")
            b2 <- assertEq "stored daylight and glare -> requests none, each with the notice"
                ((RequestsNone, False, Dusk), True, (RequestsNone, False, Dusk), True)
                (daylight, noticeSays "Requests from anyone are no longer offered" nDaylight
                , glare, noticeSays "Requests from anyone are no longer offered" nGlare)
            -- Unknown: the reserved Umbra, and a code this version does not know.
            (umbra, nUmbra) <- migrate (C8.pack "umbra")
            (code9, nCode9) <- migrate (BS.singleton 9)
            c <- assertEq "an unknown stop gives the default with a notice"
                ((RequestsNone, False, Dusk), True, (RequestsNone, False, Dusk), True)
                (umbra, noticeSays "stored privacy stop" nUmbra, code9, noticeSays "stored privacy stop" nCode9)
            -- Once migrated, the old key is not read again; the new keys win.
            _ <- identityStoreSetSetting store requestsKey (Just (settingBytes requestsKey "card"))
            _ <- identityStoreSetSetting store relayOnlyKey (Just (settingBytes relayOnlyKey "off"))
            _ <- identityStoreSetSetting store legacyReachKey (Just (settingBytes legacyReachKey "penumbra"))
            cfg2 <- freshOn store
            (_, n2) <- loadSwitches cfg2
            v2 <- snapshot cfg2
            e <- assertEq "with the new keys present the old stop is not read: card, relay-only off, no notice"
                ((RequestsCard, False, Twilight), Nothing) (v2, n2)
            pure (a && a2 && b && b2 && c && e)
  where
    allIn xs ys = all (`elem` ys) xs
    noticeSays p = maybe False (p `isPrefixOf`)

-- | Security review 2026-12-17, M4: the requests and relay-only options
-- apply for this run only (setPrivacyFor False): the stored settings and
-- switches stay.  A change the user makes is stored, with the switches off.
testOptionsThisRunOnly :: FilePath -> IO Bool
testOptionsThisRunOnly dir = do
    mStore <- newStore dir "options.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            st <- mkTestState
            let cfg = asConfig st
            k1 <- niPublic <$> genNodeIdentity
            writeIORef (cfgRelayEntries cfg) [RelayEntry "127.0.0.1" 19466 k1]
            writeIORef (cfgIdentityStore cfg) (Just store)
            _ <- storePrivacy cfg RequestsNone False
            _ <- storeSwitch cfg dhtKey True
            r <- setPrivacyFor False st RequestsCard False
            now <- snapshot cfg
            requests <- identityStoreSetting store requestsKey
            relayOnly <- identityStoreSetting store relayOnlyKey
            dht <- identityStoreSetting store dhtKey
            a <- assertEq "a run-only change changes the settings, not the store"
                (True, (RequestsCard, False, Twilight), Just (BS.singleton 0), Just (BS.singleton 0)
                , Just (BS.singleton 1))
                (either (const False) (const True) r, now, requests, relayOnly, dht)
            r2 <- setRelayOnly st True
            requests2 <- identityStoreSetting store requestsKey
            relayOnly2 <- identityStoreSetting store relayOnlyKey
            dht2 <- identityStoreSetting store dhtKey
            b <- assertEq "a setting the user changes is stored with the switches off"
                (True, True, Just (BS.singleton 1), Just (BS.singleton 1), Just (BS.singleton 0))
                ( either (const False) (const True) r2
                , either (const False) (\(n, _) -> n == 0) r2
                , requests2, relayOnly2, dht2 )
            r3 <- setRequestPolicy st RequestsNone
            now3 <- snapshot cfg
            requests3 <- identityStoreSetting store requestsKey
            c <- assertEq "under relay-only the requests setting changes and is stored; the mode stays Penumbra"
                (True, (RequestsNone, True, Penumbra), Just (BS.singleton 0))
                (either (const False) (const True) r3, now3, requests3)
            pure (a && b && c)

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
            ok <- identityStoreSetSettings store [(requestsKey, Just (C8.pack "none")), (dhtKey, Just (C8.pack "on"))]
            bad <- identityStoreSetSettings store [(lanKey, Just (C8.pack "on")), ("Bad Key", Just (C8.pack "x"))]
            after <- identityStoreSettings store
            assertEq "a batch is written whole, and refused whole"
                (True, True, Map.fromList [(dhtKey, C8.pack "on"), (requestsKey, C8.pack "none")])
                (either (const False) (const True) ok, either (const True) (const False) bad, after)

-- | Security review 2026-12-17, M5/F6: the configured relays are kept in
-- the store and read back; stored relay-only without a relay stays on with
-- a notice; relay-only's last relay cannot be removed.
testRelaysKept :: FilePath -> IO Bool
testRelaysKept dir = do
    mStore <- newStore dir "relays.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            k1 <- niPublic <$> genNodeIdentity
            let relay = RelayEntry "127.0.0.1" 19464 k1
            cfg <- freshOn store
            saved <- storeRelays cfg [relay]
            _ <- storePrivacy cfg RequestsNone True
            cfg2 <- freshOn store
            writeIORef (cfgRelayEntries cfg2) []
            (_, n1) <- loadSwitches cfg2
            back <- readIORef (cfgRelayEntries cfg2)
            a <- assertEq "stored relays are read back, no notice"
                (Right (), [relay], Nothing) (saved, back, n1)
            _ <- storeRelays cfg []
            cfg3 <- freshOn store
            writeIORef (cfgRelayEntries cfg3) []
            (_, n2) <- loadSwitches cfg3
            m3 <- snapshot cfg3
            b <- assertEq "stored relay-only without a relay stays on, with a notice"
                ((RequestsNone, True, Penumbra), True) (m3, maybe False ("Relay-only without a relay" `isPrefixOf`) n2)
            st <- mkTestState
            ik <- genIdentity
            writeIORef (cfgIdentity (asConfig st)) (Just ik)
            writeIORef (cfgRelayEntries (asConfig st)) [relay]
            _ <- setRelayOnly st True
            applyRelaySetting st ik ""
            kept <- readIORef (cfgRelayEntries (asConfig st))
            msg <- readIORef (asStatusMsg st)
            c <- assertEq "relay-only keeps its last relay"
                ([relay], True) (kept, "Relay-only needs a relay" `isPrefixOf` msg)
            pure (a && b && c)

-- | Review-fix list C: the start-up privacy sequence as a library
-- function.  Nothing stored and no option: requests none, DHT and LAN off,
-- no listener, no notice.  The stored settings are applied, the options
-- change the settings for this run only (relay-only turns DHT and LAN off
-- for it), and every bad value stops the start instead of widening anything.
testStartupOrder :: FilePath -> IO Bool
testStartupOrder dir = do
    fresh <- mkTestState
    r0 <- applyStartupPrivacy fresh noStartupEnv
    v0 <- snapshot' fresh
    a <- assertEq "nothing stored, no option: requests none, all off, nothing open"
        (Right Nothing, (Dusk, False, False, False)) (r0, v0)
    mStore <- newStore dir "startup.store"
    case mStore of
        Nothing -> pure False
        Just store -> do
            k1 <- niPublic <$> genNodeIdentity
            let relay = RelayEntry "127.0.0.1" 19468 k1
            seed <- freshOn store
            _ <- storeRelays seed [relay]
            _ <- storeSettings seed [(requestsKey, "card"), (dhtKey, "on"), (lanKey, "on")]
            let withStoreSt = do
                    st <- mkTestState
                    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
                    writeIORef (cfgRelayEntries (asConfig st)) []
                    pure st
            old <- withStoreSt
            _ <- applyStartupPrivacy old noStartupEnv
            unasked <- readIORef (cfgMDNSEnabled (asConfig old))
            o <- assertEq "a stored LAN switch with no network consent starts nothing (L22-17)" False unasked
            _ <- homeLan seed
            _ <- allowLan seed
            st1 <- withStoreSt
            r1 <- applyStartupPrivacy st1 noStartupEnv
            v1 <- snapshot' st1
            b <- assertEq "stored settings and switches applied (both may run with requests card)"
                (Right Nothing, (Twilight, buildSupportsDiscovery, buildSupportsDiscovery, False)) (r1, v1)
            st2 <- withStoreSt
            r2 <- applyStartupPrivacy st2 noStartupEnv { seRequests = Just "none" }
            v2 <- snapshot' st2
            kept <- identityStoreSetting store requestsKey
            c <- assertEq "requests option: this run only, requests only (L22-07)"
                (Right Nothing, (Dusk, buildSupportsDiscovery, buildSupportsDiscovery, False), Just (BS.singleton 1))
                (r2, v2, kept)
            st3 <- withStoreSt
            r3 <- applyStartupPrivacy st3 noStartupEnv { seRelayOnly = Just True }
            v3 <- snapshot' st3
            kept3 <- identityStoreSetting store relayOnlyKey
            d <- assertEq "relay-only option with a relay: this run only (Penumbra), no listener, the store untouched"
                (Right Nothing, (Penumbra, False, False, False), Nothing) (r3, v3, kept3)
            bad <- mapM (\e -> withStoreSt >>= \st -> applyStartupPrivacy st e)
                [ noStartupEnv { seRequests = Just "twilight" }
                , noStartupEnv { seRequests = Just "daylight-please" }
                , noStartupEnv { seRelays = Just "relay.example:7855#zz" } ]
            e <- assertEq "an unknown request policy or a malformed relay stops the start"
                [True, True, True] (map (either (const True) (const False)) bad)
            noRelay <- mkTestState
            r5 <- applyStartupPrivacy noRelay noStartupEnv { seRelayOnly = Just True }
            f <- assertEq "relay-only without a relay stops the start"
                True (either (const True) (const False) r5)
            pure (a && o && b && c && d && e && f)
  where
    snapshot' :: AppState -> IO (ReachMode, Bool, Bool, Bool)
    snapshot' st = do
        let cfg = asConfig st
        (,,,) <$> currentReachMode cfg <*> readIORef (cfgDHTEnabled cfg)
              <*> readIORef (cfgMDNSEnabled cfg)
              <*> (maybe False (const True) <$> readIORef (cfgListenerThread cfg))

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
            cfg2 <- freshOn store
            _ <- loadSwitches cfg2
            back <- readIORef (cfgPathMode cfg2)
            assertEq "path: direct first by default; direct only kept and read back"
                (DirectFirst, Right (), DirectOnly, [Just DirectFirst, Just DirectOnly, Nothing])
                (d0, saved, back, map parsePathModeName ["direct-first", "direct-only", "relay-only"])

-- | Privacy review 2026-12-17, F10: the Privacy panel says what the
-- contact card carries; a relay-only card carries no address.
testCardCarries :: IO Bool
testCardCarries = do
    st <- mkTestState
    writeIORef (cfgAdvertisedEndpoints (asConfig st)) [InvEndpoint "198.51.100.7" 7853]
    open <- unwords <$> privacyOverlayLines st
    writeIORef (cfgRelayOnly (asConfig st)) True
    private <- unwords <$> privacyOverlayLines st
    assertEq "the panel says name, keys, request code and addresses"
        (True, True, True)
        ( "Your card carries your name, public keys, a request code" `isInfixOf` open
        , "1 address(es)." `isInfixOf` open, "0 address(es)." `isInfixOf` private )
