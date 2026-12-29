-- SPDX-License-Identifier: Apache-2.0
-- | The own relay: what a relay's answer may add, what is written, which
-- failures count, entry codes, names, cards, relay-only, replacement, and the
-- client waiting at and asking its relay.
module Test.App.OwnRelay (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch, finally)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.List as List
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64, Word8)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.App.OwnRelay
import UmbraVox.App.Config (BootstrapRun(..))
import UmbraVox.App.OwnRelayRules
import UmbraVox.App.HelpRules (HelpNet(..), HelpState(..), NetKey(..))
import UmbraVox.App.RelayPark (askHelpersHourly, askStandbyAt, takeAnswer, tellChanged)
import UmbraVox.App.RelayPick
import UmbraVox.App.Relays (namedRelays, pairRelays, usableRelaysWith)
import UmbraVox.App.Shutdown (stopRelayRuntime)
import UmbraVox.App.Startup (addPersistentContact)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Identity.Bootstrap (Entry(..))
import UmbraVox.Identity.EntryCode
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Identity.Store
    ( ContactState(..), StoredContact(..), createIdentityStore, identityStoreChangeHelp, identityStoreChangeRelays
    , identityStoreRelays )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity, mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Client (RelayError(..))
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.ContactCard (addContactFromCard, contactCardURIFor)
import UmbraVox.TUI.RuntimeReach (setRelayOnly)
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime, nudgeRelayRuntime)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[OwnRelay] Running own relay tests..."
    and <$> sequence
        [ testHelperAddresses, testHostileAnswers, testMovedHelper, testWorthSaving, testFailureKinds
        , testCodeResults, testDrawnKept, testFailureNeedsNetwork, testNames, testUserSetting
        , testDeadReplaced, testCardOnlyNotes, testRelayOnlyNotContacts, testEntryCodeParks
        , testOneAnswer, testTellerStanding, testSilentGivesWay, testOwnKeyNeverDrawn, testBothNamed
        , testNoNetworkNoSwitch, testToldOnce
        , testStoredOwnKey, testStandbyNoted ]

t0 :: Word64
t0 = 1800000000

key :: Int -> ByteString
key n = BS.replicate 32 (fromIntegral n :: Word8)

helper :: [Word8] -> Int -> HelperEntry
helper address n = HelperEntry (BS.pack address) 7855 (key n) Nothing

publicTeller, localTeller :: RelayEntry
publicTeller = RelayEntry "11.200.0.1" 7855 (key 99)
localTeller = RelayEntry "10.0.0.1" 7855 (key 99)

hostsFrom :: RelayEntry -> [HelperEntry] -> [String]
hostsFrom teller = map (hdHost . snd) . helperHints FromRelay teller

testHelperAddresses :: IO Bool
testHelperAddresses = do
    let local = [ helper [10, 1, 1, 1] 1, helper [192, 168, 0, 1] 2, helper [127, 0, 0, 1] 3
                , helper [169, 254, 1, 1] 4, helper (replicate 15 0 ++ [1]) 5 ]
    a <- assertEq "a public relay cannot name local addresses" [] (hostsFrom publicTeller local)
    b <- assertEq "a local relay may name private ones, never loopback or link-local"
            ["10.1.1.1", "192.168.0.1"] (hostsFrom localTeller local)
    let six = [0x20, 0x01, 0x04, 0x70] ++ replicate 11 0 ++ [1]
    c <- assertEq "IPv6 is written out" ["2001:470:0:0:0:0:0:1"] (hostsFrom publicTeller [helper six 1])
    d <- assertEq "a relay known by name may name public addresses only" ["11.1.0.1"]
            (hostsFrom publicTeller { reHost = "relay.example.org" }
                [ helper [10, 1, 1, 1] 1, helper [192, 168, 0, 1] 2, helper [11, 1, 0, 1] 3 ])
    pure (a && b && c && d)

hearAll :: [Hint] -> RelayState -> RelayState
hearAll = applyHints t0

testHostileAnswers :: IO Bool
testHostileAnswers = do
    let many = [ helper [11, fromIntegral n, 0, 1] n | n <- [1 .. 16] ]
        oneNet = [ helper [11, 9, fromIntegral n, 1] (n + 40) | n <- [1 .. 16] ]
        count es = length (rsKnown (hearAll (helperHints FromRelay publicTeller es) emptyRelayState))
        again = List.foldl' (\s es -> hearAll (helperHints FromRelay publicTeller es) s) emptyRelayState
            [ many, oneNet, [ helper [12, fromIntegral n, 0, 1] (n + 80) | n <- [1 .. 16] ] ]
    a <- assertEq "many helpers: at most the bound of the source" maxRelaysPerSource (count many)
    b <- assertEq "one network keeps two" maxRelaysPerNetwork (count oneNet)
    c <- assertEq "repeated answers add nothing above the bound" maxRelaysPerSource (length (rsKnown again))
    pure (a && b && c)

testMovedHelper :: IO Bool
testMovedHelper = do
    let code = Heard "11.1.0.1" 7855 (key 1) (BS.replicate 32 0)
        start = hearRelay t0 FromEntryCode code emptyRelayState
        drawn = dcState (decide (Env t0 [] (const Nothing)) (Dice 0 0) start)
        after = hearAll (helperHints FromRelay publicTeller [helper [12, 1, 0, 1] 1]) drawn
    a <- assertEq "another address for the drawn relay's key does not move it"
            ["11.1.0.1"] (map krHost (rsKnown after))
    let two = [ helper [12, 1, 0, 1] 1, helper [13, 1, 0, 1] 1 ]
    b <- assertEq "two claims for one key give one hint, whatever the order"
            (hostsFrom publicTeller two) (hostsFrom publicTeller (reverse two))
    pure (a && b)

testWorthSaving :: IO Bool
testWorthSaving = do
    let h = Heard "11.1.0.1" 7855 (key 1) (BS.replicate 32 0)
        day = t0 - t0 `mod` 86400
        st = hearRelay day FromRelay h emptyRelayState
    assertEq "heard again the same day is not written; the next day and a new relay are"
        [False, True, True]
        [ worthSaving st (hearRelay (day + 100) FromRelay h st)
        , worthSaving st (hearRelay (day + 86400) FromRelay h st)
        , worthSaving emptyRelayState st ]

testFailureKinds :: IO Bool
testFailureKinds = assertEq "a refusal is not a failure" [True, True, False]
    (map countsAsFailure [RelayUnreachable "x", RelayHandshakeFailed, RelayRefusedWith RefuseQuota])

entryRelay :: String -> Int -> EntryRelay
entryRelay host n = EntryRelay (Entry host 7855 (key n) "") (key (n + 100))

codeOf :: Word64 -> Word64 -> [EntryRelay] -> EntryCode
codeOf issued expires = EntryCode (key 7) 1 issued expires

testCodeResults :: IO Bool
testCodeResults = do
    let good = codeOf t0 (t0 + 86400) [entryRelay "11.1.0.1" 1]
        run own c = fst (takeCode (t0 + 10) own c emptyRelayState)
        unchanged = snd (takeCode (t0 + 10) [key 1] good emptyRelayState) == emptyRelayState
    a <- assertEq "taken, nothing usable, expired, from the future"
            [CodeTaken 1 False, CodeNothingUsable, CodeExpired, CodeFromFuture]
            [ run [] good, run [key 1] good, run [] (codeOf (t0 - 100) t0 [entryRelay "11.1.0.1" 1])
            , run [] (codeOf (t0 + 9000) (t0 + 99999) [entryRelay "11.1.0.1" 1]) ]
    b <- assertEq "a code with nothing usable is not held" True unchanged
    pure (a && b)

-- | A state with an identity store; the action also gets the store's path.
withClient :: String -> (AppState -> IO Bool) -> IO Bool
withClient name act = do
    st <- mkTestState
    ik <- genIdentity
    tmp <- getProjectTmpDir
    let dir = tmp </> "own-relay"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("own relay test passphrase " ++ name))
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    act st

stateOf :: AppState -> IO RelayState
stateOf st = readIORef (cfgIdentityStore (asConfig st))
    >>= maybe (ioError (userError "no store")) identityStoreRelays

seed :: AppState -> String -> Int -> IO ()
seed st host n = readIORef (cfgIdentityStore (asConfig st)) >>= mapM_ (\store ->
    floor <$> getPOSIXTime >>= \now -> identityStoreChangeRelays store
        (hearRelay now FromEntryCode (Heard host 7855 (key n) (key (n + 100)))))

probe :: Bool -> [(String, [String])] -> IORef [String] -> Probe
probe network names asked = Probe
    (\n -> atomicModifyIORef' asked (\l -> (n : l, ())) >> pure (maybe [] id (lookup n names)))
    (pure network)
    (pure [])

testDrawnKept :: IO Bool
testDrawnKept = withClient "kept" $ \st -> do
    let cfg = asConfig st
    mapM_ (\n -> seed st ("11." ++ show n ++ ".0.1") n) [1 .. 5]
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    first <- fmap drKey . rsDrawn <$> stateOf st
    mapM_ (const (refreshOwnRelayWith (probe True [] asked) cfg)) [1 .. 5 :: Int]
    after <- stateOf st
    used <- map reKey <$> usableRelaysWith (const (pure [])) cfg
    assertEq "one relay is drawn, kept, not counted and used"
        (True, first, 0, maybe [] pure first)
        (first /= Nothing, fmap drKey (rsDrawn after), length (rsDraws after), used)

testFailureNeedsNetwork :: IO Bool
testFailureNeedsNetwork = withClient "failing" $ \st -> do
    let cfg = asConfig st
        lost = RelayUnreachable "x"
    seed st "11.1.0.1" 1
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    let failing = fmap (fmap flDays . drFailing) . rsDrawn <$> stateOf st
    noteRelayFailedWith (probe False [] asked) cfg (key 1) lost
    without <- failing
    writeIORef (cfgOffline cfg) True
    noteRelayFailedWith (probe True [] asked) cfg (key 1) lost
    offline <- failing
    writeIORef (cfgOffline cfg) False
    noteRelayFailedWith (probe True [] asked) cfg (key 1) lost
    with <- failing
    noteRelayReached cfg (key 1)
    reached <- failing
    assertEq "a failure counts only with a network and online; reaching clears it"
        [Just Nothing, Just Nothing, Just (Just 1), Just Nothing] [without, offline, with, reached]

testNames :: IO Bool
testNames = withClient "names" $ \st -> do
    let cfg = asConfig st
    seed st "one.example.org" 1
    seed st "two.example.org" 2
    seed st "lan.example.org" 3
    asked <- newIORef []
    let p = probe True [("one.example.org", ["11.1.0.1"]), ("two.example.org", ["11.1.0.2"])
                       , ("lan.example.org", ["192.168.1.1"])] asked
    writeIORef (cfgOffline cfg) True
    refreshOwnRelayWith p cfg
    silent <- readIORef asked
    writeIORef (cfgOffline cfg) False
    refreshOwnRelayWith p cfg
    n <- length <$> readIORef asked
    refreshOwnRelayWith p cfg
    n' <- length <$> readIORef asked
    drawn <- fmap drKey . rsDrawn <$> stateOf st
    named <- map (reHost . fst) <$> namedRelays cfg
    assertEq "no lookup offline; names looked up once; one network, no private one; the card keeps the name"
        (0, 3, 3, Just (key 1), ["one.example.org"]) (length silent, n, n', drawn, named)

testUserSetting :: IO Bool
testUserSetting = withClient "setting" $ \st -> do
    let cfg = asConfig st
        mine = RelayEntry "127.0.0.1" 19575 (key 50)
    seed st "11.1.0.1" 1
    writeIORef (cfgRelayEntries cfg) [mine]
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    drawn <- rsDrawn <$> stateOf st
    used <- usableRelaysWith (const (pure [])) cfg
    assertEq "with a relay in the settings nothing is drawn" (Nothing, [mine]) (drawn, used)

testDeadReplaced :: IO Bool
testDeadReplaced = withClient "dead" $ \st -> do
    now <- floor <$> getPOSIXTime
    let cfg = asConfig st
        ago days = now - days * 86400
        heard host n = Heard host 7855 (key n) (key (n + 100))
        drawAt t = dcState . decide (Env t [] (const Nothing)) (Dice 0 0)
        failedFor days = foldl (\s d -> relayFailed (ago d) (key 1) s) drawnA days
        drawnA = drawAt (ago 10) (hearRelay (ago 10) FromEntryCode (heard "11.1.0.1" 1) emptyRelayState)
        other = hearRelay (ago 1) FromEntryCode (heard "12.1.0.1" 2)
        after days = do
            mapM_ (\store -> identityStoreChangeRelays store (const (other (failedFor days))))
                =<< readIORef (cfgIdentityStore cfg)
            asked <- newIORef []
            refreshOwnRelayWith (probe True [] asked) cfg
            fmap drKey . rsDrawn <$> stateOf st
    short <- after [2, 1, 0]
    long <- after [8, 7, 6]
    assertEq "a relay away for some days is kept; away for 7 days it is replaced"
        (Just (key 1), Just (key 2)) (short, long)

-- | Let @name@ resolve to this computer, so that a relay under test can be
-- reached under a host that others may name.
nameIsHere :: AppState -> String -> IO ()
nameIsHere st name = do
    now <- floor <$> getPOSIXTime
    modifyIORef' (cfgBootstrapRun (asConfig st)) $ \r ->
        r { brNames = Map.insert name (now, Just "127.0.0.1") (brNames r) }

labName :: String
labName = "relay.lab.test"

-- | A card of another user whose relays are @entries@.
cardNaming :: String -> [RelayEntry] -> IO String
cardNaming name entries = do
    ref <- newIORef ""
    _ <- withClient name $ \owner -> do
        writeIORef (cfgRelayEntries (asConfig owner)) entries
        store <- readIORef (cfgIdentityStore (asConfig owner)) >>= maybe (ioError (userError "no store")) pure
        contactCardURIFor owner store False >>= either (ioError . userError) (writeIORef ref . fst)
        pure True
    readIORef ref

testCardOnlyNotes :: IO Bool
testCardOnlyNotes = do
    -- A name, which a lookup would show, and an address, which a draw would take.
    uri <- cardNaming "card-owner" [RelayEntry labName 19720 (key 40), RelayEntry "11.5.0.1" 7855 (key 42)]
    withClient "card-reader" $ \st -> do
        addContactFromCard st [] uri
        said <- readIORef (asStatusMsg st)
        looked <- Map.keys . brNames <$> readIORef (cfgBootstrapRun (asConfig st))
        noted <- stateOf st
        assertEq "a card's relay is noted; no name is looked up and nothing is drawn"
            (True, [], Nothing, [[FromContact], [FromContact]])
            ( "Contact added" `List.isPrefixOf` said, looked, rsDrawn noted
            , map krSources (rsKnown noted) )

-- | A relay under @ident@ on @port@ that names @helpers@, asked @count@ times.
withCountedRelay :: DHTNodeIdentity -> Int -> [HelperEntry] -> IORef Int
                 -> (RelayServer -> IORef RelayService -> IO Bool) -> IO Bool
withCountedRelay ident port helpers count act = do
    rs <- newRelayServer ident defaultRelayLimits $ do
        atomicModifyIORef' count (\n -> (n + 1, ()))
        pure helpers
    startRelayService rs port >>= \case
        Left e -> assertEq ("relay: " ++ e) True False
        Right svc -> do
            ref <- newIORef svc
            act rs ref `finally` (readIORef ref >>= stopRelayService)

holds :: RelayServer -> Int -> Int -> IO Bool
holds rs connections ids = eventually $
    (&&) <$> ((== connections) . fst <$> relayCounts rs) <*> ((== ids) <$> relayParkedIds rs)

testTellerStanding :: IO Bool
testTellerStanding = withClient "teller" $ \st -> do
    let cfg = asConfig st
        one n = [helper [n, 1, 0, 1] (fromIntegral n)]
        sourcesOf n = map krSources . filter ((== key n) . krKey) . rsKnown <$> stateOf st
    noteHelpers cfg publicTeller (one 11)
    unknown <- sourcesOf 11
    writeIORef (cfgRelayEntries cfg) [publicTeller]
    noteHelpers cfg publicTeller (one 12)
    configured <- sourcesOf 12
    writeIORef (cfgRelayEntries cfg) []
    seed st "13.1.0.1" 13
    noteHelpers cfg publicTeller { reKey = key 13 } (one 14)
    code <- sourcesOf 14
    a <- assertEq "helpers of an unknown relay, of a set one and of an entry code's"
            ([[FromContact]], [[FromRelay]], [[FromRelay]]) (unknown, configured, code)
    let better = hearAll [ (FromDHT, Heard ("11." ++ show n ++ ".0.1") 7855 (key n) (key 0)) | n <- [1 .. 8] ]
            emptyRelayState
        many = [ helper [11, fromIntegral n, 1, 1] (n + 20) | n <- [1 .. 16] ]
        full = hearAll (helperHints FromContact publicTeller many) better
    b <- assertEq "a contact's helpers keep the bounds and push out nothing better"
            (8, 8) ( length [ () | k <- rsKnown full, krSources k == [FromDHT] ]
                   , length [ () | k <- rsKnown full, krSources k == [FromContact] ] )
    pure (a && b)

testRelayOnlyNotContacts :: IO Bool
testRelayOnlyNotContacts = do
    ident <- genNodeIdentity
    let entry = RelayEntry labName 19721 (niPublic ident)
    uri <- cardNaming "only-owner" [entry]
    count <- newIORef 0
    let named = [helper [11, 1, 0, 1] 1, helper [12, 1, 0, 1] 2]
    withClient "only-reader" $ \st -> withCountedRelay ident 19721 named count $ \rs _ -> do
        let cfg = asConfig st
        nameIsHere st labName
        addContactFromCard st [] uri
        (`finally` stopRelayRuntime cfg) $ do
            readIORef (cfgIdentity cfg) >>= mapM_ (ensureRelayRuntime st)
            -- Not relay-only, the card's relay serves until another is known.
            provisional <- holds rs 1 16
            told <- eventually (((== 3) . length . rsKnown) <$> stateOf st)
            -- A round after the helpers are noted.
            refreshOwnRelay cfg
            after <- stateOf st
            a <- assertEq "what a card's relay names stands no higher: the own relay stays the card's"
                    (True, True, replicate 3 [FromContact], Just (niPublic ident))
                    (provisional, told, map krSources (rsKnown after), drKey <$> rsDrawn after)
            refused <- either (const True) (const False) <$> setRelayOnly st True
            writeIORef (cfgRelayOnly cfg) True
            nudgeRelayRuntime cfg
            left <- holds rs 0 0
            used <- usableRelaysWith (const (pure [])) cfg
            b <- assertEq "relay-only: refused with only a contact's relay, and that relay is not dialled"
                (True, True, []) (refused, left, used)
            pure (a && b)

entryLink :: String -> Int -> ByteString -> IO String
entryLink host port relayKey = do
    now <- floor <$> getPOSIXTime
    let code = EntryCode (key 7) 1 now (now + 86400)
            [EntryRelay (Entry host (fromIntegral port) relayKey "") (key 41)]
    bytes <- signEntryCode (key 8) code
    maybe (ioError (userError "entry code")) pure (bytes >>= entryCodeLink)

manyContacts :: AppState -> Int -> IO ()
manyContacts st n = mapM_ one [1 .. n]
  where
    one i = do
        fp <- identityFingerprint (key (90 + i)) (key (120 + i))
            >>= maybe (ioError (userError "fingerprint")) pure
        addPersistentContact (asConfig st) StoredContact
            { scFingerprint = fp, scEd25519Public = key (90 + i), scX25519Public = key (120 + i)
            , scName = Nothing, scVerified = False, scEndpoints = [], scCapability = key (150 + i)
            , scRelays = [], scState = ContactAccepted, scCardToken = BS.empty }
            >>= either (ioError . userError . show) pure

restart :: RelayServer -> Int -> IORef RelayService -> IO Bool
restart rs port service = do
    readIORef service >>= stopRelayService
    gone <- holds rs 0 0
    back <- eventually $ startRelayService rs port >>= \case
        Left _ -> pure False
        Right svc -> writeIORef service svc >> pure True
    pure (gone && back)

testEntryCodeParks :: IO Bool
testEntryCodeParks = withClient "code-parks" $ \st -> do
    ident <- genNodeIdentity
    count <- newIORef 0
    let others = [helper [11, 1, 0, 1] 1, helper [12, 1, 0, 1] 2]
    withCountedRelay ident 19722 others count $ \rs service -> do
        let cfg = asConfig st
        nameIsHere st labName
        taken <- entryLink labName 19722 (niPublic ident) >>= takeEntryText cfg
        (`finally` stopRelayRuntime cfg) $ do
            readIORef (cfgIdentity cfg) >>= mapM_ (ensureRelayRuntime st)
            parked <- holds rs 1 16
            told <- eventually (((== 3) . length . rsKnown) <$> stateOf st)
            kept <- map krSources . rsKnown <$> stateOf st
            a <- assertEq "an entry code alone: 16 decoys at its relay, whose helpers are kept"
                    (CodeTaken 1 False, True, True, [[FromEntryCode], [FromRelay], [FromRelay]])
                    (taken, parked, told, kept)
            strict <- either (const False) (const True) <$> setRelayOnly st True
            again <- restart rs 19722 service
            back <- holds rs 1 16
            -- A longer list: its PARK is read after anything sent before it.
            manyContacts st 17
            longer <- holds rs 1 32
            asked <- readIORef count
            b <- assertEq "it serves relay-only; a new connection does not ask for helpers again"
                    (True, True, True, True, 1) (strict, again, back, longer, asked)
            pure (a && b)

-- | The drawn relay of a code is down from the start.  Once its failing is 5
-- minutes old (the stored times are moved back, no clock is waited for), the
-- next failed try starts a round at once and the client waits at the other.
-- The loop's own round comes only every 60 s, so the 40 s limit tells them apart.
testSilentGivesWay :: IO Bool
testSilentGivesWay = withClient "silent" $ \st -> do
    ident <- genNodeIdentity
    count <- newIORef 0
    let cfg = asConfig st
        deadName = "dead.lab.test"
        heard name port k = Heard name port k (key 0)
        change f = readIORef (cfgIdentityStore cfg) >>= mapM_ (\store ->
            identityStoreChangeRelays store f >>= either (ioError . userError . show) pure)
    -- The test machine has only loopback, which counts as no network.
    writeIORef (cfgNetworkAssumed cfg) True
    withCountedRelay ident 19723 [] count $ \rs _ -> do
        nameIsHere st labName
        nameIsHere st deadName
        now <- floor <$> getPOSIXTime
        -- Nothing listens on port 19724.
        change (hearRelay now FromEntryCode (heard labName 19723 (niPublic ident))
            . dcState . decide (Env now [] (const Nothing)) (Dice 0 0)
            . hearRelay now FromEntryCode (heard deadName 19724 (key 60)))
        (`finally` stopRelayRuntime cfg) $ do
            readIORef (cfgIdentity cfg) >>= mapM_ (ensureRelayRuntime st)
            failed <- eventually ((/= Nothing) . (>>= drFailing) . rsDrawn <$> stateOf st)
            before <- fmap drKey . rsDrawn <$> stateOf st
            let back d = d { drDrawn = drDrawn d - 1200
                           , drFailing = (\f -> f { flSince = flSince f - 1200 }) <$> drFailing d }
            change (\s -> s { rsDrawn = back <$> rsDrawn s })
            moved <- within 800 (holds' rs)
            after <- fmap drKey . rsDrawn <$> stateOf st
            assertEq "the dead relay gives way to the other one of the code, without waiting for the next round"
                (True, Just (key 60), True, Just (niPublic ident)) (failed, before, moved, after)
  where
    holds' rs = (== 16) <$> relayParkedIds rs

-- | A relay may send a list unasked and often; only an answer is noted.
testOneAnswer :: IO Bool
testOneAnswer = withClient "one-answer" $ \st -> do
    asked <- newIORef Nothing
    awaited <- newIORef False
    let cfg = asConfig st
        hosts = map krHost . rsKnown <$> stateOf st
        answer n = takeAnswer awaited (noteHelpers cfg publicTeller [helper [n, 1, 0, 1] (fromIntegral n)])
    answer 11
    unasked <- hosts
    askHelpersHourly (pure False) asked awaited
    answer 11
    notSent <- hosts
    -- The answer may arrive before the send returns.
    askHelpersHourly (answer 12 >> pure True) asked awaited
    answer 13
    twice <- hosts
    assertEq "one list per question: none unasked or after a failed send, no second one"
        ([], [], ["12.1.0.1"]) (unasked, notSent, twice)

-- | Poll for up to 60 s.
eventually :: IO Bool -> IO Bool
eventually = within 1200

-- | Poll @tries@ times, 50 ms apart.
within :: Int -> IO Bool -> IO Bool
within tries cond = go tries
  where
    go n = cond >>= \ok -> if ok || n <= 0 then pure ok else threadDelay 50000 >> go (n - 1)

testOwnKeyNeverDrawn :: IO Bool
testOwnKeyNeverDrawn = withClient "own-key" $ \st -> do
    seed st "11.1.0.1" 1
    seed st "12.1.0.1" 2
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) { prOwnKeys = pure [key 1] } (asConfig st)
    after <- stateOf st
    assertEq "this app's own relay is neither drawn nor the standby" [key 2] (pairKeys after)

testBothNamed :: IO Bool
testBothNamed = withClient "both" $ \st -> do
    let cfg = asConfig st
    seed st "11.1.0.1" 1
    seed st "12.1.0.1" 2
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    named <- map (reKey . fst) <$> namedRelays cfg
    noticed <- map reKey <$> pairRelays cfg
    used <- length <$> usableRelaysWith (const (pure [])) cfg
    assertEq "a card and a notice name both; one is waited at" (2, True, 1)
        (length named, noticed == named, used)

-- | The own relay has failed for 200 s (the stored run is set back): the next
-- failure makes the standby serve, but not one without a network.
testNoNetworkNoSwitch :: IO Bool
testNoNetworkNoSwitch = withClient "no-switch" $ \st -> do
    let cfg = asConfig st
        lost = RelayUnreachable "x"
    seed st "11.1.0.1" 1
    seed st "12.1.0.1" 2
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    now <- floor <$> getPOSIXTime
    readIORef (cfgIdentityStore cfg) >>= mapM_ (\store -> identityStoreChangeRelays store
        (\s -> s { rsWatch = noWatch { waOwn = Just (Run (now - 200) now 0) } }))
    own <- maybe zeroKey drKey . rsDrawn <$> stateOf st
    let away = waAway . rsWatch <$> stateOf st
    noteRelayFailedWith (probe False [] asked) cfg own lost
    without <- away
    noteRelayFailedWith (probe True [] asked) cfg own lost
    with <- away
    assertEq "no switching without a network" (False, True) (without, with)
  where
    zeroKey = key 0

testToldOnce :: IO Bool
testToldOnce = do
    told <- newIORef [1 :: Int]
    count <- newIORef (0 :: Int)
    mapM_ (\now -> tellChanged told now (modifyIORef' count (+ 1))) [[1], [1, 2], [1, 2], [3, 2]]
    assertEq "told once per change" 2 =<< readIORef count

-- | The helper's key is only in the store, as at a start before the helper
-- was looked at, and the relay is already known as another's.
testStoredOwnKey :: IO Bool
testStoredOwnKey = withClient "own-stored" $ \st -> do
    let cfg = asConfig st
    secret <- randomBytes 32
    public <- mkNodeIdentity secret >>= maybe (ioError (userError "key")) (pure . niPublic)
    seed st "11.1.0.1" 1
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    store <- readIORef (cfgIdentityStore cfg) >>= maybe (ioError (userError "no store")) pure
    now <- floor <$> getPOSIXTime
    let working = NetKey secret 30000 (BS.pack [12, 1, 0, 1])
        ownKnown = elem public . map krKey . rsKnown <$> stateOf st
    _ <- identityStoreChangeRelays store (hearRelay now FromRelay (Heard "12.1.0.1" 7855 public (key 0)))
    _ <- identityStoreChangeHelp store (\s -> s { hpNets = [HelpNet (key 5) 0 0 (Just working)] })
    named <- map (reKey . fst) <$> namedRelays cfg
    a <- assertEq "it is named to nobody at once" [key 1] named
    refreshOwnRelayWith (probe True [] asked) cfg
    standby <- rsStandby <$> stateOf st
    stored <- ownKnown
    b <- assertEq "nor the standby, and it is taken out" (Nothing, False) (standby, stored)
    noteHelpers cfg publicTeller [HelperEntry (BS.pack [12, 1, 0, 1]) 7855 public Nothing]
    c <- assertEq "nor noted again" False =<< ownKnown
    pure (a && b && c)

testStandbyNoted :: IO Bool
testStandbyNoted = withClient "standby-noted" $ \st -> do
    ident <- genNodeIdentity
    count <- newIORef 0
    let cfg = asConfig st
        entry = RelayEntry "127.0.0.1" 19730 (niPublic ident)
        spare = waSpare . rsWatch <$> stateOf st
    writeIORef (cfgNetworkAssumed cfg) True
    seed st "11.1.0.1" 1
    asked <- newIORef []
    refreshOwnRelayWith (probe True [] asked) cfg
    now <- floor <$> getPOSIXTime
    readIORef (cfgIdentityStore cfg) >>= mapM_ (\store -> identityStoreChangeRelays store
        (\s -> (hearRelay now FromRelay (Heard "12.1.0.1" 7855 (niPublic ident) (key 0)) s)
            { rsStandby = Just (niPublic ident) }))
    -- Nothing listens yet.
    askStandbyAt cfg entry
    failed <- (/= Nothing) <$> spare
    a <- assertEq "a standby that does not answer is noted" True failed
    withCountedRelay ident 19730 [] count $ \_ _ -> do
        askStandbyAt cfg entry
        b <- assertEq "an answer clears it" Nothing =<< spare
        pure (a && b)
