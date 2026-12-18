-- SPDX-License-Identifier: Apache-2.0
-- | The slider's Penumbra stop (was Private mode; T04 item 5,
-- doc/recovery/LIVE-RELAY.md; owner decisions 2026-12-16/17).
module Test.Network.ReachMode (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, finally, try)
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import Test.TUI.Sim.Util (addTestContact, addTestContactAt, mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Startup (addPersistentContact, markPersistentContactVerified)
import UmbraVox.BuildProfile (BuildPluginId(..), pluginEnabled, pluginUnavailableStatus)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin
    ( Fingerprint(..), InvEndpoint(..), InvRelay(..), Invitation(..), deriveInvitationCapability
    , identityFingerprint, parseInvitationURI )
import UmbraVox.Identity.Store
    ( StoredContact(..), createIdentityStore, identityStoreContacts, identityStoreRemoveContact
    , identityStoreSetContactRelays )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.ProviderRuntime (activeRuntimeProvider, connectWithProvider)
import UmbraVox.Network.TransportClass (anyClose)
import qualified UmbraVox.Network.Transport as TCP
import System.Timeout (timeout)
import UmbraVox.TUI.Actions.Session (addSession, directDialAllowed)
import UmbraVox.TUI.Handshake (handshakeInitiator, handshakeInitiatorTo)
import UmbraVox.App.KnockKeys (knockTargetAt)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Render (sessionPathLabel)
import UmbraVox.TUI.RuntimeCommand (RuntimeCommand(..), runRuntimeCommand)
import UmbraVox.TUI.RuntimeNetwork
    ( connectToContact, connectToPeer, startDHTParticipation, startListenerIfNeeded, syncListener )
import UmbraVox.TUI.RuntimeReach
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime, paddedSlotCount, stopRelayRuntime)
import UmbraVox.TUI.RuntimeSettings (stopMDNSManager)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Network.ReachMode"
    putStrLn (replicate 40 '-')
    a <- testParse
    b <- testPrivateNeedsRelay
    c <- testPrivateTurnsThingsOff
    d <- testDirectRefused
    e <- testSwitchClosesDirect
    f <- testPrivateInvitation
    g <- testPrivateReachesByRelay
    h <- testRelayNoticeExchange
    i <- testLateDirectSessionRefused
    j <- testStricterStopUsesLiveContacts
    k <- testPenumbraJoinsOnlyConfiguredRelays
    l <- testListenerOnlyWithInboundPath
    m <- testGoOffline
    n <- testDirectOnlyJoinsNoRelay
    o <- testInFlightDialAborted True
    p <- testInFlightDialAborted False
    pure (and [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p])

someRelay :: IO RelayEntry
someRelay = do
    ident <- genNodeIdentity
    pure (RelayEntry "127.0.0.1" 19459 (niPublic ident))

status :: AppState -> IO String
status st = readIORef (asStatusMsg st)

testParse :: IO Bool
testParse = assertEq "the slider's stops (any case); old names, Umbra and anything else refused"
    [Just Twilight, Just Dusk, Just Penumbra, Just Penumbra, Just Daylight, Nothing, Nothing, Nothing, Nothing]
    (map parseReachMode ["twilight", "dusk", "penumbra", "PENUMBRA", "Daylight", "chaste", "private", "umbra", ""])

-- | Owner decision 2026-12-17: Penumbra cannot be turned on without a
-- configured relay; nothing changes then.
testPrivateNeedsRelay :: IO Bool
testPrivateNeedsRelay = do
    st <- mkTestState
    r <- setReachMode st Penumbra
    mode <- readIORef (cfgReachMode (asConfig st))
    assertEq "Penumbra refused without a relay, the stop stays Dusk" (True, Dusk) (isLeft r, mode)

-- | Penumbra stops and refuses the DHT, mDNS and peer exchange.
testPrivateTurnsThingsOff :: IO Bool
testPrivateTurnsThingsOff = do
    st <- mkTestState
    let cfg = asConfig st
    relay <- someRelay
    writeIORef (cfgRelayEntries cfg) [relay]
    writeIORef (cfgMDNSEnabled cfg) True
    writeIORef (cfgPEXEnabled cfg) True
    writeIORef (cfgDiscoverySources cfg) (Set.fromList [DiscMDNS, DiscPEX, DiscConfigFile])
    r <- setReachMode st Penumbra
    mdns <- readIORef (cfgMDNSEnabled cfg)
    pex <- readIORef (cfgPEXEnabled cfg)
    srcs <- readIORef (cfgDiscoverySources cfg)
    a <- assertEq "Penumbra on with a relay; mDNS, PEX and their sources off, others kept"
        (True, False, False, Set.fromList [DiscConfigFile]) (isRight r, mdns, pex, srcs)
    runRuntimeCommand st CmdToggleMDNS
    mdns2 <- readIORef (cfgMDNSEnabled cfg)
    s1 <- status st
    runRuntimeCommand st CmdTogglePEX
    pex2 <- readIORef (cfgPEXEnabled cfg)
    s2 <- status st
    runRuntimeCommand st (CmdToggleDiscoverySource 0)
    srcs2 <- readIORef (cfgDiscoverySources cfg)
    s3 <- status st
    -- In a build without peer exchange (the strict mvp-profile build) the
    -- PEX toggle refuses as unavailable before it reaches the Penumbra check;
    -- both are refusals, and the setting stays off either way.
    let refused s = "Penumbra:" `isPrefixOf` s
            || (not (pluginEnabled PluginPeerExchange)
                && s == pluginUnavailableStatus PluginPeerExchange)
    b <- assertEq "mDNS, PEX and the mDNS source cannot be turned on"
        (False, False, Set.fromList [DiscConfigFile], True)
        (mdns2, pex2, srcs2, all refused [s1, s2, s3])
    dht <- startDHTParticipation st
    c <- assertEq "the DHT cannot start" True (isLeft dht)
    _ <- setReachMode st Dusk
    mdns3 <- readIORef (cfgMDNSEnabled cfg)
    d <- assertEq "back to Dusk turns nothing on by itself (LAN switch off)" False mdns3
    -- Owner decision 2026-12-17: any stop change turns the DHT and LAN
    -- switches off (running and stored); nothing is turned back on.
    writeIORef (cfgWantLAN cfg) True
    writeIORef (cfgWantDHT cfg) True
    writeIORef (cfgMDNSEnabled cfg) True
    _ <- setReachMode st Twilight
    after <- (,,) <$> readIORef (cfgMDNSEnabled cfg) <*> readIORef (cfgWantLAN cfg) <*> readIORef (cfgWantDHT cfg)
    stopMDNSManager st
    e <- assertEq "a stop change turns LAN and DHT off" (False, False, False) after
    pure (a && b && c && d && e)

-- | In Penumbra, a typed address is refused and the listener takes no
-- direct connection in.
testDirectRefused :: IO Bool
testDirectRefused = do
    bob <- mkTestState
    alice <- mkTestState
    relay <- someRelay
    bobIk <- genIdentity
    aliceIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgRelayEntries (asConfig bob)) [relay]
    writeIORef (cfgRelayEntries (asConfig alice)) [relay]
    _ <- setReachMode bob Penumbra
    _ <- setReachMode alice Penumbra
    connectToPeer alice "127.0.0.1" (Just 19458)
    s <- status alice
    a <- assertEq "a typed address is refused in Penumbra" True ("relays only" `isInfixOf` s)
    -- Alice is Bob's contact, so only Penumbra can be what refuses her.
    contact0 <- addTestContact bob aliceIk
    known <- addTestContactAt alice bobIk [InvEndpoint "127.0.0.1" 19457]
    let contact = contact0 && known
    listening <- startListenerIfNeeded bob bobIk 19457 "test"
    (do
        _ <- setReachMode alice Dusk
        connectToPeer alice "127.0.0.1" (Just 19457)
        threadDelay 2000000
        nBob <- Map.size <$> readIORef (cfgSessions (asConfig bob))
        nAlice <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        b <- assertEq "a Penumbra listener takes no direct connection in, even from a contact"
            (True, True, 0, 0) (contact, listening, nBob, nAlice)
        pure (a && b)) `finally` stopListener bob

-- | Security review 2026-12-17, H1: a direct connection that finishes its
-- handshake after a switch to Penumbra is refused where it registers, and
-- a dial that would start after the switch is refused before it connects.
testLateDirectSessionRefused :: IO Bool
testLateDirectSessionRefused = do
    bob <- mkTestState
    alice <- mkTestState
    relay <- someRelay
    bobIk <- genIdentity
    aliceIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgRelayEntries (asConfig alice)) [relay]
    contact0 <- addTestContact bob aliceIk
    known <- addTestContactAt alice bobIk [InvEndpoint "127.0.0.1" 19460]
    let contact = contact0 && known
    listening <- startListenerIfNeeded bob bobIk 19460 "test"
    (do
        -- The dial and handshake run in Dusk ...
        at <- connectWithProvider activeRuntimeProvider "127.0.0.1" 19460
        mTarget <- knockTargetAt (asConfig alice) "127.0.0.1" (Just 19460)
        session <- maybe (handshakeInitiator at aliceIk) (handshakeInitiatorTo at aliceIk) mTarget
        -- ... the stop changes before the session registers.
        r <- setReachMode alice Penumbra
        added <- try (addSession (asConfig alice) at session "late") :: IO (Either SomeException SessionId)
        n <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        a <- assertEq "a direct session finishing after the switch is refused"
            (True, True, True, True, 0) (contact, listening, isRight r, isLeft added, n)
        allowed <- directDialAllowed (asConfig alice)
        b <- assertEq "no direct dial starts in Penumbra" False allowed
        pure (a && b)) `finally` (stopListener bob >> closeAll bob >> closeAll alice)

-- | Security review 2026-12-17, L3: a stricter stop closes a session with
-- someone who is no longer a contact, by the contact list now, not the
-- one recorded when the session started.
testStricterStopUsesLiveContacts :: IO Bool
testStricterStopUsesLiveContacts = do
    bob <- mkTestState
    alice <- mkTestState
    bobIk <- genIdentity
    aliceIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    _ <- setReachMode bob Twilight
    contact0 <- addTestContact bob aliceIk
    known <- addTestContactAt alice bobIk [InvEndpoint "127.0.0.1" 19461]
    let contact = contact0 && known
    listening <- startListenerIfNeeded bob bobIk 19461 "test"
    (do
        connectToPeer alice "127.0.0.1" (Just 19461)
        up <- waitUntil 10000 ((== 1) . Map.size <$> readIORef (cfgSessions (asConfig bob)))
        mStore <- readIORef (cfgIdentityStore (asConfig bob))
        removed <- case mStore of
            Nothing -> pure False
            Just store -> do
                cs <- identityStoreContacts store
                rs <- mapM (identityStoreRemoveContact store . scFingerprint) cs
                pure (not (null cs) && all isRight rs)
        r <- setReachMode bob Dusk
        live <- length . filter (maybe False (const True) . siTransport) . Map.elems
            <$> readIORef (cfgSessions (asConfig bob))
        assertEq "a stricter stop closes a session with a removed contact"
            (True, True, True, True, Right 1, 0)
            (contact, listening, up, removed, r, live)) `finally` (stopListener bob >> closeAll bob >> closeAll alice)

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitUntil (ms - 50) cond

stopListener :: AppState -> IO ()
stopListener st = do
    mTid <- readIORef (cfgListenerThread (asConfig st))
    maybe (pure ()) killThread mTid
    writeIORef (cfgListenerThread (asConfig st)) Nothing
    threadDelay 100000

closeAll :: AppState -> IO ()
closeAll st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> maybe (pure ()) (\t -> anyClose t `catch` (\(_ :: SomeException) -> pure ()))
            (siTransport si)) (Map.elems sessions)

-- | Owner decision 2026-12-17: switching to Penumbra closes direct
-- sessions; the path of a session is shown.
testSwitchClosesDirect :: IO Bool
testSwitchClosesDirect = do
    bob <- mkTestState
    alice <- mkTestState
    relay <- someRelay
    bobIk <- genIdentity
    aliceIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgRelayEntries (asConfig alice)) [relay]
    contact0 <- addTestContact bob aliceIk
    known <- addTestContactAt alice bobIk [InvEndpoint "127.0.0.1" 19456]
    let contact = contact0 && known
    listening <- startListenerIfNeeded bob bobIk 19456 "test"
    (do
        connectToPeer alice "127.0.0.1" (Just 19456)
        up <- waitFor 10000 ((== 1) . Map.size <$> readIORef (cfgSessions (asConfig alice)))
        labels <- map sessionPathLabel . Map.elems <$> readIORef (cfgSessions (asConfig alice))
        a <- assertEq "a direct session, shown as direct" (True, True, True, ["[direct]"])
            (contact, listening, up, labels)
        r <- setReachMode alice Penumbra
        sessions <- Map.elems <$> readIORef (cfgSessions (asConfig alice))
        hist <- concat <$> mapM (readIORef . siHistory) sessions
        b <- assertEq "switching to Penumbra closes it" (True, [False], True)
            (isRight r, map (maybe False (const True) . siTransport) sessions,
             any ("Direct session closed: Penumbra" `isInfixOf`) hist)
        pure (a && b)) `finally` (stopListener bob >> closeAll bob >> closeAll alice)
  where
    waitFor ms cond = do
        ok <- cond
        if ok || ms <= (0 :: Int) then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

-- | An app state with an unlocked identity store of its own.
withStore :: String -> IdentityKey -> IO (Maybe AppState)
withStore name ik = do
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "reach-mode"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("reach mode test passphrase " ++ name))
    e <- createIdentityStore path pw ik
    case e of
        Left _ -> pure Nothing
        Right store -> do
            writeIORef (cfgIdentityStore (asConfig st)) (Just store)
            pure (Just st)

addContact :: AppState -> IdentityKey -> Fingerprint -> BS.ByteString -> IO Bool
addContact st ik fp cap = do
    let c = StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public ik
            , scX25519Public = ikX25519Public ik, scName = Nothing, scVerified = False
            , scEndpoints = [InvEndpoint "127.0.0.1" 19455], scCapability = cap
            , scRelays = [] }
    a <- addPersistentContact (asConfig st) c
    v <- markPersistentContactVerified (asConfig st) fp True
    pure (either (const False) (const True) a && either (const False) (const True) v)

-- | A Penumbra invitation carries no address.
testPrivateInvitation :: IO Bool
testPrivateInvitation = do
    alice <- genIdentity
    bob <- genIdentity
    mSt <- withStore "inviter" alice
    mBobFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    relay <- someRelay
    case (mSt, mBobFp) of
        (Just st, Just (Fingerprint fpb)) -> do
            writeIORef (cfgAdvertisedEndpoints (asConfig st)) [InvEndpoint "198.51.100.7" 7853]
            writeIORef (cfgRelayEntries (asConfig st)) [relay]
            _ <- setReachMode st Penumbra
            runRuntimeCommand st CmdCreateInvitation
            dlg <- readIORef (asDialogMode st)
            case dlg of
                Just (DlgPrompt _ callback) -> callback (concatMap hex2 (BS.unpack fpb))
                _ -> pure ()
            uri <- readIORef (asInvitationURI st)
            mInv <- parseInvitationURI uri
            assertEq "a Penumbra invitation has no endpoint and names the relay (v3)"
                (Just ([], [InvRelay (reHost relay) (fromIntegral (rePort relay)) (reKey relay)]))
                ((\i -> (invEndpoints i, invRelays i)) <$> mInv)
        _ -> assertEq "invitation setup" True False
  where
    hex2 w = [digit (w `div` 16), digit (w `mod` 16)]
    digit n = "0123456789abcdef" !! fromIntegral n

-- | Penumbra reaches a contact only through the relay it is known to wait
-- at: no lookup, no direct endpoint (the contact's invitation endpoint is
-- not dialled), and the session shows the relay.
testPrivateReachesByRelay :: IO Bool
testPrivateReachesByRelay = do
    alice <- genIdentity
    bob <- genIdentity
    mBob <- withStore "p-bob" bob
    mAlice <- withStore "p-alice" alice
    fps <- mapM (\ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)) [alice, bob]
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits
    started <- startRelayService rs 19454
    case (mBob, mAlice, fps, started) of
        (Just bobSt, Just aliceSt, [Just aliceFp, Just bobFp@(Fingerprint bobFpBytes)], Right svc) -> do
            let entry = RelayEntry "127.0.0.1" 19454 (niPublic ident)
            aliceSeed <- toByteString (ikEd25519Secret alice)
            cap <- deriveInvitationCapability aliceSeed bobFp
            okB <- addContact bobSt alice aliceFp cap
            okA <- addContact aliceSt bob bobFp BS.empty
            writeIORef (cfgRelayEntries (asConfig bobSt)) [entry]
            ensureRelayRuntime bobSt bob
            writeIORef (cfgRelayEntries (asConfig aliceSt)) [entry]
            _ <- setReachMode aliceSt Penumbra
            (do
                connectToContact aliceSt bobFp
                s0 <- status aliceSt
                a <- assertEq "no relay known: refused, nothing dialled" True
                    ("no relay known" `isInfixOf` s0)
                writeIORef (cfgContactRelays (asConfig aliceSt)) (Map.singleton bobFpBytes [entry])
                parked <- waitFor 10000 ((== paddedSlotCount 1) . fst <$> relayCounts rs)
                connectToContact aliceSt bobFp
                up <- waitFor 15000 ((== 1) . Map.size <$> readIORef (cfgSessions (asConfig aliceSt)))
                labels <- map sessionPathLabel . Map.elems <$> readIORef (cfgSessions (asConfig aliceSt))
                b <- assertEq "Penumbra reaches the contact through its relay, shown as relayed"
                    (True, True, True, ["[via relay 127.0.0.1:19454]"]) (okA && okB, parked, up, labels)
                pure (a && b)) `finally` (do
                    stopRelayRuntime (asConfig bobSt)
                    closeAll bobSt
                    closeAll aliceSt
                    stopRelayService svc
                    threadDelay 100000)
        _ -> assertEq "setup (stores, fingerprints or relay service)" True False
  where
    waitFor ms cond = do
        ok <- cond
        if ok || ms <= (0 :: Int) then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

-- | T04 item 5B: over a session pinned to each other, each side tells the
-- other the relays it waits at; they land in the identity store.  The
-- responder's notice waits for the initiator's session start (the
-- WireGuard rule) and then goes out.
testRelayNoticeExchange :: IO Bool
testRelayNoticeExchange = do
    alice <- genIdentity
    bob <- genIdentity
    mBob <- withStore "n-bob" bob
    mAlice <- withStore "n-alice" alice
    fps <- mapM (\ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)) [alice, bob]
    relay <- someRelay
    case (mBob, mAlice, fps) of
        (Just bobSt, Just aliceSt, [Just aliceFp, Just bobFp]) -> do
            okB <- addContactAt bobSt alice aliceFp []
            okA <- addContactAt aliceSt bob bobFp [InvEndpoint "127.0.0.1" 19453]
            writeIORef (cfgRelayEntries (asConfig bobSt)) [relay]
            listening <- startListenerIfNeeded bobSt bob 19453 "test"
            (do
                connectToContact aliceSt bobFp
                learned <- waitFor 15000 ((== [relayInv relay]) <$> storedRelays aliceSt bobFp)
                bobKnows <- waitFor 5000 (sessionsWith bobSt 1)
                aliceToBob <- storedRelays bobSt aliceFp
                assertEq "Bob's relays reach Alice's store; Alice (none) tells Bob none"
                    (True, True, True, True, [])
                    (okA && okB, listening, learned, bobKnows, aliceToBob))
                `finally` (stopListener bobSt >> closeAll bobSt >> closeAll aliceSt)
        _ -> assertEq "setup (stores, fingerprints)" True False
  where
    relayInv e = InvRelay (reHost e) (fromIntegral (rePort e)) (reKey e)
    storedRelays st (Fingerprint fpb) = do
        mStore <- readIORef (cfgIdentityStore (asConfig st))
        case mStore of
            Nothing -> pure []
            Just store -> concatMap scRelays . filter (\c -> scFingerprint c == Fingerprint fpb)
                <$> identityStoreContacts store
    sessionsWith st n = (== n) . Map.size <$> readIORef (cfgSessions (asConfig st))
    waitFor ms cond = do
        ok <- cond
        if ok || ms <= (0 :: Int) then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

addContactAt :: AppState -> IdentityKey -> Fingerprint -> [InvEndpoint] -> IO Bool
addContactAt st ik fp eps = do
    let c = StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public ik
            , scX25519Public = ikX25519Public ik, scName = Nothing, scVerified = False
            , scEndpoints = eps, scCapability = BS.empty, scRelays = [] }
    a <- addPersistentContact (asConfig st) c
    v <- markPersistentContactVerified (asConfig st) fp True
    pure (either (const False) (const True) a && either (const False) (const True) v)

-- | Privacy review 2026-12-17, F2: Penumbra joins only the relays the user
-- configured, never one only a contact names (it could be the contact's
-- own and would show it our address).
testPenumbraJoinsOnlyConfiguredRelays :: IO Bool
testPenumbraJoinsOnlyConfiguredRelays = do
    alice <- genIdentity
    bob <- genIdentity
    mSt <- withStore "f2-alice" alice
    mBobFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    ours <- someRelay
    theirs <- (\i -> InvRelay "127.0.0.1" 19462 (niPublic i)) <$> genNodeIdentity
    case (mSt, mBobFp) of
        (Just st, Just fp) -> do
            writeIORef (cfgRelayEntries (asConfig st)) [ours]
            added <- addContactAt st bob fp []
            mStore <- readIORef (cfgIdentityStore (asConfig st))
            setR <- maybe (pure False) (\store -> isRight <$> identityStoreSetContactRelays store fp [theirs]) mStore
            r <- setReachMode st Penumbra
            connectToContact st fp
            s <- status st
            assertEq "Penumbra does not join a relay only the contact names"
                (True, True, True, True) (added, setR, isRight r, "you have not configured" `isInfixOf` s)
        _ -> putStrLn "  FAIL: F2 test setup" >> pure False

-- | Privacy review 2026-12-17, F3/F4: no chat listener without an inbound
-- path (an advertised endpoint or LAN), and none in Penumbra.
testListenerOnlyWithInboundPath :: IO Bool
testListenerOnlyWithInboundPath = do
    st <- mkTestState
    ik <- genIdentity
    relay <- someRelay
    let cfg = asConfig st
    writeIORef (cfgIdentity cfg) (Just ik)
    writeIORef (cfgRelayEntries cfg) [relay]
    writeIORef (cfgListenPort cfg) 19463
    let running = maybe False (const True) <$> readIORef (cfgListenerThread cfg)
    (do
        none <- syncListener st "test"
        r0 <- running
        writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19463]
        opened <- syncListener st "test"
        r1 <- running
        p <- setReachMode st Penumbra
        r2 <- running
        d <- setReachMode st Dusk
        r3 <- running
        assertEq "a listener only with an advertised endpoint, never in Penumbra"
            (False, False, True, True, True, False, True, True)
            (none, r0, opened, r1, isRight p, r2, isRight d, r3)) `finally` stopListener st

-- | Owner decision 2026-12-18 (list D): Go offline closes every session
-- and the listener and refuses every dial; going online reopens what the
-- stop and switches allow.
testGoOffline :: IO Bool
testGoOffline = do
    bob <- mkTestState
    alice <- mkTestState
    bobIk <- genIdentity
    aliceIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    let cfg = asConfig alice
        running = maybe False (const True) <$> readIORef (cfgListenerThread cfg)
        live st = length . filter (maybe False (const True) . siTransport) . Map.elems
            <$> readIORef (cfgSessions (asConfig st))
    writeIORef (cfgListenPort cfg) 19470
    writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19470]
    contact0 <- addTestContact bob aliceIk
    known <- addTestContactAt alice bobIk [InvEndpoint "127.0.0.1" 19471]
    let contact = contact0 && known
    listening <- startListenerIfNeeded bob bobIk 19471 "test"
    (do
        open0 <- syncListener alice "test"
        connectToPeer alice "127.0.0.1" (Just 19471)
        up <- waitUntil 10000 ((== 1) <$> live alice)
        goOffline alice
        r1 <- running
        n1 <- live alice
        dial <- directDialAllowed cfg
        connectToPeer alice "127.0.0.1" (Just 19471)
        s1 <- status alice
        goOnline alice
        r2 <- running
        off <- readIORef (cfgOffline cfg)
        assertEq "offline: no session, no listener, no dial; online: the listener is back"
            (True, True, True, True, False, 0, False, True, True, False)
            (contact, listening, open0, up, r1, n1, dial, "Offline" `isPrefixOf` s1, r2, off))
        `finally` (stopListener bob >> stopListener alice >> closeAll bob >> closeAll alice)

-- | Owner decision 2026-12-18 (list D): direct only joins no relay, even
-- for a contact reachable only through one.
testDirectOnlyJoinsNoRelay :: IO Bool
testDirectOnlyJoinsNoRelay = do
    alice <- genIdentity
    bob <- genIdentity
    mSt <- withStore "direct-only-alice" alice
    mBobFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    theirs <- (\i -> InvRelay "127.0.0.1" 19472 (niPublic i)) <$> genNodeIdentity
    case (mSt, mBobFp) of
        (Just st, Just fp) -> do
            added <- addContactAt st bob fp []
            mStore <- readIORef (cfgIdentityStore (asConfig st))
            setR <- maybe (pure False) (\store -> isRight <$> identityStoreSetContactRelays store fp [theirs]) mStore
            writeIORef (cfgPathMode (asConfig st)) DirectOnly
            connectToContact st fp
            s <- status st
            assertEq "direct only: no relay joined for a relay-only contact"
                (True, True, False, True)
                (added, setR, "through a relay" `isInfixOf` s, "no invitation endpoint" `isInfixOf` s)
        _ -> putStrLn "  FAIL: direct-only test setup" >> pure False

-- | Security review 2026-12-17, H1 (owner decision: in-flight work
-- aborts): a direct dial waiting in its handshake is aborted the moment
-- the stop becomes Penumbra (@True@) or the user goes offline (@False@),
-- and its connection closes; the peer sees the close at once, not when
-- the dial would have registered.
testInFlightDialAborted :: Bool -> IO Bool
testInFlightDialAborted toPenumbra = do
    alice <- mkTestState
    aliceIk <- genIdentity
    relay <- someRelay
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgRelayEntries (asConfig alice)) [relay]
    let port = if toPenumbra then 19473 else 19474
    lst <- TCP.listenOn port
    seenClose <- newEmptyMVar
    -- A peer that accepts and never answers: the dial waits in its handshake.
    server <- forkIO $ do
        t <- TCP.accept lst
        b <- try (TCP.recv t 4096) :: IO (Either SomeException BS.ByteString)
        let waitEnd = do
                more <- try (TCP.recv t 4096) :: IO (Either SomeException BS.ByteString)
                case more of
                    Right c | not (BS.null c) -> waitEnd
                    _ -> putMVar seenClose ()
        either (const (putMVar seenClose ())) (\c -> if BS.null c then putMVar seenClose () else waitEnd) b
        -- As a real peer: close our side too (the dialer's close lingers up
        -- to 5 s for it).
        _ <- try (TCP.close t) :: IO (Either SomeException ())
        pure ()
    (do
        connectToPeer alice "127.0.0.1" (Just port)
        inFlight <- waitUntil 10000 ((== 1) . Map.size <$> readIORef (cfgDirectDials (asConfig alice)))
        if toPenumbra then () <$ setReachMode alice Penumbra else goOffline alice
        closed <- timeout 3000000 (takeMVar seenClose)
        left <- waitUntil 8000 (Map.null <$> readIORef (cfgDirectDials (asConfig alice)))
        n <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        assertEq ("a dial in flight is aborted and its connection closed: "
                    ++ (if toPenumbra then "Penumbra" else "Go offline"))
            (True, Just (), True, 0) (inFlight, closed, left, n))
        `finally` (killThread server >> TCP.closeListener lst >> closeAll alice)

