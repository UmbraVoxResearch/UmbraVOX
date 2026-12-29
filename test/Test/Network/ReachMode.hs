-- SPDX-License-Identifier: Apache-2.0
-- | Relay-only (the Penumbra reach mode of the MVP-S08 settings; was
-- Private mode; T04 item 5, doc/recovery/LIVE-RELAY.md; owner decisions
-- 2026-12-16/17 and MVP-S08 of 2026-12-18).
module Test.Network.ReachMode (runTests) where

import UmbraVox.Network.DHT.Types (DHTNode(..), deriveNodeId)
import UmbraVox.Network.DHT.Service (bootstrapNodeSpec)
import Data.IORef (atomicModifyIORef', newIORef)
import Control.Monad (forever, replicateM, unless)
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

import Test.TUI.Contacts (withCounter)
import Test.TUI.Sim.Util (addTestContact, addTestContactAt, mkTestState, usePlaceholderRelay)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Shutdown (withDHTLock)
import UmbraVox.App.Startup (addPersistentContact, markPersistentContactVerified)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (ContactCard(..), parseContactCardURI)
import UmbraVox.Identity.Pin
    ( Fingerprint(..), InvEndpoint(..), InvRelay(..), deriveInvitationCapability
    , identityFingerprint )
import UmbraVox.Identity.Store
    ( ContactState(..), StoredContact(..), createIdentityStore, identityStoreContacts, identityStoreRemoveContact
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
import UmbraVox.TUI.ContactCard (contactCardURIFor)
import UmbraVox.TUI.Handshake (handshakeInitiator, handshakeInitiatorTo)
import UmbraVox.App.KnockKeys (knockTargetAt)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Render (sessionPathLabel)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeNetwork
    ( connectToContact, connectToPeer, restartDHT, startDHTParticipation, startListenerIfNeeded, syncListener )
import UmbraVox.TUI.RuntimeReach
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime, paddedSlotCount, stopRelayRuntime)
import UmbraVox.TUI.RuntimeSettings (stopMDNSManager)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Network.ReachMode"
    putStrLn (replicate 40 '-')
    a <- testSettingsToggle
    b <- testPrivateNeedsRelay
    c <- testPrivateTurnsThingsOff
    d <- testDirectRefused
    -- Several times: the switch may meet the dial still sending its first frame.
    e <- and <$> replicateM 5 testSwitchClosesDirect
    f <- testPrivateCard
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
    q <- testPenumbraDialsOurEntry
    s <- testRelayOnlyNoDHTTraffic
    r <- testOfflineDuringRestart
    pure (and [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s])

-- | Go offline while an expiry restart holds the DHT lock, with the node
-- halted and not yet started again: the node does not stay on.
testOfflineDuringRestart :: IO Bool
testOfflineDuringRestart = do
    st <- mkTestState
    let cfg = asConfig st
    done <- newEmptyMVar
    withDHTLock cfg $ \current -> do
        _ <- forkIO (goOffline st `finally` putMVar done ())
        threadDelay 500000
        writeIORef (cfgDHTEnabled cfg) True
        pure (current + 1, ())
    takeMVar done
    on <- readIORef (cfgDHTEnabled cfg)
    assertEq "race: DHT on after Go offline" False on

-- | UAT-16: with relay-only on, nothing is sent to a configured DHT node,
-- by a direct start or by the switch.  Control: with it off the same start
-- reaches the node.
testRelayOnlyNoDHTTraffic :: IO Bool
testRelayOnlyNoDHTTraffic = do
    st <- mkTestState
    let cfg = asConfig st
    relay <- someRelay
    writeIORef (cfgRelayEntries cfg) [relay]
    peer <- genNodeIdentity
    nid <- deriveNodeId (niPublic peer)
    let node = DHTNode nid (niPublic peer) "127.0.0.1:19538" 0 Nothing
    dials <- newIORef (0 :: Int)
    listener <- TCP.listenOn 19538
    acceptor <- forkIO . forever $ do
        t <- TCP.accept listener
        atomicModifyIORef' dials (\n -> (n + 1, ()))
        TCP.close t
    writeIORef (cfgDHTPort cfg) 19539
    writeIORef (cfgDHTBootstrapNodes cfg) [bootstrapNodeSpec node]
    (do
        _ <- setRelayOnly st True
        refused <- startDHTParticipation st
        writeIORef (cfgWantDHT cfg) True
        restartDHT st 0
        threadDelay 2000000
        private <- readIORef dials
        _ <- setRelayOnly st False
        started <- startDHTParticipation st
        reached <- waitUntil 5000 ((> 0) <$> readIORef dials)
        assertEq "relay-only: refused, nothing dialled; off: the node is reached"
            (True, 0, Right (), True) (isLeft refused, private, started, reached))
      `finally` (goOffline st >> killThread acceptor >> TCP.closeListener listener)

someRelay :: IO RelayEntry
someRelay = do
    ident <- genNodeIdentity
    pure (RelayEntry "127.0.0.1" 19459 (niPublic ident))

status :: AppState -> IO String
status st = readIORef (asStatusMsg st)

-- | Owner decision MVP-S08 (2026-12-18): the two settings replace the
-- stops; the internal reach mode is derived from them and nothing else
-- can be set (no stop for requests from anyone or from nearby users).
testSettingsToggle :: IO Bool
testSettingsToggle = do
    st <- mkTestState
    let cfg = asConfig st
    r0 <- setRequestPolicy st RequestsCard
    m0 <- currentReachMode cfg
    a <- assertEq "requests card is Twilight" (Right (0, ""), Twilight) (r0, m0)
    relay <- someRelay
    writeIORef (cfgRelayEntries cfg) [relay]
    r1 <- setRelayOnly st True
    m1 <- currentReachMode cfg
    b <- assertEq "relay-only on (with a relay) is Penumbra" (Right (0, ""), Penumbra) (r1, m1)
    r2 <- setRequestPolicy st RequestsNone
    m2 <- currentReachMode cfg
    c <- assertEq "requests none under relay-only stays Penumbra" (Right (0, ""), Penumbra) (r2, m2)
    r3 <- setRelayOnly st False
    m3 <- currentReachMode cfg
    d <- assertEq "relay-only off then is Dusk" (Right (0, ""), Dusk) (r3, m3)
    pure (a && b && c && d)

-- | Owner decision 2026-12-17: relay-only (Penumbra) cannot be turned on
-- without a configured relay; nothing changes then.
testPrivateNeedsRelay :: IO Bool
testPrivateNeedsRelay = do
    st <- mkTestState
    r <- setRelayOnly st True
    mode <- currentReachMode (asConfig st)
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    assertEq "relay-only refused without a relay, the settings stay (Dusk)" (True, Dusk, False)
        (isLeft r, mode, relayOnly)

-- | Relay-only (Penumbra) stops and refuses the DHT and mDNS.
testPrivateTurnsThingsOff :: IO Bool
testPrivateTurnsThingsOff = do
    st <- mkTestState
    let cfg = asConfig st
    relay <- someRelay
    writeIORef (cfgRelayEntries cfg) [relay]
    writeIORef (cfgMDNSEnabled cfg) True
    writeIORef (cfgDiscoverySources cfg) (Set.fromList [DiscMDNS, DiscDHT, DiscConfigFile])
    r <- setRelayOnly st True
    mdns <- readIORef (cfgMDNSEnabled cfg)
    srcs <- readIORef (cfgDiscoverySources cfg)
    a <- assertEq "Relay-only on with a relay; mDNS, the DHT and their sources off, others kept"
        (True, False, Set.fromList [DiscConfigFile]) (isRight r, mdns, srcs)
    runRuntimeCommand st CmdToggleMDNS
    mdns2 <- readIORef (cfgMDNSEnabled cfg)
    s1 <- status st
    runRuntimeCommand st (CmdToggleDiscoverySource 0)
    srcs2 <- readIORef (cfgDiscoverySources cfg)
    s3 <- status st
    let refused s = "Relay-only:" `isPrefixOf` s
    b <- assertEq "mDNS and the mDNS source cannot be turned on"
        (False, Set.fromList [DiscConfigFile], True)
        (mdns2, srcs2, all refused [s1, s3])
    dht <- startDHTParticipation st
    c <- assertEq "the DHT cannot start" True (isLeft dht)
    _ <- setRelayOnly st False
    mdns3 <- readIORef (cfgMDNSEnabled cfg)
    d <- assertEq "back from relay-only turns nothing on by itself (LAN switch off)" False mdns3
    -- L22-07: a change of the request setting changes requests only.
    writeIORef (cfgWantLAN cfg) True
    writeIORef (cfgWantDHT cfg) True
    writeIORef (cfgMDNSEnabled cfg) True
    _ <- setRequestPolicy st RequestsCard
    after <- (,,) <$> readIORef (cfgMDNSEnabled cfg) <*> readIORef (cfgWantLAN cfg) <*> readIORef (cfgWantDHT cfg)
    stopMDNSManager st
    e <- assertEq "a request change leaves LAN and DHT as they are" (True, True, True) after
    pure (a && b && c && d && e)

-- | With relay-only on, a typed address is refused and the listener takes
-- no direct connection in.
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
    _ <- setRelayOnly bob True
    _ <- setRelayOnly alice True
    connectToPeer alice "127.0.0.1" (Just 19458)
    s <- status alice
    a <- assertEq "a typed address is refused with relay-only on" True ("relays only" `isInfixOf` s)
    -- Alice is Bob's contact, so only relay-only can be what refuses her.
    contact0 <- addTestContact bob aliceIk
    known <- addTestContactAt alice bobIk [InvEndpoint "127.0.0.1" 19457]
    let contact = contact0 && known
    listening <- startListenerIfNeeded bob bobIk 19457 "test"
    (do
        _ <- setRelayOnly alice False
        connectToPeer alice "127.0.0.1" (Just 19457)
        threadDelay 2000000
        nBob <- Map.size <$> readIORef (cfgSessions (asConfig bob))
        nAlice <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        b <- assertEq "a relay-only listener takes no direct connection in, even from a contact"
            (True, True, 0, 0) (contact, listening, nBob, nAlice)
        pure (a && b)) `finally` stopListener bob

-- | Security review 2026-12-17, H1: a direct connection that finishes its
-- handshake after relay-only is turned on is refused where it registers, and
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
        -- ... relay-only is turned on before the session registers.
        r <- setRelayOnly alice True
        added <- try (addSession (asConfig alice) at session "late") :: IO (Either SomeException SessionId)
        n <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        a <- assertEq "a direct session finishing after the switch is refused"
            (True, True, True, True, 0) (contact, listening, isRight r, isLeft added, n)
        allowed <- directDialAllowed (asConfig alice)
        b <- assertEq "no direct dial starts with relay-only on" False allowed
        pure (a && b)) `finally` (stopListener bob >> closeAll bob >> closeAll alice)

-- | Security review 2026-12-17, L3: a stricter setting (requests off)
-- closes a session with someone who is no longer a contact, by the
-- contact list now, not the one recorded when the session started.
testStricterStopUsesLiveContacts :: IO Bool
testStricterStopUsesLiveContacts = do
    bob <- mkTestState
    alice <- mkTestState
    bobIk <- genIdentity
    aliceIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    _ <- setRequestPolicy bob RequestsCard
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
        r <- setRequestPolicy bob RequestsNone
        live <- length . filter (maybe False (const True) . siTransport) . Map.elems
            <$> readIORef (cfgSessions (asConfig bob))
        assertEq "turning requests off closes a session with a removed contact"
            (True, True, True, True, Right (1, ""), 0)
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

-- | Owner decision 2026-12-17: turning relay-only on closes direct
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
        r <- setRelayOnly alice True
        sessions <- Map.elems <$> readIORef (cfgSessions (asConfig alice))
        hist <- concat <$> mapM (historyLines) sessions
        b <- assertEq "turning relay-only on closes it" (True, [False], True)
            (isRight r, map (maybe False (const True) . siTransport) sessions,
             any ("Direct session closed: relay-only" `isInfixOf`) hist)
        bobs <- Map.elems <$> readIORef (cfgSessions (asConfig bob))
        bobSaw <- concat <$> mapM historyLines bobs
        bobStatus <- readIORef (asStatusMsg bob)
        unless b (putStrLn ("    history: " ++ show hist ++ "; the other side: " ++ show (bobSaw, bobStatus)))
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
            , scRelays = [], scState = ContactAccepted, scCardToken = BS.empty }
    a <- addPersistentContact (asConfig st) c
    v <- markPersistentContactVerified (asConfig st) fp True
    pure (either (const False) (const True) a && either (const False) (const True) v)

-- | A relay-only (Penumbra) contact card carries no address.
testPrivateCard :: IO Bool
testPrivateCard = do
    alice <- genIdentity
    mSt <- withStore "card-owner" alice
    relay <- someRelay
    case mSt of
        Just st -> do
            writeIORef (cfgAdvertisedEndpoints (asConfig st)) [InvEndpoint "198.51.100.7" 7853]
            writeIORef (cfgRelayEntries (asConfig st)) [relay]
            _ <- setRelayOnly st True
            -- A card carries no loopback relay.
            usePlaceholderRelay (asConfig st)
            mStore <- readIORef (cfgIdentityStore (asConfig st))
            link <- maybe (pure (Left "no store")) (\store -> contactCardURIFor st store False) mStore
            mCard <- either (const (pure Nothing)) (parseContactCardURI . fst) link
            assertEq "a relay-only card has no endpoint" (Just []) (ccEndpoints <$> mCard)
        _ -> assertEq "card setup" True False

-- | Relay-only (Penumbra) reaches a contact only through the relay it is known to wait
-- at: no lookup, no direct endpoint (the contact's stored endpoint is
-- not dialled), and the session shows the relay.
testPrivateReachesByRelay :: IO Bool
testPrivateReachesByRelay = do
    alice <- genIdentity
    bob <- genIdentity
    mBob <- withStore "p-bob" bob
    mAlice <- withStore "p-alice" alice
    fps <- mapM (\ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)) [alice, bob]
    ident <- genNodeIdentity
    rs <- newRelayServer ident defaultRelayLimits (pure [])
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
            _ <- setRelayOnly aliceSt True
            (do
                connectToContact aliceSt bobFp
                s0 <- status aliceSt
                a <- assertEq "no relay known: refused, nothing dialled" True
                    ("no relay known" `isInfixOf` s0)
                writeIORef (cfgContactRelays (asConfig aliceSt)) (Map.singleton bobFpBytes [entry])
                parked <- waitFor 10000 ((== paddedSlotCount 1) <$> relayParkedIds rs)
                connectToContact aliceSt bobFp
                up <- waitFor 15000 ((== 1) . Map.size <$> readIORef (cfgSessions (asConfig aliceSt)))
                labels <- map sessionPathLabel . Map.elems <$> readIORef (cfgSessions (asConfig aliceSt))
                b <- assertEq "Relay-only reaches the contact through its relay, shown as relayed"
                    (True, True, True, ["[1 helper]"]) (okA && okB, parked, up, labels)
                pure (a && b)) `finally` (do
                    _ <- stopRelayRuntime (asConfig bobSt)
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
            , scEndpoints = eps, scCapability = BS.empty, scRelays = [], scState = ContactAccepted
            , scCardToken = BS.empty }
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
            r <- setRelayOnly st True
            connectToContact st fp
            s <- status st
            assertEq "Relay-only does not join a relay only the contact names"
                (True, True, True, True) (added, setR, isRight r, "you have not configured" `isInfixOf` s)
        _ -> putStrLn "  FAIL: F2 test setup" >> pure False

-- | A contact can name the key of a relay we use at its own address: only
-- our entry for that key is dialled, or the connection would show the
-- contact our address before the relay handshake failed.
testPenumbraDialsOurEntry :: IO Bool
testPenumbraDialsOurEntry = do
    alice <- genIdentity
    bob <- genIdentity
    mSt <- withStore "a93-alice" alice
    mBobFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    pk <- niPublic <$> genNodeIdentity
    let ours = RelayEntry "127.0.0.1" 19464 pk
        theirs = InvRelay "127.0.0.1" 19465 pk
    case (mSt, mBobFp) of
        (Just st, Just fp) -> withCounter 19464 $ \atOurs -> withCounter 19465 $ \atTheirs -> do
            writeIORef (cfgRelayEntries (asConfig st)) [ours]
            added <- addContactAt st bob fp []
            mStore <- readIORef (cfgIdentityStore (asConfig st))
            setR <- maybe (pure False) (\store -> isRight <$> identityStoreSetContactRelays store fp [theirs]) mStore
            r <- setRelayOnly st True
            connectToContact st fp
            let reached n = do
                    seen <- (> 0) <$> readIORef atOurs
                    if seen || n <= (0 :: Int) then pure seen else threadDelay 50000 >> reached (n - 1)
            joined <- reached 100
            threadDelay 500000
            seen <- readIORef atTheirs
            assertEq "Relay-only dials our entry, never the address a contact gave for its key"
                (True, True, True, True, 0) (added, setR, isRight r, joined, seen)
        _ -> putStrLn "  FAIL: A-P5 test setup" >> pure False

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
        p <- setRelayOnly st True
        r2 <- running
        d <- setRelayOnly st False
        r3 <- running
        assertEq "a listener only with an advertised endpoint, never with relay-only on"
            (False, False, True, True, True, False, True, True)
            (none, r0, opened, r1, isRight p, r2, isRight d, r3)) `finally` stopListener st

-- | Owner decision 2026-12-18 (list D): Go offline closes every session
-- and the listener and refuses every dial; going online reopens what the
-- settings and switches allow.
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
                (added, setR, "through a relay" `isInfixOf` s, "no stored address" `isInfixOf` s)
        _ -> putStrLn "  FAIL: direct-only test setup" >> pure False

-- | Security review 2026-12-17, H1 (owner decision: in-flight work
-- aborts): a direct dial waiting in its handshake is aborted the moment
-- relay-only is turned on (@True@) or the user goes offline (@False@),
-- and its connection closes; the peer sees the close at once, not when
-- the dial would have registered.
testInFlightDialAborted :: Bool -> IO Bool
testInFlightDialAborted toRelayOnly = do
    alice <- mkTestState
    aliceIk <- genIdentity
    relay <- someRelay
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgRelayEntries (asConfig alice)) [relay]
    let port = if toRelayOnly then 19473 else 19474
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
        if toRelayOnly then () <$ setRelayOnly alice True else goOffline alice
        closed <- timeout 3000000 (takeMVar seenClose)
        left <- waitUntil 8000 (Map.null <$> readIORef (cfgDirectDials (asConfig alice)))
        n <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        assertEq ("a dial in flight is aborted and its connection closed: "
                    ++ (if toRelayOnly then "relay-only" else "Go offline"))
            (True, Just (), True, 0) (inFlight, closed, left, n))
        `finally` (killThread server >> TCP.closeListener lst >> closeAll alice)

