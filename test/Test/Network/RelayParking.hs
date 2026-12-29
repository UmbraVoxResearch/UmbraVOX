-- SPDX-License-Identifier: Apache-2.0
-- | One parked connection per relay ("UmbraVox.App.RelayPark"): its list of
-- ids, the change of list and epoch on the same connection, the lock, a
-- restarted relay and two accepts at once.  Real localhost TCP and identity
-- stores.  Part of suite @relay-runtime@.
module Test.Network.RelayParking (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception
    (MaskingState(..), SomeException, catch, finally, getMaskingState, mask_, try)
import Control.Monad (forever, unless, void)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.Timeout (timeout)

import Test.Network.RelayParkUtil (padded)

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS, together)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.RelayJoin (updateNeeded)
import UmbraVox.App.RelayPark
import UmbraVox.App.Shutdown (networkEpoch, stopRelayRuntime)
import UmbraVox.App.Startup (addPersistentContact, nudgeRelayRuntime)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), deriveInvitationCapability, identityFingerprint)
import UmbraVox.Identity.Store
    (ContactState(..), StoredContact(..), createIdentityStore, identityStoreCardToken)
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
    (ParkEvents(..), RelayError(..), defaultParkTiming, openPark, relayJoin, runPark, stopPark)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyRecv, anyShutdown)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.ContactCard (contactCardURIFor)
import UmbraVox.TUI.RuntimeLock (lockApp)
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime, joinViaRelays, tuiCallbacks)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = and <$> sequence
    [ testIdsOfTwoLists, testOnePlace, testAddedWhileParked, testNewEpoch, testTwoAtOnce
    , testLockClosesParked, testRelayRestarted, testStalledCardJoins
    , testStopEndsAccepting, testOtherVersion, testCallbacksUnmasked ]

-- Helpers --------------------------------------------------------------------

data Peer = Peer
    { pSt :: AppState
    , pIk :: IdentityKey
    , pFp :: Fingerprint
    }

mkPeer :: String -> IO Peer
mkPeer name = do
    st <- mkTestState
    ik <- genIdentity
    fp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
        >>= maybe (ioError (userError "no fingerprint")) pure
    tmp <- getProjectTmpDir
    let dir = tmp </> "relay-parking"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("relay parking test passphrase " ++ name))
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    pure (Peer st ik fp)

-- | @owner@ accepts @peer@ as a contact with the slot capability @cap@.
contact :: Peer -> Peer -> BS.ByteString -> IO ()
contact owner peer cap = addPersistentContact (asConfig (pSt owner)) c
    >>= either (ioError . userError . show) pure
  where
    c = StoredContact
        { scFingerprint = pFp peer, scEd25519Public = ikEd25519Public (pIk peer)
        , scX25519Public = ikX25519Public (pIk peer), scName = Nothing, scVerified = False
        , scEndpoints = [], scCapability = cap, scRelays = [], scState = ContactAccepted
        , scCardToken = BS.empty }

-- | Each accepts the other; returns the slot @caller@ joins at @owner@.
befriend :: Peer -> Peer -> IO BS.ByteString
befriend owner caller = do
    seed <- toByteString (ikEd25519Secret (pIk caller))
    cap <- deriveInvitationCapability seed (pFp owner)
    contact owner caller cap
    contact caller owner BS.empty
    pure cap

-- | Fill @owner@'s contacts with @n@ others.
others :: Peer -> Int -> IO ()
others owner n = mapM_ one [1 .. n]
  where
    one i = mkPeer ("other-" ++ show i) >>= \p -> randomBytes 32 >>= contact owner p

call :: Peer -> Peer -> BS.ByteString -> RelayEntry -> IO Bool
call caller owner cap entry =
    either (const False) (const True) <$> joinViaRelays (pSt caller) (pIk caller) (pFp owner) cap [entry]

-- | Poll for up to 60 s.
eventually :: IO Bool -> IO Bool
eventually cond = go (1200 :: Int)
  where
    go n = cond >>= \ok -> if ok || n <= 0 then pure ok else threadDelay 50000 >> go (n - 1)

holds :: RelayServer -> Int -> Int -> IO Bool
holds rs connections ids = eventually $
    (&&) <$> ((== connections) . fst <$> relayCounts rs) <*> ((== ids) <$> relayParkedIds rs)

sessions :: Peer -> IO Int
sessions p = Map.size <$> readIORef (cfgSessions (asConfig (pSt p)))

endPeer :: Peer -> IO ()
endPeer p = do
    _ <- stopRelayRuntime (asConfig (pSt p))
    all' <- readIORef (cfgSessions (asConfig (pSt p)))
    mapM_ (\si -> mapM_ (\t -> anyClose t `catch` (\(_ :: SomeException) -> pure ())) (siTransport si))
        (Map.elems all')

-- | A relay on @port@; the action gets the server, its service and entry.
withRelay :: Int -> (RelayServer -> IORef RelayService -> RelayEntry -> IO Bool) -> IO Bool
withRelay port act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident defaultRelayLimits (pure [])
    startRelayService rs port >>= \case
        Left e -> assertEq ("relay on " ++ show port ++ ": " ++ e) True False
        Right svc -> do
            ref <- newIORef svc
            act rs ref (RelayEntry "127.0.0.1" port (niPublic ident))
                `finally` (readIORef ref >>= stopRelayService)

startAt :: Peer -> RelayEntry -> IO ()
startAt p entry = do
    writeIORef (cfgRelayEntries (asConfig (pSt p))) [entry]
    ensureRelayRuntime (pSt p) (pIk p)

-- | Forward TCP from @port@ to @target@, counting the connections.
withProxy :: Int -> Int -> (IORef Int -> IO Bool) -> IO Bool
withProxy port target act = do
    count <- newIORef (0 :: Int)
    listener <- TCP.listenOn port
    acceptor <- forkIO . forever $ do
        near <- TCP.accept listener
        atomicModifyIORef' count (\n -> (n + 1, ()))
        far <- TCP.connectWithTimeoutUs 10000000 "127.0.0.1" target
        pipe near far
    act count `finally` (killThread acceptor >> TCP.closeListener listener)

pipe :: TCP.TCPTransport -> TCP.TCPTransport -> IO ()
pipe a b = void (pump a b) >> void (pump b a)
  where
    pump from to = forkIO $ do
        let go = do
                byte <- TCP.recv from 1
                unless (BS.null byte) (TCP.send to byte >> go)
        _ <- try go :: IO (Either SomeException ())
        _ <- try (anyShutdown (AnyTransport to)) :: IO (Either SomeException ())
        pure ()

-- Tests ----------------------------------------------------------------------

testIdsOfTwoLists :: IO Bool
testIdsOfTwoLists = do
    let slot byte = ParkCard (BS.singleton byte) (BS.replicate 32 byte)
        rid = BS.replicate 32
        named l i = case slotForId (rid i) l of
            Just (ParkCard t _) -> Just t
            Just (ParkContact c) -> Just (scCapability c)
            Nothing -> Nothing
        steps = scanl (flip nextIdLists) noIdLists
            [ [(rid 1, slot 10), (rid 2, slot 20)], [(rid 3, slot 10), (rid 4, slot 20)]
            , [(rid 3, slot 10), (rid 4, slot 20)], [(rid 5, slot 10)] ]
        ten = Just (BS.singleton 10)
    case steps of
        [_, _, two, same, removed] -> assertEq
            "an id of the previous list still names its slot; older, removed and unknown ids name none"
            ([ten, ten], [ten, ten], [ten, ten, Nothing, Nothing, Nothing])
            ( map (named two) [1, 3], map (named same) [1, 3]
            , map (named removed) [5, 3, 1, 4, 9] )
        _ -> assertEq "setup (lists)" True False

testOnePlace :: IO Bool
testOnePlace = withRelay 19558 $ \rs _ _ -> withProxy 19559 19558 $ \count -> do
    bob <- mkPeer "one-bob"
    alice <- mkPeer "one-alice"
    _ <- befriend bob alice
    let key = relayServerKey rs
    (`finally` endPeer bob) $ do
        startAt bob (RelayEntry "127.0.0.1" 19559 key)
        one <- holds rs 1 16
        others bob 16
        many <- holds rs 1 32
        dialled <- readIORef count
        assertEq "1 and 17 contacts: one parked connection, 16 then 32 ids, never a new one"
            (True, True, 1) (one, many, dialled)

testAddedWhileParked :: IO Bool
testAddedWhileParked = withRelay 19560 $ \rs _ entry -> withProxy 19561 19560 $ \count -> do
    bob <- mkPeer "added-bob"
    alice <- mkPeer "added-alice"
    others bob 1
    (`finally` mapM_ endPeer [bob, alice]) $ do
        startAt bob entry { rePort = 19561 }
        parked <- holds rs 1 16
        cap <- befriend bob alice
        reached <- eventually (call alice bob cap entry)
        up <- eventually ((== 1) <$> sessions bob)
        dialled <- readIORef count
        -- The parked connection and the one that accepted.
        assertEq "a contact added while parked is reached without a new parked connection"
            (True, True, True, 2) (parked, reached, up, dialled)

testNewEpoch :: IO Bool
testNewEpoch = withRelay 19562 $ \rs _ entry -> withProxy 19563 19562 $ \count -> do
    bob <- mkPeer "epoch-bob"
    alice <- mkPeer "epoch-alice"
    cap <- befriend bob alice
    ahead <- newIORef (0 :: Word64)
    let cfg = asConfig (pSt bob)
        clock = (+) <$> readIORef ahead <*> (floor <$> getPOSIXTime)
    real <- floor <$> getPOSIXTime
    ids <- mapM (deriveRid cap (reKey entry)) [relayEpoch real, relayEpoch real + 1]
    g <- networkEpoch cfg
    callbacks <- tuiCallbacks (pSt bob)
    writeIORef (cfgRelayEntries cfg) [entry { rePort = 19563 }]
    (`finally` mapM_ endPeer [bob, alice]) $ case ids of
        [Just now, Just next] -> do
            startParking (ParkContext cfg (pIk bob) g callbacks clock (pure ()) (30 * 1000000) (pure ()))
            parked <- holds rs 1 16
            writeIORef ahead relayEpochSeconds
            nudgeRelayRuntime cfg
            moved <- eventually (idParked entry next)
            gone <- not <$> idParked entry now
            reached <- call alice bob cap entry
            dialled <- readIORef count
            -- The parked connection and one accept for each of the two joins.
            assertEq "the next epoch's list on the same connection; the caller reaches it"
                (True, True, True, 3) (parked, moved && gone, reached, dialled)
        _ -> assertEq "setup (ids)" True False

-- | Whether the id is parked, found by joining it.
idParked :: RelayEntry -> BS.ByteString -> IO Bool
idParked entry rid = relayJoin entry [rid]
    >>= either (const (pure False)) (\t -> anyClose t >> pure True)

testTwoAtOnce :: IO Bool
testTwoAtOnce = withRelay 19564 $ \rs _ entry -> do
    bob <- mkPeer "two-bob"
    alice <- mkPeer "two-alice"
    carol <- mkPeer "two-carol"
    capA <- befriend bob alice
    capC <- befriend bob carol
    (`finally` mapM_ endPeer [bob, alice, carol]) $ do
        startAt bob entry
        parked <- holds rs 1 16
        joined <- together [call alice bob capA entry, call carol bob capC entry]
        both <- eventually ((== 2) <$> sessions bob)
        peers <- Map.elems <$> readIORef (cfgSessionPeers (asConfig (pSt bob)))
        let Fingerprint a = pFp alice
            Fingerprint c = pFp carol
        assertEq "two contacts joined at once get their own sessions"
            (True, [True, True], True, True, True) (parked, joined, both, a `elem` peers, c `elem` peers)

testLockClosesParked :: IO Bool
testLockClosesParked = withRelay 19565 $ \rs _ entry -> do
    bob <- mkPeer "lock-bob"
    alice <- mkPeer "lock-alice"
    _ <- befriend bob alice
    (`finally` endPeer bob) $ do
        startAt bob entry
        parked <- holds rs 1 16
        lockWithStore (pSt bob)
        closed <- holds rs 0 0
        workers <- Map.null <$> readIORef (cfgRelayParked (asConfig (pSt bob)))
        assertEq "a lock closes the parked connection and ends the workers"
            (True, True, True) (parked, closed, workers)

-- | A lock needs a named identity store; without one it is refused.
lockWithStore :: AppState -> IO ()
lockWithStore st = do
    saved <- currentOptions
    tmp <- getProjectTmpDir
    setOptions saved { optIdentityStore = Just (tmp </> "relay-parking" </> "lock-bob.store") }
    lockApp st `finally` setOptions saved

testRelayRestarted :: IO Bool
testRelayRestarted = withRelay 19566 $ \rs service entry -> do
    bob <- mkPeer "again-bob"
    alice <- mkPeer "again-alice"
    cap <- befriend bob alice
    (`finally` mapM_ endPeer [bob, alice]) $ do
        startAt bob entry
        parked <- holds rs 1 16
        readIORef service >>= stopRelayService
        gone <- holds rs 0 0
        restarted <- eventually $ startRelayService rs 19566 >>= \case
            Left _ -> pure False
            Right svc -> writeIORef service svc >> pure True
        back <- holds rs 1 16
        reached <- call alice bob cap entry
        assertEq "a restarted relay is parked at again by itself"
            (True, True, True, True, True) (parked, gone, restarted, back, reached)

-- | Somebody holding the card completes two joins and sends nothing: a third
-- finds no place, a contact gets through, and once the two have timed out the
-- card's id works again.
testStalledCardJoins :: IO Bool
testStalledCardJoins = withRelay 19567 $ \rs _ entry -> do
    bob <- mkPeer "stall-bob"
    alice <- mkPeer "stall-alice"
    cap <- befriend bob alice
    let cfg = asConfig (pSt bob)
    store <- readIORef (cfgIdentityStore cfg) >>= maybe (ioError (userError "no store")) pure
    writeIORef (cfgRelayEntries cfg) [entry]
    _ <- contactCardURIFor (pSt bob) store False >>= either (ioError . userError) pure
    token <- identityStoreCardToken store
    now <- floor <$> getPOSIXTime
    cardRid <- cardReachCapability token (ikX25519Public (pIk bob))
        >>= maybe (pure Nothing) (\c -> deriveRid c (reKey entry) (relayEpoch now))
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    g <- networkEpoch cfg
    callbacks <- tuiCallbacks (pSt bob)
    (`finally` mapM_ endPeer [bob, alice]) $ case cardRid of
        Just rid -> do
            let clock = floor <$> getPOSIXTime
            startParking (ParkContext cfg (pIk bob) g callbacks clock (pure ()) (15 * 1000000) (pure ()))
            parked <- holds rs 1 16
            stalled <- mapM (const (relayJoin entry [rid])) [1 :: Int, 2]
            third <- relayJoin entry [rid]
            reached <- call alice bob cap entry
            ended <- mapM (either (const (pure False)) closedByPeer) stalled
            again <- eventually (idParked entry rid)
            assertEq "two silent joins on a card's id: a third refused, a contact in, the id free again"
                (True, True, True, [True, True], True)
                (parked, either (== RelayRefusedWith RefuseUnavailable) (const False) third, reached, ended, again)
        Nothing -> assertEq "setup (card id)" True False

-- | Wait until the other side ends the circuit.
closedByPeer :: AnyTransport -> IO Bool
closedByPeer t = do
    got <- timeout (60 * 1000000) (anyRecv t 1)
    anyClose t
    pure (got == Just BS.empty)

-- | A lock or Quit ends the accepting of a join that is still in its
-- handshake, long before the handshake's time limit.
testStopEndsAccepting :: IO Bool
testStopEndsAccepting = withRelay 19569 $ \rs _ entry -> do
    bob <- mkPeer "stop-bob"
    let cfg = asConfig (pSt bob)
    store <- readIORef (cfgIdentityStore cfg) >>= maybe (ioError (userError "no store")) pure
    writeIORef (cfgRelayEntries cfg) [entry]
    _ <- contactCardURIFor (pSt bob) store False >>= either (ioError . userError) pure
    token <- identityStoreCardToken store
    now <- floor <$> getPOSIXTime
    cardRid <- cardReachCapability token (ikX25519Public (pIk bob))
        >>= maybe (pure Nothing) (\c -> deriveRid c (reKey entry) (relayEpoch now))
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    g <- networkEpoch cfg
    callbacks <- tuiCallbacks (pSt bob)
    (`finally` endPeer bob) $ case cardRid of
        Just rid -> do
            let clock = floor <$> getPOSIXTime
            startParking (ParkContext cfg (pIk bob) g callbacks clock (pure ()) (600 * 1000000) (pure ()))
            parked <- holds rs 1 16
            joined <- relayJoin entry [rid]
            _ <- stopRelayRuntime cfg
            ended <- either (const (pure False)) closedByPeer joined
            assertEq "stopping the runtime ends a join still in its handshake" (True, True) (parked, ended)
        Nothing -> assertEq "setup (card id)" True False

-- | A relay that answers every first message with REFUSED version.
otherVersionRelay :: Int -> (RelayEntry -> IO Bool) -> IO Bool
otherVersionRelay port act = do
    ident <- genNodeIdentity
    listener <- TCP.listenOn port
    server <- forkIO . forever $ do
        t <- AnyTransport <$> TCP.accept listener
        void . forkIO $ noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) t
            >>= mapM_ (\(ns, _) -> do
                ch <- newChannel t ns
                _ <- recvFirstMsg ch
                void (sendMsg ch (Refused RefuseVersion))
                closeChannel ch)
    act (RelayEntry "127.0.0.1" port (niPublic ident))
        `finally` (killThread server >> TCP.closeListener listener)

testOtherVersion :: IO Bool
testOtherVersion = otherVersionRelay 19570 $ \entry -> do
    bob <- mkPeer "version-bob"
    alice <- mkPeer "version-alice"
    cap <- befriend bob alice
    (`finally` mapM_ endPeer [bob, alice]) $ do
        dialled <- joinViaRelays (pSt alice) (pIk alice) (pFp bob) cap [entry]
        startAt bob entry
        said <- eventually ((== updateNeeded) <$> readIORef (asStatusMsg (pSt bob)))
        assertEq "another protocol version: the dial and the parking say that an update is needed"
            (True, True) (either ("Update needed: contact's helper" `isInfixOf`) (const False) dialled, said)

-- | The callbacks and helper threads are unmasked even when 'runPark' is
-- called masked, so that timeouts work in them.
testCallbacksUnmasked :: IO Bool
testCallbacksUnmasked = withRelay 19568 $ \_ _ entry -> do
    keys <- genNodeIdentity
    rid <- randomBytes 32
    ids <- padded [rid]
    seen <- newEmptyMVar
    listed <- newEmptyMVar
    openPark entry (niSecret keys, niPublic keys) ids >>= \case
        Left e -> assertEq ("park: " ++ show e) True False
        Right park -> do
            let events = ParkEvents
                    { peParked = void (tryPutMVar listed ())
                    , peIncoming = \_ _ -> getMaskingState >>= putMVar seen
                    , peHelpers = \_ -> pure () }
            runner <- forkIO (mask_ (void (runPark park defaultParkTiming events)))
            -- Only once the relay holds the id: before, it refuses the join.
            joiner <- forkIO (takeMVar listed >> void (relayJoin entry [rid]))
            state <- timeout (60 * 1000000) (takeMVar seen)
            stopPark park
            mapM_ killThread [joiner, runner]
            assertEq "a callback of a masked runPark is unmasked" (Just Unmasked) state
