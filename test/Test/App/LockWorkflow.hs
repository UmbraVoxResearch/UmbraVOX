-- SPDX-License-Identifier: Apache-2.0
-- | WF-09, UAT-23: the explicit lock and the exit workflow.
--
-- The lock is its own state beside Go offline: after it the listener port
-- refuses connections, the peer's session has ended, the pending request
-- and the dial are gone, the DHT, LAN and relay workers are stopped, the
-- identity, the store handle and the session keys are released; a late
-- callback of a pre-lock thread registers nothing, also after the unlock;
-- a wrong passphrase keeps the user locked and the right one restores the
-- same identity and contacts, restarting only what the stored settings
-- allow (offline stays offline); Quit runs the same teardown; the runtime
-- log of a lock and an unlock holds no passphrase, key or message text.
module Test.App.LockWorkflow (runTests) where

import UmbraVox.Crypto.Generated.FFI.GCM (gcmEncrypt)
import System.Posix.Signals (Handler(..), installHandler, sigXFSZ)
import System.Posix.Resource
    (Resource(..), ResourceLimit(..), ResourceLimits(..), getResourceLimit, setResourceLimit)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, finally, try)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Control.Monad (forever, when)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

import Test.TUI.Sim.Util
    (addTestContact, addTestContactAt, addTestSession, addTestSessionWithHistory, coverTyped, mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.Shutdown
    ( epochCurrent, isStaleWork, lockedRefused, networkEpoch, releaseSecrets, stopMDNSRuntime )
import qualified Test.TUI.Screens as Screens
import UmbraVox.App.Startup
    ( identityStorePathFromOptions, initializePersistentIdentityWith, installUnlockedStore )
import UmbraVox.App.Switches (lanKey, storeSwitch)
import UmbraVox.BuildProfile (mvpStrictProfile)
import UmbraVox.Chat.Contacts (contactListToList)
import UmbraVox.Chat.Session (ChatSession, initChatSession)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint, InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store
    ( BlockedKey(..), IdentityStore, createIdentityStore, identityStoreBlock, identityStoreBlocked
    , identityStoreContacts, identityStoreIdentity, identityStorePath, identityStoreReplaceIdentity
    , identityStoreSetCardToken, identityStoreSetDHTSecret, identityStoreSetSetting, identityStoreUnblock
    , identityStoreWithContacts, unlockIdentityStore, ContactState(..), StoredContact(..)
    , deriveStoreKey, encodeStorePayloadV7 )
import UmbraVox.Network.DHT.Service (DHTService(..), bootstrapNodeSpec)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), dhtSendRPC, genNodeIdentity)
import UmbraVox.Network.DHT.Types (DHTMessage(..), DHTNode(..), deriveNodeId)
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.Network.Listener (ListenerCallbacks(..))
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.Protocol.Knock (KnockState(..))
import UmbraVox.TUI.Actions (quitApp)
import UmbraVox.TUI.Actions.Session (directDialAllowed)
import UmbraVox.App.Cover (Cover(..))
import UmbraVox.TUI.Cover (coverNow)
import UmbraVox.TUI.Input (handleEvent, handleLockedInput, handleNormal, handlePrivacyDlg)
import UmbraVox.TUI.Render (lockScreenLines, privacyTag, statusBarConnTag)
import UmbraVox.TUI.RuntimeCommand (commandForMenuItem, runRuntimeCommand)
import UmbraVox.TUI.RuntimeLock (lockApp, lockNoStore, resetIdentityKey, tryUnlock)
import UmbraVox.TUI.RuntimeNetwork
    ( connectToPeer, startDHTParticipation, startListenerIfNeeded, syncListener, tuiCallbacks )
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "App.LockWorkflow"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testLockClosesEverything
        , testLateCallbackRefused
        , testWrongThenRightPassphrase
        , testOfflineStaysOffline
        , testQuitRunsTeardown
        , testRuntimeLogHasNoSecrets
        , testCommandsRefusedWhileLocked
        , testLockReachable
        , testLockWithoutUsableStore
        , testLockStopsDialing
        , testSaveAfterUnlockKeepsPassphrase
        , testSaveAfterTwoLockRounds
        , testLockDuringSaves
        , testNoChatNoReconnect
        , testInterruptedMigration
        , testReleasedHandleRefusesWrites
        , testResetAfterUnlock
        , testStartThenSave
        , testReleaseBeforeIdentityWipe
        ]
    pure (and results)

-- | The stored identity, contact count and blocked count that a restart
-- (a new unlock with the real passphrase) reads; 'Nothing' if it is refused.
restarted :: String -> IO (Maybe (Maybe Fingerprint, Int, Int))
restarted pass = do
    path <- maybe (error "lock test: no store path") pure =<< identityStorePathFromOptions
    pw <- fromByteString (strToBS pass)
    r <- unlockIdentityStore path pw
    case r of
        Left _ -> pure Nothing
        Right store -> do
            let ik = identityStoreIdentity store
            fp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
            contacts <- length <$> identityStoreContacts store
            blocked <- length <$> identityStoreBlocked store
            pure (Just (fp, contacts, blocked))

-- | A passphrase of the same length in zero bytes.
zeros :: String -> String
zeros = map (const '\0')

liveStore :: AppState -> IO IdentityStore
liveStore st = maybe (error "lock test: no store handle") pure =<< readIORef (cfgIdentityStore (asConfig st))

blockSomeone :: IdentityStore -> IO (Either String ())
blockSomeone store = do
    other <- genIdentity
    r <- identityStoreBlock store (BlockedKey (ikEd25519Public other) (ikX25519Public other))
    pure (either (Left . show) Right r)

fingerprintOf :: IdentityKey -> IO (Maybe Fingerprint)
fingerprintOf ik = identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)

-- | A save after a lock and an unlock is encrypted under the passphrase the
-- user typed: a restart accepts it and reads everything, and refuses the
-- same number of zero bytes.
testSaveAfterUnlockKeepsPassphrase :: IO Bool
testSaveAfterUnlockKeepsPassphrase = withLockStore "resave" $ \alice aliceIk pass -> do
    fp <- fingerprintOf aliceIk
    bobIk <- genIdentity
    added <- addTestContact alice bobIk
    sid <- addTestSession (asConfig alice) "peer"
    (near, _) <- newLoopbackPair "open-chat"
    atomicModifyIORef' (cfgSessions (asConfig alice))
        (\m -> (Map.adjust (\si -> si { siTransport = Just (AnyTransport near) }) sid m, ()))
    lockApp alice
    still <- tryUnlock alice pass
    offered <- readIORef (asDialogMode alice)
    reconnect <- assertEq "after the unlock the contacts are offered for Reconnect" (Just "Your Contacts")
        (case offered of
            Just (DlgModal m) -> Just (mdTitle m)
            _ -> Nothing)
    saved <- blockSomeone =<< liveStore alice
    real <- restarted pass
    zero <- restarted (zeros pass)
    kept <- assertEq "save after unlock: restart reads identity, contact and change; zero passphrase refused"
        (True, False, Right (), Just (fp, 1, 1), Nothing) (added, still, saved, real, zero)
        `finally` closeAll alice
    pure (kept && reconnect)

-- | The box is for chats a lock closed: with none open, none is offered.
testNoChatNoReconnect :: IO Bool
testNoChatNoReconnect = withLockStore "no-chat" $ \alice _ pass -> do
    bobIk <- genIdentity
    _ <- addTestContact alice bobIk
    lockApp alice
    still <- tryUnlock alice pass
    offered <- readIORef (asDialogMode alice)
    assertEq "no chat was closed: no Reconnect box after the unlock" (False, Nothing) (still, offered)
        `finally` closeAll alice

testSaveAfterTwoLockRounds :: IO Bool
testSaveAfterTwoLockRounds = withLockStore "rounds" $ \alice aliceIk pass -> do
    fp <- fingerprintOf aliceIk
    lockApp alice
    wrong <- tryUnlock alice "not the passphrase"
    still1 <- tryUnlock alice pass
    saved1 <- blockSomeone =<< liveStore alice
    lockApp alice
    still2 <- tryUnlock alice pass
    saved2 <- blockSomeone =<< liveStore alice
    real <- restarted pass
    zero <- restarted (zeros pass)
    assertEq "two lock rounds, wrong passphrase first: both saves kept under the real passphrase"
        (True, False, False, Right (), Right (), Just (fp, 0, 2), Nothing)
        (wrong, still1, still2, saved1, saved2, real, zero)
        `finally` closeAll alice

-- | Save blocks one after another while the app locks; every save that
-- said it was made is in the file under the real passphrase, and the saves
-- after the lock are refused.
lockWhileSaving :: AppState -> String -> Int -> IO Bool
lockWhileSaving alice pass had = do
    store <- liveStore alice
    first <- newEmptyMVar
    done <- newEmptyMVar
    let save n acc = do
            r <- blockSomeone store
            when (n == (1 :: Int)) (putMVar first ())
            case r of
                Right () | n < 8 -> save (n + 1) (acc + 1)
                Right () -> pure (acc + 1, r)
                Left _ -> pure (acc, r)
    _ <- forkIO (save 1 (0 :: Int) >>= putMVar done)
    takeMVar first
    lockApp alice
    (saved, end) <- takeMVar done
    after <- blockSomeone store
    real <- restarted pass
    let blockedNow = fmap (\(_, _, k) -> k) real
    assertEq "lock during saves: what was saved is kept, later saves refused"
        (Just (had + saved), Left "StoreReleased", True)
        (blockedNow, after, saved >= 1 && (saved == 8 || end == Left "StoreReleased"))

-- | UAT-24: lock while a save runs.
testLockDuringSaves :: IO Bool
testLockDuringSaves = withLockStore "during-save" $ \alice _ pass ->
    lockWhileSaving alice pass 0 `finally` closeAll alice

-- | UAT-24: a version 7 store whose first save is cut off (a partial
-- temporary file beside it, and a write that fails) keeps its bytes and
-- opens again; the next save completes the migration, also with a lock
-- during the saves.
testInterruptedMigration :: IO Bool
testInterruptedMigration = withLockStore "migration" $ \alice aliceIk pass -> do
    path <- maybe (error "lock test: no store path") pure =<< identityStorePathFromOptions
    peer <- genIdentity
    fp <- fingerprintOf peer >>= maybe (ioError (userError "no fingerprint")) pure
    let old = StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
            , scX25519Public = ikX25519Public peer, scName = Nothing, scVerified = True
            , scEndpoints = [], scCapability = BS.empty, scRelays = []
            , scState = ContactAccepted, scCardToken = BS.empty }
    header <- BS.take 9 <$> BS.readFile path
    salt <- BS.take 32 . BS.drop 9 <$> BS.readFile path
    payload <- encodeStorePayloadV7 aliceIk [old] Nothing Map.empty [] BS.empty
        >>= maybe (ioError (userError "no version 7 payload")) pure
    key <- deriveStoreKey salt (strToBS pass)
    nonce <- randomBytes 12
    (ct, tag) <- gcmEncrypt key nonce header payload
    lockApp alice
    BS.writeFile path (BS.concat [header, salt, nonce, ct, tag])
    BS.writeFile (path ++ ".partial-identity-store.tmp") (BS.take 40 ct)
    v7 <- BS.readFile path
    opened <- tryUnlock alice pass
    seen <- map (\c -> (scState c, scVerified c)) <$> (identityStoreContacts =<< liveStore alice)
    cut <- liveStore alice >>= \s -> withFileSizeLimit 64 (blockSomeone s)
    unchanged <- (== v7) <$> BS.readFile path
    lockApp alice
    again <- tryUnlock alice pass
    a <- assertEq "cut off: version 7 opens, the failed save changes no byte, opens again"
        (False, [(ContactAccepted, True)], True, True, False)
        (opened, seen, either (const True) (const False) cut, unchanged, again)
    b <- lockWhileSaving alice pass 0
    migrated <- (/= v7) <$> BS.readFile path
    _ <- tryUnlock alice pass
    kept <- map (\c -> (scState c, scVerified c)) <$> (identityStoreContacts =<< liveStore alice)
    c <- assertEq "the save completes the migration and keeps the contact"
        (True, [(ContactAccepted, True)]) (migrated, kept)
    pure (a && b && c) `finally` closeAll alice

-- | Run @act@ with files limited to @bytes@: a write past the limit fails,
-- as on a full disk.
withFileSizeLimit :: Integer -> IO a -> IO a
withFileSizeLimit bytes act = do
    old <- getResourceLimit ResourceFileSize
    ignored <- installHandler sigXFSZ Ignore Nothing
    setResourceLimit ResourceFileSize old { softLimit = ResourceLimit bytes }
    act `finally` do
        setResourceLimit ResourceFileSize old
        _ <- installHandler sigXFSZ ignored Nothing
        pure ()

-- | A thread that kept the handle from before the lock cannot write: every
-- save is refused and the file does not change, also after the unlock.
testReleasedHandleRefusesWrites :: IO Bool
testReleasedHandleRefusesWrites = withLockStore "released" $ \alice _ pass -> do
    old <- liveStore alice
    let path = identityStorePath old
    lockApp alice
    before <- BS.readFile path
    other <- genIdentity
    let attempts =
            [ blockSomeone old
            , showResult <$> identityStoreSetSetting old lanKey (Just (strToBS "1"))
            , showResult <$> identityStoreSetCardToken old (BS.replicate 16 9)
            , showResult <$> identityStoreSetDHTSecret old (BS.replicate 32 9)
            , showResult <$> identityStoreUnblock old (BS.replicate 32 9)
            , either (Left . show) (const (Right ())) <$> identityStoreReplaceIdentity old other
            ]
    locked <- sequence attempts
    afterLocked <- BS.readFile path
    _ <- tryUnlock alice pass
    unlocked <- sequence attempts
    afterUnlocked <- BS.readFile path
    let refused = replicate (length attempts) (Left "StoreReleased")
    assertEq "released handle: every write refused, file byte for byte unchanged"
        (refused, True, refused, True)
        (locked, afterLocked == before, unlocked, afterUnlocked == before)
        `finally` closeAll alice
  where
    showResult = either (Left . show) Right

-- | Reset after an unlock: a restart reads the new identity; the handle
-- from before the reset (it holds the wiped old keys) cannot write.
testResetAfterUnlock :: IO Bool
testResetAfterUnlock = withLockStore "reset" $ \alice aliceIk pass -> do
    fp0 <- fingerprintOf aliceIk
    lockApp alice
    _ <- tryUnlock alice pass
    old <- liveStore alice
    resetIdentityKey alice
    fp1 <- maybe (pure Nothing) fingerprintOf =<< readIORef (cfgIdentity (asConfig alice))
    before <- BS.readFile (identityStorePath old)
    stale <- blockSomeone old
    after <- BS.readFile (identityStorePath old)
    saved <- blockSomeone =<< liveStore alice
    real <- restarted pass
    assertEq "reset after unlock: restart reads the new identity; the old handle cannot write"
        (True, Left "StoreReleased", True, Right (), Just (fp1, 0, 1))
        (fp0 /= fp1, stale, before == after, saved, real)
        `finally` (stopListener alice >> closeAll alice)

-- | The start (creation, then a second start that unlocks) followed by a
-- save keeps the passphrase.
testStartThenSave :: IO Bool
testStartThenSave = withLockStore "start" $ \alice _ pass -> do
    tmp <- getProjectTmpDir
    let pwFile = tmp </> "lock-workflow" </> "start.pass"
        strong = pass ++ " orbit lantern mango quarry"
    path <- maybe (error "lock test: no store path") pure =<< identityStorePathFromOptions
    removeFile path
    writeFile pwFile (strong ++ "\n")
    setFileMode pwFile 0o600
    opts <- currentOptions
    setOptions opts { optPassphraseFile = Just pwFile }
    created <- initializePersistentIdentityWith (asConfig alice) Nothing
    saved1 <- blockSomeone =<< liveStore alice
    _ <- initializePersistentIdentityWith (asConfig alice) Nothing
    saved2 <- blockSomeone =<< liveStore alice
    fp <- fingerprintOf created
    real <- restarted strong
    zero <- restarted (zeros strong)
    assertEq "start: create, save, unlock, save, restart"
        (Right (), Right (), Just (fp, 0, 2), Nothing) (saved1, saved2, real, zero)

-- | The lock zeroes the identity keys only after the store is released: a
-- writer that holds the store would otherwise save zeroed keys.
testReleaseBeforeIdentityWipe :: IO Bool
testReleaseBeforeIdentityWipe = withLockStore "order" $ \alice aliceIk _ -> do
    store <- liveStore alice
    held <- newEmptyMVar
    let_go <- newEmptyMVar
    done <- newEmptyMVar
    _ <- forkIO (identityStoreWithContacts store (\_ -> putMVar held () >> takeMVar let_go))
    takeMVar held
    _ <- forkIO (releaseSecrets (asConfig alice) >>= putMVar done)
    threadDelay 500000
    secret <- toByteString (ikX25519Secret aliceIk)
    putMVar let_go ()
    _ <- takeMVar done
    after <- toByteString (ikX25519Secret aliceIk)
    assertEq "identity keys intact while a writer holds the store, zeroed after"
        (False, True) (BS.all (== 0) secret, BS.all (== 0) after)

-- | After the lock the DHT transport dials nothing, also for work that
-- still holds it (the arrival checks and relayed records run in their own
-- threads).
testLockStopsDialing :: IO Bool
testLockStopsDialing = withLockStore "dialing" $ \alice _ _ -> do
    let cfg = asConfig alice
    peer <- genNodeIdentity
    nid <- deriveNodeId (niPublic peer)
    let node = DHTNode nid (niPublic peer) "127.0.0.1:19483" 0 Nothing
    dials <- newIORef (0 :: Int)
    listener <- TCP.listenOn 19483
    acceptor <- forkIO . forever $ do
        t <- TCP.accept listener
        atomicModifyIORef' dials (\n -> (n + 1, ()))
        TCP.close t
    writeIORef (cfgDHTPort cfg) 19484
    writeIORef (cfgDHTBootstrapNodes cfg) [bootstrapNodeSpec node]
    (do
        started <- startDHTParticipation alice
        dialled <- waitUntil 5000 ((> 0) <$> readIORef dials)
        mService <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
        lockApp alice
        threadDelay 500000
        atLock <- readIORef dials
        answer <- case mService of
            Just dsv -> dhtSendRPC (dsvTransport dsv) node (Ping nid)
            Nothing -> pure Nothing
        threadDelay 500000
        later <- readIORef dials
        and <$> sequence
            [ assertEq "the DHT ran and dialled" (Right (), True) (started, dialled)
            , assertEq "lock: a request on the stopped transport dials nothing"
                (Nothing, atLock) (answer, later)
            ])
      `finally` (killThread acceptor >> TCP.closeListener listener >> closeAll alice)

-- | A state with an identity store the lock can unlock against: the store
-- file is created with a known passphrase and installed as at the start,
-- and the identity store option names it (the lock and the unlock read the
-- path from the options).  The options are restored afterwards.
withLockStore :: String -> (AppState -> IdentityKey -> String -> IO Bool) -> IO Bool
withLockStore name test = do
    st <- mkTestState
    ik <- genIdentity
    tmp <- getProjectTmpDir
    let dir = tmp </> "lock-workflow"
        path = dir </> (name ++ ".store")
        pass = "lock workflow passphrase " ++ name
    createDirectoryIfMissing True dir
    exists <- doesFileExist path
    when exists (removeFile path)
    pw <- fromByteString (strToBS pass)
    e <- createIdentityStore path pw ik
    saved <- currentOptions
    case e of
        Left _ -> putStrLn "  FAIL: lock test setup: the store was not created" >> pure False
        Right store -> do
            _ <- installUnlockedStore (asConfig st) store
            setOptions saved { optIdentityStore = Just path, optPassphraseFile = Nothing }
            r <- try (test st ik pass) :: IO (Either SomeException Bool)
            setOptions saved
            case r of
                Left ex -> do
                    putStrLn ("  FAIL: exception: " ++ show ex)
                    pure False
                Right ok -> pure ok

status :: AppState -> IO String
status st = readIORef (asStatusMsg st)

running :: AppState -> IO Bool
running st = maybe False (const True) <$> readIORef (cfgListenerThread (asConfig st))

live :: AppState -> IO Int
live st = length . filter (maybe False (const True) . siTransport) . Map.elems
    <$> readIORef (cfgSessions (asConfig st))

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitUntil (ms - 50) cond

stopListener :: AppState -> IO ()
stopListener st = do
    let cfg = asConfig st
    stopMDNSRuntime cfg
    mTid <- readIORef (cfgListenerThread cfg)
    maybe (pure ()) killThread mTid
    writeIORef (cfgListenerThread cfg) Nothing
    threadDelay 100000

closeAll :: AppState -> IO ()
closeAll st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> maybe (pure ())
            (\t -> anyClose t `catch` (\(_ :: SomeException) -> pure ())) (siTransport si))
        (Map.elems sessions)

-- | Whether a TCP connection to @port@ is refused.
refusedBy :: Int -> IO Bool
refusedBy port = do
    r <- try (TCP.connect "127.0.0.1" port) :: IO (Either SomeException TCP.TCPTransport)
    case r of
        Left _ -> pure True
        Right t -> do
            _ <- try (TCP.close t) :: IO (Either SomeException ())
            pure False

-- | A ratchet session of a peer, as the inbound handshake would hold it.
lateSession :: IO ChatSession
lateSession = do
    secret <- randomBytes 32
    dhSec <- randomBytes 32
    peerPub <- randomBytes 32
    mSession <- initChatSession secret dhSec peerPub
    case mSession of
        Just s -> pure s
        Nothing -> error "lateSession: initChatSession returned Nothing"


hexOf :: BS.ByteString -> String
hexOf = concatMap hex2 . BS.unpack
  where
    hex2 w = [digit (w `div` 16), digit (w `mod` 16)]
    digit n | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
            | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- | After the lock: the listener port refuses connections, the peer's
-- session has ended, the pending request, the dial, the relay worker and
-- the DHT flag are gone, the identity, the store handle, the contacts, the
-- session keys and the knock cache are released, the draft is cleared and
-- the generation moved once; a second lock changes nothing.
testLockClosesEverything :: IO Bool
testLockClosesEverything = withLockStore "closes" $ \alice aliceIk _pass -> do
    bob <- mkTestState
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    let cfg = asConfig alice
    writeIORef (cfgListenPort cfg) 19480
    writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19480]
    -- A relay parking worker and the DHT flag run at the lock.
    workerDone <- newIORef False
    worker <- forkIO (forever (threadDelay 1000000) `finally` writeIORef workerDone True)
    writeIORef (cfgRelayParked cfg) (Map.singleton (strToBS "worker", strToBS "worker") worker)
    writeIORef (cfgDHTEnabled cfg) True
    -- A pending request with a session of its own, and a draft on screen.
    sid <- addTestSessionWithHistory cfg "pending peer" ["a message body that must go"]
    si <- maybe (error "lock test setup: no session") pure =<< atomicModifyIORef' (cfgSessions cfg)
        (\m -> (Map.delete sid m, Map.lookup sid m))
    writeIORef (cfgRequests cfg)
        (Map.singleton 1 (PendingRequest (strToBS "x25519late") (strToBS "ed25519late")
            "127.0.0.1:1" 0 False False Nothing Nothing si))
    writeIORef (cfgNameNotice cfg) (Just "Somebody gave the name")
    writeIORef (asInputBuf alice) "draft text that must go"
    (do
        -- Bob knocks on Alice's endpoint as her contact (the dialer names the endpoint).
        bobContact <- addTestContactAt bob aliceIk [InvEndpoint "127.0.0.1" 19480]
        aliceContact <- addTestContact alice bobIk
        aliceListening <- startListenerIfNeeded alice aliceIk 19480 "test"
        _ <- startListenerIfNeeded bob bobIk 19481 "test"
        connectToPeer bob "127.0.0.1" (Just 19480)
        up <- waitUntil 10000 ((== 1) <$> live bob)
        g0 <- readIORef (cfgLockGeneration cfg)
        lockApp alice
        lockApp alice
        g1 <- readIORef (cfgLockGeneration cfg)
        aliceRunning <- running alice
        bobEnded <- waitUntil 5000 ((== 0) <$> live bob)
        refused <- refusedBy 19480
        nSessions <- Map.size <$> readIORef (cfgSessions cfg)
        nRequests <- Map.size <$> readIORef (cfgRequests cfg)
        parked <- Map.null <$> readIORef (cfgRelayParked cfg)
        workerGone <- waitUntil 2000 (readIORef workerDone)
        dht <- readIORef (cfgDHTEnabled cfg)
        noIdentity <- isNothing <$> readIORef (cfgIdentity cfg)
        noStore <- isNothing <$> readIORef (cfgIdentityStore cfg)
        contacts <- length . contactListToList <$> readIORef (cfgContacts cfg)
        knocks <- Map.null <$> readIORef (ksKeys (cfgKnock cfg))
        noRelayThread <- isNothing <$> readIORef (cfgRelayThread cfg)
        dial <- directDialAllowed cfg
        draft <- readIORef (asInputBuf alice)
        waitingNote <- readIORef (cfgNameNotice cfg)
        putStrLn "      (contacts, session up, listening; then port refuses, listener gone, peer session ended;"
        putStrLn "       sessions, requests, worker and DHT gone; identity, store, contacts and keys released; no dial;"
        putStrLn "       draft cleared; one generation for two locks)"
        and <$> sequence
            [ assertEq "lock: a waiting name note is gone" Nothing waitingNote
            , assertEq "lock: port refuses, listener gone, peer session ended"
                (True, True, True, True, True, True)
                (bobContact && aliceContact, up, aliceListening, not aliceRunning, refused, bobEnded)
            , assertEq "lock: sessions, requests, parked worker and DHT gone"
                (0, 0, True, True, False) (nSessions, nRequests, parked, workerGone, dht)
            , assertEq "lock: identity, store, knocks and relay thread released; no contact; no dial; draft cleared"
                (True, True, 0, True, True, False, "", 1)
                (noIdentity, noStore, contacts, knocks, noRelayThread, dial, draft, g1 - g0)
            ])
      `finally` (stopListener bob >> stopListener alice >> closeAll bob >> closeAll alice)

-- | A callback of the listener that ran before the lock registers nothing
-- after it, also after the unlock (the generation moved), and its status
-- is not shown.
testLateCallbackRefused :: IO Bool
testLateCallbackRefused = withLockStore "late" $ \alice aliceIk pass -> do
    let cfg = asConfig alice
    writeIORef (cfgListenPort cfg) 19482
    writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19482]
    listening <- startListenerIfNeeded alice aliceIk 19482 "test"
    cbs <- tuiCallbacks alice
    g <- networkEpoch cfg
    -- A transport the old listener thread would have registered.
    l <- TCP.listenOn 19483
    t <- TCP.connect "127.0.0.1" 19483
    peer <- TCP.accept l
    session <- lateSession
    lockApp alice
    r1 <- try (lcAddRequest cbs cfg (AnyTransport t) session "late peer"
            (\si -> PendingRequest BS.empty BS.empty "late" 0 False False Nothing Nothing si))
            :: IO (Either SomeException SessionId)
    n1 <- Map.size <$> readIORef (cfgRequests cfg)
    -- The unlock restarts the listener under the new generation; the old
    -- callbacks stay refused.
    stillLocked <- tryUnlock alice pass
    lcOnStatus cbs "late status that must not show"
    lcOnNewSession cbs 1
    current <- epochCurrent cfg g
    nSessions <- Map.size <$> readIORef (cfgSessions cfg)
    nRequests <- Map.size <$> readIORef (cfgRequests cfg)
    s <- status alice
    again <- running alice
    let stale = case r1 of
            Left e -> isStaleWork e
            Right _ -> False
    putStrLn "      (refused with StaleWork, nothing registered, no status, before and after the unlock;"
    putStrLn "       the listener is back)"
    assertEq "late callback"
        (True, 0, True, False, True, 0, 0, True, True)
        (stale, n1, not stillLocked, current, not ("late status" `isInfixOf` s), nSessions, nRequests, listening, again)
        `finally` (do
            TCP.closeListener l
            _ <- try (TCP.close peer) :: IO (Either SomeException ())
            stopListener alice
            closeAll alice)

-- | A wrong passphrase keeps the user locked (identity and store still
-- released); the right one restores the same identity and the contacts and
-- restarts the listener that was open, with DHT and LAN off as stored.
testWrongThenRightPassphrase :: IO Bool
testWrongThenRightPassphrase = withLockStore "unlock" $ \alice aliceIk pass -> do
    let cfg = asConfig alice
    fp0 <- identityFingerprint (ikEd25519Public aliceIk) (ikX25519Public aliceIk)
    bobIk <- genIdentity
    contact <- addTestContact alice bobIk
    nContacts0 <- length . contactListToList <$> readIORef (cfgContacts cfg)
    writeIORef (cfgListenPort cfg) 19484
    writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19484]
    open0 <- syncListener alice "test"
    lockApp alice
    still1 <- tryUnlock alice "not the passphrase"
    locked1 <- readIORef (cfgLocked cfg)
    noIdentity1 <- isNothing <$> readIORef (cfgIdentity cfg)
    s1 <- status alice
    still2 <- tryUnlock alice pass
    locked2 <- readIORef (cfgLocked cfg)
    mIk2 <- readIORef (cfgIdentity cfg)
    fp2 <- case mIk2 of
        Just ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
        Nothing -> pure Nothing
    nContacts2 <- length . contactListToList <$> readIORef (cfgContacts cfg)
    let sameIdentity = fp0 == fp2
    open2 <- running alice
    dht <- readIORef (cfgDHTEnabled cfg)
    lan <- readIORef (cfgMDNSEnabled cfg)
    s2 <- status alice
    putStrLn "      (wrong passphrase: still locked; right one: same identity, contacts, listener back,"
    putStrLn "       DHT and LAN off)"
    assertEq "unlock"
        (True, True, True, True, False, False, True, True, 1, True, False, False, True, True)
        (still1, locked1, noIdentity1, "still locked" `isInfixOf` s1, still2, locked2, contact
        , sameIdentity, nContacts2
        , open0 && open2, dht, lan, nContacts0 == 1, "Unlocked" `isPrefixOf` s2)
        `finally` stopListener alice

-- | Go offline stays the weaker action: offline before the lock, still
-- offline after the unlock, with nothing started although the stored LAN
-- switch is on.
testOfflineStaysOffline :: IO Bool
testOfflineStaysOffline = withLockStore "offline" $ \alice _ pass -> do
    let cfg = asConfig alice
    writeIORef (cfgListenPort cfg) 19485
    writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19485]
    kept <- storeSwitch cfg lanKey True
    writeIORef (cfgOffline cfg) True
    lockApp alice
    still <- tryUnlock alice pass
    offline <- readIORef (cfgOffline cfg)
    open <- running alice
    lan <- readIORef (cfgMDNSEnabled cfg)
    mdns <- readIORef (cfgMDNSThread cfg)
    wantLAN <- readIORef (cfgWantLAN cfg)
    s <- status alice
    putStrLn "      (offline before the lock: still offline after the unlock, no listener, LAN stored"
    putStrLn "       on but not running)"
    assertEq "offline stays offline"
        (True, False, True, False, False, Nothing, True, True)
        (either (const False) (const True) kept, still, offline, open, lan, mdns, wantLAN
        , "still offline" `isInfixOf` s)
        `finally` stopListener alice

-- | Quit runs the lock's teardown: the listener is closed (the port
-- refuses), the identity and the store handle are released, not running.
testQuitRunsTeardown :: IO Bool
testQuitRunsTeardown = withLockStore "quit" $ \alice aliceIk _pass -> do
    let cfg = asConfig alice
    writeIORef (cfgListenPort cfg) 19486
    writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19486]
    listening <- startListenerIfNeeded alice aliceIk 19486 "test"
    quitApp alice
    stillRunning <- readIORef (asRunning alice)
    mListener <- readIORef (cfgListenerThread cfg)
    mIk <- readIORef (cfgIdentity cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    refused <- refusedBy 19486
    assertEq "quit: listening before; then not running, listener closed (port refuses), identity and store released"
        (True, False, True, True, True, True)
        (listening, stillRunning, isNothing mListener, isNothing mIk, isNothing mStore, refused)
        `finally` closeAll alice

-- | The runtime log of a lock and an unlock (wrong then right passphrase)
-- names the events and holds neither the passphrase, nor a key, nor a
-- message body.
testRuntimeLogHasNoSecrets :: IO Bool
testRuntimeLogHasNoSecrets = withLockStore "log" $ \alice aliceIk pass -> do
    let cfg = asConfig alice
    tmp <- getProjectTmpDir
    let path = tmp </> "lock-workflow" </> "runtime.log"
    exists <- doesFileExist path
    when exists (removeFile path)
    writeIORef (cfgEphemeral cfg) False
    writeIORef (cfgDebugLogging cfg) True
    writeIORef (cfgDebugLogPath cfg) path
    opts <- currentOptions
    setOptions opts { optDebugLog = Just True }
    _ <- addTestSessionWithHistory cfg "peer" ["the secret message body 7f3a"]
    let pubHex = hexOf (ikEd25519Public aliceIk)
    lockApp alice
    _ <- tryUnlock alice "wrong passphrase guess"
    _ <- tryUnlock alice pass
    content <- readFile path
    let has x = x `isInfixOf` content
    assertEq "runtime log: lock, shutdown and unlock lines; no passphrase, no key, no message body"
        (True, True, True, False, False, False, False)
        (has " lock ", has "network.shutdown", has "identity.unlock", has pass
        , has "wrong passphrase guess", has pubHex, has "secret message body")

-- | While locked, the dispatcher refuses every command but Quit and Lock:
-- no dialog opens, nothing dials, Go offline is refused, the status says
-- locked.
testCommandsRefusedWhileLocked :: IO Bool
testCommandsRefusedWhileLocked = withLockStore "commands" $ \alice _ _ -> do
    let cfg = asConfig alice
    lockApp alice
    runRuntimeCommand alice CmdOpenPrivacy
    dlg1 <- readIORef (asDialogMode alice)
    runRuntimeCommand alice CmdToggleOffline
    offline <- readIORef (cfgOffline cfg)
    runRuntimeCommand alice (CmdConnectPeer "127.0.0.1" Nothing)
    n <- Map.size <$> readIORef (cfgSessions cfg)
    runRuntimeCommand alice CmdOpenKeys
    dlg2 <- readIORef (asDialogMode alice)
    runRuntimeCommand alice CmdLock
    s <- status alice
    assertEq "locked: no dialog, no dial, Go offline refused, Lock again refused, status locked"
        (Nothing, False, 0, Nothing, lockedRefused) (dlg1, offline, n, dlg2, s)

-- | Lock screen is reachable: F3 > Lock screen, Ctrl+L, the Privacy
-- panel's x, each covering without a lock.  The locked screen's keys (after
-- the full lock): a key does nothing, Enter opens the passphrase field, a
-- wrong passphrase keeps it open, Esc closes it and clears it, q does
-- nothing, Ctrl+Q quits.  The status bar's words.
testLockReachable :: IO Bool
testLockReachable = withLockStore "reachable" $ \alice _ pass -> do
    let cfg = asConfig alice
        -- The entry's position in the Identity menu as this profile offers
        -- it (the strict profile lists no export or import).
        lockItem = case [i | (i, (_, cmd)) <- zip [0 ..] (menuTabEntries MenuIdentity), cmd == CmdLock] of
            (i : _) -> i
            [] -> 0   -- no entry offered: the assertion below fails
        menu = commandForMenuItem MenuIdentity lockItem
        screenLines = lockScreenLines False
        tag = statusBarConnTag True False True (privacyTag Dusk False False False False) 0 0
        -- Cover, look, and lift the cover again.
        covered = do
            shown <- screenCovered alice
            locked <- readIORef (cfgLocked cfg)
            handleEvent alice KeyEnter
            mapM_ (handleEvent alice . KeyChar) pass
            handleEvent alice KeyEnter
            open <- not <$> screenCovered alice
            pure (shown && not locked && open)
    writeIORef (asDialogMode alice) (Just DlgPrivacy)
    handlePrivacyDlg alice (KeyChar 'x')
    byPanel <- covered
    handleNormal alice KeyCtrlL
    byKey <- covered
    lockApp alice
    handleLockedInput alice (KeyChar 'a')
    closed <- fieldOpen alice
    handleLockedInput alice KeyEnter
    opened <- fieldOpen alice
    handleLockedInput alice (KeyChar 'p')
    buf1 <- coverTyped alice
    handleLockedInput alice KeyEnter
    kept <- fieldOpen alice
    buf2 <- coverTyped alice
    locked3 <- readIORef (cfgLocked cfg)
    s1 <- status alice
    box <- unwords . Screens.screenLines (24, 80) <$> Screens.shot alice (24, 80)
    said <- assertEq "the refusal is said inside the box too" True
        ("Wrong passphrase: still locked." `isInfixOf` box)
    handleLockedInput alice KeyEscape
    shut <- fieldOpen alice
    buf3 <- coverTyped alice
    handleLockedInput alice (KeyChar 'q')
    afterQ <- readIORef (asRunning alice)
    handleLockedInput alice KeyCtrlQ
    runningFlag <- readIORef (asRunning alice)
    putStrLn "      (menu entry, Privacy x, Ctrl+L; locked screen keys: nothing, prompt, dots, wrong keeps"
    putStrLn "       it, Esc clears; q nothing, Ctrl+Q quits; the status wording)"
    ok1 <- assertEq "Lock screen reachable: menu entry, Privacy x, Ctrl+L cover; locked keys, field, wrong keeps it"
        (Just CmdLock, True, True, False, True, "p", True, "")
        (menu, byPanel, byKey, closed, opened, buf1, kept, buf2)
    ok2 <- assertEq "still locked, Esc clears, q does nothing, Ctrl+Q quits; screen lines; status bar words"
        (True, True, False, "", True, False, True, False, True, False)
        (locked3, "still locked" `isInfixOf` s1, shut, buf3, afterQ, runningFlag
        , "[ Unlock ]  [ Delete ]  [ Quit ]" `elem` screenLines, "[X]" `elem` screenLines
        , "IDENTITY STORED ON THIS DEVICE" `isInfixOf` tag, "EPHEMERAL" `isInfixOf` tag)
    pure (said && ok1 && ok2)
        `finally` closeAll alice
  where
    fieldOpen st = maybe False cvPrompt <$> coverNow st

-- | Without a usable store the identity is never lost: a development
-- build without a store path refuses to lock (nothing changes); in the
-- strict profile the store path is always set, and a missing file keeps
-- the unlock refused without creating one (the start would refuse too).
testLockWithoutUsableStore :: IO Bool
testLockWithoutUsableStore = do
    saved <- currentOptions
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    setOptions saved { optIdentityStore = Nothing, optPassphraseFile = Nothing }
    if mvpStrictProfile
        then do
            mPath <- identityStorePathFromOptions
            exists <- maybe (pure False) doesFileExist mPath
            if exists
                then do
                    setOptions saved
                    putStrLn "  FAIL: the default store exists; the strict case needs it absent"
                    pure False
                else do
                    lockApp st
                    still <- tryUnlock st "anything"
                    created <- maybe (pure False) doesFileExist mPath
                    mIk <- readIORef (cfgIdentity (asConfig st))
                    setOptions saved
                    assertEq "strict, no store file: locked, unlock refused, no store created, no identity"
                        (True, False, True) (still, created, isNothing mIk)
        else do
            lockApp st
            locked <- readIORef (cfgLocked (asConfig st))
            mIk <- readIORef (cfgIdentity (asConfig st))
            s <- status st
            setOptions saved
            assertEq "no store path: Lock refused, identity kept, status says why"
                (False, True, lockNoStore) (locked, maybe False (const True) mIk, s)
