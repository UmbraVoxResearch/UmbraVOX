-- SPDX-License-Identifier: Apache-2.0
-- | A chat that stays: the decisions, and two apps over loopback.
module Test.App.KeepSession (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, readMVar, tryPutMVar, tryReadMVar)
import Control.Exception (finally)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)

import Test.TUI.Sim.Util (addTestContactAt, mkTestState)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Util (assertEq, getProjectTmpDir, withLoopback)
import qualified UmbraVox.App.KeepSession as K
import UmbraVox.App.KeepTable (KeepTable(..), Plan(..), SessionKeep(..))
import UmbraVox.App.Shutdown (closeTaken, releaseSecrets, takeSessions)
import UmbraVox.Chat.Contacts (emptyContacts)
import UmbraVox.Chat.Session (ChatSession(..), initChatSession)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetState(..))
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store (BlockedKey(..), identityStoreBlock)
import UmbraVox.Network.Listener (closeListener)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..), anyShutdown)
import UmbraVox.Protocol.ControlPayload
import UmbraVox.Storage.Anthony (AnthonyDB, closeDB, loadMessages, openDB, saveMessage)
import UmbraVox.TUI.Actions.Session (addSessionFor)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.KeepChats (startChatKeeping)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, startListenerIfNeeded)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "App.KeepSession"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testPayloads, testCourse, testTimes, testStaying
        , testCutAndQuiet, testAnswered, testBothDial, testSilentPeer, testNotReconnected
        , testRemovedOrBlocked, testQuitAndLock, testSilentRedial, testLostAgain, testRemovedMidDial ]
    pure (and results)

testPayloads :: IO Bool
testPayloads = assertEq "keepalive payloads are controls, and exact"
    (True, True, True, False, False)
    ( isControlPayload keepAlivePingPayload, isKeepAlivePing keepAlivePingPayload
    , isKeepAlivePong keepAlivePongPayload, isKeepAlivePing keepAlivePongPayload
    , isKeepAlivePing (keepAlivePingPayload <> BS.singleton 0) )

testCourse :: IO Bool
testCourse = do
    let ok = K.Facts False False True False False
    assertEq "dial, pause offline, stop when locked, not accepted, blocked or another key"
        [K.Dial, K.Pause, K.Stop, K.Stop, K.Stop, K.Stop]
        (map K.course
            [ ok, ok { K.fOffline = True }, ok { K.fLocked = True }, ok { K.fAccepted = False }
            , ok { K.fBlocked = True }, ok { K.fWarned = True } ])

testTimes :: IO Bool
testTimes = do
    let t = K.defaultKeepTimes
        one = BS.singleton 1
        two = BS.singleton 2
        k = SessionKeep True 0 0 Nothing 0
    a <- assertEq "the smaller dials at once, the larger after 20 s" (0, 20000000)
        (K.firstDelayUs t one two, K.firstDelayUs t two one)
    b <- assertEq "2 s doubling to 60 s, spread" ([1000000, 2000000, 30000000], [3000000, 90000000])
        ( map (\n -> K.retryDelayUs t n 0) [0, 1, 9], map (\n -> K.retryDelayUs t n 255) [0, 9] )
    c <- assertEq "keepalive after 60 to 90 s" (60000000, 90000000) (K.quietUs t 0, K.quietUs t 255)
    d <- assertEq "quiet, then asked, then lost" [K.Idle, K.Ping, K.Idle, K.Lost]
        [ K.keepStep t 59999999 k, K.keepStep t 60000000 k
        , K.keepStep t 100000000 k { skPinged = Just 60000000 }
        , K.keepStep t 105000000 k { skPinged = Just 60000000 } ]
    pure (a && b && c && d)

testStaying :: IO Bool
testStaying = assertEq "the smaller's call stays; of one caller the newer; both sides agree"
    [Just 1, Just 2, Just 2, Just 4, Nothing]
    [ K.staying True [(1, True), (2, False)]    -- we are smaller: ours
    , K.staying False [(1, True), (2, False)]   -- they are smaller: theirs
    , K.staying True [(1, True), (2, True)]
    , K.staying True [(3, False), (4, False)]
    , K.staying True [] ]

------------------------------------------------------------------------
-- Two apps
------------------------------------------------------------------------

short :: K.KeepTimes
short = K.KeepTimes
    { K.ktQuiet = 200000, K.ktAnswer = 2000000, K.ktCallWait = 3000000, K.ktRetry = 100000
    , K.ktRetryMax = 500000, K.ktWaiting = 60000000, K.ktTick = 20000 }

data App = App { apState :: AppState, apPeer :: Fingerprint, apPeerKey :: IO IdentityKey }

-- | Wait for the event, at most 30 s.
await :: IO Bool -> IO Bool
await cond = go (1500 :: Int)
  where
    go n = cond >>= \ok -> if ok || n <= 0 then pure ok else threadDelay 20000 >> go (n - 1)

fingerprint :: IdentityKey -> IO Fingerprint
fingerprint ik = identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    >>= maybe (fail "fingerprint") pure

newApp :: IdentityKey -> IdentityKey -> [InvEndpoint] -> IO App
newApp own peer endpoints = do
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) (Just own)
    added <- addTestContactAt st peer endpoints
    if added then (\fp -> App st fp (pure peer)) <$> fingerprint peer else fail "contact"

-- | Alice and Bob, listening and keeping, not yet connected.
withPair :: Int -> (App -> App -> IO Bool) -> IO Bool
withPair port act = do
    alice <- genIdentity
    bob <- genIdentity
    a <- newApp alice bob [InvEndpoint "127.0.0.1" (fromIntegral port + 1)]
    b <- newApp bob alice [InvEndpoint "127.0.0.1" (fromIntegral port)]
    up <- (&&) <$> startListenerIfNeeded (apState a) alice port "test"
               <*> startListenerIfNeeded (apState b) bob (port + 1) "test"
    keepers <- mapM (startChatKeeping short . apState) [a, b]
    let stop (app, tid) = do
            let cfg = asConfig (apState app)
            K.stopKeeper cfg tid
            closeListener cfg
            takeSessions cfg (\_ _ -> True) >>= closeTaken "end of test"
    (if up then act a b else assertEq "listeners" True False)
        `finally` mapM_ stop (zip [a, b] keepers)

rows :: App -> IO [(SessionId, SessionInfo)]
rows = fmap Map.toList . readIORef . cfgSessions . asConfig . apState

-- | The only row, when it is online.
onlyLive :: App -> IO (Maybe (SessionId, SessionInfo))
onlyLive app = rows app >>= \case
    [(sid, si)] -> do
        status <- readIORef (siStatus si)
        pure (if status == Online then Just (sid, si) else Nothing)
    _ -> pure Nothing

lineTexts :: SessionInfo -> IO [String]
lineTexts si = map heText <$> readIORef (siHistory si)

connected :: App -> App -> IO Bool
connected a b = await ((&&) <$> one a <*> one b)
  where
    one = fmap (maybe False (const True)) . onlyLive

cut :: SessionInfo -> IO ()
cut = mapM_ anyShutdown . siTransport

plans :: App -> IO Int
plans = fmap (Map.size . kbPlans) . readIORef . cfgKeep . asConfig . apState

heardAt :: App -> SessionId -> IO (Maybe Word)
heardAt app sid = do
    kept <- table app
    pure (fromIntegral . skHeard <$> Map.lookup sid (kbSessions kept))

-- | A quiet chat stays through keepalives; a cut one comes back once on each
-- side, in the same conversation.
testCutAndQuiet :: IO Bool
testCutAndQuiet = withPair 19570 $ \a b -> do
    connectToContact (apState a) (apPeer a)
    up <- connected a b
    Just (first, si) <- onlyLive a
    db <- freshDb "keep-history"
    writeIORef (cfgAnthonyDB (asConfig (apState a))) (Just db)
    saveMessage db first "You" "saved before the cut" 1
    shown <- fmap fst <$> syncComposer (apState a)
    let answered = do
            before <- heardAt a first
            await ((/= before) <$> heardAt a first)
    quiet <- and <$> sequence [answered, answered, answered]
    same <- fmap fst <$> onlyLive a
    addHistory (siHistory si) [noteEntry "marker"]
    cut si
    back <- await $ do
        now <- onlyLive a
        other <- onlyLive b
        pure (maybe False ((/= first) . fst) now && maybe False (const True) other)
    said <- onlyLive a >>= maybe (pure []) (lineTexts . snd)
    followed <- fmap fst <$> syncComposer (apState a)
    moved <- fmap fst <$> onlyLive a
    underOld <- map (\(_, text, _) -> text) <$> loadMessages db first 10
    underNew <- maybe (pure []) (\sid -> loadMessages db sid 10) moved
    recent <- Map.size . kbRecent <$> readIORef (cfgKeep (asConfig (apState a)))
    closeDB db
    r4 <- assertEq "the selection follows the new row" (Just first, moved) (shown, followed)
    r5 <- assertEq "saved history stays under the old number" (["saved before the cut"], 0)
        (underOld, length underNew)
    r6 <- assertEq "the return is remembered for the back-off" 1 recent
    r1 <- assertEq "connected; keepalives are answered; the session stays" (True, True, Just first)
        (up, quiet, same)
    r2 <- assertEq "one session again on both sides" True back
    r3 <- assertEq "the history goes on, with no state line left" (True, False)
        ("marker" `elem` said, any ("[Reconnecting" `isPrefixOf`) said)
    r7 <- assertEq "the keys of the ended row are zeroed" (Just True) =<< rootKeyZeroed si
    pure (r1 && r2 && r3 && r4 && r5 && r6 && r7)

rootKeyZeroed :: SessionInfo -> IO (Maybe Bool)
rootKeyZeroed si = case siCrypto si of
    RatchetCrypto ref -> do
        root <- toByteString . rsRootKey . csRatchet =<< readIORef ref
        pure (Just (BS.all (== 0) root))
    BridgeCrypto _ -> pure Nothing

-- | A side that sends no keepalive of its own still answers them.
testAnswered :: IO Bool
testAnswered = withPair 19574 $ \a b -> do
    atomicModifyIORef' (cfgKeep (asConfig (apState b))) (\t -> (t { kbRunning = False }, ()))
    connectToContact (apState a) (apPeer a)
    up <- connected a b
    Just (first, _) <- onlyLive a
    heard <- and <$> mapM (const (advances a first)) [1 .. 8 :: Int]
    same <- fmap fst <$> onlyLive a
    assertEq "keepalives are answered by a side that sends none" (True, True, Just first) (up, heard, same)
  where
    advances app sid = heardAt app sid >>= \before ->
        await ((\now -> isJust now && now /= before) <$> heardAt app sid)

testBothDial :: IO Bool
testBothDial = withPair 19572 $ \a b -> do
    mapM_ (\x -> void (forkIO (connectToContact (apState x) (apPeer x)))) [a, b]
    both <- connected a b
    -- A keepalive answered on the one row of each: it is one connection.
    -- 'connected' can hold for a moment before the second dial arrives and
    -- one of the two rows goes, so the row is looked up again every time.
    works <- mapM keptAlive [a, b]
    stays <- connected a b
    assertEq "both dialled: one session on both sides, and it works" (True, [True, True], True)
        (both, works, stays)
  where
    keptAlive app = newIORef Nothing >>= \lastSeen -> await $ do
        now <- onlyLive app >>= maybe (pure Nothing) (\(sid, _) -> fmap ((,) sid) <$> heardAt app sid)
        before <- readIORef lastSeen
        writeIORef lastSeen now
        pure (isJust now && fmap fst now == fmap fst before && now /= before)

-- | Takes everything and answers nothing; a read ends at the shutdown.
newtype Silent = Silent (MVar ())

instance TransportHandle Silent where
    thSend _ _ = pure ()
    thRecv (Silent over) _ = readMVar over >> pure BS.empty
    thClose _ = pure ()
    thShutdown (Silent over) = void (tryPutMVar over ())
    thInfo _ = "silent"

-- | A session that will never answer, and what ends it from the far side.
silentSession :: AppConfig -> BS.ByteString -> IO (SessionId, IO ())
silentSession cfg fp = do
    over <- newEmptyMVar
    secret <- randomBytes 32
    dh <- randomBytes 32
    peer <- randomBytes 32
    Just session <- initChatSession secret BS.empty dh peer
    sid <- addSessionFor cfg (AnyTransport (Silent over)) session "silent" (Just fp)
    pure (sid, void (tryPutMVar over ()))

-- | Such a session with Bob, in an app that keeps.
withSilent :: K.KeepTimes -> (App -> SessionInfo -> IO () -> IO Bool) -> IO Bool
withSilent = withSilentAt []

withSilentAt :: [InvEndpoint] -> K.KeepTimes -> (App -> SessionInfo -> IO () -> IO Bool) -> IO Bool
withSilentAt endpoints times act = do
    alice <- genIdentity
    bob <- genIdentity
    a <- newApp alice bob endpoints
    let cfg = asConfig (apState a)
        Fingerprint fpb = apPeer a
    tid <- startChatKeeping times (apState a)
    started <- await (kbRunning <$> table a)
    (sid, end) <- silentSession cfg fpb
    Just si <- Map.lookup sid <$> readIORef (cfgSessions cfg)
    let done = K.stopKeeper cfg tid >> takeSessions cfg (\_ _ -> True) >>= closeTaken "end of test"
    (if started then act a si end else pure False) `finally` done

testSilentPeer :: IO Bool
testSilentPeer = withSilent short { K.ktAnswer = 300000, K.ktWaiting = 600000 } $ \a si _ -> do
    noticed <- await ((== Offline) <$> readIORef (siStatus si))
    waiting <- await (any ("[Waiting for " `isPrefixOf`) <$> lineTexts si)
    said <- lineTexts si
    n <- plans a
    -- Another key answers for the contact: no further try.
    writeIORef (cfgIdentityWarnings (asConfig (apState a))) [IdentityWarning [apPeer a] "there" Nothing]
    stopped <- await ((== 0) <$> plans a)
    after <- lineTexts si
    r1 <- assertEq "a silent peer is noticed; the line turns to waiting; one plan" (True, True, 1)
        (noticed, waiting, n)
    r2 <- assertEq "one state line per loss" 1
        (length (filter (\l -> "[Waiting" `isPrefixOf` l || "[Reconnecting" `isPrefixOf` l) said))
    r3 <- assertEq "a changed key stops it" (True, True) (stopped, "[Peer disconnected]" `elem` after)
    pure (r1 && r2 && r3)

-- | The user's own end and a lock leave no plan.
testNotReconnected :: IO Bool
testNotReconnected = do
    closed <- withSilent short { K.ktAnswer = 60000000 } $ \a si _ -> do
        takeSessions (asConfig (apState a)) (\_ _ -> True) >>= closeTaken "closed by the user"
        ended <- await (elem "[Connection lost]" <$> lineTexts si)
        n <- plans a
        assertEq "the user's own end is not reconnected" (True, 0) (ended, n)
    locked <- withSilent short { K.ktAnswer = 60000000 } $ \a si end -> do
        writeIORef (cfgLocked (asConfig (apState a))) True
        end
        ended <- await (elem "[Peer disconnected]" <$> lineTexts si)
        n <- plans a
        assertEq "nothing is dialled while locked" (True, 0) (ended, n)
    offline <- withSilent short { K.ktAnswer = 60000000 } $ \a si _ -> do
        let cfg = asConfig (apState a)
        writeIORef (cfgOffline cfg) True
        taken <- takeSessions cfg (\_ _ -> True)
        K.keepOffline cfg (map fst taken)
        closeTaken "Session closed: offline" taken
        waits <- await (elem "[You are offline]" <$> lineTexts si)
        said <- lineTexts si
        n <- plans a
        writeIORef (cfgOffline cfg) False
        back <- await (any (\l -> "[Reconnecting" `isPrefixOf` l || "[Waiting" `isPrefixOf` l) <$> lineTexts si)
        assertEq "a chat ended by going offline waits, and comes back online" (True, 1, False, True)
            (waits, n, any ("lost" `isInfixOf`) said, back)
    pure (closed && locked && offline)

freshDb :: String -> IO AnthonyDB
freshDb name = do
    dir <- (</> "keep-session") <$> getProjectTmpDir
    createDirectoryIfMissing True dir
    tag <- randomBytes 8
    openDB (dir </> (name ++ concatMap show (BS.unpack tag) ++ ".db"))

table :: App -> IO KeepTable
table = readIORef . cfgKeep . asConfig . apState

tries :: App -> IO Int
tries app = sum . map plTries . Map.elems . kbPlans <$> table app

-- | The session ends by itself; no plan and the usual line follow.
endsForGood :: App -> SessionInfo -> IO () -> IO (Bool, Int)
endsForGood a si end = do
    end
    ended <- await (elem "[Peer disconnected]" . map (dropWhile (== ' ')) <$> lineTexts si)
    (,) ended <$> plans a

testRemovedOrBlocked :: IO Bool
testRemovedOrBlocked = do
    removed <- withSilent short { K.ktAnswer = 60000000 } $ \a si end -> do
        writeIORef (cfgContacts (asConfig (apState a))) emptyContacts
        got <- endsForGood a si end
        assertEq "a removed contact is not dialled again" (True, 0) got
    blocked <- withSilent short { K.ktAnswer = 60000000 } $ \a si end -> do
        peer <- apPeerKey a
        Just store <- readIORef (cfgIdentityStore (asConfig (apState a)))
        r <- identityStoreBlock store (BlockedKey (ikEd25519Public peer) (ikX25519Public peer))
        got <- endsForGood a si end
        assertEq "a blocked contact is not dialled again" (True, (True, 0)) (either (const False) (const True) r, got)
    pure (removed && blocked)

-- | With no further tick of the keeper: what Quit and a lock do by themselves.
testQuitAndLock :: IO Bool
testQuitAndLock = do
    let still = short { K.ktAnswer = 60000000, K.ktTick = 60000000 }
    quit <- withSilent still $ \a si end -> do
        K.endKeeping (asConfig (apState a))
        got <- endsForGood a si end
        assertEq "after Quit began nothing is brought back" (True, 0) got
    lock <- withSilent still $ \a _ end -> do
        end
        planned <- await ((== 1) <$> plans a)
        _ <- releaseSecrets (asConfig (apState a))
        left <- plans a
        running <- kbRunning <$> table a
        assertEq "a lock forgets whom it was bringing back" (True, 0, True) (planned, left, running)
    pure (quit && lock)

-- | Nobody listens at the contact's address.
testSilentRedial :: IO Bool
testSilentRedial = withSilentAt [InvEndpoint "127.0.0.1" 19579] short $ \a si end -> do
    let st = apState a
        cfg = asConfig st
    writeIORef (asStatusMsg st) "untouched"
    writeIORef (cfgUnreachable cfg) Nothing
    end
    planned <- await (elem K.reconnectingLine <$> lineTexts si)
    before <- lineTexts si
    tried <- await ((>= 4) <$> tries a)
    after <- lineTexts si
    said <- (,,) <$> readIORef (asStatusMsg st) <*> readIORef (cfgUnreachable cfg)
        <*> (null <$> readIORef (asDialogMode st))
    r1 <- assertEq "several failed tries" (True, True) (planned, tried)
    r2 <- assertEq "they add no line" before after
    r3 <- assertEq "and say nothing elsewhere" ("untouched", Nothing, True) said
    writeIORef (cfgOffline cfg) True
    paused <- await (elem "[You are offline]" <$> lineTexts si)
    idle <- await (not . any plBusy . Map.elems . kbPlans <$> table a)
    at <- tries a
    threadDelay 1500000  -- a window in which nothing may happen
    later <- tries a
    r4 <- assertEq "offline pauses" (True, True, at) (paused, idle, later)
    pure (r1 && r2 && r3 && r4)

-- | A chat lost again just after it came back goes on doubling.
testLostAgain :: IO Bool
testLostAgain = withSilent slow $ \a _ end -> do
    now <- (`div` 1000) <$> getMonotonicTimeNSec
    let cfg = asConfig (apState a)
        Fingerprint fp = apPeer a
    atomicModifyIORef' (cfgKeep cfg) (\t -> (t { kbRecent = Map.insert fp (now, 4) (kbRecent t) }, ()))
    end
    set <- await (any ((/= maxBound) . plNext) . Map.elems . kbPlans <$> table a)
    plan <- Map.lookup fp . kbPlans <$> table a
    assertEq "the fifth try waits, it is not at once" (True, Just (4, True))
        (set, (\p -> (plTries p, plNext p - plSince p >= 30000000)) <$> plan)
  where
    slow = short { K.ktAnswer = 60000000, K.ktCallWait = 0, K.ktRetry = 10000000, K.ktRetryMax = 60000000 }

-- | The contact is removed while a dial runs: what it brings is closed.
testRemovedMidDial :: IO Bool
testRemovedMidDial = do
    alice <- genIdentity
    bob <- genIdentity
    a <- newApp alice bob []
    let cfg = asConfig (apState a)
    brought <- newEmptyMVar
    let dial (Fingerprint fp) = do
            (sid, _) <- silentSession cfg fp
            writeIORef (cfgContacts cfg) emptyContacts
            Just si <- Map.lookup sid <$> readIORef (cfgSessions cfg)
            void (tryPutMVar brought si)
    tid <- K.startKeeper short { K.ktAnswer = 60000000 } cfg (K.KeepActions (\_ -> pure ()) dial)
    let Fingerprint fpb = apPeer a
    (_, end) <- silentSession cfg fpb
    end
    closed <- await (tryReadMVar brought >>= maybe (pure False) (fmap (== Offline) . readIORef . siStatus))
    K.stopKeeper cfg tid
    takeSessions cfg (\_ _ -> True) >>= closeTaken "end of test"
    assertEq "its session is closed" True closed
