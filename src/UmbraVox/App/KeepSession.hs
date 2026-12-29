-- SPDX-License-Identifier: Apache-2.0
-- | A chat that stays: a keepalive in quiet chats, a new dial after a loss
-- and one session per contact.
module UmbraVox.App.KeepSession
    ( KeepTimes(..)
    , defaultKeepTimes
    , KeepActions(..)
      -- * Decisions
    , Facts(..)
    , Course(..)
    , course
    , firstDelayUs
    , retryDelayUs
    , quietUs
    , Step(..)
    , keepStep
    , staying
    , waitingLine
    , reconnectingLine
      -- * Told by the session code
    , noteSession
    , noteHeard
    , sessionLost
    , keepOffline
    , isKept
    , redialling
      -- * The thread
    , startKeeper
    , stopKeeper
    , endKeeping
    ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Exception (SomeException, catch, finally)
import Control.Monad (forM, forM_, forever, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (isPrefixOf, partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)

import UmbraVox.App.Config (AppConfig(..), IdentityWarning(..), SessionId)
import UmbraVox.App.KeepTable
import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.SessionTrust (contactShownName)
import UmbraVox.App.Shutdown (wipeSession)
import UmbraVox.App.Types
    (Author(..), ContactStatus(..), HistoryEntry(..), SessionInfo(..), addHistory, noteEntry)
import UmbraVox.Chat.Contacts (Contact(..), lookupContact)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..))
import UmbraVox.Network.TransportClass (anyShutdown)

-- | All in microseconds.
data KeepTimes = KeepTimes
    { ktQuiet    :: !Word64  -- ^ silence before a keepalive
    , ktAnswer   :: !Word64  -- ^ silence after it before the session is lost
    , ktCallWait :: !Word64  -- ^ how long the larger fingerprint waits for a call
    , ktRetry    :: !Word64
    , ktRetryMax :: !Word64
    , ktWaiting  :: !Word64  -- ^ after this the line names the contact
    , ktTick     :: !Word64
    }

defaultKeepTimes :: KeepTimes
defaultKeepTimes = KeepTimes (s 75) (s 45) (s 20) (s 2) (s 60) (s 120) (s 1)
  where
    s n = n * 1000000

data KeepActions = KeepActions
    { kaPing :: SessionId -> IO ()
    , kaDial :: Fingerprint -> IO ()  -- ^ returns when the dial is over
    }

------------------------------------------------------------------------
-- Decisions
------------------------------------------------------------------------

-- | What bears on dialling a lost contact again.
data Facts = Facts
    { fLocked   :: !Bool
    , fOffline  :: !Bool
    , fAccepted :: !Bool  -- ^ still a contact, accepted
    , fBlocked  :: !Bool
    , fWarned   :: !Bool  -- ^ another key answered for this contact
    } deriving stock (Eq, Show)

data Course = Dial | Pause | Stop
    deriving stock (Eq, Show)

course :: Facts -> Course
course f
    | fLocked f || not (fAccepted f) || fBlocked f || fWarned f = Stop
    | fOffline f = Pause
    | otherwise = Dial

-- | The smaller fingerprint dials at once, the other waits for its call.
firstDelayUs :: KeepTimes -> ByteString -> ByteString -> Word64
firstDelayUs t own peer = if own < peer then 0 else ktCallWait t

-- | After the try number @n@ (from 0): doubling up to the maximum, spread
-- over half to one and a half times.
retryDelayUs :: KeepTimes -> Int -> Word8 -> Word64
retryDelayUs t n byte = base `div` 2 + base * fromIntegral byte `div` 255
  where
    base = min (ktRetryMax t) (ktRetry t * 2 ^ min 20 (max 0 n))

-- | The silence before a keepalive: four to six fifths of 'ktQuiet'.
quietUs :: KeepTimes -> Word8 -> Word64
quietUs t byte = ktQuiet t * 4 `div` 5 + ktQuiet t * 2 * fromIntegral byte `div` (5 * 255)

data Step = Idle | Ping | Lost
    deriving stock (Eq, Show)

keepStep :: KeepTimes -> Word64 -> SessionKeep -> Step
keepStep t now k = case skPinged k of
    Just at | now >= at + ktAnswer t -> Lost
            | otherwise -> Idle
    Nothing | now >= skHeard k + quietUs t (skSpread k) -> Ping
            | otherwise -> Idle

-- | Of the sessions with one contact (number, started by us), the one that
-- stays: started by the smaller fingerprint, and of those the newest.
staying :: Bool -> [(SessionId, Bool)] -> Maybe SessionId
staying weAreSmaller rows
    | null rows = Nothing
    | otherwise = Just (maximum (map fst (if null preferred then rows else preferred)))
  where
    preferred = filter ((== weAreSmaller) . snd) rows

reconnectingLine :: String
reconnectingLine = "[Reconnecting...]"

waitingLine :: String -> String
waitingLine name = "[Waiting for " ++ name ++ " to be online]"

pausedLine :: String
pausedLine = "[Peer disconnected]"

offLine :: String
offLine = "[You are offline]"

------------------------------------------------------------------------
-- Told by the session code
------------------------------------------------------------------------

nowUs :: IO Word64
nowUs = (`div` 1000) <$> getMonotonicTimeNSec

randomByte :: IO Word8
randomByte = BS.head <$> randomBytes 1

withTable :: AppConfig -> (KeepTable -> KeepTable) -> IO ()
withTable cfg f = atomicModifyIORef' (cfgKeep cfg) (\t -> (f t, ()))

noteSession :: AppConfig -> SessionId -> Bool -> IO ()
noteSession cfg sid byUs = do
    now <- nowUs
    spread <- randomByte
    withTable cfg $ \t ->
        t { kbSessions = Map.insert sid (SessionKeep byUs now now Nothing spread) (kbSessions t) }

-- | An authenticated frame arrived.
noteHeard :: AppConfig -> SessionId -> IO ()
noteHeard cfg sid = do
    now <- nowUs
    withTable cfg $ \t ->
        t { kbSessions = Map.adjust (\k -> k { skHeard = now, skPinged = Nothing }) sid (kbSessions t) }

-- | The reader of a session saw it end by itself.  'True': the keeper takes
-- it from here, and no "disconnected" line is to be written.
sessionLost :: AppConfig -> SessionId -> IO Bool
sessionLost cfg sid = do
    table <- readIORef (cfgKeep cfg)
    peer <- Map.lookup sid <$> readIORef (cfgSessionPeers cfg)
    request <- Map.member sid <$> readIORef (cfgRequests cfg)
    case peer of
        Just fp | kbRunning table && not request -> takeOver cfg sid fp
        _ -> pure False

-- | The user went offline: the chats that this ended come back once online.
-- Called with the sessions taken from the list, before they are closed.
keepOffline :: AppConfig -> [SessionId] -> IO ()
keepOffline cfg = mapM_ (sessionLost cfg)

-- | Whether the keeper already has this ended session.
isKept :: AppConfig -> SessionId -> IO Bool
isKept cfg sid = Map.member sid . kbGone <$> readIORef (cfgKeep cfg)

-- | Whether a new dial is planned for this row.  'isKept' stays true after
-- the plan has stopped.
redialling :: AppConfig -> SessionId -> IO Bool
redialling cfg sid = any ((== sid) . plRow) . Map.elems . kbPlans <$> readIORef (cfgKeep cfg)

takeOver :: AppConfig -> SessionId -> ByteString -> IO Bool
takeOver cfg sid fp = do
    facts <- factsOf cfg fp
    if course facts == Stop then pure False else do
        withTable cfg $ \t -> t { kbGone = Map.insert sid fp (kbGone t) }
        others <- liveOthers cfg sid fp
        unless others $ planFor cfg sid fp
        pure True

liveOthers :: AppConfig -> SessionId -> ByteString -> IO Bool
liveOthers cfg sid fp = do
    live <- liveSessions cfg
    pure (any ((/= sid) . fst) (Map.findWithDefault [] fp live))

-- | A new plan with its line; a plan there is already stays.
planFor :: AppConfig -> SessionId -> ByteString -> IO ()
planFor cfg sid fp = do
    planned <- Map.member fp . kbPlans <$> readIORef (cfgKeep cfg)
    now <- nowUs
    unless planned $ do
        -- The delay is in the running keeper's times: its first tick sets it.
        let plan = Plan sid now maxBound 0 False reconnectingLine
        withTable cfg $ \t -> t { kbPlans = Map.insert fp plan (kbPlans t) }
        mapM_ (\si -> addHistory (siHistory si) [noteEntry reconnectingLine])
            . Map.lookup sid =<< readIORef (cfgSessions cfg)

ownFingerprint :: AppConfig -> IO ByteString
ownFingerprint cfg = readIORef (cfgIdentity cfg) >>= \case
    Nothing -> pure BS.empty
    Just ik -> maybe BS.empty (\(Fingerprint b) -> b)
        <$> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)

factsOf :: AppConfig -> ByteString -> IO Facts
factsOf cfg bytes = do
    let fp = Fingerprint bytes
    contacts <- readIORef (cfgContacts cfg)
    warnings <- readIORef (cfgIdentityWarnings cfg)
    Facts <$> readIORef (cfgLocked cfg)
        <*> readIORef (cfgOffline cfg)
        <*> pure (maybe False ((== ContactAccepted) . contactState) (lookupContact fp contacts))
        <*> isBlockedFingerprint cfg fp
        <*> pure (any (elem fp . iwContacts) warnings)

-- | The live sessions of each pinned contact, with what is known of them.
liveSessions :: AppConfig -> IO (Map.Map ByteString [(SessionId, (SessionInfo, SessionKeep))])
liveSessions cfg = do
    table <- readIORef (cfgKeep cfg)
    peers <- readIORef (cfgSessionPeers cfg)
    sessions <- readIORef (cfgSessions cfg)
    let known = Map.intersectionWith (,) sessions (kbSessions table)
        over sid = Map.member sid (kbGone table) || Set.member sid (kbDropped table)
    rows <- forM (Map.toList known) $ \(sid, row@(si, _)) -> do
        status <- readIORef (siStatus si)
        let live = status == Online && isJust (siTransport si) && not (over sid)
        pure (if live then (\fp -> (fp, [(sid, row)])) <$> Map.lookup sid peers else Nothing)
    pure (Map.fromListWith (++) (catMaybes rows))

------------------------------------------------------------------------
-- The thread
------------------------------------------------------------------------

data Keeper = Keeper
    { kpTimes   :: !KeepTimes
    , kpConfig  :: !AppConfig
    , kpActions :: !KeepActions
    }

startKeeper :: KeepTimes -> AppConfig -> KeepActions -> IO ThreadId
startKeeper times cfg actions = do
    withTable cfg (\t -> t { kbRunning = True })
    let k = Keeper times cfg actions
    forkIO $ forever $ do
        tick k `catch` \(_ :: SomeException) -> logEvent cfg "session.keep.failed" []
        threadDelay (fromIntegral (ktTick times))

stopKeeper :: AppConfig -> ThreadId -> IO ()
stopKeeper cfg tid = killThread tid >> endKeeping cfg

-- | Bring nothing back any more (Quit).
endKeeping :: AppConfig -> IO ()
endKeeping cfg = withTable cfg (const emptyKeepTable)

tick :: Keeper -> IO ()
tick k = do
    running <- kbRunning <$> readIORef (cfgKeep (kpConfig k))
    when running (keepUp k)

keepUp :: Keeper -> IO ()
keepUp k = do
    forgetRemoved (kpConfig k)
    live <- liveSessions (kpConfig k)
    contacts <- readIORef (cfgContacts (kpConfig k))
    let accepted fp = maybe False ((== ContactAccepted) . contactState) (lookupContact (Fingerprint fp) contacts)
    forM_ (Map.toList (Map.filterWithKey (\fp _ -> accepted fp) live)) $ \(fp, rows) -> do
        mapM_ (keepAlive k) rows
        settle k fp rows
    moveGone (kpConfig k)
    plans <- kbPlans <$> readIORef (cfgKeep (kpConfig k))
    mapM_ (uncurry (follow k)) (Map.toList plans)

-- | Forget what belongs to rows that left the list (lock, reset).  The table
-- is read first, so that a session noted meanwhile is not forgotten.
forgetRemoved :: AppConfig -> IO ()
forgetRemoved cfg = do
    old <- readIORef (cfgKeep cfg)
    sessions <- readIORef (cfgSessions cfg)
    let gone m = Map.keysSet m `Set.difference` Map.keysSet sessions
        removed = Set.unions [gone (kbSessions old), gone (kbGone old)]
    withTable cfg $ \t -> t
        { kbSessions = Map.withoutKeys (kbSessions t) removed
        , kbGone = Map.withoutKeys (kbGone t) removed
        , kbDropped = kbDropped t `Set.difference` removed
        , kbPlans = Map.filter (\p -> Map.member (plRow p) sessions) (kbPlans t) }

keepAlive :: Keeper -> (SessionId, (SessionInfo, SessionKeep)) -> IO ()
keepAlive k (sid, (si, keep)) = do
    now <- nowUs
    case keepStep (kpTimes k) now keep of
        Idle -> pure ()
        Ping -> ping k sid
        Lost -> do
            logEvent (kpConfig k) "session.keep.silent" [("session_id", show sid)]
            shut si

-- | Send in a thread of its own: a dead connection can block the write.
ping :: Keeper -> SessionId -> IO ()
ping k sid = do
    now <- nowUs
    spread <- randomByte
    withTable (kpConfig k) $ \t -> t { kbSessions =
        Map.adjust (\s -> s { skPinged = Just now, skSpread = spread }) sid (kbSessions t) }
    void (forkIO (kaPing (kpActions k) sid `catch` \(_ :: SomeException) -> pure ()))

-- | Wakes the reader, which closes.
shut :: SessionInfo -> IO ()
shut si = mapM_ (\t -> anyShutdown t `catch` \(_ :: SomeException) -> pure ()) (siTransport si)

-- | Two sessions with one contact: once the one that stays is known to work,
-- the others end; until then it is asked.
settle :: Keeper -> ByteString -> [(SessionId, (SessionInfo, SessionKeep))] -> IO ()
settle _ _ [_] = pure ()
settle k fp rows = do
    own <- ownFingerprint (kpConfig k)
    let winner = staying (own < fp) [ (sid, skStartedByUs s) | (sid, (_, s)) <- rows ]
        (won, others) = partition ((== winner) . Just . fst) rows
        newest = maximum (map (skSince . snd . snd) others)
    forM_ won $ \(sid, (_, s)) ->
        if skSince s >= newest || skHeard s > newest
            then mapM_ (dropSession (kpConfig k)) others
            else when (skPinged s == Nothing) (ping k sid)

dropSession :: AppConfig -> (SessionId, (SessionInfo, SessionKeep)) -> IO ()
dropSession cfg (sid, (si, _)) = do
    withTable cfg $ \t -> t { kbDropped = Set.insert sid (kbDropped t) }
    shut si

-- | Move each ended row into the live session of its contact, so that the
-- conversation goes on in one place.
moveGone :: AppConfig -> IO ()
moveGone cfg = do
    gone <- kbGone <$> readIORef (cfgKeep cfg)
    live <- liveSessions cfg
    forM_ (Map.toList gone) $ \(old, fp) ->
        case Map.lookup fp live of
            Just rows@(_ : _) -> do
                let (new, (si, _)) = last rows
                moveRow cfg fp old si
                logEvent cfg "session.keep.restored" [("session_id", show new)]
            _ -> pure ()

moveRow :: AppConfig -> ByteString -> SessionId -> SessionInfo -> IO ()
moveRow cfg fp old new = do
    plan <- Map.lookup fp . kbPlans <$> readIORef (cfgKeep cfg)
    taken <- atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.delete old m, Map.lookup old m))
    forM_ taken $ \si -> do
        entries <- readIORef (siHistory si)
        let unsaid = maybe entries (\p -> without (plLine p) entries) plan
        addOlder (siHistory new) (map untracked (filter (not . keeperLine) unsaid))
        -- Out of the list, where no later lock finds its keys.
        wipeSession si
    atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.delete old m, ()))
    atomicModifyIORef' (cfgPendingPlain cfg) (\m -> (Map.delete old m, ()))
    now <- nowUs
    let recent t = maybe (kbRecent t) (\p -> Map.insert fp (now, plTries p + 1) (kbRecent t)) plan
    withTable cfg $ \t -> t
        { kbRecent = recent t
        , kbSessions = Map.delete old (kbSessions t), kbGone = Map.delete old (kbGone t)
        , kbDropped = Set.delete old (kbDropped t), kbPlans = Map.delete fp (kbPlans t) }
  where
    -- The new session numbers its messages afresh.
    untracked e = e { heSeq = Nothing }

-- | A state line of an earlier loss.
keeperLine :: HistoryEntry -> Bool
keeperLine e = heAuthor e == ByNote
    && (heText e `elem` [reconnectingLine, offLine] || "[Waiting for " `isPrefixOf` heText e)

-- | The note with this text: never a message somebody wrote.
isNote :: String -> HistoryEntry -> Bool
isNote line e = heAuthor e == ByNote && heText e == line

addOlder :: IORef [HistoryEntry] -> [HistoryEntry] -> IO ()
addOlder ref older = atomicModifyIORef' ref (\es -> (es ++ older, ()))

without :: String -> [HistoryEntry] -> [HistoryEntry]
without line es = case break (isNote line) es of
    (before, _ : after) -> before ++ after
    _ -> es

-- | One plan: stop, pause or dial, with the line that says so.
follow :: Keeper -> ByteString -> Plan -> IO ()
follow k fp plan = do
    let cfg = kpConfig k
    facts <- factsOf cfg fp
    case course facts of
        Stop -> do
            setLine cfg fp plan pausedLine
            withTable cfg $ \t -> t { kbPlans = Map.delete fp (kbPlans t) }
        Pause -> setLine cfg fp plan offLine
        Dial -> do
            line <- lineNow k fp plan
            setLine cfg fp plan line
            dialWhenDue k fp plan

lineNow :: Keeper -> ByteString -> Plan -> IO String
lineNow k fp plan = do
    now <- nowUs
    contacts <- readIORef (cfgContacts (kpConfig k))
    pure $ if now < plSince plan + ktWaiting (kpTimes k) then reconnectingLine
        else waitingLine (contactShownName contacts (Fingerprint fp))

setLine :: AppConfig -> ByteString -> Plan -> String -> IO ()
setLine cfg fp plan line = when (line /= plLine plan) $ do
    sessions <- readIORef (cfgSessions cfg)
    forM_ (Map.lookup (plRow plan) sessions) $ \si ->
        atomicModifyIORef' (siHistory si) (\es -> (map change es, ()))
    withTable cfg $ \t -> t { kbPlans = Map.adjust (\p -> p { plLine = line }) fp (kbPlans t) }
  where
    change e
        | isNote (plLine plan) e = e { heText = line }
        | otherwise = e

dialWhenDue :: Keeper -> ByteString -> Plan -> IO ()
dialWhenDue k fp plan
    | plNext plan == maxBound = schedule k fp plan
    | otherwise = do
        now <- nowUs
        when (now >= plNext plan && not (plBusy plan)) $ do
            changePlan k fp (\p -> p { plBusy = True })
            logEvent (kpConfig k) "session.keep.dial" []
            void (forkIO (kaDial (kpActions k) (Fingerprint fp) `finally` dialled k fp))

changePlan :: Keeper -> ByteString -> (Plan -> Plan) -> IO ()
changePlan k fp f = withTable (kpConfig k) (\t -> t { kbPlans = Map.adjust f fp (kbPlans t) })

-- | When a new plan dials first.  A chat lost again soon after it came
-- back goes on doubling, so that a peer that takes a call and drops it is
-- not dialled without a pause.
schedule :: Keeper -> ByteString -> Plan -> IO ()
schedule k fp plan = do
    let times = kpTimes k
    own <- ownFingerprint (kpConfig k)
    byte <- randomByte
    recent <- Map.lookup fp . kbRecent <$> readIORef (cfgKeep (kpConfig k))
    let first = firstDelayUs times own fp
        (tries, delay) = case recent of
            Just (at, n) | plSince plan < at + ktRetryMax times -> (n, max first (retryDelayUs times (n - 1) byte))
            _ -> (0, first)
    changePlan k fp (\p -> p { plNext = plSince p + delay, plTries = tries })

-- | A dial is over.  A contact removed or blocked while it ran keeps no
-- session from it.
dialled :: Keeper -> ByteString -> IO ()
dialled k fp = do
    now <- nowUs
    byte <- randomByte
    let again p = p { plBusy = False, plTries = plTries p + 1
                    , plNext = now + retryDelayUs (kpTimes k) (plTries p) byte }
    changePlan k fp again
    facts <- factsOf (kpConfig k) fp
    when (not (fAccepted facts) || fBlocked facts) $
        liveSessions (kpConfig k) >>= mapM_ (shut . fst . snd) . Map.findWithDefault [] fp
