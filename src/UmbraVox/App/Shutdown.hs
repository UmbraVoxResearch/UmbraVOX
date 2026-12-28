-- SPDX-License-Identifier: Apache-2.0
-- | Stopping the client's networking and releasing what it holds (WF-09,
-- UAT-23; owner plan FINISH-PRODUCTION-MVP.md section 3, "Lock/exit").
--
-- 'shutdownNetworking' is the one teardown that the lock
-- ('UmbraVox.TUI.RuntimeLock'), Quit (the TUI) and the headless node's exit
-- run: the listener, the DHT node and its workers, presence publication,
-- mDNS, the relay runtime (parking workers and our relay for contacts),
-- every direct dial in flight, every session and every pending request.
-- The running flags ('cfgDHTEnabled', 'cfgMDNSEnabled') are cleared; the
-- user's switches ('cfgWantDHT', 'cfgWantLAN') keep their values, so the
-- unlock after a lock restarts only what they allow.
--
-- 'releaseSecrets' then drops every in-memory secret it can reach: the
-- identity's private keys and the unlocked store with its passphrase
-- (zeroed where the type allows), the ratchet keys of the sessions, the
-- knock-key cache, the contact list, the relay offers and decoys, the
-- responder queues and the groups.  This is best effort, not a guarantee
-- about memory: 'ByteString's and pure values on the GC heap, the copies
-- the crypto makes, RAM, swap, core dumps and the terminal's scrollback
-- are outside this code's control (doc/USER-GUIDE.md section 11; threat
-- model row A62).
--
-- The lock generation: every lock bumps 'cfgLockGeneration'.  Network work
-- that began under an older generation ('networkEpoch' at its start) is
-- refused where it would register ('refuseStale'): its transport closes,
-- nothing changes and one log line without secrets says why.  A handshake,
-- dial or relay circuit in flight at the lock therefore registers nothing
-- later, also once the user has unlocked again.
module UmbraVox.App.Shutdown
    ( ShutdownReport(..)
    , shutdownNetworking
    , dhtGeneration
    , withDHTLock
    , releaseSecrets
    , wipeIdentity
    , wipeStore
    , takeSessions
    , dropSessions
    , wipeSession
    , epochIdentity
    , closeTaken
    , closeRequestsWhere
    , closeRequestSession
    , DirectDialAborted(..)
    , abortDirectDials
    , stopRelayRuntime
    , killAll
    , stopMDNSRuntime
    , stopPresenceRuntime
    , networkEpoch
    , epochCurrent
    , refuseStale
    , StaleWork(..)
    , isStaleWork
    , lockedRefused
    , staleRefused
    , lockedSince
    , registerSession
    ) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, withMVar)
import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId, throwTo)
import Control.Exception (Exception, SomeException, catch, finally, fromException, throwIO)
import System.Timeout (timeout)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.Network.LookupCache (clearLookupCache)
import UmbraVox.Network.LocalNet (LanState(..))
import UmbraVox.App.Config (AppConfig(..), BootstrapRun(..), SessionId)
import UmbraVox.App.Delivery (endDelivery)
import UmbraVox.App.KeepTable (KeepTable(..), emptyKeepTable)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Types (ContactStatus(..), SessionCrypto(..), SessionInfo(..), systemEntry)
import UmbraVox.Chat.Contacts (emptyContacts)
import UmbraVox.Chat.Session (ChatSession(..))
import UmbraVox.Crypto.SecureBytes (zeroAndFree)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetState(..))
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Store (IdentityStore, identityStoreRelease)
import UmbraVox.Network.Discovery (DiscoverySource(..), stopDHT)
import UmbraVox.App.RequestClose (closeRequestSession, closeRequestsWhere)
import UmbraVox.Network.Listener (closeListener)
import UmbraVox.Network.LiveRelay.Server (stopRelayService)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose)
import UmbraVox.Protocol.Knock (KnockState(..))

-- | What 'shutdownNetworking' stopped and closed; the callers report it.
data ShutdownReport = ShutdownReport
    { srListenerClosed :: !Bool
      -- ^ a listener was running and is closed
    , srDHTStopped     :: !Bool
    , srMDNSStopped    :: !Bool
    , srRelayStopped   :: !Bool
      -- ^ the relay runtime, a parking worker or our relay for contacts ran
    , srDialsAborted   :: !Int
    , srSessionsClosed :: !Int
    , srRequestsClosed :: !Int
    } deriving stock (Eq, Show)

-- | How many DHT starts and stops there were.
dhtGeneration :: AppConfig -> IO Int
dhtGeneration cfg = brGeneration <$> readIORef (cfgBootstrapRun cfg)

-- | One start or stop at a time: @act@ gets the generation and returns the
-- new one.
withDHTLock :: AppConfig -> (Int -> IO (Int, a)) -> IO a
withDHTLock cfg act = do
    lock <- brLock <$> readIORef (cfgBootstrapRun cfg)
    withMVar lock $ \() -> do
        (next, r) <- act =<< dhtGeneration cfg
        atomicModifyIORef' (cfgBootstrapRun cfg) (\b -> (b { brGeneration = next }, ()))
        pure r

-- | Stop everything that talks to the network and close what is open, in
-- one order: the listener first (no new connection), then the DHT node
-- and presence, mDNS, the relay runtime, the direct dials in flight, the
-- sessions (their entries stay, offline, with the reason in their
-- histories) and the pending requests.  Idempotent; safe to run again at
-- Quit after a lock.
shutdownNetworking :: AppConfig -> String -> IO ShutdownReport
shutdownNetworking cfg reason = do
    wasListening <- maybe False (const True) <$> readIORef (cfgListenerThread cfg)
    closeListener cfg
    dhtOn <- readIORef (cfgDHTEnabled cfg)
    -- A stop: a start or restart under way starts nothing afterwards.
    withDHTLock cfg $ \current -> do
        running <- readIORef (cfgDHTEnabled cfg)
        when (dhtOn || running) (stopDHT (cfgDiscoveryManager cfg))
        writeIORef (cfgDHTEnabled cfg) False
        pure (current + 1, ())
    atomicModifyIORef' (cfgDiscoverySources cfg) (\s -> (Set.delete DiscDHT s, ()))
    stopPresenceRuntime cfg
    clearLookupCache (cfgLookupCache cfg)
    writeIORef (cfgNameNotice cfg) Nothing
    mdnsOn <- readIORef (cfgMDNSEnabled cfg)
    stopMDNSRuntime cfg
    writeIORef (cfgMDNSEnabled cfg) False
    relayRan <- stopRelayRuntime cfg
    nDials <- abortDirectDials cfg
    taken <- takeSessions cfg (\_ _ -> True)
    closeTaken reason taken
    nReq <- closeRequestsWhere cfg (const True)
    let r = ShutdownReport
            { srListenerClosed = wasListening, srDHTStopped = dhtOn, srMDNSStopped = mdnsOn
            , srRelayStopped = relayRan, srDialsAborted = nDials
            , srSessionsClosed = length taken, srRequestsClosed = nReq }
    logEvent cfg "network.shutdown"
        [ ("listener", show wasListening), ("dht", show dhtOn), ("mdns", show mdnsOn)
        , ("relay", show relayRan), ("dials", show nDials), ("sessions", show (length taken))
        , ("requests", show nReq) ]
    pure r

-- | Drop every in-memory secret within reach (best effort; the module
-- header says what this does not cover).  The sessions 'shutdownNetworking'
-- left offline are taken out of the list and their ratchet keys zeroed;
-- returns how many there were.  The identity's private keys and the
-- store's passphrase are zeroed, the store handle and the contacts go,
-- and so do the knock-key cache, the relay offers, the decoys, the
-- responder queues and the groups.  The settings and the switches stay:
-- they are not secret and the unlock re-reads them from the store.
releaseSecrets :: AppConfig -> IO Int
releaseSecrets cfg = do
    taken <- atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.empty, Map.elems m))
    mapM_ wipeSession taken
    -- The store first: its release waits for a write in progress, which
    -- reads the identity keys, and refuses every later one.
    mStore <- atomicModifyIORef' (cfgIdentityStore cfg) (\m -> (Nothing, m))
    maybe (pure ()) wipeStore mStore
    mIk <- atomicModifyIORef' (cfgIdentity cfg) (\m -> (Nothing, m))
    maybe (pure ()) wipeIdentity mIk
    writeIORef (cfgContacts cfg) emptyContacts
    writeIORef (ksKeys (cfgKnock cfg)) Map.empty
    writeIORef (cfgSessionPeers cfg) Map.empty
    atomicModifyIORef' (cfgKeep cfg) (\t -> (emptyKeepTable { kbRunning = kbRunning t }, ()))
    writeIORef (cfgIdentityWarnings cfg) []
    writeIORef (cfgPendingPlain cfg) Map.empty
    writeIORef (cfgRelayOffers cfg) Map.empty
    writeIORef (cfgContactRelays cfg) Map.empty
    clearLookupCache (cfgLookupCache cfg)
    writeIORef (cfgNameNotice cfg) Nothing
    writeIORef (cfgRelayDecoys cfg) []
    writeIORef (cfgGroups cfg) Map.empty
    logEvent cfg "secrets.released"
        [("sessions", show (length taken)), ("identity", maybe "none" (const "zeroed") mIk)]
    pure (length taken)

-- | Zero the ratchet keys a session holds; its queue and history are
-- dropped with the entry.  The session is marked ended first and the keys
-- are zeroed under its lock: a send under way finishes its encryption
-- before, and a later one sees the mark and uses no key.
wipeSession :: SessionInfo -> IO ()
wipeSession si = case siCrypto si of
    RatchetCrypto ref -> do
        endDelivery si
        withMVar (siSessionLock si) $ \_ -> wipeRatchet . csRatchet =<< readIORef ref
    BridgeCrypto _ -> pure ()

wipeRatchet :: RatchetState -> IO ()
wipeRatchet rs = do
    zeroAndFree (fst (rsDHSend rs))
    zeroAndFree (rsRootKey rs)
    zeroAndFree (rsSendChain rs)
    zeroAndFree (rsRecvChain rs)
    forM_ (Map.elems (rsSkippedKeys rs)) $ \(mk, ck, _, _) ->
        zeroAndFree mk >> zeroAndFree ck

-- | Zero the identity's private keys; the public keys stay (they are
-- public) and the value must not be used for a handshake afterwards.
wipeIdentity :: IdentityKey -> IO ()
wipeIdentity ik = zeroAndFree (ikEd25519Secret ik) >> zeroAndFree (ikX25519Secret ik)

-- | Zero the store's passphrase and empty its record ('identityStoreRelease'),
-- so nothing can re-encrypt or be saved with it; the identity it holds was
-- zeroed with the app's ('cfgIdentity' and the store share the value).
wipeStore :: IdentityStore -> IO ()
wipeStore = identityStoreRelease

-- | Take the live sessions @pick@ selects out of the session map in one
-- atomic step (their transport and receive thread cleared), so a session
-- added at the same moment is never lost from the map (security review
-- 2026-12-17, M1); the caller then closes what it took.
takeSessions :: AppConfig -> (SessionId -> SessionInfo -> Bool) -> IO [(SessionId, SessionInfo)]
takeSessions cfg pick = atomicModifyIORef' (cfgSessions cfg) $ \m ->
    let taken = [ (sid, si) | (sid, si) <- Map.toList m, Just _ <- [siTransport si], pick sid si ]
        cleared = foldr (Map.adjust (\si -> si { siTransport = Nothing, siRecvTid = Nothing }) . fst) m taken
    in (cleared, taken)

-- | Take every entry out of the session map, close what is live and zero
-- the ratchet keys (an identity reset: no conversation of the old identity
-- stays).  Returns how many entries there were.
dropSessions :: AppConfig -> String -> IO Int
dropSessions cfg why = do
    gone <- atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.empty, Map.toList m))
    closeTaken why gone
    mapM_ (wipeSession . snd) gone
    let dropped m = foldr (Map.delete . fst) m gone
    atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (dropped m, ()))
    atomicModifyIORef' (cfgPendingPlain cfg) (\m -> (dropped m, ()))
    pure (length gone)

-- | Close what 'takeSessions' took, with a line in each history.
closeTaken :: String -> [(SessionId, SessionInfo)] -> IO ()
closeTaken why taken = do
    now <- (round <$> getPOSIXTime) :: IO Int
    forM_ taken $ \(_, si) -> do
        maybe (pure ()) killThread (siRecvTid si)
        maybe (pure ()) (\t -> anyClose t `catch` \(_ :: SomeException) -> pure ()) (siTransport si)
        writeIORef (siStatus si) Offline
        endDelivery si
        atomicModifyIORef' (siHistory si) (\es -> (systemEntry (show now) why : es, ()))

-- | A direct dial thrown out of flight by 'abortDirectDials'.
data DirectDialAborted = DirectDialAborted

instance Show DirectDialAborted where
    show DirectDialAborted =
        "relay-only was turned on, the user went offline, locked or reset the identity: \
        \the direct connection was aborted"

instance Exception DirectDialAborted

-- | Abort every direct dial in flight (not the calling thread); the caller
-- has already turned relay-only on, gone offline or locked.  Returns how
-- many.
abortDirectDials :: AppConfig -> IO Int
abortDirectDials cfg = do
    self <- myThreadId
    tids <- filter (/= self) . Map.keys <$> readIORef (cfgDirectDials cfg)
    mapM_ (`throwTo` DirectDialAborted) tids
    unless (null tids) (logEvent cfg "connect.direct.aborted" [("count", show (length tids))])
    pure (length tids)

-- | Stop the relay runtime: its reconcile loop, every parking worker and
-- our relay for contacts.  Idempotent; returns whether anything ran.
stopRelayRuntime :: AppConfig -> IO Bool
stopRelayRuntime cfg = do
    mLoop <- atomicModifyIORef' (cfgRelayThread cfg) (\t -> (Nothing, t))
    mapM_ (killThread . fst) mLoop
    workers <- atomicModifyIORef' (cfgRelayParked cfg) (\m -> (Map.empty, m))
    killAll (Map.elems workers)
    mOwn <- atomicModifyIORef' (cfgContactRelay cfg) (\r -> (Nothing, r))
    mapM_ (stopRelayService . fst) mOwn
    pure (isJust mLoop || not (Map.null workers) || isJust mOwn)

-- | Kill all at the same time and wait, at most 3 s in all, until each has
-- taken it.
killAll :: [ThreadId] -> IO ()
killAll tids = do
    taken <- mapM killOne tids
    void (timeout (3 * 1000000) (mapM_ takeMVar taken))
  where
    killOne tid = do
        done <- newEmptyMVar
        _ <- forkIO (killThread tid `finally` putMVar done ())
        pure done

-- | Stop the mDNS manager thread and forget the peers it found.  The LAN
-- switch ('cfgWantLAN') and the running flag are the caller's.
stopMDNSRuntime :: AppConfig -> IO ()
stopMDNSRuntime cfg = do
    mTid <- readIORef (cfgMDNSThread cfg)
    maybe (pure ()) killThread mTid
    writeIORef (cfgMDNSThread cfg) Nothing
    writeIORef (ksNearbyId (cfgKnock cfg)) Nothing
    -- The ten-minute switch for nearby requests ends with Find Nearby,
    -- relay-only, offline, the lock and Quit (L22-05).
    writeIORef (ksNearbyUntil (cfgKnock cfg)) 0
    writeIORef (cfgMDNSPeers cfg) []
    writeIORef (lanView (cfgLan cfg)) (Right Nothing)

-- | Stop the rendezvous-only presence timer.  Idempotent.
stopPresenceRuntime :: AppConfig -> IO ()
stopPresenceRuntime cfg = do
    mTid <- atomicModifyIORef' (cfgPresenceThread cfg) (\t -> (Nothing, t))
    maybe (pure ()) killThread mTid

-- | The lock generation a piece of network work starts under: read it
-- once at the start and check it with 'epochCurrent' before anything
-- registers or is shown.
networkEpoch :: AppConfig -> IO Int
networkEpoch cfg = readIORef (cfgLockGeneration cfg)

-- | The generation and then the identity, for network work that was handed
-- @ik@.  The identity is the one the config holds (@ik@ only when it holds
-- none): read after the generation, so an identity replaced in between
-- never passes as current.
epochIdentity :: AppConfig -> IdentityKey -> IO (Int, IdentityKey)
epochIdentity cfg ik = do
    g <- networkEpoch cfg
    held <- readIORef (cfgIdentity cfg)
    pure (g, fromMaybe ik held)

-- | Whether work that started under generation @g@ may still register:
-- no lock happened since.
epochCurrent :: AppConfig -> Int -> IO Bool
epochCurrent cfg g = (== g) <$> networkEpoch cfg

-- | Whether the client is locked, or was since generation @g@.
lockedSince :: AppConfig -> Int -> IO Bool
lockedSince cfg g = do
    locked <- readIORef (cfgLocked cfg)
    current <- epochCurrent cfg g
    pure (locked || not current)

-- | Put a session into the list.  'False' when it did not go in: an entry of
-- this number is there already (none is ever replaced), or a lock came since
-- generation @g@ (an entry that got in after the lock's wipe is taken out and
-- its keys zeroed).  The flag is read after the insertion, so a lock that
-- comes later finds the entry.  A session that went in ends what the empty
-- pane says about chats a lock closed or a contact not reached.
registerSession :: AppConfig -> Int -> SessionId -> SessionInfo -> IO Bool
registerSession cfg g sid si = do
    added <- atomicModifyIORef' (cfgSessions cfg) $ \m ->
        if Map.member sid m then (m, False) else (Map.insert sid si m, True)
    stale <- lockedSince cfg g
    when (added && stale) $ do
        ours <- atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.delete sid m, Map.lookup sid m))
        mapM_ wipeSession ours
    when (added && not stale) $ do
        writeIORef (cfgLockClosed cfg) False
        writeIORef (cfgUnreachable cfg) Nothing
    pure (added && not stale)

-- | Shown (and thrown) when a connection that began before the lock would
-- register after it.
staleRefused :: String
staleRefused = "Ignored: the client was locked or its identity reset while this connection was in progress"

-- | Shown when a command needs the unlocked identity while locked.
lockedRefused :: String
lockedRefused = "Locked: enter the passphrase to unlock first"

-- | Thrown by 'refuseStale': network work from before a lock.  A thread
-- that catches it says nothing in the interface ('isStaleWork'); one log
-- line was already written.
data StaleWork = StaleWork
    deriving stock (Eq, Show)

instance Exception StaleWork

-- | Whether an exception thrown out of network work is the refusal of
-- work from before a lock.
isStaleWork :: SomeException -> Bool
isStaleWork e = case fromException e of
    Just StaleWork -> True
    Nothing -> False

-- | Refuse a transport whose work began under an older lock generation:
-- the transport closes, one line is logged, and the caller's registration
-- never runs ('StaleWork' is thrown).  Nothing happens when the
-- generation is current.
refuseStale :: AppConfig -> Int -> AnyTransport -> IO ()
refuseStale cfg g t = do
    current <- epochCurrent cfg g
    unless current $ do
        anyClose t `catch` \(_ :: SomeException) -> pure ()
        logEvent cfg "session.refused" [("reason", "lock")]
        throwIO StaleWork
