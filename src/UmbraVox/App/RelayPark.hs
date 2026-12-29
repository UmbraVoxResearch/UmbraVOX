-- SPDX-License-Identifier: Apache-2.0
-- | Waiting at relays for contacts and card holders.
--
-- One connection is parked at each relay in use (the user's, else the own
-- relay "UmbraVox.App.OwnRelay" draws), under a list of rendezvous ids: one
-- per contact slot and live card, filled with decoys to a multiple of 16, and
-- 16 decoys with neither: the relay is asked for further relays and a dead one
-- is noticed, and a first contact does not show as the start of parking.  A
-- new list is sent on the same connection at each epoch and when contacts,
-- cards or requests change.  A joined circuit is accepted by the rule of the
-- slot its id names, and of that slot only.  While the own relay fails, the
-- standby serves and both are waited at, and claimed addresses are tried
-- beside the old ones.
module UmbraVox.App.RelayPark
    ( ParkSlot(..)
    , ParkContext(..)
    , startParking
    , paddedSlotCount
    , parkRetryDelayUs
    , cardParkInputs
    , relayRefusedStatus
      -- * Saying that the relays changed
    , tellChanged
      -- * Asking for other relays
    , askStandbyAt
    , askHelpersHourly
    , takeAnswer
      -- * The ids of the last two lists
    , IdLists
    , noIdLists
    , nextIdLists
    , slotForId
    ) where

import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, myThreadId, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar)
import Control.Concurrent.STM
import Control.Exception
    (AsyncException, SomeException, bracket, catch, finally, fromException, mask, mask_, onException, throwIO
    , try, tryJust)
import Control.Monad (forM_, forever, mfilter, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

import UmbraVox.App.CardUse (cardParks)
import UmbraVox.App.OwnRelayRules (countsAsFailure)
import UmbraVox.App.RelayHealth (HealthMap, healthFailed, healthReached)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.App.Config
    (AppConfig(..), PathMode(..), ReachMode(..), currentReachMode)
import UmbraVox.App.KnockKeys (cardSlotEntries, contactKnockEntry, knockPolicyFor)
import UmbraVox.App.RelayJoin (updateNeeded)
import UmbraVox.App.OwnRelay
    (noteClaimProved, noteHelpers, noteRelayFailed, noteRelayReached, refreshOwnRelay)
import UmbraVox.App.RelayPick (Address)
import UmbraVox.App.Relays (claimedRelays, namedRelays, standbyRelay, usableRelays)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.SessionTrust (contactLabelNow)
import UmbraVox.App.Shutdown (isStaleWork, killAll, refuseStale)
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), shortFingerprint)
import UmbraVox.Identity.Store
    (ContactState(..), StoredContact(..), identityStoreContacts, storedAccepted)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.Listener
    (InboundDecision(..), ListenerCallbacks(..), inboundDecision, registerInboundPeer, registerInvitedInbound
    , registerRequestInbound)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.ProxyState (proxyDown)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose)
import UmbraVox.Protocol.Handshake
    (InboundPeer(..), KnockPolicy(..), handshakeResponderWith, untrustedRefusal)

-- | What a parked id stands for: a contact's slot, or a card's.
data ParkSlot
    = ParkContact StoredContact
    | ParkCard !ByteString !ByteString   -- ^ the card's token and its slot capability

slotCapability :: ParkSlot -> ByteString
slotCapability (ParkContact c) = scCapability c
slotCapability (ParkCard _ cap) = cap

-- | What parking works with.  The workers and what they accept keep the
-- identity and the lock generation; a lock or an identity reset starts anew.
data ParkContext = ParkContext
    { pxConfig     :: !AppConfig
    , pxIdentity   :: !IdentityKey
    , pxGeneration :: !Int
    , pxCallbacks  :: !ListenerCallbacks
    , pxNow        :: !(IO Word64)  -- ^ seconds since 1970; gives the epoch
    , pxEachRound  :: !(IO ())
    , pxHandshakeUs :: !Int  -- ^ bound on the handshake of a joined circuit
    , pxRelaysChanged :: !(IO ())  -- ^ cards and notices name other relays now
    }

-- | The slots parked at every relay in use.
data Board = Board
    { bdRound :: !Int
    , bdSlots :: ![ParkSlot]
    }

------------------------------------------------------------------------
-- The loop that keeps one worker per relay
------------------------------------------------------------------------

-- | Start the loop: every 60 s, or at once when nudged.
startParking :: ParkContext -> IO ()
startParking ctx = do
    nudge <- newEmptyMVar
    board <- newTVarIO (Board 0 [])
    told <- newIORef False
    named <- newIORef =<< namedNow (pxConfig ctx)
    mask_ $ do
        tid <- forkIOWithUnmask (\unmask -> unmask (loop ctx board told named nudge))
        writeIORef (cfgRelayThread (pxConfig ctx)) (Just (tid, nudge))

loop :: ParkContext -> TVar Board -> IORef Bool -> IORef [RelayEntry] -> MVar () -> IO ()
loop ctx board told named nudge = forever $ do
    pxEachRound ctx
    reconcile ctx board told
    namedNow (pxConfig ctx) >>= \now -> tellChanged named now (pxRelaysChanged ctx)
    void (timeout (60 * 1000000) (takeMVar nudge))

namedNow :: AppConfig -> IO [RelayEntry]
namedNow cfg = map fst <$> namedRelays cfg

-- | Run @tell@ when @now@ differs from what was told last.
tellChanged :: Eq a => IORef a -> a -> IO () -> IO ()
tellChanged told now tell = do
    before <- atomicModifyIORef' told (\old -> (now, old))
    when (before /= now) tell

-- | The relays to wait at, the user's or the own one, as the settings allow
-- now.  Offline and locked park nowhere; direct only parks nowhere outside
-- relay-only.
allowedRelays :: AppConfig -> IO [RelayEntry]
allowedRelays cfg = do
    mode <- currentReachMode cfg
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    path <- readIORef (cfgPathMode cfg)
    if offline || locked || (path == DirectOnly && mode /= Penumbra) then pure [] else usableRelays cfg

reconcile :: ParkContext -> TVar Board -> IORef Bool -> IO ()
reconcile ctx board told = do
    let cfg = pxConfig ctx
    refreshOwnRelay cfg
    relays <- allowedRelays cfg
    claims <- if null relays then pure [] else claimedRelays cfg
    (slots, dropped) <- currentSlots cfg (pxIdentity ctx)
    unless (null relays) (tellDropped ctx told dropped)
    let byKey = Map.fromList [ (reKey e, e) | e <- relays ]
        wanted = Map.fromList $
            [ (C8.pack (renderRelayEntry e), (e, Nothing)) | e <- Map.elems byKey ]
            ++ [ (C8.pack ("claim " ++ renderRelayEntry e), (e, Just a)) | (e, a) <- claims ]
    stopUnwanted cfg wanted
    atomically (modifyTVar' board (\b -> Board (bdRound b + 1) slots))
    startMissing ctx board wanted

stopUnwanted :: AppConfig -> Map.Map ByteString a -> IO ()
stopUnwanted cfg wanted = do
    current <- readIORef (cfgRelayParked cfg)
    let unwanted = Map.difference current wanted
    killAll (Map.elems unwanted)
    modifyIORef' (cfgRelayParked cfg) (`Map.difference` unwanted)

startMissing :: ParkContext -> TVar Board -> Map.Map ByteString (RelayEntry, Maybe Address) -> IO ()
startMissing ctx board wanted = do
    let cfg = pxConfig ctx
    current <- readIORef (cfgRelayParked cfg)
    forM_ (Map.toList (Map.difference wanted current)) $ \(k, (e, claim)) -> mask_ $ do
        worker <- Worker ctx board e claim <$> newTVarIO (Just Set.empty) <*> newIORef False
            <*> newIORef Nothing
        tid <- forkIOWithUnmask (\unmask -> unmask (parkWorker worker))
        modifyIORef' (cfgRelayParked cfg) (Map.insert k tid)

------------------------------------------------------------------------
-- The slots
------------------------------------------------------------------------

-- | The number of ids parked at a relay for @n@ slots: @n@ rounded up to a
-- multiple of 16, at least 16 (all decoys), at most 'parkMax'.
paddedSlotCount :: Int -> Int
paddedSlotCount n = min parkMax (((max 1 n + parkStep - 1) `div` parkStep) * parkStep)

-- | The first of the card slots (one per live card when the user takes card
-- requests, and per used card still to be confirmed).
cardParkInputs :: AppConfig -> IdentityKey -> IO (Maybe (ByteString, ByteString))
cardParkInputs cfg ik = listToMaybe <$> cardParks cfg (ikX25519Public ik)

-- | (the slots, contacts left out).
currentSlots :: AppConfig -> IdentityKey -> IO ([ParkSlot], Int)
currentSlots cfg ik = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreContacts mStore
    cards <- take parkMax <$> cardParks cfg (ikX25519Public ik)
    -- Accepted contacts holding a capability; a pending row never parks.
    -- One id per capability, a card's before a contact's: a repeated id
    -- would make the list invalid.
    let holding = [ (scCapability c, c) | c <- contacts, storedAccepted c, BS.length (scCapability c) == 32 ]
        distinct = Map.elems (Map.withoutKeys (Map.fromList holding) (Set.fromList (map snd cards)))
        kept = take (parkMax - length cards) distinct
        nReal = length kept
        padded = paddedSlotCount (nReal + length cards)
    decoys <- relayDecoys cfg (padded - nReal)
    let real = map ParkContact kept
        fill = map ParkContact decoys
    pure ( real ++ take (padded - nReal - length cards) fill ++ map (uncurry ParkCard) cards
         , length distinct - nReal )

-- | Say once that not every contact fits.
tellDropped :: ParkContext -> IORef Bool -> Int -> IO ()
tellDropped ctx told dropped = do
    said <- readIORef told
    writeIORef told (dropped > 0)
    when (dropped > 0 && not said) $ lcOnStatus (pxCallbacks ctx)
        ("Too many contacts for a relay: " ++ show dropped ++ " of them cannot reach you through one.")

-- | The first @k@ decoy slots, made when first needed and kept for the run,
-- so the same decoys stay parked.  A decoy's keys are random: a join
-- reaching one fails its handshake check.
relayDecoys :: AppConfig -> Int -> IO [StoredContact]
relayDecoys cfg k
    | k <= 0 = pure []
    | otherwise = do
        have <- readIORef (cfgRelayDecoys cfg)
        if length have >= k then pure (take k have) else do
            new <- mapM (const decoy) [length have + 1 .. k]
            atomicModifyIORef' (cfgRelayDecoys cfg) (\cur -> let all' = cur ++ new in (all', take k all'))
  where
    decoy = do
        fp <- randomBytes 32
        ed <- randomBytes 32
        x <- randomBytes 32
        cap <- randomBytes 32
        pure StoredContact
            { scFingerprint = Fingerprint fp, scEd25519Public = ed, scX25519Public = x
            , scName = Nothing, scVerified = False, scEndpoints = [], scCapability = cap
            , scRelays = [], scState = ContactPending, scCardToken = BS.empty }

------------------------------------------------------------------------
-- The ids of the last two lists
------------------------------------------------------------------------

-- | Which slot each id of the current and the previous list stood for.  A
-- slot is taken from the current list only: what was removed is gone at
-- once, also under its former id.
data IdLists = IdLists
    { ilCurrent  :: !(Map.Map ByteString ByteString)  -- ^ id to capability
    , ilPrevious :: !(Map.Map ByteString ByteString)
    , ilSlots    :: !(Map.Map ByteString ParkSlot)    -- ^ by capability
    }

noIdLists :: IdLists
noIdLists = IdLists Map.empty Map.empty Map.empty

-- | With the list (id, slot) now in force.
nextIdLists :: [(ByteString, ParkSlot)] -> IdLists -> IdLists
nextIdLists listing old = IdLists current previous
    (Map.fromList [ (slotCapability s, s) | (_, s) <- listing ])
  where
    current = Map.fromList [ (rid, slotCapability s) | (rid, s) <- listing ]
    previous
        | Map.keys current == Map.keys (ilCurrent old) = ilPrevious old
        | otherwise = ilCurrent old

slotForId :: ByteString -> IdLists -> Maybe ParkSlot
slotForId rid l = (Map.lookup rid (ilCurrent l) <|> Map.lookup rid (ilPrevious l))
    >>= (`Map.lookup` ilSlots l)

-- | The ids in their own order, which says nothing about the slots.
listedIds :: IdLists -> [ByteString]
listedIds = Map.keys . ilCurrent

------------------------------------------------------------------------
-- One relay
------------------------------------------------------------------------

data Worker = Worker
    { wkContext  :: !ParkContext
    , wkBoard    :: !(TVar Board)
    , wkRelay    :: !RelayEntry
    , wkClaim    :: !(Maybe Address)  -- ^ set: a claimed address being tried
    , wkHandlers :: !(TVar (Maybe (Set.Set ThreadId)))
      -- ^ threads accepting a join; 'Nothing' once the worker ends
    , wkOutdated :: !(IORef Bool)  -- ^ 'updateNeeded' was said
    , wkAsked    :: !(IORef (Maybe Double))  -- ^ when HELPERS was last sent
    }

-- | The list as it is now: the board's round, the epoch and the ids.
data Listing = Listing !Int !Word64 [(ByteString, ParkSlot)]

listingNow :: Worker -> IO Listing
listingNow w = do
    board <- readTVarIO (wkBoard w)
    epoch <- relayEpoch <$> pxNow (wkContext w)
    let one s = fmap (\rid -> (rid, s)) <$> deriveRid (slotCapability s) (reKey (wkRelay w)) epoch
    Listing (bdRound board) epoch . catMaybes <$> mapM one (bdSlots board)

-- | Keep a connection parked; after a loss or a refusal wait longer each
-- time, from the start again once a list was taken.
parkWorker :: Worker -> IO ()
parkWorker w = go 0 `finally` endHandlers w
  where
    go failed = do
        parked <- newIORef False
        parkOnce w parked
        ok <- readIORef parked
        let count = if ok then 0 else failed
        jitter <- randomBytes 1
        threadDelay (parkRetryDelayUs count (BS.head jitter))
        go (count + 1)

-- | The wait before parking again after @failed@ earlier failures: 2 s,
-- doubling to 60 s, spread by @jitter@ over half to one and a half times
-- that, so that clients behind one address do not retry together.
parkRetryDelayUs :: Int -> Word8 -> Int
parkRetryDelayUs failed jitter = base `div` 2 + base * fromIntegral jitter `div` 255
  where
    base = min 60 (2 * 2 ^ min 5 (max 0 failed)) * 1000000

-- | One parked connection, until it ends.  Masked from the moment it exists,
-- so that 'runPark' always gets to close it; its waits stay interruptible.
parkOnce :: Worker -> IORef Bool -> IO ()
parkOnce w parked = do
    listing@(Listing seen _ entries) <- listingNow w
    if null entries then awaitRound w seen else do
        lists <- newIORef (nextIdLists entries noIdLists)
        ids <- listedIds <$> readIORef lists
        mask $ \restore -> do
            fresh <- restore genNodeIdentity
            opened <- restore (openPark (wkRelay w) (niSecret fresh, niPublic fresh) ids)
            case opened of
                Left e -> failedPark w e
                Right park -> do
                    awaited <- newIORef False  -- of this connection only
                    bracket
                        (forkIOWithUnmask (\unmask -> unmask (updater w park lists listing))) killThread
                        (\_ -> runPark park defaultParkTiming (events w park awaited parked lists)
                            >>= failedPark w)

failedPark :: Worker -> RelayError -> IO ()
failedPark w e = do
    let cfg = pxConfig (wkContext w)
    logEvent cfg "relay.park.failed" [("reason", show e)]
    -- A claimed address that fails says nothing about the relay.
    down <- proxyDown
    when (isNothing (wkClaim w) && not down) $ do
        noteHealth cfg (if countsAsFailure use then healthFailed else healthReached) (reKey (wkRelay w))
        noteRelayFailed cfg (reKey (wkRelay w)) use
    when (e == RelayRefusedWith RefuseVersion) $ do
        said <- atomicModifyIORef' (wkOutdated w) (\v -> (True, v))
        unless said $ lcOnStatus (pxCallbacks (wkContext w)) updateNeeded
  where
    -- A full relay is no use to wait at: it counts as one not answering.
    use = if e == RelayRefusedWith RefuseQuota then RelayUnreachable "relay full" else e

noteHealth :: AppConfig -> (Word64 -> ByteString -> HealthMap -> HealthMap) -> ByteString -> IO ()
noteHealth cfg f key = do
    now <- floor <$> getPOSIXTime
    atomicModifyIORef' (cfgRelayHealth cfg) (\m -> (f now key m, ()))

awaitRound :: Worker -> Int -> IO ()
awaitRound w seen = atomically (readTVar (wkBoard w) >>= \b -> check (bdRound b /= seen))

-- | Send a new list when the board or the epoch changes the ids.
updater :: Worker -> Park -> IORef IdLists -> Listing -> IO ()
updater w park lists (Listing seen epoch _) = do
    now <- pxNow (wkContext w)
    let left = max 1 (fromIntegral ((epoch + 1) * relayEpochSeconds) - fromIntegral now) :: Int
    epochOver <- registerDelay (left * 1000000)
    atomically $
        (readTVar (wkBoard w) >>= \b -> check (bdRound b /= seen))
        `orElse` (readTVar epochOver >>= check)
    listing@(Listing _ _ entries) <- listingNow w
    unless (null entries) (replaceList park lists entries)
    updater w park lists listing

-- | The new ids are known here before the relay is told.
replaceList :: Park -> IORef IdLists -> [(ByteString, ParkSlot)] -> IO ()
replaceList park lists entries = do
    old <- readIORef lists
    let new = nextIdLists entries old
    writeIORef lists new
    when (listedIds new /= listedIds old) $ do
        sent <- setParkedIds park (listedIds new)
        unless sent (stopPark park)

events :: Worker -> Park -> IORef Bool -> IORef Bool -> IORef IdLists -> ParkEvents
events w park awaited parked lists = ParkEvents
    { peParked = do
        writeIORef parked True
        noteHealth cfg healthReached (reKey (wkRelay w))
        maybe (noteRelayReached cfg (reKey (wkRelay w))) (noteClaimProved cfg (reKey (wkRelay w))) (wkClaim w)
        askHelpersHourly (askBoth w park) (wkAsked w) awaited
    , peIncoming = \rid token -> tracked w $ readIORef lists >>= mapM_ (acceptJoin w token) . slotForId rid
    , peHelpers = takeAnswer awaited . noteHelpers cfg (wkRelay w)
    }
  where
    cfg = pxConfig (wkContext w)

-- | Ask this relay, and with it the standby.
askBoth :: Worker -> Park -> IO Bool
askBoth w park = do
    sent <- askHelpers park
    when sent $ void (forkIOWithUnmask (\unmask -> unmask (tracked w (askStandby w))))
    pure sent

-- | The standby is not waited at: a short connection under decoys asks it,
-- unless it is this worker's relay.
askStandby :: Worker -> IO ()
askStandby w = standbyRelay cfg >>= mapM_ (askStandbyAt cfg) . mfilter ((/= reKey (wkRelay w)) . reKey)
  where
    cfg = pxConfig (wkContext w)

-- | Ask the standby once, and note whether it answered.
askStandbyAt :: AppConfig -> RelayEntry -> IO ()
askStandbyAt cfg relay = do
    fresh <- genNodeIdentity
    ids <- mapM (const (randomBytes 32)) [1 .. paddedSlotCount 0]
    answered <- newIORef False
    mask $ \restore -> restore (openPark relay (niSecret fresh, niPublic fresh) ids) >>= \case
        Left e -> do
            logEvent cfg "relay.standby.failed" [("reason", show e)]
            standbyFailed cfg relay e
        Right park -> do
            ended <- restore (timeout standbyAskUs (runPark park defaultParkTiming (answers answered park)))
                `finally` stopPark park
            got <- readIORef answered
            unless got $ standbyFailed cfg relay (fromMaybe (RelayUnreachable "no answer") ended)
  where
    answers answered park = ParkEvents
        { peParked = do
            writeIORef answered True
            noteRelayReached cfg (reKey relay)
            void (askHelpers park)
        , peIncoming = \_ _ -> pure ()
        , peHelpers = \entries -> noteHelpers cfg relay entries >> stopPark park
        }

-- | A refusal is an answer; a full relay is none.
standbyFailed :: AppConfig -> RelayEntry -> RelayError -> IO ()
standbyFailed cfg relay e
    | e == RelayRefusedWith RefuseQuota = noteRelayFailed cfg (reKey relay) (RelayUnreachable "relay full")
    | countsAsFailure e = noteRelayFailed cfg (reKey relay) e
    | otherwise = noteRelayReached cfg (reKey relay)

standbyAskUs :: Int
standbyAskUs = 30 * 1000000

-- | PARKED comes with each new list and each new connection; the relay is
-- asked at most hourly, over all of the worker's connections.  @awaited@ is
-- set before the question is sent, so that a quick answer is not lost.
askHelpersHourly :: IO Bool -> IORef (Maybe Double) -> IORef Bool -> IO ()
askHelpersHourly ask asked awaited = do
    now <- getMonotonicTime
    before <- readIORef asked
    when (maybe True (\t -> now - t >= 3600) before) $ do
        writeIORef awaited True
        sent <- ask
        if sent then writeIORef asked (Just now) else writeIORef awaited False

-- | Run @note@ for one answer per question: a relay may send HELPERS_ARE
-- unasked and often, and each could cost a write of the store.
takeAnswer :: IORef Bool -> IO () -> IO ()
takeAnswer awaited note = do
    due <- atomicModifyIORef' awaited (\due -> (False, due))
    when due note

-- | Run @act@ as one of the worker's accepting threads, so that stopping the
-- worker (a lock, Quit, a relay no longer used) ends it; not at all once
-- the worker ended.  Losing the parked connection does not end it.
tracked :: Worker -> IO () -> IO ()
tracked w act = mask $ \restore -> do
    me <- myThreadId
    entered <- atomically $ readTVar (wkHandlers w) >>= \held -> do
        writeTVar (wkHandlers w) (Set.insert me <$> held)
        pure (not (isNothing held))
    when entered $
        restore act `finally` atomically (modifyTVar' (wkHandlers w) (fmap (Set.delete me)))

endHandlers :: Worker -> IO ()
endHandlers w = do
    held <- atomically $ readTVar (wkHandlers w) <* writeTVar (wkHandlers w) Nothing
    mapM_ (killAll . Set.toList) held

-- | Open the second connection and run the handshake here, in the thread
-- whose place bounds unanswered handshakes.  Registration sends to the peer
-- and so may wait as long as the session lasts: it gets its own thread.
acceptJoin :: Worker -> ByteString -> ParkSlot -> IO ()
acceptJoin w token slot = relayAccept (wkRelay w) token >>= \case
    Left e -> logEvent (pxConfig (wkContext w)) "relay.accept.failed" [("reason", show e)]
    Right t -> ignoreStale $ do
        register <- handshakeSlot (wkContext w) slot t `onException` anyClose t
        void (forkIOWithUnmask (\unmask -> unmask (ignoreStale register)))

------------------------------------------------------------------------
-- A joined circuit
------------------------------------------------------------------------

-- | Work of a lock generation that is over ends without a word.
ignoreStale :: IO () -> IO ()
ignoreStale act = act `catch` \(e :: SomeException) -> unless (isStaleWork e) (throwIO e)

-- | The responder handshake for the slot that was joined; returns what
-- registers the session or request.
handshakeSlot :: ParkContext -> ParkSlot -> AnyTransport -> IO (IO ())
handshakeSlot ctx (ParkContact c) t = acceptContact ctx c t
handshakeSlot ctx (ParkCard token _) t = acceptCard ctx token t

refuseRelayed :: ParkContext -> AnyTransport -> String -> IO ()
refuseRelayed ctx t why = do
    logEvent (pxConfig ctx) "relay.inbound.refused" [("reason", why)]
    lcOnStatus (pxCallbacks ctx) (relayRefusedStatus why)
    void (try (anyClose t) :: IO (Either SomeException ()))

-- | What the status says of a refused relayed connection; our own decision
-- is not shown as an error.
relayRefusedStatus :: String -> String
relayRefusedStatus why
    | untrustedRefusal `isInfixOf` why =
        "Refused a connection: no chat (blocked or not allowed)."
    | otherwise = "Forwarded connection refused: " ++ why

-- | 'try' that lets the stopping of this thread go on; a time limit that ran
-- out is still a failure of the handshake.
tryFailure :: IO a -> IO (Either SomeException a)
tryFailure = tryJust (\e -> case fromException e of
    Just (_ :: AsyncException) -> Nothing
    Nothing -> Just e)

-- | A contact's slot: only this contact's knock opens it, whatever the stop.
-- A handshake that spans a lock registers nothing.
acceptContact :: ParkContext -> StoredContact -> AnyTransport -> IO (IO ())
acceptContact ctx c t = do
    let cfg = pxConfig ctx
        ik = pxIdentity ctx
    policy0 <- knockPolicyFor cfg ik True
    let policy = policy0 { kpEntries = maybe [] pure <$> contactKnockEntry cfg ik c }
    r <- timeout (pxHandshakeUs ctx)
        (tryFailure (handshakeResponderWith t ik policy (\p -> pure (constantEq (ipX25519 p) (scX25519Public c)))))
    case r of
        Nothing -> pure () <$ refuseRelayed ctx t "handshake timeout"
        Just (Left (e :: SomeException)) -> pure () <$ refuseRelayed ctx t (show e)
        Just (Right session) -> pure (registerContact ctx c t session)

registerContact :: ParkContext -> StoredContact -> AnyTransport -> ChatSession -> IO ()
registerContact ctx c t session = do
    let cfg = pxConfig ctx
        name = fromMaybe (shortFingerprint (scFingerprint c)) (scName c)
        Fingerprint fpb = scFingerprint c
        cbs = pxCallbacks ctx
    refuseStale cfg (pxGeneration ctx) t
    sid <- lcAddSession cbs cfg t session name (Just fpb)
    -- As an inbound direct session.
    lcOnNewSession cbs sid
    who <- contactLabelNow cfg (scFingerprint c)
    lcOnStatus cbs ("Session #" ++ show sid ++ " with " ++ who ++ " (relayed)")

-- | A card's slot: the responder handshake under the knock of that card
-- alone while it is live; for a used card under the pair knock of the
-- contact still to confirm.  Then the listener's own decision on the peer
-- that knocked: a blocked key is refused, a contact becomes a session,
-- anything else is a request when requests are set to card, and refused
-- otherwise.
acceptCard :: ParkContext -> ByteString -> AnyTransport -> IO (IO ())
acceptCard ctx token t = do
    let cfg = pxConfig ctx
        ik = pxIdentity ctx
    -- Once the card ended, the circuit meets no entry and is refused before
    -- a byte is sent.
    entries <- cardSlotEntries cfg ik token
    policy0 <- knockPolicyFor cfg ik True
    let policy = policy0 { kpEntries = pure entries }
    peerRef <- newIORef Nothing
    decisionRef <- newIORef RefuseInbound
    r <- timeout (pxHandshakeUs ctx) $ tryFailure $ handshakeResponderWith t ik policy $ \p -> do
        writeIORef peerRef (Just (ipX25519 p))
        d <- inboundDecision cfg (pxCallbacks ctx) p
        writeIORef decisionRef d
        pure (d /= RefuseInbound)
    case r of
        Nothing -> pure () <$ refuseRelayed ctx t "handshake timeout"
        Just (Left (e :: SomeException)) -> pure () <$ refuseRelayed ctx t (show e)
        Just (Right session) -> do
            d <- readIORef decisionRef
            key <- readIORef peerRef
            pure (registerCard ctx t d key session)

-- | Register a card's circuit as the listener registers; nothing across a lock.
registerCard :: ParkContext -> AnyTransport -> InboundDecision -> Maybe ByteString -> ChatSession -> IO ()
registerCard ctx t d key session = do
    let cfg = pxConfig ctx
        cbs = pxCallbacks ctx
    refuseStale cfg (pxGeneration ctx) t
    case d of
        AcceptRequest p -> registerRequestInbound cfg cbs t session p
        AcceptInvited p -> registerInvitedInbound cfg cbs t session p
        -- Our own identity through a circuit: nothing registers.
        CompleteAndClose -> void (try (anyClose t) :: IO (Either SomeException ()))
        _ -> registerInboundPeer cfg cbs 0 t key session
