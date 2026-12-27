-- SPDX-License-Identifier: Apache-2.0
-- | Relays in the client (T04 package 1, item 3; doc/recovery/LIVE-RELAY.md).
--
-- * Parking: for every relay we use (configured in the @relays@ option, or
--   offered by a verified contact) and every verified contact whose
--   contact gave us a slot, one worker keeps a reservation under the
--   slot's rendezvous id, parks again at each epoch, and accepts a joined
--   circuit only from that contact's key.  At a contact's relay we park
--   with our identity key so the relay recognises its contact; elsewhere
--   with a fresh key.
-- * The card's slot (A5, 2026-12-19; doc/recovery/CONTACT-CARD.md section
--   3): with requests set to card and a card made, one more reservation
--   per relay the user configured (never one a contact offered: it would
--   see our identity and card holders joining it), under the card reach
--   capability's rendezvous id, counted in the padding.  A joined circuit
--   is the responder handshake under the card's knock alone, then the
--   listener's own decision ('UmbraVox.Network.Listener.inboundDecision'):
--   a blocked key refused, a contact a session, otherwise a request when
--   requests are set to card, else refused.
-- * Joining: 'joinViaRelays' reaches a contact through the relays its
--   presence names, with the pinned handshake; 'joinCardViaRelays' joins
--   the card's slot and knocks with the card, pinned to the card's keys.
-- * Relaying for contacts (the @relay_for_contacts = <port>@ option): a relay
--   that parks only for our verified contacts' keys, offered to them in our
--   encrypted presence.
--
-- Nothing runs unless the user configured a relay or relaying for contacts,
-- and nothing is published that the presence settings would not publish.
module UmbraVox.TUI.RuntimeRelay
    ( relayHints
    , publishThroughRelays
    , ensureRelayRuntime
    , restartRelayRuntime
    , stopRelayRuntime
      -- ^ lives in "UmbraVox.App.Shutdown" since WF-09 (re-exported)
    , joinViaRelays
    , joinViaRelaysNoting
    , joinCardViaRelays
    , joinCardViaRelaysAs
    , recordRelayOffers
    , applyRelaySetting
    , applyContactRelayPort
    , nudgeRelayRuntime
    , paddedSlotCount
    , parkRetryDelayUs
    , ParkSlot(..)
    , cardParkInputs
    , tuiCallbacks
    , tuiCallbacksSince
    , relayRefusedStatus
    ) where

import UmbraVox.App.SessionTrust (contactLabelNow)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (SomeException, catch, displayException, throwIO, try)
import Control.Monad (forM_, forever, unless, void, when)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, isInfixOf)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64, Word8)
import System.Timeout (timeout)

import UmbraVox.App.Relays (hasRelay, usableRelays)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.TUI.RuntimeBootstrap (noticeExpiry)
import UmbraVox.App.Shutdown
    (epochCurrent, epochIdentity, isStaleWork, networkEpoch, refuseStale, stopRelayRuntime)
import UmbraVox.App.Switches (maxConfiguredRelays, storeRelays, withSaveNote)
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Identity.Card (ContactCard(..))
import UmbraVox.App.CardUse (cardParks)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), shortFingerprint)
import UmbraVox.Identity.Store
    (ContactState(..), StoredContact(..), identityStoreContacts, storedAccepted)
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.Listener (InboundDecision(..), ListenerCallbacks(..), inboundDecision, registerInboundPeer
    , registerRequestInbound)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.PresenceHint (PresenceHint(..))
import UmbraVox.Network.TransportClass (AnyTransport, anyClose)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.App.KnockKeys (cardSlotEntries, contactKnockEntry, knockPolicyFor, knockTargetFor)
import UmbraVox.Protocol.Handshake
    ( InboundPeer(..), KnockPolicy(..), KnockTarget(..), handshakeInitiatorPinned
    , closedUnanswered, handshakeInitiatorTo, handshakeResponderWith, untrustedRefusal )
import UmbraVox.TUI.Draft (announceSession)
import UmbraVox.TUI.Actions.Session (addSessionSince, sendRelayNotice)
import UmbraVox.TUI.Requests (registerRequestSince)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types

emitStatus :: AppState -> String -> IO ()
emitStatus st msg = applyRuntimeEvents st [EventSetStatus msg]

-- | The listener's callbacks in the TUI: a status is shown and a session
--   selected only while the lock generation of the listener is current; a
--   handshake thread that finishes after a lock (also after the unlock)
--   shows nothing, selects nothing and registers nothing (WF-09;
--   'refuseStale').  The relayed card slot registers through the same
--   callbacks (A5, 2026-12-19).  Lives here since A5 (it was in
--   "UmbraVox.TUI.RuntimeNetwork", which imports this module).
tuiCallbacks :: AppState -> IO ListenerCallbacks
tuiCallbacks st = (`tuiCallbacksSince` st) <$> networkEpoch (asConfig st)

-- | 'tuiCallbacks' for work that began under generation @g@.
tuiCallbacksSince :: Int -> AppState -> ListenerCallbacks
tuiCallbacksSince g st = ListenerCallbacks
    { lcOnStatus     = \m -> whenCurrent (emitStatus st m)
    , lcOnNewSession = whenCurrent . announceSession st Nothing
    , lcAddSession   = \c t s n fp -> stale t >> addSessionSince g c t s n fp
    , lcAddRequest   = \c t s n mk -> stale t >> registerRequestSince g c t s n mk
    }
  where
    cfg = asConfig st
    whenCurrent act = do
        ok <- epochCurrent cfg g
        when ok act
    stale t = refuseStale cfg g t >> pure ()

-- | Bound on the chat handshake through a circuit: a relay or peer that
-- stalls must not hold the client (or a parking worker) forever.
relayHandshakeTimeoutUs :: Int
relayHandshakeTimeoutUs = 30 * 1000000

fpBytes :: Fingerprint -> ByteString
fpBytes (Fingerprint b) = b

nowSeconds :: IO Word64
nowSeconds = floor <$> getPOSIXTime

-- | The relay hints our presence carries: every relay we park at, and our
-- relay for contacts when it runs.
relayHints :: AppConfig -> IO [PresenceHint]
relayHints cfg = do
    relays <- parkingRelays cfg
    mOwn <- readIORef (cfgContactRelay cfg)
    pure (map (ViaRelay . fst) relays ++ maybe [] (\(_, e) -> [RelayOffer e]) mOwn)

-- | Relays to park at, with whether each is a contact's (park with our
-- identity key) or configured (park with a fresh key).
parkingRelays :: AppConfig -> IO [(RelayEntry, Bool)]
parkingRelays cfg = do
    configured <- usableRelays cfg
    offers <- Map.elems <$> readIORef (cfgRelayOffers cfg)
    let fromOffers = [ (e, True) | e <- offers, reKey e `notElem` map reKey configured ]
    pure ([ (e, False) | e <- configured ] ++ fromOffers)

-- | Give an own record that this node could not publish to a relay the user
-- configured (never one a contact offered, nor one a card names), with a
-- fresh key: True when one accepted it.  Nothing is sent when offline,
-- locked (or locked since generation @g@), relay-only (nothing is published
-- then), with the direct-only path (no relay is used) or once the DHT service
-- that held the record stopped (@running@).  All of it is asked again before
-- each connect and before the record is sent.
publishThroughRelays :: AppConfig -> Int -> IO Bool -> ByteString -> IO Bool
publishThroughRelays cfg g running value = do
    relays <- usableRelays cfg
    go relays
  where
    allowed = do
        offline <- readIORef (cfgOffline cfg)
        locked <- readIORef (cfgLocked cfg)
        relayOnly <- readIORef (cfgRelayOnly cfg)
        path <- readIORef (cfgPathMode cfg)
        current <- epochCurrent cfg g
        alive <- running
        pure (alive && current && not offline && not locked && not relayOnly && path /= DirectOnly)
    go [] = pure False
    go (entry : rest) = do
        ok <- allowed
        if not ok then pure False else do
            fresh <- genNodeIdentity
            r <- trySync (relayPublish entry (niSecret fresh, niPublic fresh) value allowed)
            case r of
                Right (Right ()) -> do
                    logEvent cfg "relay.publish.accepted" []
                    pure True
                Right (Left e) -> failed (show e) >> go rest
                Left e -> failed (displayException e) >> go rest
    failed why = logEvent cfg "relay.publish.failed" [("reason", why)]

-- | Remember the relays verified contacts offer us (from their presence);
-- an offer from anyone else is ignored.
recordRelayOffers :: AppConfig -> StoredContact -> [PresenceHint] -> IO ()
recordRelayOffers cfg c hints
    | not (scVerified c) = pure ()
    | otherwise = case [ e | RelayOffer e <- hints ] of
        (e : _) -> atomicModifyIORef' (cfgRelayOffers cfg) (\m -> (Map.insert (scEd25519Public c) e m, ()))
        [] -> atomicModifyIORef' (cfgRelayOffers cfg) (\m -> (Map.delete (scEd25519Public c) m, ()))

-- | Start the relay runtime when the user configured a relay or relaying
-- for contacts: our relay for contacts, and the loop that keeps one
-- parking worker per (relay, contact slot).  Idempotent.
ensureRelayRuntime :: AppState -> IdentityKey -> IO ()
ensureRelayRuntime st handed = do
    let cfg = asConfig st
    -- The loop, its workers and what they accept keep this pair; a lock or
    -- an identity reset starts them again.
    (g, ik) <- epochIdentity cfg handed
    listed <- hasRelay cfg
    mPort <- readIORef (cfgContactRelayPort cfg)
    running <- readIORef (cfgRelayThread cfg)
    case running of
        Just _ -> pure ()
        Nothing -> unless (not listed && mPort == Nothing) $ do
            mapM_ (startContactRelay st) mPort
            -- Every 60 s, or at once when nudged (a contact changed).
            nudge <- newEmptyMVar
            -- An expiry is said here too: with discovery off no watcher runs.
            let say = nowSeconds >>= noticeExpiry cfg
                    >>= mapM_ (\m -> applyRuntimeEvents st [EventSetStatus m])
            tid <- forkIO (forever (say >> reconcile st g ik
                >> void (timeout (60 * 1000000) (takeMVar nudge))))
            writeIORef (cfgRelayThread cfg) (Just (tid, nudge))

-- | Re-plan the parking at once (security review 2026-12-17, F8): a
-- setting change takes effect now, not at the next minute; turning
-- relay-only on stops parking at relays contacts offered.
nudgeRelayRuntime :: AppConfig -> IO ()
nudgeRelayRuntime cfg = readIORef (cfgRelayThread cfg) >>= mapM_ (\(_, n) -> void (tryPutMVar n ()))

-- | Settings: the relays to use, as comma-separated entries; empty clears
-- them.  All or nothing: one malformed entry changes nothing.
applyRelaySetting :: AppState -> IdentityKey -> String -> IO ()
applyRelaySetting st ik raw = do
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    case traverse parseRelayEntry specs of
        Nothing -> emitStatus st "Invalid relay entry (host:port#key, 64 hex digits); nothing changed"
        Just entries
            | length entries > maxConfiguredRelays -> emitStatus st
                ("At most " ++ show maxConfiguredRelays ++ " relays; nothing changed")
            -- Security review 2026-12-17, M5: relay-only reaches contacts
            -- only through a relay, so its last relay stays.
            | null entries && relayOnly -> emitStatus st
                ("Relay-only needs a relay: keep at least one; nothing changed")
            | otherwise -> applyEntries entries
  where
    applyEntries entries = do
            writeIORef (cfgRelayEntries (asConfig st)) entries
            saved <- storeRelays (asConfig st) entries
            restartRelayRuntime st ik
            -- Tell every contact with an open session (T04 item 5B).
            peers <- Map.keys <$> readIORef (cfgSessionPeers (asConfig st))
            mapM_ (sendRelayNotice (asConfig st)) peers
            logEvent (asConfig st) "settings.relays" [("count", show (length entries))]
            emitStatus st (withSaveNote saved (show (length entries) ++ " relay(s) configured and applied"))
    specs = filter (not . null) (map trim (splitOn raw))
    splitOn str = case break (== ',') str of
        (a, ',' : rest) -> a : splitOn rest
        (a, _) -> [a]
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Settings: the port of our relay for contacts; empty or "off" turns it
-- off.
applyContactRelayPort :: AppState -> IdentityKey -> String -> IO ()
applyContactRelayPort st ik raw =
    case parsed of
        Nothing -> emitStatus st "Invalid port (1-65535, or empty for off); nothing changed"
        Just mPort -> do
            writeIORef (cfgContactRelayPort (asConfig st)) mPort
            restartRelayRuntime st ik
            logEvent (asConfig st) "settings.relay_for_contacts" [("port", maybe "off" show mPort)]
            case mPort of
                Nothing -> emitStatus st "Relay for contacts off"
                Just _ -> do
                    mOwn <- readIORef (cfgContactRelay (asConfig st))
                    case mOwn of
                        Just (_, entry) -> emitStatus st
                            ("Relay for contacts on " ++ renderRelayEntry entry)
                        -- It did not start (startContactRelay said why): the
                        -- setting must not show a relay that is not running.
                        Nothing -> writeIORef (cfgContactRelayPort (asConfig st)) Nothing
  where
    v = filter (not . isSpace) raw
    parsed
        | null v || v == "off" = Just Nothing
        | [(n, "")] <- reads v, n >= 1, n <= (65535 :: Int) = Just (Just n)
        | otherwise = Nothing

restartRelayRuntime :: AppState -> IdentityKey -> IO ()
restartRelayRuntime st ik = do
    _ <- stopRelayRuntime (asConfig st)
    ensureRelayRuntime st ik

-- 'stopRelayRuntime' lives in "UmbraVox.App.Shutdown" since WF-09 (the
-- lock and Quit stop the relays through it); re-exported above.

-- | Our relay for contacts: parks only for verified contacts' keys, read
-- at each request.  Offered with the first advertised host; without one it
-- runs but is not offered (nobody could reach it).
startContactRelay :: AppState -> Int -> IO ()
startContactRelay st port = do
    let cfg = asConfig st
    ident <- genNodeIdentity
    rs <- newRelayServer ident (RelayForKeys (isVerifiedContactKey cfg)) defaultRelayLimits
    r <- startRelayService rs port
    advertised <- readIORef (cfgAdvertisedEndpoints cfg)
    case r of
        Left e -> do
            logEvent cfg "relay.contacts.failed" [("reason", e)]
            emitStatus st ("Relay for contacts did not start: " ++ e)
        Right svc -> do
            case advertised of
                (ep : _) -> do
                    let entry = RelayEntry (invHost ep) port (niPublic ident)
                    writeIORef (cfgContactRelay cfg) (Just (svc, entry))
                    logEvent cfg "relay.contacts.started" [("entry", renderRelayEntry entry)]
                [] -> do
                    stopRelayService svc
                    emitStatus st "Relay for contacts needs an advertised endpoint"

isVerifiedContactKey :: AppConfig -> ByteString -> IO Bool
isVerifiedContactKey cfg key = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure False
        Just store -> do
            contacts <- identityStoreContacts store
            pure (any (\c -> scVerified c && constantEq key (scX25519Public c)) contacts)

-- | What is parked at a relay: a contact's slot, or the card's slot.
data ParkSlot
    = ParkContact StoredContact
    | ParkCard !ByteString !ByteString   -- ^ the card's token and its slot capability

slotCapability :: ParkSlot -> ByteString
slotCapability (ParkContact c) = scCapability c
slotCapability (ParkCard _ cap) = cap

-- | The first of the card slots ('UmbraVox.App.CardUse.cardParks': one per
-- live card when the user takes card requests, the general card's first).
-- 'Nothing' with none (the user's setting, not an event).  Offline, locked
-- and direct-only park nowhere, as for contacts ('reconcile').
cardParkInputs :: AppConfig -> IdentityKey -> IO (Maybe (ByteString, ByteString))
cardParkInputs cfg ik = listToMaybe <$> cardParks cfg (ikX25519Public ik)

-- | One reconciliation: a worker for every (relay, slot), where a slot is
-- a verified contact's or a live card's; none for anything else.
reconcile :: AppState -> Int -> IdentityKey -> IO ()
reconcile st g ik = do
    let cfg = asConfig st
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreContacts mStore
    mode <- currentReachMode cfg
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    path <- readIORef (cfgPathMode cfg)
    -- Relay-only (Penumbra) parks only at relays the user configured: a
    -- relay a contact runs would show that contact our address.  Offline
    -- and locked park nowhere (WF-09); direct only parks nowhere outside
    -- relay-only (owner decision 2026-12-18; relay-only is relays only
    -- whatever the path setting).
    let parkNowhere = offline || locked || (path == DirectOnly && mode /= Penumbra)
    relays <- if parkNowhere then pure []
        else filter (\(_, viaOffer) -> mode /= Penumbra || not viaOffer) <$> parkingRelays cfg
    -- Finding (privacy review 2026-12-17, F9): one reservation per contact
    --   at each relay, so a relay counted the user's contacts.
    -- Fix: the slots at each relay are padded with decoys (random
    --   capabilities, this run only; nobody can join them) to the fixed
    --   count 'relayPadStep' (owner decision 2026-12-18); more contacts
    --   than that give the next multiple of it; none without a contact.
    -- Verified: relay-runtime (16 reservations for one contact).
    -- Accepted contacts holding a capability (MVP-S06/S07: accepted,
    -- verified or not; a pending row never parks, finding WF-03).
    -- The card's slot counts as one (A5, 2026-12-19): a user with no
    -- contact and a card parks the padded 16 too, so the count still
    -- tells nothing; it parks only at relays the user configured (never
    -- one a contact offered: that contact would see card holders join it,
    -- and we park there with our identity key).
    cardSlots <- map (uncurry ParkCard) <$> cardParks cfg (ikX25519Public ik)
    let real = [ c | c <- contacts, storedAccepted c, BS.length (scCapability c) == 32 ]
        nReal = length real
        nCard = length cardSlots
        padded = paddedSlotCount (nReal + nCard)
    decoys <- relayDecoys cfg (padded - nReal)
    -- At a contact's relay a decoy takes the card slot's place, so the
    -- count of reservations is the same at every relay.
    let slotsAt viaOffer =
            map ParkContact (real ++ take (padded - nReal - (if viaOffer then 0 else nCard)) decoys)
            ++ (if viaOffer then [] else cardSlots)
    let wanted = Map.fromList
            [ ((reKey e, slotCapability s), (e, viaOffer, s))
            | (e, viaOffer) <- relays
            , s <- slotsAt viaOffer ]
    current <- readIORef (cfgRelayParked cfg)
    forM_ (Map.toList (Map.difference current wanted)) $ \(k, tid) -> do
        killThread tid
        modifyIORef' (cfgRelayParked cfg) (Map.delete k)
    forM_ (Map.toList (Map.difference wanted current)) $ \(k, (e, viaOffer, s)) -> do
        tid <- forkIO (parkWorker st g ik e viaOffer s)
        modifyIORef' (cfgRelayParked cfg) (Map.insert k tid)

-- | The fixed number of reservations at one relay (F9).  A relay holds up
-- to 256 connections of one address (WF-05, "Limits" in LIVE-RELAY.md): 16
-- users of one step behind one NAT.
relayPadStep :: Int
relayPadStep = 16

-- | The number of slots parked at a relay for @n@ contacts: @n@ rounded up
-- to a multiple of 'relayPadStep'; nothing without a contact.
paddedSlotCount :: Int -> Int
paddedSlotCount n
    | n <= 0 = 0
    | otherwise = ((n + relayPadStep - 1) `div` relayPadStep) * relayPadStep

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

-- | Keep one reservation for a slot (a contact's, or the card's) at one
-- relay; a joined circuit is accepted for that slot only.
parkWorker :: AppState -> Int -> IdentityKey -> RelayEntry -> Bool -> ParkSlot -> IO ()
parkWorker st g ik relay viaOffer slot = go 0
  where
    -- @failed@ counts the refusals and failures since the last reservation.
    go :: Int -> IO ()
    go failed = do
        now <- nowSeconds
        let epoch = relayEpoch now
            secondsLeft = (epoch + 1) * relayEpochSeconds - now
        mRid <- deriveRid (slotCapability slot) (reKey relay) epoch
        keys <- if viaOffer
            then (,) <$> toByteString (ikX25519Secret ik) <*> pure (ikX25519Public ik)
            else (\i -> (niSecret i, niPublic i)) <$> genNodeIdentity
        case mRid of
            Nothing -> threadDelay (3600 * 1000000) >> go failed
            Just rid -> relayReserve relay keys rid >>= \r -> case r of
                Left e -> do
                    logEvent (asConfig st) "relay.park.failed" [("reason", show e)]
                    jitter <- randomBytes 1
                    threadDelay (parkRetryDelayUs failed (BS.head jitter))
                    go (failed + 1)
                Right rv -> do
                    held secondsLeft rv
                    go 0
    held secondsLeft rv = do
        m <- timeout (fromIntegral secondsLeft * 1000000) (awaitCircuit rv)
        case m of
            Nothing -> cancelReservation rv
            Just Nothing -> threadDelay (5 * 1000000)
            Just (Just t) -> void (forkIO (acceptRelayed st g ik slot t))

-- | The wait before parking again after @failed@ earlier failures: 2 s,
-- doubling to 60 s, spread by @jitter@ over half to one and a half times
-- that, so the workers of clients behind one address do not retry together.
parkRetryDelayUs :: Int -> Word8 -> Int
parkRetryDelayUs failed jitter = base `div` 2 + base * fromIntegral jitter `div` 255
  where
    base = min 60 (2 * 2 ^ min 5 (max 0 failed)) * 1000000

-- | A joined circuit: the responder handshake for the slot it joined.
acceptRelayed :: AppState -> Int -> IdentityKey -> ParkSlot -> AnyTransport -> IO ()
acceptRelayed st g ik slot t = accept `catch` \(e :: SomeException) -> unless (isStaleWork e) (throwIO e)
  where
    accept = case slot of
        ParkContact c -> acceptContactRelayed st g ik c t
        ParkCard token _ -> acceptCardRelayed st g ik token t

-- | A contact's slot: the circuit is for this contact's slot, so only its
-- knock opens it, whatever the stop.  A handshake that spans a lock
-- registers nothing (WF-09).  @g@ was read before @ik@.
acceptContactRelayed :: AppState -> Int -> IdentityKey -> StoredContact -> AnyTransport -> IO ()
acceptContactRelayed st g ik c t = do
    policy0 <- knockPolicyFor (asConfig st) ik True
    let policy = policy0 { kpEntries = maybe [] pure <$> contactKnockEntry (asConfig st) ik c }
    r <- timeout relayHandshakeTimeoutUs
        (try (handshakeResponderWith t ik policy (\p -> pure (constantEq (ipX25519 p) (scX25519Public c)))))
    case r of
        Nothing -> refused "handshake timeout"
        Just (Left (e :: SomeException)) -> refused (show e)
        Just (Right session) -> do
            let name = fromMaybe (shortFingerprint (scFingerprint c)) (scName c)
            refuseStale (asConfig st) g t
            sid <- addSessionSince g (asConfig st) t session name (Just (fpBytes (scFingerprint c)))
            -- As an inbound direct session (the listener's lcOnNewSession).
            announceSession st Nothing sid
            who <- contactLabelNow (asConfig st) (scFingerprint c)
            emitStatus st ("Session #" ++ show sid ++ " with " ++ who ++ " (relayed)")
  where
    refused why = do
        logEvent (asConfig st) "relay.inbound.refused" [("reason", why)]
        emitStatus st (relayRefusedStatus why)
        void (try (anyClose t) :: IO (Either SomeException ()))

-- | A card's slot (A5, 2026-12-19): the responder handshake under the
-- knock of that slot's card alone, while it is live; for a used card under
-- the pair knock of the contact still to confirm
-- ('UmbraVox.App.KnockKeys.cardSlotEntries'; a circuit that joined the slot
-- of a card ended since is refused), then the listener's own
-- decision on the peer that knocked
-- ('UmbraVox.Network.Listener.inboundDecision', taken after message 3 and
-- before the PQXDH work): a blocked key is refused, a contact becomes a
-- session, anything else is a request when requests are set to card, and
-- refused otherwise.  Registered as the listener registers it, with its
-- callbacks; nothing registers across a lock.
acceptCardRelayed :: AppState -> Int -> IdentityKey -> ByteString -> AnyTransport -> IO ()
acceptCardRelayed st g ik token t = do
    let cfg = asConfig st
        cbs = tuiCallbacksSince g st
    -- Only this card's knock opens its slot: once the card ended, the
    -- circuit meets no entry and is refused before a byte is sent.
    entries <- cardSlotEntries cfg ik token
    policy0 <- knockPolicyFor cfg ik True
    let policy = policy0 { kpEntries = pure entries }
    peerRef <- newIORef Nothing
    decisionRef <- newIORef RefuseInbound
    r <- timeout relayHandshakeTimeoutUs $ try $ handshakeResponderWith t ik policy $ \p -> do
        writeIORef peerRef (Just (ipX25519 p))
        d <- inboundDecision cfg cbs p
        writeIORef decisionRef d
        pure (d /= RefuseInbound)
    case r of
        Nothing -> refused "handshake timeout"
        Just (Left (e :: SomeException)) -> refused (show e)
        Just (Right session) -> do
            d <- readIORef decisionRef
            case d of
                AcceptRequest p -> refuseStale cfg g t >> registerRequestInbound cfg cbs t session p
                -- Our own identity through a circuit: nothing registers
                -- (the listener's rule, WF-08); the circuit closes.
                CompleteAndClose -> refuseStale cfg g t
                    >> void (try (anyClose t) :: IO (Either SomeException ()))
                _ -> refuseStale cfg g t
                    >> (readIORef peerRef >>= \k -> registerInboundPeer cfg cbs 0 t k session)
  where
    refused why = do
        logEvent (asConfig st) "relay.inbound.refused" [("reason", why)]
        emitStatus st (relayRefusedStatus why)
        void (try (anyClose t) :: IO (Either SomeException ()))

-- | What the status says of a refused relayed connection; our own
-- decision is not shown as an error.
relayRefusedStatus :: String -> String
relayRefusedStatus why
    | untrustedRefusal `isInfixOf` why =
        "Refused a connection: no chat (blocked or not allowed)."
    | otherwise = "Forwarded connection refused: " ++ why

-- | Reach a contact through the relays its presence names: for each relay
-- the slot's id of the current, next and previous epoch, then the pinned
-- handshake with the contact's knock.  'Right' names the relay used.
joinViaRelays :: AppState -> IdentityKey -> Fingerprint -> ByteString -> [RelayEntry]
              -> IO (Either String String)
joinViaRelays st handed fp cap relays = do
    (g, ik) <- epochIdentity (asConfig st) handed
    fmap fst <$> joinViaRelaysNoting (\_ -> pure ()) st g ik fp cap relays

-- | 'joinViaRelays', telling @note@ of each handshake that failed (the
-- relay loop keeps only its text).
joinViaRelaysNoting :: (SomeException -> IO ()) -> AppState -> Int -> IdentityKey -> Fingerprint -> ByteString
                    -> [RelayEntry] -> IO (Either String (String, SessionId))
joinViaRelaysNoting note st g ik fp cap relays = do
    let cfg = asConfig st
        Fingerprint fpb = fp
    -- The contact's knock (version 3); pinned with a random knock when the
    -- fingerprint is not in the store (the responder then refuses it).
    mTarget <- knockTargetFor cfg fp
    let handshake t = maybe (handshakeInitiatorPinned t ik (Just fp)) (handshakeInitiatorTo t ik) mTarget
    r <- joinSlot cfg cap relays (noting note handshake)
    case r of
        Left why -> pure (Left why)
        Right (t, session, lbl) -> do
            refuseStale cfg g t
            sid <- addSessionSince g cfg t session lbl (Just fpb)
            pure (Right (lbl, sid))

-- | Reach the owner of a contact card through a relay (A5, 2026-12-19):
-- join the card's slot ('UmbraVox.Network.CardReach.cardReachCapability'
-- as the slot capability) and knock with the card, pinned to the card's
-- keys; the owner sees a request.  The card's identity is the caller's to
-- store ('dialCard' stores it pending first).  'Right' names the relay and
-- the session.  Fails with the reasons of every relay tried.
joinCardViaRelays :: AppState -> Int -> IdentityKey -> ContactCard -> Fingerprint -> [RelayEntry]
                  -> (SomeException -> IO ()) -> IO (Either String (String, SessionId))
joinCardViaRelays = joinCardViaRelaysAs False

-- | 'joinCardViaRelays' for a requester who already waits (@again@): when
-- the card's knock gets no answer, the slot is joined once more with the
-- pair knock ('orPairKnock' on the direct path).
joinCardViaRelaysAs
    :: Bool -> AppState -> Int -> IdentityKey -> ContactCard -> Fingerprint -> [RelayEntry]
    -> (SomeException -> IO ()) -> IO (Either String (String, SessionId))
joinCardViaRelaysAs again st g ik card fp relays note = do
    let cfg = asConfig st
        Fingerprint fpb = fp
        target = KnockTarget { ktFingerprint = fp, ktX25519 = ccX25519Public card
                             , ktSalt = BS.empty, ktCardToken = ccToken card }
    mCap <- cardReachCapability (ccToken card) (ccX25519Public card)
    case mCap of
        Nothing -> pure (Left "bad contact card")
        Just cap -> do
            let join tg seen = joinSlot cfg cap relays (noting seen (\t -> handshakeInitiatorTo t ik tg))
            unanswered <- newIORef False
            first <- join target (\e -> when (closedUnanswered e) (writeIORef unanswered True) >> note e)
            silent <- readIORef unanswered
            r <- if again && silent
                then joinOnceParked pairParkTries (join target { ktCardToken = BS.empty }) note
                else pure first
            case r of
                Left why -> pure (Left why)
                Right (t, session, lbl) -> do
                    refuseStale cfg g t
                    sid <- addSessionSince g cfg t session lbl (Just fpb)
                    pure (Right (lbl, sid))

-- | A join that meets a slot just used may find it not parked again yet:
-- try again, a bounded number of times, while no handshake was reached.
joinOnceParked
    :: Int -> ((SomeException -> IO ()) -> IO (Either String a)) -> (SomeException -> IO ())
    -> IO (Either String a)
joinOnceParked tries join note = do
    reached <- newIORef False
    r <- join (\e -> writeIORef reached True >> note e)
    met <- readIORef reached
    case r of
        Left _ | not met && tries > 1 -> do
            threadDelay pairParkWaitUs
            joinOnceParked (tries - 1) join note
        _ -> pure r

pairParkTries, pairParkWaitUs :: Int
pairParkTries = 20
pairParkWaitUs = 500000

-- | A handshake whose failure is also told to @note@.
noting :: (SomeException -> IO ()) -> (AnyTransport -> IO ChatSession) -> AnyTransport -> IO ChatSession
noting note handshake t = handshake t `catch` \e -> note e >> throwIO e

-- | Join a slot at the relays that park it: for each relay in turn the
-- slot's id of the current, next and previous epoch, then the handshake
-- through the circuit (bounded).  'Left' names every failure; a circuit
-- whose handshake fails is closed.  Registration is the caller's.
joinSlot :: AppConfig -> ByteString -> [RelayEntry] -> (AnyTransport -> IO ChatSession)
         -> IO (Either String (AnyTransport, ChatSession, String))
joinSlot _ _ [] _ = pure (Left "no relay")
joinSlot cfg cap relays handshake = do
    offline <- readIORef (cfgOffline cfg)
    if offline then pure (Left "offline") else go relays []
  where
    -- Every relay in turn; the reasons of all failures are kept.
    go [] reasons = pure (Left (intercalate "; " (reverse reasons)))
    go (relay : rest) reasons = do
        now <- nowSeconds
        let e = relayEpoch now
        r <- joinOne relay [e, e + 1, e - 1]
        case r of
            Right x -> pure (Right x)
            Left why -> go rest ((renderRelayEntry relay ++ ": " ++ why) : reasons)

    joinOne relay = tryEpochs
      where
        tryEpochs [] = pure (Left "not parked at the relay")
        tryEpochs (ep : eps) = do
            mRid <- deriveRid cap (reKey relay) ep
            case mRid of
                Nothing -> pure (Left "bad slot")
                Just rid -> do
                    j <- relayJoin relay rid
                    case j of
                        Left (RelayRefusedWith RefuseUnavailable) -> tryEpochs eps
                        Left err -> pure (Left (show err))
                        Right t -> do
                            h <- timeout relayHandshakeTimeoutUs (try (handshake t))
                            case h of
                                Nothing -> closed t "handshake timeout"
                                Just (Left (ex :: SomeException)) -> closed t (show ex)
                                Just (Right session) ->
                                    pure (Right (t, session, "relay " ++ renderRelayEntry relay))
        closed t why = do
            void (try (anyClose t) :: IO (Either SomeException ()))
            pure (Left why)
