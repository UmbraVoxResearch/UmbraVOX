-- SPDX-License-Identifier: Apache-2.0
-- | Relays in the client (doc/recovery/LIVE-RELAY.md): the settings, their
-- texts and the callbacks of the interface.
--
-- * Waiting at relays for contacts and card holders: "UmbraVox.App.RelayPark".
-- * Joining through relays: "UmbraVox.App.RelayJoin".
-- * Relaying for contacts (the @relay_for_contacts = <port>@ option): a relay
--   that parks only for our verified contacts' keys, offered to them in our
--   encrypted presence.
--
-- Nothing runs unless a relay is configured, ticked or known (the own relay,
-- "UmbraVox.App.OwnRelay") or relaying for contacts is on, and nothing is
-- published that the presence settings would not publish.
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
    , cardParkInputs
    , tuiCallbacks
    , tuiCallbacksSince
    , relayRefusedStatus
    ) where

import Control.Concurrent.MVar (tryPutMVar)
import Control.Exception (SomeException, displayException)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import UmbraVox.App.RelayJoin (Joined, dialCardOwner, dialContact, relayHandshakeTimeoutUs)
import UmbraVox.App.RelayPark
    ( ParkContext(..), cardParkInputs, paddedSlotCount, parkRelays, parkRetryDelayUs
    , relayRefusedStatus, startParking )
import UmbraVox.App.Relays (relayInSight, usableRelays)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.TUI.RuntimeBootstrap (noticeExpiry)
import UmbraVox.App.Shutdown (epochCurrent, epochIdentity, networkEpoch, refuseStale, stopRelayRuntime)
import UmbraVox.App.Switches (maxConfiguredRelays, storeRelays, withSaveNote)
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Identity.Card (ContactCard)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..))
import UmbraVox.Identity.Store (StoredContact(..), identityStoreContacts)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.Listener (ListenerCallbacks(..))
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.PresenceHint (PresenceHint(..))
import UmbraVox.TUI.Draft (announceSession)
import UmbraVox.TUI.Actions.Session (addSessionSince, sendRelayNotice)
import UmbraVox.TUI.Requests (acceptRequest, registerRequestSince)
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
    , lcAcceptNow    = \c sid -> whenCurrent (acceptInvited c sid)
    }
  where
    cfg = asConfig st
    whenCurrent act = do
        ok <- epochCurrent cfg g
        when ok act
    stale t = refuseStale cfg g t >> pure ()
    -- Gone already: another knock used the card first and closed this one.
    acceptInvited c sid = do
        waiting <- Map.member sid <$> readIORef (cfgRequests c)
        when waiting $ acceptRequest c sid >>= \case
            Right _ -> emitStatus st "Your invitation was used: connected. Not verified yet"
            Left why -> emitStatus st ("Invitation not accepted: " ++ why)

nowSeconds :: IO Word64
nowSeconds = floor <$> getPOSIXTime

-- | The relay hints our presence carries: every relay we park at, and our
-- relay for contacts when it runs.
relayHints :: AppConfig -> IO [PresenceHint]
relayHints cfg = do
    relays <- parkRelays cfg
    mOwn <- readIORef (cfgContactRelay cfg)
    pure (map (ViaRelay . fst) relays ++ maybe [] (\(_, e) -> [RelayOffer e]) mOwn)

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

-- | Start the relay runtime when a relay is in sight ('relayInSight') or
-- relaying for contacts is on: our relay for contacts, and the parking at relays
-- ("UmbraVox.App.RelayPark").  Idempotent.
ensureRelayRuntime :: AppState -> IdentityKey -> IO ()
ensureRelayRuntime st handed = do
    let cfg = asConfig st
    -- The workers and what they accept keep this pair; a lock or an
    -- identity reset starts them again.
    (g, ik) <- epochIdentity cfg handed
    inSight <- relayInSight cfg
    mPort <- readIORef (cfgContactRelayPort cfg)
    running <- readIORef (cfgRelayThread cfg)
    case running of
        Just _ -> pure ()
        Nothing -> unless (not inSight && mPort == Nothing) $ do
            mapM_ (startContactRelay st) mPort
            -- An expiry is said here too: with discovery off no watcher runs.
            let say = nowSeconds >>= noticeExpiry cfg
                    >>= mapM_ (\m -> applyRuntimeEvents st [EventSetStatus m])
            startParking (ParkContext cfg ik g (tuiCallbacksSince g st) nowSeconds say relayHandshakeTimeoutUs)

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
    rs <- newRelayServer ident (RelayForKeys (isVerifiedContactKey cfg)) defaultRelayLimits (pure [])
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

-- | Reach a contact through the relays its presence names, with the pinned
-- handshake.  'Right' names the relay used.
joinViaRelays :: AppState -> IdentityKey -> Fingerprint -> ByteString -> [RelayEntry]
              -> IO (Either String String)
joinViaRelays st handed fp cap relays = do
    (g, ik) <- epochIdentity (asConfig st) handed
    fmap fst <$> joinViaRelaysNoting (\_ -> pure ()) st g ik fp cap relays

-- | 'joinViaRelays', telling @note@ of each handshake that failed (the
-- relay loop keeps only its text).
joinViaRelaysNoting :: (SomeException -> IO ()) -> AppState -> Int -> IdentityKey -> Fingerprint -> ByteString
                    -> [RelayEntry] -> IO (Either String (String, SessionId))
joinViaRelaysNoting note st g ik fp cap relays =
    dialContact note (asConfig st) ik fp cap relays >>= registerJoined st g fp

-- | Reach the owner of a contact card through a relay: a request by card.
-- The card's identity is the caller's to store ('dialCard' stores it pending
-- first).  'Right' names the relay and the session.  Fails with the reasons
-- of every relay tried.
joinCardViaRelays :: AppState -> Int -> IdentityKey -> ContactCard -> Fingerprint -> [RelayEntry]
                  -> (SomeException -> IO ()) -> IO (Either String (String, SessionId))
joinCardViaRelays = joinCardViaRelaysAs False

-- | 'joinCardViaRelays' for a requester who already waits (@again@): when
-- the card's knock gets no answer, the slot is joined once more with the
-- pair knock ('orPairKnock' on the direct path).
joinCardViaRelaysAs
    :: Bool -> AppState -> Int -> IdentityKey -> ContactCard -> Fingerprint -> [RelayEntry]
    -> (SomeException -> IO ()) -> IO (Either String (String, SessionId))
joinCardViaRelaysAs again st g ik card fp relays note =
    dialCardOwner again (asConfig st) ik card fp relays note >>= registerJoined st g fp

-- | Register a joined circuit, unless a lock came since generation @g@.
registerJoined :: AppState -> Int -> Fingerprint -> Either String Joined
               -> IO (Either String (String, SessionId))
registerJoined _ _ _ (Left why) = pure (Left why)
registerJoined st g (Fingerprint fpb) (Right (t, session, lbl)) = do
    let cfg = asConfig st
    refuseStale cfg g t
    sid <- addSessionSince g cfg t session lbl (Just fpb)
    pure (Right (lbl, sid))
