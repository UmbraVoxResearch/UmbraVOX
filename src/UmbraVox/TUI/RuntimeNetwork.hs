-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeNetwork
    ( getOrCreateIdentity
    , acceptLoopTUI
    , connectToPeer
    , connectToContact
    , redialContact
    , redialContactWaiting
    , connectWithCard
    , connectNearby
    , startListenerIfNeeded
    , inboundPathOpen
    , syncListener
    , restartMDNS
    , tuiCallbacks
    , restartListener
    , connectGroupPeers
    , startListenerOnPort
    , connectGroupTargets
    , applyListenPort
      -- * Opt-in network participation (MVP-NET-DHT / MVP-NET-03)
    , startDHTParticipation
    , dhtBootstrapEntry
    , stopDHTParticipation
    , stopRunningDHT
    , restartDHT
    , startPresenceSync
    , stopPresenceSync
      -- * For tests
    , PresenceInputs(..)
    , presenceInputs
      -- * Card-scoped first contact (WF-06, review R03)
    , CardReachInputs(..)
    , cardReachInputs
    , cardReachInputsUsing
    , cardRelayOnlyRefused
    , publishCardReachRound
      -- * A learned address (WF-08)
    , learnCardReachAddress
    , probeOwnListener
    , forgetLearnedAddress
      -- * Relays announced in the DHT (N1, NODE-EXCHANGE.md section 5)
    , listAnnouncedRelays
    ) where

import UmbraVox.App.Proxy (advertisedNow)
import UmbraVox.App.SessionTrust (contactLabelNow, contactShownName)
import UmbraVox.TUI.Contacts.View (leaveModal, plainModal)
import UmbraVox.TUI.EmptyPane (unreachableLines)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, displayException, finally, fromException, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (intercalate, isPrefixOf, nub, partition, stripPrefix, (\\))
import UmbraVox.App.Defaults (inboundHandshakeTimeoutUs)
import UmbraVox.App.State (CoreState(..))
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import Control.Applicative ((<|>))
import UmbraVox.Network.ProxyState (allowProxy, proxyInUse)
import UmbraVox.Network.LookupCache (LookupKey(..), clearLookupCache)
import UmbraVox.TUI.RuntimeLookup
    ( LookupAnswer(..), answeredHints, notAskedText
    , cachedLookup, cardLookupKey, dropLookup, lookupAvailable, lookupCardHints, lookupContactHints
    , startBackgroundDecoys )
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.App.Shutdown
    (StaleWork(..), epochCurrent, epochIdentity, isStaleWork, lockedRefused, networkEpoch, stopPresenceRuntime)
import System.IO.Error (isUserError, ioeGetErrorString)
import UmbraVox.App.Relays (offCallerIfLookup, privateRelays, usableRelays)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.TUI.RuntimeBootstrap (listedPeersNow, watchBootstrap)
import UmbraVox.App.Shutdown (dhtGeneration, withDHTLock)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.App.CardUse (ReachTokens, orPairKnock, publishCardRecords, reachTokens)
import UmbraVox.Identity.LiveCards (LiveCard(..), identityStoreLiveCards, identityStoreServedCards)
import UmbraVox.Identity.BootstrapStore (emptyBootstrap)
import UmbraVox.Network.BootstrapPeers (effectiveNodes, joinSources, listedSpecs, systemResolver)
import UmbraVox.Identity.Pin
    ( Fingerprint(..), InvEndpoint(..), InvRelay(..), parseFingerprint, shortFingerprint
    , deriveInvitationCapability, identityFingerprint )
import UmbraVox.Identity.Card
    ( CardDates(..), CardKind(..), CardRelay(..), ContactCard(..), cardFingerprint, cardMaxRelays
    , parseContactCardURI )
import UmbraVox.Identity.CardAddress (guardedCardHost, publicDialHost, recordRelayRoutes)
import UmbraVox.App.RelayRoute (withReason)
import UmbraVox.Identity.Store
    ( ContactState(..), IdentityStore, StoredContact(..), identityStoreAcceptedContacts
    , identityStoreBootstrap, identityStoreContacts, identityStoreDHTSecret, identityStoreIdentity
    , identityStoreSetDHTSecret, lookupContact, storedAccepted )
import UmbraVox.Network.AddressLearn (LearnInputs(..), learnAddress, observersOf)
import UmbraVox.Network.DHT (DHTState(..))
import qualified UmbraVox.Network.DHT as DHTCore (listAnnouncedRelays)
import UmbraVox.Network.DHT.RelayAnnounce (AnnounceEntry(..))
import UmbraVox.Network.DHT.DNSBootstrap (lookupBootstrapSpecs)
import UmbraVox.Network.DHT.Stem
    ( beginPublishRound, publishHoldText, setDeclaredAddresses, setRelayFallback, stemCounts
    , takeHoldChange )
import UmbraVox.Network.DHT.Service
    ( DHTService(..), DHTServiceConfig(..), defaultDHTServiceConfig, serviceNodeSpec )
import UmbraVox.Network.DHT.Transport
    ( DHTNodeIdentity(..), DHTTransport, dhtSendRPC, genNodeIdentity, mkNodeIdentity )
import UmbraVox.App.Findable (findableAllowed)
import UmbraVox.Network.DHT.SelfAnnounce (setAnnounceGate)
import UmbraVox.Network.Discovery (DiscoveryManager(..), DiscoverySource(..), isLoopbackAllowed, startDHTWith, stopDHT)
import UmbraVox.Network.PresenceHint (PresenceHint(..), directEndpoints)
import UmbraVox.Network.PresenceSync
    ( publishPresenceRound )
import UmbraVox.Network.Listener
    ( ListenerCallbacks, closeListener, startListener, runAcceptLoop )
import UmbraVox.Network.ProviderCatalog (TransportProviderId, providerIdLabel)
import UmbraVox.Network.ProviderRuntime
    ( activeRuntimeProvider, connectWithProvider
    , connectWithProviderTryPorts, connectWithProviderTryPortsProgress
    )
import UmbraVox.Network.TransportClass (AnyTransport, anyClose, anyInfo)
import UmbraVox.Protocol.Encoding (defaultPorts, parseHostPort, renderHostPort)
import UmbraVox.TUI.Draft (announceSession, askedNow)
import UmbraVox.App.CardImport (Imported(..), importCard, updateKnownContact)
import UmbraVox.App.Startup (addPendingContact)
import UmbraVox.App.InviteWait (registerWait)
import qualified UmbraVox.Chat.Contacts as Contacts
import UmbraVox.TUI.Actions.Session (addSessionSince, directDialAllowed, sendCardName, withDirectDial)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.App.KnockKeys (addressOwners, isBlockedFingerprint, knockTargetFor, knockTargetOf)
import UmbraVox.TUI.IdentityWarning
    ( MismatchLog, dialFailed, mismatchNotice, newMismatchLog, noteMismatch, raiseIdentityWarning
    , refusedWhileWarned )
import UmbraVox.TUI.Handshake
    ( KnockTarget(..), PinMismatch(..), genIdentity, handshakeInitiatorChecked, handshakeInitiatorNearby
    , handshakeInitiatorPinned
    , handshakeInitiatorTo )
import UmbraVox.Protocol.Handshake (handshakeProbe)
import UmbraVox.TUI.ContactCard (cardDateRefusal, usableCard)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeRelay
    ( ensureRelayRuntime, joinCardViaRelaysAs, joinViaRelaysNoting, publishThroughRelays, relayHints, tuiCallbacks
    , tuiCallbacksSince )
import UmbraVox.TUI.RuntimeLan (restartLan)
import UmbraVox.TUI.Types

emitStatus :: AppState -> String -> IO ()
emitStatus st msg = applyRuntimeEvents st [EventSetStatus msg]

-- | A status of network work that began under lock generation @g@: shown
-- only while that generation is current (WF-09: a late callback of a
-- pre-lock thread says nothing).
emitStatusIfCurrent :: AppState -> Int -> String -> IO ()
emitStatusIfCurrent st g msg = do
    current <- epochCurrent (asConfig st) g
    when current (emitStatus st msg)

renderRuntimeError :: SomeException -> String
renderRuntimeError err =
    case fromException err of
        Just ioErr
            | isUserError ioErr -> ioeGetErrorString ioErr
            | otherwise -> displayException ioErr
        Nothing -> displayException err

transportPeerLabel :: String -> String
transportPeerLabel info =
    case stripPrefix (runtimeProviderLabel ++ ":") info <|> stripPrefix "proxy:" info of
        Just label | not (null label) -> label
        _ -> info

runtimeProvider :: TransportProviderId
runtimeProvider = activeRuntimeProvider

runtimeProviderLabel :: String
runtimeProviderLabel = providerIdLabel runtimeProvider

getOrCreateIdentity :: AppConfig -> IO IdentityKey
getOrCreateIdentity cfg = do
    mIk <- readIORef (cfgIdentity cfg)
    case mIk of
        Just ik -> pure ik
        Nothing -> do
            -- A cleared identity is not replaced while the store is closed
            -- (WF-09): the unlock installs the stored one.
            locked <- readIORef (cfgLocked cfg)
            when locked (throwIO (userError lockedRefused))
            ik <- genIdentity
            writeIORef (cfgIdentity cfg) (Just ik)
            pure ik

applyListenPort :: AppState -> Int -> IO ()
applyListenPort st p = do
    writeIORef (cfgListenPort (asConfig st)) p
    -- The listener moves to the new port only if it is open, and stays
    -- closed without an inbound path (privacy review F3/F4).
    closeListener (asConfig st)
    open <- syncListener st "settings"
    mdnsOn <- readIORef (cfgMDNSEnabled (asConfig st))
    when mdnsOn (restartMDNS st)
    logEvent (asConfig st) "settings.listen_port" [("port", show p), ("provider", runtimeProviderLabel)]
    emitStatus st ("Listen port set to " ++ show p ++ if open
        then " and applied via " ++ runtimeProviderLabel
        else " (no listener open: no advertised endpoint and LAN off)")

-- 'tuiCallbacks' lives in "UmbraVox.TUI.RuntimeRelay" since A5 (2026-12-19:
-- the relayed card slot registers through the same callbacks) and is
-- re-exported from here.

-- | Thin TUI wrapper around 'Network.Listener.startListener'.
--   Supplies TUI-specific callbacks for status updates and session selection.
startListenerIfNeeded :: AppState -> IdentityKey -> Int -> String -> IO Bool
startListenerIfNeeded st handed port source = do
    -- A listener that starts afresh may be on another port or network: an
    -- address learned before is not ours until verified again (WF-08).
    forgetLearnedAddress (asConfig st)
    (cbs, ik) <- listenerWork st handed
    startListener (asCoreState st) cbs ik port source

-- | A listener's callbacks and identity: the generation the callbacks
-- hold is read before the identity ('epochIdentity').
listenerWork :: AppState -> IdentityKey -> IO (ListenerCallbacks, IdentityKey)
listenerWork st handed = do
    (g, ik) <- epochIdentity (asConfig st) handed
    pure (tuiCallbacksSince g st, ik)

-- | Find Nearby, as far as this network has consent ('restartLan'); its
-- changes open and close the listener.
restartMDNS :: AppState -> IO ()
restartMDNS = restartLan syncListener

-- | Whether anything tells anyone where to reach us directly: an
-- advertised endpoint (cards and presence carry it) or LAN
-- announcement; never with relay-only on (the Penumbra reach mode).
--
-- Finding (privacy review 2026-12-17, F3/F4/L2): the chat listener was
--   always open, also in Penumbra and with nothing published, so a scan
--   found the user (the listener answers with its identity, F1) and the
--   status bar did not say a port was open.
-- Fix: the listener opens only with an inbound path and never in
--   Penumbra ('syncListener', after every change of the settings, LAN or
--   the DHT); the status bar shows IN ON / IN OFF.
-- Verified: reach-mode testListenerOnlyWithInboundPath.
inboundPathOpen :: AppConfig -> IO Bool
inboundPathOpen cfg = do
    stop <- currentReachMode (cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    advertised <- advertisedNow cfg
    lan <- readIORef (cfgMDNSEnabled cfg)
    pure (stop /= Penumbra && not offline && not locked && (not (null advertised) || lan))

-- | Open or close the chat listener to match 'inboundPathOpen'; returns
-- whether it is open afterwards.
syncListener :: AppState -> String -> IO Bool
syncListener st source = do
    let cfg = asConfig st
    want <- inboundPathOpen cfg
    running <- maybe False (const True) <$> readIORef (cfgListenerThread cfg)
    case (want, running) of
        (True, False) -> do
            port <- readIORef (cfgListenPort cfg)
            ik <- getOrCreateIdentity cfg
            -- The status bar shows IN ON; the line keeps what the caller
            -- reported, plus a failure if the port could not be opened.
            before <- readIORef (asStatusMsg st)
            ok <- startListenerIfNeeded st ik port source
            after <- readIORef (asStatusMsg st)
            unless (null before) $
                emitStatus st (if ok then before else before ++ "; " ++ after)
            pure ok
        (False, True) -> do
            closeListener cfg
            logEvent cfg "listener.closed" [("source", source)]
            pure False
        _ -> pure running

restartListener :: AppState -> IdentityKey -> Int -> IO Bool
restartListener st ik port = do
    closeListener (asConfig st)
    startListenerIfNeeded st ik port "settings"

startListenerOnPort :: AppState -> Int -> String -> IO ()
startListenerOnPort st port source = do
    stop <- currentReachMode ((asConfig st))
    if stop == Penumbra
        then emitStatus st "Relay-only takes no direct connection in: no listener"
        else do
            ik <- getOrCreateIdentity (asConfig st)
            void (startListenerIfNeeded st ik port source)

-- | Blocking accept loop for the TUI, kept for callers that manage the
--   thread lifetime directly (e.g. tests using 'forkIO' + 'killThread').
--   Delegates to 'Network.Listener.runAcceptLoop' with TUI callbacks.
acceptLoopTUI :: AppState -> IdentityKey -> Int -> IO ()
acceptLoopTUI st handed port = do
    (cbs, ik) <- listenerWork st handed
    runAcceptLoop (asCoreState st) cbs ik port

-- | Connect to a peer by @host[:port]@, or — when the user typed a full
-- 64-hex fingerprint — to a pinned contact via its presence record
-- ('connectToContact').  The pinned path verifies the responder's identity
-- against the contact's fingerprint inside the handshake; an address never
-- authenticates anything by itself.
connectToPeer :: AppState -> String -> Maybe Int -> IO ()
connectToPeer st h mPort
    | Nothing <- mPort, Just fp <- parseFingerprint h = connectToContact st fp
connectToPeer st h mPort = do
    mode <- currentReachMode ((asConfig st))
    offline <- readIORef (cfgOffline (asConfig st))
    locked <- readIORef (cfgLocked (asConfig st))
    if locked then emitStatus st lockedRefused
    else if offline then emitStatus st offlineRefused
    else if mode == Penumbra
        then emitStatus st privateDirectRefused
        else connectToAddress st h mPort

-- | Connect with a contact card (owner decision 2026-12-18, CONTACT-CARD.md
-- section 6): a card of a contact connects to that contact; otherwise a
-- request is sent with the card: to the card's own addresses, then to the
-- address its owner publishes under the card's slot (WF-06, 'dialCard'),
-- then through a relay (A5: the card's slot at the relays the record
-- names and the user configured), always with the card's knock, pinned to
-- the card's identity.  The peer sees a request (with requests set to
-- card); here the card's identity is stored as an UNVERIFIED contact, so
-- its key is pinned from now on.
connectWithCard :: AppState -> [InvEndpoint] -> String -> IO ()
connectWithCard st ticked raw = do
    asked <- askedNow st
    mCard <- parseContactCardURI raw
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    contacts <- maybe (pure []) identityStoreContacts mStore
    case (mCard, mfp) of
        -- An accepted contact connects as one; a pending or unknown
        -- identity sends a request with the card (finding WF-01: a pending
        -- row no longer takes the contact path, which refused it).
        (Just card, Just fp)
            | Just c <- lookupContact fp contacts, storedAccepted c -> cardDateRefusal card >>= \case
                -- An old or expired card adds nothing; the contact is
                -- connected to all the same.
                Just _ -> contactConnect st (inBackground (asConfig st)) asked fp
                Nothing -> do
                    _ <- updateKnownContact (asConfig st) (usableCard ticked card) fp
                    contactConnect st (inBackground (asConfig st)) asked fp
            | otherwise -> cardDateRefusal card >>= maybe
                (void (forkIO (dialCard st asked (usableCard ticked card) fp))) (emitStatus st)
        _ -> emitStatus st "Not a valid contact card (umbravox://card#...)"

-- | Shown when relay-only has no relay for a card request (A5, 2026-12-19:
-- relay-only sends a card request only through a relay the user
-- configured: it takes no direct path, looks no record up, and joins no
-- relay a record names).
cardRelayOnlyRefused :: String
cardRelayOnlyRefused =
    "Relay-only sends a card request only through a relay you configured, and there is none: add one"
    ++ " (Settings, F2: Discovery, 7)"

-- | Send a request with a card (owner decision 2026-12-18, CONTACT-CARD.md
-- section 6; WF-06 and its relay path, review R03, A5 2026-12-19): to the
-- known addresses, then to what its owner publishes under the card's slot
-- ('lookupCardHints', D22-37), each with the card's knock through the
-- handshake pinned to the card's keys; when none connects, through a relay
-- ('joinCardViaRelays'): the card's slot is joined at the relays the
-- owner's record names and at those the user configured.  Relay-only takes
-- no direct path and dials only the user's own relays (finding F2);
-- direct only joins none.  The card's identity is stored pending before
-- the first dial (our request is our consent), so the peer's acceptance
-- notice finds it.  The lock generation is read first: once a lock
-- happened, the dial says nothing and its connection is refused where it
-- registers (WF-09).
dialCard :: AppState -> Maybe Int -> ContactCard -> Fingerprint -> IO ()
dialCard st asked card fp = do
    -- Finding (A7 review, 2026-12-22): the result of storing the card's
    --   identity was ignored.
    -- Vulnerability: a blocked identity's card was still dialled and got a
    --   session.
    -- Fix: a blocked identity is refused before the lookup and before each
    --   route and at registration; the dial goes on only when the identity
    --   was stored or already is.
    -- Verified: identity-warning testBlockedNeverDialled.
    blocked <- isBlockedFingerprint (asConfig st) fp
    if blocked
        then emitStatus st (blockedRefused fp)
        else refusedWhileWarned st [fp] >>= \warned -> unless warned (dialCardChecked st asked card fp)

-- | 'dialCard' for an identity that is neither blocked nor warned about.
-- Route order (D22-37): the known addresses (cached, then the card's), a
-- lookup only when none of them connected, then the relays.
dialCardChecked :: AppState -> Maybe Int -> ContactCard -> Fingerprint -> IO ()
dialCardChecked st asked card fp = do
    let cfg = asConfig st
    g <- networkEpoch cfg
    mode <- currentReachMode cfg
    configured <- usableRelays cfg
    cached <- if mode == Penumbra then pure Nothing else cachedLookup cfg (cardLookupKey card)
    case (mode, configured) of
        (Penumbra, []) -> emitStatusIfCurrent st g cardRelayOnlyRefused
        _ -> do
            stored <- importCard cfg card fp
            case stored of
                Left why -> emitStatusIfCurrent st g
                    ("Contact card not stored (" ++ show why ++ "): nothing was sent")
                Right imported -> do
                    -- A card put together from a stored row has no dates.
                    let till = cdExpires (ccDates card)
                    -- Only for the request the user sends: a silent repeat must not
                    -- start the relay runtime with its muted status line.
                    when (till /= 0) $ do
                        registerWait cfg fp till
                        getOrCreateIdentity cfg >>= ensureRelayRuntime st
                    -- The identity was stored before: our request waits.
                    let again = imported /= ImportedNew
                    mismatches <- newMismatchLog
                    let known = nub (publishedFor card (fromMaybe [] cached) ++ ccEndpoints card)
                    if mode == Penumbra
                        then cardViaRelays st again asked card fp g
                            (nub (map entryOfCard (ccRelays card) ++ configured)) mismatches ""
                        else do
                            unless (null known) $ emitStatus st
                                ("Connecting with a contact card to " ++ shortFingerprint fp ++ "...")
                            cardRoutes st again asked card fp g mismatches cached known

-- | A relay the card names: dialled for this contact also when this app
-- does not use it, under 'recordRelayRoutes' (never in the local network).
entryOfCard :: CardRelay -> RelayEntry
entryOfCard r = RelayEntry (crHost r) (fromIntegral (crPort r)) (crKey r)

-- | The addresses a card reach record adds to a card.  A published address
-- that is local is used only if the user ticked the same one in the card.
publishedFor :: ContactCard -> [PresenceHint] -> [InvEndpoint]
publishedFor card hints =
    ccEndpoints (usableCard (ccEndpoints card) card { ccEndpoints = directEndpoints hints })

-- | The routes of a card request that is not relay-only.
cardRoutes :: AppState -> Bool -> Maybe Int -> ContactCard -> Fingerprint -> Int -> MismatchLog
           -> Maybe [PresenceHint] -> [InvEndpoint] -> IO ()
cardRoutes st again asked card fp g mismatches cached known = do
    let cfg = asConfig st
        key = cardLookupKey card
    deadline <- knownPassDeadline
    first <- cardDirect st again asked card fp g mismatches (Just deadline) known
    case first of
        Nothing -> pure ()
        Just (knownErr, waiting) -> do
            unless (null (publishedFor card (fromMaybe [] cached))) $ dropLookup cfg key
            open <- dialOpen cfg fp g
            stillCached <- cachedLookup cfg key
            mReach <- case stillCached of
                Just hs -> pure (Just (Answered hs))
                Nothing
                    | open -> lookupCardHints st card fp
                    | otherwise -> pure Nothing
            let new = publishedFor card (answeredHints mReach) \\ known
            unless (null new) $ emitStatus st
                ("Connecting with a contact card to " ++ shortFingerprint fp ++ " at its published address...")
            second <- cardDirect st again asked card fp g mismatches Nothing (new ++ waiting)
            case second of
                Nothing -> pure ()
                Just (newErr, _) -> do
                    unless (null new) $ dropLookup cfg key
                    path <- readIORef (cfgPathMode cfg)
                    configured <- usableRelays cfg
                    let recordRelays = [ e | ViaRelay e <- answeredHints mReach ]
                            ++ [ entryOfCard r | open, r <- ccRelays card ]
                        -- What the address routes said, kept when the relays fail too.
                        addresses
                            | null known && null new = "; " ++ noCardAddressStatus mReach
                            | otherwise = notLooked mReach
                        relays = if path == DirectOnly then [] else nub (recordRelays ++ configured)
                    case (relays, null known && null new) of
                        ([], True) -> emitStatusIfCurrent st g (noCardAddressStatus mReach)
                        ([], False) -> dialFailed st g fp mismatches
                            ("Failed: " ++ fromMaybe "no address answered" (newErr <|> knownErr) ++ notLooked mReach)
                        _ -> cardViaRelays st again asked card fp g relays mismatches addresses

-- | The status of a request sent with a card: session @sid@ to the card's
-- identity through @via@.
cardRequestStatus :: String -> String -> SessionId -> String
cardRequestStatus who via sid =
    "Request sent #" ++ show sid ++ " with a contact card to " ++ who
    ++ " via " ++ via ++ ": pending until accepted; your messages wait until then"

-- | What a dial of a blocked identity says.
blockedRefused :: Fingerprint -> String
blockedRefused fp = "Not dialled: " ++ shortFingerprint fp ++ " is blocked"

-- | Throw unless @fp@ is not blocked: checked before each route, since a
-- block can happen while a dial runs.
requireNotBlocked :: AppConfig -> Fingerprint -> IO ()
requireNotBlocked cfg fp = do
    blocked <- isBlockedFingerprint cfg fp
    when blocked (throwIO (userError (blockedRefused fp)))

-- | Dial a card's direct addresses in turn with its knock; the first
-- session wins.  'Nothing' when the dial is over (a session, or a lock);
-- else the last error, if any address was tried, and the addresses not
-- tried because @deadline@ passed.
cardDirect :: AppState -> Bool -> Maybe Int -> ContactCard -> Fingerprint -> Int -> MismatchLog
           -> Maybe Word64 -> [InvEndpoint] -> IO (Maybe (Maybe String, [InvEndpoint]))
cardDirect st again asked card fp g mismatches deadline = go Nothing
  where
    cfg = asConfig st
    target = KnockTarget { ktFingerprint = fp, ktX25519 = ccX25519Public card
                         , ktSalt = BS.empty, ktCardToken = ccToken card }
    Fingerprint fpb = fp
    open = requireDialOpen cfg fp g
    attempt (InvEndpoint name p) = try $ do
        h <- guardedCardHost open publicDialHost name
        orPairKnock again target $ \tg ->
            withDirectDial cfg open h (connectWithProvider runtimeProvider h (fromIntegral p)) $ \at -> do
                ik <- getOrCreateIdentity cfg
                session <- boundedHandshake (handshakeInitiatorTo at ik tg)
                sid <- addSessionSince g cfg at session (transportPeerLabel (anyInfo at)) (Just fpb)
                sendCardName cfg sid
                pure (sid, transportPeerLabel (anyInfo at))
    go lastErr [] = pure (Just (lastErr, []))
    go lastErr (e : es) = do
        late <- pastDeadline deadline
        if late then pure (Just (lastErr, e : es)) else tryOne e es
    tryOne e es = do
        r <- attempt e
        case r of
            Left (ex :: SomeException)
                | isStaleWork ex -> Nothing <$ logEvent cfg "connect.card.ignored" [("reason", "lock")]
                | otherwise -> do
                    noteMismatch cfg mismatches (renderHostPort (invHost e) (fromIntegral (invPort e))) ex
                    go (Just (renderRuntimeError ex)) es
            Right (sid, via) -> do
                current <- epochCurrent cfg g
                when current (announceSession st asked sid)
                notice <- mismatchNotice mismatches
                who <- contactLabelNow (asConfig st) fp
                emitStatusIfCurrent st g (notice ++ cardRequestStatus who via sid)
                pure Nothing

-- | An outbound handshake under the time an inbound one has: an old address
-- that accepts and says nothing must not hold the next route.
boundedHandshake :: IO a -> IO a
boundedHandshake act = timeout inboundHandshakeTimeoutUs act
    >>= maybe (throwIO (userError "the handshake did not finish in time")) pure

-- | Throw unless a card dial that started under lock generation @g@ may
-- still look up or connect: no lock since, a direct dial allowed, the
-- identity not blocked.
requireDialOpen :: AppConfig -> Fingerprint -> Int -> IO ()
requireDialOpen cfg fp g = do
    current <- epochCurrent cfg g
    unless current (throwIO StaleWork)
    requireDirect cfg
    requireNotBlocked cfg fp

-- | Whether 'requireDialOpen' would pass.
dialOpen :: AppConfig -> Fingerprint -> Int -> IO Bool
dialOpen cfg fp g = do
    current <- epochCurrent cfg g
    allowed <- directDialAllowed cfg
    blocked <- isBlockedFingerprint cfg fp
    pure (current && allowed && not blocked)

-- | A card request through a relay (A5): the card's slot is joined at
-- @relays@ with the card's knock, pinned to the card's keys; the peer sees
-- a request.  Nothing of a dial that spans a lock is shown (WF-09).
cardViaRelays
    :: AppState -> Bool -> Maybe Int -> ContactCard -> Fingerprint -> Int -> [RelayEntry] -> MismatchLog
    -> String -> IO ()
cardViaRelays st again asked card fp g relays mismatches addresses = do
    let cfg = asConfig st
    emitStatus st ("Connecting with a contact card to " ++ shortFingerprint fp ++ " through a relay...")
    ik <- getOrCreateIdentity cfg
    configured <- usableRelays cfg
    r <- try (do
        requireNotBlocked cfg fp
        usable <- cardUsable cfg fp g configured relays
        joinCardViaRelaysAs again st g ik card fp usable (noteMismatch cfg mismatches "a relay"))
    case r of
        Right (Right (lbl, sid)) -> do
            sendCardName cfg sid
            current <- epochCurrent cfg g
            when current (announceSession st asked sid)
            notice <- mismatchNotice mismatches
            who <- contactLabelNow (asConfig st) fp
            emitStatusIfCurrent st g (notice ++ cardRequestStatus who lbl sid)
        Right (Left why) -> do
            logEvent cfg "connect.card.relay.failed" [("reason", why)]
            dropLookup cfg (cardLookupKey card)
            dialFailed st g fp mismatches (withReason why (cardRelayFailed fp ++ addresses))
        Left (ex :: SomeException)
            | isStaleWork ex -> logEvent cfg "connect.card.ignored" [("reason", "lock")]
            | otherwise -> emitStatusIfCurrent st g ("Failed: " ++ renderRuntimeError ex)

-- | The relays a card request may join, of ours and those somebody else
-- named; relay-only looks nothing up.
cardUsable :: AppConfig -> Fingerprint -> Int -> [RelayEntry] -> [RelayEntry] -> IO [RelayEntry]
cardUsable cfg fp g configured relays = do
    relayOnly <- readIORef (cfgRelayOnly cfg)
    if not relayOnly
        then recordRelayRoutes (dialOpen cfg fp g) publicDialHost configured relays
        else do
            let (ours, named) = partition (`elem` configured) relays
            nub . (ours ++) <$> privateRelays cfg named

-- | Shown when no relay connected for a card request (the reasons are in
-- the log: a relay's entry names its key, which stays out of the status).
cardRelayFailed :: Fingerprint -> String
cardRelayFailed fp =
    "No helper connected for a request to " ++ shortFingerprint fp
    ++ ": its owner waits at the helpers it set, so share one (Settings, F2: Discovery, 7),"
    ++ " or try again later"

-- | N1: the relays announced in the DHT (NODE-EXCHANGE.md section 5),
-- listed on the user's DHT node and shown, never used: a client uses an
-- announced relay only after the user adds it with the relays setting.
-- A listing is made only with Internet discovery on (never offline, never
-- in relay-only: both run no DHT node) and says so otherwise.  The
-- lookup runs in the background under a bound, and nothing of it shows
-- after a lock (WF-09).
listAnnouncedRelays :: AppState -> IO ()
listAnnouncedRelays st = do
    let cfg = asConfig st
    g <- networkEpoch cfg
    offline <- readIORef (cfgOffline cfg)
    mode <- currentReachMode cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    case (offline, mSvc, mode) of
        (True, _, _) -> refused "Offline: the relays announced in the DHT are listed only while online"
        (_, Nothing, Penumbra) -> refused
            "Relay-only runs no DHT node: announced relays are listed only with Internet discovery on"
        (_, Nothing, _) -> refused
            "Internet discovery is off: announced relays are listed only with it on (Privacy panel, d)"
        (_, Just dsv, _) -> do
            emitStatus st "Listing the relays announced in the DHT..."
            void $ forkIO $ do
                limit <- allowProxy announcedRelaysLookupUs
                r <- timeout limit
                    (try (DHTCore.listAnnouncedRelays (dsvState dsv) (dhtSendRPC (dsvTransport dsv))
                            =<< (floor <$> getPOSIXTime))
                        :: IO (Either SomeException [AnnounceEntry]))
                let found = case r of
                        Just (Right entries) -> Right (take maxAnnouncedListed
                            [RelayEntry (aeHost e) (aePort e) (aeKey e) | e <- entries])
                        Just (Left (_ :: SomeException)) ->
                            Left "The listing failed: the DHT nodes asked did not answer"
                        Nothing -> Left "The listing did not finish in time: the DHT nodes asked did not answer"
                current <- epochCurrent cfg g
                when current $ do
                    writeIORef (cfgAnnouncedRelays cfg) (Just found)
                    writeIORef (cfgAnnouncedRelaySel cfg) 0
                    logEvent cfg "relays.announced" [("found", show (either (const 0) length found))]
                    emitStatus st (announcedRelaysStatus found)
  where
    refused why = do
        writeIORef (cfgAnnouncedRelays (asConfig st)) (Just (Left why))
        emitStatus st why

-- | Bound on a listing: a stalled DHT must not hold it.
announcedRelaysLookupUs :: Int
announcedRelaysLookupUs = 10 * 1000000

-- | Most announced relays shown at once (one page of the dialog).
maxAnnouncedListed :: Int
maxAnnouncedListed = 8

-- | What the status line says of a listing.
announcedRelaysStatus :: Either String [RelayEntry] -> String
announcedRelaysStatus (Left why) = why
announcedRelaysStatus (Right []) =
    "No relay announced in the DHT was found by the nodes asked (each answers a listing once a minute;"
    ++ " a node keeps an announcement for an hour)"
announcedRelaysStatus (Right es) =
    show (length es) ++ " relay(s) announced in the DHT are listed; none is used until you add it (a)"

-- | Why a card gave nothing to dial (guidance that never suggests
-- weakening a setting: it states what is off).  A record that names only
-- relays does not come here: the request goes through them.
noCardAddressStatus :: Maybe LookupAnswer -> String
noCardAddressStatus Nothing =
    "The contact card has no address to connect to, and Internet discovery is off (a card's owner publishes"
    ++ " a current address there)"
noCardAddressStatus (Just (NotLooked why)) =
    "No address to try for this contact card: " ++ notAskedText why
noCardAddressStatus (Just _) =
    "No current address was found for this contact card under Internet discovery (its owner publishes one"
    ++ " only with Internet discovery on and requests set to card), and the card carries no address"

-- | Added to a failed dial's status when no new lookup was made.
notLooked :: Maybe LookupAnswer -> String
notLooked (Just (NotLooked why)) = "; not looked up again (" ++ notAskedText why ++ ")"
notLooked _ = ""

-- | How long the known addresses of a connect may take before the lookup;
-- the ones not tried by then follow the new ones, before the relays.
knownPassSeconds :: Word64
knownPassSeconds = 20

knownPassDeadline :: IO Word64
knownPassDeadline = do
    limit <- allowProxy (fromIntegral knownPassSeconds * 1000000)
    (+ fromIntegral limit * 1000) <$> getMonotonicTimeNSec

pastDeadline :: Maybe Word64 -> IO Bool
pastDeadline = maybe (pure False) (\d -> (>= d) <$> getMonotonicTimeNSec)

-- | Shown when Go offline refuses a connection.
offlineRefused :: String
offlineRefused = "Offline: nothing connects (go online in the Privacy panel, F5)"

-- | Refuse a direct dial that would start with relay-only on (security
-- review 2026-12-17, H1): work begun before relay-only was turned on (a
-- lookup, a port list, a group) checks again at each dial.
requireDirect :: AppConfig -> IO ()
requireDirect cfg = do
    ok <- directDialAllowed cfg
    unless ok (throwIO (userError privateDirectRefused))

-- | Shown when relay-only refuses a direct connection.
privateDirectRefused :: String
privateDirectRefused =
    "Relay-only connects through relays only: connect to a contact by fingerprint"

-- | Handshake at an address (version 3).  An address that is an endpoint
-- of stored contacts, pending ones too, is pinned to them: one contact
-- with its knock (accepted) or a random one (pending), several by the set
-- of their fingerprints.  Another identity answering there is refused with
-- the identity warning, before anything about us is sent, and never taken
-- or stored (CONTACT-CARD.md W8).  Any other address takes whichever
-- unblocked identity answers ('Left', its keys, for trust on first use);
-- 'Right' is the contact the address is pinned to.
--
-- Finding (A7 review, 2026-12-22): only a single accepted contact pinned an
--   address.
-- Vulnerability: at the address of a pending contact, or one two contacts
--   share, another identity was silently learned as a new contact and got
--   a session.
-- Fix: every stored contact at the address pins it.
-- Verified: identity-warning testTypedMismatch.
dialAtAddress :: AppState -> Int -> AnyTransport -> IdentityKey -> String -> Maybe Int
              -> Maybe ByteString -> IO (ChatSession, Either (ByteString, ByteString) Fingerprint)
dialAtAddress st g at ik h mPort mNearby = do
    let cfg = asConfig st
        addr = maybe (renderHostOnly h) (renderHostPort h) mPort
    owners <- addressOwners cfg h mPort
    let fps = map scFingerprint owners
    warned <- refusedWhileWarned st fps
    when warned (throwIO (userError "Not dialled: close the identity warning first"))
    let refused :: PinMismatch -> IO a
        refused (PinMismatch claimed) = do
            raiseIdentityWarning st g fps addr claimed
            throwIO (userError ("WARNING: identity changed at " ++ addr
                ++ ": not the contact pinned there (its key changed, or someone else answers): refused"))
        pinnedOne fp session = (session, Right fp)
        -- A nearby request (A8) knocks with the announced ID.
        checked accept = maybe (handshakeInitiatorChecked at ik accept)
            (\ident -> handshakeInitiatorNearby at ik ident (notOurs accept)) mNearby
        -- Our own identity is never asked (a spoofed announcement).
        notOurs accept fp = do
            own <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
            if own == Just fp then pure False else accept fp
    -- Nothing here is authenticated yet: the handshake is bounded.
    boundedHandshake $ case owners of
        [c] -> do
            let fp = scFingerprint c
            let handshake
                    | storedAccepted c = handshakeInitiatorTo at ik (knockTargetOf c)
                    | otherwise = maybe (handshakeInitiatorPinned at ik (Just fp))
                        (const (fst <$> checked (pure . (== fp)))) mNearby
            pinnedOne fp <$> handshake `catch` refused
        [] -> do
            let unblocked = fmap not . isBlockedFingerprint cfg
                blocked (PinMismatch _) = throwIO (userError "Refused: the identity there is blocked or malformed")
            fmap Left <$> checked unblocked `catch` blocked
        _ -> do
            (session, (ed, x)) <- checked (pure . (`elem` fps)) `catch` refused
            mFp <- identityFingerprint ed x
            pure (session, maybe (Left (ed, x)) Right mFp)

-- | Send a contact request to a user found nearby (A8): the announced ID's
-- knock to an unauthenticated address.  An address with a stored contact is
-- pinned to it; a blocked identity is refused before ours is sent; another
-- unknown one is stored pending, UNVERIFIED.
connectNearby :: AppState -> ByteString -> String -> Int -> IO ()
connectNearby st ident h port = do
    let cfg = asConfig st
    owners <- addressOwners cfg h (Just port)
    warned <- refusedWhileWarned st (map scFingerprint owners)
    unless warned $ do
        emitStatus st ("Sending a request to " ++ renderHostPort h port ++ "...")
        -- The UI thread decides whether the new session is shown (A8 F8).
        asked <- askedNow st
        void $ forkIO $ (do
            g <- networkEpoch cfg
            ik <- getOrCreateIdentity cfg
            let connect = connectWithProvider runtimeProvider h port
            (sid, fp) <- withDirectDial cfg (requireDirect cfg) h connect $ \at -> do
                (session, peer) <- dialAtAddress st g at ik h (Just port) (Just ident)
                mFp <- case peer of
                    Right (Fingerprint fpb) -> pure (Just fpb)
                    Left (ed, x) -> fst <$> trustOnFirstUse cfg h port ed x
                sid <- addSessionSince g cfg at session (transportPeerLabel (anyInfo at)) mFp
                who <- maybe (pure "?") (contactLabelNow cfg . Fingerprint) mFp
                pure (sid, who)
            current <- epochCurrent cfg g
            when current $ do
                announceSession st asked sid
                emitStatus st ("Request sent #" ++ show sid ++ " to " ++ fp ++ ": pending until accepted")
            ) `catch` (\(e :: SomeException) -> do
                logEvent cfg "transport.connect.failed" [("reason", renderRuntimeError e)]
                unless (isStaleWork e) (emitStatus st ("Request failed: " ++ renderRuntimeError e)))

-- | Dial a typed address ('dialAtAddress'); an unknown identity is trust on
-- first use (W3): stored as an UNVERIFIED contact at that address, so it is
-- pinned from then on.  Returns the session, the peer's fingerprint bytes
-- and a status note.
dialAddress :: AppState -> Int -> AnyTransport -> IdentityKey -> String -> Int
            -> IO (ChatSession, Maybe ByteString, String)
dialAddress st g at ik h port = do
    (session, peer) <- dialAtAddress st g at ik h (Just port) Nothing
    case peer of
        Right (Fingerprint fpb) -> pure (session, Just fpb, "")
        Left (ed, x) -> do
            (mFp, note) <- trustOnFirstUse (asConfig st) h port ed x
            pure (session, mFp, note)

-- | Trust on first use: a known identity is pinned as that contact; an
-- unknown one is stored as an UNVERIFIED contact at this address.
trustOnFirstUse :: AppConfig -> String -> Int -> ByteString -> ByteString -> IO (Maybe ByteString, String)
trustOnFirstUse cfg h port ed x = do
    mfp <- identityFingerprint ed x
    cl <- readIORef (cfgContacts cfg)
    case mfp of
        Nothing -> pure (Nothing, " (UNVERIFIED: malformed identity, not stored)")
        Just fp@(Fingerprint fpb)
            | Just _ <- Contacts.lookupContact fp cl -> pure (Just fpb, "")
            | otherwise -> do
                r <- addPendingContact cfg StoredContact
                    { scFingerprint = fp, scEd25519Public = ed, scX25519Public = x, scName = Nothing
                    , scVerified = False, scEndpoints = [InvEndpoint h (fromIntegral port)]
                    , scCapability = BS.empty, scRelays = [], scState = ContactPending
                    , scCardToken = BS.empty }
                pure (Just fpb, either (\e -> " (" ++ shortFingerprint fp ++ ", not stored: "
                                                ++ show e ++ ")")
                    (const (" (" ++ shortFingerprint fp ++ ": pinned on first use, pending until it"
                            ++ " accepts your request)")) r)

-- | Connect to a typed address (and port, or the default ports in turn).
connectToAddress :: AppState -> String -> Maybe Int -> IO ()
connectToAddress st h mPort = do
    -- A contact with an undismissed identity warning is not dialled: the
    -- address is checked before a connection is opened.
    owners <- addressOwners (asConfig st) h mPort
    warned <- refusedWhileWarned st (map scFingerprint owners)
    unless warned (connectAddress st h mPort)

-- | 'connectToAddress' past that check.
connectAddress :: AppState -> String -> Maybe Int -> IO ()
connectAddress st h mPort = do
    let cfg = asConfig st
        portField = maybe [] (\p -> [("port", show p)]) mPort
    portRef <- newIORef (fromMaybe 0 mPort)
    connect <- case mPort of
        Just port -> do
            logEvent cfg "transport.connect.attempt"
                [("host", h), ("port", show port), ("provider", runtimeProviderLabel)]
            emitStatus st ("Connecting via " ++ runtimeProviderLabel ++ " to " ++ renderHostPort h port ++ "...")
            pure (connectWithProvider runtimeProvider h port)
        Nothing -> do
            logEvent cfg "transport.connect.attempt_defaults" [("host", h), ("provider", runtimeProviderLabel)]
            emitStatus st
                ("Connecting via " ++ runtimeProviderLabel ++ " to " ++ renderHostOnly h
                    ++ " (trying default ports: " ++ defaultPortListLabel ++ ")...")
            pure $ connectWithProviderTryPortsProgress runtimeProvider h defaultPorts $ \port -> do
                writeIORef portRef port
                logEvent cfg "transport.connect.try_port"
                    [("host", h), ("port", show port), ("provider", runtimeProviderLabel)]
                emitStatus st ("Trying " ++ runtimeProviderLabel ++ " " ++ renderHostPort h port ++ "...")
    asked <- askedNow st
    void $ forkIO $ (do
        g <- networkEpoch cfg
        ik <- getOrCreateIdentity cfg
        (at, sid, note) <- withDirectDial cfg (requireDirect cfg) h connect $ \at -> do
            port <- readIORef portRef
            (session, mFp, note) <- dialAddress st g at ik h port
            sid <- addSessionSince g cfg at session (transportPeerLabel (anyInfo at)) mFp
            pure (at, sid, note)
        -- A lock since the dial began: nothing is shown (WF-09); the
        -- connection itself was refused where it registered.
        current <- epochCurrent cfg g
        when current $ do
            announceSession st asked sid
            emitStatus st ((if null note then "" else "UNVERIFIED: ")
                ++ "Connected #" ++ show sid ++ " via " ++ transportPeerLabel (anyInfo at) ++ note)
        ) `catch` (\(e :: SomeException) -> do
            logEvent cfg "transport.connect.failed"
                ([("host", h)] ++ portField ++ [("provider", runtimeProviderLabel), ("reason", renderRuntimeError e)])
            unless (isStaleWork e) (emitStatus st ("Failed: " ++ renderRuntimeError e)))

-- | Presence publication inputs read at call time.
data PresenceInputs = PresenceInputs
    { piSecret     :: !ByteString      -- ^ our Ed25519 secret seed
    , piCaps       :: ![ByteString]    -- ^ contact capabilities
    , piHints      :: ![PresenceHint]  -- ^ advertised endpoints and relays
    }

-- | Gather what a presence round needs; 'Nothing' when nothing may be
-- published (no unlocked store, neither an advertised endpoint nor a relay,
-- or no contact holding a capability).  A client behind NAT with only a
-- relay still publishes: the relay is how its contacts reach it.
presenceInputs :: AppConfig -> IO (Maybe PresenceInputs)
presenceInputs cfg = do
    mode <- currentReachMode (cfg)
    if mode == Penumbra then pure Nothing else presenceInputsFast cfg

-- | 'presenceInputs' in Fast mode.  Relay-only publishes nothing anywhere.
presenceInputsFast :: AppConfig -> IO (Maybe PresenceInputs)
presenceInputsFast cfg = do
    mStore <- readIORef (cfgIdentityStore cfg)
    endpoints <- advertisedNow cfg
    viaRelays <- relayHints cfg
    let hints = map DirectHint endpoints ++ viaRelays
    case mStore of
        Nothing -> pure Nothing
        Just store
            | null hints -> pure Nothing
            | otherwise -> do
                -- Accepted contacts only (finding WF-03): a pending row with a
                -- legacy capability never publishes.
                contacts <- identityStoreAcceptedContacts store
                let caps = [ cap | c <- contacts
                            , let cap = scCapability c, not (BS.null cap) ]
                if null caps
                    then pure Nothing
                    else do
                        secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
                        pure (Just PresenceInputs
                            { piSecret = secret, piCaps = caps, piHints = hints })

-- | DHT announce hook (MVP-NET-DHT): publish our presence under every
-- contact's slot, on the DHT and — when configured — on the opt-in
-- rendezvous service.
--
-- Installed by 'startDHTParticipation' and invoked by the DHT service once
-- per announce period.  Settings are read at call time, so changes apply on
-- the next round without restarting the node.  Nothing is published without
-- an unlocked store and an advertised endpoint.
presenceAnnounceHook :: AppConfig -> DHTState -> DHTTransport -> IO ()
presenceAnnounceHook cfg st transport = do
    -- WF-08: first the address others see us at, so that this round's card
    -- reach record can name one when none is advertised (bounded; a
    -- round that fails leaves the record without it).
    _ <- learnCardReachAddress cfg st transport
    -- L22-01: the stem uses no node of a network this node is seen at.
    advertised <- advertisedNow cfg
    learned <- readIORef (cfgLearnedEndpoint cfg)
    setDeclaredAddresses (dhStem st) (map invHost (advertised ++ maybe [] pure learned))
    -- What the stem cannot take goes to the user's relay (D22-08).
    g <- networkEpoch cfg
    setRelayFallback (dhStem st) (publishThroughRelays cfg g)
    mInputs <- presenceInputs cfg
    case mInputs of
        Nothing -> pure ()
        Just inputs -> do
            mTarget <- readIORef (cfgRendezvousTarget cfg)
            n <- publishPresenceRound (Just st) (Just transport) mTarget
                    (piSecret inputs) (piHints inputs) (piCaps inputs)
            (stemmed, deferred) <- stemCounts (dhStem st)
            -- Dandelion++ (A5): own records go through a stem or are held
            -- back ("deferred"); both counted since the node started.
            logEvent cfg "presence.announce"
                [ ("contacts", show (length (piCaps inputs))), ("announced", show n)
                , ("stemmed_total", show stemmed), ("deferred_total", show deferred) ]
    -- The card's slot is published in the same round, under its own consents
    -- (a user with no contact yet can still be found by a card).
    _ <- publishCardReachRound cfg st transport
    pure ()

-- | The DHT service's announcement, with what it could not publish shown
-- in the status line (N2): 'presenceAnnounceHook' as one round, and the
-- user told when what is held back changes (also what a fail-safe found
-- since the last round).
announceAndReport :: AppState -> DHTState -> DHTTransport -> IO ()
announceAndReport app dht transport = do
    let cfg = asConfig app
    g <- networkEpoch cfg
    reportPublication app g dht
    beginPublishRound (dhStem dht)
    presenceAnnounceHook cfg dht transport
    reportPublication app g dht

-- | Say what is not published, or that it is no longer so, once.
reportPublication :: AppState -> Int -> DHTState -> IO ()
reportPublication app g dht =
    takeHoldChange (dhStem dht) >>= mapM_ (emitStatusIfCurrent app g . ("DHT: " ++)
        . maybe "records sent through other nodes" publishHoldText)

-- | What a card reach record carries, when one may be published
-- ('UmbraVox.Network.CardReach').
data CardReachInputs = CardReachInputs
    { criSecret    :: !ByteString     -- ^ our Ed25519 secret seed
    , criToken     :: !ByteString     -- ^ the first live card's token (16 bytes)
    , criRecords   :: !ReachTokens    -- ^ one record each ('reachTokens')
    , criX25519    :: !ByteString     -- ^ our X25519 identity public key
    , criEndpoints :: ![InvEndpoint]  -- ^ the advertised addresses
    , criRelays    :: ![RelayEntry]   -- ^ the relays the card's slot is parked at
    } deriving stock (Eq, Show)

-- | Whether and what to publish for card holders.  'Left' the reason
-- unless every consent is given: online, unlocked (store open, not
-- locked), relay-only off (nothing goes to the DHT), requests set to card
-- (a holder would be refused otherwise), a live card and an
-- address (advertised, or learned from the DHT: WF-08) or a relay
-- configured.  The relays are those the
-- card's slot is parked at (the user's configured ones, unless the path is
-- direct only; 'UmbraVox.App.RelayPark'), so a holder who
-- reads the record finds a relay where the owner waits (A5, 2026-12-19).
cardReachInputs :: AppConfig -> IO (Either String CardReachInputs)
cardReachInputs = cardReachInputsUsing usableRelays

-- | 'cardReachInputs' with the relays it publishes given by @relaysOf@.
cardReachInputsUsing
    :: (AppConfig -> IO [RelayEntry]) -> AppConfig -> IO (Either String CardReachInputs)
cardReachInputsUsing relaysOf cfg = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    requests <- readIORef (cfgRequestPolicy cfg)
    path <- readIORef (cfgPathMode cfg)
    advertised <- advertisedNow cfg
    learned <- readIORef (cfgLearnedEndpoint cfg)
    relays <- if path == DirectOnly then pure [] else relaysOf cfg
    mStore <- readIORef (cfgIdentityStore cfg)
    -- An advertised endpoint wins; otherwise the address learned from the
    -- DHT (WF-08), when the last round verified it against our listener.
    let endpoints = if null advertised then maybe [] pure learned else advertised
        refusals =
            [ ("offline", offline), ("locked", locked), ("relay-only", relayOnly)
            , ("requests are not set to card", requests == RequestsNone)
            , ("no address to publish and no relay", null endpoints && null relays) ]
    case [ why | (why, True) <- refusals ] of
        (why : _) -> pure (Left why)
        [] -> case mStore of
            Nothing -> pure (Left "no unlocked identity store")
            Just store -> do
                cards <- identityStoreServedCards store
                case cards of
                    [] -> pure (Left "no contact card made yet")
                    (card : _) -> do
                        let ik = identityStoreIdentity store
                        secret <- toByteString (ikEd25519Secret ik)
                        records <- reachTokens cfg cards
                        pure (Right CardReachInputs
                            { criSecret = secret, criToken = lcToken card, criRecords = records
                            , criX25519 = ikX25519Public ik, criEndpoints = endpoints, criRelays = relays })

-- | One card reach publication round: 'True' when a record was stored at
-- at least one peer.  A refusal ('cardReachInputs') stores nothing and
-- says nothing (it is the user's setting, not an event); a failure is
-- logged, never thrown (the announce hook must not stop the other slots).
publishCardReachRound :: AppConfig -> DHTState -> DHTTransport -> IO Bool
publishCardReachRound cfg st transport = do
    r <- cardReachInputs cfg
    case r of
        Left _ -> pure False
        Right inputs -> do
            now <- floor <$> getPOSIXTime :: IO Word64
            let hints = map DirectHint (criEndpoints inputs) ++ map ViaRelay (criRelays inputs)
            publishCardRecords cfg st (dhtSendRPC transport) (criSecret inputs) (criX25519 inputs)
                hints now (criRecords inputs)
                [ ("endpoints", show (length (criEndpoints inputs)))
                , ("relays", show (length (criRelays inputs))) ]

-- | Forget the learned address ('cfgLearnedEndpoint'): the listener
-- restarted, the DHT stopped.  Nothing publishes it until a round
-- verified a fresh one.
forgetLearnedAddress :: AppConfig -> IO ()
forgetLearnedAddress cfg = writeIORef (cfgLearnedEndpoint cfg) Nothing

-- | One learning round (WF-08, 'UmbraVox.Network.AddressLearn'): asks the
-- DHT peers what address they see us at and verifies the first
-- publishable answer against our own listener ('probeOwnListener').
-- 'Right (Just ep)' when an address was learned and is kept in
-- 'cfgLearnedEndpoint'; 'Right Nothing' when none was (one learned before
-- is forgotten: it did not verify, or nothing was seen); 'Left' why
-- nothing was tried, a setting (an advertised endpoint: the user's own
-- address wins; offline, locked, relay-only, requests not card, no store
-- or no card), in which case a learned address is kept for the round that
-- has the consents.  Nothing here throws (the announce hook must go on).
learnCardReachAddress
    :: AppConfig -> DHTState -> DHTTransport -> IO (Either String (Maybe InvEndpoint))
learnCardReachAddress cfg st transport = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    requests <- readIORef (cfgRequestPolicy cfg)
    advertised <- advertisedNow cfg
    mStore <- readIORef (cfgIdentityStore cfg)
    proxied <- proxyInUse
    let refusals =
            [ ("offline", offline), ("locked", locked), ("relay-only", relayOnly), ("a proxy is set", proxied)
            , ("requests are not set to card", requests == RequestsNone)
            , ("an endpoint is advertised", not (null advertised)) ]
    case [why | (why, True) <- refusals] of
        (why : _) -> pure (Left why)
        [] -> case mStore of
            Nothing -> pure (Left "no unlocked identity store")
            Just store -> do
                cards <- identityStoreLiveCards store
                let token = maybe BS.empty lcToken (listToMaybe cards)
                if null cards then pure (Left "no contact card made yet") else do
                    allowLoop <- isLoopbackAllowed
                    port <- readIORef (cfgListenPort cfg)
                    observers <- observersOf st
                    let ik = identityStoreIdentity store
                        inputs = LearnInputs { liSelfId = dhSelfId st, liPort = port, liAllowLoopback = allowLoop }
                        oneRound = learnAddress inputs observers (dhtSendRPC transport) (probeOwnListener cfg ik token)
                    r <- timeout learnRoundTimeoutUs oneRound
                    let result = case r of
                            Nothing -> Left "the round did not finish in time"
                            Just res -> res
                    writeIORef (cfgLearnedEndpoint cfg) (either (const Nothing) Just result)
                    case result of
                        Left why -> do
                            logEvent cfg "address.learn.failed"
                                [("reason", why), ("observers", show (length observers))]
                            pure (Right Nothing)
                        Right ep -> do
                            logEvent cfg "address.learned" [("observers", show (length observers))]
                            pure (Right (Just ep))

-- | Bound on a learning round (asks with their own timeouts, then probes).
learnRoundTimeoutUs :: Int
learnRoundTimeoutUs = 45 * 1000000

-- | The probe of a candidate address (WF-08): dial it as a holder would
-- (the provider, a bounded connect, after the direct-dial checks), run the
-- handshake of our own identity with our card's knock pinned to our own
-- identity, through the responder's key confirmation
-- ('UmbraVox.Protocol.Handshake.handshakeProbe'), and close.  'Right' only
-- when our own listener answered: our listener completes such a handshake
-- and registers nothing; any other server fails the confirmation.
probeOwnListener :: AppConfig -> IdentityKey -> ByteString -> InvEndpoint -> IO (Either String ())
probeOwnListener cfg ik token ep = do
    mFp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    case mFp of
        Nothing -> pure (Left "our identity has no fingerprint")
        Just fp -> do
            let target = KnockTarget
                    { ktFingerprint = fp, ktX25519 = ikX25519Public ik, ktSalt = BS.empty, ktCardToken = token }
                h = invHost ep
            r <- timeout probeTimeoutUs . try $
                withDirectDial cfg (requireDirect cfg) h
                    (connectWithProvider runtimeProvider h (fromIntegral (invPort ep))) $ \at ->
                        handshakeProbe at ik target `finally` void (try (anyClose at) :: IO (Either SomeException ()))
            pure $ case r of
                Nothing -> Left "the probe did not finish in time"
                Just (Left (e :: SomeException)) -> Left (renderRuntimeError e)
                Just (Right res) -> res

-- | Bound on one probe (the connect has its own, 'connectTimeoutUs').
probeTimeoutUs :: Int
probeTimeoutUs = 20 * 1000000

-- | Rendezvous-only presence period (seconds); the DHT leg uses the
-- service's own announce period.
presenceAnnounceSeconds :: Int
presenceAnnounceSeconds = 900

-- | Start DHT participation with the presence announce hook installed.
--
-- Mirrors the discovery toggle: the DiscDHT source is enabled on success
-- and the rendezvous-only timer is stopped because the DHT hook publishes
-- both legs.  A start failure changes nothing.
startDHTParticipation :: AppState -> IO (Either String ())
startDHTParticipation st = do
    mode <- currentReachMode ((asConfig st))
    if mode == Penumbra
        then pure (Left relayOnlyNoDHT)
        else startDHTParticipationFast st Nothing

relayOnlyNoDHT :: String
relayOnlyNoDHT = "Relay-only publishes nothing to and looks nothing up in the DHT"

-- | The expiry watcher's restart of the service of generation @g@: nothing
-- starts when a stop or a newer start happened, also while the new node
-- list is worked out, or when offline, locked or relay-only; the old
-- service is stopped when no new one can start.
restartDHT :: AppState -> Int -> IO ()
restartDHT st g = startDHTParticipationFast st (Just g) >>= either
    (\e -> startPresenceSync st >> emitStatus st ("DHT: " ++ e)) pure

startDHTParticipationFast :: AppState -> Maybe Int -> IO (Either String ())
startDHTParticipationFast st replacing = do
    let cfg = asConfig st
    before <- maybe (dhtGeneration cfg) pure replacing
    port <- readIORef (cfgDHTPort cfg)
    listed <- readIORef (cfgDHTBootstrapNodes cfg)
    dnsDomain <- readIORef (cfgDHTBootstrapDNS cfg)
    -- DNS entries are untrusted until the Noise handshake authenticates
    -- them; a failed lookup stops the start only when there is no other node
    fromDNS <- maybe (pure (Right [])) lookupBootstrapSpecs dnsDomain
    mStore <- readIORef (cfgIdentityStore cfg)
    stored <- maybe (pure emptyBootstrap) identityStoreBootstrap mStore
    now <- floor <$> getPOSIXTime
    others <- effectiveNodes listed <$> listedSpecs systemResolver now stored
    bootstrapNode <- isBootstrapNode
    eIdent <- startIdentity bootstrapNode mStore
    used <- listedPeersNow cfg now
    -- Check and start in one step: a stop takes the same lock.
    r <- withDHTLock cfg $ \current -> do
        offline <- readIORef (cfgOffline cfg)
        locked <- readIORef (cfgLocked cfg)
        mode <- currentReachMode cfg
        running <- readIORef (cfgDHTEnabled cfg)
        if current /= before || (replacing /= Nothing && not running)
            then pure (current, Right Nothing)
            else if offline || locked || mode == Penumbra
                then pure (current, if replacing /= Nothing then Right Nothing
                    else Left (if mode == Penumbra then relayOnlyNoDHT else "DHT: offline or locked"))
                else do
                    when (replacing /= Nothing) $ haltDHT st
                    started <- case (joinSources fromDNS others, eIdent) of
                        (Left e, _) -> pure (Left e)
                        (_, Left e) -> pure (Left e)
                        (Right nodes, Right mIdent) -> startDHTWith (cfgDiscoveryManager cfg)
                            (defaultDHTServiceConfig port) { dscBootstrapNodes = nodes }
                            mIdent
                            (Just (announceAndReport st))
                    case started of
                        Left e -> pure (current, Left e)
                        Right () -> do
                            writeIORef (cfgDHTEnabled cfg) True
                            atomicModifyIORef' (cfgDiscoverySources cfg) (\s -> (Set.insert DiscDHT s, ()))
                            pure (current + 1, Right (Just (current + 1)))
    case r of
        Left e -> pure (Left e)
        Right Nothing -> pure (Right ())
        Right (Just generation) -> do
            stopPresenceSync st
            startBackgroundDecoys cfg
            installAnnounceGate cfg
            watchBootstrap st generation used (restartDHT st generation)
            when bootstrapNode $ dhtBootstrapEntry st >>= mapM_ (\spec ->
                logEvent cfg "dht.node" [("bootstrap_entry", spec)])
            pure (Right ())

-- | The node key of a start.  Owner decision 2026-12-16: only a node set up
-- as a bootstrap node keeps its key (in the identity store), so its published
-- entry stays valid; every other node uses a fresh per-boot key and stays
-- unlinkable across restarts.
startIdentity :: Bool -> Maybe IdentityStore -> IO (Either String (Maybe DHTNodeIdentity))
startIdentity False _ = pure (Right Nothing)
startIdentity True Nothing = pure (Left "DHT: a bootstrap node needs the unlocked identity store")
startIdentity True (Just store) = fmap Just <$> storedNodeIdentity store

-- | The DHT node asks before each announcement (D22-06).
installAnnounceGate :: AppConfig -> IO ()
installAnnounceGate cfg = do
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    forM_ mSvc $ \dsv -> setAnnounceGate (dhSelfAnnounce (dsvState dsv)) (findableAllowed cfg)

-- | The running service ends and its lookups are forgotten; under the lock.
haltDHT :: AppState -> IO ()
haltDHT st = do
    let cfg = asConfig st
    -- Nothing re-verifies a learned address once the DHT is off (WF-08).
    forgetLearnedAddress cfg
    stopDHT (cfgDiscoveryManager cfg)
    clearLookupCache (cfgLookupCache cfg)
    writeIORef (cfgDHTEnabled cfg) False
    atomicModifyIORef' (cfgDiscoverySources cfg) (\s -> (Set.delete DiscDHT s, ()))

-- | True when the user set this node up as a DHT bootstrap node
-- (@dht_bootstrap_node = on@ or @--dht-bootstrap-node@, owner decision 2026-12-16).
isBootstrapNode :: IO Bool
isBootstrapNode = (== Just True) . optDHTBootstrapNode <$> currentOptions

-- | The DHT node identity kept in the identity store (owner decision
-- 2026-12-16): the saved secret, or a fresh one saved now.  A stored secret
-- that is not a valid X25519 key, or a save that fails, refuses the start
-- (fail closed) rather than falling back to a per-boot key whose entry
-- would silently go stale.
storedNodeIdentity :: IdentityStore -> IO (Either String DHTNodeIdentity)
storedNodeIdentity store = do
    mSecret <- identityStoreDHTSecret store
    case mSecret of
        Just secret -> do
            mIdent <- mkNodeIdentity secret
            pure (maybe (Left "DHT: the node key in the identity store is invalid") Right mIdent)
        Nothing -> do
            ident <- genNodeIdentity
            saved <- identityStoreSetDHTSecret store (niSecret ident)
            pure $ case saved of
                Left e -> Left ("DHT: cannot save the node key: " ++ show e)
                Right () -> Right ident

-- | This node's bootstrap entry (@host:port#key@, the public key only),
-- when it runs the DHT as a bootstrap node, so an operator can publish it
-- (e.g. in the DNS TXT record).  The callers show it; the start logs it.
-- The host is the first advertised endpoint's; without one the entry names
-- a placeholder the operator replaces.
dhtBootstrapEntry :: AppState -> IO (Maybe String)
dhtBootstrapEntry st = do
    let cfg = asConfig st
    bootstrapNode <- isBootstrapNode
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    advertised <- advertisedNow cfg
    pure $ case mSvc of
        Just dsv | bootstrapNode ->
            let host = case advertised of
                    (e : _) -> invHost e
                    [] -> "<host>"
            in Just (serviceNodeSpec dsv host)
        _ -> Nothing

-- | Stop DHT participation and bring back the rendezvous-only presence
-- timer when a private rendezvous target is configured.
stopDHTParticipation :: AppState -> IO ()
stopDHTParticipation st = do
    withDHTLock (asConfig st) $ \current -> do
        haltDHT st
        pure (current + 1, ())
    startPresenceSync st

-- | A switch-off: end the node if one runs.  Whether it runs is read under
-- the DHT lock: an expiry restart clears 'cfgDHTEnabled' for a moment, and a
-- read outside the lock could leave the restarted node running after the user
-- switched it off.  A start still waiting for the lock starts nothing.
stopRunningDHT :: AppState -> IO ()
stopRunningDHT st = do
    ran <- withDHTLock (asConfig st) $ \current -> do
        running <- readIORef (cfgDHTEnabled (asConfig st))
        when running (haltDHT st)
        pure (current + 1, running)
    when ran (startPresenceSync st)

-- | Rendezvous-only presence timer (MVP-NET-03).
--
-- When a private rendezvous target is configured and the DHT node is not
-- running (its announce hook covers both legs), publish once per announce
-- period.  No-op without a target or an unlocked store; idempotent.
startPresenceSync :: AppState -> IO ()
startPresenceSync st = do
    let cfg = asConfig st
    existing <- readIORef (cfgPresenceThread cfg)
    case existing of
        Just _ -> pure ()
        Nothing -> do
            mTarget <- readIORef (cfgRendezvousTarget cfg)
            case mTarget of
                Nothing -> pure ()
                Just _ -> do
                    -- Claimed in one step: of two callers one timer stays,
                    -- the one a stop can find.
                    go <- newEmptyMVar
                    tid <- forkIO (takeMVar go >> loop)
                    mine <- atomicModifyIORef' (cfgPresenceThread cfg) $ \t ->
                        maybe (Just tid, True) (const (t, False)) t
                    if mine then putMVar go () else killThread tid
  where
    loop = do
        dhtOn <- readIORef (cfgDHTEnabled (asConfig st))
        unless dhtOn (rendezvousPresenceRound st)
        threadDelay (presenceAnnounceSeconds * 1000000)
        loop

-- | Stop the rendezvous-only presence timer.  Idempotent.
-- | The presence timer stops through 'stopPresenceRuntime' (App.Shutdown,
-- shared with the lock and Quit since WF-09).
stopPresenceSync :: AppState -> IO ()
stopPresenceSync = stopPresenceRuntime . asConfig

-- | One rendezvous-only presence round; errors are logged, never thrown.
rendezvousPresenceRound :: AppState -> IO ()
rendezvousPresenceRound st = do
    let cfg = asConfig st
    -- A timer started while the user went offline publishes nothing.
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mInputs <- if offline || locked then pure Nothing else presenceInputs cfg
    case (mTarget, mInputs) of
        (Just target, Just inputs) -> do
            r <- try (publishPresenceRound Nothing Nothing (Just target)
                        (piSecret inputs) (piHints inputs) (piCaps inputs))
            case r of
                Left (e :: SomeException) ->
                    logEvent cfg "presence.rendezvous.failed" [("reason", displayException e)]
                Right n -> logEvent cfg "presence.rendezvous.announce" [("announced", show n)]
        _ -> pure ()

-- | Connect to a pinned contact by full fingerprint.
--
-- An accepted contact is reached at its known addresses first; only when
-- none connects is its record looked up under the capability we granted
-- them ('lookupContactHints') on the enabled legs (DHT when participating,
-- rendezvous when configured), its owner is pinned to the contact's
-- Ed25519 key and the handshake then verifies the responder's identity
-- against the contact's full fingerprint before anything is sent.
-- Endpoints from the record are hints only, and so are the endpoints of
-- the contact's stored row (also with no leg enabled).
connectToContact :: AppState -> Fingerprint -> IO ()
connectToContact st fp = askedNow st >>= \asked -> contactConnect st (inBackground (asConfig st)) asked fp

-- | The same, not asked for just now (a reconnect after a setting): the
-- selection stays where it is.
redialContact :: AppState -> Fingerprint -> IO ()
redialContact st fp = contactConnect st (inBackground (asConfig st)) Nothing fp

-- | 'redialContact' that returns when the dial is over, and is silent: its
-- progress and failures go to no status line and no empty pane, for the
-- chat's own line tells the state.  A warning that another identity
-- answered is still shown, once: @shown@ keeps what the caller's repeats
-- have said.
redialContactWaiting :: IORef [String] -> AppState -> Fingerprint -> IO ()
redialContactWaiting shown st fp = do
    quiet <- newIORef ""
    unreachable <- newIORef Nothing
    let core = asCoreState st
        cfg = (asConfig st) { cfgUnreachable = unreachable }
    contactConnect st { asStatusMsg = quiet, asCoreState = core { csConfig = cfg } }
        (Caller id id) Nothing fp
    said <- readIORef quiet
    when ("WARNING" `isPrefixOf` said) (showOnce shown st said)

-- | What a request that went through adds to a warning differs at each
-- try, so it is left out of the comparison.  Behind the cover nothing is
-- shown, and so nothing is kept as said.
showOnce :: IORef [String] -> AppState -> String -> IO ()
showOnce shown st said = do
    let warning = unwords (takeWhile (/= "Request") (words said))
    hidden <- behindCover st
    unless hidden $ do
        new <- atomicModifyIORef' shown (\seen ->
            if warning `elem` seen then (seen, False) else (warning : seen, True))
        when new (emitStatus st said)

-- | How a connect takes its work: the dial, and what may wait for a name
-- lookup first.
data Caller = Caller
    { runDial   :: IO () -> IO ()
    , runLookup :: IO () -> IO ()
    }

-- | For the interface, which must not wait.
inBackground :: AppConfig -> Caller
inBackground cfg = Caller (void . forkIO) (offCallerIfLookup cfg)

contactConnect :: AppState -> Caller -> Maybe Int -> Fingerprint -> IO ()
contactConnect st caller asked fp = do
    let cfg = asConfig st
    writeIORef (cfgUnreachable cfg) Nothing
    mStore <- readIORef (cfgIdentityStore cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    warned <- if locked then pure False else refusedWhileWarned st [fp]
    if locked then emitStatus st lockedRefused
    else if offline then emitStatus st offlineRefused else unless warned $ case mStore of
        Nothing -> emitStatus st "Unlock the identity store first"
        Just store -> do
            contacts <- identityStoreContacts store
            case lookupContact fp contacts of
                Nothing -> emitStatus st ("No pinned contact " ++ shortFingerprint fp)
                -- MVP-S06: an accepted contact chats, verified or not; a
                -- pending one has not accepted us yet, so connecting sends
                -- its card request again (finding WF-01), or says what is
                -- missing.
                Just c
                    | not (storedAccepted c) -> requestPendingContact st caller asked c
                    | otherwise -> do
                        mode <- currentReachMode (cfg)
                        if mode == Penumbra
                            then connectToContactPrivate st caller asked fp c
                            else connectToContactFast st caller asked fp c

-- | Connect to a pending contact: our request again, with the card it was
-- imported from (its token and addresses were checked under the card's
-- signature at import).  Without a card there is no request path.  A card
-- with no address is no dead end since WF-06 (2026-12-19): 'dialCard'
-- looks the owner's published address up first.
requestPendingContact :: AppState -> Caller -> Maybe Int -> StoredContact -> IO ()
requestPendingContact st caller asked c
    -- A nearby or typed address request has no card: dial the address
    -- again, where their accepted contact row answers with its notice.
    | BS.null (scCardToken c), not (null (scEndpoints c)) =
        connectToContactFast st caller asked (scFingerprint c) c
    | BS.null (scCardToken c) = emitStatus st (shortFingerprint (scFingerprint c)
        ++ " has not accepted you yet and there is no card to send a request with; import its contact card")
    | otherwise = runDial caller $ dialCard st asked ContactCard
        { ccEd25519Public = scEd25519Public c, ccX25519Public = scX25519Public c
        , ccToken = scCardToken c, ccDates = CardDates 0 0, ccName = scName c, ccEndpoints = scEndpoints c
        , ccSignature = BS.empty, ccKind = CardOneUse
        , ccRelays = [ CardRelay (irHost r) (irPort r) (irKey r) (BS.replicate 32 0)
                     | r <- take cardMaxRelays (scRelays c) ] } (scFingerprint c)

-- | The relays a contact waits at: from a relay notice
-- (stored), and from its presence in this run; stored ones first.
knownContactRelays :: AppConfig -> StoredContact -> IO [RelayEntry]
knownContactRelays cfg c = do
    let Fingerprint fpBytes = scFingerprint c
        stored = [ RelayEntry (irHost r) (fromIntegral (irPort r)) (irKey r) | r <- scRelays c ]
    learned <- Map.findWithDefault [] fpBytes <$> readIORef (cfgContactRelays cfg)
    pure (nubByKey [] (stored ++ learned))
  where
    nubByKey _ [] = []
    nubByKey seen (e : es)
        | reKey e `elem` seen = nubByKey seen es
        | otherwise = e : nubByKey (reKey e : seen) es

-- | Relay-only (Penumbra): no lookup, no direct endpoint; only the relays
-- the contact is known to wait at.
connectToContactPrivate :: AppState -> Caller -> Maybe Int -> Fingerprint -> StoredContact -> IO ()
connectToContactPrivate st caller asked fp c = do
    let cfg = asConfig st
    -- Taken before a relay name is looked up: a lock or going offline
    -- meanwhile makes the dial stale.
    g <- networkEpoch cfg
    runLookup caller $ do
        contactRelays <- knownContactRelays cfg c
        -- Finding (privacy review 2026-12-17, F2): Penumbra joined any relay
        --   the contact named, so a contact running its own relay saw our
        --   address, which Penumbra promises it does not.
        -- Fix: Penumbra joins only relays the user configured; two Penumbra
        --   users meet at a relay both configured.
        -- Verified: reach-mode testPenumbraJoinsOnlyConfiguredRelays.
        -- Finding (A6 review): the entry the contact gave was dialled, so a
        --   contact naming the key of a relay we use, at its own address, saw
        --   our address before the relay handshake failed.
        -- Fix: our own entry for that key is dialled ('privateRelays').
        -- Verified: reach-mode testPenumbraDialsOurEntry.
        -- A relay of the contact's own is only ever the second of two.
        known <- privateRelays cfg contactRelays
        if null known
            then emitStatus st $ if null contactRelays
                then "Relay-only: no relay known for " ++ shortFingerprint fp
                    ++ " (a session with it names them)"
                else "Relay-only: " ++ shortFingerprint fp
                    ++ " waits only at relays you have not configured; add one of them to reach it"
            else do
                name <- dialName cfg fp
                emitStatus st ("Connecting to " ++ name ++ " through a relay...")
                runDial caller (contactDialThread st
                    (newMismatchLog >>= \mismatches -> void (joinContactRelays st asked g fp known
                        ("Helpers of " ++ name ++ " did not connect") mismatches)))

-- | Fast, route order D22-37: the known addresses (cached, then stored), a
-- lookup only when none of them connected, then the relays.
connectToContactFast :: AppState -> Caller -> Maybe Int -> Fingerprint -> StoredContact -> IO ()
connectToContactFast st caller asked fp c = do
    let cfg = asConfig st
        Fingerprint fpBytes = fp
    g <- networkEpoch cfg
    cached <- cachedLookup cfg (ContactLookup fpBytes)
    let cachedDirect = directEndpoints (fromMaybe [] cached)
        -- The endpoints stored with the contact make it reachable with
        -- discovery and services off ("Manual" row of
        -- doc/recovery/USABLE-MVP.md; AT-06).  Every endpoint, whatever
        -- its source, goes through the pinned handshake.
        known = nub (cachedDirect ++ scEndpoints c)
    path <- readIORef (cfgPathMode cfg)
    relays <- if path == DirectOnly then pure [] else knownContactRelays cfg c
    available <- lookupAvailable st
    name <- dialName cfg fp
    case known of
        (h : _) -> emitStatus st ("Connecting to " ++ name ++ " via "
            ++ renderHostPort (invHost h) (fromIntegral (invPort h)) ++ "...")
        [] | not available && null relays && null cached -> emitStatus st
                ("No presence transport enabled and no stored address for " ++ shortFingerprint fp)
           | otherwise -> emitStatus st ("Looking for " ++ name ++ "...")
    -- Each dial runs in its own thread under the lock generation now; once
    -- a lock happened, it says nothing more and its connection is refused
    -- where it registers (WF-09).
    mismatches <- newMismatchLog
    unless (null known && not available && null relays && null cached) $
        runDial caller (contactDialThread st (contactRoutes st asked fp c g mismatches cachedDirect known))

-- | The routes of one connect to a contact.
contactRoutes :: AppState -> Maybe Int -> Fingerprint -> StoredContact -> Int -> MismatchLog
              -> [InvEndpoint] -> [InvEndpoint] -> IO ()
contactRoutes st asked fp c g mismatches cachedDirect known = do
    let cfg = asConfig st
        Fingerprint fpBytes = fp
        key = ContactLookup fpBytes
    deadline <- knownPassDeadline
    name <- dialName cfg fp
    first <- dialContact st asked mismatches g fp (Just deadline) known
    forM_ first $ \waiting -> do
        unless (null cachedDirect) $ dropLookup cfg key
        current <- epochCurrent cfg g
        stillCached <- cachedLookup cfg key
        mHints <- case stillCached of
            Just hs -> pure (Just (Answered hs))
            Nothing
                | current -> lookupContactHints st fp c
                | otherwise -> pure Nothing
        let new = directEndpoints (answeredHints mHints) \\ known
        second <- dialContact st asked mismatches g fp Nothing (new ++ waiting)
        forM_ second $ \_ -> do
            unless (null new) $ dropLookup cfg key
            -- Direct only (owner decision 2026-12-18): no relay is joined.
            path <- readIORef (cfgPathMode cfg)
            relays <- if path == DirectOnly then pure [] else do
                configured <- usableRelays cfg
                -- A relay somebody else named: never one in the local network.
                knownContactRelays cfg c >>= recordRelayRoutes (dialOpen cfg fp g) publicDialHost configured
            if not (null relays)
                then do
                    emitStatusIfCurrent st g ("Connecting to " ++ name ++ " through a relay...")
                    failed <- joinContactRelays st asked g fp relays
                        ("Addresses and helpers of " ++ name ++ " did not connect") mismatches
                    when failed (notReached st asked g fp mismatches)
                else if not (null known && null new)
                    then do
                        notReached st asked g fp mismatches
                        dialFailed st g fp mismatches
                            ("Addresses of " ++ name ++ " did not connect" ++ notLooked mHints)
                    else do
                      case mHints of
                        Nothing -> pure ()
                        Just (NotLooked _) -> pure ()
                        Just _ -> notReached st asked g fp mismatches
                      emitStatusIfCurrent st g $ case mHints of
                        Nothing -> "No presence transport enabled and no stored address for "
                            ++ shortFingerprint fp
                        Just (NotLooked why) -> "No stored address for " ++ shortFingerprint fp
                            ++ ", and it was " ++ notAskedText why
                        Just _ -> "No presence record and no stored address for "
                            ++ shortFingerprint fp ++ " (peer offline?)"

-- | The empty pane says that @fp@ could not be reached (L22-24), unless
-- another identity answered (its warning comes first) or the dial is from
-- before a lock.  It shows only while no chat is open; beside a chat a
-- dialog says it, after a dial the user asked for.
notReached :: AppState -> Maybe Int -> Int -> Fingerprint -> MismatchLog -> IO ()
notReached st asked g fp mismatches = do
    let cfg = asConfig st
    current <- epochCurrent cfg g
    clean <- (== "") <$> mismatchNotice mismatches
    when (current && clean) $ do
        writeIORef (cfgUnreachable cfg) (Just fp)
        when (isJust asked) $ showUnreachable st g fp

-- | The same lines as a dialog, where the chat pane is in use.  It never
-- replaces a dialog or a menu, and does not stay past a lock.
showUnreachable :: AppState -> Int -> Fingerprint -> IO ()
showUnreachable st g fp = do
    let cfg = asConfig st
    chats <- not . Map.null <$> readIORef (cfgSessions cfg)
    free <- isNothing <$> readIORef (asMenuOpen st)
    contacts <- readIORef (cfgContacts cfg)
    let ident = "unreachable-" ++ shortFingerprint fp
        again = leaveModal st >> connectToContact st fp
        ours d = case d of
            Just (DlgModal m) -> mdId m == ident
            _ -> False
    forM_ (unreachableLines contacts fp) $ \lns -> when (chats && free) $ do
        let modal = plainModal ident "Contact cannot be reached" lns [("Try again", again)]
        opened <- atomicModifyIORef' (asDialogMode st) $ \d ->
            if isNothing d then (Just (DlgModal modal), True) else (d, False)
        when opened $ writeIORef (asDialogScroll st) 0
        -- A lock while this ran closed the dialogs before ours was there.
        still <- epochCurrent cfg g
        unless still $ atomicModifyIORef' (asDialogMode st) $ \d ->
            (if ours d then Nothing else d, ())

-- | A stored contact by its name, else its short fingerprint.
dialName :: AppConfig -> Fingerprint -> IO String
dialName cfg fp = (`contactShownName` fp) <$> readIORef (cfgContacts cfg)

-- | Dial a contact's addresses in turn, each pinned to its identity;
-- 'Nothing' when the dial is over (a session, or a lock), else the addresses
-- not tried because @deadline@ passed.  Another identity at one of
-- them refuses that one only: an old address may be someone else's now,
-- and the other routes are pinned all the same.
dialContact :: AppState -> Maybe Int -> MismatchLog -> Int -> Fingerprint -> Maybe Word64 -> [InvEndpoint]
            -> IO (Maybe [InvEndpoint])
dialContact _ _ _ _ _ _ [] = pure (Just [])
dialContact st asked mismatches g fp deadline (e : rest) = do
    late <- pastDeadline deadline
    if late then pure (Just (e : rest)) else dialContactAt st asked mismatches g fp deadline e rest

-- | 'dialContact' for one address, then the rest.
dialContactAt :: AppState -> Maybe Int -> MismatchLog -> Int -> Fingerprint -> Maybe Word64 -> InvEndpoint
              -> [InvEndpoint]
              -> IO (Maybe [InvEndpoint])
dialContactAt st asked mismatches g fp deadline e rest = do
    let cfg = asConfig st
    ik <- getOrCreateIdentity cfg
    r <- try (withDirectDial cfg (requireDirect cfg >> requireNotBlocked cfg fp) (invHost e)
            (connectWithProvider runtimeProvider (invHost e) (fromIntegral (invPort e))) $ \at -> do
        -- Version 3: the contact's knock (pinned, random knock when the
        -- fingerprint is not in the store).
        mTarget <- knockTargetFor cfg fp
        session <- boundedHandshake $
            maybe (handshakeInitiatorPinned at ik (Just fp)) (handshakeInitiatorTo at ik) mTarget
        let endpoint = transportPeerLabel (anyInfo at)
            Fingerprint fpb = fp
        sid <- addSessionSince g cfg at session endpoint (Just fpb)
        pure (sid, endpoint))
    current <- epochCurrent cfg g
    case r of
        Right (sid, endpoint) -> do
            when current (announceSession st asked sid)
            notice <- mismatchNotice mismatches
            emitStatusIfCurrent st g (notice ++ "Connected #" ++ show sid ++ " to " ++ shortFingerprint fp
                ++ " via " ++ endpoint)
            pure Nothing
        Left (ex :: SomeException)
            | isStaleWork ex -> Nothing <$ logEvent cfg "connect.contact.ignored" [("reason", "lock")]
            | otherwise -> do
                logEvent cfg "transport.contact.connect.failed"
                    [("host", invHost e), ("port", show (invPort e)), ("reason", renderRuntimeError ex)]
                noteMismatch cfg mismatches (renderHostPort (invHost e) (fromIntegral (invPort e))) ex
                dialContact st asked mismatches g fp deadline rest

-- | Join the relays @relays@ for contact @fp@ from a dial thread started
-- under lock generation @g@ (WF-09): after a lock the thread says nothing,
-- and 'joinViaRelays' throwing 'StaleWork' past a lock ends it silently.
-- @failed@ is the status when no relay connected.
joinContactRelays :: AppState -> Maybe Int -> Int -> Fingerprint -> [RelayEntry] -> String -> MismatchLog
                  -> IO Bool  -- ^ no relay reached the contact
joinContactRelays st asked g fp relays failed mismatches = do
    let cfg = asConfig st
    r <- try $ do
        requireNotBlocked cfg fp
        ik <- getOrCreateIdentity cfg
        mCap <- grantedCapability cfg fp
        case mCap of
            Nothing -> pure (Left "identity store locked")
            Just cap -> joinViaRelaysNoting (noteMismatch cfg mismatches "a relay") st g ik fp cap relays
    case r of
        Right (Right (lbl, sid)) -> do
            current <- epochCurrent cfg g
            when current (announceSession st asked sid)
            notice <- mismatchNotice mismatches
            emitStatusIfCurrent st g (notice ++ "Connected to " ++ shortFingerprint fp ++ " via " ++ lbl)
            pure False
        Right (Left reason) -> do
            logEvent cfg "transport.contact.relay.failed" [("reason", reason)]
            let Fingerprint fpb = fp
            dropLookup cfg (ContactLookup fpb)
            dialFailed st g fp mismatches (withReason reason failed)
            pure True
        Left (ex :: SomeException) -> do
            if isStaleWork ex
                then logEvent cfg "connect.contact.ignored" [("reason", "lock")]
                else emitStatusIfCurrent st g ("Failed: " ++ renderRuntimeError ex)
            pure False

-- | A contact's dial thread: what it reports goes through the generation
-- it started under, so nothing of a pre-lock dial is shown after a lock
-- (WF-09).
contactDialThread :: AppState -> IO () -> IO ()
contactDialThread st act = act `catch` \(e :: SomeException) ->
    unless (isStaleWork e) (emitStatus st ("Failed: " ++ renderRuntimeError e))

-- | The slot capability we granted a contact (see 'lookupContactHints');
-- 'Nothing' without an unlocked store.
grantedCapability :: AppConfig -> Fingerprint -> IO (Maybe ByteString)
grantedCapability cfg fp = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure Nothing
        Just store -> do
            secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
            Just <$> deriveInvitationCapability secret fp

connectGroupPeers :: AppState -> IdentityKey -> [String] -> Int -> [String] -> IO (Int, [String])
connectGroupPeers st = groupPeers st Nothing

groupPeers :: AppState -> Maybe Int -> IdentityKey -> [String] -> Int -> [String] -> IO (Int, [String])
groupPeers _ _ _ [] successes failures = pure (successes, reverse failures)
groupPeers st asked ik (p:ps) successes failures =
    ((do
        let peer = dropWhile (== ' ') p
            (h, mPort) = parseHostPort peer
        _ <- withDirectDial (asConfig st) (requireDirect (asConfig st)) h
            (case mPort of
                Just port -> connectWithProvider runtimeProvider h port
                Nothing   -> connectWithProviderTryPorts runtimeProvider h defaultPorts) $ \at -> do
                -- Group peers by address (post-MVP): pinned as a typed
                -- address is; no trust on first use here.
                g <- networkEpoch (asConfig st)
                -- The identity of this generation, not the one of the batch.
                now <- getOrCreateIdentity (asConfig st)
                (session, _) <- dialAtAddress st g at now h mPort Nothing
                sid <- addSessionSince g (asConfig st) at session (transportPeerLabel (anyInfo at)) Nothing
                announceSession st asked sid
                pure at
        groupPeers st asked ik ps (successes + 1) failures
        ) `catch` (\(_ :: SomeException) -> groupPeers st asked ik ps successes (groupFailureLabel p : failures)))

connectGroupTargets :: AppState -> [String] -> IO ()
connectGroupTargets st peers = do
    mode <- currentReachMode ((asConfig st))
    if mode == Penumbra
        then emitStatus st privateDirectRefused
        else connectGroupDirect st peers

connectGroupDirect :: AppState -> [String] -> IO ()
connectGroupDirect st peers = do
    let peers' = filter (not . null) (map (dropWhile (== ' ')) peers)
    emitStatus st ("Connecting via " ++ runtimeProviderLabel ++ " to " ++ show (length peers') ++ " peers...")
    asked <- askedNow st
    void $ forkIO $ (do
        ik <- getOrCreateIdentity (asConfig st)
        (successes, failures) <- groupPeers st asked ik peers' 0 []
        emitStatus st (formatGroupConnectStatus successes (length peers') failures)
        ) `catch` (\(e :: SomeException) -> do
            logEvent (asConfig st) "transport.group_connect.thread_error"
                [("reason", renderRuntimeError e)]
            emitStatus st ("Group connect failed: " ++ renderRuntimeError e))

defaultPortListLabel :: String
defaultPortListLabel = intercalate ", " (map show defaultPorts)

renderHostOnly :: String -> String
renderHostOnly host
    | ':' `elem` host = "[" ++ host ++ "]"
    | otherwise = host

groupFailureLabel :: String -> String
groupFailureLabel raw =
    let trimmed = dropWhile (== ' ') raw
    in if null trimmed then "<empty>" else trimmed

formatGroupConnectStatus :: Int -> Int -> [String] -> String
formatGroupConnectStatus successes total failures =
    "Group connected: " ++ show successes ++ "/" ++ show total ++ failureSuffix
  where
    failureSuffix =
        case failures of
            [] -> ""
            _ ->
                " failed: " ++ intercalate ", " shown
                    ++ if length failures > maxShown then ", ..." else ""

    maxShown = 3
    shown = take maxShown failures
