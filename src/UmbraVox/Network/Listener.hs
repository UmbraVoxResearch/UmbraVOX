-- SPDX-License-Identifier: Apache-2.0
-- | Transport-layer listener: accept loop and connection management,
-- decoupled from any TUI dependency.
--
-- The TUI wrapper ('UmbraVox.TUI.RuntimeNetwork') calls 'startListener' and
-- supplies TUI-specific callbacks.  The headless runtime calls it directly
-- with no-op or stdout callbacks.
module UmbraVox.Network.Listener
    ( startListener
    , closeListener
    , runAcceptLoop
    , ListenerCallbacks(..)
    , noopCallbacks
      -- * Inbound authorization, shared with the relayed card slot
      --   ("UmbraVox.App.RelayPark"; one state machine, review R14)
    , InboundDecision(..)
    , inboundDecision
    , registerRequestInbound
    , registerInvitedInbound
    , requestNotice
    , registerInboundPeer
      -- * Per-peer rate limiting (M23.1.1h)
    , SessionRateLimiter
    , newSessionRateLimiter
    , checkSessionRate
    ) where

import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, modifyTVar')
import Control.Exception
    ( AsyncException(ThreadKilled), SomeException, bracket, catch, displayException
    , finally, fromException, throwIO, try
    )
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.Maybe (isJust, isNothing)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.IO.Error (isUserError, ioeGetErrorString)
import System.Timeout (timeout)

import UmbraVox.App.Config (AppConfig(..), PendingRequest(..), ReachMode(..), RequestPolicy(..), SessionId
    , currentReachMode, reachModeOf)
import UmbraVox.App.Defaults (inboundHandshakeTimeoutUs, maxInboundConnections, maxPendingRequests)
import UmbraVox.App.Types (SessionInfo)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.State (CoreState(..))
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Identity.Store
    ( IdentityStore, StoredContact(..), identityStoreAcceptedContacts, identityStoreCards, identityStoreContacts
    , identityStoreIdentity, identityStoreIsBlocked, storedAccepted )
import UmbraVox.Identity.Cards (CardKind(..), CardTerms(..), OwnCard(..))
import UmbraVox.App.CardDecision
import UmbraVox.Network.ProviderCatalog (TransportProviderId, providerIdLabel)
import UmbraVox.Network.ProviderRuntime
    ( ProviderListener, activeRuntimeProvider, acceptWithProvider
    , bindListenerWithProvider, closeProviderListener
    )
import UmbraVox.Network.RateLimit
    ( RateLimiter, newRateLimiter, checkRate, defaultMessageCap )
import UmbraVox.Network.LiveRelay.Places (addressKey)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose, anyInfo, anyRefuse)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.App.CardUse (closeSpentRequests, requestCard)
import UmbraVox.App.KnockKeys (knockPolicyForStop)
import UmbraVox.Identity.LiveCards (LiveCard(..), cardQueueFull)
import UmbraVox.App.Nearby (gaveLine, nearbyAllowed, nearbyGate, nearbyOpen, releaseNearby)
import UmbraVox.App.RequestClose (closeRequestsWhere)
import UmbraVox.Protocol.Handshake
    ( InboundPeer(..), KnockKind(..), KnockPolicy(..), NearbyGate(..), fingerprint, handshakeResponderWith
    , knockRefused )

-- | Callbacks supplied by the caller to handle presentation-layer side-effects.
data ListenerCallbacks = ListenerCallbacks
    { lcOnStatus     :: String -> IO ()
      -- ^ Called with a human-readable status message (e.g. to update a TUI
      --   status bar or write to stdout).
    , lcOnNewSession :: SessionId -> IO ()
      -- ^ Called after a new session is established (e.g. to scroll the TUI
      --   contact list to the last entry, or do nothing in headless mode).
    , lcAddSession   :: AppConfig -> AnyTransport -> ChatSession -> String -> Maybe ByteString
                     -> IO SessionId
      -- ^ The last argument: the pinned contact (full fingerprint bytes)
      -- whose identity key the handshake authenticated, if any.
      -- ^ Register a new session with the application (e.g. via
      --   'UmbraVox.TUI.Actions.Session.addSession' in TUI mode).
    , lcAddRequest   :: AppConfig -> AnyTransport -> ChatSession -> String
                     -> (SessionInfo -> PendingRequest) -> IO SessionId
      -- ^ Register a contact request (CONTACT-CARD.md section 4), out of
      --   the session list ('UmbraVox.TUI.Requests.registerRequest').
    , lcAcceptNow    :: AppConfig -> SessionId -> IO ()
      -- ^ Accept a request just registered, as the user's Accept does: the
      --   knock of a one-person invitation ("UmbraVox.App.CardDecision").
    }

-- | No-op callbacks suitable for headless / test contexts.
noopCallbacks :: ListenerCallbacks
noopCallbacks = ListenerCallbacks
    { lcOnStatus     = \_ -> pure ()
    , lcOnNewSession = \_ -> pure ()
    , lcAddSession   = \_ _ _ _ _ -> pure 0
    , lcAddRequest   = \_ t _ _ _ -> anyClose t >> ioError (userError "no requests here")
    , lcAcceptNow    = \_ _ -> pure ()
    }

--------------------------------------------------------------------------------
-- Internal helpers

renderRuntimeError :: SomeException -> String
renderRuntimeError err =
    case fromException err of
        Just ioErr
            | isUserError ioErr -> ioeGetErrorString ioErr
            | otherwise         -> displayException ioErr
        Nothing -> displayException err

runtimeProvider :: TransportProviderId
runtimeProvider = activeRuntimeProvider

runtimeProviderLabel :: String
runtimeProviderLabel = providerIdLabel runtimeProvider

-- | Maximum number of simultaneous connections allowed from a single source
-- ('addressKey': an IPv4 address or an IPv6 /64).
maxPerIpConnections :: Int
maxPerIpConnections = 5

--------------------------------------------------------------------------------
-- Accept loop

-- | Atomically increment the per-IP connection count for a host.
-- Returns the new count.
incIpCount :: TVar (Map.Map String Int) -> String -> IO Int
incIpCount ipCountVar host = atomically $ do
    m <- readTVar ipCountVar
    let n = Map.findWithDefault 0 host m + 1
    modifyTVar' ipCountVar (Map.insert host n)
    pure n

-- | Atomically decrement the per-IP connection count for a host.
-- Removes the entry when the count reaches zero.
decIpCount :: TVar (Map.Map String Int) -> String -> IO ()
decIpCount ipCountVar host = atomically $
    modifyTVar' ipCountVar $ \m ->
        let n = Map.findWithDefault 0 host m - 1
        in if n <= 0 then Map.delete host m else Map.insert host n m

acceptLoopCore
    :: CoreState
    -> ListenerCallbacks
    -> IdentityKey
    -> Int
    -> TVar Int
    -> TVar (Map.Map String Int)
    -> ProviderListener
    -> IO ()
acceptLoopCore cs cbs ik port connCount ipCount listener = do
    let cfg = csConfig cs
    running <- readIORef (csRunning cs)
    when running $ do
        logEvent cfg "listener.awaiting_transport" [("port", show port)]
        at <- acceptWithProvider listener
        count <- atomically (readTVar connCount)
        -- Check global connection limit first.
        if count >= maxInboundConnections
          then do
            logEvent cfg "listener.connection_limit"
                [("port", show port), ("active", show count)]
            refuse at
          else do
            -- Check per-IP connection limit.
            -- Finding:      No per-IP connection rate limiting allowed a single
            --               attacker to exhaust maxInboundConnections.
            -- Vulnerability: An attacker from one IP could open connections until
            --               the global limit was hit, denying service to all other
            --               peers.
            -- Fix:          Count active connections per remote IP; reject new
            --               connections from an IP that already has
            --               maxPerIpConnections active connections.
            -- Verified:     ipCount is incremented before the handshake thread
            --               starts and decremented in its finally block.
            let peerInfo = anyInfo at
                -- IPv6 by /64, as a live relay counts places.
                peerHost = addressKey peerInfo
            ipCountForHost <- atomically $ do
                m <- readTVar ipCount
                pure (Map.findWithDefault 0 peerHost m)
            reach <- currentReachMode cfg
            if reach == Penumbra
              then do
                -- T04 item 5: relay-only takes no direct connection in.
                logEvent cfg "listener.private_refused" [("port", show port)]
                refuse at
            else if ipCountForHost >= maxPerIpConnections
              then do
                logEvent cfg "listener.per_ip_limit"
                    [ ("port",    show port)
                    , ("ip",      peerHost)
                    , ("active",  show ipCountForHost)
                    ]
                refuse at
              else do
                atomically (modifyTVar' connCount (+ 1))
                _ <- incIpCount ipCount peerHost
                logEvent cfg "transport.accepted.pre_auth"
                    [("port", show port), ("provider", runtimeProviderLabel)]
                void $ forkIO $
                    flip finally (atomically (modifyTVar' connCount (subtract 1))
                                  >> decIpCount ipCount peerHost) $
                        inboundHandshake cfg cbs ik port at peerHost reach
        acceptLoopCore cs cbs ik port connCount ipCount listener
  where
    -- Never a graceful close here: it waits for the peer, and every other
    -- connection waits for this loop.
    refuse = anyRefuse

-- | The inbound handshake of one accepted connection, bounded in time; a
-- connection whose handshake fails or times out is closed.
inboundHandshake
    :: AppConfig -> ListenerCallbacks -> IdentityKey -> Int -> AnyTransport -> String
    -> ReachMode -> IO ()
inboundHandshake cfg cbs ik port at peerHost reach = do
    peerRef <- newIORef Nothing
    -- Finding:      (expert review 2026-12-17, T1/P3) the
    --               inbound handshake had no time limit.
    -- Vulnerability: a peer that connects and never speaks
    --               held its slot for ever; about 13
    --               addresses (5 each, 64 in all) shut out
    --               every inbound peer, contacts included.
    -- Fix:          the whole handshake is bounded by
    --               inboundHandshakeTimeoutUs; on expiry
    --               the connection is closed and its slot
    --               freed (the finally in acceptLoopCore).
    -- Verified:     Hardening/TCP testSilentPeersReleased:
    --               five silent connections fill the
    --               per-address limit, and a real peer
    --               connects once the bound has passed.
    -- Handshake version 3 (owner decision 2026-12-18,
    -- F1; MVP-S08): in every setting a first message
    -- without a contact's knock (or, with requests set to
    -- card, our card's) is closed before a byte is sent.
    -- A failed handshake closes the connection.
    base <- knockPolicyForStop cfg ik reach
    decisionRef <- newIORef RefuseInbound
    withNearby cfg (anyInfo at) base $ \policy noRequest -> do
        rSession <- try $ timeout inboundHandshakeTimeoutUs $
            handshakeResponderWith at ik policy $ \p -> do
                writeIORef peerRef (Just (ipX25519 p))
                d <- inboundDecision cfg cbs p
                writeIORef decisionRef d
                pure (d /= RefuseInbound)
        case rSession of
            Left (e :: SomeException) -> do
                let refusedKnock = knockRefusal e
                logEvent cfg (if refusedKnock then "listener.knock_refused"
                                  else "listener.handshake_failed")
                    [("port", show port)]
                when refusedKnock $ lcOnStatus cbs
                    "Refused a connection without a contact's knock"
                anyClose at `catch` \(_ :: SomeException) -> pure ()
            Right Nothing -> do
                logEvent cfg "listener.handshake_timeout"
                    [("port", show port), ("ip", peerHost)]
                anyClose at
            Right (Just session) -> do
                d <- readIORef decisionRef
                case d of
                    AcceptRequest p -> registerRequestInbound cfg cbs at session p
                    AcceptInvited p -> registerInvitedInbound cfg cbs at session p
                    -- The user's own identity completed a handshake: the probe
                    -- of a learned address (WF-08).  Nothing is registered.
                    CompleteAndClose -> do
                        logEvent cfg "listener.own_probe" [("port", show port)]
                        anyClose at `catch` \(_ :: SomeException) -> pure ()
                    _ -> registerInbound cfg cbs port at peerRef session
        refused <- (== RefuseInbound) <$> readIORef decisionRef
        -- Our identity went out and nothing came of it: said after the lines
        -- above, so that it stays on screen.
        when (refused || either (const True) isNothing rSession) $
            noRequest >>= mapM_ (lcOnStatus cbs)

-- | Run a handshake with the nearby gate of @source@ added to @policy@
-- (A8).  A place reserved for a nearby request is given back when @act@
-- ends.  The second argument of @act@ is the line to show when no request
-- came of the handshake: 'Just' only if our identity went to a nearby
-- device.
withNearby :: AppConfig -> String -> KnockPolicy -> (KnockPolicy -> IO (Maybe String) -> IO a) -> IO a
withNearby cfg source policy act = do
    heldRef <- newIORef False
    gaveRef <- newIORef False
    let gate g = g { ngAdmit = ngAdmit g >>= \ok -> ok <$ writeIORef heldRef ok
                   , ngGave = writeIORef gaveRef True }
        noRequest = do
            gave <- readIORef gaveRef
            if gave then Just <$> gaveLine cfg source else pure Nothing
    act policy { kpNearby = fmap gate <$> nearbyGate cfg source } noRequest
        `finally` (readIORef heldRef >>= (`when` releaseNearby cfg))

-- | What a new request says: the way to it.  No code and no claimed name:
-- the details show both (L22-22).
requestNotice :: String
requestNotice = "New request: F4, Contact Requests"

-- | Register a contact request: out of the session list, shown in Contact
-- Requests for the user to accept, decline or block.
registerRequestInbound :: AppConfig -> ListenerCallbacks -> AnyTransport -> ChatSession -> InboundPeer -> IO ()
registerRequestInbound = registerKnock False

-- | 'registerRequestInbound' for a knock that is accepted without the user.
-- It is a request for a moment, so that the acceptance is the one Accept
-- makes: contact and card in one store write, or neither.
registerInvitedInbound :: AppConfig -> ListenerCallbacks -> AnyTransport -> ChatSession -> InboundPeer -> IO ()
registerInvitedInbound = registerKnock True

registerKnock
    :: Bool -> AppConfig -> ListenerCallbacks -> AnyTransport -> ChatSession -> InboundPeer -> IO ()
registerKnock invited cfg cbs at session p = do
    card <- requestCard cfg (ipCard p)
    -- A card that ended while the handshake ran: closed, nothing said.
    if ipKnock p == KnockedWithCard && isNothing card
        then anyClose at `catch` \(_ :: SomeException) -> pure ()
        else registerCardRequest invited cfg cbs at session p card

registerCardRequest
    :: Bool -> AppConfig -> ListenerCallbacks -> AnyTransport -> ChatSession -> InboundPeer -> Maybe LiveCard
    -> IO ()
registerCardRequest invited cfg cbs at session p card = do
    now <- (round <$> getPOSIXTime) :: IO Int
    let addr = anyInfo at
        mk si = PendingRequest
            { prX25519 = ipX25519 p, prEd25519 = ipEd25519 p, prAddress = addr, prSince = now
            , prByCard = ipKnock p == KnockedWithCard, prByNearby = ipKnock p == KnockedNearby
            , prCard = card
            , prClaimedName = Nothing
            , prSession = si }
    r <- try (lcAddRequest cbs cfg at session addr mk)
    case r of
        Left (e :: SomeException) -> do
            anyClose at `catch` \(_ :: SomeException) -> pure ()
            lcOnStatus cbs ("Contact request refused: " ++ displayException e)
        Right sid -> do
            -- Find Nearby, relay-only, offline or lock changed while the
            -- handshake ran (A8).  The ten minutes running out closes nothing.
            open <- nearbyAllowed cfg
            unless open $ void (closeRequestsWhere cfg prByNearby)
            if invited then lcAcceptNow cbs cfg sid else announceRequest cfg cbs card

announceRequest :: AppConfig -> ListenerCallbacks -> Maybe LiveCard -> IO ()
announceRequest cfg cbs card = do
    -- A one-use card used while the handshake ran: closed as well.
    spent <- closeSpentRequests cfg card
    unless spent $ lcOnStatus cbs requestNotice

-- | Register an authenticated inbound session.
registerInbound
    :: AppConfig -> ListenerCallbacks -> Int -> AnyTransport -> IORef (Maybe ByteString)
    -> ChatSession -> IO ()
registerInbound cfg cbs port at peerRef session = do
    mKey <- readIORef peerRef
    registerInboundPeer cfg cbs port at mKey session

-- | 'registerInbound' for a peer known by the X25519 key the handshake
--   authenticated: the listener's, or a relayed circuit's
--   ("UmbraVox.App.RelayPark").
registerInboundPeer
    :: AppConfig -> ListenerCallbacks -> Int -> AnyTransport -> Maybe ByteString -> ChatSession -> IO ()
registerInboundPeer cfg cbs port at mKey session = do
    let info = anyInfo at
        peerLabel = if null info then "peer:" ++ show port else info
    mFp <- sessionPeerKey cfg mKey
    -- Registration refuses a direct session in
    -- relay-only (security review H1); the refusal
    -- is shown, never thrown out of this thread.
    rAdd <- try (lcAddSession cbs cfg at session peerLabel mFp)
    case rAdd of
        Left (e :: SomeException) -> do
            anyClose at `catch` \(_ :: SomeException) -> pure ()
            lcOnStatus cbs ("Inbound session refused: " ++ displayException e)
        Right sid -> do
            lcOnNewSession cbs sid
            lcOnStatus cbs ("Session #" ++ show sid)

-- | Which inbound identity keys may connect, by the reach mode the two
-- privacy settings mean (MVP-S08: requests none or card, relay-only).
--
-- Finding (expert review 2026-12-17, T3; the legacy mode table in
--   UNVERIFIED-CONTACTS.md): Twilight accepted every unknown key; its
--   key-change check was keyed on the peer's source port, new on every
--   connection, so it never fired.  Dusk checked a legacy trust table that
--   invitation contacts are never in, so contacts could not connect in.
-- Vulnerability: the strict build's default mode took sessions from anyone,
--   and the "contacts only" mode refused the user's own contacts.
-- Fix: both modes accept exactly the identity-store contacts (by the X25519
--   identity key the handshake authenticated).  Twilight refuses other keys
--   unless they knock with the user's contact card, and then they are a
--   request the user answers (AT-06 W5): never an automatic acceptance.
--   Requests none is the default (owner decision 2026-12-17, the slider).
--   Relay-only (Penumbra) takes no direct connection in (refused before
--   the handshake); contacts only, in case one gets this far.
-- Verified: hardening-tcp testUnknownPeerRefusedByDefault (an unknown key is
--   refused with requests none and card, a contact is accepted); requests:
--   testCardRequestAccepted, testRequestBlocked, testCardRequestInTwilight,
--   testTrustOnFirstUse (no setting takes a stranger without our card).
-- Owner decision 2026-12-18 (CONTACT-CARD.md; MVP-S04/S08): a blocked key
--   is refused in every setting, before the PQXDH computation; a contact is
--   accepted; with requests set to card, a holder of our card becomes a
--   request (at most 'maxPendingRequests', one per key); every other
--   unknown key is refused.  No setting accepts a stranger or takes a
--   request from anyone; nearby requests are a separate switch that lasts
--   ten minutes (A8, L22-05, "UmbraVox.App.Nearby").
--
-- The same decision is taken for a circuit that joined the card's slot at
-- a relay (A5, 2026-12-19; "UmbraVox.App.RelayPark"),
-- so the rule is read from the request setting, not from the reach mode:
-- with relay-only on and requests set to card, a card request arrives
-- through a relay (the direct listener takes none there, before the
-- handshake).  The mode is only named in the refusal.
inboundDecision :: AppConfig -> ListenerCallbacks -> InboundPeer -> IO InboundDecision
inboundDecision cfg cbs peer = do
    policy <- readIORef (cfgRequestPolicy cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    own <- isOwnKey cfg (ipX25519 peer)
    blocked <- isBlockedKey cfg (ipX25519 peer)
    known <- isStoredContact cfg (ipX25519 peer)
    let mode = reachModeOf policy relayOnly
    -- Our own identity: never a session and never a request with ourselves.
    -- Only a peer holding our identity secret completes the handshake (the
    -- key confirmation), which is our own probe of a learned address; it
    -- is answered, then closed.
    if own then pure CompleteAndClose
    else if blocked then RefuseInbound <$ refuseBlocked cfg cbs (ipX25519 peer)
    else if known then pure AcceptSession
    else case policy of
        RequestsCard | ipKnock peer == KnockedWithCard -> cardDecision cfg cbs peer
        -- A nearby request: the ten-minute switch, not the request setting.
        _ | ipKnock peer == KnockedNearby -> do
            open <- nearbyOpen cfg
            if open then requestDecision cfg cbs peer else pure RefuseInbound
        _ -> boolDecision <$> contactsOnly cfg cbs (show mode) (ipX25519 peer)

-- | What the listener does with an authenticated initiator.
-- 'CompleteAndClose': the handshake runs to the responder's key
-- confirmation, then the connection is closed and nothing is registered
-- (the user's own identity, which only the user's own probe of a learned
-- address presents; WF-08, CONTACT-CARD.md section 3).
data InboundDecision
    = RefuseInbound
    | AcceptSession
    | AcceptRequest !InboundPeer
    | AcceptInvited !InboundPeer  -- ^ a request accepted at once
    | CompleteAndClose
    deriving stock (Eq, Show)

boolDecision :: Bool -> InboundDecision
boolDecision ok = if ok then AcceptSession else RefuseInbound

-- | A card holder's request: accepted at once, asked or refused by
-- 'decideKnock'.
cardDecision :: AppConfig -> ListenerCallbacks -> InboundPeer -> IO InboundDecision
cardDecision cfg cbs peer = requestCard cfg (ipCard peer)
    >>= maybe (pure RefuseInbound) (\card -> knockFacts cfg card peer >>= verdict . decideKnock)
  where
    verdict = \case
        AcceptAtOnce -> pure (AcceptInvited peer)
        AskFirst -> pure (AcceptRequest peer)
        Refuse RefuseWaiting -> refuseRequest cfg cbs True peer
        Refuse RefuseFull -> refuseRequest cfg cbs False peer
        _ -> pure RefuseInbound

-- | The facts about a knock with the live card @card@.  Own and blocked keys
-- and accepted contacts were dealt with before.
knockFacts :: AppConfig -> LiveCard -> InboundPeer -> IO KnockFacts
knockFacts cfg card peer = do
    pending <- Map.elems <$> readIORef (cfgRequests cfg)
    locked <- readIORef (cfgLocked cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreContacts mStore
    terms <- cardTermsOf mStore card
    let mine = ipX25519 peer
        same r = fmap lcToken (prCard r) == Just (lcToken card)
        -- A pending row of the same keys is not yet a contact: crossed
        -- invitations are accepted as a stranger's.
        others = [ (scEd25519Public c, scX25519Public c) | c <- contacts
                 , storedAccepted c || scX25519Public c /= mine || scEd25519Public c /= ipEd25519 peer ]
    pure KnockFacts
        { kfOwnKey = False, kfBlocked = False
        , kfRelation = relationOf others (ipEd25519 peer) mine
        , kfRequestsOn = not locked && isJust mStore
        , kfCard = Just terms
        , kfWaiting = any ((== mine) . prX25519) pending
        , kfFull = length pending >= maxPendingRequests || cardQueueFull (Just card) (map prCard pending)
        , kfOthersWait = any (\r -> same r && prX25519 r /= mine) pending }

-- | The card's kind and "Ask me first"; the general card asks.
cardTermsOf :: Maybe IdentityStore -> LiveCard -> IO (CardKind, Bool)
cardTermsOf mStore card = case (lcKind card, mStore) of
    (Just kind, Just store) -> do
        cards <- identityStoreCards store
        pure (kind, all (ctAsk . ocTerms) [ c | c <- cards, ocToken c == lcToken card ])
    _ -> pure (CardReusable, True)

-- | A request, unless the table is full or this key already waits.
requestDecision :: AppConfig -> ListenerCallbacks -> InboundPeer -> IO InboundDecision
requestDecision cfg cbs peer = do
    pending <- readIORef (cfgRequests cfg)
    let waiting = any ((== ipX25519 peer) . prX25519) (Map.elems pending)
    if waiting || Map.size pending >= maxPendingRequests
        then refuseRequest cfg cbs waiting peer
        else pure (AcceptRequest peer)

refuseRequest :: AppConfig -> ListenerCallbacks -> Bool -> InboundPeer -> IO InboundDecision
refuseRequest cfg cbs waiting peer = do
    logEvent cfg "listener.request_refused" [("reason", if waiting then "pending" else "limit")]
    lcOnStatus cbs ("Refused a contact request from " ++ take 8 (fingerprint (ipX25519 peer))
        ++ (if waiting then " (one already waits)" else " (too many pending)"))
    pure RefuseInbound

-- | A blocked key: refused and said so.
refuseBlocked :: AppConfig -> ListenerCallbacks -> ByteString -> IO Bool
refuseBlocked cfg cbs peerKey = do
    logEvent cfg "listener.blocked_key_refused" [("key", take 16 (fingerprint peerKey))]
    lcOnStatus cbs ("Refused a blocked key " ++ take 8 (fingerprint peerKey))
    pure False

-- | Whether an X25519 identity key is on the unlocked store's blocked list.
isBlockedKey :: AppConfig -> ByteString -> IO Bool
isBlockedKey cfg key = do
    mStore <- readIORef (cfgIdentityStore cfg)
    maybe (pure False) (`identityStoreIsBlocked` key) mStore

-- | Accept a contact's key only; refuse and say so otherwise.
contactsOnly :: AppConfig -> ListenerCallbacks -> String -> ByteString -> IO Bool
contactsOnly cfg cbs modeName peerKey = do
    known <- isStoredContact cfg peerKey
    if known
        then pure True
        else do
            logEvent cfg "listener.unknown_key_refused"
                [("mode", modeName), ("key", take 16 (fingerprint peerKey))]
            lcOnStatus cbs ("Refused a connection from an unknown key "
                ++ take 8 (fingerprint peerKey) ++ " (contacts only)")
            pure False

-- | The responder's own refusal of a first message without a contact's knock.
knockRefusal :: SomeException -> Bool
knockRefusal e = case fromException e of
    Just ioErr | isUserError ioErr -> ioeGetErrorString ioErr == knockRefused
    _ -> False

-- | Whether a key is the user's own X25519 identity key (the unlocked
-- store's identity); without a store it is nobody's.
isOwnKey :: AppConfig -> ByteString -> IO Bool
isOwnKey cfg key = do
    mStore <- readIORef (cfgIdentityStore cfg)
    pure $ case mStore of
        Nothing -> False
        Just store -> constantEq key (ikX25519Public (identityStoreIdentity store))

-- | Whether a key is the X25519 identity key of a contact in the unlocked
-- identity store.  Without an unlocked store there are no contacts, so
-- nothing is accepted by the contacts-only modes.
isStoredContact :: AppConfig -> ByteString -> IO Bool
isStoredContact cfg key = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure False
        Just store -> do
            -- Accepted contacts only (UVS-04, finding WF-04): a stored but
            -- pending identity is not a contact; it can only arrive as a
            -- request, where the stop allows one.
            contacts <- identityStoreAcceptedContacts store
            pure (any (constantEq key . scX25519Public) contacts)

-- | The pinned contact an inbound session is with, by the X25519 identity
-- key the handshake authenticated: a switch to relay-only reconnects it by
-- relay, and relay notices are exchanged with it.
sessionPeerKey :: AppConfig -> Maybe ByteString -> IO (Maybe ByteString)
sessionPeerKey cfg mKey = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case (mKey, mStore) of
        (Just key, Just store) -> do
            contacts <- identityStoreAcceptedContacts store
            pure $ case [ fp | c <- contacts, constantEq key (scX25519Public c)
                             , let Fingerprint fp = scFingerprint c ] of
                (fp : _) -> Just fp
                [] -> Nothing
        _ -> pure Nothing

listenerWorkerCore
    :: CoreState
    -> ListenerCallbacks
    -> IdentityKey
    -> Int
    -> MVar (Either SomeException ())
    -> IO ()
listenerWorkerCore cs cbs ik port started = do
    let cfg = csConfig cs
    bound <- try (bindListenerWithProvider runtimeProvider port)
    putMVar started (either Left (const (Right ())) bound)
    case bound of
        Left e -> throwIO e
        Right listener -> do
            connCount <- newTVarIO 0
            ipCount   <- newTVarIO Map.empty
            (((acceptLoopCore cs cbs ik port connCount ipCount listener)
                `finally` closeProviderListener listener)
                `catch` (\(e :: SomeException) -> do
                    logEvent cfg "listener.stop"
                        [ ("port",     show port)
                        , ("provider", runtimeProviderLabel)
                        , ("reason",   renderRuntimeError e)
                        ]
                    -- A deliberate close ('closeListener') is shown by the
                    -- status bar (IN OFF), not as a failure.
                    case fromException e of
                        Just ThreadKilled -> pure ()
                        _ -> lcOnStatus cbs ("Listener stopped: " ++ renderRuntimeError e)))
                `finally` (myThreadId >>= clearListenerEntry cfg)

-- | Forget the listener thread @tid@, only if it is still the recorded one:
-- a stopped listener's clean-up never erases a newer listener's entry.
clearListenerEntry :: AppConfig -> ThreadId -> IO ()
clearListenerEntry cfg tid =
    atomicModifyIORef' (cfgListenerThread cfg) (\m -> (if m == Just tid then Nothing else m, ()))

-- | Close the listener and wait (at most 2 s) until its port is closed, so
-- that a listener started next can bind it (the privacy switches close and
-- reopen it; review 2026-12-17, F3/F4).
closeListener :: AppConfig -> IO ()
closeListener cfg = do
    mTid <- readIORef (cfgListenerThread cfg)
    case mTid of
        Nothing -> pure ()
        Just tid -> do
            killThread tid
            let wait :: Int -> IO ()
                wait n = do
                    cur <- readIORef (cfgListenerThread cfg)
                    if cur == Just tid && n > 0 then threadDelay 10000 >> wait (n - 1) else pure ()
            wait 200
            clearListenerEntry cfg tid

--------------------------------------------------------------------------------
-- Public API

-- | Start a listener on the given port if one is not already running.
--
-- Returns 'True' if a new listener was started, 'False' if one was already
-- running (or if binding failed).  The supplied 'ListenerCallbacks' are used
-- for all status and session-selection notifications.
startListener
    :: CoreState
    -> ListenerCallbacks
    -> IdentityKey
    -> Int
    -> String        -- ^ source label for logging (e.g. "headless", "settings")
    -> IO Bool
startListener cs cbs ik port source = do
    let cfg = csConfig cs
    mTid <- readIORef (cfgListenerThread cfg)
    case mTid of
        Just _ -> do
            logEvent cfg "listener.start.skipped"
                [ ("port",   show port)
                , ("source", source)
                , ("reason", "already_running")
                ]
            -- At start the first question may have opened it already:
            -- nothing the user needs to hear.
            when (source /= "startup") $
                lcOnStatus cbs ("Listener already running on " ++ show port)
            pure False
        Nothing -> do
            logEvent cfg "listener.start"
                [ ("port",     show port)
                , ("source",   source)
                , ("provider", runtimeProviderLabel)
                ]
            started <- newEmptyMVar
            tid <- forkIO (listenerWorkerCore cs cbs ik port started)
            result <- takeMVar started
            case result of
                Left e -> do
                    logEvent cfg "listener.start.failed"
                        [ ("port",     show port)
                        , ("source",   source)
                        , ("provider", runtimeProviderLabel)
                        , ("reason",   renderRuntimeError e)
                        ]
                    lcOnStatus cbs ("Listener failed to start: " ++ renderRuntimeError e)
                    pure False
                Right () -> do
                    writeIORef (cfgListenerThread cfg) (Just tid)
                    lcOnStatus cbs ("Listening via " ++ runtimeProviderLabel
                                   ++ " on " ++ show port ++ "...")
                    pure True

-- | Blocking accept loop: bind to @port@, accept connections forever (or
--   until the thread is killed or an exception propagates).
--
--   Intended for use with 'forkIO' when the caller manages the thread
--   lifetime directly (e.g. in tests or the legacy TUI accept-loop path).
runAcceptLoop :: CoreState -> ListenerCallbacks -> IdentityKey -> Int -> IO ()
runAcceptLoop cs cbs ik port = do
    connCount <- newTVarIO 0
    ipCount   <- newTVarIO Map.empty
    bracket
        (bindListenerWithProvider runtimeProvider port)
        closeProviderListener
        (acceptLoopCore cs cbs ik port connCount ipCount)

------------------------------------------------------------------------
-- Per-peer rate limiting (M23.1.1h)
------------------------------------------------------------------------

-- | A per-session rate limiter.  Create one per accepted peer session
-- and call 'checkSessionRate' before processing each inbound message.
-- If the peer exceeds 'defaultMessageCap' messages/sec, subsequent
-- messages are dropped for the remainder of the one-second window.
type SessionRateLimiter = RateLimiter

-- | Create a new per-session rate limiter with 'defaultMessageCap'.
newSessionRateLimiter :: IO SessionRateLimiter
newSessionRateLimiter = newRateLimiter defaultMessageCap

-- | Check whether an inbound message from this session should be
-- accepted under the per-peer rate cap.
--
-- @checkSessionRate limiter now@ returns 'True' if accepted, 'False'
-- if the message should be silently dropped.  @now@ is POSIX seconds.
checkSessionRate :: SessionRateLimiter -> Word64 -> IO Bool
checkSessionRate = checkRate
