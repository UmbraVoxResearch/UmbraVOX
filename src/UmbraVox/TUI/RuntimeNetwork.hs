-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeNetwork
    ( getOrCreateIdentity
    , acceptLoopTUI
    , connectToPeer
    , connectToContact
    , connectWithCard
    , startListenerIfNeeded
    , inboundPathOpen
    , syncListener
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
    , startPresenceSync
    , stopPresenceSync
      -- * For tests
    , PresenceInputs(..)
    , presenceInputs
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, SomeException, catch, displayException, fromException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (intercalate, isInfixOf, nub, stripPrefix)
import Data.Maybe (fromMaybe)
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.App.Shutdown
    ( epochCurrent, isStaleWork, lockedRefused, networkEpoch, refuseStale, stopPresenceRuntime )
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isUserError, ioeGetErrorString)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin
    ( Fingerprint(..), InvEndpoint(..), InvRelay(..), parseFingerprint, shortFingerprint
    , deriveInvitationCapability, identityFingerprint )
import UmbraVox.Identity.Card (ContactCard(..), cardFingerprint, parseContactCardURI)
import UmbraVox.Identity.Store
    ( ContactState(..), IdentityStore, StoreError(..), StoredContact(..), identityStoreAcceptedContacts
    , identityStoreContacts, identityStoreDHTSecret, identityStoreIdentity, identityStoreSetDHTSecret
    , lookupContact, storedAccepted )
import UmbraVox.Network.DHT (DHTState)
import UmbraVox.Network.DHT.DNSBootstrap (lookupBootstrapSpecs)
import UmbraVox.Network.DHT.Service
    ( DHTService(..), DHTServiceConfig(..), defaultDHTServiceConfig, serviceNodeSpec )
import UmbraVox.Network.DHT.Transport
    ( DHTNodeIdentity(..), DHTTransport, genNodeIdentity, mkNodeIdentity )
import UmbraVox.Network.Discovery (DiscoveryManager(..), DiscoverySource(..), startDHTWith, stopDHT)
import UmbraVox.Network.PresenceHint (PresenceHint(..), directEndpoints)
import UmbraVox.Network.PresenceSync
    ( ContactSlot(..), PresenceResolution(..), publishPresenceRound, resolveContactPresence )
import UmbraVox.Network.Listener
    ( ListenerCallbacks(..), closeListener, startListener, runAcceptLoop )
import UmbraVox.Network.ProviderCatalog (TransportProviderId, providerIdLabel)
import UmbraVox.Network.ProviderRuntime
    ( activeRuntimeProvider, connectWithProvider
    , connectWithProviderTryPorts, connectWithProviderTryPortsProgress
    )
import UmbraVox.Network.TransportClass (AnyTransport, anyInfo)
import UmbraVox.Protocol.Encoding (defaultPorts, parseHostPort, renderHostPort)
import UmbraVox.TUI.Actions (addSession, selectLast)
import UmbraVox.App.Startup (addPendingContact)
import qualified UmbraVox.Chat.Contacts as Contacts
import UmbraVox.TUI.Actions.Session (addSessionFor, directDialAllowed, withDirectDial)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.App.KnockKeys (knockTargetAt, knockTargetFor)
import UmbraVox.TUI.Handshake
    ( KnockTarget(..), genIdentity, handshakeInitiator, handshakeInitiatorLearn, handshakeInitiatorPinned
    , handshakeInitiatorTo )
import UmbraVox.TUI.ContactCard (cardStoredContact)
import UmbraVox.TUI.Requests (registerRequest)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeRelay (joinViaRelays, recordRelayOffers, relayHints)
import UmbraVox.TUI.RuntimeSettings (restartMDNS)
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
    case stripPrefix (runtimeProviderLabel ++ ":") info of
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

-- | Build 'ListenerCallbacks' that write to the TUI status bar and
--   scroll the contact list to the last entry.
-- | The lock generation the listener is started under is read once here:
-- a handshake thread of this listener that finishes after a lock (also
-- after the unlock) shows nothing, selects nothing and registers nothing
-- (WF-09; 'refuseStale').
tuiCallbacks :: AppState -> IO ListenerCallbacks
tuiCallbacks st = do
    let cfg = asConfig st
    g <- networkEpoch cfg
    let whenCurrent act = do
            ok <- epochCurrent cfg g
            when ok act
        stale t = refuseStale cfg g t >> pure ()
    pure ListenerCallbacks
        { lcOnStatus     = \m -> whenCurrent (emitStatus st m)
        , lcOnNewSession = whenCurrent (selectLast st)
        , lcAddSession   = \c t s n fp -> stale t >> addSessionFor c t s n fp
        , lcAddRequest   = \c t s n mk -> stale t >> registerRequest c t s n mk
        }

-- | Thin TUI wrapper around 'Network.Listener.startListener'.
--   Supplies TUI-specific callbacks for status updates and session selection.
startListenerIfNeeded :: AppState -> IdentityKey -> Int -> String -> IO Bool
startListenerIfNeeded st ik port source = do
    cbs <- tuiCallbacks st
    startListener (asCoreState st) cbs ik port source

-- | Whether anything tells anyone where to reach us directly: an
-- advertised endpoint (invitations and presence carry it) or LAN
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
    advertised <- readIORef (cfgAdvertisedEndpoints cfg)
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
acceptLoopTUI st ik port = do
    cbs <- tuiCallbacks st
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
-- section 6): a card of a contact connects to that contact; otherwise the
-- card's addresses are dialled with the card's knock, pinned to the card's
-- identity.  The peer sees a request (with requests set to card); here the card's
-- identity is stored as an UNVERIFIED contact, so its key is pinned from
-- now on.
connectWithCard :: AppState -> String -> IO ()
connectWithCard st raw = do
    mCard <- parseContactCardURI raw
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    contacts <- maybe (pure []) identityStoreContacts mStore
    case (mCard, mfp) of
        -- An accepted contact connects as one; a pending or unknown
        -- identity sends a request with the card (finding WF-01: a pending
        -- row no longer takes the contact path, which refused it).
        (Just card, Just fp)
            | Just c <- lookupContact fp contacts, storedAccepted c -> connectToContact st fp
            | null (ccEndpoints card) -> emitStatus st "The contact card has no address to connect to"
            | otherwise -> void (forkIO (dialCard st card fp))
        _ -> emitStatus st "Not a valid contact card (umbravox://card#...)"

-- | Dial a card's addresses in turn with its knock; the first session wins.
-- The card's identity is stored pending before the first dial (our request
-- is our consent), so the peer's acceptance notice finds it.  The lock
-- generation is read first: once a lock happened, the dial says nothing
-- and its connection is refused where it registers (WF-09).
dialCard :: AppState -> ContactCard -> Fingerprint -> IO ()
dialCard st card fp = do
    let cfg = asConfig st
    g <- networkEpoch cfg
    stored <- addPendingContact cfg (cardStoredContact card fp)
    let target = KnockTarget { ktFingerprint = fp, ktX25519 = ccX25519Public card
                             , ktSalt = BS.empty, ktCardToken = ccToken card }
        Fingerprint fpb = fp
        attempt (InvEndpoint h p) = try $ withDirectDial cfg (requireDirect cfg) h
            (connectWithProvider runtimeProvider h (fromIntegral p)) $ \at -> do
                ik <- getOrCreateIdentity cfg
                session <- handshakeInitiatorTo at ik target
                addSessionFor cfg at session (transportPeerLabel (anyInfo at)) (Just fpb)
        go [] lastErr = emitStatusIfCurrent st g ("Failed: " ++ lastErr)
        go (e : es) _ = do
            r <- attempt e
            case r of
                Left (ex :: SomeException)
                    | isStaleWork ex -> logEvent cfg "connect.card.ignored" [("reason", "lock")]
                    | otherwise -> go es (renderRuntimeError ex)
                Right sid -> do
                    current <- epochCurrent cfg g
                    when current (selectLast st)
                    emitStatusIfCurrent st g ("Request sent #" ++ show sid ++ " with a contact card to "
                        ++ shortFingerprint fp
                        ++ ": pending until accepted; your messages wait until then"
                        ++ either (\why -> case why of
                                            StoreDuplicateContact -> ""
                                            _ -> " (not stored: " ++ show why ++ ")") (const "") stored)
    emitStatus st ("Connecting with a contact card to " ++ shortFingerprint fp ++ "...")
    go (ccEndpoints card) "no address answered"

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

-- | The handshake of a typed address: the knock of the one contact this
-- address belongs to, else a random knock (handshake version 3).
-- | Dial a typed address.  An endpoint of one contact knocks as that
-- contact and is pinned to it: another key answering there is refused with
-- a key-change warning, never taken (CONTACT-CARD.md W8).  Any other
-- address is trust on first use (W3): the answering identity is stored as
-- an UNVERIFIED contact at that address, so it is pinned from then on.
-- Returns the session, the peer's fingerprint bytes and a status note.
dialAddress :: AppConfig -> AnyTransport -> IdentityKey -> String -> Int
            -> IO (ChatSession, Maybe ByteString, String)
dialAddress cfg at ik h port = do
    mTarget <- knockTargetAt cfg h (Just port)
    case mTarget of
        Just tg -> do
            session <- handshakeInitiatorTo at ik tg `catch` keyChanged (renderHostPort h port)
            let Fingerprint fpb = ktFingerprint tg
            pure (session, Just fpb, "")
        Nothing -> do
            (session, (ed, x)) <- handshakeInitiatorLearn at ik
            (mFp, note) <- trustOnFirstUse cfg h port ed x
            pure (session, mFp, note)

-- | A pinned dial answered by another identity: refused with a warning.
keyChanged :: String -> IOException -> IO a
keyChanged addr e
    | "does not match the pinned contact" `isInfixOf` show e = ioError (userError
        ("WARNING: the identity at " ++ addr ++ " is not the contact pinned there (its key changed, or"
         ++ " someone else answers): refused. Compare fingerprints out of band; remove the contact to"
         ++ " accept a new key"))
    | otherwise = throwIO e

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
    void $ forkIO $ (do
        g <- networkEpoch cfg
        ik <- getOrCreateIdentity cfg
        (at, sid, note) <- withDirectDial cfg (requireDirect cfg) h connect $ \at -> do
            port <- readIORef portRef
            (session, mFp, note) <- dialAddress cfg at ik h port
            sid <- addSessionFor cfg at session (transportPeerLabel (anyInfo at)) mFp
            pure (at, sid, note)
        -- A lock since the dial began: nothing is shown (WF-09); the
        -- connection itself was refused where it registered.
        current <- epochCurrent cfg g
        when current $ do
            selectLast st
            emitStatus st ("Connected #" ++ show sid ++ " via " ++ transportPeerLabel (anyInfo at) ++ note)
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
    endpoints <- readIORef (cfgAdvertisedEndpoints cfg)
    viaRelays <- relayHints cfg
    let hints = map DirectHint endpoints ++ viaRelays
    case mStore of
        Nothing -> pure Nothing
        Just store
            | null hints -> pure Nothing
            | otherwise -> do
                -- Accepted contacts only (finding WF-03): a pending row with a
                -- legacy or invitation capability never publishes.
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
    mInputs <- presenceInputs cfg
    case mInputs of
        Nothing -> pure ()
        Just inputs -> do
            mTarget <- readIORef (cfgRendezvousTarget cfg)
            n <- publishPresenceRound (Just st) (Just transport) mTarget
                    (piSecret inputs) (piHints inputs) (piCaps inputs)
            logEvent cfg "presence.announce"
                [("contacts", show (length (piCaps inputs))), ("announced", show n)]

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
        then pure (Left "Relay-only publishes nothing to and looks nothing up in the DHT")
        else startDHTParticipationFast st

startDHTParticipationFast :: AppState -> IO (Either String ())
startDHTParticipationFast st = do
    let cfg = asConfig st
    port <- readIORef (cfgDHTPort cfg)
    listed <- readIORef (cfgDHTBootstrapNodes cfg)
    dnsDomain <- readIORef (cfgDHTBootstrapDNS cfg)
    -- a configured DNS source that fails stops the start (fail closed); its
    -- entries are untrusted until the Noise handshake authenticates them
    fromDNS <- maybe (pure (Right [])) lookupBootstrapSpecs dnsDomain
    mStore <- readIORef (cfgIdentityStore cfg)
    bootstrapNode <- isBootstrapNode
    -- Owner decision 2026-12-16: only a node set up as a bootstrap node keeps
    -- its key (in the identity store), so its published entry stays valid;
    -- every other node uses a fresh per-boot key and stays unlinkable across
    -- restarts.
    eIdent <- case (bootstrapNode, mStore) of
        (False, _) -> pure (Right Nothing)
        (True, Nothing) -> pure (Left "DHT: a bootstrap node needs the unlocked identity store")
        (True, Just store) -> fmap Just <$> storedNodeIdentity store
    r <- case (fromDNS, eIdent) of
        (Left e, _) -> pure (Left e)
        (_, Left e) -> pure (Left e)
        (Right dnsNodes, Right mIdent) -> startDHTWith (cfgDiscoveryManager cfg)
            (defaultDHTServiceConfig port) { dscBootstrapNodes = nub (listed ++ dnsNodes) }
            mIdent
            (Just (presenceAnnounceHook cfg))
    case r of
        Left _ -> pure r
        Right () -> do
            writeIORef (cfgDHTEnabled cfg) True
            modifyIORef' (cfgDiscoverySources cfg) (Set.insert DiscDHT)
            stopPresenceSync st
            when bootstrapNode $ dhtBootstrapEntry st >>= mapM_ (\spec ->
                logEvent cfg "dht.node" [("bootstrap_entry", spec)])
            pure (Right ())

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
    advertised <- readIORef (cfgAdvertisedEndpoints cfg)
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
    let cfg = asConfig st
    stopDHT (cfgDiscoveryManager cfg)
    writeIORef (cfgDHTEnabled cfg) False
    modifyIORef' (cfgDiscoverySources cfg) (Set.delete DiscDHT)
    startPresenceSync st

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
                    tid <- forkIO loop
                    writeIORef (cfgPresenceThread cfg) (Just tid)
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
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mInputs <- presenceInputs cfg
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
-- Only a verified contact can be reached this way.  The contact's record
-- is looked up under the capability we granted them (see
-- 'resolveContactHints') on every enabled leg (DHT when participating,
-- rendezvous when configured), its owner is pinned to the contact's
-- Ed25519 key and the handshake then verifies the responder's identity
-- against the contact's full fingerprint before anything is sent.
-- Endpoints from the record are hints only, and so are the endpoints of
-- the contact's invitation, tried after them (also with no leg enabled).
connectToContact :: AppState -> Fingerprint -> IO ()
connectToContact st fp = do
    let cfg = asConfig st
    mStore <- readIORef (cfgIdentityStore cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    if locked then emitStatus st lockedRefused
    else if offline then emitStatus st offlineRefused else case mStore of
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
                    | not (storedAccepted c) -> requestPendingContact st c
                    | otherwise -> do
                        mode <- currentReachMode (cfg)
                        if mode == Penumbra
                            then connectToContactPrivate st fp c
                            else connectToContactFast st fp c

-- | Connect to a pending contact: our request again, with the card it was
-- imported from (its token and addresses were checked under the card's
-- signature at import).  Without a card there is no request path.
requestPendingContact :: AppState -> StoredContact -> IO ()
requestPendingContact st c
    | BS.null (scCardToken c) = emitStatus st (shortFingerprint (scFingerprint c)
        ++ " has not accepted you yet and there is no card to send a request with; import its contact card")
    | null (scEndpoints c) = emitStatus st (shortFingerprint (scFingerprint c)
        ++ " is pending and its card has no address; ask for a card with one")
    | otherwise = void . forkIO $ dialCard st ContactCard
        { ccEd25519Public = scEd25519Public c, ccX25519Public = scX25519Public c
        , ccToken = scCardToken c, ccName = scName c, ccEndpoints = scEndpoints c
        , ccSignature = BS.empty } (scFingerprint c)

-- | The relays a contact waits at: from its invitation or a relay notice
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
connectToContactPrivate :: AppState -> Fingerprint -> StoredContact -> IO ()
connectToContactPrivate st fp c = do
    let cfg = asConfig st
    contactRelays <- knownContactRelays cfg c
    -- Finding (privacy review 2026-12-17, F2): Penumbra joined any relay
    --   the contact named, so a contact running its own relay saw our
    --   address, which Penumbra promises it does not.
    -- Fix: Penumbra joins only relays the user configured; two Penumbra
    --   users meet at a relay both configured.
    -- Verified: reach-mode testPenumbraJoinsOnlyConfiguredRelays.
    configured <- map reKey <$> readIORef (cfgRelayEntries cfg)
    let known = [ e | e <- contactRelays, reKey e `elem` configured ]
    if null known
        then emitStatus st $ if null contactRelays
            then "Relay-only: no relay known for " ++ shortFingerprint fp
                ++ " (its invitation or a session with it names them)"
            else "Relay-only: " ++ shortFingerprint fp
                ++ " waits only at relays you have not configured; add one of them to reach it"
        else do
            emitStatus st ("Connecting to " ++ shortFingerprint fp ++ " through a relay...")
            g <- networkEpoch cfg
            void $ forkIO (contactDialThread st
                (joinContactRelays st g fp known ("Relays of " ++ shortFingerprint fp ++ " did not connect")))

-- | Fast: presence (DHT, rendezvous), invitation endpoints, then relays.
connectToContactFast :: AppState -> Fingerprint -> StoredContact -> IO ()
connectToContactFast st fp c = do
    let cfg = asConfig st
        Fingerprint fpBytes = fp
    g <- networkEpoch cfg
    mHints <- resolveContactHints st fp c
    recordRelayOffers cfg c (fromMaybe [] mHints)
    let fromPresence = [ e | ViaRelay e <- fromMaybe [] mHints ]
    unless (null fromPresence) $
        modifyIORef' (cfgContactRelays cfg) (Map.insert fpBytes fromPresence)
    -- Direct only (owner decision 2026-12-18): no relay is joined.
    path <- readIORef (cfgPathMode cfg)
    relays <- if path == DirectOnly then pure [] else knownContactRelays cfg c
    -- The endpoints of the contact's invitation follow
    -- the presence endpoints, so a contact is reachable
    -- with discovery and services off ("Manual" row of
    -- doc/recovery/USABLE-MVP.md).  Finding (AT-06,
    -- 2026-12-16): they were stored but never used.
    -- Every endpoint, whatever its source, goes through
    -- the pinned handshake.
    let stored = scEndpoints c
        candidates = nub (directEndpoints (fromMaybe [] mHints) ++ stored)
    -- Each dial runs in its own thread under the lock generation now; once
    -- a lock happened, it says nothing more and its connection is refused
    -- where it registers (WF-09).
    case candidates of
        [] | not (null relays) -> do
            emitStatus st ("Connecting to " ++ shortFingerprint fp
                ++ " through a relay...")
            void $ forkIO (contactDialThread st (connectToContactEndpoints st g fp relays []))
        [] -> emitStatus st $ case mHints of
            Nothing -> "No presence transport enabled and no invitation endpoint for "
                ++ shortFingerprint fp
            Just _ -> "No presence record and no invitation endpoint for "
                ++ shortFingerprint fp ++ " (peer offline?)"
        (h : rest) -> do
            emitStatus st ("Connecting to " ++ shortFingerprint fp
                ++ " via " ++ renderHostPort (invHost h) (fromIntegral (invPort h))
                ++ "...")
            void $ forkIO (contactDialThread st (connectToContactEndpoints st g fp relays (h : rest)))
  where
    -- Direct endpoints first, then the contact's relays.
    connectToContactEndpoints :: AppState -> Int -> Fingerprint -> [RelayEntry] -> [InvEndpoint] -> IO ()
    connectToContactEndpoints st' g fp' relays' [] =
        if null relays'
            then emitStatusIfCurrent st' g ("Endpoints of " ++ shortFingerprint fp' ++ " did not connect")
            else joinContactRelays st' g fp' relays'
                ("Endpoints and relays of " ++ shortFingerprint fp' ++ " did not connect")
    connectToContactEndpoints st' g fp' relays' (e : rest') = do
        ik <- getOrCreateIdentity (asConfig st')
        r <- try (withDirectDial (asConfig st') (requireDirect (asConfig st')) (invHost e)
                (connectWithProvider runtimeProvider (invHost e) (fromIntegral (invPort e))) $ \at -> do
            -- Version 3: the contact's knock (pinned, random knock when
            -- the fingerprint is not in the store).
            mTarget <- knockTargetFor (asConfig st') fp'
            session <- maybe (handshakeInitiatorPinned at ik (Just fp')) (handshakeInitiatorTo at ik) mTarget
            let endpoint = transportPeerLabel (anyInfo at)
                Fingerprint fpb = fp'
            sid <- addSessionFor (asConfig st') at session endpoint (Just fpb)
            pure (sid, endpoint))
        current <- epochCurrent (asConfig st') g
        when current (selectLast st')
        case r of
            Right (sid, endpoint) ->
                emitStatusIfCurrent st' g ("Connected #" ++ show sid ++ " to " ++ shortFingerprint fp'
                    ++ " via " ++ endpoint)
            Left (ex :: SomeException)
                | isStaleWork ex -> logEvent (asConfig st') "connect.contact.ignored" [("reason", "lock")]
                | otherwise -> do
                    logEvent (asConfig st') "transport.contact.connect.failed"
                        [("host", invHost e), ("port", show (invPort e)),
                         ("reason", renderRuntimeError ex)]
                    connectToContactEndpoints st' g fp' relays' rest'

-- | Join the relays @relays@ for contact @fp@ from a dial thread started
-- under lock generation @g@ (WF-09): after a lock the thread says nothing,
-- and 'joinViaRelays' throwing 'StaleWork' past a lock ends it silently.
-- @failed@ is the status when no relay connected.
joinContactRelays :: AppState -> Int -> Fingerprint -> [RelayEntry] -> String -> IO ()
joinContactRelays st g fp relays failed = do
    let cfg = asConfig st
    r <- try $ do
        ik <- getOrCreateIdentity cfg
        mCap <- grantedCapability cfg fp
        case mCap of
            Nothing -> pure (Left "identity store locked")
            Just cap -> joinViaRelays st ik fp cap relays
    case r of
        Right (Right lbl) -> do
            current <- epochCurrent cfg g
            when current (selectLast st)
            emitStatusIfCurrent st g ("Connected to " ++ shortFingerprint fp ++ " via " ++ lbl)
        Right (Left reason) -> do
            logEvent cfg "transport.contact.relay.failed" [("reason", reason)]
            emitStatusIfCurrent st g failed
        Left (ex :: SomeException)
            | isStaleWork ex -> logEvent cfg "connect.contact.ignored" [("reason", "lock")]
            | otherwise -> emitStatusIfCurrent st g ("Failed: " ++ renderRuntimeError ex)

-- | A contact's dial thread: what it reports goes through the generation
-- it started under, so nothing of a pre-lock dial is shown after a lock
-- (WF-09).
contactDialThread :: AppState -> IO () -> IO ()
contactDialThread st act = act `catch` \(e :: SomeException) ->
    unless (isStaleWork e) (emitStatus st ("Failed: " ++ renderRuntimeError e))

-- | The slot capability we granted a contact (see 'resolveContactHints');
-- 'Nothing' without an unlocked store.
grantedCapability :: AppConfig -> Fingerprint -> IO (Maybe ByteString)
grantedCapability cfg fp = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure Nothing
        Just store -> do
            secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
            Just <$> deriveInvitationCapability secret fp

-- | Resolve a contact's presence on the enabled legs.  'Nothing' when no
-- leg is available (neither DHT participation nor a rendezvous target).
--
-- The slot is the capability WE granted this contact when creating their
-- invitation ('deriveInvitationCapability' from our Ed25519 seed and their
-- full fingerprint), not the contact's stored capability: the stored one is
-- the slot they granted us, which is where we publish our own presence.
resolveContactHints :: AppState -> Fingerprint -> StoredContact -> IO (Maybe [PresenceHint])
resolveContactHints st fp c = do
    let cfg = asConfig st
        dm = cfgDiscoveryManager cfg
    mSvc <- readIORef (dmDHTService dm)
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    let (mSt, mTransport) = case mSvc of
            Nothing -> (Nothing, Nothing)
            Just dsv -> (Just (dsvState dsv), Just (dsvTransport dsv))
    case (mSt, mTarget, mStore) of
        (Nothing, Nothing, _) -> pure Nothing
        (_, _, Nothing) -> pure Nothing
        (_, _, Just store) -> do
            r <- try $ do
                secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
                cap <- deriveInvitationCapability secret fp
                resolveContactPresence mSt mTransport mTarget
                    ContactSlot { csOwner = scEd25519Public c, csCapability = cap }
            pure $ case r of
                Left (_ :: SomeException) -> Just []
                Right PresenceUnresolved -> Just []
                Right (PresenceHints hs) -> Just hs

connectGroupPeers :: AppState -> IdentityKey -> [String] -> Int -> [String] -> IO (Int, [String])
connectGroupPeers _ _ [] successes failures = pure (successes, reverse failures)
connectGroupPeers st ik (p:ps) successes failures =
    ((do
        let peer = dropWhile (== ' ') p
            (h, mPort) = parseHostPort peer
        _ <- withDirectDial (asConfig st) (requireDirect (asConfig st)) h
            (case mPort of
                Just port -> connectWithProvider runtimeProvider h port
                Nothing   -> connectWithProviderTryPorts runtimeProvider h defaultPorts) $ \at -> do
                -- Group peers by address (post-MVP): a contact's endpoint
                -- knocks as that contact; no trust on first use here.
                mTarget <- knockTargetAt (asConfig st) h mPort
                session <- maybe (handshakeInitiator at ik) (handshakeInitiatorTo at ik) mTarget
                void $ addSession (asConfig st) at session (transportPeerLabel (anyInfo at))
                pure at
        connectGroupPeers st ik ps (successes + 1) failures
        ) `catch` (\(_ :: SomeException) -> connectGroupPeers st ik ps successes (groupFailureLabel p : failures)))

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
    void $ forkIO $ (do
        ik <- getOrCreateIdentity (asConfig st)
        (successes, failures) <- connectGroupPeers st ik peers' 0 []
        when (successes > 0) $ selectLast st
        emitStatus st (formatGroupConnectStatus successes (length peers') failures)
        ) `catch` (\(e :: SomeException) -> do
            hPutStrLn stderr $ "Connection thread error: " ++ show e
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
