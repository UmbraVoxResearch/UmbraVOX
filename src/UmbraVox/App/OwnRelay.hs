-- SPDX-License-Identifier: Apache-2.0
-- | The own relay in the running client: what was heard is noted in the
-- encrypted identity store, the relay is drawn by "UmbraVox.App.RelayPick"
-- and kept there.  Nothing runs without an open store, so a lock ends it; the
-- store is written only when something changed.  "UmbraVox.App.Relays" reads
-- the result.
module UmbraVox.App.OwnRelay
    ( Probe(..)
    , systemProbe
    , ownRelayKeys
    , refreshOwnRelay
    , refreshOwnRelayWith
    , noteCardRelays
    , noteHelpers
    , noteRelayReached
    , noteClaimProved
    , noteRelayFailed
    , noteRelayFailedWith
    , takeEntryText
    , CodeResult(..)
    ) where

import Control.Concurrent.MVar (tryPutMVar)
import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, void, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import qualified Network.Socket as NS

import UmbraVox.App.Config (AppConfig(..), BootstrapRun(..), PathMode(..))
import UmbraVox.App.HelperProcess (helperKeys, storedHelperKeys)
import UmbraVox.App.OwnRelayRules
import UmbraVox.App.RelayPick
import UmbraVox.App.Relays (publicAddressOf, settingsNameRelay, settingsRelayKeys)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Bootstrap (AddressClass(..), classifyHost)
import UmbraVox.Identity.Card (CardRelay(..))
import UmbraVox.Identity.EntryCode (entryCodeFromText)
import UmbraVox.Identity.Pin (InvRelay(..))
import UmbraVox.Identity.Store
    (IdentityStore, StoredContact(..), identityStoreChangeRelays, identityStoreContacts, identityStoreRelays)
import UmbraVox.Network.BootstrapPeers (Resolver, systemResolver)
import UmbraVox.Network.LiveRelay.Client (RelayError)
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry(..), RelayEntry(..))
import UmbraVox.Network.ProxyState (proxyDown)

-- | What the decisions ask of the computer.
data Probe = Probe
    { prResolve    :: Resolver
    , prHasNetwork :: IO Bool
    , prOwnKeys    :: IO [ByteString]  -- ^ besides those of the store ('ownKeys')
    }

systemProbe :: Probe
systemProbe = Probe systemResolver systemHasNetwork helperKeys

-- | The relay keys of this app itself, which are never drawn or named: those
-- of the helpers it started and those the open store holds.
ownRelayKeys :: AppConfig -> IO [ByteString]
ownRelayKeys cfg = readIORef (cfgIdentityStore cfg) >>= maybe helperKeys storedHelperKeys

ownKeys :: Probe -> IdentityStore -> IO [ByteString]
ownKeys probe store = (++) <$> prOwnKeys probe <*> storedHelperKeys store

-- | Whether there is a route to a public address.  A UDP connect sends
-- nothing.  The addresses are documentation addresses.
systemHasNetwork :: IO Bool
systemHasNetwork = do
    four <- routed NS.AF_INET (NS.SockAddrInet 9 (NS.tupleToHostAddress (192, 0, 2, 1)))
    if four then pure True else routed NS.AF_INET6 (NS.SockAddrInet6 9 0 (0x20010db8, 0, 0, 1) 0)
  where
    routed family address = either (\(_ :: IOException) -> False) (const True)
        <$> try (bracket (NS.socket family NS.Datagram NS.defaultProtocol) NS.close (`NS.connect` address))

nowSeconds :: IO Word64
nowSeconds = floor <$> getPOSIXTime

withStore :: AppConfig -> (IdentityStore -> IO ()) -> IO ()
withStore cfg act = readIORef (cfgIdentityStore cfg) >>= mapM_ act

-- | Apply @f@ and write, when the difference is worth it.  A relay that is
-- this app itself is taken out with any change.
change :: AppConfig -> IdentityStore -> (RelayState -> RelayState) -> IO Bool
change cfg store f = do
    own <- storedHelperKeys store
    old <- identityStoreRelays store
    let new s = foldr removeRelay (f s) own
    if not (worthSaving old (new old)) then pure True else
        identityStoreChangeRelays store new >>= \case
            Right () -> pure True
            Left e -> logEvent cfg "relay.state.not_saved" [("reason", show e)] >> pure False

-- | Note what contacts and the DHT name, then draw if the rules say so.
refreshOwnRelay :: AppConfig -> IO ()
refreshOwnRelay = refreshOwnRelayWith systemProbe

-- | Note the relays a card names, provisional at most.  Nothing is drawn, looked
-- up or dialled here: reading a link contacts nobody.
noteCardRelays :: AppConfig -> [CardRelay] -> IO ()
noteCardRelays cfg rs = withStore cfg $ \store -> do
    now <- nowSeconds
    () <$ change cfg store (applyHints now (contactHints named))
  where
    named = [ RelayEntry (crHost r) (fromIntegral (crPort r)) (crKey r) | r <- rs ]

refreshOwnRelayWith :: Probe -> AppConfig -> IO ()
refreshOwnRelayWith probe cfg = withStore cfg $ \store -> do
    named <- concatMap (map entryOf . scRelays) <$> identityStoreContacts store
    fromPresence <- concat . Map.elems <$> readIORef (cfgContactRelays cfg)
    announced <- maybe [] (either (const []) id) <$> readIORef (cfgAnnouncedRelays cfg)
    let hints = contactHints (named ++ fromPresence) ++ announcedHints announced
    now <- nowSeconds
    dice <- newDice
    choose <- mayChoose cfg
    st <- identityStoreRelays store
    own <- ownKeys probe store
    first <- roundFor cfg (Round (Env now own (const Nothing)) dice hints choose) st
    -- Names are looked up only when a relay is about to be drawn or the
    -- standby changes.
    let ahead = roundDecision first st
    when (dcDrew ahead /= Nothing || rsStandby (dcState ahead) /= rsStandby st) $
        resolveCandidates probe cfg (rdEnv first) (applyHints now hints st)
    -- 'first' already excludes what did not resolve before; start again.
    final <- roundFor cfg first { rdEnv = (rdEnv first) { envOwnKeys = own } } st
    saved <- change cfg store (dcState . roundDecision final)
    when saved $ mapM_ (\why -> logEvent cfg "relay.own.drawn" [("reason", show why)])
        (dcDrew (roundDecision final st))
    when choose $ noteUnresolved probe cfg store
  where
    entryOf r = RelayEntry (irHost r) (fromIntegral (irPort r)) (irKey r)

-- | Nothing is drawn while offline, locked or on the direct-only path (names
-- could not be checked), nor while the settings or ticks name a relay.
mayChoose :: AppConfig -> IO Bool
mayChoose cfg = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    path <- readIORef (cfgPathMode cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    named <- settingsNameRelay cfg
    pure (not offline && not locked && (relayOnly || path /= DirectOnly) && not named)

newDice :: IO Dice
newDice = do
    bytes <- randomBytes 16
    let word = BS.foldl' (\a b -> (a `shiftL` 8) .|. fromIntegral b) 0
    pure (Dice (word (BS.take 8 bytes)) (word (BS.drop 8 bytes)))

-- | The names looked up so far.
lookedUp :: AppConfig -> IO (Map.Map String (Maybe String))
lookedUp cfg = fmap snd . brNames <$> readIORef (cfgBootstrapRun cfg)

-- | The round with the addresses known now.  A name that has no public
-- address is no candidate; the drawn one stays (a failed lookup is a failure
-- like any other, 'noteUnresolved').
roundFor :: AppConfig -> Round -> RelayState -> IO Round
roundFor cfg r st = do
    names <- lookedUp cfg
    let noted = applyHints (envNow (rdEnv r)) (rdHints r) st
        dead = [ krKey k | k <- rsKnown noted, Map.lookup (krHost k) names == Just Nothing
                         , FromUser `notElem` krSources k, krKey k `notElem` pairKeys noted ]
        resolved n = Map.findWithDefault Nothing n names
        env = (rdEnv r) { envOwnKeys = envOwnKeys (rdEnv r) ++ dead, envResolve = resolved }
    pure r { rdEnv = env }

resolveCandidates :: Probe -> AppConfig -> Env -> RelayState -> IO ()
resolveCandidates probe cfg env st =
    mapM_ (publicAddressOf (prResolve probe) cfg)
        [ krHost k | k <- pool, classifyHost (krHost k) == Just NamedHost ]
  where
    pool = case candidates env st of
        [] -> provisionalCandidates env st
        cs -> cs

-- | A name in use that does not resolve is never dialled, so it fails here.
noteUnresolved :: Probe -> AppConfig -> IdentityStore -> IO ()
noteUnresolved probe cfg store = do
    st <- identityStoreRelays store
    names <- lookedUp cfg
    let drawn = [ krKey k | k <- rsKnown st, krKey k `elem` servingKeys st
                          , Map.lookup (krHost k) names == Just Nothing ]
    mapM_ (failedNow probe cfg store) drawn

-- | A HELPERS_ARE answer of @teller@, noted with the teller's standing
-- ('helperSource'), looked up in the state the change is applied to.
noteHelpers :: AppConfig -> RelayEntry -> [HelperEntry] -> IO ()
noteHelpers cfg teller entries = withStore cfg $ \store -> do
    now <- nowSeconds
    chosen <- settingsRelayKeys cfg
    own <- storedHelperKeys store
    let others = filter ((`notElem` own) . heRelayKey) entries
        hints st = helperHints (helperSource chosen st (reKey teller)) teller others
        note st = hearAnswer now (reKey teller) (answerOrder others (hints st)) st
    unless (null others) $ () <$ change cfg store note

noteRelayReached :: AppConfig -> ByteString -> IO ()
noteRelayReached cfg key = withStore cfg $ \store -> do
    now <- nowSeconds
    () <$ change cfg store (relayReached now key)

-- | A relay held a list at a claimed address: it is there.
noteClaimProved :: AppConfig -> ByteString -> Address -> IO ()
noteClaimProved cfg key address = withStore cfg $ \store -> do
    now <- nowSeconds
    () <$ change cfg store (claimProved now key address)

noteRelayFailed :: AppConfig -> ByteString -> RelayError -> IO ()
noteRelayFailed cfg = noteRelayFailedWith systemProbe { prHasNetwork = hasNetwork } cfg
  where
    hasNetwork = readIORef (cfgNetworkAssumed cfg) >>= \assumed ->
        if assumed then pure True else systemHasNetwork

-- | Counted only while the computer has a network and the client is online.
-- A failure that makes a new draw due, or the standby serve, starts the next
-- round at once.
noteRelayFailedWith :: Probe -> AppConfig -> ByteString -> RelayError -> IO ()
noteRelayFailedWith probe cfg key e =
    when (countsAsFailure e) $ withStore cfg $ \store -> do
        away <- waAway . rsWatch <$> identityStoreRelays store
        failedNow probe cfg store key
        now <- nowSeconds
        st <- identityStoreRelays store
        own <- ownKeys probe store
        when (unansweredDue (Env now own (const Nothing)) st || away /= waAway (rsWatch st)) $
            readIORef (cfgRelayThread cfg) >>= mapM_ (\(_, nudge) -> void (tryPutMVar nudge ()))

failedNow :: Probe -> AppConfig -> IdentityStore -> ByteString -> IO ()
failedNow probe cfg store key = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    network <- prHasNetwork probe
    -- A proxy that does not answer says nothing about the relay.
    down <- proxyDown
    now <- nowSeconds
    when (network && not offline && not locked && not down) $ () <$ change cfg store (relayFailed now key)

-- | Read a pasted entry code into the stored relays.  Nothing is dialled or
-- looked up; the caller starts or nudges the relay runtime.
takeEntryText :: AppConfig -> String -> IO CodeResult
takeEntryText cfg raw = entryCodeFromText raw >>= \case
    Left _ -> pure CodeUnreadable
    Right code -> readIORef (cfgIdentityStore cfg) >>= \case
        Nothing -> pure CodeNotSaved
        Just store -> do
            now <- nowSeconds
            own <- ownRelayKeys cfg
            (result, _) <- takeCode now own code <$> identityStoreRelays store
            case result of
                CodeTaken _ _ -> do
                    saved <- change cfg store (snd . takeCode now own code)
                    pure (if saved then result else CodeNotSaved)
                _ -> pure result
