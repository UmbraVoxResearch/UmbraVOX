-- SPDX-License-Identifier: Apache-2.0
-- | The relays in use: the ones the user configured and the ticked relays of
-- imported bootstrap lists that have not expired; with neither, the own relay
-- of the identity store ("UmbraVox.App.OwnRelay" draws it).  Worked out whenever it is
-- asked for and never written into the @relays@ setting, so removing,
-- unticking or expiry really ends the use.
--
-- A listed name is looked up here and only a public address is used; a
-- local one only as the literal the user ticked.
module UmbraVox.App.Relays
    ( usableRelays
    , usableRelaysWith
    , namedRelays
    , publicAddressOf
    , settingsNameRelay
    , settingsRelayKeys
    , ownRelays
    , lookupPending
    , offCallerIfLookup
    , relayCount
    , hasRelay
    , relayInSight
    , maxListedRelays
    ) where

import Control.Concurrent (forkIO)
import Control.Monad (void)
import Data.IORef (atomicModifyIORef', readIORef)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (find, nubBy)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import UmbraVox.App.Config (AppConfig(..), BootstrapRun(..))
import UmbraVox.App.RelayPick (DrawnRelay(..), KnownRelay(..), RelaySource(..), RelayState(..))
import UmbraVox.Identity.Bootstrap (AddressClass(..), Entry(..), classifyHost)
import UmbraVox.Identity.BootstrapStore (tickedEntries)
import UmbraVox.Identity.Store
    (StoredContact(..), identityStoreBootstrap, identityStoreContacts, identityStoreRelays)
import UmbraVox.Network.BootstrapPeers (Resolver, systemResolver)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))

maxListedRelays :: Int
maxListedRelays = 8

-- | How long a looked up name is kept, and a failed lookup.
nameSeconds, failedSeconds :: Word64
nameSeconds = 600
failedSeconds = 60

nowSeconds :: IO Word64
nowSeconds = floor <$> getPOSIXTime

-- | The ticked list relays not already configured (by key).
listedRelays :: AppConfig -> IO [Entry]
listedRelays cfg = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure []
        Just store -> do
            state <- identityStoreBootstrap store
            now <- nowSeconds
            configured <- map reKey <$> readIORef (cfgRelayEntries cfg)
            let unknown e = enKey e `notElem` configured
            pure (take maxListedRelays
                (nubBy (\a b -> enKey a == enKey b) (filter unknown (snd (tickedEntries now state)))))

usableRelays :: AppConfig -> IO [RelayEntry]
usableRelays = usableRelaysWith systemResolver

usableRelaysWith :: Resolver -> AppConfig -> IO [RelayEntry]
usableRelaysWith resolve cfg = do
    configured <- readIORef (cfgRelayEntries cfg)
    listed <- listedRelays cfg
    own <- storedRelays cfg
    found <- mapM (dialable resolve cfg) listed
    mine <- mapM (dialKnown resolve cfg) own
    pure (configured ++ catMaybes (found ++ mine))

-- | The stored relays in use: those entered in the store, else the drawn one.
-- None while the user's settings or ticks name a relay.
storedRelays :: AppConfig -> IO [KnownRelay]
storedRelays cfg = do
    relayOnly <- readIORef (cfgRelayOnly cfg)
    storedRelaysFor relayOnly cfg

-- | @strict@ (relay-only): never a relay that only a contact or a link named,
-- since whoever sent the link would choose who sees this user's address.
storedRelaysFor :: Bool -> AppConfig -> IO [KnownRelay]
storedRelaysFor strict cfg = do
    named <- settingsNameRelay cfg
    if named then pure [] else maybe [] (filter fits . inUse) <$> relayState cfg
  where
    fits k = not strict || any (/= FromContact) (krSources k)
    inUse st =
        let allowed = [ k | k <- rsKnown st, krKey k `notElem` rsForbidden st ]
            entered = [ k | k <- allowed, FromUser `elem` krSources k ]
            drawn = [ k | k <- allowed, Just (krKey k) == fmap drKey (rsDrawn st) ]
        in if null entered then drawn else entered

-- | Whether the relays setting or a ticked list names a relay: the user's
-- choice, so nothing is drawn.
settingsNameRelay :: AppConfig -> IO Bool
settingsNameRelay cfg = do
    configured <- readIORef (cfgRelayEntries cfg)
    listed <- listedRelays cfg
    pure (not (null configured && null listed))

-- | The keys of those relays.
settingsRelayKeys :: AppConfig -> IO [ByteString]
settingsRelayKeys cfg = do
    configured <- readIORef (cfgRelayEntries cfg)
    listed <- listedRelays cfg
    pure (map reKey configured ++ map enKey listed)

relayState :: AppConfig -> IO (Maybe RelayState)
relayState cfg = readIORef (cfgIdentityStore cfg) >>= mapM identityStoreRelays

-- | The relays in use with names not looked up, each with its announce key
-- (zeros if unknown): what a card names.
namedRelays :: AppConfig -> IO [(RelayEntry, ByteString)]
namedRelays cfg = do
    configured <- readIORef (cfgRelayEntries cfg)
    listed <- listedRelays cfg
    own <- storedRelays cfg
    known <- maybe [] rsKnown <$> relayState cfg
    let announce e = maybe (BS.replicate 32 0) krAnnounce (find ((== reKey e) . krKey) known)
        entries = configured ++ [ RelayEntry (enHost e) (fromIntegral (enPort e)) (enKey e) | e <- listed ]
            ++ [ RelayEntry (krHost k) (fromIntegral (krPort k)) (krKey k) | k <- own ]
    pure [ (e, announce e) | e <- entries ]

dialable :: Resolver -> AppConfig -> Entry -> IO (Maybe RelayEntry)
dialable resolve cfg e = dialAt resolve cfg (enHost e) (fromIntegral (enPort e)) (enKey e)

-- | A relay the user entered is dialled as typed.
dialKnown :: Resolver -> AppConfig -> KnownRelay -> IO (Maybe RelayEntry)
dialKnown resolve cfg k
    | FromUser `elem` krSources k = pure (Just (RelayEntry (krHost k) port (krKey k)))
    | otherwise = dialAt resolve cfg (krHost k) port (krKey k)
  where
    port = fromIntegral (krPort k)

dialAt :: Resolver -> AppConfig -> String -> Int -> ByteString -> IO (Maybe RelayEntry)
dialAt resolve cfg host port key = fmap entryAt <$> case classifyHost host of
    Nothing -> pure Nothing
    Just NamedHost -> publicAddressOf resolve cfg host
    Just _ -> pure (Just host)
  where
    entryAt h = RelayEntry h port key

-- | No lookup while offline or locked.
publicAddressOf :: Resolver -> AppConfig -> String -> IO (Maybe String)
publicAddressOf resolve cfg name = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    now <- nowSeconds
    cached <- Map.lookup name . brNames <$> readIORef (cfgBootstrapRun cfg)
    case cached of
        _ | offline || locked -> pure Nothing
        Just c | stillFresh now c -> pure (snd c)
        _ -> do
            addresses <- resolve name
            let found = listToMaybe (filter ((== Just PublicAddress) . classifyHost) addresses)
            atomicModifyIORef' (cfgBootstrapRun cfg)
                (\r -> (r { brNames = Map.insert name (now, found) (brNames r) }, ()))
            pure found

-- | How many relays are configured, ticked or own (no lookup).
relayCount :: AppConfig -> IO Int
relayCount cfg = do
    configured <- length <$> readIORef (cfgRelayEntries cfg)
    listed <- length <$> listedRelays cfg
    own <- length <$> storedRelays cfg
    pure (configured + listed + own)

-- | Whether there is a relay that also serves relay-only.
hasRelay :: AppConfig -> IO Bool
hasRelay cfg = do
    named <- settingsNameRelay cfg
    own <- storedRelaysFor True cfg
    pure (named || not (null own))

-- | Whether the relay runtime has something to do: a relay in use, or one
-- known from which it may draw.
relayInSight :: AppConfig -> IO Bool
relayInSight cfg = do
    n <- relayCount cfg
    if n > 0 then pure True else (||) <$> knowsRelay <*> contactNamesRelay
  where
    knowsRelay = maybe False usableOne <$> relayState cfg
    usableOne st = any ((`notElem` rsForbidden st) . krKey) (rsKnown st)
    contactNamesRelay = readIORef (cfgIdentityStore cfg)
        >>= maybe (pure False) (fmap (any (not . null . scRelays)) . identityStoreContacts)

-- | Our own entries for the keys of @theirs@: relay-only never dials a host
-- or port somebody else named.
ownRelays :: AppConfig -> [RelayEntry] -> IO [RelayEntry]
ownRelays cfg theirs = filter ((`elem` map reKey theirs) . reKey) <$> usableRelays cfg

-- | Whether 'usableRelays' would look a name up now.
lookupPending :: AppConfig -> IO Bool
lookupPending cfg = do
    listed <- listedRelays cfg
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    now <- nowSeconds
    cached <- brNames <$> readIORef (cfgBootstrapRun cfg)
    own <- storedRelays cfg
    let stale host = classifyHost host == Just NamedHost
            && maybe True (not . stillFresh now) (Map.lookup host cached)
        names = map enHost listed ++ [ krHost k | k <- own, FromUser `notElem` krSources k ]
    pure (not offline && not locked && any stale names)

stillFresh :: Word64 -> (Word64, Maybe String) -> Bool
stillFresh now (at, found) = now < at + maybe failedSeconds (const nameSeconds) found

-- | Run @act@ here, or in its own thread when it would wait for a name
-- lookup: the caller may be the interface.
offCallerIfLookup :: AppConfig -> IO () -> IO ()
offCallerIfLookup cfg act = do
    pending <- lookupPending cfg
    if pending then void (forkIO act) else act
