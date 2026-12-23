-- SPDX-License-Identifier: Apache-2.0
-- | The relays in use: the ones the user configured and the ticked relays of
-- imported bootstrap lists that have not expired.  Worked out whenever it is
-- asked for and never written into the @relays@ setting, so removing,
-- unticking or expiry really ends the use.
--
-- A listed name is looked up here and only a public address is used; a
-- local one only as the literal the user ticked.
module UmbraVox.App.Relays
    ( usableRelays
    , usableRelaysWith
    , ownRelays
    , lookupPending
    , offCallerIfLookup
    , relayCount
    , hasRelay
    , maxListedRelays
    ) where

import Control.Concurrent (forkIO)
import Control.Monad (void)
import Data.IORef (atomicModifyIORef', readIORef)
import Data.List (nubBy)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import UmbraVox.App.Config (AppConfig(..), BootstrapRun(..))
import UmbraVox.Identity.Bootstrap (AddressClass(..), Entry(..), classifyHost)
import UmbraVox.Identity.BootstrapStore (tickedEntries)
import UmbraVox.Identity.Store (identityStoreBootstrap)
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
    listed <- listedRelays cfg >>= mapM (dialable resolve cfg)
    pure (configured ++ catMaybes listed)

dialable :: Resolver -> AppConfig -> Entry -> IO (Maybe RelayEntry)
dialable resolve cfg e = fmap entryAt <$> case classifyHost (enHost e) of
    Nothing -> pure Nothing
    Just NamedHost -> publicAddress resolve cfg (enHost e)
    Just _ -> pure (Just (enHost e))
  where
    entryAt h = RelayEntry h (fromIntegral (enPort e)) (enKey e)

-- | No lookup while offline or locked.
publicAddress :: Resolver -> AppConfig -> String -> IO (Maybe String)
publicAddress resolve cfg name = do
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

-- | How many relays are configured or ticked (no lookup).
relayCount :: AppConfig -> IO Int
relayCount cfg = do
    configured <- length <$> readIORef (cfgRelayEntries cfg)
    listed <- length <$> listedRelays cfg
    pure (configured + listed)

hasRelay :: AppConfig -> IO Bool
hasRelay cfg = (> 0) <$> relayCount cfg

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
    let stale e = classifyHost (enHost e) == Just NamedHost
            && maybe True (not . stillFresh now) (Map.lookup (enHost e) cached)
    pure (not offline && not locked && any stale listed)

stillFresh :: Word64 -> (Word64, Maybe String) -> Bool
stillFresh now (at, found) = now < at + maybe failedSeconds (const nameSeconds) found

-- | Run @act@ here, or in its own thread when it would wait for a name
-- lookup: the caller may be the interface.
offCallerIfLookup :: AppConfig -> IO () -> IO ()
offCallerIfLookup cfg act = do
    pending <- lookupPending cfg
    if pending then void (forkIO act) else act
