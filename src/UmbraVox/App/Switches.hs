-- SPDX-License-Identifier: Apache-2.0
-- | The privacy switches kept in the encrypted identity store (owner
-- decisions 2026-12-17, OWNER-DECISIONS.md "Slider names, defaults and
-- switches"; S1: all settings in the encrypted store).
--
-- Four settings: the slider stop ('reachKey'), the DHT switch ('dhtKey'),
-- the LAN (mDNS) switch ('lanKey') and the configured relays ('relaysKey';
-- security review 2026-12-17, M5/F6: Penumbra depends on them, so they are
-- kept like the stop).  Nothing is asked at startup and
-- everything is off by default: without a stored value the stop is Dusk and
-- both switches are off.  Only a change the user makes is stored; a value
-- this version did not write is ignored (the default stays).
--
-- 'loadSwitches' only sets the configuration; the caller starts nothing
-- before it has run and starts the DHT and mDNS only when the stop allows
-- them (Penumbra refuses both).
module UmbraVox.App.Switches
    ( reachKey
    , dhtKey
    , lanKey
    , relaysKey
    , maxConfiguredRelays
    , reachModeName
    , parseReachModeName
    , SaveProblem(..)
    , saveNote
    , loadSwitches
    , storeReachMode
    , storeSwitch
    , storeSettings
    , storeRelays
    ) where

import Data.Char (toLower, toUpper)
import Data.List (intercalate)
import Data.IORef (readIORef, writeIORef)
import qualified Data.ByteString.Char8 as C8

import UmbraVox.App.Config (AppConfig(..), ReachMode(..))
import UmbraVox.Identity.Store (identityStoreSetSettings, identityStoreSetting)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry, parseRelayEntry, renderRelayEntry)

-- | Store keys.
reachKey, dhtKey, lanKey, relaysKey :: String
reachKey = "reach"
dhtKey = "dht"
lanKey = "lan"
relaysKey = "relays"

-- | Most relays the user may configure (the number an invitation carries).
maxConfiguredRelays :: Int
maxConfiguredRelays = 4

-- | The lower-case name of a stop, as stored and as configured.
reachModeName :: ReachMode -> String
reachModeName = map toLower . show

-- | A stop by its name (any case).
parseReachModeName :: String -> Maybe ReachMode
parseReachModeName s =
    case [ m | m <- [minBound .. maxBound], reachModeName m == map toLower s ] of
        [m] -> Just m
        _ -> Nothing

-- | Read the stored stop and switches into the configuration.  @allowed@
-- lists the stops this build offers, strictest first.  A stored stop this
-- build knows but does not offer (Daylight opened by the strict build)
-- gives Dusk, which is narrower.  A stored stop this version cannot read
-- (written by a newer one, e.g. the reserved Umbra) gives the strictest
-- stop offered, never a wider one (security review 2026-12-17, M6); the
-- notice says so.  Returns what was applied, for the log, and the notice.
loadSwitches :: AppConfig -> [ReachMode] -> IO ([(String, String)], Maybe String)
loadSwitches cfg allowed = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure ([], Nothing)
        Just store -> do
            reach <- fmap C8.unpack <$> identityStoreSetting store reachKey
            dht <- fmap C8.unpack <$> identityStoreSetting store dhtKey
            lan <- fmap C8.unpack <$> identityStoreSetting store lanKey
            let strictest = case allowed of
                    (m : _) -> m
                    [] -> Dusk
                pick = case reach of
                    Nothing -> Nothing
                    Just v -> case parseReachModeName v of
                        Just m | m `elem` allowed -> Just (m, Nothing)
                               | otherwise -> Just (Dusk, Just (map toUpper v
                                    ++ " is not offered by this build: Dusk instead"))
                        Nothing -> Just (strictest, Just ("stored privacy stop " ++ show v
                                    ++ " unknown to this version: " ++ reachModeName strictest ++ " instead"))
            (r, notice) <- case pick of
                Nothing -> pure ([], Nothing)
                Just (m, n) -> do
                    writeIORef (cfgReachMode cfg) m
                    pure ([(reachKey, reachModeName m)], n)
            d <- onOff dht (writeIORef (cfgWantDHT cfg)) dhtKey
            l <- onOff lan (writeIORef (cfgWantLAN cfg)) lanKey
            -- Relays: UMBRAVOX_RELAYS, when set, is for this run; otherwise
            -- the stored ones.  A stored list this version cannot read is
            -- ignored whole, with a notice.
            current <- readIORef (cfgRelayEntries cfg)
            stored <- fmap C8.unpack <$> identityStoreSetting store relaysKey
            (rl, relayNotice) <- case stored of
                Just v | null current -> case parseRelayList v of
                    Just es -> writeIORef (cfgRelayEntries cfg) es
                        >> pure ([(relaysKey, show (length es))], Nothing)
                    Nothing -> pure ([], Just "stored relays unreadable: none configured")
                _ -> pure ([], Nothing)
            -- A stored Penumbra stays Penumbra without a relay (never a
            -- wider stop); nothing connects until one is added (M5).
            stopNow <- readIORef (cfgReachMode cfg)
            relaysNow <- readIORef (cfgRelayEntries cfg)
            let penumbraNotice
                    | stopNow == Penumbra && null relaysNow = Just
                        "Penumbra without a relay: nothing connects until you add one (Settings > Discovery > 7)"
                    | otherwise = Nothing
                notices = [ n | Just n <- [notice, relayNotice, penumbraNotice] ]
            pure ( r ++ d ++ l ++ rl
                 , if null notices then Nothing else Just (intercalate "; " notices) )
  where
    onOff v set k = case v of
        Just "on" -> set True >> pure [(k, "on")]
        Just "off" -> set False >> pure [(k, "off")]
        _ -> pure []

-- | Comma-separated relay entries; 'Nothing' if any is malformed or there
-- are too many.
parseRelayList :: String -> Maybe [RelayEntry]
parseRelayList v
    | null v = Just []
    | otherwise = do
        es <- traverse parseRelayEntry (splitComma v)
        if length es > maxConfiguredRelays then Nothing else Just es
  where
    splitComma str = case break (== ',') str of
        (a, ',' : rest) -> a : splitComma rest
        (a, _) -> [a]

-- | Keep the configured relays (M5/F6).
storeRelays :: AppConfig -> [RelayEntry] -> IO (Either SaveProblem ())
storeRelays cfg es = storeSettings cfg [(relaysKey, intercalate "," (map renderRelayEntry es))]

-- | Why a setting was not kept.
data SaveProblem
    = NoStore          -- ^ no identity store: the change lasts this run
    | SaveFailed String  -- ^ the store could not be written
    deriving stock (Eq, Show)

-- | The note a status line gets after a save (security review 2026-12-17,
-- M2/L4: a failed save is shown, never reported as success).
saveNote :: Either SaveProblem () -> String
saveNote (Right ()) = ""
saveNote (Left NoStore) = " (for this run only: no identity store)"
saveNote (Left (SaveFailed e)) = " (NOT SAVED: " ++ e ++ "; a restart would bring back the old setting)"

-- | Keep the stop in the store.
storeReachMode :: AppConfig -> ReachMode -> IO (Either SaveProblem ())
storeReachMode cfg m = storeSettings cfg [(reachKey, reachModeName m)]

-- | Keep a switch ('dhtKey' or 'lanKey') in the store.
storeSwitch :: AppConfig -> String -> Bool -> IO (Either SaveProblem ())
storeSwitch cfg k on = storeSettings cfg [(k, onOffName on)]

onOffName :: Bool -> String
onOffName on = if on then "on" else "off"

-- | Keep several settings in one write: all or none (security review
-- 2026-12-17, M3; a stop change saves the stop and both switches
-- together).
storeSettings :: AppConfig -> [(String, String)] -> IO (Either SaveProblem ())
storeSettings cfg kvs = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure (Left NoStore)
        Just store -> either (Left . SaveFailed . show) Right
            <$> identityStoreSetSettings store [ (k, Just (C8.pack v)) | (k, v) <- kvs ]
