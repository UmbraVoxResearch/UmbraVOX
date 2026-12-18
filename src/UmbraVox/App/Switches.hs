-- SPDX-License-Identifier: Apache-2.0
-- | The privacy switches kept in the encrypted identity store (owner
-- decisions 2026-12-17, OWNER-DECISIONS.md "Slider names, defaults and
-- switches"; S1: all settings in the encrypted store).
--
-- Five settings: the slider stop ('reachKey'), the DHT switch ('dhtKey'),
-- the LAN (mDNS) switch ('lanKey'), the configured relays ('relaysKey';
-- security review 2026-12-17, M5/F6: Penumbra depends on them, so they are
-- kept like the stop) and the path setting ('pathKey': direct first or
-- direct only; owner decision 2026-12-18).  Nothing is asked at startup and
-- everything is off by default: without a stored value the stop is Dusk and
-- both switches are off.  Only a change the user makes is stored; a value
-- this version did not write is ignored (the default stays).
--
-- The stop, the switches and the path are stored as one byte each
-- ('settingBytes'; privacy review 2026-12-17, F7 in part); the names
-- earlier builds stored are still read ('settingText').
--
-- 'loadSwitches' only sets the configuration; the caller starts nothing
-- before it has run and starts the DHT and mDNS only when the stop allows
-- them (Penumbra refuses both).
module UmbraVox.App.Switches
    ( reachKey
    , dhtKey
    , lanKey
    , relaysKey
    , pathKey
    , pathModeName
    , parsePathModeName
    , storePathMode
    , maxConfiguredRelays
    , panelReachModes
    , reachModeName
    , parseReachModeName
    , SaveProblem(..)
    , saveNote
    , loadSwitches
    , storeReachMode
    , storeSwitch
    , storeSettings
    , settingBytes
    , settingText
    , storeRelays
    ) where

import Data.Char (toLower, toUpper)
import Data.List (intercalate)
import Data.Word (Word8)
import Data.IORef (readIORef, writeIORef)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import UmbraVox.App.Config (AppConfig(..), PathMode(..), ReachMode(..))
import UmbraVox.Identity.Store (IdentityStore, identityStoreSetSettings, identityStoreSetting)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry, parseRelayEntry, renderRelayEntry)

-- | Store keys.
reachKey, dhtKey, lanKey, relaysKey :: String
reachKey = "reach"
dhtKey = "dht"
lanKey = "lan"
relaysKey = "relays"

-- | The stops the Privacy panel offers, strictest first (owner decisions
-- 2026-12-18, "Slider review findings" 5 and "Contact cards, Daylight and
-- Glare"): Twilight and Daylight are hidden until contact requests exist
-- (until then they behave as Dusk); Glare is in every build.  Equal to
-- @filter (`notElem` [Twilight, Daylight]) selectableReachModes@ (test:
-- privacy-switches).
panelReachModes :: [ReachMode]
panelReachModes = [Penumbra, Dusk, Glare]

pathKey :: String
pathKey = "path"

-- | The stored name of a path setting.
pathModeName :: PathMode -> String
pathModeName DirectFirst = "direct-first"
pathModeName DirectOnly = "direct-only"

parsePathModeName :: String -> Maybe PathMode
parsePathModeName v = case [ m | m <- [minBound .. maxBound], pathModeName m == v ] of
    (m : _) -> Just m
    [] -> Nothing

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
    maybe (pure ([], Nothing)) (loadSwitchesFrom cfg allowed) mStore

loadSwitchesFrom :: AppConfig -> [ReachMode] -> IdentityStore -> IO ([(String, String)], Maybe String)
loadSwitchesFrom cfg allowed store = do
    let setting k = fmap (settingText k) <$> identityStoreSetting store k
    reach <- setting reachKey
    (r, notice) <- case pickStop allowed reach of
        Nothing -> pure ([], Nothing)
        Just (m, n) -> do
            writeIORef (cfgReachMode cfg) m
            pure ([(reachKey, reachModeName m)], n)
    d <- setting dhtKey >>= \v -> onOffSetting v (writeIORef (cfgWantDHT cfg)) dhtKey
    l <- setting lanKey >>= \v -> onOffSetting v (writeIORef (cfgWantLAN cfg)) lanKey
    -- The path setting; a value this version cannot read keeps the
    -- default (direct first: relays only as backup).
    path <- setting pathKey
    pl <- case path >>= parsePathModeName of
        Just m -> writeIORef (cfgPathMode cfg) m >> pure [(pathKey, pathModeName m)]
        Nothing -> pure []
    (rl, relayNotice) <- setting relaysKey >>= loadStoredRelays cfg
    -- A stored Penumbra stays Penumbra without a relay (never a
    -- wider stop); nothing connects until one is added (M5).
    stopNow <- readIORef (cfgReachMode cfg)
    relaysNow <- readIORef (cfgRelayEntries cfg)
    let penumbraNotice
            | stopNow == Penumbra && null relaysNow = Just
                "Penumbra without a relay: nothing connects until you add one (Settings > Discovery > 7)"
            | otherwise = Nothing
        notices = [ n | Just n <- [notice, relayNotice, penumbraNotice] ]
    pure ( r ++ d ++ l ++ pl ++ rl
         , if null notices then Nothing else Just (intercalate "; " notices) )

-- | The stop to apply from the stored value, with a notice when it is not
-- the stored one.
pickStop :: [ReachMode] -> Maybe String -> Maybe (ReachMode, Maybe String)
pickStop _ Nothing = Nothing
pickStop allowed (Just v) = case parseReachModeName v of
    Just Glare | Daylight `elem` allowed -> Just (Daylight, Just
        "Glare is not restored at start: Daylight instead (select Glare in Settings > Privacy)")
    Just m | m `elem` allowed -> Just (m, Nothing)
           | otherwise -> Just (Dusk, Just (map toUpper v
                ++ " is not offered by this build: Dusk instead"))
    Nothing -> Just (strictest, Just ("stored privacy stop " ++ show v
                ++ " unknown to this version: " ++ reachModeName strictest ++ " instead"))
  where
    strictest = case allowed of
        (m : _) -> m
        [] -> Dusk

-- | Relays: the relays option, when set, is for this run; otherwise the
-- stored ones.  A stored list this version cannot read is ignored whole,
-- with a notice.
loadStoredRelays :: AppConfig -> Maybe String -> IO ([(String, String)], Maybe String)
loadStoredRelays cfg stored = do
    current <- readIORef (cfgRelayEntries cfg)
    case stored of
        Just v | null current -> case parseRelayList v of
            Just es -> writeIORef (cfgRelayEntries cfg) es
                >> pure ([(relaysKey, show (length es))], Nothing)
            Nothing -> pure ([], Just "stored relays unreadable: none configured")
        _ -> pure ([], Nothing)

onOffSetting :: Maybe String -> (Bool -> IO ()) -> String -> IO [(String, String)]
onOffSetting v set k = case v of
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

-- | Keep the path setting.
storePathMode :: AppConfig -> PathMode -> IO (Either SaveProblem ())
storePathMode cfg m = storeSettings cfg [(pathKey, pathModeName m)]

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
            <$> identityStoreSetSettings store [ (k, Just (settingBytes k v)) | (k, v) <- kvs ]

-- | One byte per value for the stop, the switches and the path; the
-- relays as text.  A name without a code is stored as text (none is).
settingBytes :: String -> String -> ByteString
settingBytes k v = maybe (C8.pack v) BS.singleton (lookup v (settingCodes k))

-- | The name of a stored value: a one-byte code, or the text earlier
-- builds stored.  An unknown code reads as no name this version knows.
settingText :: String -> ByteString -> String
settingText k b = case BS.unpack b of
    [c] | Just v <- lookup c [ (code, name) | (name, code) <- settingCodes k ] -> v
        | not (null (settingCodes k)) -> "code " ++ show c
    _ -> C8.unpack b

-- | The fixed codes; never renumbered (a store written once is read by
-- every later build).
settingCodes :: String -> [(String, Word8)]
settingCodes k
    | k == reachKey = [ (reachModeName Penumbra, 1), (reachModeName Dusk, 2)
                      , (reachModeName Twilight, 3), (reachModeName Daylight, 4)
                      , (reachModeName Glare, 5) ]
    | k == dhtKey || k == lanKey = [("off", 0), ("on", 1)]
    | k == pathKey = [(pathModeName DirectFirst, 0), (pathModeName DirectOnly, 1)]
    | otherwise = []
