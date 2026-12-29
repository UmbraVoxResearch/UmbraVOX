-- SPDX-License-Identifier: Apache-2.0
-- | The settings kept in the encrypted identity store (owner decisions
-- 2026-12-17, OWNER-DECISIONS.md "Slider names, defaults and switches";
-- MVP-S08, 2026-12-18: the named privacy stops are replaced by simple
-- settings; S1: all settings in the encrypted store).
--
-- Six settings: who may send a contact request ('requestsKey': none, the
-- default, or holders of my current card), relay-only ('relayOnlyKey': off
-- by default; on means contacts through relays only, no LAN, no DHT, no
-- direct connection), the DHT switch ('dhtKey'), the LAN (mDNS) switch
-- ('lanKey'), the configured relays ('relaysKey'; security review
-- 2026-12-17, M5/F6: relay-only depends on them, so they are kept like the
-- settings) and the path setting ('pathKey': direct first or direct only;
-- owner decision 2026-12-18).  Nothing is asked at startup and everything
-- is off by default: without a stored value requests are none, relay-only
-- is off and both switches are off.  Only a change the user makes is
-- stored; a value this version did not write is ignored (the default
-- stays).
--
-- The settings are stored as one byte each ('settingBytes'; privacy review
-- 2026-12-17, F7 in part); the names earlier builds stored are still read
-- ('settingText').
--
-- The privacy stop an earlier build stored under 'legacyReachKey' is read
-- once, while neither new key is there, and written as the two settings
-- ('migrateReach'); a migration never turns a discovery switch on.  The
-- internal reach mode the two settings mean is 'reachModeOf' (App.Config).
--
-- 'loadSwitches' only sets the configuration; the caller starts nothing
-- before it has run and starts the DHT and mDNS only when relay-only is
-- off (it refuses both).
module UmbraVox.App.Switches
    ( requestsKey
    , relayOnlyKey
    , legacyReachKey
    , dhtKey
    , lanKey
    , findableKey
    , relaysKey
    , pathKey
    , socksProxyKey
    , titleSignKey
    , pathModeName
    , parsePathModeName
    , storePathMode
    , maxConfiguredRelays
    , requestPolicyName
    , parseRequestPolicyName
    , SaveProblem(..)
    , saveNote
    , withSaveNote
    , loadSwitches
    , storePrivacy
    , storeSwitch
    , storeSettings
    , settingBytes
    , settingText
    , storeRelays
    ) where

import Data.Char (toLower)
import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import Data.Maybe (isJust)
import Data.Word (Word8)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.App.Relays (hasRelay)
import UmbraVox.App.TitleChats (setTitleWanted)
import UmbraVox.App.Config (AppConfig(..), PathMode(..), RequestPolicy(..))
import UmbraVox.Identity.Store (IdentityStore, identityStoreSetSettings, identityStoreSetting)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry, parseRelayEntry, renderRelayEntry)
import UmbraVox.Network.ProxyState (ProxyRoute(..), parseProxyAddr, setProxyRoute)

-- | Store keys.
requestsKey, relayOnlyKey, legacyReachKey, dhtKey, lanKey, relaysKey :: String
requestsKey = "requests"
relayOnlyKey = "relay_only"
legacyReachKey = "reach"
dhtKey = "dht"
lanKey = "lan"
relaysKey = "relays"

pathKey :: String
pathKey = "path"

findableKey :: String
findableKey = "dht_findable"

-- | The SOCKS5 proxy as @host:port@; empty for none.
socksProxyKey :: String
socksProxyKey = "socks_proxy"

-- | The sign of a new message in the window title; on unless stored off.
titleSignKey :: String
titleSignKey = "title_sign"

-- | The stored name of the request policy.
requestPolicyName :: RequestPolicy -> String
requestPolicyName RequestsNone = "none"
requestPolicyName RequestsCard = "card"

-- | The request policy by its name (any case).
parseRequestPolicyName :: String -> Maybe RequestPolicy
parseRequestPolicyName v =
    case [ p | p <- [minBound .. maxBound], requestPolicyName p == map toLower v ] of
        [p] -> Just p
        _ -> Nothing

-- | The stored name of a path setting.
pathModeName :: PathMode -> String
pathModeName DirectFirst = "direct-first"
pathModeName DirectOnly = "direct-only"

parsePathModeName :: String -> Maybe PathMode
parsePathModeName v = case [ m | m <- [minBound .. maxBound], pathModeName m == v ] of
    (m : _) -> Just m
    [] -> Nothing

-- | Most relays the user may configure (the store's relay list limit).
maxConfiguredRelays :: Int
maxConfiguredRelays = 4

-- | Read the stored settings into the configuration.  The two privacy
-- settings come from their own keys, or once from the stop an earlier
-- build stored; a value this version cannot read gives the default, never
-- a wider one, and the notice says so.  Returns what was applied, for the
-- log, and the notice.
loadSwitches :: AppConfig -> IO ([(String, String)], Maybe String)
loadSwitches cfg = do
    mStore <- readIORef (cfgIdentityStore cfg)
    maybe (pure ([], Nothing)) (loadSwitchesFrom cfg) mStore

loadSwitchesFrom :: AppConfig -> IdentityStore -> IO ([(String, String)], Maybe String)
loadSwitchesFrom cfg store = do
    let setting k = fmap (settingText k) <$> identityStoreSetting store k
    (p, nP) <- loadPrivacy cfg setting
    d <- setting dhtKey >>= \v -> onOffSetting v (writeIORef (cfgWantDHT cfg)) dhtKey
    l <- setting lanKey >>= \v -> onOffSetting v (writeIORef (cfgWantLAN cfg)) lanKey
    f <- setting findableKey >>= \v -> onOffSetting v (writeIORef (cfgFindable cfg)) findableKey
    ts <- setting titleSignKey >>= \v -> onOffSetting v (setTitleWanted cfg) titleSignKey
    -- The path setting; a value this version cannot read keeps the
    -- default (direct first: relays only as backup).
    path <- setting pathKey
    pl <- case path >>= parsePathModeName of
        Just m -> writeIORef (cfgPathMode cfg) m >> pure [(pathKey, pathModeName m)]
        Nothing -> pure []
    (rl, relayNotice) <- setting relaysKey >>= loadStoredRelays cfg
    (xl, proxyNotice) <- setting socksProxyKey >>= loadStoredProxy
    -- Stored relay-only without a relay stays on (never wider); nothing
    -- connects until one is added (M5).
    relayOnly <- readIORef (cfgRelayOnly cfg)
    relayNow <- hasRelay cfg
    let relayOnlyNotice
            | relayOnly && not relayNow = Just
                "Relay-only without a relay: nothing connects until you add one (Settings > Discovery > 7)"
            | otherwise = Nothing
        notices = [ n | Just n <- [nP, relayNotice, relayOnlyNotice, proxyNotice] ]
    pure ( p ++ d ++ l ++ f ++ ts ++ pl ++ rl ++ xl
         , if null notices then Nothing else Just (intercalate "; " notices) )

-- | The socks_proxy option, when set, is for this run (applied at start);
-- otherwise the stored proxy.  One this version cannot read blocks every
-- connection rather than go around it.
loadStoredProxy :: Maybe String -> IO ([(String, String)], Maybe String)
loadStoredProxy stored = do
    given <- optSocksProxy <$> currentOptions
    case (given, stored) of
        (Nothing, Just v) | not (null v) -> case parseProxyAddr v of
            Right address -> do
                setProxyRoute (RouteVia address)
                pure ([(socksProxyKey, "set")], Nothing)
            Left _ -> do
                setProxyRoute RouteBlocked
                pure ([], Just "stored proxy unreadable: nothing connects until you set it again")
        _ -> pure ([], Nothing)

-- | A setting as read: its value, and a notice when it is not what was
-- stored.
type SettingRead a = (a, Maybe String)

-- | The two privacy settings.  While this version wrote neither key, the
-- stop an earlier build stored says what they are, and both keys are
-- written then ('migrateReach'); afterwards each is read on its own.  An
-- unreadable value gives the default with a notice.
loadPrivacy :: AppConfig -> (String -> IO (Maybe String))
            -> IO ([(String, String)], Maybe String)
loadPrivacy cfg setting = do
    mPolicy <- setting requestsKey
    mRelayOnly <- setting relayOnlyKey
    (rp, rr, migration, migrated) <-
        if isJust mPolicy || isJust mRelayOnly
            then pure (readPolicy mPolicy, readRelayOnly mRelayOnly, Nothing, False)
            else do
                legacy <- setting legacyReachKey
                let (p, r, n) = migrateReach legacy
                pure (p, r, n, isJust legacy)
    writeIORef (cfgRequestPolicy cfg) (fst rp)
    writeIORef (cfgRelayOnly cfg) (fst rr)
    rewrite <- if migrated then rewriteMigrated cfg rp rr else pure Nothing
    let notices = [ n | Just n <- [snd rp, snd rr, migration, rewrite] ]
    pure ( [ (requestsKey, requestPolicyName (fst rp)), (relayOnlyKey, onOffName (fst rr)) ]
         , if null notices then Nothing else Just (intercalate "; " notices) )
  where
    -- The migration is written as the two keys, so the old stop is read no
    -- more; a failed write says so (the stop is migrated again next start).
    rewriteMigrated cfg' p r = do
        w <- storePrivacy cfg' (fst p) (fst r)
        pure $ case w of
            Left e -> Just ("the old privacy stop could not be rewritten as the two settings"
                            ++ saveNote (Left e) ++ "; it is read again at the next start")
            Right () -> Nothing

-- | A stored request policy; none without one.
readPolicy :: Maybe String -> SettingRead RequestPolicy
readPolicy Nothing = (RequestsNone, Nothing)
readPolicy (Just v) = maybe (RequestsNone, Just ("stored requests setting " ++ show v
        ++ " is unknown to this version: none instead")) (\p -> (p, Nothing)) (parseRequestPolicyName v)

-- | A stored relay-only setting; off without one.
readRelayOnly :: Maybe String -> SettingRead Bool
readRelayOnly Nothing = (False, Nothing)
readRelayOnly (Just v) = case v of
    "on" -> (True, Nothing)
    "off" -> (False, Nothing)
    _ -> (False, Just ("stored relay-only setting " ++ show v ++ " is unknown to this version: off instead"))

-- | What the stop an earlier build stored means as the two settings (owner
-- decision MVP-S08; FINISH-PRODUCTION-MVP.md section 8): penumbra is
-- relay-only, twilight card requests, dusk none; daylight and glare took
-- requests from anyone, which is no longer offered, so they give none with
-- a notice saying how to choose card requests; a stop this version cannot
-- read gives the default, with a notice.  A discovery switch is never
-- turned on.
migrateReach :: Maybe String -> (SettingRead RequestPolicy, SettingRead Bool, Maybe String)
migrateReach Nothing = ((RequestsNone, Nothing), (False, Nothing), Nothing)
migrateReach (Just v) = case parseLegacyStop v of
    Just LegacyPenumbra -> ((RequestsNone, Nothing), (True, Nothing), Nothing)
    Just LegacyTwilight -> ((RequestsCard, Nothing), (False, Nothing), Nothing)
    Just LegacyDusk -> ((RequestsNone, Nothing), (False, Nothing), Nothing)
    Just _ -> ((RequestsNone, Nothing), (False, Nothing), Just requestsFromAnyoneGone)
    Nothing -> ((RequestsNone, Nothing), (False, Nothing)
        , Just ("stored privacy stop " ++ show v ++ " is unknown to this version: requests none, relay-only off"))

-- | The notice after a stored daylight or glare.
requestsFromAnyoneGone :: String
requestsFromAnyoneGone =
    "Requests from anyone are no longer offered (now none); to take requests from holders of your contact card, \
    \choose Requests: card (Privacy panel, F5, 1)"

-- | The stops earlier builds stored.
data LegacyStop = LegacyPenumbra | LegacyDusk | LegacyTwilight | LegacyDaylight | LegacyGlare
    deriving stock (Eq, Show)

parseLegacyStop :: String -> Maybe LegacyStop
parseLegacyStop v = lookup (map toLower v)
    [ ("penumbra", LegacyPenumbra), ("dusk", LegacyDusk), ("twilight", LegacyTwilight)
    , ("daylight", LegacyDaylight), ("glare", LegacyGlare) ]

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

-- | Keep the two privacy settings in the store.
storePrivacy :: AppConfig -> RequestPolicy -> Bool -> IO (Either SaveProblem ())
storePrivacy cfg p r = storeSettings cfg
    [ (requestsKey, requestPolicyName p), (relayOnlyKey, onOffName r) ]

-- | Keep a switch ('dhtKey' or 'lanKey') in the store.
storeSwitch :: AppConfig -> String -> Bool -> IO (Either SaveProblem ())
storeSwitch cfg k on = storeSettings cfg [(k, onOffName on)]

onOffName :: Bool -> String
onOffName on = if on then "on" else "off"

-- | Keep several settings in one write: all or none (security review
-- 2026-12-17, M3; a privacy change saves the settings and both switches
-- together).
storeSettings :: AppConfig -> [(String, String)] -> IO (Either SaveProblem ())
storeSettings cfg kvs = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure (Left NoStore)
        Just store -> either (Left . SaveFailed . show) Right
            <$> identityStoreSetSettings store [ (k, Just (settingBytes k v)) | (k, v) <- kvs ]

-- | One byte per value for the privacy settings, the switches and the
-- path; the relays as text.  A name without a code is stored as text
-- (none is).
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
-- every later build).  The old stop's codes are kept for the migration.
settingCodes :: String -> [(String, Word8)]
settingCodes k
    | k == requestsKey = [(requestPolicyName RequestsNone, 0), (requestPolicyName RequestsCard, 1)]
    | k == relayOnlyKey = onOffCodes
    | k == legacyReachKey =
        [ ("penumbra", 1), ("dusk", 2), ("twilight", 3), ("daylight", 4), ("glare", 5) ]
    | k `elem` [dhtKey, lanKey, findableKey, titleSignKey] = onOffCodes
    | k == pathKey = [(pathModeName DirectFirst, 0), (pathModeName DirectOnly, 1)]
    | otherwise = []
  where
    onOffCodes = [("off", 0), ("on", 1)]

-- | A status about a change: a failed save comes first, so that a cut line
-- still says it.
withSaveNote :: Either SaveProblem () -> String -> String
withSaveNote (Left (SaveFailed e)) what =
    "NOT SAVED: " ++ what ++ " (" ++ e ++ "; a restart would bring back the old setting)"
withSaveNote r what = what ++ saveNote r
