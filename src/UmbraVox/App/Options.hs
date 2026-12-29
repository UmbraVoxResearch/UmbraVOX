-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Launch options: a configuration file and command-line switches, never
-- environment variables (owner decision S2, amended 2026-12-18: "there
-- should be no environment value only config and command switches").
--
-- The file is @key = value@ per line; @#@ starts a comment line.  It is
-- read strictly: an unknown key, a malformed line, a bad value or a key
-- given twice refuses the start (it fell back to defaults in silence
-- before).  A file that is group- or world-writable or owned by another
-- user is refused.  A switch overrides the file; @--key value@, or
-- @--key@ alone for an on/off key.  @--data DIR@ and @--config FILE@ are
-- switches only.
--
-- The options are read once at start and kept for the run ('setOptions');
-- the modules that read environment variables before read them here.
module UmbraVox.App.Options
    ( Options(..)
    , noOptions
    , currentOptions
    , setOptions
    , OptionKey(..)
    , optionKeys
    , availableOptionKeys
    , optionAvailable
    , requireOptionKey
    , parseConfigText
    , parseSwitches
    , parseSwitch
    , loadOptions
    , configFileSafe
    , ConfigRole(..)
    , parseRole
    , configInitText
    , writeConfigInit
    , dataDirectory
    , configPath
    ) where

import Control.Exception (SomeException, try)
import Data.Char (isDigit, isSpace, toLower)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, intercalate, isPrefixOf)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath ((</>), takeDirectory)
import System.IO (IOMode(..), hPutStr, withFile)
import System.IO.Unsafe (unsafePerformIO)
import UmbraVox.App.Capabilities (Capability(..), capabilityAllowed, requireCapability)
import UmbraVox.Network.ProxyState (ProxyAddr, parseProxyAddr)
#ifndef mingw32_HOST_OS
import Data.Bits ((.&.), (.|.))
import System.Posix.Files
    ( fileMode, fileOwner, getFileStatus, groupWriteMode, otherWriteMode
    , ownerReadMode, ownerWriteMode, setFileMode )
import System.Posix.User (getEffectiveUserID)
#endif

-- | Every launch option; 'Nothing' is "not set" (the built-in default).
data Options = Options
    { optData               :: Maybe FilePath  -- ^ @--data@: the data directory
    , optConfig             :: Maybe FilePath  -- ^ @--config@: the file (default DATA/config)
    , optPort               :: Maybe Int
    , optDebugLog           :: Maybe Bool
    , optPeers              :: Maybe String
    , optAllowLoopback      :: Maybe Bool
    , optDHT                :: Maybe Bool
    , optDHTBootstrap       :: Maybe String
    , optDHTBootstrapDNS    :: Maybe String
    , optDHTBootstrapNode   :: Maybe Bool
    , optAdvertised         :: Maybe String
    , optRendezvous         :: Maybe String
    , optRendezvousNs       :: Maybe String
    , optRelays             :: Maybe String
    , optRequests           :: Maybe String
    , optRelayOnly          :: Maybe Bool
    , optIdentityStore      :: Maybe FilePath
    , optPassphraseFile     :: Maybe FilePath
    , optRelayKeyFile       :: Maybe FilePath
    , optRelayPort          :: Maybe Int
    , optRelayHost          :: Maybe String
    , optRelayHelpers       :: Maybe String
      -- ^ @relay_helpers@: other relays the relay names to its clients.
    , optRelayAnnounce      :: Maybe Bool
      -- ^ @relay_announce@: the relay announces its entry in the DHT (N1;
      --   off by default, warned about at the start).
    , optRelayPublish       :: Maybe Bool
      -- ^ @relay_publish@: the relay runs its DHT node and publishes its
      --   clients' records without being announced (L22-03; off by default).
    , optRelayDHTPort       :: Maybe Int
      -- ^ @relay_dht_port@: the announcing node's DHT listen port.
    , optSocksProxy         :: Maybe ProxyAddr
      -- ^ @socks_proxy@: every internet connection goes through it.
    , optAscii              :: Maybe Bool  -- ^ @ascii@: draw with ASCII only
    , optNotices            :: [String]
      -- ^ to be said at the start: lines of the file that were ignored
    } deriving stock (Eq, Show)

noOptions :: Options
noOptions = Options Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    Nothing Nothing Nothing Nothing Nothing []

{-# NOINLINE optionsRef #-}
optionsRef :: IORef Options
optionsRef = unsafePerformIO (newIORef noOptions)

-- | The options of this run ('noOptions' until 'setOptions').
currentOptions :: IO Options
currentOptions = readIORef optionsRef

setOptions :: Options -> IO ()
setOptions = writeIORef optionsRef

-- | One key: its name in the file (the switch is @--@ and the name with
-- dashes), whether it is on/off, how a value sets it, and the capability
-- it needs when the active profile may refuse it (the one capability
-- table, 'UmbraVox.App.Capabilities'): a refused key is refused when it
-- is parsed, from the file or the command line, and is not listed in the
-- usage text.
data OptionKey = OptionKey
    { okName  :: String
    , okFlag  :: Bool
    , okHelp  :: String
    , okSet   :: String -> Either String (Options -> Options)
    , okCapability :: Maybe Capability
    }

optionKeys :: [OptionKey]
optionKeys =
    [ flagKey "ascii" "draw with ASCII only and no colour, other characters as ? (off by default)"
        (\v o -> o { optAscii = v })
    , intKey "port" "listening port" (\v o -> o { optPort = v }) 1 65535
    , flagKey "debug_log" "write the runtime log to DATA/umbravox.log (off by default; event names, no content)"
        (\v o -> o { optDebugLog = v })
    , strKey "peers" "host:port,... to connect to at start" (\v o -> o { optPeers = v })
    , flagKey "allow_loopback" "accept loopback addresses in peers (tests)" (\v o -> o { optAllowLoopback = v })
    , flagKey "dht" "take part in the DHT for this run" (\v o -> o { optDHT = v })
    , strKey "dht_bootstrap" "host:port#key,... DHT bootstrap nodes" (\v o -> o { optDHTBootstrap = v })
    , strKey "dht_bootstrap_dns" "DNS name of the bootstrap TXT records" (\v o -> o { optDHTBootstrapDNS = v })
    , flagKey "dht_bootstrap_node" "run as a DHT bootstrap node" (\v o -> o { optDHTBootstrapNode = v })
    , strKey "advertised_endpoint" "host:port,... published as our endpoints" (\v o -> o { optAdvertised = v })
    , (strKey "rendezvous" "host:port of a private rendezvous service" (\v o -> o { optRendezvous = v }))
        `needs` CapRendezvous
    , (strKey "rendezvous_namespace" "namespace at the rendezvous service" (\v o -> o { optRendezvousNs = v }))
        `needs` CapRendezvous
    , strKey "relays" "host:port#key,... relays to park at" (\v o -> o { optRelays = v })
    , oneOfKey "requests" "none or card: who may send you a contact request, for this run only"
        ["none", "card"] (\v o -> o { optRequests = v })
    , flagKey "relay_only" "contacts through relays only (needs a relay), for this run only"
        (\v o -> o { optRelayOnly = v })
    , strKey "identity_store" "identity store file" (\v o -> o { optIdentityStore = v })
    , strKey "passphrase_file" "file (0600) holding the store passphrase" (\v o -> o { optPassphraseFile = v })
    , strKey "relay_key_file" "umbravox relay: the relay key file" (\v o -> o { optRelayKeyFile = v })
    , intKey "relay_port" "umbravox relay: TCP port" (\v o -> o { optRelayPort = v }) 1 65535
    , strKey "relay_host" "umbravox relay: host shown in the entry" (\v o -> o { optRelayHost = v })
    , strKey "relay_helpers"
        "umbravox relay: other relays to name, address:port#key[#announcekey],... (numeric, at most 64)"
        (\v o -> o { optRelayHelpers = v })
    , flagKey "relay_announce"
        "umbravox relay: publish its entry in the DHT (N1; off by default: a listing is public)"
        (\v o -> o { optRelayAnnounce = v })
    , flagKey "relay_publish"
        "umbravox relay: run its DHT node and publish clients' records, not listed (on with relay_announce)"
        (\v o -> o { optRelayPublish = v })
    , intKey "relay_dht_port" "umbravox relay: DHT port of its announcing node"
        (\v o -> o { optRelayDHTPort = v }) 1 65535
    , proxyKey
    ]

proxyKey :: OptionKey
proxyKey = OptionKey "socks_proxy" False
    "host:port of a SOCKS5 proxy (numeric or localhost) for every internet connection"
    (\v -> if null v then Right (\o -> o { optSocksProxy = Nothing }) else
        (\a o -> o { optSocksProxy = Just a }) <$> either (Left . ("socks_proxy: " ++)) Right (parseProxyAddr v))
    Nothing

-- | A string key: nothing when the value is empty.
strKey :: String -> String -> (Maybe String -> Options -> Options) -> OptionKey
strKey n h set = OptionKey n False h (\v ->
    Right (set (if null v then Nothing else Just v))) Nothing

-- | An on/off key.
flagKey :: String -> String -> (Maybe Bool -> Options -> Options) -> OptionKey
flagKey n h set = OptionKey n True h (\v -> case map toLower v of
    x | x `elem` ["on", "1", "true", "yes"] -> Right (set (Just True))
      | x `elem` ["off", "0", "false", "no"] -> Right (set (Just False))
      | otherwise -> Left (n ++ ": on or off, not " ++ show v)) Nothing

-- | An integer key within a range.
intKey :: String -> String -> (Maybe Int -> Options -> Options) -> Int -> Int -> OptionKey
intKey n h set lo hi = OptionKey n False h (\v ->
    let x = read v :: Int
    in if null v then Right (set Nothing)
    else if all isDigit v && length v <= 9 && x >= lo && x <= hi
        then Right (set (Just x))
        else Left (n ++ ": a number from " ++ show lo ++ " to " ++ show hi ++ ", not " ++ show v)) Nothing

-- | A key with a fixed set of names (lower case), or nothing when empty.
oneOfKey :: String -> String -> [String] -> (Maybe String -> Options -> Options) -> OptionKey
oneOfKey n h names set = OptionKey n False h (\v ->
    if null v then Right (set Nothing)
    else if map toLower v `elem` names then Right (set (Just (map toLower v)))
    else Left (n ++ ": " ++ intercalate " or " names ++ ", not " ++ show v)) Nothing

-- | The capability a key needs, if the profile may refuse it.
needs :: OptionKey -> Capability -> OptionKey
needs key cap = key { okCapability = Just cap }

lookupKey :: String -> Maybe OptionKey
lookupKey n = case filter ((== n) . okName) optionKeys of
    (k : _) -> Just k
    [] -> Nothing

-- | Whether the active profile offers a key.
optionAvailable :: OptionKey -> Bool
optionAvailable key = maybe True capabilityAllowed (okCapability key)

-- | Every key the active profile offers (the usage text and the
-- generated configuration file list only these).
availableOptionKeys :: [OptionKey]
availableOptionKeys = filter optionAvailable optionKeys

-- | Fail closed for a key the profile refuses: 'Right' when it is
-- offered, 'Left' with the capability's reason otherwise.
requireOptionKey :: OptionKey -> Either String ()
requireOptionKey key = maybe (Right ()) requireCapability (okCapability key)

-- | The settings of a configuration file, strictly: every line is blank,
-- a comment or @key = value@ with a known key, each key at most once.  A
-- line of 'ignoredKeys' is left out and noted in 'optNotices'.
parseConfigText :: String -> Either String (Options -> Options)
parseConfigText text = go [] id (zip [1 :: Int ..] (lines text))
  where
    go _ acc [] = Right acc
    go seen acc ((n, raw) : rest)
        | null s || "#" `isPrefixOf` s = go seen acc rest
        | otherwise = case break (== '=') s of
            (_, []) -> Left (at n "not key = value")
            (k0, _ : v0) -> do
                let k = trim k0; v = trim v0
                case lookup k ignoredKeys of
                    Just why -> go seen (note why . acc) rest
                    Nothing -> setting seen acc n k v rest
      where s = trim raw
    note why o = o { optNotices = [why] }
    setting seen acc n k v rest = do
        key <- maybe (Left (at n (unknown k))) Right (lookupKey k)
        if k `elem` seen then Left (at n (k ++ " is given twice")) else do
            either (Left . at n) Right (requireOptionKey key)
            set <- either (Left . at n) Right (okSet key v)
            go (k : seen) (set . acc) rest
    at n e = "line " ++ show n ++ ": " ++ e
    unknown k
        | k == "config_hash_pin" = "config_hash_pin is removed (it protected nothing): delete the line"
        | k == "reach" = "reach is removed (the named privacy stops): use requests = none|card and relay_only = on|off"
        | otherwise = "unknown key " ++ show k

-- | Removed keys that do not refuse the file, and what is said instead.
ignoredKeys :: [(String, String)]
ignoredKeys = [ ("relay_for_contacts", "relay_for_contacts was removed; that line of the configuration is ignored") ]

-- | The switches at the front of the arguments; the first argument that
-- is not an option switch ends them.  @Left@ for a missing or bad value.
parseSwitches :: [String] -> Either String (Options -> Options, [String])
parseSwitches = go id
  where
    go acc args = case parseSwitch args of
        Nothing -> Right (acc, args)
        Just (Left e) -> Left e
        Just (Right (set, rest)) -> go (set . acc) rest

-- | One option switch at the front of the arguments: 'Nothing' when the
-- first argument is not one (another flag of the caller, or no switch).
parseSwitch :: [String] -> Maybe (Either String (Options -> Options, [String]))
parseSwitch args = case args of
    ("--data" : d : rest) -> Just (Right (\o -> o { optData = Just d }, rest))
    ("--config" : f : rest) -> Just (Right (\o -> o { optConfig = Just f }, rest))
    [a] | a `elem` ["--data", "--config"] -> Just (Left (a ++ " needs a value"))
    (a : rest) | "--" `isPrefixOf` a, Just key <- lookupKey (switchKey a) ->
        Just (either Left (\() -> switchValue a key rest) (requireOptionKey key))
    _ -> Nothing
  where
    switchKey = map (\c -> if c == '-' then '_' else c) . drop 2

-- | A switch's value: none for an on/off key, the next argument for the
-- others.
switchValue :: String -> OptionKey -> [String] -> Either String (Options -> Options, [String])
switchValue a key rest
    | okFlag key = (\set -> (set, rest)) <$> okSet key "on"
    | otherwise = case rest of
        (v : rest') -> (\set -> (set, rest')) <$> okSet key v
        [] -> Left (a ++ " needs a value")

-- | The data directory: @--data@, else @~/.umbravox@.
dataDirectory :: Options -> IO FilePath
dataDirectory o = maybe ((</> ".umbravox") <$> getHomeDirectory) pure (optData o)

-- | The configuration file: @--config@, else DATA/config.
configPath :: Options -> IO FilePath
configPath o = maybe ((</> "config") <$> dataDirectory o) pure (optConfig o)

-- | The options of this start: the file (when it exists, or when
-- @--config@ names it), then the switches over it.  @Left@ refuses the
-- start.  The caller passes the switches it parsed with 'parseSwitches'.
loadOptions :: Bool -> (Options -> Options) -> IO (Either String Options)
loadOptions readFileToo switches = do
    let fromSwitches = switches noOptions
    path <- configPath fromSwitches
    exists <- doesFileExist path
    if not readFileToo || (not exists && optConfig fromSwitches == Nothing)
        then pure (Right fromSwitches)
        else if not exists
            then pure (Left (path ++ ": no such configuration file"))
            else do
                safe <- configFileSafe path
                case safe of
                    Left e -> pure (Left e)
                    Right () -> do
                        r <- try (readFile path >>= \t -> length t `seq` pure t)
                        pure $ case r of
                            Left (e :: SomeException) -> Left (path ++ ": " ++ show e)
                            Right text -> case parseConfigText text of
                                Left e -> Left (path ++ ", " ++ e)
                                Right fromFile -> Right (switches (fromFile noOptions))

-- | Refuse a file that another user could change: group- or
-- world-writable, or owned by another user.
configFileSafe :: FilePath -> IO (Either String ())
#ifndef mingw32_HOST_OS
configFileSafe path = do
    r <- try (getFileStatus path)
    case r of
        Left (e :: SomeException) -> pure (Left (path ++ ": " ++ show e))
        Right st -> do
            me <- getEffectiveUserID
            let writable = fileMode st .&. (groupWriteMode .|. otherWriteMode)
            pure $ if fileOwner st /= me
                then Left (path ++ ": owned by another user; refused")
                else if writable /= 0
                    then Left (path ++ ": group- or world-writable; refused (chmod go-w)")
                    else Right ()
#else
configFileSafe _ = pure (Right ())
#endif

-- | What @umbravox config init --role@ writes.
data ConfigRole = RoleBootstrap | RoleRelay
    deriving stock (Eq, Show)

parseRole :: String -> Maybe ConfigRole
parseRole r = case r of
    "bootstrap" -> Just RoleBootstrap
    "relay" -> Just RoleRelay
    _ -> Nothing

-- | A configuration file with everything off: the keys of the role first,
-- each with its meaning, empty or off; then every other key, commented.
configInitText :: ConfigRole -> String
configInitText role = unlines $
    [ "# UmbraVOX configuration (" ++ roleName ++ "), written by umbravox config init."
    , "# Everything is off.  Set what this node needs; an unknown key or a bad"
    , "# value refuses the start.  Keep this file writable by you only."
    , "" ] ++ concatMap entry roleKeys ++
    [ "", "# Other keys (unused by this role):" ] ++
    [ "# " ++ okName k ++ " = " ++ off k
    | k <- availableOptionKeys, okName k `notElem` roleKeys ]
  where
    roleName = case role of
        RoleBootstrap -> "DHT bootstrap node"
        RoleRelay -> "public relay"
    roleKeys = case role of
        RoleBootstrap -> ["dht", "dht_bootstrap_node", "advertised_endpoint", "port", "dht_bootstrap"]
        RoleRelay -> ["relay_key_file", "relay_port", "relay_host", "relay_announce", "relay_publish", "relay_dht_port",
            "relay_helpers", "dht_bootstrap"]
    entry n = case lookupKey n of
        Nothing -> []
        Just k -> ["# " ++ okHelp k, okName k ++ " = " ++ off k, ""]
    off k = if okFlag k then "off" else ""

-- | Write 'configInitText' at @path@: never over an existing file; the
-- file is made mode 0600 before anything is written to it.
writeConfigInit :: FilePath -> ConfigRole -> IO (Either String ())
writeConfigInit path role = do
    exists <- doesFileExist path
    if exists
        then pure (Left (path ++ " exists; not overwritten"))
        else do
            r <- try $ do
                createDirectoryIfMissing True (takeDirectory path)
                withFile path WriteMode $ \_ -> pure ()
#ifndef mingw32_HOST_OS
                setFileMode path (ownerReadMode .|. ownerWriteMode)
#endif
                withFile path WriteMode $ \h -> hPutStr h (configInitText role)
            pure $ case r of
                Left (e :: SomeException) -> Left (path ++ ": " ++ show e)
                Right () -> Right ()

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
