-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Public relay mode (T04 package 1, item 4; owner decision 2026-12-16,
-- doc/recovery/T04-RELAY-OPTIONS.md section 13, doc/recovery/LIVE-RELAY.md).
--
-- @umbravox relay --key-file PATH [--port N] [--host H]@ runs the same
-- program as a headless relay for anyone who configured its entry.  It
-- never unlocks or opens the identity store, loads no contacts and starts
-- no chat: a public relay takes connections from strangers, so a flaw in
-- the relay code must not reach a person's identity or conversations.  Its
-- only secret is its relay key, kept in its own file (mode 0600, created
-- exclusively; a file readable by others, malformed or of the wrong length
-- refuses the start, and an existing key is never overwritten).  Users
-- reach it by its printed entry, or through the DHT when the operator
-- turns the announcement on (N1, doc/recovery/NODE-EXCHANGE.md section
-- 5): @relay_announce = on@, off by default and warned about at the
-- start, makes the relay run a DHT node of its own (a fresh key per
-- boot, its own port) and publish its entry every announce period at the
-- closest nodes.  A listing is no trust: clients show the announced
-- relays and use one only when the user adds it.
module UmbraVox.Runtime.RelayNode
    ( RelayNodeConfig(..)
    , defaultRelayNodeConfig
    , parseRelayArgs
    , relayNodeUsage
    , parseRelayArgsWith
    , relayBootstrapList
    , loadOrCreateRelayKey
    , startRelayNode
    , startRelayNodeWith
    , relayEntry
    , relayEntryCode
    , startRelayAnnounceNode
    , startRelayDHTNode
    , relayPublishWarning
    , relayAnnounceWarning
    , relayLocks
    , runRelayNode
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forever)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isSpace)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.Directory (doesFileExist)
import System.IO (BufferMode(..), hSetBuffering, stdout)
#ifndef mingw32_HOST_OS
import Data.Bits ((.&.))
import System.Posix.Files (fileMode, getFileStatus)
import UmbraVox.App.DurableFile (createFile, realSteps)
#else
import System.Directory (emptyPermissions, setOwnerReadable, setOwnerWritable, setPermissions)
#endif

import UmbraVox.App.InstanceLock (lockPaths)
import UmbraVox.ReviewMark (reviewNoticeLines)
import UmbraVox.App.Defaults (defaultDHTPort)
import UmbraVox.Crypto.Random (initCSPRNG)
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Identity.Bootstrap (Entry(..), classifyHost)
import UmbraVox.Identity.EntryCode (EntryCode(..), EntryRelay(..), entryCodeLink, signEntryCode)
import UmbraVox.Network.DHT (DHTState, publishRelayAnnounce)
import UmbraVox.Network.DHT.RelayAnnounce
    ( AnnounceEntry(..), encodeAnnouncement, relayAnnounceOwner, relayAnnounceSeed )
import UmbraVox.Network.DHT.Service
    ( DHTService(..), DHTServiceConfig(..), defaultDHTServiceConfig, decodeHex, encodeHex
    , startDHTService, stopDHTService )
import UmbraVox.Network.DHT.Transport
    ( DHTNodeIdentity(..), DHTTransport, dhtSendRPC, genNodeIdentity, mkNodeIdentity )
import UmbraVox.Network.LiveRelay.HelperList (parseHelperList)
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry, RelayEntry(..), renderRelayEntry)
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Protocol.Encoding (splitOn)

data RelayNodeConfig = RelayNodeConfig
    { rnPort      :: !Int
    , rnKeyFile   :: !FilePath
    , rnHost      :: !String     -- ^ host printed in the entry
    , rnAnnounce  :: !Bool       -- ^ N1: announce this relay in the DHT (off by default)
    , rnPublish   :: !Bool       -- ^ L22-03: run the DHT node to publish clients' records, unlisted
    , rnDHTPort   :: !Int        -- ^ the relay's DHT listen port
    , rnBootstrap :: ![String]   -- ^ the relay's DHT bootstrap nodes (@host:port#key@)
    , rnEntryCode :: !Bool       -- ^ print an entry code and stop
    , rnHelpers   :: !String     -- ^ @relay_helpers@ as written ('parseHelperList')
    } deriving stock (Eq, Show)

-- | The relay's defaults: port 7855, the key file required, @<host>@
-- shown, no announcement, the default DHT port, no bootstrap node.
defaultRelayNodeConfig :: RelayNodeConfig
defaultRelayNodeConfig = RelayNodeConfig
    { rnPort = 7855, rnKeyFile = "", rnHost = "<host>"
    , rnAnnounce = False, rnPublish = False, rnDHTPort = defaultDHTPort, rnBootstrap = []
    , rnEntryCode = False, rnHelpers = "" }

relayNodeUsage :: String
relayNodeUsage = unlines
    [ "usage: umbravox relay [--config FILE | --data DIR] --key-file PATH [--port N] [--host HOST]"
    , "  Runs a public relay (headless; no identity store, contacts or chat)."
    , "  --key-file  the relay key (created 0600 if missing; never overwritten)"
    , "  --port      TCP port (default 7855)"
    , "  --host      host shown in the printed entry (default <host>)"
    , "  --entry-code  print an entry code for this relay, valid 90 days, and stop;"
    , "                it needs --host: the public name or address of this computer"
    , "  relay_key_file, relay_port and relay_host in the configuration file"
    , "  (umbravox config init --role relay) give the same, the switches win."
    , "  relay_announce = on (or --relay-announce) publishes this relay's entry in"
    , "  the DHT (N1): it needs relay_host and dht_bootstrap nodes; relay_dht_port"
    , "  is the DHT port of the announcing node.  Off by default: a listing is public."
    , "  relay_publish = on (or --relay-publish) runs that DHT node without the listing,"
    , "  to publish clients' records (on already with relay_announce): it needs"
    , "  dht_bootstrap nodes.  Off by default: other DHT nodes see its address."
    , "  relay_helpers = ADDRESS:PORT#KEY[#ANNOUNCEKEY],... (or --relay-helpers) names"
    , "  up to 64 other relays to clients that ask; numeric addresses only."
    ]

-- | Parse the arguments after @relay@; the key file is required.
parseRelayArgs :: [String] -> Either String RelayNodeConfig
parseRelayArgs = parseRelayArgsWith defaultRelayNodeConfig

-- | 'parseRelayArgs' over the defaults: the configuration file's
-- relay_port, relay_key_file, relay_host, relay_announce, relay_dht_port
-- and dht_bootstrap (S2); the relay's own switches win.
parseRelayArgsWith :: RelayNodeConfig -> [String] -> Either String RelayNodeConfig
parseRelayArgsWith defaults args =
    go defaults { rnEntryCode = "--entry-code" `elem` args } (filter (/= "--entry-code") args)
  where
    go cfg [] = case rnKeyFile cfg of
        "" -> Left "relay: --key-file is required"
        _ -> Right cfg
    go cfg ("--port" : v : rest) = case reads v of
        [(p, "")] | p >= 1 && p <= 65535 -> go cfg { rnPort = p } rest
        _ -> Left ("relay: bad port " ++ v)
    go cfg ("--key-file" : v : rest)
        | null v = Left "relay: empty key file path"
        | otherwise = go cfg { rnKeyFile = v } rest
    go cfg ("--host" : v : rest)
        | null v || any isSpace v = Left "relay: bad host"
        | otherwise = go cfg { rnHost = v } rest
    go _ (a : _) = Left ("relay: unknown or incomplete argument " ++ a)

-- | The @dht_bootstrap@ list of the options (@host:port#key,...@).
relayBootstrapList :: Maybe String -> [String]
relayBootstrapList =
    maybe [] (filter (not . null) . map (dropWhileEnd isSpace . dropWhile isSpace) . splitOn ',')

-- | Load the relay key, or create it when the file does not exist.
loadOrCreateRelayKey :: FilePath -> IO (Either String DHTNodeIdentity)
loadOrCreateRelayKey path = do
    exists <- doesFileExist path
    if exists then load else create
  where
    load = do
        permsOk <- ownerOnly
        if not permsOk
            then pure (Left ("relay: key file " ++ path ++ " must be mode 0600"))
            else do
                raw <- BS.readFile path
                let hex = C8.unpack (C8.takeWhile (not . isSpace) raw)
                case decodeHex hex of
                    Just sec | BS.length sec == 32 && length hex == 64 -> do
                        m <- mkNodeIdentity sec
                        pure (maybe (Left "relay: key file holds an invalid key") Right m)
                    _ -> pure (Left ("relay: key file " ++ path ++ " is malformed"))
    create = do
        ident <- genNodeIdentity
        r <- try (writeSecret (encodeHex (niSecret ident) ++ "\n"))
        pure $ case r of
            Left (e :: SomeException) -> Left ("relay: cannot create key file: " ++ show e)
            Right () -> Right ident
#ifndef mingw32_HOST_OS
    ownerOnly = do
        st <- getFileStatus path
        pure (fileMode st .&. 0o077 == 0)
    writeSecret s = createFile realSteps "relay-key.tmp" path (C8.pack s)
#else
    ownerOnly = pure True
    writeSecret s = do
        writeFile path s
        setPermissions path (setOwnerWritable True (setOwnerReadable True emptyPermissions))
#endif

-- | Start a public relay; returns the service and the relay's key
-- identity (its entry is 'relayEntry').
startRelayNode :: RelayNodeConfig -> IO (Either String (RelayService, DHTNodeIdentity))
startRelayNode = startRelayNodeWith (pure Nothing)

-- | 'startRelayNode' with where the relay's DHT node is, for publishing its
-- clients' records (D22-08); without one they are refused.
startRelayNodeWith :: IO (Maybe DHTState) -> RelayNodeConfig
                   -> IO (Either String (RelayService, DHTNodeIdentity))
startRelayNodeWith dht cfg = case parseHelperList (rnHelpers cfg) of
    Left e -> pure (Left e)
    Right helpers -> loadOrCreateRelayKey (rnKeyFile cfg)
        >>= either (pure . Left) (listenAs dht cfg helpers)

listenAs :: IO (Maybe DHTState) -> RelayNodeConfig -> [HelperEntry] -> DHTNodeIdentity
         -> IO (Either String (RelayService, DHTNodeIdentity))
listenAs dht cfg helpers ident = do
    rs <- newRelayServer ident defaultRelayLimits (pure helpers)
    setRelayDHT rs dht
    r <- startRelayService rs (rnPort cfg)
    pure (fmap (\svc -> (svc, ident)) r)

-- | The entry a relay prints and announces.
relayEntry :: RelayNodeConfig -> DHTNodeIdentity -> RelayEntry
relayEntry cfg ident = RelayEntry (rnHost cfg) (rnPort cfg) (niPublic ident)

-- | The entry code of this relay, issued at @now@ for 90 days.  It is signed
-- with a key derived from the relay secret under a label of its own, so the
-- relay needs no second key file; the sequence is the time of issue.
relayEntryCode :: RelayNodeConfig -> DHTNodeIdentity -> Word64 -> IO (Either String String)
relayEntryCode cfg ident now
    | classifyHost (rnHost cfg) == Nothing =
        pure (Left "relay: an entry code needs --host: a public host name or address")
    | otherwise = do
        seed <- HKDFFFI.hkdfSHA256 (C8.pack "UmbraVOX_RelayEntryCodeKey_v1") (niSecret ident)
            (C8.pack "ed25519") 32
        announce <- relayAnnounceSeed (niSecret ident) >>= maybe (pure Nothing) relayAnnounceOwner
        signed <- maybe (pure Nothing) (signEntryCode seed . code) announce
        pure (maybe (Left "relay: the entry code does not encode") Right (signed >>= entryCodeLink))
  where
    entry = Entry (rnHost cfg) (fromIntegral (rnPort cfg)) (niPublic ident) ""
    code announce = EntryCode BS.empty now now (now + 90 * 86400) [EntryRelay entry announce]

-- | The locks this run takes ('UmbraVox.App.InstanceLock').  Printing an
-- entry code takes none: the relay whose code it prints is running, and it
-- writes nothing but a missing key file, never over an existing one.
relayLocks :: RelayNodeConfig -> FilePath -> [FilePath]
relayLocks cfg dir
    | rnEntryCode cfg = []
    | otherwise = lockPaths dir Nothing

printEntryCode :: RelayNodeConfig -> IO (Either String ())
printEntryCode cfg = do
    eIdent <- loadOrCreateRelayKey (rnKeyFile cfg)
    case eIdent of
        Left e -> pure (Left e)
        Right ident -> do
            now <- floor <$> getPOSIXTime
            relayEntryCode cfg ident now >>= either (pure . Left) (fmap Right . putStrLn)

-- | What the operator is told when the announcement is on (N1: the
-- setting is shown with a warning).  With the announcement the process is
-- a DHT node for others too: it answers their requests and keeps their
-- records (presence records are sealed; relay announcements are public).
relayAnnounceWarning :: String
relayAnnounceWarning =
    "WARNING: relay_announce is on: this relay's address and key are published in the DHT,"
    ++ " where anyone can list them; a relay sees who connects and when (not content)."
    ++ " This process then also serves DHT requests for other nodes and stores their"
    ++ " sealed records and relay announcements."
    ++ " It also publishes its clients' records." ++ " Off by default (relay_announce = off)."

-- | What the operator is told with @relay_publish@ and no announcement.
relayPublishWarning :: String
relayPublishWarning =
    "WARNING: relay_publish is on: this relay runs a DHT node. Its address is still visible to other"
    ++ " DHT nodes, and it answers their requests and stores their records for them."
    ++ " The relay is not listed. It publishes for clients only while it knows DHT nodes in at least"
    ++ " 3 other networks. Off by default (relay_publish = off)."

-- | The DHT node the settings ask for: the announcing one
-- ('startRelayAnnounceNode', which publishes too), else with @relay_publish@
-- one that only publishes (no announcement is ever sent, no @relay_host@
-- needed), else none.
startRelayDHTNode :: RelayNodeConfig -> DHTNodeIdentity -> IO (Either String (Maybe DHTService))
startRelayDHTNode cfg ident
    | rnAnnounce cfg = fmap Just <$> startRelayAnnounceNode cfg ident
    | not (rnPublish cfg) = pure (Right Nothing)
    | null (rnBootstrap cfg) =
        pure (Left "relay: relay_publish needs dht_bootstrap nodes (host:port#key)")
    | otherwise = do
        putStrLn relayPublishWarning
        fmap Just <$> startDHTService (relayDHTConfig cfg) Nothing

relayDHTConfig :: RelayNodeConfig -> DHTServiceConfig
relayDHTConfig cfg = (defaultDHTServiceConfig (rnDHTPort cfg)) { dscBootstrapNodes = rnBootstrap cfg }

-- | The announcing node (N1): a DHT node of this relay with a fresh key
-- per boot, its own port and the configured bootstrap nodes, whose
-- announce round publishes the entry ('publishRelayAnnounce') at the
-- closest nodes.  Refuses the start without a host to announce (the
-- default @<host>@ is not one) or without a bootstrap node, and when the
-- entry does not encode.  Prints the warning and what each round did.
startRelayAnnounceNode :: RelayNodeConfig -> DHTNodeIdentity -> IO (Either String DHTService)
startRelayAnnounceNode cfg ident
    | rnHost cfg == "<host>" || not (validHost (rnHost cfg)) =
        pure (Left "relay: relay_announce needs relay_host: a public host name or address")
    | null (rnBootstrap cfg) =
        pure (Left "relay: relay_announce needs dht_bootstrap nodes (host:port#key)")
    | otherwise = case encodeAnnouncement entry of
        Nothing -> pure (Left "relay: the entry does not encode (host, port or key)")
        Just _ -> do
            putStrLn relayAnnounceWarning
            let svcCfg = relayDHTConfig cfg
                hook = announceRound (niSecret ident) entry
            r <- startDHTService svcCfg (Just hook)
            case r of
                Left e -> pure (Left e)
                Right dsv -> do
                    putStrLn ("Announcing in the DHT every "
                        ++ show (dscAnnounceSeconds svcCfg) ++ " s from DHT port "
                        ++ show (rnDHTPort cfg) ++ ".")
                    pure (Right dsv)
  where
    entry = AnnounceEntry (rnHost cfg) (rnPort cfg) (niPublic ident)
    validHost h = length h <= 253 && not (any isSpace h)

-- | One announce round: publish and say what became of it.  What a round
-- reports is what this node did (kept here, how many nodes asked), not
-- what the nodes asked kept: a 'Store' is not acknowledged as kept.
announceRound :: BS.ByteString -> AnnounceEntry -> DHTState -> DHTTransport -> IO ()
announceRound secret entry st transport = do
    now <- floor <$> getPOSIXTime :: IO Word64
    r <- publishRelayAnnounce st secret entry now (dhtSendRPC transport)
    putStrLn $ case r of
        Left e -> "Announcement not published: " ++ show e
        Right (True, 0) -> "Announcement kept here only: no DHT peer known yet (not published)."
        Right (False, 0) -> "Announcement not published: kept nowhere and no DHT peer known yet."
        Right (kept, n) ->
            "Announced in the DHT (" ++ show n ++ " node(s) asked to keep it"
                ++ (if kept then ")." else "; not kept here: the replay window is full).")

-- | Run until the process is stopped.  Prints the entry for the operator;
-- with the announcement on, its warning, and a relay whose announcing
-- node cannot start stops (fail closed).
runRelayNode :: RelayNodeConfig -> IO (Either String ())
runRelayNode cfg = do
    -- A service's output goes to a pipe: without this the log stays empty.
    hSetBuffering stdout LineBuffering
    initCSPRNG
    mapM_ putStrLn reviewNoticeLines
    if rnEntryCode cfg then printEntryCode cfg else serveRelay cfg

serveRelay :: RelayNodeConfig -> IO (Either String ())
serveRelay cfg = do
    dhtRef <- newIORef Nothing
    r <- startRelayNodeWith (readIORef dhtRef) cfg
    case r of
        Left e -> pure (Left e)
        Right (svc, ident) -> do
            putStrLn ("Relay entry: " ++ renderRelayEntry (relayEntry cfg ident))
            putStrLn "Public relay running (no identity store, no contacts, no chat)."
            rDht <- startRelayDHTNode cfg ident
            case rDht of
                Left e -> do
                    stopRelayService svc
                    pure (Left e)
                Right Nothing -> forever (threadDelay (3600 * 1000000))
                Right (Just dsv) -> do
                    writeIORef dhtRef (Just (dsvState dsv))
                    _ <- try (forever (threadDelay (3600 * 1000000)))
                        :: IO (Either SomeException ())
                    stopDHTService dsv
                    stopRelayService svc
                    pure (Right ())
