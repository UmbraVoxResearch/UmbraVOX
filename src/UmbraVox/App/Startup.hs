-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Startup helpers for identity and persistence recovery.
module UmbraVox.App.Startup
    ( newDefaultAppConfig
    , initializeLocalIdentity
    , initializePersistentIdentity
    , initializePersistentIdentityWith
    , initializeIdentityWith
    , defaultIdentityStorePath
    , identityStorePathFromOptions
    , reopenIdentityStore
    , readPassphraseFile
    , installUnlockedStore
    , identityStorePassphraseGuidance
    , PassphraseEntry(..)
    , PassphrasePrompt
    , PassphraseUI(..)
    , textPassphraseUI
    , initializeIdentityUI
    , chooseNewPassphrase
    , fileWeakWarning
    , unlockAttempts
    , addPersistentContact
    , addPendingContact
    , adoptContactName
    , acceptPersistentContact
    , acceptPersistentRequest
    , syncContactsFromStore
    , nudgeRelayRuntime
    , removePersistentContact
    , markPersistentContactVerified
    , applyPersistenceAnswer
    , persistenceAnswerEnables
    , setPersistencePreference
    , refreshPackagedPluginCatalog
    , refreshTransportProviderCatalog
    , resolvePersistencePreference
    , resolvePersistencePreferenceAt
    , resolveIdentity
    , resolveIdentityAt
    , restorePersistentState
    , restorePersistentStateAt
    , expandHome
    ) where

import UmbraVox.App.TitleSign (initialTitle)
import UmbraVox.App.KeepTable (emptyKeepTable)
import UmbraVox.App.Backoff (noMisses)
import Control.Exception (SomeException, catch)
import Control.Concurrent.MVar (newMVar, tryPutMVar)
import Control.Monad (unless, void, when)
import Data.Char (isSpace, toLower)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, newIORef, readIORef, writeIORef, modifyIORef')
import Data.List (dropWhileEnd, isInfixOf)
import Data.Maybe (isJust, isNothing)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)
import System.Exit (exitFailure)
#ifdef mingw32_HOST_OS
import System.Directory (setPermissions, emptyPermissions, setOwnerReadable, setOwnerWritable)
#else
import System.Posix.Files
    ( ownerReadMode, ownerWriteMode, setFileMode, unionFileModes
    , fileMode, getFileStatus )
import Data.Bits ((.&.))
#endif
import qualified Network.Socket as NS

import UmbraVox.Network.ProxyState (ProxyRoute(..), setProxyRoute)
import UmbraVox.Network.LookupCache (emptyLookupCache, forgetOwner)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Network.LocalNet (newLanState)
import UmbraVox.Protocol.Knock (newKnockState)
import UmbraVox.App.Options (Options(..), currentOptions, dataDirectory)
import UmbraVox.Network.Discovery (newDiscoveryManager)
import UmbraVox.Network.DHT.Service (parseHostPort)
import UmbraVox.Network.Rendezvous.Client (RendezvousTarget(..), defaultRendezvousTarget)
import UmbraVox.Network.LiveRelay.Protocol (parseRelayEntry)
import UmbraVox.Network.PeerManager (newPeerManager)
import UmbraVox.BuildProfile
    ( BuildPlugin, BuildPluginId(..), PackagedPluginRuntime(..), PluginManifest
    , loadPackagedPluginRuntimeCatalog, mvpStrictProfile, pluginEnabled
    )
import UmbraVox.Crypto.BIP39 (generatePassphrase)
import UmbraVox.Chat.OutboundQueue (newQueue, maxQueueDepth, maxMessageAge)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.Crypto.KeyStore
    ( loadIdentityKey, saveIdentityKey
    , loadIdentityKeyAt, saveIdentityKeyAt
    )
import UmbraVox.Storage.Class (StorageHandle(..))
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.SecureBytes (SecureBytes, fromByteString, toByteString, zeroAndFree)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), ikEd25519Secret)
import UmbraVox.Chat.Contacts
    ( Contact(..), ContactError(..), ContactList, addContact, emptyContacts
    , contactListFromList, contactListToList
    , removeContact, setContactVerified )
import qualified UmbraVox.Chat.Contacts as Contacts
import UmbraVox.Identity.Store
    ( IdentityStore, StoredContact(..), StoreError(..), ContactState(..), NameRefusal(..), identityStoreAdoptContactName
    , createIdentityStore, identityStoreAddContact, identityStoreContacts
    , CardUse, identityStoreAcceptRequest, identityStoreAddPending
    , identityStoreWithContacts
    , identityStoreIdentity, identityStoreMarkVerified
    , identityStoreRemoveContact, openIdentityStore )
import qualified UmbraVox.Identity.Passphrase as Policy
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..))
import UmbraVox.Storage.Anthony
    ( AnthonyDB, loadConversations, loadMessages
    , openDB, openDBWithKey, saveSetting
    )
import UmbraVox.Storage.AnthonyAdapter (anthonyStorageHandle)
import UmbraVox.Storage.Encryption
    ( getOrCreateSalt, deriveStorageKey )
import UmbraVox.Storage.InMemory (newInMemoryStorage)
import UmbraVox.App.DisplayName (loadDisplayName)
import UmbraVox.App.Config
    ( AppConfig(..), BootstrapRun(..), PathMode(..), RequestPolicy(..) )
import UmbraVox.App.Defaults (defaultDHTPort)
import UmbraVox.Plugin.Registry (defaultPersistencePlugins, enablePlugin, resolveEnable)
import qualified UmbraVox.Plugin.Registry as Registry
import UmbraVox.App.Types
    ( SessionInfo(..), SessionCrypto(..), ContactStatus(..), restoredEntry, newTracker )
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.Protocol.Encoding (defaultPorts)
import UmbraVox.Network.ProviderCatalog
    ( CachedTransportProvider(..), ProviderManifest, TransportProvider
    , loadTransportProviderRuntimeCatalog
    )

persistenceSettingKey :: String
persistenceSettingKey = "storage.persistent.enabled"

-- | Split a comma-separated option value into trimmed, non-empty items.
commaList :: Maybe String -> [String]
commaList = maybe [] (filter (not . null) . map (dropWhileEnd isSpace . dropWhile isSpace) . splitComma)
  where
    splitComma s = case break (== ',') s of
        (a, []) -> [a]
        (a, _ : rest) -> a : splitComma rest

newDefaultAppConfig :: IO AppConfig
newDefaultAppConfig = do
    -- Launch options: the configuration file and the command switches
    -- (S2; never environment variables).
    opts <- currentOptions
    -- Before anything can connect; the stored proxy follows with the settings.
    mapM_ (setProxyRoute . RouteVia) (optSocksProxy opts)
    randomName <- generatePassphrase 1
    listenPort <- maybe (findAvailablePort defaultPorts) pure (optPort opts)
    dataDir <- dataDirectory opts
    let logPath = dataDir ++ "/umbravox.log"
    packagedPluginRuntimeCatalog <- loadPackagedPluginRuntimeCatalog
    let packagedPluginCatalog = map toCatalogEntry packagedPluginRuntimeCatalog
    transportProviderRuntimeCatalog <- loadTransportProviderRuntimeCatalog
    let transportProviderCatalog = map toProviderCatalogEntry transportProviderRuntimeCatalog
    let debugEnabled = optDebugLog opts == Just True
        initialDebug = if pluginEnabled PluginRuntimeLogging then debugEnabled else False
        -- Owner decision 2026-12-17: everything is off by default, in every build.
        initialMDNS = False
        initialPersistencePref = if pluginEnabled PluginPersistentStorage then Nothing else Just False
        initialAutoSave = pluginEnabled PluginPersistentStorage
    -- MVP-NET-DHT / MVP-NET-03 opt-in network configuration.  These are
    -- data, not a trust root: bootstrap nodes are untrusted until the Noise
    -- handshake authenticates them, and nothing is advertised or contacted
    -- unless the user set the corresponding option (or TUI control).
    let dhtBootstrapEnv = optDHTBootstrap opts
        dhtBootstrapDNSEnv = optDHTBootstrapDNS opts
        advertisedEnv = optAdvertised opts
        rendezvousEnv = optRendezvous opts
        rendezvousNsEnv = optRendezvousNs opts
        relaysEnv = optRelays opts
        dhtOn = optDHT opts == Just True
        dhtBootstrapNodes =
            [ spec | spec <- commaList dhtBootstrapEnv, Just _ <- [parseHostPort (takeWhile (/= '#') spec)] ]
        advertisedEndpoints =
            [ InvEndpoint host (fromIntegral port)
            | spec <- commaList advertisedEnv
            , Just (host, port) <- [parseHostPort spec]
            ]
        relayEntries = [ e | spec <- commaList relaysEnv, Just e <- [parseRelayEntry spec] ]
        rendezvousTarget = do
            spec <- rendezvousEnv
            (host, port) <- parseHostPort spec
            ns <- case rendezvousNsEnv of
                Nothing -> Just (rtNamespace defaultRendezvousTarget)
                Just n | validNamespace n -> Just (C8.pack n)
                       | otherwise -> Nothing
            Just RendezvousTarget { rtHost = host, rtPort = port, rtNamespace = ns }
        validNamespace n = not (null n) && length n <= 64 && all (\c -> c > ' ' && c <= '~') n
    initialStorage <- newInMemoryStorage
    peerMgr <- newPeerManager
    discoveryMgr <- newDiscoveryManager peerMgr
    AppConfig
        <$> newIORef listenPort
        <*> newIORef randomName
        <*> newIORef Nothing
        <*> newIORef Map.empty
        <*> newIORef 1
        <*> newIORef initialDebug
        <*> newIORef logPath
        <*> newIORef initialMDNS
        <*> newIORef False
        <*> newIORef (dataDir ++ "/umbravox.db")
        <*> newIORef initialPersistencePref
        <*> newIORef packagedPluginCatalog
        <*> newIORef packagedPluginRuntimeCatalog
        <*> newIORef transportProviderCatalog
        <*> newIORef transportProviderRuntimeCatalog
        <*> newIORef Nothing
        <*> newIORef Nothing
        <*> newIORef []
        <*> newLanState     -- cfgLan: the real network, nothing turned on
        <*> newIORef 30
        <*> newIORef initialAutoSave
        <*> newIORef Nothing
        <*> newIORef False  -- cfgEphemeral: off by default
        <*> newIORef initialStorage  -- cfgStorage: starts as in-memory; upgraded to Anthony on DB open
        <*> newIORef defaultPersistencePlugins  -- cfgPluginRegistry: all persistence plugins disabled
        <*> newMVar ()      -- cfgLogLock: runtime log serialization
        <*> newIORef 0      -- cfgLogWriterPID: single-writer PID tracking
        <*> pure peerMgr               -- cfgPeerManager: M24.2
        <*> pure discoveryMgr          -- cfgDiscoveryManager: M24.2
        <*> newIORef Set.empty         -- cfgDiscoverySources: M24.2 (populated by discoverPeers)
        <*> newIORef Nothing           -- cfgDNSDiscoveryDomain: M24.2
        <*> newIORef (dhtOn && pluginEnabled PluginDiscovery)  -- cfgDHTEnabled: opt-in
        <*> newIORef dhtBootstrapNodes  -- cfgDHTBootstrapNodes: untrusted until authenticated
        <*> newIORef defaultDHTPort     -- cfgDHTPort: MVP-NET-DHT (DHT Noise IK listener)
        <*> newIORef (case dhtBootstrapDNSEnv of   -- cfgDHTBootstrapDNS: configured only
                Just d | not (null d) -> Just d
                _ -> Nothing)
        <*> newIORef emptyContacts     -- cfgContacts: MVP-ID-01 (verified pins only)
        <*> newIORef Nothing           -- cfgIdentityStore: MVP-ID-02 (set on unlock)
        <*> newIORef Map.empty         -- cfgGroups: MVP-GRP-01 (live, memory-only)
        <*> newIORef advertisedEndpoints -- cfgAdvertisedEndpoints: nothing published unless set
        <*> newIORef Nothing             -- cfgLearnedEndpoint: learned from the DHT (WF-08), nothing yet
        <*> newIORef rendezvousTarget    -- cfgRendezvousTarget: opt-in private rendezvous
        <*> newIORef Nothing             -- cfgPresenceThread: rendezvous presence timer
        <*> newIORef relayEntries        -- cfgRelayEntries: configured relays only
        <*> (newMVar () >>= \l -> newIORef (BootstrapRun 0 Map.empty l Set.empty)) -- cfgBootstrapRun
        <*> newIORef Map.empty           -- cfgRelayParked: parking workers
        <*> newIORef Nothing             -- cfgRelayThread: relay runtime loop and its nudge
        <*> newIORef False               -- cfgNetworkAssumed: tests only
        <*> newIORef RequestsNone     -- cfgRequestPolicy: requests none (contacts only) is the default
        <*> newIORef False             -- cfgRelayOnly: direct first, relays as backup
        <*> newIORef Map.empty           -- cfgContactRelays: learned per contact
        <*> newIORef Nothing             -- cfgAnnouncedRelays: N1 listing, none yet
        <*> newIORef 0                   -- cfgAnnouncedRelaySel: first entry
        <*> newIORef []                  -- cfgIdentityWarnings
        <*> newIORef Map.empty           -- cfgSessionPeers: sessions with pinned contacts
        <*> newIORef Map.empty           -- cfgPendingPlain: responder queues before start
        <*> newIORef (dhtOn && pluginEnabled PluginDiscovery)  -- cfgWantDHT: off unless switched on
        <*> newIORef False               -- cfgWantLAN: off unless switched on
        <*> newIORef False               -- cfgFindable: off by default (D22-06)
        <*> newIORef DirectFirst         -- cfgPathMode: direct first, relays as backup
        <*> newIORef False               -- cfgOffline: online
        <*> newKnockState                -- cfgKnock: start minute, replay cache, keys
        <*> newIORef Map.empty           -- cfgDirectDials: none in flight
        <*> newIORef Map.empty           -- cfgRelayHealth: nothing tried yet
        <*> newIORef []                  -- cfgRelayDecoys: made when first needed
        <*> newIORef []                  -- cfgReachFillers: likewise
        <*> newIORef Map.empty           -- cfgRequests: no contact request pending
        <*> newIORef False               -- cfgLocked: unlocked (WF-09)
        <*> newIORef 0                   -- cfgLockGeneration: no lock yet
        <*> newIORef emptyLookupCache    -- cfgLookupCache: nothing looked up
        <*> newIORef Nothing  -- cfgNameNotice
        <*> newIORef False               -- cfgLockClosed
        <*> newIORef Nothing             -- cfgUnreachable
        <*> newIORef noMisses            -- cfgPassphraseMisses
        <*> newIORef False               -- cfgArrived
        <*> newIORef emptyKeepTable      -- cfgKeep: nothing to keep yet
        <*> newIORef Nothing             -- cfgHelp: no helper runner yet
        <*> newIORef initialTitle        -- cfgTitle: on, nothing unread

initializeLocalIdentity :: AppConfig -> IO IdentityKey
initializeLocalIdentity cfg = do
    identity <- resolveIdentityEphemeral cfg
    writeIORef (cfgIdentity cfg) (Just identity)
    logEvent cfg "identity.ready" []
    pure identity

-- | Initialize the encrypted persistent identity and contacts (MVP-ID-02).
--
-- Configuration is explicit:
--
--   * @identity_store@ (option) — store file path.
--   * @passphrase_file@ (option) — @0600@ file holding the
--     passphrase (one trailing newline is stripped).  A file is used so
--     the secret is not on the command line or in the environment.
--
-- When the store exists it is unlocked and its identity and verified
-- contacts are loaded.  When it does not exist a fresh identity is
-- generated and the store is created.  In the strict MVP profile both
-- settings are required (D03-B: no ephemeral identity).  Development
-- builds keep the previous ephemeral behaviour when they are absent.
initializePersistentIdentity :: AppConfig -> IO IdentityKey
initializePersistentIdentity cfg = initializePersistentIdentityWith cfg Nothing

-- | One answer of the interactive passphrase prompt.
data PassphraseEntry
    = TypedPassphrase SecureBytes
    -- ^ A passphrase typed with no echo.
    | GeneratePassphrase
    -- ^ An empty entry: the user asks for a generated passphrase (REV-D2).

-- | An interactive passphrase prompt: 'Nothing' when the terminal gives
-- nothing (EOF, a non-interactive stdin); the strict profile fails closed.
type PassphrasePrompt = IO (Maybe PassphraseEntry)

-- | How the start asks: the prompt, whether a weak new passphrase is to be
-- used all the same (D25-25), whether to ask again after the @n@th wrong
-- one, and where its notes go.
data PassphraseUI = PassphraseUI
    { uiPrompt :: PassphrasePrompt
    , uiAcceptWeak :: Policy.PassphraseWeakness -> IO Bool
    , uiWrong :: Int -> IO Bool
    , uiSay :: String -> IO ()
    }

-- | The plain text prompts of @prompt@: a weak passphrase is not used
-- unless the caller says otherwise, and a wrong one is asked again up to
-- 'unlockAttempts' times.
textPassphraseUI :: PassphrasePrompt -> PassphraseUI
textPassphraseUI prompt = PassphraseUI
    { uiPrompt = prompt
    , uiAcceptWeak = const (pure False)
    , uiWrong = \n -> do
        let again = n < unlockAttempts
        when again (hPutStrLn stderr (wrongPassphraseRemedy n))
        pure again
    , uiSay = hPutStrLn stderr
    }

-- | How many entries an unlock at the start takes before it stops.
unlockAttempts :: Int
unlockAttempts = 3

-- | Like 'initializePersistentIdentity', but accepts an optional
-- interactive passphrase prompt.
--
-- The prompt is used only when the store path is known and no passphrase
-- file is configured.  A terminal UI supplies a no-echo prompt; a headless
-- node supplies 'Nothing' and therefore fails closed.  In the strict MVP
-- profile a missing store path defaults to @\<data-dir\>/identity.store@
-- so interactive use needs no environment setup.
--
-- A new store's passphrase is judged on every route:
-- 'chooseNewPassphrase' asks about a weak one, 'createStore' warns about
-- one from a passphrase file (D25-25, D25-26).  An existing store is unlocked, and a wrong passphrase is asked
-- again at the prompt ('unlockInteractive'); nothing here resets a store.
initializePersistentIdentityWith
    :: AppConfig
    -> Maybe PassphrasePrompt
    -> IO IdentityKey
initializePersistentIdentityWith = initializeIdentityWith (const (pure ()))

-- | 'initializePersistentIdentityWith' with a step before a new store is
-- made at the prompt: the first start asks for the display name there,
-- before the passphrase (D22-41).
initializeIdentityWith
    :: (AppConfig -> IO ())
    -> AppConfig
    -> Maybe PassphrasePrompt
    -> IO IdentityKey
initializeIdentityWith onNewStore cfg = initializeIdentityUI onNewStore cfg . fmap textPassphraseUI

-- | The same with the way the questions are asked (text prompts or the
-- start dialogs).
initializeIdentityUI
    :: (AppConfig -> IO ())
    -> AppConfig
    -> Maybe PassphraseUI
    -> IO IdentityKey
initializeIdentityUI onNewStore cfg mUI = do
    opts <- currentOptions
    let mPwFile = optPassphraseFile opts
    mPath <- identityStorePathFromOptions
    case mPath of
        Nothing -> initializeLocalIdentity cfg
        Just path -> case mPwFile of
            Just pwFile -> do
                noteNewStore (hPutStrLn stderr) path
                pw <- readPassphraseFile pwFile
                unlockOrCreateIdentity cfg False path pw
            Nothing -> case mUI of
                Just ui -> do
                    isNew <- not <$> doesFileExist path
                    when isNew (onNewStore cfg)
                    noteNewStore (uiSay ui) path
                    if isNew
                        then newStoreInteractive cfg path ui
                        else unlockInteractive cfg path 1 ui
                Nothing -> withoutPassphrase cfg
  where
    withoutPassphrase cfg'
        | mvpStrictProfile = failClosedNoPassphrase
        | otherwise = initializeLocalIdentity cfg'

-- | A new store from the prompt: the passphrase is chosen under the
-- policy; no choice (an unreadable terminal, three refusals) fails closed.
newStoreInteractive :: AppConfig -> FilePath -> PassphraseUI -> IO IdentityKey
newStoreInteractive cfg path ui = do
    mPw <- chooseNewPassphrase unlockAttempts (uiPrompt ui) (uiAcceptWeak ui) (uiSay ui)
    case mPw of
        Just pw -> unlockOrCreateIdentity cfg True path pw
        Nothing
            | mvpStrictProfile -> failClosedNoPassphrase
            | otherwise -> initializeLocalIdentity cfg

-- | Unlock an existing store from the prompt.  A wrong passphrase changes
-- nothing and is asked again while 'uiWrong' says so (REV-08: it is
-- remedied by entering it again, never by a reset); then the start stops.
unlockInteractive :: AppConfig -> FilePath -> Int -> PassphraseUI -> IO IdentityKey
unlockInteractive cfg path attempt ui = do
    mEntry <- uiPrompt ui
    let again = do
            more <- uiWrong ui attempt
            if more then unlockInteractive cfg path (attempt + 1) ui else wrongPassphraseFatal
    case mEntry of
        Just (TypedPassphrase pw) -> do
            estore <- openIdentityStore path pw
            zeroAndFree pw
            case estore of
                Right store -> installUnlockedStore cfg store
                Left StoreWrongPassphrase -> again
                Left e -> passphraseOrStoreFatal e
        -- An empty entry is not a passphrase for an existing store: it is a
        -- refused entry, never a creation.
        Just GeneratePassphrase -> again
        Nothing -> wrongPassphraseFatal

-- | The remedy for a wrong passphrase at the start, shown before the next
-- entry.  The store is untouched; nothing offers a reset.
wrongPassphraseRemedy :: Int -> String
wrongPassphraseRemedy attempt =
    "  Wrong passphrase: nothing was changed. Enter it again (entry "
    ++ show (attempt + 1) ++ " of " ++ show unlockAttempts ++ ")."

-- | A wrong passphrase at the start when no entry is left or none can be
-- asked for (a passphrase file, a headless node): the start stops, and the
-- message is the remedy, never a reset (REV-08).
wrongPassphraseFatal :: IO a
wrongPassphraseFatal = do
    mapM_ (hPutStrLn stderr)
        [ "FATAL: wrong passphrase for the identity store. Nothing was changed:"
        , "the store and the identity in it are untouched. Run again and enter the"
        , "passphrase (a passphrase file holds it on its first line). There is no"
        , "reset: without the passphrase the identity cannot be recovered, so do"
        , "not delete the store file."
        ]
    exitFailure

-- | A store error at the start: a wrong passphrase gets the remedy, any
-- other error the store's words.
passphraseOrStoreFatal :: StoreError -> IO a
passphraseOrStoreFatal StoreWrongPassphrase = wrongPassphraseFatal
passphraseOrStoreFatal e = storeFatal e

-- | What a user must know before choosing the passphrase of a new identity
-- store (decision T15, TODO M36E.10; policy REV-D2).  Until scrypt
-- replaces it after the MVP (M36E.BF.17), the store key is one
-- HKDF-SHA256 of the passphrase: whoever copies the store file can test
-- passphrases offline at hash speed, so its strength is the passphrase's
-- alone.  Threat model row A02b.  The policy that refuses a weak entry
-- and offers a generated passphrase is 'UmbraVox.Identity.Passphrase'.
identityStorePassphraseGuidance :: [String]
identityStorePassphraseGuidance =
    [ "  Creating a new encrypted identity store."
    , "  Its key is derived from the passphrase by a fast method, so anyone who"
    , "  copies the store file can try passphrases offline very quickly. Best is"
    , "  the generated one (leave the entry empty) or at least six random words,"
    , "  never a phrase you have read or used. A weak one is used only if you say so."
    , "  It cannot be recovered: losing it loses this identity."
    ]

-- | Read the passphrase of a new identity store (MVP-07, TODO M36E.10).
-- A weak entry is used only if @ask@ says yes (D25-25).  An empty entry gives a locally generated
-- passphrase, shown once and typed back to confirm ('confirmGenerated').
-- A typed passphrase is read twice: a typo at creation would lose the
-- identity, since the store cannot be opened without the exact passphrase
-- ('confirmTyped').  Each refusal or mismatch uses one of @attempts@;
-- then, like a prompt that gives no passphrase, 'Nothing' (the strict
-- profile fails closed).  Nothing is written here.
chooseNewPassphrase
    :: Int -> PassphrasePrompt -> (Policy.PassphraseWeakness -> IO Bool) -> (String -> IO ())
    -> IO (Maybe SecureBytes)
chooseNewPassphrase attempts prompt ask say
    | attempts <= 0 = Nothing <$ say "  No passphrase was chosen; no identity store was created."
    | otherwise = do
        mEntry <- prompt
        case mEntry of
            Nothing -> Nothing <$ say "  No passphrase was given; no identity store was created."
            Just GeneratePassphrase -> do
                pw <- Policy.generateStorePassphrase
                confirmGenerated pw attempts prompt say
            Just (TypedPassphrase pw) -> do
                bytes <- toByteString pw
                case Policy.assessPassphrase bytes of
                    Policy.PassphraseWeak why -> do
                        say ("  Weak: " ++ Policy.weaknessText why
                             ++ ". A copy of the store file can be opened by guessing it.")
                        yes <- ask why
                        if yes
                            then confirmTyped pw attempts prompt ask say
                            else do
                                zeroAndFree pw
                                say ("  Not used. " ++ Policy.passphraseRemedy)
                                chooseNewPassphrase (attempts - 1) prompt ask say
                    Policy.PassphraseStrong _ -> confirmTyped pw attempts prompt ask say

-- | What the start says when the passphrase file holds a weak passphrase:
-- the reason without any number, never the passphrase.
fileWeakWarning :: Policy.PassphraseWeakness -> String
fileWeakWarning why =
    "WARNING: the passphrase in the passphrase file is weak (" ++ reason why ++ "): anyone who copies the "
    ++ "store file can open it by guessing. Change it in Preferences, Change passphrase, and in the file."
  where
    reason (Policy.WeakTooShort _) = "too short"
    reason Policy.WeakCommon = "a common password or an obvious pattern"
    reason (Policy.WeakLowBits _) = "too easy to guess"

-- | Confirm a typed passphrase: the second entry must equal it.
confirmTyped
    :: SecureBytes -> Int -> PassphrasePrompt -> (Policy.PassphraseWeakness -> IO Bool) -> (String -> IO ())
    -> IO (Maybe SecureBytes)
confirmTyped pw attempts prompt ask say = do
    say "  Enter the same passphrase again to confirm."
    same <- entryEquals pw =<< prompt
    if same
        then pure (Just pw)
        else do
            zeroAndFree pw
            say "  The passphrases differ; enter it again."
            chooseNewPassphrase (attempts - 1) prompt ask say

-- | Confirm the generated passphrase @pw@: it is shown once (never
-- written anywhere) and must be typed back, so a misread copy is caught
-- before the store exists.  A mismatch shows the same phrase again; when
-- no attempt is left the phrase is released and nothing is created.
confirmGenerated :: SecureBytes -> Int -> PassphrasePrompt -> (String -> IO ()) -> IO (Maybe SecureBytes)
confirmGenerated pw attempts prompt say
    | attempts <= 0 = Nothing <$ zeroAndFree pw
    | otherwise = do
        phrase <- C8.unpack <$> toByteString pw
        mapM_ say (generatedPassphraseLines phrase)
        say "  Type it to confirm (no echo)."
        same <- entryEquals pw =<< prompt
        if same
            then pure (Just pw)
            else do
                say "  That is not the generated passphrase; here it is again."
                confirmGenerated pw (attempts - 1) prompt say

-- | The phrase on a line of its own, so that no word of it is cut at 80
-- columns.
generatedPassphraseLines :: String -> [String]
generatedPassphraseLines phrase =
    [ "  Generated passphrase (shown once; write it down):"
    , "    " ++ phrase
    , "  A terminal keeps a scrollback." ]

-- | Whether a prompt answer is a typed passphrase equal to @pw@.
entryEquals :: SecureBytes -> Maybe PassphraseEntry -> IO Bool
entryEquals pw (Just (TypedPassphrase other)) = do
    a <- toByteString pw
    b <- toByteString other
    pure (constantEq a b)
entryEquals _ _ = pure False

-- | Print 'identityStorePassphraseGuidance' when the store at @path@ does
-- not exist yet, i.e. when the passphrase about to be read will create it.
noteNewStore :: (String -> IO ()) -> FilePath -> IO ()
noteNewStore say path = do
    exists <- doesFileExist path
    unless exists $ mapM_ say identityStorePassphraseGuidance

-- | Fail closed: the strict profile cannot run without a passphrase.
failClosedNoPassphrase :: IO a
failClosedNoPassphrase = do
    hPutStrLn stderr
        "FATAL: strict MVP profile requires an encrypted identity store."
    hPutStrLn stderr
        "Set passphrase_file in the configuration (or --passphrase-file) or run with an interactive terminal."
    exitFailure

-- | Unlock the store at @path@, creating it with a fresh identity when it
-- does not exist.  Fails closed on any store error.
unlockOrCreateIdentity :: AppConfig -> Bool -> FilePath -> SecureBytes -> IO IdentityKey
unlockOrCreateIdentity cfg told path pw = do
    exists <- doesFileExist path
    if exists
        then unlockExisting cfg path pw
        else createStore cfg told path pw

-- | Unlock an existing store; a wrong passphrase stops with the remedy
-- (never a reset), any other error with the store's words.
unlockExisting :: AppConfig -> FilePath -> SecureBytes -> IO IdentityKey
unlockExisting cfg path pw = do
    estore <- openIdentityStore path pw
    zeroAndFree pw
    case estore of
        Left e -> passphraseOrStoreFatal e
        Right store -> installUnlockedStore cfg store

-- | Create the store at @path@ with a fresh identity.  @told@: the weakness
-- of the passphrase was already said and accepted at the prompt (D25-25);
-- otherwise it comes from a passphrase file and is warned about (D25-26).
createStore :: AppConfig -> Bool -> FilePath -> SecureBytes -> IO IdentityKey
createStore cfg told path pw = do
    bytes <- toByteString pw
    case Policy.assessPassphrase bytes of
        Policy.PassphraseWeak why | not told -> hPutStrLn stderr (fileWeakWarning why)
        _ -> pure ()
    identity <- genIdentity
    estore <- createIdentityStore path pw identity
    zeroAndFree pw
    case estore of
        Left e -> storeFatal e
        Right store -> installUnlockedStore cfg store

-- | An unlocked store becomes the app's: its identity, its handle and
-- its contacts are set, and the event is logged (the start and the
-- unlock after a lock share this step).
installUnlockedStore :: AppConfig -> IdentityStore -> IO IdentityKey
installUnlockedStore cfg store = do
    let identity = identityStoreIdentity store
    contacts <- identityStoreContacts store
    writeIORef (cfgIdentity cfg) (Just identity)
    writeIORef (cfgIdentityStore cfg) (Just store)
    writeIORef (cfgContacts cfg) (loadStoredContacts contacts)
    loadDisplayName cfg
    logEvent cfg "identity.store.unlocked" []
    pure identity

-- | Unlock the store at @path@ again after a lock (WF-09, UAT-23).  A
-- store is never created here: a missing file, a wrong passphrase or any
-- other store error is 'Left', and the caller stays locked (the start
-- exits instead).  A wrong passphrase makes no change at all.
reopenIdentityStore
    :: AppConfig -> FilePath -> SecureBytes -> IO (Either StoreError IdentityKey)
reopenIdentityStore cfg path pw = do
    estore <- openIdentityStore path pw
    case estore of
        Left e -> pure (Left e)
        Right store -> Right <$> installUnlockedStore cfg store

-- | Default store location in the strict profile:
-- @DATA\/identity.store@ (@--data@, else @~\/.umbravox@).
defaultIdentityStorePath :: IO FilePath
defaultIdentityStorePath = do
    dir <- dataDirectory =<< currentOptions
    pure (dir ++ "/identity.store")

-- | Where the identity store is: the @identity_store@ option, else
-- @DATA\/identity.store@ in the strict MVP profile, else nowhere (a
-- development build's ephemeral identity).  The start and the unlock
-- after a lock ('reopenIdentityStore') agree through this function.
identityStorePathFromOptions :: IO (Maybe FilePath)
identityStorePathFromOptions = do
    opts <- currentOptions
    case optIdentityStore opts of
        Just path -> pure (Just path)
        Nothing
            | mvpStrictProfile -> Just <$> defaultIdentityStorePath
            | otherwise -> pure Nothing

-- | Read a passphrase from a @0600@ file, stripping one trailing newline.
-- Fails closed on an unreadable, empty or world/group-readable file.
readPassphraseFile :: FilePath -> IO SecureBytes
readPassphraseFile path = do
#ifndef mingw32_HOST_OS
    st <- getFileStatus path
    when (fileMode st .&. 0o077 /= 0) $ do
        hPutStrLn stderr
            ("FATAL: passphrase file " ++ path ++ " must be mode 0600")
        exitFailure
#endif
    raw <- BS.readFile path
    let trimmed = C8.takeWhile (/= '\n') raw
    when (BS.null trimmed) $ do
        hPutStrLn stderr ("FATAL: passphrase file " ++ path ++ " is empty")
        exitFailure
    fromByteString trimmed

-- | Convert stored contacts into the in-memory verified-contact list.
loadStoredContacts :: [StoredContact] -> ContactList
loadStoredContacts = foldl' step emptyContacts
  where
    step cl c =
        case addContact Contact
                { contactFingerprint = scFingerprint c
                , contactDisplayName = scName c
                , contactVerified = scVerified c
                , contactEndpoints = scEndpoints c
                , contactEd25519 = scEd25519Public c
                , contactX25519 = scX25519Public c
                , contactState = scState c
                } cl of
            Right cl' -> cl'
            Left _ -> cl  -- duplicate or invalid entry: fail closed, keep prior

storeFatal :: StoreError -> IO a
storeFatal e = do
    hPutStrLn stderr ("FATAL: identity store error: " ++ show e)
    exitFailure

-- | Add a contact to the unlocked identity store and the in-memory list.
--
-- The in-memory repository is updated first so a duplicate or invalid
-- contact is rejected before any disk write; if the disk write fails the
-- in-memory list is left unchanged.  When no store is unlocked (a
-- development build running an ephemeral identity) the contact is kept in
-- memory only; the strict MVP profile always starts with an unlocked store.
addPersistentContact :: AppConfig -> StoredContact -> IO (Either StoreError ())
addPersistentContact cfg c = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- readIORef (cfgContacts cfg)
    case addContact (toContact c) contacts of
        Left DuplicateContact -> pure (Left StoreDuplicateContact)
        Left ContactLimitReached -> pure (Left StoreTooLarge)
        Left ContactNotFound ->
            pure (Left (StoreInvalidContact "contact not found"))
        Right contacts' -> case mStore of
            Nothing -> do
                writeIORef (cfgContacts cfg) contacts'
                pure (Right ())
            Just store -> do
                r <- identityStoreAddContact store c
                case r of
                    Left e -> pure (Left e)
                    Right () -> do
                        -- Not @contacts'@: a block or removal may be newer.
                        syncContactsFromStore cfg store
                        nudgeRelayRuntime cfg
                        pure (Right ())

-- | Nothing looked up about a removed contact is kept (N3).
forgetLookups :: AppConfig -> Fingerprint -> IO ()
forgetLookups cfg (Fingerprint fpb) = forgetOwner (cfgLookupCache cfg) fpb

-- | Remove a contact from the unlocked identity store and memory.
removePersistentContact :: AppConfig -> Fingerprint -> IO (Either StoreError ())
removePersistentContact cfg fp = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> do
            forgetLookups cfg fp
            changeContacts cfg $ \cl ->
                case removeContact fp cl of
                    Right cl' -> cl'
                    Left _ -> cl
            pure (Right ())
        Just store -> do
            r <- identityStoreRemoveContact store fp
            case r of
                Left e -> pure (Left e)
                Right () -> do
                    forgetLookups cfg fp
                    syncContactsFromStore cfg store
                    nudgeRelayRuntime cfg
                    pure (Right ())

-- | Mark a contact verified in the unlocked identity store and memory.
--
-- Verification is the only path to trust; it never happens implicitly.
markPersistentContactVerified
    :: AppConfig -> Fingerprint -> Bool -> IO (Either StoreError ())
markPersistentContactVerified cfg fp verified = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> do
            changeContacts cfg $ \cl ->
                case setContactVerified fp verified cl of
                    Right cl' -> cl'
                    Left _ -> cl
            pure (Right ())
        Just store -> do
            r <- identityStoreMarkVerified store fp verified
            case r of
                Left e -> pure (Left e)
                Right () -> do
                    syncContactsFromStore cfg store
                    nudgeRelayRuntime cfg
                    pure (Right ())

-- | Ask the relay runtime, if it runs, to reconcile its parking workers
-- now rather than at its next round (up to 60 s): a contact just added or
-- verified can then reach us through our relays at once.  Only the
-- runtime's own loop reconciles, so two reconciliations never race.
nudgeRelayRuntime :: AppConfig -> IO ()
nudgeRelayRuntime cfg =
    readIORef (cfgRelayThread cfg) >>= mapM_ (\(_, nudge) -> void (tryPutMVar nudge ()))

-- | Convert a stored contact into the in-memory repository entry.
toContact :: StoredContact -> Contact
toContact c = Contact
    { contactFingerprint = scFingerprint c
    , contactDisplayName = scName c
    , contactVerified = scVerified c
    , contactEndpoints = scEndpoints c
    , contactEd25519 = scEd25519Public c
    , contactX25519 = scX25519Public c
    , contactState = scState c
    }

-- | Reload the in-memory list from the store after a change, so the two
-- never disagree about a contact's state.
syncContactsFromStore :: AppConfig -> IdentityStore -> IO ()
syncContactsFromStore cfg store =
    identityStoreWithContacts store (atomicWriteIORef (cfgContacts cfg) . loadStoredContacts)

-- | Change the in-memory list in one step (no store).
changeContacts :: AppConfig -> (ContactList -> ContactList) -> IO ()
changeContacts cfg f = atomicModifyIORef' (cfgContacts cfg) (\cl -> (f cl, ()))

-- | Run a store change for a contact, then resync memory and nudge the
-- relay runtime; without a store (a development build's ephemeral
-- identity) apply @inMemory@ to the in-memory list only.
contactChange
    :: AppConfig -> (IdentityStore -> IO (Either StoreError ()))
    -> (ContactList -> ContactList) -> IO (Either StoreError ())
contactChange cfg onStore inMemory = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> Right () <$ changeContacts cfg inMemory
        Just store -> do
            r <- onStore store
            syncContactsFromStore cfg store
            nudgeRelayRuntime cfg
            pure r

-- | Accept a relationship (MVP-S04): the identity becomes (or stays) an
-- accepted, unverified-unless-already-verified contact; refused when
-- blocked.  See 'identityStoreAcceptContact'.
acceptPersistentContact :: AppConfig -> StoredContact -> IO (Either StoreError ())
acceptPersistentContact cfg = acceptPersistentRequest cfg Nothing

-- | 'acceptPersistentContact' for a request that uses up a one-use card
-- ('identityStoreAcceptRequest').
acceptPersistentRequest :: AppConfig -> Maybe CardUse -> StoredContact -> IO (Either StoreError ())
acceptPersistentRequest cfg use c = do
    closed <- isNothing <$> readIORef (cfgIdentityStore cfg)
    -- A card is used up only by a write: a lock meanwhile refuses.
    if closed && isJust use then pure (Left StoreReleased)
    else contactChange cfg (\store -> identityStoreAcceptRequest store use c) (upsertAccepted (toContact c))
  where
    upsertAccepted new cl = case Contacts.lookupContact (contactFingerprint new) cl of
        Just old -> contactListFromList (old { contactState = ContactAccepted }
                        : filter ((/= contactFingerprint new) . contactFingerprint) (contactListToList cl))
        Nothing -> either (const cl) id (addContact new { contactState = ContactAccepted, contactVerified = False } cl)

-- | Take the name an accepted contact gave
-- ('identityStoreAdoptContactName'); 'Right Nothing' when it is now the
-- contact's.  Without a store nothing is taken.
adoptContactName :: AppConfig -> Fingerprint -> String -> IO (Either StoreError (Maybe NameRefusal))
adoptContactName cfg fp name = do
    own <- readIORef (cfgDisplayName cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure (Left StoreNotFound)
        Just store -> do
            r <- identityStoreAdoptContactName store own fp name
            when (r == Right Nothing) (syncContactsFromStore cfg store)
            pure r

-- | Add a pending contact (card, first use); an identity
-- already stored is left as it is ('StoreDuplicateContact').
addPendingContact :: AppConfig -> StoredContact -> IO (Either StoreError ())
addPendingContact cfg c0 =
    let c = c0 { scState = ContactPending, scVerified = False }
    in contactChange cfg (`identityStoreAddPending` c) (\cl -> either (const cl) id (addContact (toContact c) cl))

applyPersistenceAnswer :: AppConfig -> String -> IO Int
applyPersistenceAnswer cfg answer = do
    ephemeral <- readIORef (cfgEphemeral cfg)
    if not (pluginEnabled PluginPersistentStorage) && ephemeral
        then do
            writeIORef (cfgPersistencePreference cfg) (Just False)
            writeIORef (cfgDBEnabled cfg) False
            pure 0
        else if persistenceAnswerEnables answer
            then do
                setPersistencePreference cfg True
                restorePersistentState cfg `catch` \(_ :: SomeException) -> do
                    logEvent cfg "persistence.restore.failed" []
                    writeIORef (cfgDBEnabled cfg) False
                    pure 0
            else do
                setPersistencePreference cfg False
                logEvent cfg "persistence.mode" [("enabled", "false")]
                writeIORef (cfgDBEnabled cfg) False
                pure 0

persistenceAnswerEnables :: String -> Bool
persistenceAnswerEnables raw =
    normalize raw `elem` ["y", "yes"]
  where
    normalize = map toLower . dropWhileEnd isSpace . dropWhile isSpace

resolvePersistencePreference :: AppConfig -> IO (Maybe Bool)
resolvePersistencePreference cfg = do
    if not (pluginEnabled PluginPersistentStorage)
        then do
            writeIORef (cfgPersistencePreference cfg) (Just False)
            pure (Just False)
        else do
            dbPath <- readIORef (cfgDBPath cfg)
            home <- getHomeDirectory
            let path = expandHome home dbPath
            pref <- resolvePersistencePreferenceAt path
            writeIORef (cfgPersistencePreference cfg) pref
            pure pref

resolvePersistencePreferenceAt :: FilePath -> IO (Maybe Bool)
resolvePersistencePreferenceAt "" = pure Nothing
resolvePersistencePreferenceAt path = do
    let prefPath = persistencePreferencePath path
    exists <- doesFileExist prefPath
    if not exists
        then pure Nothing
        else do
            raw <- (do
                contents <- readFile prefPath
                length contents `seq` pure contents
                ) `catch` \(_ :: SomeException) -> pure ""
            pure (parsePersistenceFlag raw)

refreshPackagedPluginCatalog :: AppConfig -> IO ()
refreshPackagedPluginCatalog cfg = do
    packagedPluginRuntimeCatalog <- loadPackagedPluginRuntimeCatalog
    let packagedPluginCatalog = map toCatalogEntry packagedPluginRuntimeCatalog
    writeIORef (cfgPackagedPluginCatalog cfg) packagedPluginCatalog
    writeIORef (cfgPackagedPluginRuntimeCatalog cfg) packagedPluginRuntimeCatalog

refreshTransportProviderCatalog :: AppConfig -> IO ()
refreshTransportProviderCatalog cfg = do
    transportProviderRuntimeCatalog <- loadTransportProviderRuntimeCatalog
    let transportProviderCatalog = map toProviderCatalogEntry transportProviderRuntimeCatalog
    writeIORef (cfgTransportProviderCatalog cfg) transportProviderCatalog
    writeIORef (cfgTransportProviderRuntimeCatalog cfg) transportProviderRuntimeCatalog

toCatalogEntry :: PackagedPluginRuntime -> (BuildPlugin, PluginManifest)
toCatalogEntry runtimeEntry = (pprPlugin runtimeEntry, pprManifest runtimeEntry)

toProviderCatalogEntry :: CachedTransportProvider -> (TransportProvider, ProviderManifest)
toProviderCatalogEntry runtimeEntry = (ctpProvider runtimeEntry, ctpManifest runtimeEntry)

resolveIdentity :: IO IdentityKey
resolveIdentity = do
    if not (pluginEnabled PluginIdentityPersistence)
        then genIdentity
        else do
            mIdentity <- loadIdentityKey
            case mIdentity of
                Just ik -> pure ik
                Nothing -> do
                    ik <- genIdentity
                    saveIdentityKey ik
                    pure ik

-- | Like 'resolveIdentity' but routes identity key I/O through the
-- 'StorageHandle' in 'cfgStorage' and skips persistence when ephemeral is set.
resolveIdentityEphemeral :: AppConfig -> IO IdentityKey
resolveIdentityEphemeral cfg = do
    ephemeral <- readIORef (cfgEphemeral cfg)
    if not (pluginEnabled PluginIdentityPersistence) || ephemeral
        then genIdentity
        else do
            sh <- readIORef (cfgStorage cfg)
            mIdentity <- shLoadIdentityKey sh
            case mIdentity of
                Just ik -> pure ik
                Nothing -> do
                    ik <- genIdentity
                    shSaveIdentityKey sh ik
                    pure ik

resolveIdentityAt :: FilePath -> IO IdentityKey
resolveIdentityAt path = do
    mIdentity <- loadIdentityKeyAt path
    case mIdentity of
        Just ik -> pure ik
        Nothing -> do
            ik <- genIdentity
            saveIdentityKeyAt path ik
            pure ik

restorePersistentState :: AppConfig -> IO Int
restorePersistentState cfg = do
    if not (pluginEnabled PluginPersistentStorage)
        then do
            writeIORef (cfgDBEnabled cfg) False
            pure 0
        else do
            dbPath <- readIORef (cfgDBPath cfg)
            home <- getHomeDirectory
            let path = expandHome home dbPath
            restorePersistentStateAt cfg path

restorePersistentStateAt :: AppConfig -> FilePath -> IO Int
restorePersistentStateAt cfg path =
    restorePersistentStateAtUnsafe cfg path `catch` \(_ :: SomeException) -> do
        writeIORef (cfgDBEnabled cfg) False
        pure 0

-- Finding: M1.1.3 — restorePersistentStateAtUnsafe opened the database with
-- 'openDB', which stores no encryption key in the 'AnthonyDB' handle.  Even
-- though 'Storage.Encryption' and the encrypted 'saveMessage'/'loadMessages'
-- paths existed, the application never supplied a key at startup, so all
-- production data was written and read as plaintext.
--
-- Vulnerability: At-rest encryption for message content and conversation names
-- was fully implemented in the storage layer but never activated at the
-- application level, making the feature a dead letter.  Any process with read
-- access to the database file (backup, snooping daemon, offline disk access)
-- could read all messages and peer names verbatim.
--
-- Fix: When the local identity key is available in 'cfgIdentity', derive a
-- 'StorageKey' from the identity's Ed25519 secret and a per-install random
-- salt (loaded or created by 'getOrCreateSalt').  Open the database with
-- 'openDBWithKey' so that all subsequent reads and writes use AEAD encryption.
-- When no identity is loaded (e.g. during isolated unit tests that seed the DB
-- without an identity), fall back to 'openDB' to preserve backward
-- compatibility.
--
-- Verified: Existing tests that use 'mkTestConfig' (cfgIdentity = Nothing) and
-- 'seedPersistentDB' (openDB, plaintext) continue to pass via the fallback path.
-- Production flow (initializeLocalIdentity → restorePersistentState) activates
-- the encrypted path.
restorePersistentStateAtUnsafe :: AppConfig -> FilePath -> IO Int
restorePersistentStateAtUnsafe cfg path = do
    mIdentity <- readIORef (cfgIdentity cfg)
    ephemeral <- readIORef (cfgEphemeral cfg)
    -- M17.3.7: only create DB directory when persistence is active (not ephemeral)
    unless ephemeral $ createDirectoryIfMissing True (takeDirectory path)
    db <- case mIdentity of
        Just ik -> do
            salt <- if ephemeral
                then randomBytes 32  -- in-memory salt, never written to disk
                else do
                    let saltPath = path ++ ".salt"
                    getOrCreateSalt saltPath
            edSecBS <- toByteString (ikEd25519Secret ik)
            storageKey <- deriveStorageKey salt edSecBS
            openDBWithKey path storageKey
        Nothing ->
            openDB path
    writeIORef (cfgAnthonyDB cfg) (Just db)
    sh <- anthonyStorageHandle db
    writeIORef (cfgStorage cfg) sh
    writeIORef (cfgDBEnabled cfg) True
    writeIORef (cfgPersistencePreference cfg) (Just True)
    -- M17.3.6: enable message-storage (and deps) in the runtime plugin
    -- registry now that the DB is open, then guard the .pref sidecar write
    -- behind the plugin check so no preference file touches disk when the
    -- message-storage plugin is disabled.
    enableMessageStoragePlugin cfg
    pluginReg <- readIORef (cfgPluginRegistry cfg)
    when (not ephemeral && Registry.pluginEnabled "message-storage" pluginReg) $
        rememberPersistencePreferenceAt path True
    saveSetting db persistenceSettingKey "1"
    logEvent cfg "persistence.mode" [("enabled", "true"), ("path", path)]
    convs <- loadConversations db
    results <- mapM (restoreConversationSafe cfg db) convs
    let failCount = length (filter not results)
    when (failCount > 0) $
        logEvent cfg "persistence.decrypt.failed"
            [("conversations_failed", show failCount)]
    Map.size <$> readIORef (cfgSessions cfg)

-- | Update the in-memory persistence preference and, when the
-- message-storage runtime plugin is active, persist the choice to the
-- .pref sidecar file (M17.3.6).
setPersistencePreference :: AppConfig -> Bool -> IO ()
setPersistencePreference cfg enabled = do
    writeIORef (cfgPersistencePreference cfg) (Just enabled)
    ephemeral <- readIORef (cfgEphemeral cfg)
    pluginReg <- readIORef (cfgPluginRegistry cfg)
    when (pluginEnabled PluginPersistentStorage
          && not ephemeral
          && Registry.pluginEnabled "message-storage" pluginReg) $ do
        dbPath <- readIORef (cfgDBPath cfg)
        home <- getHomeDirectory
        rememberPersistencePreferenceAt (expandHome home dbPath) enabled

-- | Enable the message-storage plugin (and its transitive dependencies)
-- in the runtime plugin registry.  Called when the database is
-- successfully opened so that subsequent .pref writes are allowed.
enableMessageStoragePlugin :: AppConfig -> IO ()
enableMessageStoragePlugin cfg = do
    reg <- readIORef (cfgPluginRegistry cfg)
    case resolveEnable "message-storage" reg of
        Right toEnable ->
            writeIORef (cfgPluginRegistry cfg) (foldr enablePlugin reg toEnable)
        Left _ -> pure ()  -- unknown plugin; do nothing

rememberPersistencePreferenceAt :: FilePath -> Bool -> IO ()
rememberPersistencePreferenceAt "" _ = pure ()
rememberPersistencePreferenceAt path enabled = do
    let prefPath = persistencePreferencePath path
        value = if enabled then "1\n" else "0\n"
    createDirectoryIfMissing True (takeDirectory prefPath)
    writeFile prefPath value `catch` \(_ :: SomeException) -> pure ()
#ifdef mingw32_HOST_OS
    setPermissions prefPath (setOwnerWritable True (setOwnerReadable True emptyPermissions))
        `catch` \(_ :: SomeException) -> pure ()
#else
    setFileMode prefPath (ownerReadMode `unionFileModes` ownerWriteMode)
        `catch` \(_ :: SomeException) -> pure ()
#endif

persistencePreferencePath :: FilePath -> FilePath
persistencePreferencePath path = path ++ ".pref"

parsePersistenceFlag :: String -> Maybe Bool
parsePersistenceFlag raw =
    case map toLower (dropWhileEnd isSpace (dropWhile isSpace raw)) of
        "1"     -> Just True
        "true"  -> Just True
        "yes"   -> Just True
        "y"     -> Just True
        "0"     -> Just False
        "false" -> Just False
        "no"    -> Just False
        "n"     -> Just False
        _       -> Nothing

restoreConversationSafe :: AppConfig -> AnthonyDB -> (Int, String, String, Int) -> IO Bool
restoreConversationSafe cfg db conv =
    (restoreConversation cfg db conv >> pure True)
    `catch` \(_ :: SomeException) -> pure False

restoreConversation
    :: AppConfig
    -> AnthonyDB
    -> (Int, String, String, Int)
    -> IO ()
restoreConversation cfg db (convId, _pubkey, name, _created) = do
    chatSec <- randomBytes 32
    dhSec   <- randomBytes 32
    dhPub   <- randomBytes 32
    -- Random keys are never all-zero, so initChatSession cannot return Nothing here.
    mSession <- initChatSession chatSec BS.empty dhSec dhPub
    let session = case mSession of
                      Just s  -> s
                      Nothing -> error "restoreConversation: ratchet init with random keys \
                                      \returned Nothing (impossible)"
    sessRef <- newIORef session
    lockRef <- newMVar ()
    histRef <- newIORef []
    statRef <- newIORef Offline
    oq <- newQueue maxQueueDepth maxMessageAge
    tracker <- newTracker False
    let si = SessionInfo
            { siTransport = Nothing
            , siCrypto = RatchetCrypto sessRef
            , siSessionLock = lockRef
            , siRecvTid = Nothing
            , siPeerName = name
            , siHistory = histRef
            , siStatus = statRef
            , siOutboundQueue = oq
            , siDelivery = tracker
            }
    msgs <- loadMessages db convId 500
    let formatted = map (\(sender, content, _ts) -> restoredEntry sender content) msgs
    writeIORef histRef formatted
    modifyIORef' (cfgNextId cfg) (max (convId + 1))
    modifyIORef' (cfgSessions cfg) (Map.insert convId si)
    logEvent cfg "persistence.restore.session"
        [ ("session_id", show convId)
        , ("peer", name)
        , ("messages", show (length formatted))
        ]

expandHome :: FilePath -> FilePath -> FilePath
expandHome home ('~':'/':rest)
    | ".." `isInfixOf` rest = home ++ "/.umbravox/umbravox.db"  -- safe fallback
    | otherwise = home ++ '/' : rest
expandHome _ path = path

findAvailablePort :: [Int] -> IO Int
findAvailablePort [] = pure 1111
findAvailablePort (p:ps) = do
    ok <- tryBindPort p
    if ok then pure p else findAvailablePort ps

tryBindPort :: Int -> IO Bool
tryBindPort port = (do
    let hints = NS.defaultHints
            { NS.addrFlags = [NS.AI_PASSIVE]
            , NS.addrSocketType = NS.Stream
            , NS.addrFamily = NS.AF_UNSPEC
            }
    addrs <- NS.getAddrInfo (Just hints) Nothing (Just (show port)) :: IO [NS.AddrInfo]
    results <- mapM tryBindAddr addrs
    pure (or results)
    ) `catch` \(_ :: SomeException) -> pure False

tryBindAddr :: NS.AddrInfo -> IO Bool
tryBindAddr addr =
    (do
        sock <- NS.openSocket addr
        when (NS.addrFamily addr == NS.AF_INET6) $
            NS.setSocketOption sock NS.IPv6Only 1 `catch` \(_ :: SomeException) -> pure ()
        result <- ((do
            NS.setSocketOption sock NS.ReuseAddr 1
            NS.bind sock (NS.addrAddress addr)
            pure True
            ) `catch` \(_ :: SomeException) -> pure False)
        NS.close sock `catch` \(_ :: SomeException) -> pure ()
        pure result
        ) `catch` \(_ :: SomeException) -> pure False
