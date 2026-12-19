{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.BuildProfile
    ( BuildPluginId(..)
    , BuildPluginTier(..)
    , BuildPluginCategory(..)
    , BuildPluginSource(..)
    , PluginHost(..)
    , PluginEntrypoint(..)
    , PluginLaunchSpec(..)
    , PluginLoadStatus(..)
    , PackagedPluginRuntime(..)
    , PluginManifest(..)
    , BuildPlugin(..)
    , buildChasteOnly
    , buildProfileName
    , releaseProfileName
    , buildPluginRegistry
    , extensionPluginRegistry
    , allKnownPlugins
    , enabledPlugins
    , disabledPlugins
    , packagedPlugins
    , pluginEnabled
    , pluginName
    , pluginDescription
    , pluginManifestPath
    , loadPluginManifestFields
    , loadPackagedPluginManifestFields
    , loadPluginManifest
    , loadPackagedPluginManifests
    , loadPackagedPluginCatalog
    , loadPackagedPluginRuntimeCatalog
    , pluginManifestApiSupported
    , pluginManifestHost
    , pluginManifestEntrypoint
    , pluginManifestLaunchSpec
    , pluginManifestLoadStatus
    , pluginLaunchSpecLabel
    , pluginLoadStatusLabel
    , pluginSourceLabel
    , pluginUnavailableStatus
    , buildAllowsIdentityPersistence
    , buildSupportsPersistentStorage
    , buildSupportsDiscovery
    , buildSupportsRuntimeLogging
    , buildSupportsChatTransfer
    , buildSupportsConnectionModeSelection
    , unavailableInBuildStatus
      -- * Strict production MVP feature profile (MVP-03)
    , mvpStrictProfile
    , MVPFeature(..)
    , mvpFeatureName
    , mvpFeatureAllowed
    , mvpDeferredFeatures
    , mvpFeatureGate
    , mvpAllowlistedFeatures
    , mvpExcludedFeatures
    , mvpFeatureExcluded
    , requireMVPFeature
    , mvpProfileDescription
    ) where

import Data.Char (toLower)
import Data.List (isPrefixOf, sortOn)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>), isAbsolute, takeDirectory)

data BuildPluginId
    = PluginIdentityPersistence
    | PluginPersistentStorage
    | PluginDiscovery
    | PluginRuntimeLogging
    | PluginChatTransfer
    | PluginConnectionModeSelection
    | PluginGroupChat
    | PluginLocationSharing
    | PluginImageSharing
    | PluginFileSharing
    deriving stock (Eq, Ord, Show, Enum, Bounded)

data BuildPluginTier = PluginCore | PluginOptional | PluginPremiumReady
    deriving stock (Eq, Ord, Show)

data BuildPluginCategory = PluginSecurity | PluginStorage | PluginNetworking | PluginDiagnostics | PluginUX
    deriving stock (Eq, Ord, Show)

data BuildPluginSource = PluginSourceBuiltIn | PluginSourcePackaged | PluginSourcePremiumPackaged
    deriving stock (Eq, Ord, Show)

data PluginHost
    = PluginHostManifestOnly
    | PluginHostIPCStdIO
    | PluginHostExecutableDirect
    | PluginHostInProcess
    deriving stock (Eq, Show)

data PluginEntrypoint
    = PluginEntrypointManifestOnly
    | PluginEntrypointIPC FilePath
    | PluginEntrypointExecutable FilePath
    | PluginEntrypointModule String
    deriving stock (Eq, Show)

data PluginLaunchSpec
    = PluginLaunchManifestOnly
    | PluginLaunchIPCStdIO FilePath
    | PluginLaunchExecutableDirect FilePath
    | PluginLaunchInProcess String
    | PluginLaunchInvalid PluginHost PluginEntrypoint
    deriving stock (Eq, Show)

data PluginLoadStatus
    = PluginLoadManifestOnly
    | PluginLoadUnsupportedApi String
    | PluginLoadMissingArtifact FilePath
    | PluginLoadReady FilePath
    | PluginLoadModuleTarget String
    | PluginLoadInvalidContract
    deriving stock (Eq, Show)

data PackagedPluginRuntime = PackagedPluginRuntime
    { pprPlugin :: BuildPlugin
    , pprManifest :: PluginManifest
    , pprLaunchSpec :: PluginLaunchSpec
    , pprLoadStatus :: PluginLoadStatus
    } deriving stock (Eq, Show)

data BuildPlugin = BuildPlugin
    { bpId :: BuildPluginId
    , bpStableId :: String
    , bpName :: String
    , bpDescription :: String
    , bpMessage :: !String
    , bpCategory :: BuildPluginCategory
    , bpTier :: BuildPluginTier
    , bpSource :: BuildPluginSource
    , bpManifestPath :: Maybe FilePath
    , bpEnabled :: Bool
    } deriving stock (Eq, Show)

data PluginManifest = PluginManifest
    { pmStableId :: String
    , pmApiVersion :: String
    , pmDisplayName :: String
    , pmSourceTag :: String
    , pmTierTag :: String
    , pmCategoryTag :: String
    , pmStatusTag :: String
    , pmHostTag :: String
    , pmEntrypointTag :: String
    , pmEncryptionTag :: String
    , pmNotes :: String
    } deriving stock (Eq, Show)

buildChasteOnly :: Bool
#ifdef CHASTE_BUILD
buildChasteOnly = True
#else
buildChasteOnly = False
#endif

buildProfileName :: String
buildProfileName
    | buildChasteOnly = "chaste-only"
    | otherwise = "standard"

-- | The release profile of these bytes: @strict@ (cabal flag
-- @mvp-profile@, the production MVP) or @development@.
--
-- Wording (critical review of v0.7.0, R07): /profile/ always means this
-- release profile and /build/ always means the compile flavour
-- ('buildProfileName').  The version line (@profile=... build=...@, kept
-- for the package smoke test), the start-up text and the Settings and
-- About dialogs use the two words the same way; a surface that shows one
-- of them labels it as such.
releaseProfileName :: String
releaseProfileName
    | mvpStrictProfile = "strict"
    | otherwise = "development"

allPluginIds :: [BuildPluginId]
allPluginIds = [minBound .. maxBound]

buildPluginRegistry :: [BuildPlugin]
buildPluginRegistry = filter ((== PluginSourceBuiltIn) . bpSource) allKnownPlugins

extensionPluginRegistry :: [BuildPlugin]
extensionPluginRegistry = filter ((/= PluginSourceBuiltIn) . bpSource) allKnownPlugins

allKnownPlugins :: [BuildPlugin]
allKnownPlugins = map pluginDescriptor allPluginIds

enabledPlugins :: [BuildPlugin]
enabledPlugins = filter bpEnabled buildPluginRegistry

disabledPlugins :: [BuildPlugin]
disabledPlugins = filter (not . bpEnabled) buildPluginRegistry

packagedPlugins :: [BuildPlugin]
packagedPlugins = extensionPluginRegistry

pluginEnabled :: BuildPluginId -> Bool
pluginEnabled = bpEnabled . pluginDescriptor

pluginName :: BuildPluginId -> String
pluginName = bpName . pluginDescriptor

pluginDescription :: BuildPluginId -> String
pluginDescription = bpDescription . pluginDescriptor

pluginManifestPath :: BuildPluginId -> Maybe FilePath
pluginManifestPath = bpManifestPath . pluginDescriptor

pluginDescriptor :: BuildPluginId -> BuildPlugin
pluginDescriptor pid =
    case pid of
        PluginIdentityPersistence ->
            plugin pid Nothing "Identity Persistence"
                "Persist the local long-term identity across restarts."
                "Disabled: ephemeral mode"
                PluginSecurity PluginCore PluginSourceBuiltIn Nothing (not buildChasteOnly)
        PluginPersistentStorage ->
            plugin pid Nothing "Persistent Storage"
                "Store message history and related local state on disk."
                "Disabled: ephemeral mode"
                PluginStorage PluginOptional PluginSourceBuiltIn Nothing
                    (not buildChasteOnly && not mvpStrictProfile)
        PluginDiscovery ->
            plugin pid Nothing "Discovery"
                "Enable mDNS/LAN discovery and related browse UI."
                ""
                PluginNetworking PluginOptional PluginSourceBuiltIn Nothing (not buildChasteOnly)
        PluginRuntimeLogging ->
            plugin pid Nothing "Runtime Logging"
                "Write troubleshooting and operational metadata to local log files."
                "Disabled: ephemeral mode"
                PluginDiagnostics PluginOptional PluginSourceBuiltIn Nothing (not buildChasteOnly)
        PluginChatTransfer ->
            plugin pid Nothing "Chat Export/Import"
                "Encrypt chat histories for import and export via local files."
                ""
                PluginUX PluginPremiumReady PluginSourceBuiltIn Nothing
                    (not buildChasteOnly && not mvpStrictProfile)
        PluginConnectionModeSelection ->
            plugin pid Nothing "Connection Mode Selection"
                "Allow changing the privacy settings (requests, relay-only) at runtime."
                ""
                PluginSecurity PluginOptional PluginSourceBuiltIn Nothing (not buildChasteOnly)
        PluginGroupChat ->
            plugin pid (Just "group-chat") "Group Chat"
                "Future packaged module for sealed-sender group messaging."
                ""
                PluginUX PluginPremiumReady PluginSourcePackaged
                (Just "plugins/group-chat/manifest.uvx") False
        PluginLocationSharing ->
            plugin pid (Just "location-sharing") "Location Sharing"
                "Future packaged module for end-to-end encrypted live and pinned location exchange."
                ""
                PluginNetworking PluginPremiumReady PluginSourcePremiumPackaged
                (Just "plugins/location-sharing/manifest.uvx") False
        PluginImageSharing ->
            plugin pid (Just "image-sharing") "Image Sharing"
                "Future packaged module for end-to-end encrypted image transfer."
                ""
                PluginUX PluginPremiumReady PluginSourcePremiumPackaged
                (Just "plugins/image-sharing/manifest.uvx") False
        PluginFileSharing ->
            plugin pid (Just "file-sharing") "File Sharing"
                "Future packaged module for end-to-end encrypted file transfer."
                ""
                PluginUX PluginPremiumReady PluginSourcePremiumPackaged
                (Just "plugins/file-sharing/manifest.uvx") False
  where
    plugin pluginId stableId name desc msg category tier source manifestPath enabled =
        BuildPlugin
            { bpId = pluginId
            , bpStableId = normalizeTag (maybe (show pluginId) id stableId)
            , bpName = name
            , bpDescription = desc
            , bpMessage = msg
            , bpCategory = category
            , bpTier = tier
            , bpSource = source
            , bpManifestPath = manifestPath
            , bpEnabled = enabled
            }

loadPluginManifestFields :: BuildPluginId -> IO [(String, String)]
loadPluginManifestFields pid =
    case pluginManifestPath pid of
        Nothing -> pure []
        Just path -> loadManifestFile path

loadPackagedPluginManifestFields :: IO [(BuildPluginId, [(String, String)])]
loadPackagedPluginManifestFields =
    map toFields <$> loadPackagedPluginCatalog
  where
    toFields (plugin, manifest) = (bpId plugin, manifestFields manifest)

loadPluginManifest :: BuildPluginId -> IO (Maybe PluginManifest)
loadPluginManifest pid = do
    fields <- loadPluginManifestFields pid
    pure (pluginManifestFromFields fields)

loadPackagedPluginManifests :: IO [(BuildPluginId, PluginManifest)]
loadPackagedPluginManifests =
    map toPair <$> loadPackagedPluginCatalog
  where
    toPair (plugin, manifest) = (bpId plugin, manifest)

loadPackagedPluginCatalog :: IO [(BuildPlugin, PluginManifest)]
loadPackagedPluginCatalog = do
    manifestPaths <- discoverPackagedPluginManifestPaths
    pairs <- mapM loadOne manifestPaths
    pure (sortOn (bpId . fst) (collectLoaded pairs))
  where
    loadOne path = do
        manifest <- loadManifestFile path
        pure (buildCatalogEntry path =<< pluginManifestFromFields manifest)

    collectLoaded [] = []
    collectLoaded (entry:rest) =
        case entry of
            Just pair -> pair : collectLoaded rest
            Nothing -> collectLoaded rest

loadPackagedPluginRuntimeCatalog :: IO [PackagedPluginRuntime]
loadPackagedPluginRuntimeCatalog = do
    catalog <- loadPackagedPluginCatalog
    mapM addLoadStatus catalog
  where
    addLoadStatus (plugin, manifest) =
        case bpManifestPath plugin of
            Nothing ->
                pure PackagedPluginRuntime
                    { pprPlugin = plugin
                    , pprManifest = manifest
                    , pprLaunchSpec = PluginLaunchManifestOnly
                    , pprLoadStatus = PluginLoadManifestOnly
                    }
            Just manifestPath -> do
                let launchSpec = pluginManifestLaunchSpec manifestPath manifest
                loadStatus <- pluginManifestLoadStatus manifestPath manifest
                pure PackagedPluginRuntime
                    { pprPlugin = plugin
                    , pprManifest = manifest
                    , pprLaunchSpec = launchSpec
                    , pprLoadStatus = loadStatus
                    }

discoverPackagedPluginManifestPaths :: IO [FilePath]
discoverPackagedPluginManifestPaths = do
    exists <- doesDirectoryExist "plugins"
    if not exists
        then pure []
        else do
            entries <- listDirectory "plugins"
            collectManifestPaths entries
  where
    collectManifestPaths [] = pure []
    collectManifestPaths (entry:rest) = do
        let path = "plugins" </> entry </> "manifest.uvx"
        present <- doesFileExist path
        remaining <- collectManifestPaths rest
        if present
            then pure (path : remaining)
            else pure remaining

buildCatalogEntry :: FilePath -> PluginManifest -> Maybe (BuildPlugin, PluginManifest)
buildCatalogEntry path manifest = do
    pid <- pluginIdFromStableId (pmStableId manifest)
    pure
        ( BuildPlugin
            { bpId = pid
            , bpStableId = normalizeTag (pmStableId manifest)
            , bpName = pmDisplayName manifest
            , bpDescription = pmNotes manifest
            , bpMessage = ""
            , bpCategory = parseCategoryTag (pmCategoryTag manifest)
            , bpTier = parseTierTag (pmTierTag manifest)
            , bpSource = parseSourceTag (pmSourceTag manifest)
            , bpManifestPath = Just path
            , bpEnabled = False
            }
        , manifest
        )

pluginIdFromStableId :: String -> Maybe BuildPluginId
pluginIdFromStableId stableId =
    findMatching packagedPlugins
  where
    normalizedStableId = normalizeTag stableId

    findMatching [] = Nothing
    findMatching (plugin:rest)
        | pluginStableId (bpId plugin) == normalizedStableId = Just (bpId plugin)
        | otherwise = findMatching rest

pluginStableId :: BuildPluginId -> String
pluginStableId = bpStableId . pluginDescriptor

parseSourceTag :: String -> BuildPluginSource
parseSourceTag tag =
    case normalizeTag tag of
        "premium-packaged" -> PluginSourcePremiumPackaged
        "built-in" -> PluginSourceBuiltIn
        _ -> PluginSourcePackaged

parseTierTag :: String -> BuildPluginTier
parseTierTag tag =
    case normalizeTag tag of
        "core" -> PluginCore
        "optional" -> PluginOptional
        _ -> PluginPremiumReady

parseCategoryTag :: String -> BuildPluginCategory
parseCategoryTag tag =
    case normalizeTag tag of
        "security" -> PluginSecurity
        "storage" -> PluginStorage
        "networking" -> PluginNetworking
        "diagnostics" -> PluginDiagnostics
        _ -> PluginUX

normalizeTag :: String -> String
normalizeTag = map toLower

manifestFields :: PluginManifest -> [(String, String)]
manifestFields manifest =
    [ ("id", pmStableId manifest)
    , ("api", pmApiVersion manifest)
    , ("name", pmDisplayName manifest)
    , ("source", pmSourceTag manifest)
    , ("tier", pmTierTag manifest)
    , ("category", pmCategoryTag manifest)
    , ("status", pmStatusTag manifest)
    , ("host", pmHostTag manifest)
    , ("entrypoint", pmEntrypointTag manifest)
    , ("encryption", pmEncryptionTag manifest)
    , ("notes", pmNotes manifest)
    ]

loadManifestFile :: FilePath -> IO [(String, String)]
loadManifestFile path = do
    exists <- doesFileExist path
    if not exists
        then pure []
        else do
            raw <- readFile path
            pure (parseManifestFields raw)

parseManifestFields :: String -> [(String, String)]
parseManifestFields =
    mapMaybeField . lines
  where
    mapMaybeField [] = []
    mapMaybeField (line:rest) =
        case parseManifestLine line of
            Just field -> field : mapMaybeField rest
            Nothing -> mapMaybeField rest

parseManifestLine :: String -> Maybe (String, String)
parseManifestLine raw
    | null trimmed = Nothing
    | "#" `isPrefixOf` trimmed = Nothing
    | otherwise =
        case break (== '=') trimmed of
            ([], _) -> Nothing
            (_, []) -> Nothing
            (key, '=':value) -> Just (trim key, trim value)
            _ -> Nothing
  where
    trimmed = trim raw
    trim = dropWhile (== ' ') . dropTrailingSpaces
    dropTrailingSpaces = reverse . dropWhile (== ' ') . reverse

pluginManifestFromFields :: [(String, String)] -> Maybe PluginManifest
pluginManifestFromFields fields = do
    stableId <- lookupField "id"
    apiVersion <- lookupField "api"
    displayName <- lookupField "name"
    sourceTag <- lookupField "source"
    tierTag <- lookupField "tier"
    categoryTag <- lookupField "category"
    statusTag <- lookupField "status"
    hostTag <- lookupField "host"
    entrypointTag <- lookupField "entrypoint"
    encryptionTag <- lookupField "encryption"
    notes <- lookupField "notes"
    pure PluginManifest
        { pmStableId = stableId
        , pmApiVersion = apiVersion
        , pmDisplayName = displayName
        , pmSourceTag = sourceTag
        , pmTierTag = tierTag
        , pmCategoryTag = categoryTag
        , pmStatusTag = statusTag
        , pmHostTag = hostTag
        , pmEntrypointTag = entrypointTag
        , pmEncryptionTag = encryptionTag
        , pmNotes = notes
        }
  where
    lookupField key = lookup key fields

pluginManifestHost :: PluginManifest -> PluginHost
pluginManifestHost manifest =
    case normalizeTag (pmHostTag manifest) of
        "ipc-stdio" -> PluginHostIPCStdIO
        "exec-direct" -> PluginHostExecutableDirect
        "in-process" -> PluginHostInProcess
        _ -> PluginHostManifestOnly

pluginManifestApiSupported :: PluginManifest -> Bool
pluginManifestApiSupported manifest =
    normalizeTag (pmApiVersion manifest) == "uvx-plugin-v1"

pluginManifestEntrypoint :: PluginManifest -> PluginEntrypoint
pluginManifestEntrypoint manifest =
    case pmEntrypointTag manifest of
        "manifest-only" -> PluginEntrypointManifestOnly
        raw
            | Just path <- stripPrefixTag "ipc:" raw ->
                PluginEntrypointIPC path
            | Just path <- stripPrefixTag "exec:" raw ->
                PluginEntrypointExecutable path
            | Just modName <- stripPrefixTag "module:" raw ->
                PluginEntrypointModule modName
            | otherwise ->
                PluginEntrypointManifestOnly
  where
    stripPrefixTag prefix raw =
        if prefix `isPrefixOf` raw
            then Just (drop (length prefix) raw)
            else Nothing

pluginManifestLaunchSpec :: FilePath -> PluginManifest -> PluginLaunchSpec
pluginManifestLaunchSpec manifestPath manifest =
    case (pluginManifestHost manifest, pluginManifestEntrypoint manifest) of
        (PluginHostManifestOnly, _) ->
            PluginLaunchManifestOnly
        (PluginHostIPCStdIO, PluginEntrypointIPC artifactPath) ->
            PluginLaunchIPCStdIO (resolveArtifactPath manifestPath artifactPath)
        (PluginHostIPCStdIO, PluginEntrypointExecutable artifactPath) ->
            PluginLaunchIPCStdIO (resolveArtifactPath manifestPath artifactPath)
        (PluginHostExecutableDirect, PluginEntrypointExecutable artifactPath) ->
            PluginLaunchExecutableDirect (resolveArtifactPath manifestPath artifactPath)
        (PluginHostInProcess, PluginEntrypointModule modName) ->
            PluginLaunchInProcess modName
        (host, entrypoint) ->
            PluginLaunchInvalid host entrypoint

pluginManifestLoadStatus :: FilePath -> PluginManifest -> IO PluginLoadStatus
pluginManifestLoadStatus manifestPath manifest =
    if not (pluginManifestApiSupported manifest)
        then pure (PluginLoadUnsupportedApi (pmApiVersion manifest))
        else case pluginManifestLaunchSpec manifestPath manifest of
        PluginLaunchManifestOnly ->
            pure PluginLoadManifestOnly
        PluginLaunchInProcess modName ->
            pure (PluginLoadModuleTarget modName)
        PluginLaunchIPCStdIO resolvedPath ->
            resolveArtifactStatus resolvedPath
        PluginLaunchExecutableDirect resolvedPath ->
            resolveArtifactStatus resolvedPath
        PluginLaunchInvalid _ _ ->
            pure PluginLoadInvalidContract
  where
    resolveArtifactStatus resolvedPath = do
        exists <- doesFileExist resolvedPath
        pure $
            if exists
                then PluginLoadReady resolvedPath
                else PluginLoadMissingArtifact resolvedPath

pluginLaunchSpecLabel :: PluginLaunchSpec -> String
pluginLaunchSpecLabel launchSpec =
    case launchSpec of
        PluginLaunchManifestOnly -> "manifest-only"
        PluginLaunchIPCStdIO _ -> "ipc-stdio"
        PluginLaunchExecutableDirect _ -> "exec-direct"
        PluginLaunchInProcess _ -> "in-process"
        PluginLaunchInvalid _ _ -> "invalid-contract"

pluginLoadStatusLabel :: PluginLoadStatus -> String
pluginLoadStatusLabel loadStatus =
    case loadStatus of
        PluginLoadManifestOnly -> "manifest-only"
        PluginLoadUnsupportedApi _ -> "unsupported-api"
        PluginLoadMissingArtifact _ -> "artifact-missing"
        PluginLoadReady _ -> "load-ready"
        PluginLoadModuleTarget _ -> "module-target"
        PluginLoadInvalidContract -> "invalid-contract"

resolveArtifactPath :: FilePath -> FilePath -> FilePath
resolveArtifactPath manifestPath artifactPath
    | isAbsolute artifactPath = artifactPath
    | otherwise = takeDirectory manifestPath </> artifactPath

pluginSourceLabel :: BuildPluginSource -> String
pluginSourceLabel PluginSourceBuiltIn = "built-in"
pluginSourceLabel PluginSourcePackaged = "packaged"
pluginSourceLabel PluginSourcePremiumPackaged = "premium-packaged"

pluginUnavailableStatus :: BuildPluginId -> String
pluginUnavailableStatus pid = unavailableInBuildStatus (pluginName pid)

buildAllowsIdentityPersistence :: Bool
buildAllowsIdentityPersistence = pluginEnabled PluginIdentityPersistence

buildSupportsPersistentStorage :: Bool
buildSupportsPersistentStorage = pluginEnabled PluginPersistentStorage

buildSupportsDiscovery :: Bool
buildSupportsDiscovery = pluginEnabled PluginDiscovery

buildSupportsRuntimeLogging :: Bool
buildSupportsRuntimeLogging = pluginEnabled PluginRuntimeLogging

buildSupportsChatTransfer :: Bool
buildSupportsChatTransfer = pluginEnabled PluginChatTransfer

buildSupportsConnectionModeSelection :: Bool
buildSupportsConnectionModeSelection = pluginEnabled PluginConnectionModeSelection

unavailableInBuildStatus :: String -> String
unavailableInBuildStatus feature
    | buildChasteOnly = feature ++ " unavailable in chaste build"
    | otherwise = feature ++ " unavailable in this build"

------------------------------------------------------------------------
-- Strict production MVP feature profile (MVP-03)
------------------------------------------------------------------------

-- | Whether this build was compiled with the strict MVP profile
-- (@-DMVP_PROFILE@, cabal flag @mvp-profile@).
--
-- In the MVP profile only the owner-approved capabilities are reachable:
-- encrypted persistent identity and verified contacts, standards-based LAN
-- discovery, peer-operated DHT discovery, live relay fallback and live
-- one-to-one text.  Live groups and the private/project rendezvous service
-- follow in release R3.1 (owner scope reduction S1/S2, 2026-12-15) and are
-- excluded until then ('mvpDeferredFeatures').
--
-- Deliberately excluded and rejected at config/CLI boundaries: chat-peer
-- exchange (removed from every build), the legacy offline mailbox, external bridge plugins,
-- history, chat export/import, attachments/media and every non-required
-- plugin.  Discovery remains opt-in and OFF by default at runtime; this
-- profile only controls reachability, never consent.
mvpStrictProfile :: Bool
#ifdef MVP_PROFILE
mvpStrictProfile = True
#else
mvpStrictProfile = False
#endif

-- | Capabilities that the strict MVP profile may expose.
data MVPFeature
    = MVPIdentityPersistence
    | MVPVerifiedContacts
    | MVPLanDiscovery
    | MVPDHTDiscovery
    | MVPPrivateRendezvous
    | MVPProjectService
    | MVPLiveRelay
    | MVPGroupMessaging
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Stable lower-case feature identifier used in configuration and tests.
mvpFeatureName :: MVPFeature -> String
mvpFeatureName feature = case feature of
    MVPIdentityPersistence -> "identity-persistence"
    MVPVerifiedContacts    -> "verified-contacts"
    MVPLanDiscovery        -> "lan-discovery"
    MVPDHTDiscovery        -> "dht-discovery"
    MVPPrivateRendezvous   -> "private-rendezvous"
    MVPProjectService      -> "project-service"
    MVPLiveRelay           -> "live-relay"
    MVPGroupMessaging      -> "group-messaging"

-- | Approved product capabilities that the first MVP does not ship (owner
-- scope reduction S1/S2, 2026-12-15, doc/recovery/OWNER-DECISIONS.md):
-- live groups (S1) and the private/project rendezvous service (S2).  They
-- return in release R3.1 (TODO M45.1/M45.2); until then the strict profile
-- excludes them like the legacy features below.
mvpDeferredFeatures :: [MVPFeature]
mvpDeferredFeatures = [MVPGroupMessaging, MVPPrivateRendezvous, MVPProjectService]

-- | Whether an MVP feature is in the allowlist of the first MVP.
--
-- Every 'MVPFeature' except the deferred ones ('mvpDeferredFeatures').
-- Outside the strict profile all capabilities stay available so
-- development and research builds can exercise them; reachability is
-- decided by 'requireMVPFeature'.
mvpFeatureAllowed :: MVPFeature -> Bool
mvpFeatureAllowed f = f `notElem` mvpDeferredFeatures

-- | The complete allowlist for the strict profile.
mvpAllowlistedFeatures :: [MVPFeature]
mvpAllowlistedFeatures = filter mvpFeatureAllowed [minBound .. maxBound]

-- | Features that are never reachable in the strict MVP profile, paired
-- with the reason for exclusion.  These remain compiled in non-MVP
-- development builds for test and research purposes but are rejected by
-- 'requireMVPFeature' when the profile is active.
mvpExcludedFeatures :: [(String, String)]
mvpExcludedFeatures =
    [ ("peer-exchange", "chat-peer exchange removed from every build (owner decision 2026-12-17,"
        ++ " NODE-EXCHANGE.md); nodes are exchanged only inside DHT sessions")
    , ("offline-mailbox", "legacy Network.Relay offline mailbox; MVP allows bounded live relay only")
    , ("external-bridge", "external bridge plugins are excluded from the first production profile")
    , ("history", "no message history or session persistence in the MVP profile")
    , ("export", "no portable identity or chat export/import in the MVP profile")
    , ("attachments", "attachments and media are excluded from the MVP profile")
    , ("location-sharing", "non-required plugin excluded from the MVP profile")
    , ("image-sharing", "non-required plugin excluded from the MVP profile")
    , ("file-sharing", "non-required plugin excluded from the MVP profile")
    ] ++
    [ (mvpFeatureName f, "follows the first MVP in release R3.1 (owner scope reduction S1/S2)")
    | f <- mvpDeferredFeatures
    ]

-- | Whether a named feature is excluded from the strict MVP profile.
mvpFeatureExcluded :: String -> Bool
mvpFeatureExcluded name = any ((== name) . fst) mvpExcludedFeatures

-- | Fail-closed feature gate for configuration, CLI and wire boundaries.
--
-- Returns @Right ()@ when the feature is permitted, or @Left reason@ when
-- the feature is excluded from the active profile.  In non-MVP builds the
-- gate permits the excluded features so existing development and research
-- lanes continue to function; the strict profile is what removes them
-- from the production surface.
requireMVPFeature :: String -> Either String ()
requireMVPFeature name
    | mvpStrictProfile, Just reason <- lookup name mvpExcludedFeatures =
        Left ("feature '" ++ name ++ "' is not available in the production MVP profile: " ++ reason)
    | otherwise = Right ()

-- | 'requireMVPFeature' for a typed feature: the single gate the client
-- consults before it offers or runs a capability (for example the group
-- screens and commands, S1).
mvpFeatureGate :: MVPFeature -> Either String ()
mvpFeatureGate = requireMVPFeature . mvpFeatureName

-- | Human-readable summary of the active profile and its boundaries.
mvpProfileDescription :: String
mvpProfileDescription
    | mvpStrictProfile =
        "strict-mvp: identity persistence, verified contacts, LAN/DHT "
        ++ "discovery (opt-in), live relay and one-to-one text allowed; "
        ++ "PEX, offline mailbox, bridges, history, export, attachments, "
        ++ "groups and rendezvous excluded"
    | otherwise =
        "development profile: all features compiled; strict MVP allowlist not enforced"

