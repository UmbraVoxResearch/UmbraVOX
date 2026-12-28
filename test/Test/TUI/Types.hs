-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.TUI.Types and related layout logic.
module Test.TUI.Types (runTests) where

import System.Directory (doesFileExist)
import Test.Util (assertEq)
import UmbraVox.BuildProfile
    ( BuildPluginId(..), PluginEntrypoint(..), PluginHost(..), PluginLaunchSpec(..)
    , PluginLoadStatus(..), PluginManifest(..)
    , buildPluginRegistry, bpManifestPath, bpName, bpSource, bpStableId, disabledPlugins
    , enabledPlugins, extensionPluginRegistry, packagedPlugins
    , loadPackagedPluginCatalog
    , loadPackagedPluginManifestFields, loadPackagedPluginManifests
    , loadPluginManifest, loadPluginManifestFields
    , pluginLaunchSpecLabel, pluginLoadStatusLabel, pluginManifestApiSupported
    , pluginManifestEntrypoint, pluginManifestHost
    , pluginManifestLaunchSpec, pluginManifestLoadStatus
    , pluginEnabled, pluginManifestPath, pluginName, pluginSourceLabel
    , pmApiVersion, pmEncryptionTag, pmHostTag, pmStableId, pmStatusTag
    )
import UmbraVox.Network.ProviderCatalog
    ( ProviderLoadStatus(..), TransportProviderId(..), ctpLoadStatus, ctpProvider
    , loadTransportProviderCatalog, loadTransportProviderManifest
    , loadTransportProviderManifestFields, loadTransportProviderManifests
    , loadTransportProviderRuntimeCatalog, providerEndpointSchema
    , providerLoadStatusLabel, renderProviderEndpoint, parseProviderEndpoint
    , providerManifestApiSupported, providerManifestInherits, tpId, tpStableId
    )
import UmbraVox.TUI.Types (ContactStatus(..), statusTag, Layout(..), MenuTab(..),
                           menuTabLabel, menuTabItems, menuRowLabels, menuBoxWidth, menuTabUnderlineIndex)
import UmbraVox.TUI.Layout (dropdownCol)
import UmbraVox.TUI.Render (calcLayout, sizeValid)

runTests :: IO Bool
runTests = do
    putStrLn "TUI.Types"
    p1 <- testStatusTagOnline
    p2 <- testStatusTagOffline
    p3 <- testStatusTagLocal
    p4 <- testStatusTagGroup
    p5 <- testStatusTagLAN
    p6b <- testStatusTagBridge
    p7 <- testCalcLayoutDimensions
    p8 <- testCalcLayoutMinSize
    p9 <- testSizeValid
    p10 <- testCalcLayoutIdentityPanelResponsive
    p11 <- testMenuTabEnum
    p12 <- testMenuTabItems
    p13 <- testMenuTabLabel
    p14 <- testMenuQuitUnderline
    p15 <- testDropdownAnchorTracksRightJustifiedTabs
    p16 <- testBuildPluginRegistry
    p17 <- testTransportProviderRegistry
    pure (p1 && p2 && p3 && p4 && p5 && p6b && p7 && p8 && p9 && p10 && p11 && p12
        && p13 && p14 && p15 && p16 && p17)

testStatusTagOnline :: IO Bool
testStatusTagOnline = assertEq "statusTag Online"  " \x25CF"   (statusTag Online)

testStatusTagOffline :: IO Bool
testStatusTagOffline = assertEq "statusTag Offline" " \x25CB"   (statusTag Offline)

testStatusTagLocal :: IO Bool
testStatusTagLocal = assertEq "statusTag Local"  " \x1F512" (statusTag Local)

testStatusTagGroup :: IO Bool
testStatusTagGroup = assertEq "statusTag Group"  " \x1F465"   (statusTag Group)

testStatusTagLAN :: IO Bool
testStatusTagLAN = assertEq "statusTag LAN"    " \x1F5A7"   (statusTag LAN)

testStatusTagBridge :: IO Bool
testStatusTagBridge = assertEq "statusTag Bridge" " \x21C4"  (statusTag Bridge)

-- | calcLayout at 80x24 should produce valid positive dimensions.
testCalcLayoutDimensions :: IO Bool
testCalcLayoutDimensions = do
    let lay = calcLayout 24 80
    a <- assertEq "layout lCols > 0"   True (lCols lay > 0)
    b <- assertEq "layout lRows > 0"   True (lRows lay > 0)
    c <- assertEq "layout lLeftW > 0"  True (lLeftW lay > 0)
    d <- assertEq "layout lRightW > 0" True (lRightW lay > 0)
    e <- assertEq "layout lChatH > 0"  True (lChatH lay > 0)
    -- lLeftW + lRightW should equal lCols
    f <- assertEq "layout width sum" (lCols lay) (lLeftW lay + lRightW lay)
    pure (a && b && c && d && e && f)

-- | calcLayout at larger terminal should produce larger usable area.
testCalcLayoutMinSize :: IO Bool
testCalcLayoutMinSize = do
    let small = calcLayout 24 80
        large = calcLayout 50 160
    a <- assertEq "larger terminal wider"  True (lCols large > lCols small)
    b <- assertEq "larger terminal taller" True (lRows large > lRows small)
    pure (a && b)

-- | sizeValid accepts normal sizes and rejects extremes.
testSizeValid :: IO Bool
testSizeValid = do
    a <- assertEq "sizeValid 24 80"  True  (sizeValid 24 80)
    b <- assertEq "sizeValid 10 40"  False (sizeValid 10 40)
    c <- assertEq "sizeValid 50 200" True  (sizeValid 50 200)
    pure (a && b && c)

testCalcLayoutIdentityPanelResponsive :: IO Bool
testCalcLayoutIdentityPanelResponsive = do
    let layouts = map (uncurry calcLayout) [(24, 80), (32, 120), (50, 200)]
        ok = all (\lay -> lIdentityH lay >= 0
                       && lIdentityH lay <= max 0 (lChatH lay - 1)
                       && lLeftW lay > 0
                       && lRightW lay > 0) layouts
    assertEq "identity panel stays within chat bounds across sizes" True ok

-- | MenuTab enum covers all 6 tabs.
testMenuTabEnum :: IO Bool
testMenuTabEnum = do
    let tabs = [minBound .. maxBound] :: [MenuTab]
    assertEq "MenuTab has 5 variants" 5 (length tabs)

-- | Each MenuTab has at least one item.
testMenuTabItems :: IO Bool
testMenuTabItems = do
    let tabs = [MenuHelp, MenuPrefs, MenuIdentity, MenuContacts, MenuQuit]
        allNonEmpty = all (\t -> not (null (menuTabItems t))) tabs
    assertEq "all MenuTab items non-empty" True allNonEmpty

-- | Each MenuTab has a non-empty label.
testMenuTabLabel :: IO Bool
testMenuTabLabel = do
    let tabs = [MenuHelp, MenuPrefs, MenuIdentity, MenuContacts, MenuQuit]
        allNonEmpty = all (\t -> not (null (menuTabLabel t))) tabs
    a <- assertEq "all MenuTab labels non-empty" True allNonEmpty
    -- Verify specific labels contain expected F-key references
    b <- assertEq "MenuHelp label contains F1" True ("F1" `isIn` menuTabLabel MenuHelp)
    c <- assertEq "MenuPrefs label contains F2" True ("F2" `isIn` menuTabLabel MenuPrefs)
    d <- assertEq "MenuIdentity label contains F3" True ("F3" `isIn` menuTabLabel MenuIdentity)
    e <- assertEq "MenuQuit label promises no key" "Quit" (unwords (words (menuTabLabel MenuQuit)))
    f <- assertEq "MenuContacts label contains F4" True ("F4" `isIn` menuTabLabel MenuContacts)
    g <- assertEq "Contacts rows carry the number of waiting requests"
        ["Invite Someone", "I Have an Invitation or Code", "Invitations", "Connection", "Compare Safety Number"
        , "Add Contact", "Find Nearby", "Contact Requests (3)", "Manage Contacts", "Blocked Contacts"
        , "Remove Contact", "Reconnect Contacts", "Reconnect all"]
        (menuRowLabels 3 MenuContacts)
    h <- assertEq "the dropdown width does not depend on the count" True
        (all (\n -> maximum (map length (menuRowLabels n MenuContacts)) + 4 <= menuBoxWidth MenuContacts) [0, 16])
    i <- assertEq "every dropdown opens whole at 80 columns" True
        (all (\t -> dropdownCol 80 t + menuBoxWidth t <= 80) [minBound .. maxBound])
    pure (a && b && c && d && e && f && g && h && i)
  where
    isIn needle haystack = any (\i -> take (length needle) (drop i haystack) == needle)
                               [0..length haystack - length needle]

testMenuQuitUnderline :: IO Bool
testMenuQuitUnderline =
    assertEq "MenuQuit underlines no key" Nothing (menuTabUnderlineIndex MenuQuit)

testDropdownAnchorTracksRightJustifiedTabs :: IO Bool
testDropdownAnchorTracksRightJustifiedTabs = do
    let help80 = dropdownCol 80 MenuHelp
        help120 = dropdownCol 120 MenuHelp
        _prefs120a = dropdownCol 120 MenuPrefs
        prefs120 = dropdownCol 120 MenuPrefs
        identity120 = dropdownCol 120 MenuIdentity
        contacts120 = dropdownCol 120 MenuContacts
        quit120 = dropdownCol 120 MenuQuit
    a <- assertEq "dropdown anchor shifts right on wider terminals" True (help120 > help80)
    b <- assertEq "dropdown anchors remain ordered by tab" True
        (help120 < prefs120
            && prefs120 < identity120 && identity120 < contacts120 && contacts120 < quit120)
    pure (a && b)

testBuildPluginRegistry :: IO Bool
testBuildPluginRegistry = do
    let names = map bpName buildPluginRegistry
        prefsItems = menuTabItems MenuPrefs
    -- Six since the peer-exchange plugin was removed (2026-12-18, NODE-EXCHANGE.md).
    a <- assertEq "build plugin registry size" 6 (length buildPluginRegistry)
    b <- assertEq "persistent storage plugin label" "Persistent Storage" (pluginName PluginPersistentStorage)
    c <- assertEq "persistent storage plugin enabled in standard test build" True
        (pluginEnabled PluginPersistentStorage)
    d <- assertEq "chat transfer plugin present" True ("Chat Export/Import" `elem` names)
    e <- assertEq "all plugins enabled in standard build" 6 (length enabledPlugins)
    f <- assertEq "no disabled plugins in standard build" 0 (length disabledPlugins)
    g <- assertEq "prefs menu omits discovery toggle" False ("mDNS Toggle" `elem` prefsItems)
    h <- assertEq "prefs menu shows export from registry" True ("Export Chat" `elem` prefsItems)
    i <- assertEq "prefs menu shows import from registry" True ("Import Chat" `elem` prefsItems)
    j <- assertEq "extension registry size" 4 (length extensionPluginRegistry)
    k <- assertEq "packaged plugin slice size" 4 (length packagedPlugins)
    l <- case extensionPluginRegistry of
        (ext : _) -> assertEq "first extension source label" "packaged" (pluginSourceLabel (bpSource ext))
        [] -> error "test: expected at least one extension plugin"
    m <- assertEq "group chat manifest path" (Just "plugins/group-chat/manifest.uvx")
        (pluginManifestPath PluginGroupChat)
    n <- assertEq "all packaged plugins have manifest paths" True (all hasManifest packagedPlugins)
    o <- allManifestFilesExist
    p <- testManifestLoader
    q <- testPackagedManifestLoader
    r <- testTypedManifestLoader
    s <- testTypedManifestBatchLoader
    t <- testPackagedCatalogDiscovery
    u <- testPackagedCatalogOrder
    v <- testInvalidLaunchContract
    w <- testUnsupportedApiContract
    pure (a && b && c && d && e && f && g && h && i && j && k && l && m && n && o && p
        && q && r && s && t && u && v && w)
  where
    hasManifest plugin = case bpManifestPath plugin of
        Just _ -> True
        Nothing -> False
    allManifestFilesExist = do
        exists <- mapM doesFileExist [ path | Just path <- map bpManifestPath packagedPlugins ]
        assertEq "all packaged plugin manifest files exist" True (and exists)
    testManifestLoader = do
        fields <- loadPluginManifestFields PluginGroupChat
        a1 <- assertEq "group chat manifest id" (Just "group-chat") (lookup "id" fields)
        a2 <- assertEq "group chat manifest api" (Just "uvx-plugin-v1") (lookup "api" fields)
        a3 <- assertEq "group chat manifest host" (Just "ipc-stdio") (lookup "host" fields)
        a4 <- assertEq "group chat manifest encryption" (Just "sealed-sender") (lookup "encryption" fields)
        pure (a1 && a2 && a3 && a4)
    testPackagedManifestLoader = do
        manifests <- loadPackagedPluginManifestFields
        b1 <- assertEq "packaged manifest loader count" 4 (length manifests)
        b2 <- assertEq "location manifest status" (Just "planned")
            (lookup "status" =<< lookup PluginLocationSharing manifests)
        pure (b1 && b2)
    testTypedManifestLoader = do
        manifest <- loadPluginManifest PluginGroupChat
        c1 <- assertEq "typed group manifest present" True (maybe False (const True) manifest)
        c2 <- assertEq "typed group manifest api" (Just "uvx-plugin-v1") (pmApiVersion <$> manifest)
        c3 <- assertEq "typed group manifest status" (Just "planned") (pmStatusTag <$> manifest)
        c4 <- assertEq "typed group manifest host tag" (Just "ipc-stdio") (pmHostTag <$> manifest)
        c5 <- assertEq "typed group manifest host" (Just PluginHostIPCStdIO) (pluginManifestHost <$> manifest)
        c6 <- assertEq "typed group manifest encryption" (Just "sealed-sender") (pmEncryptionTag <$> manifest)
        c7 <- assertEq "typed group manifest entrypoint" (Just (PluginEntrypointExecutable ("generated/group-chat-plugi"
                <> "n")))
            (pluginManifestEntrypoint <$> manifest)
        c8 <- assertEq "typed group manifest launch spec"
            (Just (PluginLaunchIPCStdIO "plugins/group-chat/generated/group-chat-plugin"))
            (pluginManifestLaunchSpec "plugins/group-chat/manifest.uvx" <$> manifest)
        c9 <- case manifest of
            Nothing -> assertEq "typed group manifest load status" True False
            Just m -> do
                loadStatus <- pluginManifestLoadStatus "plugins/group-chat/manifest.uvx" m
                assertEq "typed group manifest load status"
                    (PluginLoadMissingArtifact "plugins/group-chat/generated/group-chat-plugin")
                    loadStatus
        c10 <- assertEq "typed group manifest launch label"
            (Just "ipc-stdio")
            ((pluginLaunchSpecLabel . pluginManifestLaunchSpec "plugins/group-chat/manifest.uvx") <$> manifest)
        c11 <- case manifest of
            Nothing -> assertEq "typed group manifest load label" True False
            Just m -> do
                loadStatus <- pluginManifestLoadStatus "plugins/group-chat/manifest.uvx" m
                assertEq "typed group manifest load label" "artifact-missing" (pluginLoadStatusLabel loadStatus)
        pure (c1 && c2 && c3 && c4 && c5 && c6 && c7 && c8 && c9 && c10 && c11)
    testTypedManifestBatchLoader = do
        manifests <- loadPackagedPluginManifests
        d1 <- assertEq "typed packaged manifest batch count" 4 (length manifests)
        d2 <- assertEq "typed file sharing id" (Just "file-sharing")
            (pmStableId <$> lookup PluginFileSharing manifests)
        pure (d1 && d2)
    testPackagedCatalogDiscovery = do
        catalog <- loadPackagedPluginCatalog
        e1 <- assertEq "discovered packaged catalog count" 4 (length catalog)
        e2 <- assertEq "first discovered catalog has manifest path" True
            (all (maybe False (const True) . bpManifestPath . fst) catalog)
        e3 <- assertEq "discovered group chat present" True
            (any (\(plugin, manifest) -> bpName plugin == "Group Chat" && pmStableId manifest == "group-chat") catalog)
        e4 <- assertEq "discovered catalog stable ids match descriptor ids" True
            (all (\(plugin, manifest) -> bpStableId plugin == pmStableId manifest) catalog)
        pure (e1 && e2 && e3 && e4)
    testPackagedCatalogOrder = do
        catalog <- loadPackagedPluginCatalog
        let stableIds = map (pmStableId . snd) catalog
        assertEq "discovered packaged catalog order"
            ["group-chat", "location-sharing", "image-sharing", "file-sharing"]
            stableIds
    testInvalidLaunchContract = do
        let invalidManifest = PluginManifest
                { pmStableId = "group-chat"
                , pmApiVersion = "uvx-plugin-v1"
                , pmDisplayName = "Group Chat"
                , pmSourceTag = "packaged"
                , pmTierTag = "premium-ready"
                , pmCategoryTag = "ux"
                , pmStatusTag = "planned"
                , pmHostTag = "ipc-stdio"
                , pmEntrypointTag = "module:UmbraVox.Plugin.GroupChat"
                , pmEncryptionTag = "sealed-sender"
                , pmNotes = "invalid test fixture"
                }
        e1 <- assertEq "invalid launch spec detected"
            (PluginLaunchInvalid PluginHostIPCStdIO (PluginEntrypointModule "UmbraVox.Plugin.GroupChat"))
            (pluginManifestLaunchSpec "plugins/group-chat/manifest.uvx" invalidManifest)
        loadStatus <- pluginManifestLoadStatus "plugins/group-chat/manifest.uvx" invalidManifest
        e2 <- assertEq "invalid launch status detected" PluginLoadInvalidContract loadStatus
        pure (e1 && e2)
    testUnsupportedApiContract = do
        let invalidManifest = PluginManifest
                { pmStableId = "group-chat"
                , pmApiVersion = "uvx-plugin-v2"
                , pmDisplayName = "Group Chat"
                , pmSourceTag = "packaged"
                , pmTierTag = "premium-ready"
                , pmCategoryTag = "ux"
                , pmStatusTag = "planned"
                , pmHostTag = "ipc-stdio"
                , pmEntrypointTag = "exec:generated/group-chat-plugin"
                , pmEncryptionTag = "sealed-sender"
                , pmNotes = "invalid api test fixture"
                }
        e1 <- assertEq "unsupported api support check" False (pluginManifestApiSupported invalidManifest)
        loadStatus <- pluginManifestLoadStatus "plugins/group-chat/manifest.uvx" invalidManifest
        e2 <- assertEq "unsupported api status detected" (PluginLoadUnsupportedApi "uvx-plugin-v2") loadStatus
        e3 <- assertEq "unsupported api label detected" "unsupported-api" (pluginLoadStatusLabel loadStatus)
        pure (e1 && e2 && e3)

testTransportProviderRegistry :: IO Bool
testTransportProviderRegistry = do
    tcpFields <- loadTransportProviderManifestFields ProviderTCP
    signalManifest <- loadTransportProviderManifest ProviderSignal
    providers <- loadTransportProviderManifests
    catalog <- loadTransportProviderCatalog
    runtimeCatalog <- loadTransportProviderRuntimeCatalog
    -- 14 = 13 consolidated providers (18c5a563) + the UmbraClaw bridge (M25.1).
    -- The three catalogs must also agree with each other.
    a <- assertEq "transport provider count" 14 (length runtimeCatalog)
    b <- assertEq "tcp provider manifest api" (Just "uvx-provider-v1") (lookup "api" tcpFields)
    c <- assertEq "tcp provider manifest host" (Just "in-process") (lookup "host" tcpFields)
    d <- assertEq "signal provider typed manifest present" True (maybe False (const True) signalManifest)
    e <- assertEq "signal provider inherits signal-server" (Just ["signal-server"])
        (providerManifestInherits <$> signalManifest)
    f <- assertEq "signal provider api supported" (Just True)
        (providerManifestApiSupported <$> signalManifest)
    g <- assertEq "provider typed manifest batch count" 14 (length providers)
    h <- assertEq "provider catalog count" 14 (length catalog)
    h2 <- assertEq "typed manifest count matches catalog" (length catalog) (length providers)
    h3 <- assertEq "runtime catalog size matches catalog" (length catalog) (length runtimeCatalog)
    i <- case catalog of
        (firstEntry : _) -> assertEq "transport catalog first stable id" "tcp" (tpStableId (fst firstEntry))
        [] -> error "test: expected a non-empty transport provider catalog"
    j <- case runtimeCatalog of
        (firstEntry : _) -> assertEq "tcp provider load label" "module-target"
            (providerLoadStatusLabel (ctpLoadStatus firstEntry))
        [] -> error "test: expected a non-empty runtime provider catalog"
    k <- assertEq "runtime catalog contains signal artifact gap" True
        (any isSignalArtifactMissing runtimeCatalog)
    l <- assertEq "tcp endpoint schema" "host:port or [ipv6]:port"
        (providerEndpointSchema ProviderTCP)
    m <- assertEq "tcp endpoint render" "127.0.0.1:7853"
        (renderProviderEndpoint ProviderTCP "127.0.0.1" 7853)
    m2 <- assertEq "tcp endpoint render ipv6" "[::1]:7853"
        (renderProviderEndpoint ProviderTCP "::1" 7853)
    n <- assertEq "signal endpoint render" "chat.example:443 via signal"
        (renderProviderEndpoint ProviderSignal "chat.example" 443)
    o <- assertEq "tcp endpoint parse" (Just "127.0.0.1:7853")
        (parseProviderEndpoint ProviderTCP "127.0.0.1:7853")
    o2 <- assertEq "tcp endpoint parse ipv6" (Just "[::1]:7853")
        (parseProviderEndpoint ProviderTCP "[::1]:7853")
    p <- assertEq "wireguard endpoint parse" (Just "peer@wg.example:51820")
        (parseProviderEndpoint ProviderWireGuard "peer@wg.example:51820")
    p2 <- assertEq "wireguard endpoint parse ipv6" (Just "peer@[::1]:51820")
        (parseProviderEndpoint ProviderWireGuard "peer@[::1]:51820")
    q <- assertEq "signal endpoint parse" (Just "+15551234567")
        (parseProviderEndpoint ProviderSignal "+15551234567")
    r <- assertEq "signal server endpoint parse" (Just "server.example:443/account")
        (parseProviderEndpoint ProviderSignalServer "server.example:443/account")
    r2 <- assertEq "signal server endpoint parse ipv6" (Just "[::1]:443/account")
        (parseProviderEndpoint ProviderSignalServer "[::1]:443/account")
    s <- assertEq "invalid tcp endpoint parse" Nothing
        (parseProviderEndpoint ProviderTCP "127.0.0.1")
    pure (a && b && c && d && e && f && g && h && h2 && h3 && i && j && k && l && m && m2 && n && o
        && o2 && p && p2 && q && r && r2 && s)
  where
    isSignalArtifactMissing entry =
        tpId (ctpProvider entry) == ProviderSignal
            && ctpLoadStatus entry == ProviderLoadMissingArtifact "plugins/signal/generated/signal-provider"
