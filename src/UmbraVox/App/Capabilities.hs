-- SPDX-License-Identifier: Apache-2.0
-- | The client's surface capabilities: one source of truth for what the
-- active profile offers (critical review of v0.7.0, findings R02, R04 and
-- R07; regression tests REV-02 and REV-03).
--
-- A capability the strict profile does not offer is neither rendered nor
-- dispatched, whatever route reaches it.  The menu items
-- ('UmbraVox.TUI.Types.menuTabEntries'), the Help and About text, the
-- Settings tabs, the keys dialog buttons and the usage text are derived
-- from 'capabilityAllowed'; 'UmbraVox.TUI.RuntimeCommand.runRuntimeCommand'
-- asks 'requireCapability' again before it runs a command, so a shortcut, a
-- mouse click, a prompt callback or a later caller cannot reach it either;
-- and the command line refuses the matching flags and option keys when they
-- are parsed ('UmbraVox.App.Cli', 'UmbraVox.App.Options').
--
-- The table is pure: it reads the compiled profile ('mvpStrictProfile') and
-- the build's plugin flags, never live configuration.  Consent and runtime
-- state are decided elsewhere (the strict configuration gate
-- 'UmbraVox.App.MVPGate', the stored settings 'UmbraVox.App.Switches').
module UmbraVox.App.Capabilities
    ( Capability(..)
    , capabilityName
    , capabilityAllowed
    , capabilityRefusal
    , requireCapability
    , refusedCapabilities
    ) where

import UmbraVox.BuildProfile
    ( BuildPluginId(..), MVPFeature(..), mvpFeatureGate, mvpStrictProfile
    , pluginEnabled )

-- | A capability of the client's surface that a profile may exclude.
data Capability
    = CapIdentityExport
      -- ^ Export or import of the private identity keys (D03-B: the
      --   identity never leaves the encrypted store in the strict profile).
    | CapChatTransfer
      -- ^ Chat export and import (no message history in the first MVP).
    | CapBridge
      -- ^ An external bridge chat (the Signal bridge).
    | CapStorageSettings
      -- ^ Message storage preferences: the persistent database, its path,
      --   retention, auto-save and clearing the history.
    | CapPluginSettings
      -- ^ The plugin preferences (persistence and logging plugins).
    | CapDNSDiscovery
      -- ^ The DNS SRV discovery source.
    | CapGroups
      -- ^ Live groups (release R3.1, owner scope S1).
    | CapRendezvous
      -- ^ The private rendezvous service (release R3.1, owner scope S2).
    | CapEphemeralMode
      -- ^ @--ephemeral@: a development-build run without disk writes; the
      --   strict profile always keeps its identity store.
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The capability's stable lower-case name (logs, tests).
capabilityName :: Capability -> String
capabilityName cap = case cap of
    CapIdentityExport  -> "identity-export"
    CapChatTransfer    -> "chat-transfer"
    CapBridge          -> "bridge"
    CapStorageSettings -> "storage-settings"
    CapPluginSettings  -> "plugin-settings"
    CapDNSDiscovery    -> "dns-discovery"
    CapGroups          -> "groups"
    CapRendezvous      -> "rendezvous"
    CapEphemeralMode   -> "ephemeral-mode"

-- | Whether the active profile offers the capability.
capabilityAllowed :: Capability -> Bool
capabilityAllowed cap = case cap of
    CapIdentityExport  -> not mvpStrictProfile
    CapChatTransfer    -> pluginEnabled PluginChatTransfer
    CapBridge          -> not mvpStrictProfile
    CapStorageSettings -> pluginEnabled PluginPersistentStorage
    CapPluginSettings  -> not mvpStrictProfile
    CapDNSDiscovery    -> not mvpStrictProfile
    CapGroups          -> offered (mvpFeatureGate MVPGroupMessaging)
    CapRendezvous      -> offered (mvpFeatureGate MVPPrivateRendezvous)
    CapEphemeralMode   -> not mvpStrictProfile
  where
    offered (Right ()) = True
    offered (Left _)   = False

-- | What the status line says when a refused capability is reached.
capabilityRefusal :: Capability -> String
capabilityRefusal cap = case cap of
    CapIdentityExport ->
        "Private key export and import are not available in the strict profile:"
        ++ " the identity stays in this device's encrypted store (D03-B)"
    CapChatTransfer ->
        "Chat export and import are not available in this build: messages are live only"
    CapBridge ->
        "Bridge chats are not available in the strict profile (external bridges follow the first MVP)"
    CapStorageSettings ->
        "Message storage settings are not available in this build: messages are live only and not saved"
    CapPluginSettings ->
        "Plugin settings are not available in the strict profile"
    CapDNSDiscovery ->
        "DNS SRV discovery is not available in the strict profile"
    CapGroups ->
        "Groups follow the first MVP in release R3.1 (owner scope S1): not available in the strict profile"
    CapRendezvous ->
        "The private rendezvous service follows the first MVP in release R3.1 (owner scope S2):"
        ++ " not available in the strict profile"
    CapEphemeralMode ->
        "a run without disk writes (--ephemeral) is a development-build option;"
        ++ " the strict profile keeps the identity in its encrypted store"

-- | Fail closed: 'Right' when the profile offers the capability, 'Left'
-- with the reason ('capabilityRefusal') when it does not.
requireCapability :: Capability -> Either String ()
requireCapability cap
    | capabilityAllowed cap = Right ()
    | otherwise = Left (capabilityRefusal cap)

-- | Every capability the active profile refuses (tests and the profile
-- description).
refusedCapabilities :: [Capability]
refusedCapabilities = filter (not . capabilityAllowed) [minBound .. maxBound]
