-- SPDX-License-Identifier: Apache-2.0
-- | Fail-closed strict MVP configuration gate (MVP-03).
--
-- The strict MVP profile is a reachability boundary.  This module enforces
-- it at runtime configuration boundaries (config file, environment, CLI
-- flags) before any listener, discovery source or storage backend starts.
-- It is deliberately separate from 'UmbraVox.BuildProfile' so the gate can
-- inspect live 'AppConfig' state.
--
-- In a non-MVP development build the gate permits every feature so the
-- research and test lanes keep working; the production profile is what
-- removes them from the reachable surface.
module UmbraVox.App.MVPGate
    ( mvpConfigViolations
    , validateMVPConfig
    ) where

import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set

import UmbraVox.App.Config (AppConfig(..), ConnectionMode(..))
import UmbraVox.BuildProfile
    ( BuildPluginId(..), mvpStrictProfile, pluginEnabled )
import UmbraVox.Network.Discovery (DiscoverySource(..))

-- | List every way the live configuration violates the strict MVP profile.
--
-- Empty list means the configuration is permitted.  The checks are
-- intentionally redundant: compile-time plugin state and runtime flags
-- must agree, and a mismatch is itself a violation.
mvpConfigViolations :: AppConfig -> IO [String]
mvpConfigViolations cfg
    | not mvpStrictProfile = pure []
    | otherwise = do
        pex <- readIORef (cfgPEXEnabled cfg)
        db <- readIORef (cfgDBEnabled cfg)
        autoSave <- readIORef (cfgAutoSaveMessages cfg)
        persistence <- readIORef (cfgPersistencePreference cfg)
        mode <- readIORef (cfgConnectionMode cfg)
        sources <- readIORef (cfgDiscoverySources cfg)
        rendezvous <- readIORef (cfgRendezvousTarget cfg)
        groups <- readIORef (cfgGroups cfg)
        pure $ concat
            [ flag pex "peer exchange is enabled (excluded feature)"
            , flag db "message history database is enabled (excluded feature)"
            , flag autoSave "message auto-save is enabled (excluded feature)"
            , flag (persistence == Just True)
                "persistent storage preference is enabled (excluded feature)"
            , flag (mode == Swing || mode == Promiscuous)
                "connection mode accepts unverified peers; strict MVP requires Chaste or Selective"
            , flag (pluginEnabled PluginPeerExchange)
                "peer-exchange plugin is compiled in (excluded feature)"
            , flag (pluginEnabled PluginPersistentStorage)
                "persistent message storage plugin is compiled in (excluded feature)"
            , flag (pluginEnabled PluginChatTransfer)
                "chat export/import plugin is compiled in (excluded feature)"
            , flag (Set.member DiscPEX sources)
                "peer-exchange discovery source is active (excluded feature)"
            , flag (Set.member DiscDNS sources)
                "DNS discovery source is active (excluded feature)"
              -- Owner scope reduction S1/S2 (2026-12-15): the private/project
              -- rendezvous service and live groups follow the first MVP.
            , flag (isJust rendezvous)
                "private rendezvous is configured (UMBRAVOX_RENDEZVOUS); it follows the MVP in release R3.1"
            , flag (not (Map.null groups))
                "group state is present; live groups follow the MVP in release R3.1"
            ]
  where
    flag True msg = [msg]
    flag False _ = []

-- | Validate the live configuration.
--
-- Returns @Right ()@ when the configuration is permitted, or @Left
-- violations@ when it must not start.  Callers must fail closed on @Left@.
validateMVPConfig :: AppConfig -> IO (Either [String] ())
validateMVPConfig cfg = do
    violations <- mvpConfigViolations cfg
    pure (if null violations then Right () else Left violations)
