-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.Plugin.Registry
    ( defaultPersistencePlugins
    , resolveEnable
    , resolveDisable
    , pluginEnabled
    , enablePlugin
    , disablePlugin
    , validatePluginDir
    , validateManifestPath
    ) where

import Data.Bits ((.&.))
import Data.List (intercalate, isInfixOf)
import qualified Data.Map.Strict as Map
import System.Posix.Files (getFileStatus, fileOwner, fileMode)
import System.Posix.User (getEffectiveUserID)

import UmbraVox.Plugin.Types
    ( PluginDef(..)
    , PluginType(..)
    , PluginRegistry
    , registerPlugin
    , lookupPlugin
    , emptyRegistry
    )

-- | The default persistence plugin registry (all disabled).
defaultPersistencePlugins :: PluginRegistry
defaultPersistencePlugins =
    foldr registerPlugin emptyRegistry
        [ sqliteStorage
        , fileIO
        , atomicWrite
        , keyPersistence
        , messageStorage
        , ratchetPersistence
        , runtimeLogging
        , fullPersistence
        ]

sqliteStorage :: PluginDef
sqliteStorage = PluginDef
    { pdId           = "sqlite-storage"
    , pdType         = FunctionPlugin
    , pdDependencies = []
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

fileIO :: PluginDef
fileIO = PluginDef
    { pdId           = "file-io"
    , pdType         = FunctionPlugin
    , pdDependencies = []
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

atomicWrite :: PluginDef
atomicWrite = PluginDef
    { pdId           = "atomic-write"
    , pdType         = FunctionPlugin
    , pdDependencies = ["file-io"]
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

-- | key-persistence requires both file-io, atomic-write, and ratchet-persistence (M17.1.4).
keyPersistence :: PluginDef
keyPersistence = PluginDef
    { pdId           = "key-persistence"
    , pdType         = TransactionPlugin
    , pdDependencies = ["file-io", "atomic-write", "ratchet-persistence"]
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

messageStorage :: PluginDef
messageStorage = PluginDef
    { pdId           = "message-storage"
    , pdType         = TransactionPlugin
    , pdDependencies = ["sqlite-storage"]
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

ratchetPersistence :: PluginDef
ratchetPersistence = PluginDef
    { pdId           = "ratchet-persistence"
    , pdType         = TransactionPlugin
    , pdDependencies = ["atomic-write"]
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

runtimeLogging :: PluginDef
runtimeLogging = PluginDef
    { pdId           = "runtime-logging"
    , pdType         = TransactionPlugin
    , pdDependencies = ["file-io"]
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

fullPersistence :: PluginDef
fullPersistence = PluginDef
    { pdId           = "full-persistence"
    , pdType         = MetaPlugin
    , pdDependencies =
        [ "sqlite-storage"
        , "file-io"
        , "atomic-write"
        , "key-persistence"
        , "message-storage"
        , "ratchet-persistence"
        , "runtime-logging"
        ]
    , pdMessage      = "Disabled: ephemeral mode"
    , pdEnabled      = False
    }

-- | Check whether a plugin is enabled in a registry.
pluginEnabled :: String -> PluginRegistry -> Bool
pluginEnabled pid reg =
    maybe False pdEnabled (lookupPlugin pid reg)

-- | Enable a plugin by id (does not resolve dependencies).
enablePlugin :: String -> PluginRegistry -> PluginRegistry
enablePlugin pid reg =
    case lookupPlugin pid reg of
        Nothing -> reg
        Just pd -> Map.insert pid (pd { pdEnabled = True }) reg

-- | Disable a plugin by id (does not cascade).
disablePlugin :: String -> PluginRegistry -> PluginRegistry
disablePlugin pid reg =
    case lookupPlugin pid reg of
        Nothing -> reg
        Just pd -> Map.insert pid (pd { pdEnabled = False }) reg

-- | Resolve dependencies for enabling a plugin.
-- Returns Right [ids to enable] (the target first, then each transitive
-- dependency once, in first-visit order) or Left error message.
--
-- Finding (M40.71b, 2026-12-15): the resolver concatenated the dependency
-- lists of every branch, so a shared dependency appeared once per path
-- (key-persistence gave file-io three times), and it kept no visited set,
-- so a dependency cycle in a registry would never terminate.  Each id is now
-- listed once, and a cycle is a Left naming the path.
resolveEnable :: String -> PluginRegistry -> Either String [String]
resolveEnable pid0 reg = reverse <$> visit [] [] pid0
  where
    -- visit path acc pid: acc holds the ids already listed (reversed).
    visit path acc pid
        | pid `elem` path =
            Left ("dependency cycle: " ++ intercalate " -> " (reverse (pid : path)))
        | pid `elem` acc = Right acc
        | otherwise = case lookupPlugin pid reg of
            Nothing
                | null path -> Left ("Unknown plugin: " ++ pid)
                | otherwise -> Left ("dependency " ++ pid ++ ": Unknown plugin: " ++ pid)
            Just pd -> foldDeps (pid : path) (pid : acc) (pdDependencies pd)
    foldDeps _ acc [] = Right acc
    foldDeps path acc (dep : rest) = case visit path acc dep of
        Left err   -> Left err
        Right acc' -> foldDeps path acc' rest

-- | Resolve dependents for disabling a plugin.
-- Returns Right [ids that depend on the target] or Left error message.
resolveDisable :: String -> PluginRegistry -> Either String [String]
resolveDisable pid reg =
    case lookupPlugin pid reg of
        Nothing -> Left ("Unknown plugin: " ++ pid)
        Just _  ->
            let dependents = Map.keys (Map.filter (elem pid . pdDependencies) reg)
            in Right dependents

-- | Validate a plugin directory for safe loading.
--
-- Checks:
--   1. Directory is owned by the current (effective) user.
--   2. Directory is not world-writable (mode & 0o002 == 0).
--
-- Returns @Right ()@ on success or @Left reason@ on failure.
validatePluginDir :: FilePath -> IO (Either String ())
validatePluginDir dir = do
    stat <- getFileStatus dir
    uid  <- getEffectiveUserID
    let owner = fileOwner stat
        mode  = fileMode stat
        worldWritable = mode .&. 0o002 /= 0
    if owner /= uid
        then pure $ Left ("plugin directory not owned by current user: " ++ dir)
        else if worldWritable
            then pure $ Left ("plugin directory is world-writable: " ++ dir)
            else pure $ Right ()

-- | Validate that a plugin manifest path does not contain path traversal
-- sequences.  Returns @Left reason@ if the path contains @\"..\"@.
validateManifestPath :: FilePath -> Either String ()
validateManifestPath path
    | ".." `isInfixOf` path = Left ("manifest path contains '..': " ++ path)
    | otherwise             = Right ()
