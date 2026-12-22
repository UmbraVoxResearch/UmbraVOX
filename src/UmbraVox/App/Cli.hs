-- SPDX-License-Identifier: Apache-2.0
-- | The command line of @umbravox@ (the terminal client) besides its
-- launch options: the UI flags, the usage text and the version line.
--
-- In the library so the strict-profile negatives can be tested (review of
-- v0.7.0, R02/R04/R07: an excluded capability is refused on the CLI route
-- too).  A flag the active profile refuses ('--ephemeral',
-- '--enable-plugin') is refused when it is parsed, with the capability's
-- reason, and the usage text lists only the option keys the profile
-- offers.
module UmbraVox.App.Cli
    ( UiFlags(..)
    , defaultUiFlags
    , parseUiArgs
    , uiUsage
    , versionLine
    ) where

import UmbraVox.App.Capabilities (Capability(..), capabilityAllowed, requireCapability)
import UmbraVox.App.Options
    ( OptionKey(..), Options(..), availableOptionKeys, parseSwitch )
import UmbraVox.ReviewMark (reviewNoticeLines)
import UmbraVox.BuildProfile (buildProfileName, releaseProfileName)
import UmbraVox.Version (version)

-- | Parsed CLI flags for the UI mode (the launch options, such as
-- @--port@ or @--relays@, are 'UmbraVox.App.Options' switches).
data UiFlags = UiFlags
    { uiMaxConnections    :: Maybe Int
    , uiEphemeral         :: Bool        -- ^ --ephemeral: skip all disk writes
    , uiNoConfig          :: Bool        -- ^ --no-config: ignore the configuration file
    , uiEnablePlugins     :: [String]    -- ^ --enable-plugin <name>: enable named plugins
    }

defaultUiFlags :: UiFlags
defaultUiFlags = UiFlags Nothing False False []

-- | The UI flags and the option switches, in any order.  Anything else is
-- refused (S2: unknown arguments were ignored in silence before), and so
-- is a flag the active profile refuses: @--ephemeral@ and
-- @--enable-plugin@ are development-build options (the strict profile
-- keeps its identity store and has no plugin settings).
parseUiArgs :: [String] -> Either String (UiFlags, Options -> Options)
parseUiArgs = go defaultUiFlags id
  where
    go flags sw args = case args of
        [] -> Right (flags, sw)
        ("--max-connections" : v : rest)
            | Just n <- readMaybe v -> go flags{ uiMaxConnections = Just n } sw rest
        ("--ephemeral" : rest) -> do
            refusedFlag "--ephemeral" CapEphemeralMode
            go flags{ uiEphemeral = True } sw rest
        ("--no-config" : rest) -> go flags{ uiNoConfig = True } sw rest
        ("--enable-plugin" : name : rest) -> do
            refusedFlag ("--enable-plugin " ++ name) CapPluginSettings
            go flags{ uiEnablePlugins = uiEnablePlugins flags ++ [name] } sw rest
        ("--reach" : _) -> Left
            "reach is removed (the named privacy stops): use --requests none|card and --relay-only on|off"
        _ -> maybe (Left ("unknown or incomplete argument " ++ unwords (take 1 args)))
                   (>>= \(set, rest) -> go flags (set . sw) rest)
                   (parseSwitch args)
    -- A refused flag: its name, then the capability's reason.
    refusedFlag flag cap = either (Left . ((flag ++ ": ") ++)) Right (requireCapability cap)

uiUsage :: String
uiUsage = unlines $
    [ "usage: umbravox [--data DIR] [--config FILE] [--no-config]"
        ++ concatMap (" " ++) ["[--ephemeral]" | capabilityAllowed CapEphemeralMode]
        ++ " [--OPTION VALUE ...]"
    , "       umbravox config init --role bootstrap|relay [--data DIR | --config FILE]"
    , "       umbravox --version | --help"
    , "Options (configuration file key = value, or --key-with-dashes on the command line):" ] ++
    [ "  " ++ okName k ++ (if okFlag k then " (on/off)" else "") ++ ": " ++ okHelp k
    | k <- availableOptionKeys ] ++ reviewNoticeLines

-- | @umbravox --version@: version, then the compiled profile, one line.
--
-- Wording (review of v0.7.0, R07): @profile@ is the release profile
-- (@strict@ or @development@), @build@ the compile flavour (@standard@ or
-- @chaste-only@).  The package smoke test reads this line and the dist
-- build checks its form; keep both.
versionLine :: String
versionLine = "umbravox " ++ version ++ " profile=" ++ releaseProfileName
    ++ " build=" ++ buildProfileName

readMaybe :: String -> Maybe Int
readMaybe s = case reads s of
    ((n, "") : _) -> Just n
    _             -> Nothing
