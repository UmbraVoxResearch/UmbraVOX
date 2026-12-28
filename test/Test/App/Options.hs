-- SPDX-License-Identifier: Apache-2.0
-- | Launch options (owner decision S2, amended 2026-12-18): a strict
-- configuration file and command switches, never environment variables.
module Test.App.Options (runTests) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import System.Directory
    (createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeFile)
import System.FilePath ((</>))
import Data.Bits ((.&.))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)

import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.App.Options

runTests :: IO Bool
runTests = do
    putStrLn "Test.App.Options"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testFileStrict
        , testFileValues
        , testSwitches
        , testSwitchOverridesFile
        , testUnsafeFileRefused
        , testMissingNamedFile
        , testInitEverythingOff
        , testRelayAnnounceOffByDefault
        , testWriteConfigInit
        , testNoEnvironmentVariables
        , testRemovedContactRelay
        ]
    pure (and results)

parsed :: String -> Either String Options
parsed t = ($ noOptions) <$> parseConfigText t

isLeftWith :: String -> Either String a -> Bool
isLeftWith s r = case r of
    Left e -> s `isInfixOf` e
    Right _ -> False

-- | An unknown key, a malformed line, a key twice, a bad value and the
-- removed keys (the hash pin, and since MVP-S08 the privacy stop) each
-- refuse the file (they fell back to defaults).
testFileStrict :: IO Bool
testFileStrict = assertEq "a bad file is refused, with the line"
    [True, True, True, True, True, True, True, True, True]
    [ isLeftWith "line 2: unknown key \"max_connections\"" (parsed "port = 7853\nmax_connections = 9\n")
    , isLeftWith "line 1: not key = value" (parsed "relays\n")
    , isLeftWith "line 2: dht is given twice" (parsed "dht = on\ndht = off\n")
    , isLeftWith "dht: on or off" (parsed "dht = maybe\n")
    , isLeftWith "port: a number from 1 to 65535" (parsed "port = 70000\n")
    , isLeftWith "config_hash_pin is removed" (parsed "config_hash_pin = abc\n")
    , isLeftWith "line 2: reach is removed (the named privacy stops): use requests = none|card and relay_only = on|off"
        (parsed "port = 7853\nreach = dusk\n")
    , isLeftWith "requests: none or card" (parsed "requests = twilight\n")
    , isLeftWith "relay_only: on or off" (parsed "relay_only = maybe\n") ]

testFileValues :: IO Bool
testFileValues = do
    let r = parsed $ unlines
            [ "# comment", "", "  relays = r.example:7855#" ++ replicate 64 'a'
            , "dht = on", "requests = CARD", "relay_only = yes", "port = 9000", "advertised_endpoint =" ]
        view o = (optRelays o, optDHT o, optRequests o, optRelayOnly o, optPort o, optAdvertised o)
    assertEq "a file sets its keys (requests in lower case); an empty value is not set"
        (Right (Just ("r.example:7855#" ++ replicate 64 'a'), Just True, Just "card", Just True, Just 9000, Nothing))
        (view <$> r)

-- | A file written for a former version still starts the app.
testRemovedContactRelay :: IO Bool
testRemovedContactRelay = do
    let view o = (optPort o, optNotices o)
        said = ["relay_for_contacts was removed; that line of the configuration is ignored"]
    a <- assertEq "relay_for_contacts, removed, does not refuse the file: said once, the rest is read"
        (Right (Just 9000, said)) (view <$> parsed "relay_for_contacts = 7855\nport = 9000\n")
    b <- assertEq "twice or with any value the same; nothing said without the line"
        (Right (Nothing, said), Right (Just 9000, []))
        ( view <$> parsed "relay_for_contacts = x\nrelay_for_contacts =\n", view <$> parsed "port = 9000\n" )
    pure (a && b)

testSwitches :: IO Bool
testSwitches = do
    let r = parseSwitches ["--data", "d", "--relays", "x:1#k", "--dht", "--port", "9000", "--ephemeral", "--dht"]
        view (set, rest) = let o = set noOptions in (optData o, optRelays o, optDHT o, optPort o, rest)
        bad = parseSwitches ["--port"]
        badV = parseSwitches ["--port", "x"]
    a <- assertEq "switches set options and stop at another flag"
        (Right (Just "d", Just "x:1#k", Just True, Just 9000, ["--ephemeral", "--dht"])) (view <$> r)
    b <- assertEq "a switch without its value, or a bad value, is refused" (True, True)
        (isLeftWith "needs a value" bad, isLeftWith "a number" badV)
    let privacy = parseSwitches ["--requests", "none", "--relay-only"]
        privacyView res = (\(set, rest) -> (optRequests (set noOptions), optRelayOnly (set noOptions), rest)) <$> res
    c <- assertEq "--requests takes none or card; --relay-only is a flag"
        (Right (Just "none", Just True, [])) (privacyView privacy)
    d <- assertEq "a bad requests value is refused" True
        (isLeftWith "requests: none or card" (parseSwitches ["--requests", "daylight"]))
    pure (a && b && c && d)

switchesOf :: [String] -> Options -> Options
switchesOf xs = either error fst (parseSwitches xs)

withFile :: String -> String -> (FilePath -> IO a) -> IO a
withFile name text k = do
    tmp <- getProjectTmpDir
    let dir = tmp </> "options-test"
        path = dir </> name
    createDirectoryIfMissing True dir
    writeFile path text
    setFileMode path 0o600
    r <- k path
    _ <- try (removeFile path) :: IO (Either SomeException ())
    pure r

testSwitchOverridesFile :: IO Bool
testSwitchOverridesFile = withFile "override.conf" "requests = card\ndht = on\n" $ \path -> do
    let set = switchesOf ["--config", path, "--requests", "none"]
    r <- loadOptions True set
    assertEq "a switch overrides the file; the file's other keys stay"
        (Right (Just "none", Just True)) ((\o -> (optRequests o, optDHT o)) <$> r)

testUnsafeFileRefused :: IO Bool
testUnsafeFileRefused = withFile "unsafe.conf" "dht = on\n" $ \path -> do
    setFileMode path 0o664
    groupW <- configFileSafe path
    setFileMode path 0o602
    worldW <- configFileSafe path
    setFileMode path 0o600
    ok <- configFileSafe path
    let set = switchesOf ["--config", path]
    setFileMode path 0o620
    refused <- loadOptions True set
    assertEq "a group- or world-writable file is refused" (True, True, Right (), True)
        (isLeftWith "refused" groupW, isLeftWith "refused" worldW, ok, isLeftWith "refused" refused)

testMissingNamedFile :: IO Bool
testMissingNamedFile = do
    tmp <- getProjectTmpDir
    let set = switchesOf ["--config", tmp </> "options-test" </> "absent.conf"]
        setData = switchesOf ["--data", tmp </> "options-test" </> "no-data-here"]
    r <- loadOptions True set
    d <- loadOptions True setData
    assertEq "--config naming a missing file refuses; no file in the data directory is no settings"
        (True, Right (Just (tmp </> "options-test" </> "no-data-here")))
        (isLeftWith "no such configuration file" r, optData <$> d)

-- | The generator writes everything off: read back, no option is on.
testInitEverythingOff :: IO Bool
testInitEverythingOff = do
    let boot = parsed (configInitText RoleBootstrap)
        relay = parsed (configInitText RoleRelay)
    assertEq "config init writes a file that parses with everything off"
        ( Right noOptions { optDHT = Just False, optDHTBootstrapNode = Just False }
        , Right noOptions { optRelayAnnounce = Just False, optRelayPublish = Just False }, Just RoleRelay, Nothing )
        (boot, relay, parseRole "relay", parseRole "client")

-- | N1: the relay announcement is off unless said on, from the file or the
-- switch, and the relay role's file names it with its warning.
testRelayAnnounceOffByDefault :: IO Bool
testRelayAnnounceOffByDefault = do
    let file = parsed ("relay_key_file = k\nrelay_announce = on\nrelay_dht_port = 17999\n"
                       ++ "dht_bootstrap = 192.0.2.1:7854#" ++ replicate 64 'a' ++ "\n")
        sw = parseSwitches ["--relay-announce", "--relay-dht-port", "18000", "--port", "1"]
        roleText = configInitText RoleRelay
    r1 <- assertEq "relay_announce = on, relay_dht_port and dht_bootstrap parse"
        (Right noOptions { optRelayKeyFile = Just "k", optRelayAnnounce = Just True
                         , optRelayDHTPort = Just 17999
                         , optDHTBootstrap = Just ("192.0.2.1:7854#" ++ replicate 64 'a') }) file
    r2 <- assertEq "--relay-announce turns it on for the run; a bad port is refused"
        (True, True)
        ( either (const False) (\(f, _) -> optRelayAnnounce (f noOptions) == Just True) sw
        , isLeftWith "relay_dht_port: a number from 1 to 65535"
            (parsed "relay_dht_port = 70000\n") )
    r3 <- assertEq "the relay role's file names the announcement, off, with its warning"
        (True, True)
        ( "relay_announce = off" `elem` lines roleText
        , any ("listing is public" `isInfixOf`) (lines roleText) )
    r4 <- assertEq "relay_publish: off unless said on, from the file or the switch, off in the role file"
        (True, True, True)
        ( either (const False) (\o -> optRelayPublish o == Just True) (parsed "relay_publish = on\n")
        , either (const False) (\(f, _) -> optRelayPublish (f noOptions) == Just True)
            (parseSwitches ["--relay-publish"])
        , "relay_publish = off" `elem` lines roleText )
    pure (r1 && r2 && r3 && r4)

-- | @umbravox config init@ writes the file mode 0600, never over an
-- existing one, and the file it wrote is accepted by 'loadOptions'.
testWriteConfigInit :: IO Bool
testWriteConfigInit = do
    tmp <- getProjectTmpDir
    let dir = tmp </> "options-config-init"
        path = dir </> "config"
    _ <- try (removeFile path) :: IO (Either SomeException ())
    first <- writeConfigInit path RoleRelay
    mode <- fileMode <$> getFileStatus path
    second <- writeConfigInit path RoleBootstrap
    loaded <- loadOptions True (\o -> o { optConfig = Just path })
    _ <- try (removeFile path) :: IO (Either SomeException ())
    assertEq "config init: 0600, not overwritten, loads with everything off"
        -- The relay role's file names relay_announce = off (N1): parsed as off.
        (Right (), 0o600, True, Right noOptions
            { optConfig = Just path, optRelayAnnounce = Just False, optRelayPublish = Just False })
        ( first, mode .&. 0o777
        , either ("not overwritten" `isInfixOf`) (const False) second, loaded )

-- | No source reads an application environment variable any more.
testNoEnvironmentVariables :: IO Bool
testNoEnvironmentVariables = do
    files <- concat <$> mapM hsFiles ["src", "app/umbravox"]
    hits <- fmap concat . forM files $ \f -> do
        text <- readFile f
        length text `seq` pure ()
        pure [ f ++ ": " ++ l | l <- lines text, not ("--" `isPrefixOf` dropWhile (== ' ') l)
                              , any (`isInfixOf` l) ["lookupEnv \"UMBRAVOX_", "getEnv \"UMBRAVOX_"] ]
    ok <- assertEq "no application source reads a UMBRAVOX_ environment variable" [] hits
    pure (ok && not (null files))
  where
    hsFiles dir = do
        exists <- doesDirectoryExist dir
        if not exists then pure [] else do
            entries <- map (dir </>) <$> listDirectory dir
            dirs <- filterM doesDirectoryExist entries
            nested <- concat <$> mapM hsFiles dirs
            pure ([ e | e <- entries, ".hs" `isSuffixOf` e ] ++ nested)
