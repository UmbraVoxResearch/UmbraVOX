-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the strict MVP configuration gate (MVP-03).
--
-- In a development build the gate permits everything (the profile is not
-- active); in a strict MVP build every excluded feature must be reported.
-- The assertions are profile-aware so the suite is meaningful in both.
module Test.App.MVPGate (runTests) where

import Data.IORef (readIORef, writeIORef)
import qualified Data.Set as Set

import Test.Util (assertEq)
import UmbraVox.App.Config (AppConfig(..), RequestPolicy(..))
import UmbraVox.App.MVPGate (mvpConfigViolations, validateMVPConfig)
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.BuildProfile (mvpStrictProfile)
import UmbraVox.Network.Discovery (DiscoverySource(..))

runTests :: IO Bool
runTests = do
    putStrLn "App.MVPGate"
    putStrLn (replicate 40 '-')
    cfg <- newDefaultAppConfig
    base <- validateMVPConfig cfg
    a <- case base of
        Right () -> do
            putStrLn "  PASS: default configuration is valid"
            pure True
        Left vs -> do
            putStrLn ("  FAIL: default configuration rejected: " ++ show vs)
            pure False
    -- Owner decision MVP-S08 (2026-12-18): the named stops are gone; every
    -- combination of the two settings passes the gate (relay-only without
    -- a relay is refused by the start, not by the gate; app-startup).
    origPolicy <- readIORef (cfgRequestPolicy cfg)
    origRelayOnly <- readIORef (cfgRelayOnly cfg)
    passes <- mapM (\(p, r) -> do
            writeIORef (cfgRequestPolicy cfg) p
            writeIORef (cfgRelayOnly cfg) r
            validateMVPConfig cfg)
        [ (p, r) | p <- [RequestsNone, RequestsCard], r <- [False, True] ]
    d <- assertEq "requests none/card and relay-only off/on pass the gate" True
        (all (either (const False) (const True)) passes)
    writeIORef (cfgRequestPolicy cfg) origPolicy
    writeIORef (cfgRelayOnly cfg) origRelayOnly
    -- The DNS discovery source is excluded.
    origSources <- readIORef (cfgDiscoverySources cfg)
    writeIORef (cfgDiscoverySources cfg) (Set.insert DiscDNS origSources)
    e <- expectViolation cfg "DNS discovery source"
    writeIORef (cfgDiscoverySources cfg) origSources
    pure (a && d && e)

-- | Assert that the gate reports a violation in a strict build and none in
-- a development build.
expectViolation :: AppConfig -> String -> IO Bool
expectViolation cfg label = do
    vs <- mvpConfigViolations cfg
    if mvpStrictProfile
        then assertEq ("strict profile reports " ++ label) True (not (null vs))
        else assertEq ("development profile permits " ++ label) [] vs
