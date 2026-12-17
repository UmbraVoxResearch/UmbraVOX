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
import UmbraVox.App.Config (AppConfig(..), ReachMode(..))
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
    -- Peer exchange must be rejected under the strict profile.
    writeIORef (cfgPEXEnabled cfg) True
    b <- expectViolation cfg "peer exchange"
    writeIORef (cfgPEXEnabled cfg) False
    -- Promiscuous accepts any peer and is excluded; the other stops pass.
    origMode <- readIORef (cfgReachMode cfg)
    writeIORef (cfgReachMode cfg) Promiscuous
    c <- expectViolation cfg "promiscuous mode"
    passes <- mapM (\m -> writeIORef (cfgReachMode cfg) m >> validateMVPConfig cfg)
        [Selective, Chaste, Private]
    d <- assertEq "Selective, Chaste and Private pass the gate" True (all (either (const False) (const True)) passes)
    writeIORef (cfgReachMode cfg) origMode
    -- PEX discovery source is excluded.
    origSources <- readIORef (cfgDiscoverySources cfg)
    writeIORef (cfgDiscoverySources cfg) (Set.insert DiscPEX origSources)
    e <- expectViolation cfg "PEX discovery source"
    writeIORef (cfgDiscoverySources cfg) origSources
    pure (a && b && c && d && e)

-- | Assert that the gate reports a violation in a strict build and none in
-- a development build.
expectViolation :: AppConfig -> String -> IO Bool
expectViolation cfg label = do
    vs <- mvpConfigViolations cfg
    if mvpStrictProfile
        then assertEq ("strict profile reports " ++ label) True (not (null vs))
        else assertEq ("development profile permits " ++ label) [] vs
