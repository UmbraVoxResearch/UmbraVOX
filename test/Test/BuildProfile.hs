-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the strict production MVP feature profile (MVP-03).
--
-- The profile is a reachability boundary, not a consent mechanism: it must
-- reject every excluded legacy feature and permit only the owner-approved
-- MVP capabilities.  Discovery opt-in is enforced elsewhere (runtime
-- config), never by this module.
module Test.BuildProfile (runTests) where

import Data.List (nub, sort)
import qualified Data.Map.Strict as Map

import Test.Util (assertEq)
import UmbraVox.BuildProfile

runTests :: IO Bool
runTests = do
    putStrLn "BuildProfile (strict MVP)"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testExclusionList
        , testAllowlistComplete
        , testFeatureNamesUnique
        , testGateExcluded
        , testGateAllowed
        , testProfileConsistency
        , testNoAllowlistedFeatureExcluded
        , testDescription
        ]
    pure (and results)

-- | Every excluded feature is listed exactly once with a non-empty reason.
testExclusionList :: IO Bool
testExclusionList = do
    let names = map fst mvpExcludedFeatures
        reasons = map snd mvpExcludedFeatures
    a <- assertEq "exclusion list non-empty" True (not (null names))
    b <- assertEq "exclusion names unique" names (nub names)
    c <- assertEq "all reasons non-empty" True (all (not . null) reasons)
    d <- assertEq "exclusion names are lower-case identifiers" True
        (all (\n -> n == map id n && not (' ' `elem` n)) names)
    pure (a && b && c && d)

-- | The allowlist covers the complete MVPFeature enum.
--
-- The allowlist describes the strict profile in every build: every feature
-- except the three that follow the first MVP in release R3.1 (owner scope
-- reduction S1/S2, 2026-12-15: groups, private rendezvous, project service).
-- Development builds keep those reachable through 'requireMVPFeature', not
-- through this list.  The deferred set is spelled out here so that a change
-- to 'mvpDeferredFeatures' fails this test until it is made on purpose.
testAllowlistComplete :: IO Bool
testAllowlistComplete = do
    let deferred = [MVPGroupMessaging, MVPPrivateRendezvous, MVPProjectService]
        expected = filter (`notElem` deferred) [minBound .. maxBound :: MVPFeature]
    a <- assertEq "allowlist is the full enum less the R3.1 features"
        expected mvpAllowlistedFeatures
    b <- assertEq "deferred features are exactly groups, rendezvous, project service"
        deferred mvpDeferredFeatures
    pure (a && b)

-- | Feature names are unique, non-empty and not accidentally excluded.
testFeatureNamesUnique :: IO Bool
testFeatureNamesUnique = do
    let names = map mvpFeatureName mvpAllowlistedFeatures
    a <- assertEq "feature names unique" names (nub names)
    b <- assertEq "feature names non-empty" True (all (not . null) names)
    c <- assertEq "no allowlisted name is excluded" []
        (filter mvpFeatureExcluded names)
    pure (a && b && c)

-- | Excluded features are rejected when (and only when) the strict
-- profile is compiled in; the gate is fail-closed in that profile.
testGateExcluded :: IO Bool
testGateExcluded = do
    let results = map (requireMVPFeature . fst) mvpExcludedFeatures
        expected
            | mvpStrictProfile = replicate (length mvpExcludedFeatures) False
            | otherwise = replicate (length mvpExcludedFeatures) True
        actual = map isRight results
    assertEq "excluded feature gate matches active profile" expected actual
  where
    isRight (Right ()) = True
    isRight _ = False

-- | Allowlisted features are always permitted, in every profile.
testGateAllowed :: IO Bool
testGateAllowed = do
    let results = map (requireMVPFeature . mvpFeatureName) mvpAllowlistedFeatures
    assertEq "allowlisted features permitted" True (all isRight results)
  where
    isRight (Right ()) = True
    isRight _ = False

-- | An unknown feature name is not silently treated as excluded.
testProfileConsistency :: IO Bool
testProfileConsistency = do
    a <- assertEq "unknown feature not excluded" False (mvpFeatureExcluded "does-not-exist")
    b <- assertEq "unknown feature permitted" True (isRight (requireMVPFeature "does-not-exist"))
    c <- assertEq "sorted exclusion names stable" (sort (map fst mvpExcludedFeatures))
        (Map.keys (Map.fromList mvpExcludedFeatures))
    pure (a && b && c)
  where
    isRight (Right ()) = True
    isRight _ = False

-- | No MVP capability appears in the exclusion list.
testNoAllowlistedFeatureExcluded :: IO Bool
testNoAllowlistedFeatureExcluded =
    assertEq "MVP capabilities are not excluded" []
        (filter mvpFeatureExcluded (map mvpFeatureName mvpAllowlistedFeatures))

-- | The profile description names the active profile.
testDescription :: IO Bool
testDescription = do
    let expectedPrefix
            | mvpStrictProfile = "strict-mvp:"
            | otherwise = "development profile:"
    assertEq "description names active profile" True
        (take (length expectedPrefix) mvpProfileDescription == expectedPrefix)
