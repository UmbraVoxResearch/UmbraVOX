-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the F* verification runner: pure conversion helpers,
-- summary construction, tool discovery, module discovery (including the
-- verified implementation modules, M40.75, M40.76 and M40.77), per-module
-- wall-clock bound (M40.69), the FStar.Seq-exposing flags (M40.75,
-- M40.76), assume regression gate, and coverage report generation.
module Test.Tools.FStarVerify (runTests) where

import Control.Exception (bracket_)
import System.Directory (createDirectoryIfMissing, doesFileExist, removePathForcibly)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import Test.Util (assertEq)
import UmbraVox.Tools.FStarVerify
    ( VerifyResult(..)
    , VerifySummary(..)
    , VerifyConfig(..)
    , defaultConfig
    , moduleRlimits
    , moduleTimeouts
    , defaultModuleTimeout
    , moduleTimeoutSecs
    , seqExposingModules
    , exposedSeqFlags
    , replaceFlag
    , ulibOfExe
    , moduleToFile
    , fileToModule
    , verifySummary
    , checkTool
    , discoverModules
    , verifiedImplModules
    , postMVPModules
    , isPostMVPResult
    , resultModule
    , countAssumes
    , generateCoverageReport
    , runBounded
    , runVerification
    , resultLabel
    )
import qualified Data.Map.Strict as Map

runTests :: IO Bool
runTests = do
    putStrLn "Test.Tools.FStarVerify"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testModuleToFile
        , testModuleToFileNested
        , testFileToModule
        , testFileToModuleNested
        , testRoundtripModuleFile
        , testDefaultConfigFstarExe
        , testDefaultConfigZ3Exe
        , testDefaultConfigSpecDir
        , testDefaultConfigFlags
        , testSummaryEmpty
        , testSummaryAllPassed
        , testSummaryAllFailed
        , testSummaryMixed
        , testSummaryNotFoundCountedAsFailed
        , testSummaryOnlyNotFound
        , testSummaryTimedOutCountedAsFailed
        , testResultLabelTimedOut
        , testCheckToolExists
        , testCheckToolMissing
        , testDiscoverModules
        , testDiscoverModulesCount
        , testPostMVPModulesDiscovered
        , testPostMVPResultSplit
        , testSeqExposingModulesExist
        , testVerifiedImplExposure
        , testExposedSeqFlagsPlain
        , testExposedSeqFlagsListed
        , testReplaceFlag
        , testUlibOfExe
        , testModuleRlimitsKeys
        , testModuleRlimitsKeccakValue
        , testModuleRlimitsHeavyValue
        , testModuleTimeoutsKnownHang
        , testModuleTimeoutsGCMKAT
        , testModuleTimeoutsGCMImpl
        , testModuleTimeoutDefault
        , testRunBoundedStopsSlowCommand
        , testRunBoundedExitCode
        , testRunBoundedMissingCommand
        , testRunVerificationKeepsOrderAndLogs
        , testCountAssumesKnownFile
        , testCountAssumesNonexistent
        , testAssumeRegressionGate
        , testCoverageReportNonEmpty
        , testCoverageReportContainsTotal
        ]
    let passed = length (filter id results)
        total  = length results
    putStrLn $ "  " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

------------------------------------------------------------------------
-- moduleToFile tests
------------------------------------------------------------------------

testModuleToFile :: IO Bool
testModuleToFile =
    assertEq "moduleToFile basic"
        "Spec.SHA256.fst"
        (moduleToFile "Spec.SHA256")

testModuleToFileNested :: IO Bool
testModuleToFileNested =
    assertEq "moduleToFile nested"
        "Spec.ChaCha20.fst"
        (moduleToFile "Spec.ChaCha20")

------------------------------------------------------------------------
-- fileToModule tests
------------------------------------------------------------------------

testFileToModule :: IO Bool
testFileToModule =
    assertEq "fileToModule basic"
        "Spec.SHA256"
        (fileToModule "Spec.SHA256.fst")

testFileToModuleNested :: IO Bool
testFileToModuleNested =
    assertEq "fileToModule nested"
        "Spec.ChaCha20"
        (fileToModule "Spec.ChaCha20.fst")

------------------------------------------------------------------------
-- Round-trip
------------------------------------------------------------------------

testRoundtripModuleFile :: IO Bool
testRoundtripModuleFile =
    assertEq "fileToModule . moduleToFile round-trip"
        "Spec.Ed25519"
        (fileToModule (moduleToFile "Spec.Ed25519"))

------------------------------------------------------------------------
-- defaultConfig tests
------------------------------------------------------------------------

testDefaultConfigFstarExe :: IO Bool
testDefaultConfigFstarExe =
    let cfg = defaultConfig "/some/path"
    in assertEq "defaultConfig vcFstarExe"
        "fstar.exe"
        (vcFstarExe cfg)

testDefaultConfigZ3Exe :: IO Bool
testDefaultConfigZ3Exe =
    let cfg = defaultConfig "/some/path"
    in assertEq "defaultConfig vcZ3Exe"
        "z3"
        (vcZ3Exe cfg)

testDefaultConfigSpecDir :: IO Bool
testDefaultConfigSpecDir =
    let cfg = defaultConfig "/some/path"
    in assertEq "defaultConfig vcSpecDir"
        "/some/path"
        (vcSpecDir cfg)

testDefaultConfigFlags :: IO Bool
testDefaultConfigFlags =
    let cfg = defaultConfig "/some/path"
        expected = [ "--cache_checked_modules"
                   , "--already_cached", "Prims,FStar"
                   , "--include", "/some/path"
                   , "--odir", "/some/path" </> "_output"
                   , "--cache_dir", "/some/path" </> "_cache"
                   , "--z3rlimit", "2000"
                   , "--admit_smt_queries", "false"
                   , "--query_stats"             -- M40.76: query statistics per module log
                   ]
    in assertEq "defaultConfig vcFlags"
        expected
        (vcFlags cfg)

------------------------------------------------------------------------
-- verifySummary tests
------------------------------------------------------------------------

testSummaryEmpty :: IO Bool
testSummaryEmpty =
    let s = verifySummary []
    in do
        r1 <- assertEq "verifySummary empty vsTotal"   0 (vsTotal s)
        r2 <- assertEq "verifySummary empty vsPassed"  0 (vsPassed s)
        r3 <- assertEq "verifySummary empty vsFailed"  0 (vsFailed s)
        r4 <- assertEq "verifySummary empty vsResults" [] (vsResults s)
        pure (and [r1, r2, r3, r4])

testSummaryAllPassed :: IO Bool
testSummaryAllPassed =
    let results = [Passed "A", Passed "B", Passed "C"]
        s = verifySummary results
    in do
        r1 <- assertEq "verifySummary allPassed vsTotal"  3 (vsTotal s)
        r2 <- assertEq "verifySummary allPassed vsPassed" 3 (vsPassed s)
        r3 <- assertEq "verifySummary allPassed vsFailed" 0 (vsFailed s)
        pure (and [r1, r2, r3])

testSummaryAllFailed :: IO Bool
testSummaryAllFailed =
    let results = [Failed "A" "err1", Failed "B" "err2"]
        s = verifySummary results
    in do
        r1 <- assertEq "verifySummary allFailed vsTotal"  2 (vsTotal s)
        r2 <- assertEq "verifySummary allFailed vsPassed" 0 (vsPassed s)
        r3 <- assertEq "verifySummary allFailed vsFailed" 2 (vsFailed s)
        pure (and [r1, r2, r3])

testSummaryMixed :: IO Bool
testSummaryMixed =
    let results = [ Passed "A"
                  , Failed "B" "type error"
                  , Passed "C"
                  , NotFound "D"
                  , Passed "E"
                  ]
        s = verifySummary results
    in do
        r1 <- assertEq "verifySummary mixed vsTotal"  5 (vsTotal s)
        r2 <- assertEq "verifySummary mixed vsPassed" 3 (vsPassed s)
        r3 <- assertEq "verifySummary mixed vsFailed" 2 (vsFailed s)
        pure (and [r1, r2, r3])

testSummaryNotFoundCountedAsFailed :: IO Bool
testSummaryNotFoundCountedAsFailed =
    let results = [Passed "A", NotFound "B", Failed "C" "err"]
        s = verifySummary results
    in do
        r1 <- assertEq "verifySummary notFound-as-failed vsTotal"  3 (vsTotal s)
        r2 <- assertEq "verifySummary notFound-as-failed vsPassed" 1 (vsPassed s)
        r3 <- assertEq "verifySummary notFound-as-failed vsFailed" 2 (vsFailed s)
        pure (and [r1, r2, r3])

testSummaryOnlyNotFound :: IO Bool
testSummaryOnlyNotFound =
    let results = [NotFound "X", NotFound "Y"]
        s = verifySummary results
    in do
        r1 <- assertEq "verifySummary onlyNotFound vsTotal"  2 (vsTotal s)
        r2 <- assertEq "verifySummary onlyNotFound vsPassed" 0 (vsPassed s)
        r3 <- assertEq "verifySummary onlyNotFound vsFailed" 2 (vsFailed s)
        pure (and [r1, r2, r3])

------------------------------------------------------------------------
-- checkTool tests
------------------------------------------------------------------------

testCheckToolExists :: IO Bool
testCheckToolExists = do
    result <- checkTool "ls"
    case result of
        Just _  -> do
            putStrLn "  PASS: checkTool \"ls\" found"
            pure True
        Nothing -> do
            putStrLn "  FAIL: checkTool \"ls\" returned Nothing"
            pure False

testCheckToolMissing :: IO Bool
testCheckToolMissing = do
    result <- checkTool "nonexistent_tool_xyz"
    assertEq "checkTool nonexistent returns Nothing"
        Nothing
        result

------------------------------------------------------------------------
-- discoverModules tests
------------------------------------------------------------------------

fstarDir :: FilePath
fstarDir = "test/evidence/formal-proofs/fstar"

-- | All expected Spec modules in sorted order.
-- Keccak is split into Permutation/Sponge/SHA3 sub-modules for faster
-- per-module F* verification; the top-level Spec.Keccak is a thin wrapper.
-- M40.79: Spec.GCMKAT (the known-answer tests of the GCM specification,
-- moved out of Spec.GCM) joined the directory.
-- discoverModules sorts lexicographically (ASCII, uppercase before lowercase)
-- then puts heavySpecs last (warm-cache ordering).
expectedModules :: [String]
-- M40.65: Spec.AES256KAT (known-answer tests) and Spec.UIntFacts (byte and
-- word facts shared by the T09 modules) joined the directory.
expectedModules =
    [ "Spec.AES256"
    , "Spec.AES256KAT"
    , "Spec.ChaCha20"
    , "Spec.ChaCha20KAT"         -- ChaCha20 block known-answer tests (2026-12-16)
    , "Spec.ChaChaPoly"
    , "Spec.Dandelion"
    , "Spec.DoubleRatchet"
    , "Spec.Ed25519"
    , "Spec.Ed25519Extended"
    , "Spec.Ed25519KAT"          -- Ed25519 known-answer tests (M36E.0, 2026-12-16)
    , "Spec.GCM"
    , "Spec.GCMKAT"              -- M40.79: GCM known-answer tests
    , "Spec.GaloisField"
    , "Spec.HKDF"
    , "Spec.HKDFKAT"             -- HKDF known-answer tests (2026-12-16)
    , "Spec.HMAC"
    , "Spec.HMACKAT"             -- HMAC known-answer tests (2026-12-16)
    , "Spec.IntBridge"           -- M36B.0 Low* int-type bridge prerequisite
    , "Spec.Keccak"              -- thin re-export wrapper (fast)
    , "Spec.MessageFormat"
    , "Spec.NetworkProtocol"
    , "Spec.NoiseIK"
    , "Spec.PQRatchet"           -- continuous post-quantum renewal (2026-12-29)
    , "Spec.PQRatchetKAT"        -- its values from the vector file
    , "Spec.PQWrapper"
    , "Spec.PQXDH"
    , "Spec.Poly1305"
    , "Spec.Poly1305KAT"         -- Poly1305 known-answer test (2026-12-16)
    , "Spec.SHA256"
    , "Spec.SHA256.Refinement"
    , "Spec.SHA256KAT"           -- SHA-256 known-answer tests (82efc197)
    , "Spec.SHA512"
    , "Spec.SHA512KAT"           -- SHA-512 known-answer tests (2026-12-16)
    , "Spec.SenderKeys"
    , "Spec.SessionState"
    , "Spec.StealthAddress"
    , "Spec.UIntFacts"
    , "Spec.VRF"
    , "Spec.WireFormat"
    , "Spec.X25519"
    , "Spec.X3DH"
    , "Spec.Keccak.Permutation"  -- heavy: verified last
    , "Spec.Keccak.SHA3"         -- heavy
    , "Spec.Keccak.Sponge"       -- heavy
    , "Spec.MLKEM768"            -- heavy
    , "Impl.AES256GCM.Sbox"      -- M40.75: verified implementation modules
    , "Impl.AES256GCM.AES"       -- M40.76: verified cold (417 s, 79 queries)
    , "Impl.AES256GCM.CT"        -- M40.76: verified cold (30 s)
    , "Impl.AES256GCM.GF128"     -- M40.77: verified cold (19 s, 7 queries)
    , "Impl.AES256GCM.SpecAux"   -- M40.82: verified cold (41 s, 71 queries)
    , "Impl.AES256GCM.Buf"       -- M40.82: verified cold (58 s, 22 queries)
    , "Impl.AES256GCM.Low"       -- M40.83: verified cold (205 s, 59 queries)
    , "Impl.AES256GCM.GCM"       -- M40.84: verified cold (428 s, 59 queries)
    , "Impl.AES256GCM.Api"        -- M40.87: verified cold
    , "Impl.SHA256.Core"         -- M36D: verified in the gate (2026-12-15)
    , "Impl.SHA256.SpecAux"
    , "Impl.SHA256.Low"
    , "Impl.SHA256.Api"
    ]                            -- come after the specifications

testDiscoverModules :: IO Bool
testDiscoverModules = do
    mods <- discoverModules fstarDir
    assertEq "discoverModules finds all Spec modules"
        expectedModules
        mods

testDiscoverModulesCount :: IO Bool
testDiscoverModulesCount = do
    mods <- discoverModules fstarDir
    r1 <- assertEq "discoverModules count"
        (length expectedModules)
        (length mods)
    -- The verified implementation modules are appended after every Spec.*.
    r2 <- assertEq "verifiedImplModules come last"
        verifiedImplModules
        (drop (length mods - length verifiedImplModules) mods)
    pure (r1 && r2)

-- | Owner decision 2026-12-15: the post-MVP list is Spec.VRF alone, and
-- each listed module is discovered (still verified by the gate).
testPostMVPModulesDiscovered :: IO Bool
testPostMVPModulesDiscovered = do
    mods <- discoverModules fstarDir
    r1 <- assertEq "postMVPModules is the owner's list" ["Spec.VRF"] postMVPModules
    r2 <- assertEq "every post-MVP module is still in the gate"
        [] (filter (`notElem` mods) postMVPModules)
    pure (r1 && r2)

testPostMVPResultSplit :: IO Bool
testPostMVPResultSplit =
    assertEq "results split into MVP and post-MVP by module"
        ([False, True, True, False], ["Spec.SHA256", "Spec.VRF", "Spec.VRF", "Impl.SHA256.Api"])
        ( map isPostMVPResult rs, map resultModule rs )
  where
    rs = [Passed "Spec.SHA256", Failed "Spec.VRF" "e", TimedOut "Spec.VRF" 1, NotFound "Impl.SHA256.Api"]

------------------------------------------------------------------------
-- FStar.Seq exposure tests (M40.75, M40.76)
------------------------------------------------------------------------

-- | Every module that gets the exposing flags must exist, and must be
-- part of the gate (discovered), otherwise the flag is dead or the module
-- is verified nowhere.
testSeqExposingModulesExist :: IO Bool
testSeqExposingModulesExist = do
    mods <- discoverModules fstarDir
    r1 <- assertEq "seqExposingModules are all discovered modules"
             (seqExposingModules)
             (filter (`elem` seqExposingModules) mods)
    present <- mapM (\m -> doesFileExist (fstarDir </> m ++ ".fst"))
                    seqExposingModules
    r2 <- assertEq "seqExposingModules files exist"
             (replicate (length seqExposingModules) True)
             present
    pure (r1 && r2)

-- | M40.76: of the verified implementation modules only the block cipher
-- is verified with the FStar.Seq implementation exposed (its index
-- lemmas need [Seq.index] to reduce); the S-box verifies against the
-- abstract interface and the mask helpers use no sequences, so both
-- keep the default flags.  M40.77: the GF(2^128) multiplier uses no
-- sequences either and keeps the default flags.
-- A module wrongly added to or dropped from 'seqExposingModules' fails
-- here and in 'testDiscoverModules' at the same time.
testVerifiedImplExposure :: IO Bool
testVerifiedImplExposure =
    assertEq "Seq-exposed implementation modules"
        ["Impl.AES256GCM.AES"]
        (filter (`elem` seqExposingModules) verifiedImplModules)

-- | A module that is not listed keeps its flags unchanged.
testExposedSeqFlagsPlain :: IO Bool
testExposedSeqFlagsPlain = do
    let cfg = defaultConfig "/some/path"
    flags <- exposedSeqFlags cfg "Spec.SHA256" (vcFlags cfg)
    assertEq "exposedSeqFlags leaves an unlisted module's flags alone"
        (vcFlags cfg)
        flags

-- | A listed module drops [FStar] from [--already_cached] and gets
-- [--expose_interfaces <ulib>/FStar.Seq.Base.fst]; the ulib comes from
-- [$FSTAR_ULIB] when it is set.
testExposedSeqFlagsListed :: IO Bool
testExposedSeqFlagsListed = do
    old <- lookupEnv "FSTAR_ULIB"
    let restore = case old of
            Just v  -> setEnv "FSTAR_ULIB" v
            Nothing -> unsetEnv "FSTAR_ULIB"
    -- [bracket_] restores the variable whatever the outcome of the action.
    bracket_ (pure ()) restore $ do
        setEnv "FSTAR_ULIB" "/opt/fstar/ulib"
        let cfg = defaultConfig "/some/path"
            want = [ "--cache_checked_modules", "--already_cached", "Prims"
                   , "--include", "/some/path"
                   , "--odir", "/some/path" </> "_output"
                   , "--cache_dir", "/some/path" </> "_cache"
                   , "--z3rlimit", "2000"
                   , "--admit_smt_queries", "false"
                   , "--query_stats"
                   , "--expose_interfaces"
                   , "/opt/fstar/ulib" </> "FStar.Seq.Base.fst"
                   ]
        flagss <- mapM (\m -> exposedSeqFlags cfg m (vcFlags cfg))
                       seqExposingModules
        assertEq "exposedSeqFlags for every listed module"
            (replicate (length seqExposingModules) want) flagss

testReplaceFlag :: IO Bool
testReplaceFlag =
    assertEq "replaceFlag replaces every occurrence"
        ["--a", "Prims", "--b", "Prims"]
        (replaceFlag ["--a", "Prims,FStar", "--b", "Prims,FStar"] "Prims,FStar" "Prims")

-- | The ulib derived from the location of [fstar.exe]: two directories up
-- from the binary, then [lib/fstar/ulib] (the layout of a Nix store
-- package, of an OPAM switch and of the dev VM alike).
testUlibOfExe :: IO Bool
testUlibOfExe =
    assertEq "ulibOfExe <install>/bin/fstar.exe"
        "/nix/store/<hash>-fstar/lib/fstar/ulib"
        (ulibOfExe "/nix/store/<hash>-fstar/bin/fstar.exe")

------------------------------------------------------------------------
-- moduleRlimits tests (M13.7.1)
------------------------------------------------------------------------

testModuleRlimitsKeys :: IO Bool
testModuleRlimitsKeys =
    let expected = [ "Spec.AES256"
                   , "Spec.ChaCha20"
                   , "Spec.Ed25519"
                   , "Spec.GCM"
                   , "Spec.Keccak.Permutation"
                   , "Spec.Keccak.SHA3"
                   , "Spec.Keccak.Sponge"
                   , "Spec.MLKEM768"
                   , "Spec.SHA256"
                   , "Spec.SHA512"
                   , "Spec.X25519"
                   ]
    in assertEq "moduleRlimits has correct key set"
        expected
        (Map.keys moduleRlimits)

testModuleRlimitsKeccakValue :: IO Bool
testModuleRlimitsKeccakValue =
    assertEq "moduleRlimits Keccak.Permutation == 50000"
        (Just 50000)
        (Map.lookup "Spec.Keccak.Permutation" moduleRlimits)

testModuleRlimitsHeavyValue :: IO Bool
testModuleRlimitsHeavyValue =
    let heavyMods = ["Spec.Ed25519", "Spec.X25519", "Spec.AES256", "Spec.GCM"]
        vals = map (\m -> Map.lookup m moduleRlimits) heavyMods
    in assertEq "moduleRlimits heavy crypto modules all have rlimit 20000"
        (replicate 4 (Just 20000))
        vals

------------------------------------------------------------------------
-- moduleTimeouts tests (M40.69: one module must not stall the gate)
------------------------------------------------------------------------

-- | Log file for the runBounded tests, inside the project's test temp dir.
boundedLog :: FilePath
boundedLog = "build/test-tmp/fstar-verify-bounded.log"

testModuleTimeoutsKnownHang :: IO Bool
testModuleTimeoutsKnownHang =
    assertEq "moduleTimeouts Spec.AES256KAT == 600 (M40.69 bound; M40.76: real run ~100 s)"
        (Just 600)
        (Map.lookup "Spec.AES256KAT" moduleTimeouts)

-- | M40.79: the GCM known-answer tests are the same kind of module as
-- [Spec.AES256KAT] (normalizer evaluations with the [FStar.Seq]
-- implementation exposed), so they get the same bound instead of the
-- one-hour default.
testModuleTimeoutsGCMKAT :: IO Bool
testModuleTimeoutsGCMKAT =
    assertEq "moduleTimeouts Spec.GCMKAT == 600 (M40.79; development run 130 s)"
        (Just 600)
        (Map.lookup "Spec.GCMKAT" moduleTimeouts)

-- | M40.87: the complete AES-256-GCM implementation module verifies cold
-- in 3476 s (M40.86), 3.5% under the one-hour default, and a cold run that
-- shared the build VM with other jobs overran the default with 509 of its
-- queries succeeded and none failed.  It gets a bound with headroom.
testModuleTimeoutsGCMImpl :: IO Bool
testModuleTimeoutsGCMImpl =
    assertEq "moduleTimeouts Impl.AES256GCM.GCM == 7200 (M40.87; cold run 3476 s)"
        (Just 7200)
        (Map.lookup "Impl.AES256GCM.GCM" moduleTimeouts)

testModuleTimeoutDefault :: IO Bool
testModuleTimeoutDefault =
    assertEq "moduleTimeoutSecs of an unlisted module == defaultModuleTimeout"
        defaultModuleTimeout
        (moduleTimeoutSecs "Spec.SHA256")

testResultLabelTimedOut :: IO Bool
testResultLabelTimedOut =
    assertEq "resultLabel TimedOut"
        "[TIMEOUT]"
        (resultLabel (TimedOut "Spec.X" 600))

testSummaryTimedOutCountedAsFailed :: IO Bool
testSummaryTimedOutCountedAsFailed =
    let results = [ Passed "A", TimedOut "B" 600, Passed "C" ]
        s = verifySummary results
    in do
        r1 <- assertEq "verifySummary timedOut vsTotal"  3 (vsTotal s)
        r2 <- assertEq "verifySummary timedOut vsPassed" 2 (vsPassed s)
        r3 <- assertEq "verifySummary timedOut vsFailed" 1 (vsFailed s)
        pure (and [r1, r2, r3])

-- | The bound must stop a command that does not finish and report the
-- overrun as Nothing (the whole point of M40.69).
testRunBoundedStopsSlowCommand :: IO Bool
testRunBoundedStopsSlowCommand = do
    r <- runBounded 1 boundedLog "sh" ["-c", "sleep 30"]
    assertEq "runBounded stops a command that exceeds the bound"
        Nothing
        r

testRunBoundedExitCode :: IO Bool
testRunBoundedExitCode = do
    r <- runBounded 30 boundedLog "sh" ["-c", "exit 3"]
    assertEq "runBounded returns the exit code of the command"
        (Just (ExitFailure 3))
        r

-- | A command that cannot be started is a failure result, not an exception.
testRunBoundedMissingCommand :: IO Bool
testRunBoundedMissingCommand = do
    r <- runBounded 30 boundedLog "umbravox-no-such-tool-xyz" []
    assertEq "runBounded reports a command that cannot be started"
        (Just (ExitFailure 127))
        r

------------------------------------------------------------------------
-- countAssumes tests (M13.7.3)
------------------------------------------------------------------------

-- | Known assume count in Spec.Ed25519.fst at time of writing.
-- If someone adds a new assume to this file this test will fail before
-- the regression gate catches it at the aggregate level.
testCountAssumesKnownFile :: IO Bool
testCountAssumesKnownFile = do
    n <- countAssumes (fstarDir ++ "/Spec.Ed25519.fst")
    assertEq "countAssumes Spec.Ed25519 == 24" 24 n

testCountAssumesNonexistent :: IO Bool
testCountAssumesNonexistent = do
    n <- countAssumes (fstarDir ++ "/Spec.Nonexistent.fst")
    assertEq "countAssumes nonexistent file == 0" 0 n

-- | Proof regression gate (M13.7.3):
-- Total proof holes (assume + admit) must not exceed the baseline.
-- Goal: reduce to 0. Current: 127 (down from 221 original assumes).
assumeBaseline :: Int
assumeBaseline = 130

testAssumeRegressionGate :: IO Bool
testAssumeRegressionGate = do
    entries <- discoverModules fstarDir
    counts  <- mapM (\m -> countAssumes (fstarDir ++ "/" ++ m ++ ".fst")) entries
    let total = sum counts
    if total <= assumeBaseline
        then do
            putStrLn $ "  PASS: total assumes " ++ show total ++ " <= baseline " ++ show assumeBaseline
            pure True
        else do
            putStrLn $ "  FAIL: total assumes " ++ show total ++ " exceeds baseline " ++ show assumeBaseline
                    ++ " (regression: new assume added)"
            pure False

------------------------------------------------------------------------
-- generateCoverageReport tests (M13.7.4)
------------------------------------------------------------------------

testCoverageReportNonEmpty :: IO Bool
testCoverageReportNonEmpty = do
    report <- generateCoverageReport fstarDir
    if not (null report)
        then do
            putStrLn "  PASS: generateCoverageReport returns non-empty report"
            pure True
        else do
            putStrLn "  FAIL: generateCoverageReport returned empty string"
            pure False

testCoverageReportContainsTotal :: IO Bool
testCoverageReportContainsTotal = do
    report <- generateCoverageReport fstarDir
    if "TOTAL" `isInfixOf` report
        then do
            putStrLn "  PASS: coverage report contains TOTAL row"
            pure True
        else do
            putStrLn "  FAIL: coverage report missing TOTAL row"
            pure False
  where
    isInfixOf needle haystack =
        any (needle `isPrefixOf'`) (tails'' haystack)
    isPrefixOf' [] _ = True
    isPrefixOf' _ [] = False
    isPrefixOf' (p:ps) (s:ss) = p == s && isPrefixOf' ps ss
    tails'' [] = [[]]
    tails'' xs@(_:rest) = xs : tails'' rest

-- | A run reports its modules in the order given, a failure does not stop
-- it, and every module's log is copied, also a failing module's.
testRunVerificationKeepsOrderAndLogs :: IO Bool
testRunVerificationKeepsOrderAndLogs = do
    let root = "build/test-tmp/fstar-logdir-test"
        spec = root </> "spec"
        out = root </> "mirror"
    removePathForcibly root
    createDirectoryIfMissing True spec
    mapM_ (\m -> writeFile (spec </> moduleToFile m) "x") ["Spec.B", "Spec.A"]
    let cfg = (defaultConfig spec) { vcFstarExe = "false", vcFlags = [], vcLogDir = Just out }
    s <- runVerification cfg ["Spec.B", "Spec.Missing", "Spec.A"]
    logB <- doesFileExist (out </> "fstar-verify-Spec_B.log")
    logA <- doesFileExist (out </> "fstar-verify-Spec_A.log")
    r1 <- assertEq "runVerification order"
        ["Spec.B", "Spec.Missing", "Spec.A"] (map resultModule (vsResults s))
    r2 <- assertEq "runVerification failures" 3 (vsFailed s)
    r3 <- assertEq "runVerification logs copied" (True, True) (logB, logA)
    removePathForcibly root
    pure (and [r1, r2, r3])
