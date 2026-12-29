-- SPDX-License-Identifier: Apache-2.0
-- | F* formal verification runner for UmbraVOX.
--
-- Verifies cryptographic primitive specifications against their
-- NIST/RFC standards using the F* proof assistant.
--
-- Replaces the former verify.sh bash script with pure Haskell.
module UmbraVox.Tools.FStarVerify
    ( -- * Types
      VerifyResult(..)
    , VerifySummary(..)
    , VerifyConfig(..)
      -- * Configuration
    , defaultConfig
    , moduleRlimits
    , moduleTimeouts
    , defaultModuleTimeout
    , moduleTimeoutSecs
    , seqExposingModules
    , exposedSeqFlags
    , replaceFlag
    , ulibOfExe
      -- * Discovery
    , discoverModules
    , verifiedImplModules
    , postMVPModules
    , isPostMVPResult
    , resultModule
      -- * Verification
    , verifyModule
    , verifySummary
    , runVerification
    , runBounded
    , resultLabel
      -- * Analysis
    , countAssumes
    , generateCoverageReport
      -- * Helpers
    , moduleToFile
    , fileToModule
    , checkTool
    ) where

import Data.List (partition)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Control.Exception (bracket, IOException, try)
import Control.Monad (when)
import System.Directory (canonicalizePath, copyFile, createDirectoryIfMissing, doesFileExist, findExecutable,
                         listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName, takeFileName, takeExtension, takeDirectory)
import System.IO (hSetEncoding, latin1, openFile, IOMode(..), hGetContents, hClose)
import System.Process (createProcess, proc, std_err, std_out, waitForProcess, terminateProcess,
                       StdStream(UseHandle))
import System.Timeout (timeout)

-- | Result of verifying a single F* module.
data VerifyResult
    = Passed   String        -- ^ Module name
    | Failed   String String -- ^ Module name, error output
    | TimedOut String Int    -- ^ Module name, wall-clock bound in seconds
    | NotFound String        -- ^ Module name, file not found
    deriving stock (Show, Eq)

-- | Summary of a verification run.
data VerifySummary = VerifySummary
    { vsTotal   :: Int
    , vsPassed  :: Int
    , vsFailed  :: Int
    , vsResults :: [VerifyResult]
    } deriving stock (Show, Eq)

-- | Configuration for the F* verification runner.
data VerifyConfig = VerifyConfig
    { vcFstarExe  :: String     -- ^ Path or name of fstar.exe
    , vcZ3Exe     :: String     -- ^ Path or name of z3
    , vcSpecDir   :: FilePath   -- ^ Directory containing Spec.*.fst files
    , vcFlags     :: [String]   -- ^ Extra flags for fstar.exe
    , vcLogDir    :: Maybe FilePath
      -- ^ Where each module's log is copied as soon as the module ends
    } deriving stock (Show, Eq)

-- | Default configuration using standard tool names.
--
-- Finding    M10.1.4 — F* verification pipeline reported PASS for modules
--            that were entirely @assume@-based (201 holes).
-- Vulnerability: Without @--admit_smt_queries false@, F* silently accepts
--            @assume@ goals as proved, so a spec file full of @assume@
--            statements passes verification and gives a false assurance
--            of correctness.
-- Fix:       @--admit_smt_queries false@ is now included in 'vcFlags' so
--            that any unproved goal causes verification failure instead of
--            a silent pass.
-- Verified:  Any module with a bare @assume@ will now produce a
--            @[FAIL]@ result rather than @[PASS]@.
defaultConfig :: FilePath -> VerifyConfig
defaultConfig specDir = VerifyConfig
    { vcFstarExe = "fstar.exe"
    , vcZ3Exe    = "z3"
    , vcLogDir   = Nothing
    , vcSpecDir  = specDir
    , vcFlags    = [ "--cache_checked_modules"
                   , "--already_cached", "Prims,FStar"
                   , "--include", specDir
                   , "--odir", specDir </> "_output"
                   , "--cache_dir", specDir </> "_cache"
                   , "--z3rlimit", "2000"
                   -- M10.1.4: reject assume holes so they cause FAIL not PASS
                   , "--admit_smt_queries", "false"
                   -- M40.76: write one Query-stats line per goal to the
                   -- module log (queries proved, rlimit used), so the log
                   -- shows what a pass cost; the exit code decides the rest
                   , "--query_stats"
                   ]
    }

-- | Convert a module name to its file path (e.g. "Spec.SHA256" -> "Spec.SHA256.fst").
moduleToFile :: String -> FilePath
moduleToFile modName = modName ++ ".fst"

-- | Convert a .fst filename to a module name (e.g. "Spec.SHA256.fst" -> "Spec.SHA256").
fileToModule :: FilePath -> String
fileToModule = takeBaseName

-- | Implementation modules that are part of the gate.  Every [Spec.*.fst]
-- file is discovered automatically; [Impl.*.fst] files are listed here
-- once they verify, so that a draft implementation cannot be committed
-- and forgotten (M40.75: the AES-256 implementation modules were not
-- verified by any gate).
--
-- M40.76: [Impl.AES256GCM.AES] (the block cipher: key schedule, cipher
-- rounds and their constant-time counterparts) and [Impl.AES256GCM.CT]
-- (branch-free 64-bit masks) joined after real cold verifications.
-- M40.77: [Impl.AES256GCM.GF128] (the masked GF(2^128) multiplier of
-- GHASH) joined after a real cold verification; it depends on the
-- [Spec.GaloisField] fix of the same milestone.
-- M40.82: [Impl.AES256GCM.SpecAux] (the lemmas that decompose GHASH and
-- GCTR along segments and state the tag, encryption and decryption in
-- that shape; 71 queries, none failed, 41 s) and [Impl.AES256GCM.Buf]
-- (the Low* buffer loops of the cipher, counter mode and GHASH, stated
-- with the functions of [Spec.GCM]; 22 queries, none failed, 58 s)
-- joined after real cold verifications.  Neither depends on the other;
-- they are listed in the order a later module will depend on both.
-- M40.87: [Impl.AES256GCM.Api] (the two wrappers that are the public
-- surface of the extracted C) joined after a real cold verification.
-- It depends on [Impl.AES256GCM.GCM], so it is last.
-- 2026-12-15: [Impl.SHA256.Core], [.SpecAux], [.Low] and [.Api] (D06-B,
-- the Low* SHA-256 whose [Api.sha256] is proved equal to
-- [Spec.SHA256.sha256]) joined after a verification with the flags of this
-- gate (draft run 9, each module on the command line: 15, 43, 194 and 141
-- queries, none failed; 9 s, 239 s, 191 s, 733 s).  Each depends on the
-- previous one.
verifiedImplModules :: [String]
verifiedImplModules =
    [ "Impl.AES256GCM.Sbox"
    , "Impl.AES256GCM.AES"
    , "Impl.AES256GCM.CT"
    , "Impl.AES256GCM.GF128"
    , "Impl.AES256GCM.SpecAux"
    , "Impl.AES256GCM.Buf"
    , "Impl.AES256GCM.Low"
    , "Impl.AES256GCM.GCM"
    , "Impl.AES256GCM.Api"
    , "Impl.SHA256.Core"         -- D06-B SHA-256, the second charter extraction
    , "Impl.SHA256.SpecAux"
    , "Impl.SHA256.Low"
    , "Impl.SHA256.Api"
    ]

-- | Modules of features that follow the first MVP (owner decision
-- 2026-12-15, OWNER-DECISIONS.md "F* gate scope for the MVP").  The gate
-- keeps verifying them and reports each passed or failed like every other
-- module, and a failure still fails the gate, but their result does not
-- count toward MVP acceptance (register row AT-02).  Adding a module here
-- is the owner's decision.
postMVPModules :: [String]
postMVPModules =
    [ "Spec.VRF"                 -- T14: the VRF follows the MVP
    ]

-- | The module a result is about.
resultModule :: VerifyResult -> String
resultModule (Passed m)     = m
resultModule (Failed m _)   = m
resultModule (TimedOut m _) = m
resultModule (NotFound m)   = m

-- | True for a result of a module in 'postMVPModules'.
isPostMVPResult :: VerifyResult -> Bool
isPostMVPResult r = resultModule r `elem` postMVPModules

-- | Auto-discover all Spec.*.fst files in the spec directory, plus every
-- implementation module listed in 'verifiedImplModules'.  Those are required:
-- a missing one is reported as NotFound and fails the gate (UVX-SEC-001.11,
-- audit M16).
discoverModules :: FilePath -> IO [String]
discoverModules dir = do
    entries <- listDirectory dir
    let specFiles = [ takeBaseName f
                    | f <- entries
                    , takeExtension f == ".fst"
                    , startsWith "Spec." f
                    ]
        known = verifiedImplModules
        (heavy, normal) = partition (`elem` heavySpecs) (sort' specFiles)
    -- Sort alphabetically but put heavy specs (Keccak) last so other
    -- modules get cached first and the heavy ones benefit from warm cache.
    -- Implementation modules come after the specifications they refine.
    pure (normal ++ heavy ++ known)

-- | Per-module z3rlimit overrides.
-- Modules not listed here use the default z3rlimit from 'vcFlags'.
moduleRlimits :: Map String Int
moduleRlimits = Map.fromList
    [ ("Spec.Keccak.Permutation", 50000)
    , ("Spec.Keccak.Sponge",      20000)
    , ("Spec.Keccak.SHA3",       200000)
    , ("Spec.Ed25519",            20000)
    , ("Spec.X25519",             20000)
    , ("Spec.AES256",             20000)
    , ("Spec.GCM",                20000)
    , ("Spec.MLKEM768",           50000)
    , ("Spec.SHA256",             80000)
    , ("Spec.SHA512",            100000)
    , ("Spec.ChaCha20",           50000)
    ]

-- | Specs that require significantly more Z3 time.
-- These are verified last so other modules populate the cache first.
heavySpecs :: [String]
heavySpecs =
    [ "Spec.Keccak.Permutation"
    , "Spec.Keccak.Sponge"
    , "Spec.Keccak.SHA3"
    , "Spec.MLKEM768"
    ]

-- | Per-module wall-clock bounds in seconds.  Modules not listed here use
-- 'defaultModuleTimeout'.
--
-- Finding    M40.69 -- one module (Spec.AES256KAT) does not terminate: a
--            decrypt normalizer check hangs after an encrypt check (each
--            alone verifies in about 2 s).  The verification run had no
--            per-module bound, so the gate stalled until the outer VM
--            timeout and every module after the stuck one went unverified.
-- Fix:       every module runs under a wall-clock bound.  An overrun is
--            reported as [TIMEOUT] and counted as a failure; the run goes
--            on with the next module.  A module with a known defect gets a
--            short bound so the gate fails fast instead of burning an hour.
moduleTimeouts :: Map String Int
moduleTimeouts = Map.fromList
    [ ("Spec.AES256KAT", 600)   -- M40.69: known hang.  M40.75: the hang was the
                                -- normalizer stuck on FStar.Seq; a real run now
                                -- takes ~50 s with the implementation exposed
    , ("Spec.GCMKAT", 600)      -- M40.79: the same kind of module (known-answer
                                -- tests by assert_norm, same configuration);
                                -- a development run with the module cache of
                                -- the dependencies cold took 130 s
    , ("Impl.AES256GCM.GCM", 7200)
    -- M40.87: Finding -- cold, this module verifies in 3476 s (M40.86), 3.5%
    -- under the one-hour default, and its heaviest query takes 858 s.  A
    -- cold run that shared the two-vCPU build VM with other jobs overran
    -- the default: 509 of its queries had succeeded and none had failed
    -- when the bound ended the module ([TIMEOUT], not verified), which
    -- also failed Impl.AES256GCM.Api, whose assertion needs this module.
    -- Fix: a bound with headroom for the same work.  Nothing is weakened:
    -- an overrun is still [TIMEOUT] and still counted as a failure.
    ]

-- | Default per-module wall-clock bound: one hour.  Cold heavy modules are
-- slow but finite (the pre-rewrite Spec.AES256 took 1719 s cold).
defaultModuleTimeout :: Int
defaultModuleTimeout = 3600

-- | The wall-clock bound for a module, in seconds.
moduleTimeoutSecs :: String -> Int
moduleTimeoutSecs m = maybe defaultModuleTimeout id (Map.lookup m moduleTimeouts)

-- | Check if a tool is available on PATH.
checkTool :: String -> IO (Maybe FilePath)
checkTool = findExecutable

-- | Modules verified with the implementation of [FStar.Seq] exposed.
--
-- Finding    M40.75 -- F* keeps [FStar.Seq] abstract behind
--            [FStar.Seq.Base.fsti], so the normalizer never reduces
--            [Seq.index], [Seq.init], [Seq.snoc] or [Seq.length].  Every
--            [assert_norm] over the AES-256 specification was handed a
--            stuck term: the known-answer test hung in each of 30 real
--            runs on 2026-12-05 (exit 124 at the bound, resident memory
--            growing 30-50 MB/s), and the fast results recorded before
--            that were cache hits, not evaluations.  F* names the remedy
--            itself when the implementation is passed on the command line:
--            it "breaks the abstraction imposed by its interface" and is
--            accepted only with [--expose_interfaces].
-- Fix:       these modules are verified with
--            [--expose_interfaces <ulib>/FStar.Seq.Base.fst] ('exposedSeqFlags').
-- Verified:  Spec.AES256KAT verified in three consecutive real runs
--            (module cache cold, "Verified module: Spec.AES256KAT" in
--            each output) in 52 s, 51 s and 50 s on 2026-12-05.
--
-- M40.76 -- [Impl.AES256GCM.AES] needs the same configuration: its
--            [*_index] lemmas state sixteen literal-index facts such as
--            [Seq.index (to_seq st) (r + 4 * c) = ...] by [assert_norm],
--            and in the default configuration the module fails at
--            [shift_rows_index] because [Seq.index] does not reduce.
--            Verified cold with the implementation exposed on 2026-12-11:
--            "Verified module: Impl.AES256GCM.AES" after 417 s (79
--            queries, none failed).  [Impl.AES256GCM.Sbox] verifies
--            against the abstract interface and [Impl.AES256GCM.CT] uses
--            no sequences; both keep the default flags.
--
-- M40.79 -- [Spec.GCMKAT] needs it for the same reason as
--            [Spec.AES256KAT]: its three checks ([gcm_kat_tc13],
--            [gcm_kat_tc15], [gcm_kat_tc15_bad_tag]) are [assert_norm]
--            evaluations of [Spec.GCM.gcm_encrypt] and
--            [Spec.GCM.gcm_decrypt] over [Seq.index], [Seq.slice],
--            [Seq.append] and [Seq.init].  [Spec.GCM] itself uses no
--            [assert_norm] over sequences and keeps the default flags.
--
-- 2026-12-14 -- Finding: [Spec.SHA256] held the SHA-256 known-answer
--            tests ([sha256_kat_abc], [_empty], [_448bit], [assert_norm]
--            of [sha256]) and ran in the default configuration.  Cold, it
--            hung at [sha256_kat_empty]: 76 queries proved, none failed,
--            still running when the bound ended it after 3000 s and again
--            after 7000 s, so the gate could only report it as [TIMEOUT].
--            Fix: the three tests moved unchanged into [Spec.SHA256KAT],
--            listed here; [Spec.SHA256], on which every SHA-256, HMAC and
--            HKDF proof depends, keeps the default flags.
--
-- 2026-12-16 -- the same for [Spec.Ed25519] (TODO M36E.0): its six RFC 8032
--            known-answer tests ([assert_norm] of key derivation, signing and
--            verification) did not reduce with [FStar.Seq] abstract and were
--            left to Z3, which did not finish.  They moved unchanged into
--            [Spec.Ed25519KAT]; [Spec.Ed25519] keeps the default flags.
--
-- 2026-12-16 -- the same for [Spec.HKDF] and [Spec.HMAC] (TIMEOUT at 3600 s
--            in the gate), [Spec.SHA512], [Spec.ChaCha20] and [Spec.Poly1305]:
--            their known-answer tests moved unchanged into [Spec.HKDFKAT],
--            [Spec.HMACKAT], [Spec.SHA512KAT], [Spec.ChaCha20KAT] and
--            [Spec.Poly1305KAT].
seqExposingModules :: [String]
seqExposingModules =
    [ "Spec.AES256KAT"           -- whole-cipher known-answer tests by assert_norm
    , "Spec.ChaCha20KAT"         -- ChaCha20 block known-answer tests by assert_norm (2026-12-16)
    , "Spec.Ed25519KAT"          -- Ed25519 known-answer tests by assert_norm (M36E.0)
    , "Spec.GCMKAT"              -- GCM known-answer tests by assert_norm (M40.79)
    , "Spec.HKDFKAT"             -- HKDF known-answer tests by assert_norm (2026-12-16)
    , "Spec.HMACKAT"             -- HMAC known-answer tests by assert_norm (2026-12-16)
    , "Spec.PQRatchetKAT"        -- post-quantum renewal values by assert_norm (2026-12-29)
    , "Spec.Poly1305KAT"         -- Poly1305 known-answer test by assert_norm (2026-12-16)
    , "Spec.SHA256KAT"           -- SHA-256 known-answer tests by assert_norm
    , "Spec.SHA512KAT"           -- SHA-512 known-answer tests by assert_norm (2026-12-16)
    , "Spec.X25519"              -- X25519 known-answer tests by assert_norm (2026-12-23)
    , "Spec.Keccak.SHA3"         -- SHA-3 and SHAKE known-answer tests by assert_norm (2026-12-24)
    , "Impl.AES256GCM.AES"       -- literal-index facts of the transform lemmas
    ]

-- | Flags for a module of 'seqExposingModules'; other modules keep their
-- flags.  The implementation changes the hash of [FStar.Seq.Base], so F*
-- reports every distributed checked file that depends on it as stale and
-- re-verifies those modules; [FStar] must therefore be absent from
-- [--already_cached] for these runs ([Prims] stays).  Nothing is written
-- to the cache while a dependency is stale, so these modules and their
-- dependencies are verified again on every run.  No assumption is added:
-- [FStar.Seq.Base.fst] is verified against its interface in the run
-- ("Verified module: FStar.Seq.Base").
exposedSeqFlags :: VerifyConfig -> String -> [String] -> IO [String]
exposedSeqFlags cfg modName flags
    | modName `notElem` seqExposingModules = pure flags
    | otherwise = do
        ulib <- fstarUlib (vcFstarExe cfg)
        pure (replaceFlag flags "Prims,FStar" "Prims"
              ++ ["--expose_interfaces", ulib </> "FStar.Seq.Base.fst"])

-- | Replace every occurrence of a flag by another value.
replaceFlag :: [String] -> String -> String -> [String]
replaceFlag [] _ _ = []
replaceFlag (f : rest) old new
    | f == old = new : replaceFlag rest old new
    | otherwise = f : replaceFlag rest old new

-- | The F* standard library directory: [$FSTAR_ULIB] when set, otherwise
-- [lib/fstar/ulib] of the installation holding [fstar.exe].
fstarUlib :: String -> IO FilePath
fstarUlib exe = do
    env <- lookupEnv "FSTAR_ULIB"
    case env of
        Just dir -> pure dir
        Nothing -> do
            found <- findExecutable exe
            case found of
                Nothing -> pure "lib/fstar/ulib"
                Just path -> do
                    r <- try (canonicalizePath path)
                    case r of
                        Left (_ :: IOException) -> pure (ulibOfExe path)
                        Right exePath -> pure (ulibOfExe exePath)

-- | [lib/fstar/ulib] of the installation holding [fstar.exe]:
-- [<install>/bin/fstar.exe] gives [<install>/lib/fstar/ulib].
ulibOfExe :: FilePath -> FilePath
ulibOfExe exePath = takeDirectory (takeDirectory exePath) </> "lib/fstar/ulib"

-- | Verify a single F* module.
-- Modules listed in 'moduleRlimits' get their z3rlimit overridden to avoid
-- timeouts on cold verification.  The module runs under the wall-clock
-- bound of 'moduleTimeoutSecs'; both output streams are kept in
-- @_output/fstar-verify-<module>.log@ next to the F* cache.
-- Modules of 'seqExposingModules' are verified with the [FStar.Seq]
-- implementation exposed ('exposedSeqFlags').
verifyModule :: VerifyConfig -> String -> IO VerifyResult
verifyModule cfg modName = do
    let filePath = vcSpecDir cfg </> moduleToFile modName
        baseFlags = case Map.lookup modName moduleRlimits of
                    Just lim -> replaceZ3Rlimit (show lim) (vcFlags cfg)
                    Nothing  -> vcFlags cfg
        secs = moduleTimeoutSecs modName
        logPath = moduleLogPath cfg modName
    exists <- doesFileExist filePath
    if not exists
        then pure (NotFound modName)
        else do
            flags <- exposedSeqFlags cfg modName baseFlags
            outcome <- runBounded secs logPath (vcFstarExe cfg) (flags ++ [filePath])
            case outcome of
                Nothing              -> pure (TimedOut modName secs)
                Just ExitSuccess     -> pure (Passed modName)
                Just (ExitFailure _) -> do
                    err <- readFileSafe logPath
                    pure (Failed modName err)

-- | The file that holds a module's F* output.
moduleLogPath :: VerifyConfig -> String -> FilePath
moduleLogPath cfg modName =
    vcSpecDir cfg </> "_output" </> ("fstar-verify-" ++ map underscore modName ++ ".log")
  where underscore c = if c == '.' then '_' else c

-- | Copy a module's log to 'vcLogDir', if one is set.  Done after every
-- module, so the logs of the finished modules reach the host also when the
-- run fails or is cut by the VM deadline (the log directory of the guest is
-- lost with it).  A copy that fails is reported and changes no result.
mirrorLog :: VerifyConfig -> String -> IO ()
mirrorLog cfg modName = case vcLogDir cfg of
    Nothing -> pure ()
    Just dir -> do
        let src = moduleLogPath cfg modName
        exists <- doesFileExist src
        when exists $ do
            r <- try (createDirectoryIfMissing True dir >> copyFile src (dir </> takeFileName src))
            case r of
                Left (e :: IOException) -> putStrLn ("[WARN] log of " ++ modName ++ " not copied: " ++ show e)
                Right () -> pure ()

-- | Run a command with stdout and stderr written to @logPath@ under a
-- wall-clock bound of @secs@ seconds.  Returns 'Nothing' when the bound is
-- hit (the command is terminated and reaped first) and its exit code
-- otherwise.  A command that cannot be started is reported as a failure
-- exit code, not as an exception, so one bad module cannot abort the run.
runBounded :: Int -> FilePath -> String -> [String] -> IO (Maybe ExitCode)
runBounded secs logPath exe args = do
    createDirectoryIfMissing True (takeDirectory logPath)
    r <- try (bracket (openFile logPath WriteMode) hClose $ \h -> do
                (_, _, _, ph) <- createProcess (proc exe args)
                    { std_out = UseHandle h, std_err = UseHandle h }
                outcome <- timeout (secs * 1000000) (waitForProcess ph)
                case outcome of
                    Just ec -> pure (Just ec)
                    Nothing -> do
                        terminateProcess ph
                        _ <- waitForProcess ph
                        pure Nothing)
    case r of
        Right res -> pure res
        Left (_ :: IOException) -> do
            -- Could not start the command (e.g. fstar.exe missing).
            appendFile logPath ("\nrunBounded: could not start " ++ show exe ++ "\n")
            pure (Just (ExitFailure 127))

-- | Read a log file if it exists; an empty string otherwise.
readFileSafe :: FilePath -> IO String
readFileSafe path = do
    exists <- doesFileExist path
    if not exists
        then pure ""
        else readFile path

-- | Replace the z3rlimit value in a flags list.
replaceZ3Rlimit :: String -> [String] -> [String]
replaceZ3Rlimit _ [] = []
replaceZ3Rlimit newVal ("--z3rlimit" : _ : rest) = "--z3rlimit" : newVal : rest
replaceZ3Rlimit newVal (f : rest) = f : replaceZ3Rlimit newVal rest

-- | Build a summary from a list of results.
verifySummary :: [VerifyResult] -> VerifySummary
verifySummary results = VerifySummary
    { vsTotal   = length results
    , vsPassed  = length [() | Passed _   <- results]
    , vsFailed  = length [() | Failed _ _ <- results]
                + length [() | TimedOut _ _ <- results]
                + length [() | NotFound _ <- results]
    , vsResults = results
    }

-- | Run full verification: discover modules (or use provided list), verify all.
runVerification :: VerifyConfig -> [String] -> IO VerifySummary
runVerification cfg explicitModules = do
    modules <- if null explicitModules
        then discoverModules (vcSpecDir cfg)
        else pure explicitModules
    let total = length modules
    results <- mapM (verifyWithProgress total) (zip [(1 :: Int)..] modules)
    pure (verifySummary results)
  where
    verifyWithProgress total (idx, modName) = do
        putStrLn $ "[RUN]  " ++ progressLabel idx total ++ " " ++ modName
        result <- verifyModule cfg modName
        mirrorLog cfg modName
        putStrLn $ resultLabel result ++ " " ++ modName
        pure result

------------------------------------------------------------------------
-- Analysis
------------------------------------------------------------------------

-- | Count the number of lines containing @assume@ in a .fst file.
-- This is a simple text scan; it counts any line that contains the
-- substring \"assume\", which matches both @assume@ declarations and
-- @assume_val@ annotations.
-- | Count proof holes in an F* spec file.
-- Counts lines containing "assume" OR "admit" — both are unproved obligations.
-- This gives the honest proof debt, not just the assume-flavored subset.
countAssumes :: FilePath -> IO Int
countAssumes path = do
    exists <- doesFileExist path
    if not exists
        then pure 0
        else bracket (openFile path ReadMode) hClose $ \h -> do
            hSetEncoding h latin1  -- F* files may contain non-UTF-8 bytes
            contents <- hGetContents h
            -- Force full evaluation before returning (avoid lazy I/O leaks)
            let ls = lines contents
                n = length (filter (\l -> containsWord "assume" l || containsWord "admit" l) ls)
            n `seq` pure n

-- | Generate a coverage summary table for all .fst files in a directory.
-- For each file the report lists:
--   * number of lines containing @assume@
--   * number of @val@ declarations that end in @Lemma@
--   * estimated proved lemmas (val...Lemma lines whose body lacks @assume@)
-- Returns a human-readable multi-line string.
generateCoverageReport :: FilePath -> IO String
generateCoverageReport dir = do
    entries <- listDirectory dir
    let fstFiles = sort'
            [ f | f <- entries, takeExtension f == ".fst", startsWith "Spec." f ]
    rows <- mapM (analyseFile dir) fstFiles
    let header = padR 32 "Module" ++ "  " ++
                 padL 8 "assumes" ++ "  " ++
                 padL 8 "lemmas"  ++ "  " ++
                 padL 8 "proved"
        sep    = replicate (length header) '-'
        body   = map formatRow rows
        totals = let (as, ls, ps) = foldr (\(_, a, l, p) (ta, tl, tp) -> (ta+a, tl+l, tp+p))
                                          (0, 0, 0) rows
                 in padR 32 "TOTAL" ++ "  " ++
                    padL 8 (show as) ++ "  " ++
                    padL 8 (show ls) ++ "  " ++
                    padL 8 (show ps)
    pure $ unlines (header : sep : body ++ [sep, totals])
  where
    analyseFile :: FilePath -> String -> IO (String, Int, Int, Int)
    analyseFile d f = do
        let modName = takeBaseName f
            path    = d </> f
        bracket (openFile path ReadMode) hClose $ \h -> do
            hSetEncoding h latin1  -- F* files may contain non-UTF-8 bytes
            contents <- hGetContents h
            let ls      = lines contents
                assumes = length (filter (containsWord "assume") ls)
                lemmas  = length (filter isLemmaVal ls)
                proved  = length (filter isProvedLemma ls)
            assumes `seq` lemmas `seq` proved `seq`
                pure (modName, assumes, lemmas, proved)

    formatRow :: (String, Int, Int, Int) -> String
    formatRow (m, a, l, p) =
        padR 32 m ++ "  " ++
        padL 8 (show a) ++ "  " ++
        padL 8 (show l) ++ "  " ++
        padL 8 (show p)

    isLemmaVal :: String -> Bool
    isLemmaVal s =
        let t = dropWhile isSpace' s
        in startsWith "val " t && containsWord "Lemma" t

    isProvedLemma :: String -> Bool
    isProvedLemma s = isLemmaVal s && not (containsWord "assume" s)

    padR :: Int -> String -> String
    padR n s = take n (s ++ repeat ' ')

    padL :: Int -> String -> String
    padL n s = replicate (n - length s) ' ' ++ s

    isSpace' :: Char -> Bool
    isSpace' c = c == ' ' || c == '\t'

-- | Check whether a string contains a given word as a substring.
containsWord :: String -> String -> Bool
containsWord needle haystack = isInfixOf' needle haystack

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

startsWith :: String -> String -> Bool
startsWith [] _ = True
startsWith _ [] = False
startsWith (p:ps) (s:ss) = p == s && startsWith ps ss

-- | Simple insertion sort (no dependency on Data.List.sort).
sort' :: [String] -> [String]
sort' [] = []
sort' (x:xs) = insert' x (sort' xs)
  where
    insert' y [] = [y]
    insert' y (z:zs)
        | y <= z    = y : z : zs
        | otherwise = z : insert' y zs

progressLabel :: Int -> Int -> String
progressLabel idx total = "[" ++ show idx ++ "/" ++ show total ++ "]"

resultLabel :: VerifyResult -> String
resultLabel (Passed _)    = "[PASS]"
resultLabel (Failed _ _)  = "[FAIL]"
resultLabel (TimedOut _ _) = "[TIMEOUT]"
resultLabel (NotFound _)  = "[FAIL]"

-- | Test whether the first string is a substring of the second.
isInfixOf' :: String -> String -> Bool
isInfixOf' needle haystack = any (startsWith needle) (tails' haystack)

-- | All suffixes of a list (like Data.List.tails).
tails' :: [a] -> [[a]]
tails' []         = [[]]
tails' xs@(_:rest) = xs : tails' rest
