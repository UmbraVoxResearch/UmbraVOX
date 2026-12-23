module Main (main) where

import Data.List (isInfixOf, partition)
import System.Directory (doesDirectoryExist, findExecutable)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout, stderr)
import System.Process (readProcess)

import UmbraVox.Tools.FStarVerify

-- | Conditionally wrap text in an ANSI color escape sequence.
-- When the first argument is False (VM exec mode), returns the text
-- unchanged to prevent escape codes from corrupting the heredoc/status
-- path (M13.13.6).
esc :: Bool -> String -> String -> String
esc True  code text = code ++ text ++ "\x1b[0m"
esc False _    text = text

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    hSetBuffering stderr LineBuffering
    argv <- getArgs
    -- "--log-dir DIR": copy each module's log there when the module ends.
    let (logDir, args) = case argv of
            "--log-dir" : dir : rest -> (Just dir, rest)
            _ -> (Nothing, argv)
    specDir <- resolveSpecDir

    -- Detect VM exec mode: suppress ANSI color to prevent escape codes
    -- from being misinterpreted in the VM heredoc/exec path.
    mVM <- lookupEnv "UMBRAVOX_VM"
    let ansi = mVM /= Just "1"

    -- Build config from environment or defaults
    fstarExe <- maybe "fstar.exe" id <$> lookupEnv "FSTAR_EXE"
    z3Exe    <- maybe "z3"        id <$> lookupEnv "Z3_EXE"

    -- Auto-detect F* ulib path for standard library includes
    ulibFlags <- resolveUlibFlags ansi fstarExe

    let cfg = (defaultConfig specDir)
            { vcFstarExe = fstarExe
            , vcZ3Exe    = z3Exe
            , vcLogDir   = logDir
            , vcFlags    = vcFlags (defaultConfig specDir) ++ ulibFlags
            }

    -- Check prerequisites
    putStrLn "============================================"
    putStrLn "  UmbraVOX F* Formal Verification Suite"
    putStrLn "============================================"
    putStrLn ""

    mFstar <- checkTool (vcFstarExe cfg)
    case mFstar of
        Nothing -> do
            putStrLn $ esc ansi "\x1b[31m" "[FAIL]" ++ "  F* not found on PATH (looked for: " ++ vcFstarExe cfg ++ ")"
            exitFailure
        Just path -> putStrLn $ esc ansi "\x1b[34m" "[INFO]" ++ "  F* found: " ++ path

    mZ3 <- checkTool (vcZ3Exe cfg)
    case mZ3 of
        Nothing -> do
            putStrLn $ esc ansi "\x1b[31m" "[FAIL]" ++ "  Z3 not found on PATH (looked for: " ++ vcZ3Exe cfg ++ ")"
            exitFailure
        Just path -> putStrLn $ esc ansi "\x1b[34m" "[INFO]" ++ "  Z3 found: " ++ path

    putStrLn ""

    -- Run verification
    summary <- runVerification cfg args

    -- Print results
    mapM_ (printResult ansi) (vsResults summary)

    -- Print summary
    putStrLn "============================================"
    putStrLn "  Verification Summary"
    putStrLn "============================================"
    putStrLn ""
    putStrLn $ "  Total:  " ++ show (vsTotal summary)
    putStrLn $ "  Passed: " ++ esc ansi "\x1b[32m" (show (vsPassed summary))
    if vsFailed summary > 0
        then putStrLn $ "  Failed: " ++ esc ansi "\x1b[31m" (show (vsFailed summary))
        else putStrLn $ "  Failed: " ++ show (vsFailed summary)
    -- Owner decision 2026-12-15 ("F* gate scope for the MVP"): post-MVP
    -- modules are verified and reported, but do not count for the MVP; a
    -- failure of one still fails this gate.
    let (postMVP, mvp) = partition isPostMVPResult (vsResults summary)
        line label rs = putStrLn $ "  " ++ label ++ show (vsPassed s) ++ " passed, "
                ++ show (vsFailed s) ++ " failed" ++ names
          where s = verifySummary rs
                names = case [ resultModule r | r <- rs, not (isPassed r) ] of
                    [] -> ""
                    bad -> " (" ++ unwords bad ++ ")"
    line "MVP modules:      " mvp
    line "Post-MVP modules: " postMVP
    putStrLn "    (post-MVP: not counted for MVP acceptance; a failure still fails the gate)"
    putStrLn ""

    -- A gate that verified nothing has not passed (UVX-SEC-001.11, audit M16).
    if vsFailed summary > 0 || vsTotal summary == 0
        then do
            let verdict = if vsTotal summary == 0
                    then "No module was verified."
                    else "Some modules failed verification."
            putStrLn $ esc ansi "\x1b[31m" "[FAIL]" ++ "  " ++ verdict
            exitFailure
        else do
            putStrLn $ esc ansi "\x1b[32m" "[PASS]" ++ "  All modules verified successfully."
            exitSuccess

isPassed :: VerifyResult -> Bool
isPassed (Passed _) = True
isPassed _ = False

printResult :: Bool -> VerifyResult -> IO ()
printResult ansi (Passed name) =
    putStrLn $ esc ansi "\x1b[32m" "[PASS]" ++ "  " ++ name
printResult ansi (Failed name err) = do
    putStrLn $ esc ansi "\x1b[31m" "[FAIL]" ++ "  " ++ name
    mapM_ (putStrLn . ("        " ++)) (failureReport err)
    putStrLn $ "        (full output: _output/fstar-verify-"
        ++ map (\c -> if c == '.' then '_' else c) name ++ ".log in the F* directory)"
printResult ansi (NotFound name) =
    putStrLn $ esc ansi "\x1b[31m" "[FAIL]" ++ "  " ++ name ++ " -- file not found"
printResult ansi (TimedOut name secs) =
    putStrLn $ esc ansi "\x1b[31m" "[TIMEOUT]" ++ "  " ++ name
              ++ " -- exceeded its " ++ show secs
              ++ "s wall-clock bound (not verified)"

-- | The lines of a failed module's output that say why it failed.
--
-- Finding    2026-12-15 -- a [FAIL] printed only the first non-empty line
--            of F*'s output; for Spec.SHA256 that was a Z3 start-up message
--            ("Creating new z3proc ..."), so the reason for the failure
--            was not in the gate's output, and the per-module log stays
--            in the VM's workspace.
-- Fix:       print every F* error with the lines that follow it (up to
--            eight each, 80 lines in all); without an error line, the
--            last 20 non-empty lines (a crash or a killed process).
failureReport :: String -> [String]
failureReport err
    | null errs = lastN 20 nonEmpty
    | otherwise = take 80 errs
  where
    ls = map stripEnd (lines err)
    nonEmpty = filter (not . null) ls
    errs = concat [ take 8 (drop i ls) | (i, l) <- zip [0 ..] ls, isErrorLine l ]
    isErrorLine l = any (`isInfixOf` l) ["Error ", "(Error", "error:", "Fatal", "exception", "Unexpected"]
    lastN n xs = drop (length xs - n) xs
    stripEnd = reverse . dropWhile (`elem` (" \r" :: String)) . reverse

resolveSpecDir :: IO FilePath
resolveSpecDir = do
    mRoot <- lookupEnv "UMBRAVOX_ROOT"
    case mRoot of
        Just root -> pure (root ++ "/test/evidence/formal-proofs/fstar")
        Nothing -> fail "UMBRAVOX_ROOT is not set; run inside nix-shell"

-- | Resolve F* ulib include path from fstar.exe location or FSTAR_HOME.
-- Returns ["--include", "<ulib-path>"] if found, [] otherwise.
resolveUlibFlags :: Bool -> String -> IO [String]
resolveUlibFlags ansi fstarExe = do
    -- Try FSTAR_HOME first
    mHome <- lookupEnv "FSTAR_HOME"
    case mHome of
        Just home -> do
            let candidates = [ home </> "lib" </> "fstar" </> "ulib"
                             , home </> "ulib"
                             , home </> "share" </> "fstar" </> "ulib"
                             ]
            found <- findFirst candidates
            case found of
                Just ulib -> do
                    putStrLn $ esc ansi "\x1b[34m" "[INFO]" ++ "  F* ulib: " ++ ulib
                    pure ["--include", ulib]
                Nothing -> tryFromBinary fstarExe
        Nothing -> tryFromBinary fstarExe
  where
    tryFromBinary exe = do
        mPath <- findExecutable exe
        case mPath of
            Nothing -> pure []
            Just path -> do
                -- Resolve symlinks to find the real nix store path
                real <- readProcess "readlink" ["-f", path] ""
                let realDir = takeDirectory (strip' real)
                    home = takeDirectory realDir
                    candidates = [ home </> "lib" </> "fstar" </> "ulib"
                                 , home </> "ulib"
                                 , home </> "share" </> "fstar" </> "ulib"
                                 ]
                found <- findFirst candidates
                case found of
                    Just ulib -> do
                        putStrLn $ esc ansi "\x1b[34m" "[INFO]" ++ "  F* ulib: " ++ ulib
                        pure ["--include", ulib]
                    Nothing -> pure []

    findFirst [] = pure Nothing
    findFirst (d:ds) = do
        exists <- doesDirectoryExist d
        if exists then pure (Just d) else findFirst ds

    strip' = reverse . dropWhile (\c -> c == '\n' || c == '\r') . reverse
