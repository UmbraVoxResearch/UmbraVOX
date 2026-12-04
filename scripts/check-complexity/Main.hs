-- SPDX-License-Identifier: Apache-2.0
-- | Cyclomatic-complexity gate for project Haskell sources.
--
-- With no arguments every Haskell file under the project roots is checked
-- against the project ceiling; with @<file.hs> <max_complexity>@ a single
-- file is checked.  Exits non-zero if any top-level function exceeds the
-- ceiling.
--
-- Finding:     M40.62 — the gate ran @cabal run check-complexity@ with no
--              arguments, which only ever printed the usage line and exited
--              1, so the complexity gate could not pass and never measured
--              anything.
-- Fix:         no-argument form scans the project roots.
module Main (main) where

import Data.List (isPrefixOf, sort)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeExtension, (</>))
import UmbraVox.Tools.Complexity (Violation(..), measureComplexityFile)

-- | Roots scanned when no file is given: all project Haskell sources.
defaultRoots :: [FilePath]
defaultRoots = ["src", "app", "test", "scripts"]

-- | Project-wide cyclomatic complexity ceiling.
defaultMaxComplexity :: Int
defaultMaxComplexity = 8

main :: IO ()
main = do
    args <- getArgs
    case args of
        [] -> checkRoots defaultMaxComplexity defaultRoots
        [filepath, maxStr] -> checkFile (read maxStr :: Int) filepath
        _ -> do
            prog <- getProgName
            putStrLn $ "Usage: " ++ prog ++ " [<file.hs> <max_complexity>]"
            putStrLn "       (no arguments: check every project Haskell file)"
            exitFailure

-- | Check one file; print each violating function.
checkFile :: Int -> FilePath -> IO ()
checkFile maxCC filepath = do
    violations <- measureComplexityFile maxCC filepath
    mapM_ (printViolation filepath maxCC) violations
    if null violations then exitSuccess else exitFailure

-- | Check every Haskell source under the roots.
checkRoots :: Int -> [FilePath] -> IO ()
checkRoots maxCC roots = do
    files <- concat <$> mapM haskellSources roots
    results <- mapM (\f -> (,) f <$> measureComplexityFile maxCC f) files
    let failing = [(f, vs) | (f, vs) <- results, not (null vs)]
        count = sum (map (length . snd) failing)
    putStrLn ("Checked " ++ show (length files) ++ " Haskell files (max complexity "
              ++ show maxCC ++ ").")
    mapM_ (uncurry reportFile) failing
    if null failing
        then putStrLn "OK: no function exceeds the ceiling." >> exitSuccess
        else putStrLn (show count ++ " function(s) in " ++ show (length failing)
                       ++ " file(s) exceed the ceiling.") >> exitFailure
  where
    reportFile filepath = mapM_ (printViolation filepath maxCC)

-- | Sorted list of @.hs@ files below a directory (hidden entries skipped).
haskellSources :: FilePath -> IO [FilePath]
haskellSources root = do
    isDir <- doesDirectoryExist root
    if not isDir
        then pure []
        else do
            entries <- listDirectory root
            paths <- mapM descend (sort entries)
            pure (concat paths)
  where
    descend entry
        | "." `isPrefixOf` entry = pure []
        | otherwise = do
            let path = root </> entry
            isDir <- doesDirectoryExist path
            if isDir then haskellSources path else pure [path | takeExtension path == ".hs"]

printViolation :: FilePath -> Int -> Violation -> IO ()
printViolation filepath maxCC (Violation name line cc) =
    putStrLn $ "  COMPLEXITY: " ++ filepath ++ ":"
        ++ show line ++ " " ++ name ++ "() = "
        ++ show cc ++ " (max " ++ show maxCC ++ ")"
