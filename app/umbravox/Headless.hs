-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStrLn, stderr)
import UmbraVox.Runtime.Headless (headlessHelpRequested, headlessUsage, parseHeadlessArgs, runHeadlessNode)
import UmbraVox.App.Options (Options(optNotices), loadOptions, setOptions)

main :: IO ()
main = do
    args <- getArgs
    -- --help answers before anything is read: no configuration file, no
    -- store (R13).
    if headlessHelpRequested args
        then putStr headlessUsage
        else runHeadless args

-- | Read the configuration, then run the scenario the arguments name.
runHeadless :: [String] -> IO ()
runHeadless args = do
    -- The configuration file (DATA/config, if any); never environment
    -- variables (S2).  A bad or unsafe file stops the start.
    opts <- loadOptions True id
    case opts of
        Left e -> do
            hPutStrLn stderr ("umbravox-headless: configuration: " ++ e)
            exitWith (ExitFailure 2)
        Right o -> do
            mapM_ (hPutStrLn stderr . ("umbravox-headless: " ++)) (optNotices o)
            setOptions o
    case parseHeadlessArgs args of
        Left err -> do
            hPutStrLn stderr ("umbravox-headless: " ++ err)
            hPutStrLn stderr ("usage: umbravox-headless [--port N] [--agent-id N] "
                              ++ "[--timeout SECONDS] [--scenario listen|exchange]")
            exitWith (ExitFailure 64)
        Right cfg -> exitWith =<< runHeadlessNode cfg
