-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStrLn, stderr)
import UmbraVox.Runtime.Headless (parseHeadlessArgs, runHeadlessNode)

main :: IO ()
main = do
    args <- getArgs
    case parseHeadlessArgs args of
        Left err -> do
            hPutStrLn stderr ("umbravox-headless: " ++ err)
            hPutStrLn stderr ("usage: umbravox-headless [--port N] [--agent-id N] "
                              ++ "[--timeout SECONDS] [--scenario listen|exchange]")
            exitWith (ExitFailure 64)
        Right cfg -> exitWith =<< runHeadlessNode cfg
