-- SPDX-License-Identifier: Apache-2.0
-- | Traffic encryption verification via pcap analysis.
--
-- Analyzes captured network traffic to verify that no plaintext
-- message content appears on UmbraVOX messaging ports.
--
-- Finding (M40.71b, 2026-12-15): every check passed when it could not run:
-- a missing evidence directory, no capture files, tcpdump missing or
-- failing, a capture without payload bytes and one without nonce candidates
-- all printed SKIP and counted as a pass, so "PASS" could mean nothing was
-- verified (AGENTS.md fail-closed rule, UVX-SEC-001).  Each of them now
-- fails with a FAIL line naming what was not verified.
module UmbraVox.Tools.PcapVerify
    ( verifyTrafficEncryption
    , analyzePcapFile
    , analyzeCiphertextEntropy
    , checkNonceUniqueness
    , analyzeAndCheckEntropy
    , checkAndReportNonces
    ) where

import Control.Exception (IOException, try)
import Data.Char (toLower)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeExtension)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- | Run tcpdump.  A tcpdump that cannot be started (absent from PATH)
-- raises an exception in 'readProcessWithExitCode'; it is reported as a
-- failed run, so every caller fails closed instead of aborting.
runTcpdump :: [String] -> IO (ExitCode, String, String)
runTcpdump args = do
    r <- try (readProcessWithExitCode "tcpdump" args "")
    pure $ case r of
        Left e -> (ExitFailure 127, "", show (e :: IOException))
        Right x -> x

------------------------------------------------------------------------
-- Forbidden plaintext strings
------------------------------------------------------------------------

defaultForbiddenStrings :: [String]
defaultForbiddenStrings =
    [ "hello"          -- common test message
    , "PING"           -- integration test probe
    , "UmbraVOX"       -- application name (should not be in wire protocol)
    , "BEGIN"           -- protocol framing (should be encrypted)
    , "password"        -- credential leak
    , "secret"          -- secret leak
    ]

------------------------------------------------------------------------
-- Main entry point
------------------------------------------------------------------------

-- | Verify that no plaintext leaks appear in captured pcap files.
-- Looks for pcap files under @build/evidence/@.
-- Also runs entropy analysis and nonce uniqueness checks.
verifyTrafficEncryption :: IO ExitCode
verifyTrafficEncryption = do
    let evidenceDir = "build" </> "evidence"
    exists <- doesDirectoryExist evidenceDir
    if not exists
        then do
            hPutStrLn stderr "[PCAP] FAIL: evidence directory build/evidence not found (nothing verified)"
            pure (ExitFailure 1)
        else do
            entries <- listDirectory evidenceDir
            let pcaps = filter isPcap entries
            if null pcaps
                then do
                    hPutStrLn stderr "[PCAP] FAIL: no pcap files in build/evidence/ (nothing verified)"
                    pure (ExitFailure 1)
                else do
                    let paths = map (evidenceDir </>) pcaps
                    -- Phase 1: Plaintext leak check
                    leakResults <- mapM (\f -> analyzePcapFile f defaultForbiddenStrings) paths
                    let leaksPassed = and leakResults
                    -- Phase 2: Entropy analysis
                    entropyResults <- mapM analyzeAndCheckEntropy paths
                    let entropyPassed = and entropyResults
                    -- Phase 3: Nonce uniqueness
                    nonceResults <- mapM checkAndReportNonces paths
                    let noncesPassed = and nonceResults
                    -- Summary
                    let allPassed = leaksPassed && entropyPassed && noncesPassed
                    if allPassed
                        then do
                            hPutStrLn stderr $ "[PCAP] PASS: " ++ show (length pcaps)
                                ++ " capture(s) verified (plaintext + entropy + nonce)"
                            pure ExitSuccess
                        else do
                            hPutStrLn stderr "[PCAP] FAIL: verification failed"
                            pure (ExitFailure 1)

-- | Run entropy analysis on a pcap and check threshold.
-- Encrypted traffic should have Shannon entropy > 7.5 bits/byte.
analyzeAndCheckEntropy :: FilePath -> IO Bool
analyzeAndCheckEntropy path = do
    result <- analyzeCiphertextEntropy path
    case result of
        Nothing -> pure False  -- no measurement is a failure (fail-closed)
        Just entropy
            | entropy >= 7.5 -> do
                hPutStrLn stderr $ "[PCAP-ENTROPY] PASS: " ++ path
                    ++ " (entropy = " ++ show entropy ++ " >= 7.5)"
                pure True
            | otherwise -> do
                hPutStrLn stderr $ "[PCAP-ENTROPY] FAIL: " ++ path
                    ++ " (entropy = " ++ show entropy ++ " < 7.5 — possible plaintext)"
                pure False

-- | Run nonce uniqueness check on a pcap and report.
checkAndReportNonces :: FilePath -> IO Bool
checkAndReportNonces path = do
    (total, unique, hasDups) <- checkNonceUniqueness path
    if total == 0
        then do
            hPutStrLn stderr $ "[PCAP-NONCE] FAIL: " ++ path ++ " (no nonce candidates: nothing verified)"
            pure False
        else if hasDups
            then do
                hPutStrLn stderr $ "[PCAP-NONCE] FAIL: " ++ path
                    ++ " (" ++ show (total - unique) ++ " duplicate nonces out of " ++ show total ++ ")"
                pure False
            else do
                hPutStrLn stderr $ "[PCAP-NONCE] PASS: " ++ path
                    ++ " (" ++ show total ++ " nonces, all unique)"
                pure True

isPcap :: FilePath -> Bool
isPcap f = takeExtension f `elem` [".pcap", ".pcapng"]

------------------------------------------------------------------------
-- Single-file analysis
------------------------------------------------------------------------

-- | Analyze a single pcap file for forbidden plaintext strings.
-- Returns 'True' if no plaintext was found (clean), 'False' if leaks detected.
-- If tcpdump is not available or fails, returns 'False' (fail-closed).
analyzePcapFile :: FilePath -> [String] -> IO Bool
analyzePcapFile path forbidden = do
    (ec, out, _err) <- runTcpdump ["-r", path, "-A", "-nn", "-q"]
    case ec of
        ExitFailure _ -> do
            hPutStrLn stderr $ "[PCAP] FAIL: tcpdump failed or not available for " ++ path
            pure False
        ExitSuccess -> do
            let lower = map toLower out
                hits  = filter (\s -> map toLower s `isInfixOf` lower) forbidden
            if null hits
                then do
                    hPutStrLn stderr $ "[PCAP] OK: " ++ path
                    pure True
                else do
                    hPutStrLn stderr $ "[PCAP] LEAK in " ++ path ++ ": found " ++ show hits
                    pure False

------------------------------------------------------------------------
-- Entropy analysis
------------------------------------------------------------------------

-- | Analyze ciphertext entropy in a pcap file.
-- Returns average Shannon entropy of payload bytes (should be > 7.5 for encrypted data).
-- Shells out to tcpdump to extract hex payload, then computes byte frequency.
analyzeCiphertextEntropy :: FilePath -> IO (Maybe Double)
analyzeCiphertextEntropy path = do
    (ec, out, _err) <- runTcpdump ["-r", path, "-xx", "-nn", "-q"]
    case ec of
        ExitFailure _ -> do
            hPutStrLn stderr $ "[PCAP-ENTROPY] FAIL: tcpdump failed for " ++ path
            pure Nothing
        ExitSuccess -> do
            let hexBytes = concatMap extractHexBytes (lines out)
            if null hexBytes
                then do
                    hPutStrLn stderr $ "[PCAP-ENTROPY] FAIL: no payload bytes in " ++ path
                    pure Nothing
                else do
                    let entropy = shannonEntropy hexBytes
                    hPutStrLn stderr $ "[PCAP-ENTROPY] " ++ path ++ ": entropy = " ++ show entropy
                    pure (Just entropy)

-- | Extract hex byte strings from a tcpdump -xx output line.
-- Lines starting with whitespace followed by hex offset (e.g. "  0x0010:") contain hex data.
extractHexBytes :: String -> [String]
extractHexBytes line =
    case dropWhile (\c -> c == ' ' || c == '\t') line of
        ('0':'x':rest) ->
            case dropWhile (/= ':') rest of
                (':':' ':hexData) -> words hexData
                _                 -> []
        _ -> []

-- | Compute Shannon entropy of a list of hex byte strings.
shannonEntropy :: [String] -> Double
shannonEntropy tokens =
    let n = fromIntegral (length tokens) :: Double
        freqMap = foldl (\m t -> Map.insertWith (+) t (1 :: Int) m) Map.empty tokens
        probs = map (\c -> fromIntegral c / n) (Map.elems freqMap)
    in negate (sum [p * logBase 2 p | p <- probs, p > 0])

------------------------------------------------------------------------
-- Nonce uniqueness
------------------------------------------------------------------------

-- | Check for duplicate nonces in captured traffic.
-- Returns (total nonces found, unique nonces, has duplicates).
-- Extracts the first 24 bytes of each UDP/TCP payload as the nonce candidate.
checkNonceUniqueness :: FilePath -> IO (Int, Int, Bool)
checkNonceUniqueness path = do
    (ec, out, _err) <- runTcpdump ["-r", path, "-xx", "-nn", "-q"]
    case ec of
        ExitFailure _ -> do
            hPutStrLn stderr $ "[PCAP-NONCE] FAIL: tcpdump failed for " ++ path
            pure (0, 0, False)
        ExitSuccess -> do
            -- Each packet dump starts with a timestamp line; collect nonce candidates
            -- by taking the first 24 hex bytes from each packet's payload area.
            let packetChunks = splitPackets (lines out)
                nonces = concatMap extractNonceCandidate packetChunks
                total = length nonces
                unique = length (nub nonces)
                hasDups = total /= unique
            hPutStrLn stderr $ "[PCAP-NONCE] " ++ path ++ ": "
                ++ show total ++ " nonces, "
                ++ show unique ++ " unique"
                ++ if hasDups then " (DUPLICATES FOUND)" else " (all unique)"
            pure (total, unique, hasDups)

-- | Split tcpdump output into per-packet groups.
-- Packet boundaries are lines that don't start with whitespace.
splitPackets :: [String] -> [[String]]
splitPackets [] = []
splitPackets (hdr : ls') =
    let (pkt, rest) = span isHexLine (drop 1 ls')
    in (hdr : pkt) : splitPackets rest
  where
    isHexLine s = case s of
        (' ':_)  -> True
        ('\t':_) -> True
        _        -> False

-- | Extract a nonce candidate (first 24 bytes = 48 hex chars) from a packet's hex dump.
extractNonceCandidate :: [String] -> [String]
extractNonceCandidate pktLines =
    let hexTokens = concatMap extractHexBytes pktLines
        -- Skip first 42 bytes (Ethernet + IP + TCP/UDP headers ~42 bytes)
        -- and take 24 bytes as the nonce region
        payload = drop 21 hexTokens  -- 21 two-byte words ~ 42 bytes
        nonceTokens = take 12 payload -- 12 two-byte words = 24 bytes
        nonce = concat nonceTokens
    in if length nonceTokens >= 12
       then [nonce]
       else []
