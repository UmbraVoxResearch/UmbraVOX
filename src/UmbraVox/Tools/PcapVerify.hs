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
--
-- Finding (M40.71b review, 2026-12-16): the entropy check measured the
-- 16-bit hex groups that @tcpdump -xx@ prints, headers included, against a
-- threshold meant for bytes (7.5 of 8 bits per byte): a group can carry up
-- to 16 bits, so plaintext traffic passed.  The nonce check dropped the
-- first hex line (16 bytes) of every packet and then assumed 42 bytes of
-- headers, so its candidates were not the payload's first bytes.
-- Fix: both read the capture file themselves ('parsePcap': classic pcap in
-- either byte order, microsecond or nanosecond; Ethernet with VLAN tags,
-- Linux cooked v1/v2, BSD loopback and raw IP link types; IPv4 and IPv6),
-- take the TCP and UDP payload bytes by the real header lengths
-- ('packetPayload'), and measure Shannon entropy in bits per byte
-- ('byteEntropy') over at least 'minEntropyBytes' of payload; fewer is a
-- failure, as are pcapng, an unknown link type and a truncated record.
-- Packets that are not TCP or UDP over IP (ARP, IPv4 fragments after the
-- first, IPv6 with extension headers) carry no payload here and are
-- counted.
module UmbraVox.Tools.PcapVerify
    ( verifyTrafficEncryption
    , analyzePcapFile
    , analyzeCiphertextEntropy
    , checkNonceUniqueness
    , analyzeAndCheckEntropy
    , checkAndReportNonces
      -- * Capture parsing (pure)
    , parsePcap
    , packetPayload
    , capturePayloads
    , byteEntropy
    , nonceCandidates
    , minEntropyBytes
    ) where

import Control.Exception (IOException, try)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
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

-- | Analyze ciphertext entropy in a pcap file: Shannon entropy in bits per
-- byte of all TCP and UDP payload bytes (at most 8; encrypted data comes
-- close to 8).  Nothing when the capture cannot be read or parsed, or holds
-- fewer than 'minEntropyBytes' payload bytes (too few to measure).
analyzeCiphertextEntropy :: FilePath -> IO (Maybe Double)
analyzeCiphertextEntropy path = do
    r <- readCapture path
    case r of
        Left e -> do
            hPutStrLn stderr $ "[PCAP-ENTROPY] FAIL: " ++ path ++ ": " ++ e
            pure Nothing
        Right (payloads, skipped) -> do
            let bytes = BS.concat payloads
                n = BS.length bytes
            if n < minEntropyBytes
                then do
                    hPutStrLn stderr $ "[PCAP-ENTROPY] FAIL: " ++ path ++ ": only " ++ show n
                        ++ " payload bytes (at least " ++ show minEntropyBytes ++ " needed)"
                    pure Nothing
                else do
                    let entropy = byteEntropy bytes
                    hPutStrLn stderr $ "[PCAP-ENTROPY] " ++ path ++ ": entropy = " ++ show entropy
                        ++ " bits/byte over " ++ show n ++ " payload bytes of "
                        ++ show (length payloads) ++ " packets (" ++ show skipped
                        ++ " packets without TCP/UDP payload)"
                    pure (Just entropy)

-- | Fewest payload bytes over which entropy is measured.  The estimate of a
-- uniform source over n bytes falls short of 8 by about 255 / (2 n ln 2)
-- bits: 0.045 at 4096, well inside the 7.5 threshold.
minEntropyBytes :: Int
minEntropyBytes = 4096

-- | Shannon entropy of a byte string, in bits per byte (0 for empty).
byteEntropy :: ByteString -> Double
byteEntropy bs
    | BS.null bs = 0
    | otherwise = negate (sum [ p * logBase 2 p | c <- Map.elems counts
                                                , let p = fromIntegral c / n, p > 0 ])
  where
    n = fromIntegral (BS.length bs) :: Double
    counts = BS.foldl' (\m w -> Map.insertWith (+) w (1 :: Int) m) Map.empty bs

-- | The payloads of a capture file and how many packets had none.
readCapture :: FilePath -> IO (Either String ([ByteString], Int))
readCapture path = do
    r <- try (BS.readFile path)
    pure $ case r of
        Left (e :: IOException) -> Left ("cannot read: " ++ show e)
        Right bytes -> capturePayloads bytes

-- | Parse a capture and keep the non-empty TCP/UDP payloads, with the count
-- of packets that had none.
capturePayloads :: ByteString -> Either String ([ByteString], Int)
capturePayloads bytes = do
    (link, pkts) <- parsePcap bytes
    let ps = map (packetPayload link) pkts
        payloads = [ p | Just p <- ps, not (BS.null p) ]
    pure (payloads, length pkts - length payloads)

------------------------------------------------------------------------
-- Capture parsing
------------------------------------------------------------------------

-- | Parse a classic pcap file: its link type and the captured bytes of each
-- record.  pcapng, a bad magic number and a truncated record are errors.
parsePcap :: ByteString -> Either String (Int, [ByteString])
parsePcap bs = do
    order <- pcapByteOrder bs
    recs <- pcapRecords order bs
    pure (fromIntegral (word32At order bs 20), recs)

-- | The byte order of a pcap header (indices of the bytes from least to most
-- significant), from its magic number.
pcapByteOrder :: ByteString -> Either String [Int]
pcapByteOrder bs
    | BS.length bs < 24 = Left "not a pcap file (shorter than its header)"
    | word32At be bs 0 == 0x0a0d0d0a = Left "pcapng is not supported (write classic pcap: tcpdump -w)"
    | word32At le bs 0 `elem` magics = Right le
    | word32At be bs 0 `elem` magics = Right be
    | otherwise = Left "not a pcap file (bad magic number)"
  where
    magics = [0xa1b2c3d4, 0xa1b23c4d]   -- microsecond, nanosecond
    le = [0, 1, 2, 3]
    be = [3, 2, 1, 0]

word32At :: [Int] -> ByteString -> Int -> Word32
word32At order bs off =
    foldl' (\acc (i, sh) -> acc .|. (fromIntegral (BS.index bs (off + i)) `shiftL` sh))
        0 (zip order [0, 8, 16, 24])

-- | The captured bytes of every record after the 24-byte header.
pcapRecords :: [Int] -> ByteString -> Either String [ByteString]
pcapRecords order bs = go 24 []
  where
    go off acc
        | off == BS.length bs = Right (reverse acc)
        | off + 16 > BS.length bs = Left "truncated record header"
        | otherwise = do
            let incl = fromIntegral (word32At order bs (off + 8))
                start = off + 16
            if incl > 262144 || start + incl > BS.length bs
                then Left ("truncated or oversized record at byte " ++ show off)
                else go (start + incl) (BS.take incl (BS.drop start bs) : acc)

-- | The TCP or UDP payload of one captured packet, by the real header
-- lengths; Nothing for anything else.  Ethernet padding past the IP length
-- is not payload.
packetPayload :: Int -> ByteString -> Maybe ByteString
packetPayload link pkt = ipStart link pkt >>= ipPayload pkt

pktU8 :: ByteString -> Int -> Maybe Int
pktU8 pkt i
    | i >= 0 && i < BS.length pkt = Just (fromIntegral (BS.index pkt i))
    | otherwise = Nothing

pktU16 :: ByteString -> Int -> Maybe Int
pktU16 pkt i = (\a b -> a * 256 + b) <$> pktU8 pkt i <*> pktU8 pkt (i + 1)

-- | Where the IP header starts for a link type.
ipStart :: Int -> ByteString -> Maybe Int
ipStart link pkt = case link of
    1   -> etherStart pkt 12 14                    -- Ethernet
    113 -> viaEthertype (pktU16 pkt 14) 16         -- Linux cooked v1
    276 -> viaEthertype (pktU16 pkt 0) 20          -- Linux cooked v2
    0   -> loopbackStart pkt                       -- BSD loopback (host order)
    _ | link `elem` [101, 12, 14, 228, 229] -> Just 0   -- raw IP
      | otherwise -> Nothing

-- | Ethernet, skipping 802.1Q and 802.1ad tags.
etherStart :: ByteString -> Int -> Int -> Maybe Int
etherStart pkt tOff off
    | pktU16 pkt tOff `elem` [Just 0x8100, Just 0x88a8] = etherStart pkt (tOff + 4) (off + 4)
    | otherwise = viaEthertype (pktU16 pkt tOff) off

viaEthertype :: Maybe Int -> Int -> Maybe Int
viaEthertype t off
    | t `elem` [Just 0x0800, Just 0x86dd] = Just off
    | otherwise = Nothing

loopbackStart :: ByteString -> Maybe Int
loopbackStart pkt = do
    a <- pktU8 pkt 0
    d <- pktU8 pkt 3
    let fam = if a /= 0 then a else d
    if fam `elem` [2, 24, 28, 30] then Just 4 else Nothing

ipPayload :: ByteString -> Int -> Maybe ByteString
ipPayload pkt off = do
    v <- (`shiftR` 4) <$> pktU8 pkt off
    case v of
        4 -> ipv4Payload pkt off
        6 -> ipv6Payload pkt off
        _ -> Nothing

-- | IPv4: the first fragment only (a later one has no transport header).
ipv4Payload :: ByteString -> Int -> Maybe ByteString
ipv4Payload pkt off = do
    ihl <- (\b -> (b .&. 0x0f) * 4) <$> pktU8 pkt off
    total <- pktU16 pkt (off + 2)
    frag <- pktU16 pkt (off + 6)
    proto <- pktU8 pkt (off + 9)
    if ihl < 20 || frag .&. 0x1fff /= 0
        then Nothing
        else transportPayload pkt proto (off + ihl) (min (BS.length pkt) (off + total))

-- | IPv6 without extension headers (with one, the next header is not TCP or
-- UDP and the packet has no payload here).
ipv6Payload :: ByteString -> Int -> Maybe ByteString
ipv6Payload pkt off = do
    plen <- pktU16 pkt (off + 4)
    next <- pktU8 pkt (off + 6)
    transportPayload pkt next (off + 40) (min (BS.length pkt) (off + 40 + plen))

transportPayload :: ByteString -> Int -> Int -> Int -> Maybe ByteString
transportPayload pkt proto off end = case proto of
    6 -> do
        dataOff <- (\b -> (b `shiftR` 4) * 4) <$> pktU8 pkt (off + 12)
        sliceTo pkt (off + dataOff) end
    17 -> sliceTo pkt (off + 8) end
    _ -> Nothing

sliceTo :: ByteString -> Int -> Int -> Maybe ByteString
sliceTo pkt from end
    | from > end || end > BS.length pkt = Nothing
    | otherwise = Just (BS.take (end - from) (BS.drop from pkt))

------------------------------------------------------------------------
-- Nonce uniqueness
------------------------------------------------------------------------

-- | Check for duplicate nonces in captured traffic.
-- Returns (total nonces found, unique nonces, has duplicates).
-- A candidate is the first 24 bytes of each TCP/UDP payload of at least 24
-- bytes ('nonceCandidates'); an unreadable capture gives no candidates.
checkNonceUniqueness :: FilePath -> IO (Int, Int, Bool)
checkNonceUniqueness path = do
    r <- readCapture path
    case r of
        Left e -> do
            hPutStrLn stderr $ "[PCAP-NONCE] FAIL: " ++ path ++ ": " ++ e
            pure (0, 0, False)
        Right (payloads, _) -> do
            let nonces = nonceCandidates payloads
                total = length nonces
                unique = length (nub nonces)
                hasDups = total /= unique
            hPutStrLn stderr $ "[PCAP-NONCE] " ++ path ++ ": "
                ++ show total ++ " nonces, "
                ++ show unique ++ " unique"
                ++ if hasDups then " (DUPLICATES FOUND)" else " (all unique)"
            pure (total, unique, hasDups)

-- | The first 24 bytes of each payload that has them.
nonceCandidates :: [ByteString] -> [ByteString]
nonceCandidates payloads = [ BS.take 24 p | p <- payloads, BS.length p >= 24 ]
