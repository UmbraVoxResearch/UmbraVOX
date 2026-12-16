-- SPDX-License-Identifier: Apache-2.0
-- | Fail-closed behaviour of the pcap traffic verifier (M40.71b): a check
-- that cannot run (no capture, tcpdump missing or failing) is a failure,
-- never a pass.
--
-- 2026-12-16: the entropy and nonce checks read the capture themselves.
-- Captures here are built byte by byte (pcap header, link layer, IP,
-- TCP/UDP) so the parser is checked against known payloads: random bytes
-- pass the 7.5 bits/byte threshold, English text fails it (the old 16-bit
-- grouping passed it), headers are not counted, too little payload is no
-- measurement, and the nonce candidates start at the payload's first byte.
module Test.Tools.PcapVerify (runTests) where

import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Either (isLeft)
import System.Directory (createDirectoryIfMissing)

import Test.Util (assertEq)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Tools.PcapVerify
    ( analyzeAndCheckEntropy, analyzeCiphertextEntropy, analyzePcapFile
    , checkAndReportNonces, checkNonceUniqueness
    , byteEntropy, capturePayloads, minEntropyBytes, nonceCandidates, packetPayload, parsePcap )

-- | A capture that does not exist: tcpdump fails (or is absent) on it.
missing :: FilePath
missing = "build/test-tmp/pcap-verify-no-such-capture.pcap"

runTests :: IO Bool
runTests = do
    putStrLn "Test.Tools.PcapVerify"
    putStrLn (replicate 40 '-')
    leak <- analyzePcapFile missing ["hello"]
    a <- assertEq "plaintext check of an unreadable capture fails" False leak
    ent <- analyzeCiphertextEntropy missing
    b <- assertEq "no entropy measured for an unreadable capture" Nothing ent
    entOk <- analyzeAndCheckEntropy missing
    c <- assertEq "entropy check of an unreadable capture fails" False entOk
    (total, _, _) <- checkNonceUniqueness missing
    d <- assertEq "no nonce candidates in an unreadable capture" 0 total
    nonceOk <- checkAndReportNonces missing
    e <- assertEq "nonce check with no candidates fails" False nonceOk
    parsed <- testParsing
    pure (and [a, b, c, d, e, parsed])

------------------------------------------------------------------------
-- Captures built byte by byte
------------------------------------------------------------------------

be16, be32, le32 :: Int -> ByteString
be16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral w]
be32 w = be16 (w `shiftR` 16) <> be16 w
le32 w = BS.pack [ fromIntegral (w `shiftR` s) | s <- [0, 8, 16, 24] ]

-- | A classic pcap file (little- or big-endian header) of the given packets.
pcap :: Bool -> Int -> [ByteString] -> ByteString
pcap bigEndian link pkts = BS.concat (hdr : concatMap rec pkts)
  where
    w = if bigEndian then be32 else le32
    hdr = BS.concat [w 0xa1b2c3d4, BS.pack (if bigEndian then [0, 2, 0, 4] else [2, 0, 4, 0])
                    , w 0, w 0, w 65535, w link]
    rec p = [w 0, w 0, w (BS.length p), w (BS.length p), p]

ipv4 :: Int -> ByteString -> ByteString
ipv4 proto l4 = BS.concat
    [ BS.pack [0x45, 0], be16 (20 + BS.length l4), be16 0, be16 0, BS.pack [64, fromIntegral proto]
    , be16 0, BS.pack [10, 0, 0, 1], BS.pack [10, 0, 0, 2], l4 ]

ipv6 :: Int -> ByteString -> ByteString
ipv6 next l4 = BS.concat
    [ BS.pack [0x60, 0, 0, 0], be16 (BS.length l4), BS.pack [fromIntegral next, 64]
    , BS.replicate 16 1, BS.replicate 16 2, l4 ]

-- | TCP with a 32-byte header (12 bytes of options), then the payload.
tcp :: ByteString -> ByteString
tcp payload = BS.concat [be16 1000, be16 2000, be32 1, be32 0, BS.pack [0x80, 0x18], be16 512
                        , be16 0, be16 0, BS.replicate 12 1, payload]

udp :: ByteString -> ByteString
udp payload = BS.concat [be16 1000, be16 2000, be16 (8 + BS.length payload), be16 0, payload]

ether :: ByteString -> ByteString
ether ip = BS.concat [BS.replicate 12 0xee, be16 0x0800, ip, BS.replicate 6 0]  -- with padding

vlanEther6 :: ByteString -> ByteString
vlanEther6 ip = BS.concat [BS.replicate 12 0xee, be16 0x8100, be16 7, be16 0x86dd, ip]

sll :: ByteString -> ByteString
sll ip = BS.concat [BS.replicate 14 0, be16 0x0800, ip]

english :: ByteString
english = C8.pack (concat (replicate 200
    "the quick brown fox jumps over the lazy dog while the messenger waits for its peers. "))

testParsing :: IO Bool
testParsing = do
    rnd <- randomBytes 8192
    let chunks n b = if BS.null b then [] else BS.take n b : chunks n (BS.drop n b)
        ethTcp = pcap False 1 (map (ether . ipv4 6 . tcp) (chunks 1024 rnd))
        textTcp = pcap False 1 (map (ether . ipv4 6 . tcp) (chunks 1024 english))
        payloadsOf = fmap fst . capturePayloads
    r1 <- assertEq "parser: Ethernet/IPv4/TCP payloads exactly, padding and options excluded"
        (Right (chunks 1024 rnd)) (payloadsOf ethTcp)
    r2 <- assertEq "parser: big-endian header, Linux cooked, UDP"
        (Right [C8.pack "abc"]) (payloadsOf (pcap True 113 [sll (ipv4 17 (udp (C8.pack "abc")))]))
    r3 <- assertEq "parser: VLAN-tagged IPv6/TCP"
        (Just (C8.pack "xyz")) (packetPayload 1 (vlanEther6 (ipv6 6 (tcp (C8.pack "xyz")))))
    r4 <- assertEq "parser: raw IP and BSD loopback"
        (Just (C8.pack "q"), Just (C8.pack "q"))
        ( packetPayload 101 (ipv4 17 (udp (C8.pack "q")))
        , packetPayload 0 (BS.pack [2, 0, 0, 0] <> ipv4 17 (udp (C8.pack "q"))) )
    r5 <- assertEq "parser: ARP, ICMP and a later IPv4 fragment carry no payload"
        [Nothing, Nothing, Nothing]
        [ packetPayload 1 (BS.replicate 12 0 <> be16 0x0806 <> BS.replicate 28 0)
        , packetPayload 101 (ipv4 1 (BS.replicate 8 0))
        , packetPayload 101 (BS.take 6 (ipv4 17 (udp (C8.pack "f"))) <> be16 0x0010
                             <> BS.drop 8 (ipv4 17 (udp (C8.pack "f")))) ]
    r6 <- assertEq "parser: pcapng, bad magic, truncated record, short file refused"
        [True, True, True, True]
        (map (isLeft . parsePcap)
            [ be32 0x0a0d0d0a <> BS.replicate 40 0, BS.replicate 30 7
            , BS.take (BS.length ethTcp - 5) ethTcp, BS.replicate 10 0 ])
    r7 <- assertEq "parser: an unknown link type gives no payload" Nothing
        (packetPayload 147 (ipv4 17 (udp (C8.pack "x"))))
    let eRnd = byteEntropy rnd
        eTxt = byteEntropy english
    r8 <- assertEq "entropy: 8 KiB of random bytes >= 7.9 bits/byte" True (eRnd >= 7.9)
    r9 <- assertEq "entropy: English text < 5 bits/byte (the old 16-bit groups passed it)"
        True (eTxt < 5)
    r10 <- assertEq "entropy: empty is 0, one repeated byte is 0" (0, 0)
        (byteEntropy BS.empty, byteEntropy (BS.replicate 99 7))
    let dir = "build/test-tmp/"
    createDirectoryIfMissing True dir
    BS.writeFile (dir ++ "pcap-verify-random.pcap") ethTcp
    BS.writeFile (dir ++ "pcap-verify-text.pcap") textTcp
    BS.writeFile (dir ++ "pcap-verify-small.pcap") (pcap False 1 [ether (ipv4 6 (tcp (BS.take 1000 rnd)))])
    okRnd <- analyzeAndCheckEntropy (dir ++ "pcap-verify-random.pcap")
    okTxt <- analyzeAndCheckEntropy (dir ++ "pcap-verify-text.pcap")
    small <- analyzeCiphertextEntropy (dir ++ "pcap-verify-small.pcap")
    r11 <- assertEq "entropy check: random capture passes, text capture fails, too small is no measurement"
        (True, False, Nothing) (okRnd, okTxt, small)
    r12 <- assertEq "minimum sample is 4096 bytes" 4096 minEntropyBytes
    r13 <- assertEq "nonce candidates start at the payload's first byte"
        [BS.take 24 rnd] (nonceCandidates [rnd, BS.take 23 rnd])
    BS.writeFile (dir ++ "pcap-verify-dup.pcap")
        (pcap False 1 (map (ether . ipv4 6 . tcp) [BS.take 40 rnd, BS.take 24 rnd <> C8.pack "other"]))
    (total, unique, dups) <- checkNonceUniqueness (dir ++ "pcap-verify-dup.pcap")
    r14 <- assertEq "a repeated first 24 bytes is a duplicate nonce" (2, 1, True) (total, unique, dups)
    pure (and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r14])
