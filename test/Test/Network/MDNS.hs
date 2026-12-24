-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NumericUnderscores #-}
-- | Tests for UmbraVox.Network.MDNS DNS-SD wire format (MVP-NET-01).
--
-- Does NOT test actual multicast (requires a network); exercises the
-- RFC 1035/6762/6763 encoder and the strict bounded parser.
module Test.Network.MDNS (runTests) where

import Control.Concurrent.MVar (newMVar)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.ByteString.Char8 as C8
import Data.Bits ((.&.))
import qualified Network.Socket as NS
import Data.Word (Word8)
import Test.Util (assertEq)
import UmbraVox.Network.LocalNet
import UmbraVox.Network.MDNS

runTests :: IO Bool
runTests = do
    putStrLn "Network.MDNS"
    results <- sequence
        [ testParseValid
        , testParseNoDisplayName
        , testBuildRejectsBadInput
        , testWireFormat
        , testQueryFormat
        , testNameCodec
        , testNameCompressionBounds
        , testTXTCodec
        , testSRVCodec
        , testRejectsMalformed
        , testRejectsAmbiguous
        , testRejectsBadTXT
        , testSelfFilter
        , testSourceAddrs
        , testDiscoveryFlow
        , testPeerCap
        , testPrune
        , testSafeReadPort
        , testAddrToIP
        , testDeriveEphemeralId
        , testNetworks
        ]
    pure (and results)

testNow :: Int
testNow = 1_000_000

-- 32-byte ephemeral ids used as the TXT id (and pubkey field).
idA, idB :: ByteString
idA = BS.pack [1 .. 32]
idB = BS.pack [101 .. 132]

addr :: (Word8, Word8, Word8, Word8) -> NS.SockAddr
addr (a, b, c, d) = NS.SockAddrInet 5353 (NS.tupleToHostAddress (a, b, c, d))

parse :: ByteString -> NS.SockAddr -> Maybe MDNSPeer
parse payload src = parseAnnouncement payload src testNow

-- | A built announcement parses back to the same id/port/source.
testParseValid :: IO Bool
testParseValid =
    case parse (buildAnnouncement 9000 idA) (addr (192, 168, 1, 42)) of
        Nothing -> do
            putStrLn "  FAIL: parseAnnouncement valid: expected Just, got Nothing"
            pure False
        Just peer -> do
            a <- assertEq "parse valid port" 9000 (mdnsPort peer)
            b <- assertEq "parse valid id" idA (mdnsPubkey peer)
            c <- assertEq "parse valid IP" "192.168.1.42" (mdnsIP peer)
            pure (a && b && c)

-- | Finding: the display name must never be broadcast.
-- Vulnerability: cleartext display names enabled passive name harvesting.
-- Fix: buildAnnouncementWithName ignores the name entirely.
-- Verified: both builders produce byte-identical packets and the parsed
-- instance label is derived from the ephemeral id, not the name.
testParseNoDisplayName :: IO Bool
testParseNoDisplayName = do
    let withName = buildAnnouncementWithName 9001 "alice" idA
        without = buildAnnouncement 9001 idA
    a <- assertEq "name parameter ignored" without withName
    b <- assertEq "packet contains no display name" False
        (C8.pack "alice" `BS.isInfixOf` withName)
    c <- case parse withName (addr (192, 168, 1, 99)) of
        Nothing -> do
            putStrLn "  FAIL: parse with-name announcement"
            pure False
        Just peer -> assertEq "instance label is not the display name"
            False (mdnsName peer == Just "alice")
    pure (a && b && c)

-- | Invalid ports and id lengths produce empty packets.
testBuildRejectsBadInput :: IO Bool
testBuildRejectsBadInput = do
    a <- assertEq "port 0 rejected" True (BS.null (buildAnnouncement 0 idA))
    b <- assertEq "port 65536 rejected" True (BS.null (buildAnnouncement 65536 idA))
    c <- assertEq "short id rejected" True
        (BS.null (buildAnnouncement 8080 (BS.take 10 idA)))
    d <- assertEq "long id rejected" True
        (BS.null (buildAnnouncement 8080 (idA <> BS.singleton 0)))
    pure (a && b && c && d)

-- | Header sanity: response (QR set), no question, three answers, bounded.
testWireFormat :: IO Bool
testWireFormat = do
    let p = buildAnnouncement 9000 idA
        w16 i = fromIntegral (BS.index p i) * 256
            + fromIntegral (BS.index p (i + 1)) :: Int
        flags = w16 2
        qd = w16 4
        an = w16 6
    a <- assertEq "QR bit set" True (flags .&. 0x8000 /= 0)
    b <- assertEq "no questions" 0 qd
    c <- assertEq "three answers" 3 an
    d <- assertEq "bounded packet" True (BS.length p <= mdnsMaxPacket)
    e <- assertEq "contains service name" True
        (C8.pack "_umbravox" `BS.isInfixOf` p)
    pure (a && b && c && d && e)

-- | Query is a one-question PTR lookup for the service.
testQueryFormat :: IO Bool
testQueryFormat = do
    let q = mdnsQuery
        w16 i = fromIntegral (BS.index q i) * 256
            + fromIntegral (BS.index q (i + 1)) :: Int
    a <- assertEq "query is not a response" True (w16 2 .&. 0x8000 == 0)
    b <- assertEq "query has one question" 1 (w16 4)
    c <- assertEq "query has no answers" 0 (w16 6)
    d <- assertEq "query ends with PTR IN" [0, 12, 0, 1]
        (map fromIntegral (BS.unpack (BS.drop (BS.length q - 4) q)) :: [Int])
    pure (a && b && c && d)

-- | encodeName / parseNameAt round-trip, including a multi-label name.
testNameCodec :: IO Bool
testNameCodec = do
    let name = encodeName ["_umbravox", "_tcp", "local"]
    case parseNameAt (BS.replicate 5 0 <> name) 5 of
        Nothing -> do
            putStrLn "  FAIL: parseNameAt valid name"
            pure False
        Just (decoded, end) -> do
            a <- assertEq "name decoded" "_umbravox._tcp.local" decoded
            b <- assertEq "name consumed" (5 + BS.length name) end
            pure (a && b)

-- | Forward/self compression pointers and pointer loops are rejected.
testNameCompressionBounds :: IO Bool
testNameCompressionBounds = do
    let selfPtr = BS.pack [0xC0, 12]  -- pointer to its own offset
        loop = BS.pack [1, 120, 0xC0, 12]  -- "x" then pointer back to 12
        forward = BS.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xC0, 13, 0]
            -- pointer to offset 13, inside its own two bytes
    a <- assertEq "self pointer rejected" True (parseNameAt selfPtr 12 == Nothing)
    b <- assertEq "pointer loop rejected" True (parseNameAt loop 0 == Nothing)
    c <- assertEq "forward pointer rejected" True (parseNameAt forward 12 == Nothing)
    d <- assertEq "truncated label rejected" True (parseNameAt (BS.pack [5, 1]) 0 == Nothing)
    pure (a && b && c && d)

-- | TXT character-string codec.
testTXTCodec :: IO Bool
testTXTCodec = do
    let txt = "id=" <> C8.pack (concatMap hex2 (BS.unpack idA))
        hex2 w = [hexDigit (w `div` 16), hexDigit (w `mod` 16)]
        hexDigit n | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
                   | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)
    case decodeTXT (encodeTXT txt) of
        Nothing -> do
            putStrLn "  FAIL: decodeTXT roundtrip"
            pure False
        Just strs -> do
            a <- assertEq "TXT roundtrip" [txt] strs
            b <- assertEq "empty TXT accepted" True (decodeTXT BS.empty == Just [])
            c <- assertEq "truncated TXT rejected" True (decodeTXT (BS.pack [5, 1]) == Nothing)
            pure (a && b && c)

-- | SRV rdata codec round-trip.
testSRVCodec :: IO Bool
testSRVCodec =
    case decodeSRV (encodeSRV 0 10 8080 "inst.local") of
        Nothing -> do
            putStrLn "  FAIL: SRV roundtrip"
            pure False
        Just (pri, wt, port, target) -> do
            a <- assertEq "SRV priority" 0 pri
            b <- assertEq "SRV weight" 10 wt
            c <- assertEq "SRV port" 8080 port
            d <- assertEq "SRV target" "inst.local" target
            e <- assertEq "short SRV rejected" True (decodeSRV (BS.replicate 7 0) == Nothing)
            pure (a && b && c && d && e)

-- | Malformed packets are rejected.
testRejectsMalformed :: IO Bool
testRejectsMalformed = do
    let valid = buildAnnouncement 9000 idA
        src = addr (10, 0, 0, 1)
        a = parse BS.empty src == Nothing
        b = parse (C8.pack "garbage garbage garbage") src == Nothing
        c = parse (BS.take 11 valid) src == Nothing
        d = parse (BS.take 40 valid) src == Nothing
        e = parse (BS.replicate (mdnsMaxPacket + 1) 0) src == Nothing
        f = parse (valid <> BS.replicate 0 0) src /= Nothing
    pure (a && b && c && d && e && f)

-- | Announce helper for building mutated responses.  The instance label is
-- used consistently for the PTR target, SRV owner name and TXT owner name.
annWith :: ByteString -> [ByteString] -> [ByteString] -> ByteString
annWith inst ptrTargets txtStrings =
    header <> BS.concat (map rrPTR ptrTargets)
        <> rr (encodeName [inst, "_umbravox", "_tcp", "local"]) 33 0x8001
            (encodeSRV 0 0 9000 (inst <> ".local"))
        <> rr (encodeName [inst, "_umbravox", "_tcp", "local"]) 16 0x8001
            (BS.concat (map encodeTXT txtStrings))
  where
    header = w16 0 <> w16 0x8400 <> w16 0
        <> w16 (length ptrTargets + 2) <> w16 0 <> w16 0
    w16 :: Int -> ByteString
    w16 x = BS.pack [fromIntegral (x `div` 256), fromIntegral (x `mod` 256)]
    w32 :: Int -> ByteString
    w32 x = BS.pack [ fromIntegral (x `div` 16777216), fromIntegral (x `div` 65536 `mod` 256)
                    , fromIntegral (x `div` 256 `mod` 256), fromIntegral (x `mod` 256) ]
    rr name ty cls rdata = name <> w16 ty <> w16 cls <> w32 120
        <> w16 (BS.length rdata) <> rdata
    rrPTR target = rr (encodeName ["_umbravox", "_tcp", "local"]) 12 0x0001
        (encodeName [target, "_umbravox", "_tcp", "local"])

-- | Ambiguous or missing service records are rejected.
testRejectsAmbiguous :: IO Bool
testRejectsAmbiguous = do
    let src = addr (10, 0, 0, 1)
        inst1 = C8.pack (take 30 (concatMap hex2 (BS.unpack (BS.take 15 idA))))
        inst2 = C8.pack (take 30 (concatMap hex2 (BS.unpack (BS.take 15 idB))))
        hex2 w = [hd (w `div` 16), hd (w `mod` 16)]
        hd n | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
             | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)
        txt = "id=" <> C8.pack (concatMap hex2 (BS.unpack idA))
    a <- assertEq "positive control parses" True (parse (annWith inst1 [inst1] [txt]) src /= Nothing)
    b <- assertEq "missing PTR rejected" True (parse (annWith inst1 [] [txt]) src == Nothing)
    c <- assertEq "two PTR records rejected" True
        (parse (annWith inst1 [inst1, inst2] [txt]) src == Nothing)
    pure (a && b && c)

-- | TXT records with extra keys or malformed ids are rejected.
testRejectsBadTXT :: IO Bool
testRejectsBadTXT = do
    let src = addr (10, 0, 0, 1)
        hexOf = C8.pack . concatMap hex2 . BS.unpack
        hex2 w = [hd (w `div` 16), hd (w `mod` 16)]
        hd n | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
             | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)
        goodId = "id=" <> hexOf idA
        inst = C8.pack "inst"
    a <- assertEq "positive control parses" True
        (parse (annWith inst [inst] [goodId]) src /= Nothing)
    b <- assertEq "TXT with extra key rejected" True
        (parse (annWith inst [inst] [goodId, "name=alice"]) src == Nothing)
    c <- assertEq "TXT without id rejected" True
        (parse (annWith inst [inst] ["name=alice"]) src == Nothing)
    d <- assertEq "TXT with short id rejected" True
        (parse (annWith inst [inst] ["id=abcd"]) src == Nothing)
    e <- assertEq "TXT with non-hex id rejected" True
        (parse (annWith inst [inst] ["id=" <> C8.pack (replicate 64 'z')]) src == Nothing)
    pure (a && b && c && d && e)

-- | Self announcements (same port and id) are recognised for filtering.
testSelfFilter :: IO Bool
testSelfFilter =
    case parse (buildAnnouncement 7853 idA) (addr (127, 0, 0, 1)) of
        Nothing -> do
            putStrLn "  FAIL: self-filter parse"
            pure False
        Just peer -> do
            a <- assertEq "self detected" True (isSelfAnnouncement 7853 idA peer)
            b <- assertEq "different port not self" False (isSelfAnnouncement 9999 idA peer)
            c <- assertEq "different id not self" False (isSelfAnnouncement 7853 idB peer)
            pure (a && b && c)

-- | Source addresses map to IPv4 strings.
testSourceAddrs :: IO Bool
testSourceAddrs = do
    let p = buildAnnouncement 7853 idA
        local = parse p (addr (127, 0, 0, 1))
        lan = parse p (addr (192, 168, 0, 100))
        wan = parse p (addr (149, 28, 253, 186))
    case (local, lan, wan) of
        (Just a, Just b, Just c) -> do
            x <- assertEq "local IP" "127.0.0.1" (mdnsIP a)
            y <- assertEq "LAN IP" "192.168.0.100" (mdnsIP b)
            z <- assertEq "WAN IP" "149.28.253.186" (mdnsIP c)
            pure (x && y && z)
        _ -> do
            putStrLn "  FAIL: source address parsing"
            pure False

-- | Listener flow: parse, drop self, keep the latest record per id.
testDiscoveryFlow :: IO Bool
testDiscoveryFlow = do
    let selfP = buildAnnouncement 7000 idA
        peerA1 = buildAnnouncement 8001 idB
        peerB = buildAnnouncement 8002 (BS.pack [201 .. 232])
        peerA2 = buildAnnouncement 9001 idB
        steps =
            [ (selfP, addr (127, 0, 0, 1))
            , (peerA1, addr (192, 168, 1, 10))
            , (peerB, addr (192, 168, 1, 20))
            , (peerA2, addr (192, 168, 1, 99))
            ]
    ref <- newMVar []
    mapM_ (step ref) steps
    peers <- getDiscoveredPeers ref
    let peerA = filter (\p -> mdnsPubkey p == idB) peers
        peerB' = filter (\p -> mdnsPort p == 8002) peers
        hasSelf = any (isSelfAnnouncement 7000 idA) peers
    a <- assertEq "self announcement ignored" False hasSelf
    -- A8 review F6: a second address for an ID replaces nothing.
    b <- assertEq "one row per ID and address" 3 (length peers)
    c <- assertEq "peer A at both its addresses" 2 (length peerA)
    d <- assertEq "peer B present" 1 (length peerB')
    e <- assertEq "each address with its own port" [("192.168.1.10", False), ("192.168.1.99", True)]
        (sort [ (mdnsIP p, mdnsPort p == 9001) | p <- peerA ])
    pure (a && b && c && d && e)
  where
    step ref (payload, src) =
        case parseAnnouncement payload src testNow of
            Just peer | not (isSelfAnnouncement 7000 idA peer) ->
                updatePeerList ref peer testNow
            _ -> pure ()

-- | The peer list is capped at mdnsMaxPeers.
testPeerCap :: IO Bool
testPeerCap = do
    ref <- newMVar []
    mapM_ (\n -> updatePeerList ref (peer n) testNow) [1 .. mdnsMaxPeers + 5]
    peers <- getDiscoveredPeers ref
    assertEq "peer list capped" mdnsMaxPeers (length peers)
  where
    peer n = MDNSPeer
        { mdnsPubkey = BS.replicate 31 0 <> BS.singleton (fromIntegral n)
        , mdnsName = Nothing
        , mdnsIP = "10.0.0.1"
        , mdnsPort = 8000
        , mdnsLastSeen = testNow
        }

-- | Stale peers are pruned and the removed count is returned.
testPrune :: IO Bool
testPrune = do
    ref <- newMVar []
    updatePeerList ref (peerAt idA (testNow - 10)) (testNow - 10)
    updatePeerList ref (peerAt idB testNow) testNow
    -- 29s later: the 10s-stale peer is past the 30s eviction bound, the
    -- fresh peer is not.
    n <- prunePeers ref (testNow + 29)
    peers <- getDiscoveredPeers ref
    a <- assertEq "prune removed stale" 1 n
    b <- assertEq "fresh peer kept" 1 (length peers)
    pure (a && b)
  where
    peerAt pk t = MDNSPeer
        { mdnsPubkey = pk
        , mdnsName = Nothing
        , mdnsIP = "10.0.0.1"
        , mdnsPort = 8000
        , mdnsLastSeen = t
        }

-- | safeReadPort accepts only 1..65535.
testSafeReadPort :: IO Bool
testSafeReadPort = do
    a <- assertEq "safeReadPort valid" 8080 (safeReadPort "8080")
    b <- assertEq "safeReadPort empty" 0 (safeReadPort "")
    c <- assertEq "safeReadPort letters" 0 (safeReadPort "abc")
    d <- assertEq "safeReadPort zero" 0 (safeReadPort "0")
    e <- assertEq "safeReadPort too large" 0 (safeReadPort "65536")
    pure (a && b && c && d && e)

-- | addrToIP formats IPv4 and falls back for non-IPv4.
testAddrToIP :: IO Bool
testAddrToIP = do
    let a = addrToIP (addr (127, 0, 0, 1))
        b = addrToIP (NS.SockAddrInet6 1234 0 (0, 0, 0, 1) 0)
    x <- assertEq "addrToIP IPv4" "127.0.0.1" a
    y <- assertEq "addrToIP non-IPv4 non-empty" True (not (null b))
    pure (x && y)

-- | Finding: mDNS previously broadcast the raw fingerprint, allowing
-- passive cross-session correlation.
-- Fix: the TXT id is HKDF(identityKey, per-boot nonce, "UmbraVox_mDNS_v1").
-- Verified: 32-byte output, deterministic for equal inputs, different for
-- different nonces.
testDeriveEphemeralId :: IO Bool
testDeriveEphemeralId = do
    let key = BS.pack [1, 2, 3, 4]
    e1 <- deriveEphemeralId key (BS.replicate 32 0xAA)
    e2 <- deriveEphemeralId key (BS.replicate 32 0xBB)
    e3 <- deriveEphemeralId key (BS.replicate 32 0xAA)
    a <- assertEq "ephemeral id length" 32 (BS.length e1)
    b <- assertEq "ephemeral id deterministic" e1 e3
    c <- assertEq "ephemeral id varies with nonce" True (e1 /= e2)
    pure (a && b && c)

-- | L22-17: the network read from the kernel's files.
testNetworks :: IO Bool
testNetworks = do
    let head' = "Iface Destination Gateway Flags RefCnt Use Metric Mask MTU Window IRTT\n"
        def i via metric = i ++ " 00000000 " ++ via ++ " 0003 0 0 " ++ metric ++ " 00000000 0 0 0\n"
        link i dest mask = i ++ " " ++ dest ++ " 00000000 0001 0 0 100 " ++ mask ++ " 0 0 0\n"
        lan i = link i "0001A8C0" "00FFFFFF"   -- 192.168.1.0/24
        gw = "0101A8C0"                        -- 192.168.1.1
        arpLine i hw flags = "192.168.1.1 0x1 " ++ flags ++ " " ++ hw ++ " * " ++ i ++ "\n"
        arpHead = "IP address HW type Flags HW address Mask Device\n"
        arp = arpHead ++ arpLine "eth0" "AA:bb:cc:00:00:01" "0x2"
        mine = Just 0xC0A80132
        at own routes arp' flags = detectNetwork NetReader
            { nrAddress = pure own, nrRoutes = pure routes, nrArp = pure arp'
            , nrFlags = \_ -> pure flags, nrProvoke = \_ _ -> pure () }
        found i gate = LocalNet (NetInfo i 0xC0A80132 24 gate)
        mac = Just "aa:bb:cc:00:00:01"
        table = head' ++ def "eth0" gw "100" ++ lan "eth0"
    a <- at mine table arp "0x1003"
    noGw <- at mine (head' ++ lan "eth0") arp "0x1003"
    twoCards <- at mine (head' ++ def "wlan0" "0100000A" "50" ++ def "eth0" gw "100"
        ++ link "wlan0" "0000000A" "000000FF" ++ lan "eth0") arp "0x1003"
    vpn <- at mine (head' ++ "tun0 00000000 0100080A 0003 0 0 0 00000080 0 0 0\n"
        ++ "tun0 00000080 0100080A 0003 0 0 0 00000080 0 0 0\n" ++ lan "eth0" ++ def "eth0" gw "100")
        arp "0x1003"
    noEntry <- at mine table arpHead "0x1003"
    incomplete <- at mine table (arpHead ++ arpLine "eth0" "00:00:00:00:00:00" "0x0") "0x1003"
    otherCard <- at mine table (arpHead ++ arpLine "wlan0" "aa:bb:cc:00:00:01" "0x2") "0x1003"
    junk <- at mine "garbage\n\1\2 zz\neth0 x y z\n" "junk" "junk"
    nowhere <- at Nothing table arp "0x1003"
    tunnel <- at (Just 0x0A080002) (head' ++ def "tun0" "00000000" "0"
        ++ "tun0 00000000 0100080A 0003 0 0 0 00000000 0 0 0\n") arp "0x1091"
    b <- assertEq "gateway found" (found "eth0" mac) a
    c <- assertEq "no gateway, no entry, incomplete, another card's entry: none"
        (replicate 4 (found "eth0" Nothing)) [noGw, noEntry, incomplete, otherCard]
    d <- assertEq "two cards and a VPN's two halves: the address's own link" (found "eth0" mac, found "eth0" mac)
        (twoCards, vpn)
    e <- assertEq "garbage, no address, point-to-point" (NoNetwork, NoNetwork, PointToPoint "tun0")
        (junk, nowhere, tunnel)
    f <- assertEq "subnet" (True, False) (inSubnet (NetInfo "e" 0xC0A80132 24 Nothing) 0xC0A801FE
                                        , inSubnet (NetInfo "e" 0xC0A80132 24 Nothing) 0xC0A802FE)
    pure (b && c && d && e && f)
