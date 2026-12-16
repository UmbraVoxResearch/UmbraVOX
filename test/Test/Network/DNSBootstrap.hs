-- SPDX-License-Identifier: Apache-2.0
-- | DHT bootstrap from DNS TXT (owner decision 2026-12-16, part of T03).
--
-- The answers here are built by this module's own encoder, written apart
-- from the client's ('UmbraVox.Network.DHT.DNSBootstrap'), and the query is
-- checked against bytes written out by hand.  The parser is tested on good
-- answers and on each refusal: wrong ID, not an answer, truncation (TC),
-- NXDOMAIN, another question, short data, bad compression pointers, bad TXT
-- strings.  The resolver is tested against servers on loopback: a good one,
-- a silent one before a good one, one that sends a wrong-ID answer first
-- (dropped), one with a malformed entry (refused) and none at all.
module Test.Network.DNSBootstrap (runTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (SomeException, bracket, try)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Network.DHT.DNSBootstrap

runTests :: IO Bool
runTests = do
    putStrLn "[DNS bootstrap] Running DHT bootstrap from DNS TXT tests..."
    results <- sequence
        [ testRecordName
        , testQueryBytes
        , testParseGood
        , testParseRefusals
        , testEntries
        , testNameservers
        , testLookupGood
        , testLookupSilentThenGood
        , testLookupWrongIdDropped
        , testLookupMalformedRefused
        , testLookupNoServer
        ]
    let passed = length (filter id results)
    putStrLn ("[DNS bootstrap] " ++ show passed ++ "/" ++ show (length results) ++ " passed.")
    pure (and results)

------------------------------------------------------------------------
-- Independent encoder for answers
------------------------------------------------------------------------

w16 :: Int -> ByteString
w16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral w]

name :: [String] -> ByteString
name ls = BS.concat [ BS.cons (fromIntegral (length l)) (C8.pack l) | l <- ls ] <> BS.singleton 0

qn :: [String]
qn = ["_umbravox-dht", "example", "org"]

-- | An answer: header, the question for @q@, then the records.
answer :: Int -> Int -> [String] -> [ByteString] -> ByteString
answer qid flags q rrs = BS.concat
    ([w16 qid, w16 flags, w16 1, w16 (length rrs), w16 0, w16 0, name q, w16 16, w16 1] ++ rrs)

-- | A record whose owner is a pointer to the question name (offset 12).
rr :: Int -> ByteString -> ByteString
rr ty rdata = BS.concat [w16 0xC00C, w16 ty, w16 1, BS.pack [0, 0, 1, 44], w16 (BS.length rdata), rdata]

txt :: [String] -> ByteString
txt = rr 16 . BS.concat . map (\s -> BS.cons (fromIntegral (length s)) (C8.pack s))

key :: Char -> String
key = replicate 64

spec1, spec2 :: String
spec1 = "198.51.100.7:7001#" ++ key 'a'
spec2 = "[2001:db8::1]:7002#" ++ key 'b'

goodAnswer :: Int -> ByteString
goodAnswer qid = answer qid 0x8180 qn
    [ txt ["umbravox-dht=" ++ spec1]
    , txt ["v=spf1 -all"]                               -- other TXT: ignored
    , rr 5 (name ["other", "example", "org"])           -- CNAME: skipped
    , txt ["umbravox-dht=[2001:db8::1]", ":7002#" ++ key 'b'] ]   -- two strings, joined

------------------------------------------------------------------------
-- Pure parts
------------------------------------------------------------------------

testRecordName :: IO Bool
testRecordName = assertEq "record name: case, trailing dot, refusals"
    [Right qn, Left True, Left True, Left True, Left True, Left True]
    (map (either (const (Left True)) Right . bootstrapRecordName)
        [ "Example.ORG.", "", "bad_name.org", "-a.org"
        , replicate 64 'a' ++ ".org", concat (replicate 60 "abcd.") ++ "org" ])

testQueryBytes :: IO Bool
testQueryBytes = assertEq "query bytes (RD, one TXT/IN question, EDNS0 1232)"
    (BS.pack ([0x12, 0x34, 0x01, 0x00, 0, 1, 0, 0, 0, 0, 0, 1, 13]
        ++ map (fromIntegral . fromEnum) "_umbravox-dht" ++ [1, 0x61, 2, 0x69, 0x6f, 0]
        ++ [0, 16, 0, 1, 0, 0, 41, 0x04, 0xD0, 0, 0, 0, 0, 0, 0]))
    (encodeTXTQuery 0x1234 ["_umbravox-dht", "a", "io"])

testParseGood :: IO Bool
testParseGood = do
    let upper = answer 7 0x8180 (map (map toUpperAscii) qn) [txt ["umbravox-dht=" ++ spec1]]
    a <- assertEq "parse: TXT records at the name, strings joined, others skipped"
        (Right (map C8.pack ["umbravox-dht=" ++ spec1, "v=spf1 -all", "umbravox-dht=" ++ spec2]))
        (parseTXTResponse 7 qn (goodAnswer 7))
    b <- assertEq "parse: names compare without case"
        (Right [C8.pack ("umbravox-dht=" ++ spec1)]) (parseTXTResponse 7 qn upper)
    pure (a && b)
  where
    toUpperAscii c = if c >= 'a' && c <= 'z' then toEnum (fromEnum c - 32) else c

testParseRefusals :: IO Bool
testParseRefusals = assertEq "parse: every malformed or foreign answer is refused"
    (replicate (length cases) True)
    (map (\m -> isLeft (parseTXTResponse 7 qn m)) cases)
  where
    good = txt ["umbravox-dht=" ++ spec1]
    cases =
        [ answer 8 0x8180 qn [good]                          -- wrong ID
        , answer 7 0x0180 qn [good]                          -- QR clear: a query
        , answer 7 0x8380 qn [good]                          -- TC set
        , answer 7 0x8183 qn []                              -- NXDOMAIN
        , answer 7 0x8182 qn []                              -- SERVFAIL
        , answer 7 0x8180 ["_umbravox-dht", "evil", "org"] [good]   -- another question
        , BS.take 40 (answer 7 0x8180 qn [good])             -- cut short
        , BS.take 11 (answer 7 0x8180 qn [])                 -- shorter than a header
        , answer 7 0x8180 qn [BS.concat [w16 0xC0FF, w16 16, w16 1, BS.pack [0,0,0,0], w16 0]]  -- pointer forward
        -- a pointer to itself (the answer section starts at offset 43)
        , answer 7 0x8180 qn [BS.concat [w16 (0xC000 + 43), w16 16, w16 1, BS.pack [0,0,0,0], w16 0]]
        , answer 7 0x8180 qn [BS.concat [w16 0xC000, w16 16]] -- a record cut short
        , answer 7 0x8180 qn [rr 16 (BS.pack [9, 0x61])]     -- TXT string longer than its record
        , answer 7 0x8180 qn [BS.pack [0x80, 0]]             -- reserved label type
        , BS.take (BS.length (goodAnswer 7) - 3) (goodAnswer 7)  -- last record cut short
        ]

testEntries :: IO Bool
testEntries = do
    a <- assertEq "entries: prefixed only, duplicates removed"
        (Right [spec1, spec2])
        (bootstrapEntries (map C8.pack ["umbravox-dht=" ++ spec1, "x=1", "umbravox-dht=" ++ spec2
                                       , "umbravox-dht=" ++ spec1]))
    b <- assertEq "entries: none is refused" True (isLeft (bootstrapEntries [C8.pack "x=1"]))
    c <- assertEq "entries: more than 16 is refused" True
        (isLeft (bootstrapEntries
            [ C8.pack ("umbravox-dht=10.0.0." ++ show i ++ ":1#" ++ key 'c') | i <- [1 .. 17 :: Int] ]))
    pure (a && b && c)

testNameservers :: IO Bool
testNameservers = assertEq "resolv.conf: numeric nameservers, no zone index, at most three"
    ["10.0.0.1", "2001:db8::53", "10.0.0.2"]
    (parseNameservers (unlines
        [ "# comment", "search example.org", "nameserver 10.0.0.1", "nameserver fe80::1%eth0"
        , "nameserver 2001:db8::53", "nameserver 10.0.0.2", "nameserver 10.0.0.3" ]))

------------------------------------------------------------------------
-- Resolver against loopback servers
------------------------------------------------------------------------

-- | Run @act@ with a one-shot server on 127.0.0.1:@port@: it reads one query
-- and sends the datagrams that @reply@ makes from the query's ID (@Nothing@:
-- it never answers).  The thread that owns the socket closes it; @act@ is
-- followed by a bounded wait for that thread.
withServer :: Int -> Maybe (Int -> [ByteString]) -> IO a -> IO a
withServer port reply act = do
    addr : _ <- NS.getAddrInfo (Just NS.defaultHints
        { NS.addrFlags = [NS.AI_NUMERICHOST], NS.addrSocketType = NS.Datagram })
        (Just "127.0.0.1") (Just (show port))
    done <- newEmptyMVar
    ready <- newEmptyMVar
    _ <- forkIO $ do
        r <- try $ bracket (NS.openSocket addr) NS.close $ \sock -> do
            NS.bind sock (NS.addrAddress addr)
            putMVar ready ()
            got <- timeout 5000000 (NSB.recvFrom sock 4096)
            case (got, reply) of
                (Just (q, from), Just mk) | BS.length q >= 2 ->
                    let qid = fromIntegral (BS.index q 0) * 256 + fromIntegral (BS.index q 1)
                    in mapM_ (\dg -> NSB.sendTo sock dg from) (mk qid)
                _ -> pure ()
        _ <- tryPutMVar ready ()   -- also when bind failed; the lookup then fails
        putMVar done (r :: Either SomeException ())
    takeMVar ready
    x <- act
    _ <- timeout 6000000 (takeMVar done)
    pure x

testLookupGood :: IO Bool
testLookupGood = do
    r <- withServer 19891 (Just (\i -> [goodAnswer i])) $
        lookupBootstrapSpecsVia [("127.0.0.1", "19891")] "example.org"
    assertEq "lookup: entries from a good answer" (Right [spec1, spec2]) r

testLookupSilentThenGood :: IO Bool
testLookupSilentThenGood = do
    r <- withServer 19892 Nothing $ withServer 19893 (Just (\i -> [goodAnswer i])) $
        lookupBootstrapSpecsVia [("127.0.0.1", "19892"), ("127.0.0.1", "19893")] "example.org"
    assertEq "lookup: a silent server is passed over after 2 s" (Right [spec1, spec2]) r

testLookupWrongIdDropped :: IO Bool
testLookupWrongIdDropped = do
    let forged i = answer ((i + 1) `mod` 65536) 0x8180 qn [txt ["umbravox-dht=203.0.113.9:1#" ++ key 'e']]
    r <- withServer 19894 (Just (\i -> [forged i, goodAnswer i])) $
        lookupBootstrapSpecsVia [("127.0.0.1", "19894")] "example.org"
    assertEq "lookup: an answer with another ID is dropped" (Right [spec1, spec2]) r

testLookupMalformedRefused :: IO Bool
testLookupMalformedRefused = do
    let bad i = answer i 0x8180 qn [txt ["umbravox-dht=" ++ spec1], txt ["umbravox-dht=198.51.100.8:7003#abcd"]]
    r <- withServer 19895 (Just (\i -> [bad i])) $
        lookupBootstrapSpecsVia [("127.0.0.1", "19895")] "example.org"
    assertEq "lookup: one malformed entry refuses the answer" True
        (either ("malformed" `isInfixOf`) (const False) r)

testLookupNoServer :: IO Bool
testLookupNoServer = do
    r <- lookupBootstrapSpecsVia [("127.0.0.1", "19896")] "example.org"
    assertEq "lookup: no server is an error" True (isLeft r)
