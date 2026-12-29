-- SPDX-License-Identifier: Apache-2.0
-- | DHT bootstrap nodes from a DNS TXT record (owner decision 2026-12-16,
-- part of T03; MVP).
--
-- The record is @_umbravox-dht.\<domain\>@; each TXT record holds one entry
-- @umbravox-dht=host:port#keyhex@ (the 'parseBootstrapNode' format; the
-- strings of one record are joined).  Other TXT records at that name are
-- ignored.  The domain is configured only (the @dht_bootstrap_dns@ option,
-- owner decision): without it nothing is queried.
--
-- The record is plain, not signed (the owner's choice).  The Noise IK key in
-- each entry stops impersonation of a listed node, but an answer that is
-- spoofed or altered in transit can point a new node at attacker-run nodes
-- (an eclipse of that node), and the query tells the resolver that the user
-- runs UmbraVOX.  Both are accepted in the decision.
--
-- The client is our own and minimal (owner decision 2026-12-16): one TXT
-- query over UDP to each nameserver of @/etc/resolv.conf@ in turn (at most
-- three, numeric addresses only), a fresh random 16-bit ID and a fresh
-- ephemeral port per query, EDNS0 with a 1232-byte payload, a 2 s wait per
-- server, and a strict, bounded parser.  An answer counts only if its ID,
-- flags and question match the query; a datagram with another ID is
-- dropped.  A truncated answer is an error (no TCP fallback).  Every
-- failure is an error: the caller does not start the DHT on a configured
-- source that failed.
module UmbraVox.Network.DHT.DNSBootstrap
    ( bootstrapRecordName
    , encodeTXTQuery
    , parseTXTResponse
    , bootstrapEntries
    , parseNameservers
    , lookupBootstrapSpecs
    , lookupBootstrapSpecsVia
    , maxBootstrapEntries
    , ednsPayloadSize
    ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import Data.Bits ((.&.), shiftR, testBit)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isAsciiLower, isDigit, toLower)
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub)
import Data.Maybe (fromMaybe)
import Data.Word (Word16)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Timeout (timeout)
import UmbraVox.Network.ProxyState (proxyInUse)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT.Service (parseBootstrapNode)

-- | At most this many entries; a record set with more is refused.
maxBootstrapEntries :: Int
maxBootstrapEntries = 16

-- | EDNS0 UDP payload size advertised in the query (the DNS flag day value).
ednsPayloadSize :: Int
ednsPayloadSize = 1232

entryPrefix :: String
entryPrefix = "umbravox-dht="

------------------------------------------------------------------------
-- Names and queries
------------------------------------------------------------------------

-- | The lower-case labels of @_umbravox-dht.\<domain\>@, or why the domain
-- is refused.  One trailing dot is allowed; labels are letters, digits and
-- inner hyphens, 1-63 bytes; the whole name at most 253 bytes.
bootstrapRecordName :: String -> Either String [String]
bootstrapRecordName domain0
    | null domain = Left "empty DNS bootstrap domain"
    | any badLabel labels = Left ("invalid DNS bootstrap domain: " ++ show domain0)
    | length (intercalate "." full) > 253 = Left "DNS bootstrap domain too long"
    | otherwise = Right full
  where
    domain = map toLower (stripDot domain0)
    labels = splitDots domain
    full = "_umbravox-dht" : labels
    stripDot d = case reverse d of
        '.' : rest -> reverse rest
        _ -> d
    badLabel l = null l || length l > 63 || not (all okChar l)
        || "-" `isPrefixOf` l || "-" `isSuffixOf` l
    okChar c = isAsciiLower c || isDigit c || c == '-'

splitDots :: String -> [String]
splitDots s = case break (== '.') s of
    (a, []) -> [a]
    (a, _ : rest) -> a : splitDots rest

-- | A recursive TXT/IN query for the given labels, with an EDNS0 OPT record.
encodeTXTQuery :: Word16 -> [String] -> ByteString
encodeTXTQuery qid labels = BS.concat
    [ word16 qid, word16 0x0100          -- ID; RD set
    , word16 1, word16 0, word16 0, word16 1   -- QD AN NS AR
    , encodeName labels, word16 16, word16 1   -- TXT, IN
    , BS.singleton 0, word16 41, word16 (fromIntegral ednsPayloadSize)
    , BS.pack [0, 0, 0, 0], word16 0 ]  -- OPT: root, type 41, size, TTL 0, no data

encodeName :: [String] -> ByteString
encodeName labels =
    BS.concat [ BS.cons (fromIntegral (length l)) (C8.pack l) | l <- labels ]
        <> BS.singleton 0

word16 :: Word16 -> ByteString
word16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral w]

------------------------------------------------------------------------
-- Answers
------------------------------------------------------------------------

u8 :: ByteString -> Int -> Either String Int
u8 bs i
    | i >= 0 && i < BS.length bs = Right (fromIntegral (BS.index bs i))
    | otherwise = Left "answer truncated"

u16 :: ByteString -> Int -> Either String Int
u16 bs i = (\a b -> a * 256 + b) <$> u8 bs i <*> u8 bs (i + 1)

-- | Read the name at an offset: its lower-case labels and the offset after
-- it.  A compression pointer must point before itself (so reading ends);
-- at most 64 pointers and 255 bytes of name.
readName :: ByteString -> Int -> Either String ([String], Int)
readName msg = go [] 0 (0 :: Int) Nothing
  where
    go acc len jumps after i = do
        b <- u8 msg i
        case b .&. 0xC0 of
            0x00
                | b == 0 -> Right (reverse acc, fromMaybe (i + 1) after)
                | otherwise -> do
                    let label = BS.take b (BS.drop (i + 1) msg)
                        len' = len + b + 1
                    when (BS.length label /= b) (Left "answer truncated")
                    when (len' > 255) (Left "name too long")
                    go (map toLower (C8.unpack label) : acc) len' jumps after (i + 1 + b)
            0xC0 -> do
                lo <- u8 msg (i + 1)
                let target = (b .&. 0x3F) * 256 + lo
                when (target >= i || jumps >= 64) (Left "bad compression pointer")
                go acc len (jumps + 1) (Just (fromMaybe (i + 2) after)) target
            _ -> Left "bad label type"

-- | The TXT/IN records at the queried name in an answer to query @qid@ for
-- @qname@ (each record's strings joined).  Records of other types or at
-- other names (a CNAME, say) are skipped; the authority and additional
-- sections are not read.
parseTXTResponse :: Word16 -> [String] -> ByteString -> Either String [ByteString]
parseTXTResponse qid qname msg = do
    when (BS.length msg < 12) (Left "answer too short")
    rid <- u16 msg 0
    flags <- u16 msg 2
    qd <- u16 msg 4
    an <- u16 msg 6
    when (rid /= fromIntegral qid) (Left "answer ID does not match the query")
    unless (testBit flags 15) (Left "not an answer")
    when ((flags `shiftR` 11) .&. 0xF /= 0) (Left "unexpected opcode")
    when (testBit flags 9) (Left "answer truncated (TC set); no TCP fallback")
    case flags .&. 0xF of
        0 -> pure ()
        3 -> Left "no such name (NXDOMAIN)"
        rc -> Left ("resolver error, RCODE " ++ show rc)
    when (qd /= 1) (Left "answer does not hold exactly one question")
    (name, i) <- readName msg 12
    qt <- u16 msg i
    qc <- u16 msg (i + 2)
    when (name /= qname || qt /= 16 || qc /= 1) (Left "answer is for another question")
    answers an (i + 4) []
  where
    answers :: Int -> Int -> [ByteString] -> Either String [ByteString]
    answers 0 _ acc = Right (reverse acc)
    answers n i acc = do
        (name, j) <- readName msg i
        ty <- u16 msg j
        cl <- u16 msg (j + 2)
        rdlen <- u16 msg (j + 8)
        let start = j + 10
            end = start + rdlen
        when (end > BS.length msg) (Left "answer truncated")
        if name == qname && ty == 16 && cl == 1
            then do
                txt <- txtStrings (BS.take rdlen (BS.drop start msg))
                answers (n - 1) end (txt : acc)
            else answers (n - 1) end acc

-- | The character-strings of one TXT record, joined; they must fill it exactly.
txtStrings :: ByteString -> Either String ByteString
txtStrings = go []
  where
    go acc r = case BS.uncons r of
        Nothing -> Right (BS.concat (reverse acc))
        Just (l, rest)
            | BS.length rest < fromIntegral l -> Left "bad TXT record"
            | otherwise -> go (BS.take (fromIntegral l) rest : acc) (BS.drop (fromIntegral l) rest)

-- | The bootstrap specifications in a set of TXT records: the records that
-- start with @umbravox-dht=@, without it, duplicates removed.  None, or more
-- than 'maxBootstrapEntries', is an error.
bootstrapEntries :: [ByteString] -> Either String [String]
bootstrapEntries records
    | null specs = Left "no umbravox-dht entries in the TXT record set"
    | length specs > maxBootstrapEntries =
        Left ("more than " ++ show maxBootstrapEntries ++ " umbravox-dht entries")
    | otherwise = Right specs
  where
    specs = nub [ drop (length entryPrefix) s
                | r <- records, let s = C8.unpack r, entryPrefix `isPrefixOf` s ]

------------------------------------------------------------------------
-- Resolver
------------------------------------------------------------------------

-- | The nameserver addresses of a resolv.conf text: numeric addresses of
-- @nameserver@ lines, without a zone index, at most three (glibc's limit).
parseNameservers :: String -> [String]
parseNameservers conf = take 3
    [ addr | l <- lines conf, ("nameserver" : addr : _) <- [words l], '%' `notElem` addr ]

-- | The bootstrap specifications published for a domain, from the system's
-- nameservers (@/etc/resolv.conf@).
lookupBootstrapSpecs :: String -> IO (Either String [String])
lookupBootstrapSpecs domain = proxyInUse >>= \proxied ->
    -- A query to the name server would go around the proxy.
    if proxied then pure (Right []) else askSystemServers domain

askSystemServers :: String -> IO (Either String [String])
askSystemServers domain = do
    conf <- try (BS.readFile "/etc/resolv.conf")
    case parseNameservers . C8.unpack <$> conf of
        Left (_ :: IOException) -> pure (Left "DNS bootstrap: cannot read /etc/resolv.conf")
        Right [] -> pure (Left "DNS bootstrap: no nameserver in /etc/resolv.conf")
        Right servers -> lookupBootstrapSpecsVia [ (s, "53") | s <- servers ] domain

-- | 'lookupBootstrapSpecs' against the given (numeric host, port) servers,
-- tried in turn until one gives a usable answer.  Every entry must parse as
-- a bootstrap node; one malformed entry refuses the answer.
lookupBootstrapSpecsVia :: [(String, String)] -> String -> IO (Either String [String])
lookupBootstrapSpecsVia servers domain = case bootstrapRecordName domain of
    Left e -> pure (Left e)
    Right qname -> tryServers qname servers []
  where
    tryServers _ [] errs = pure (Left ("DNS bootstrap lookup failed: " ++ intercalate "; " (reverse errs)))
    tryServers qname (s@(host, _) : rest) errs = do
        r <- queryServer s qname
        checked <- either (pure . Left) checkSpecs (r >>= bootstrapEntries)
        case checked of
            Right specs -> pure (Right specs)
            Left e -> tryServers qname rest ((host ++ ": " ++ e) : errs)
    checkSpecs specs = do
        parsed <- mapM parseBootstrapNode specs
        pure $ case [ spec | (spec, Nothing) <- zip specs parsed ] of
            [] -> Right specs
            bad -> Left ("malformed entry " ++ show (take 1 bad))

-- | One query to one server: a fresh socket (ephemeral port) and ID; wait
-- 2 s for an answer with that ID, dropping other datagrams (at most 8).
queryServer :: (String, String) -> [String] -> IO (Either String [ByteString])
queryServer (host, port) qname = do
    r <- try $ do
        let hints = NS.defaultHints
                { NS.addrFlags = [NS.AI_NUMERICHOST, NS.AI_NUMERICSERV]
                , NS.addrSocketType = NS.Datagram }
        addrs <- NS.getAddrInfo (Just hints) (Just host) (Just port)
        case addrs of
            [] -> pure (Left "no address")
            addr : _ -> bracket (NS.openSocket addr) NS.close $ \sock -> do
                NS.connect sock (NS.addrAddress addr)
                qid <- randomId
                NSB.sendAll sock (encodeTXTQuery qid qname)
                fromMaybe (Left "no answer within 2 s")
                    <$> timeout 2000000 (await sock qid (8 :: Int))
    pure $ case r of
        Left (e :: IOException) -> Left ("network error: " ++ show e)
        Right x -> x
  where
    await sock qid n = do
        dg <- NSB.recv sock 4096
        case parseTXTResponse qid qname dg of
            Left "answer ID does not match the query" | n > 1 -> await sock qid (n - 1)
            other -> pure other
    randomId = do
        b <- BS.unpack <$> randomBytes 2
        pure $ case b of
            [hi, lo] -> fromIntegral hi * 256 + fromIntegral lo
            _ -> 0
