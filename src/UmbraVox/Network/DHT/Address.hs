-- SPDX-License-Identifier: Apache-2.0
-- | DHT node addresses: parsing, scope and network prefix (security review
-- 2026-12-18, defects 1, 2, 4 and 5; doc/recovery/NODE-EXCHANGE.md
-- section 3).
--
-- * 'parseHostPort' is the one parser of @host:port@ and @[v6]:port@; the
--   dialer and every check below use it, so a check reads the host that is
--   dialled.
-- * An address learned from the network ('learnableFrom') must name a
--   numeric IP: a DNS name could resolve anywhere (to 127.0.0.1 or a LAN
--   host), and resolving a name unique to the victim would tell the
--   attacker's name server who asked.  It is never more local than the
--   address of the node that sent it: a public node can name only public
--   addresses, a LAN node LAN or public ones, a loopback node any.
--   Unspecified, multicast, reserved and IPv4-compatible IPv6 addresses
--   are never taken; an IPv4-mapped IPv6 address is read as its IPv4
--   address.
-- * 'prefixKey' groups addresses by network: IPv4 /24, IPv6 /48 (one IPv6
--   host gets 2^64 addresses, so addresses are never counted one by one).
--   Loopback has no prefix and is exempt from the per-prefix limits: only
--   processes on this machine reach it, and a remote node cannot make us
--   take a loopback address.
module UmbraVox.Network.DHT.Address
    ( IPAddr(..)
    , Scope(..)
    , parseHostPort
    , parseIP
    , addressIP
    , ipScope
    , addressScope
    , learnableFrom
    , prefixKey
    , addressPrefix
    , sockAddrPrefix
    ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.Word (Word16, Word32)
import qualified Network.Socket as NS

-- | A numeric IP address.
data IPAddr
    = IPv4 !Word32
    | IPv6 ![Word16]  -- ^ eight groups
    deriving stock (Eq, Show)

-- | How far an address reaches.
data Scope
    = ScopeUnusable  -- ^ unspecified, multicast, reserved or malformed
    | ScopeLoopback
    | ScopePrivate   -- ^ LAN, link-local, carrier-grade NAT, unique local
    | ScopePublic
    | ScopeName      -- ^ a DNS name other than @localhost@
    deriving stock (Eq, Show)

-- | Split @host:port@ or @[v6]:port@ (an optional @#key@ must be removed
-- first).  A bare IPv6 literal is ambiguous and refused; the port is
-- 1..65535.
parseHostPort :: String -> Maybe (String, Int)
parseHostPort s =
    let (revPort, revHost) = break (== ':') (reverse s)
    in case revHost of
        []       -> Nothing
        (_:host) -> check (reverse host) (reverse revPort)
  where
    check host portStr
        | null host || null portStr = Nothing
        | not (all isDigit portStr) || length portStr > 5 = Nothing
        | ':' `elem` strippedHost && not (isBracketed host) = Nothing
        | otherwise = case reads portStr :: [(Int, String)] of
            [(port, "")] | port >= 1 && port <= 65535 -> Just (strippedHost, port)
            _ -> Nothing
      where
        strippedHost = stripBrackets host
    isBracketed ('[':_) = True
    isBracketed _       = False
    stripBrackets ('[':rest) | not (null rest) && last rest == ']' = init rest
    stripBrackets h = h

-- | A numeric IPv4 or IPv6 address (no zone, no leading zeros in IPv4).
parseIP :: String -> Maybe IPAddr
parseIP s = case parseV4 s of
    Just w  -> Just (IPv4 w)
    Nothing -> normaliseV6 <$> parseV6 s

-- | An IPv4-mapped IPv6 address is its IPv4 address.
normaliseV6 :: [Word16] -> IPAddr
normaliseV6 gs = case gs of
    [0, 0, 0, 0, 0, 0xffff, hi, lo] ->
        IPv4 ((fromIntegral hi `shiftL` 16) .|. fromIntegral lo)
    _ -> IPv6 gs

parseV4 :: String -> Maybe Word32
parseV4 s = case splitOn '.' s of
    parts@[_, _, _, _] -> foldl (\acc o -> (acc `shiftL` 8) .|. o) 0 <$> mapM octet parts
    _ -> Nothing
  where
    octet p
        | null p || length p > 3 || not (all isDigit p) = Nothing
        | length p > 1 && take 1 p == "0" = Nothing
        | otherwise = let v = read p :: Int
                      in if v > 255 then Nothing else Just (fromIntegral v)

parseV6 :: String -> Maybe [Word16]
parseV6 s = case breakDouble s of
    Nothing -> groupsOf s >>= exactly 8
    Just (l, r) -> do
        a <- optionalGroups l
        b <- optionalGroups r
        let n = length a + length b
        if n > 7 then Nothing else Just (a ++ replicate (8 - n) 0 ++ b)
  where
    exactly k g = if length g == k then Just g else Nothing
    optionalGroups part = if null part then Just [] else groupsOf part

-- | Split at the first @::@.
breakDouble :: String -> Maybe (String, String)
breakDouble = go []
  where
    go acc (':' : ':' : rest) = Just (reverse acc, rest)
    go acc (c : rest) = go (c : acc) rest
    go _ [] = Nothing

-- | Colon-separated hex groups, the last one possibly a dotted IPv4.
groupsOf :: String -> Maybe [Word16]
groupsOf s = case reverse (splitOn ':' s) of
    (lastPart : restRev) | '.' `elem` lastPart -> do
        v4 <- parseV4 lastPart
        hs <- mapM hexGroup (reverse restRev)
        Just (hs ++ [fromIntegral (v4 `shiftR` 16), fromIntegral (v4 .&. 0xffff)])
    parts -> mapM hexGroup (reverse parts)
  where
    hexGroup g
        | null g || length g > 4 || not (all isHexDigit g) = Nothing
        | otherwise = Just (foldl (\a c -> a * 16 + fromIntegral (digitToInt c)) 0 g)

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (a, [])       -> [a]
    (a, _ : rest) -> a : splitOn c rest

-- | The scope of a numeric address.
ipScope :: IPAddr -> Scope
ipScope (IPv4 w) = v4Scope w
ipScope (IPv6 gs) = v6Scope gs

v4Scope :: Word32 -> Scope
v4Scope w
    | a == 0 = ScopeUnusable
    | a == 127 = ScopeLoopback
    | isPrivateV4 a b = ScopePrivate
    | a >= 224 = ScopeUnusable
    | otherwise = ScopePublic
  where
    a = w `shiftR` 24
    b = (w `shiftR` 16) .&. 0xff

-- | 10/8, 172.16/12, 192.168/16, 169.254/16 and 100.64/10.
isPrivateV4 :: Word32 -> Word32 -> Bool
isPrivateV4 a b = or
    [ a == 10
    , a == 172 && b .&. 0xf0 == 16
    , a == 192 && b == 168
    , a == 169 && b == 254
    , a == 100 && b .&. 0xc0 == 64
    ]

v6Scope :: [Word16] -> Scope
v6Scope gs
    | gs == [0, 0, 0, 0, 0, 0, 0, 1] = ScopeLoopback
    | take 6 gs == replicate 6 0 = ScopeUnusable  -- :: and IPv4-compatible
    | first .&. 0xff00 == 0xff00 = ScopeUnusable  -- multicast
    | first .&. 0xfe00 == 0xfc00 = ScopePrivate   -- unique local
    | first .&. 0xffc0 == 0xfe80 = ScopePrivate   -- link-local
    | otherwise = ScopePublic
  where
    first = case gs of
        (g : _) -> g
        []      -> 0

-- | The numeric IP of a node address (@host:port@, optionally @#key@).
addressIP :: String -> Maybe IPAddr
addressIP addr = parseHostPort (takeWhile (/= '#') addr) >>= parseIP . fst

-- | The scope of a node address; a malformed one is unusable.
addressScope :: String -> Scope
addressScope addr = case parseHostPort (takeWhile (/= '#') addr) of
    Nothing -> ScopeUnusable
    Just (host, _) -> case parseIP host of
        Just ip -> ipScope ip
        Nothing | host == "localhost" -> ScopeLoopback
                | otherwise -> ScopeName

-- | Whether a node address received from the node at @sender@ may be
-- dialled: a numeric IP no more local than the sender.
learnableFrom :: String -> String -> Bool
learnableFrom sender cand = case addressIP cand of
    Nothing -> False
    Just ip -> ipScope ip `elem` allowedFrom (addressScope sender)
  where
    allowedFrom ScopeLoopback = [ScopeLoopback, ScopePrivate, ScopePublic]
    allowedFrom ScopePrivate  = [ScopePrivate, ScopePublic]
    allowedFrom ScopePublic   = [ScopePublic]
    allowedFrom ScopeName     = [ScopePublic]
    allowedFrom ScopeUnusable = []

-- | The network of an address: IPv4 /24, IPv6 /48; loopback has none.
prefixKey :: IPAddr -> Maybe String
prefixKey ip | ipScope ip == ScopeLoopback = Nothing
prefixKey (IPv4 w) = Just ("4/" ++ show (w `shiftR` 8))
prefixKey (IPv6 gs) = Just ("6/" ++ show (take 3 gs))

-- | The network of a node address; a DNS name is its own network, an
-- empty or malformed address and loopback have none.
addressPrefix :: String -> Maybe String
addressPrefix addr = case parseHostPort (takeWhile (/= '#') addr) of
    Nothing -> Nothing
    Just (host, _) -> case parseIP host of
        Just ip -> prefixKey ip
        Nothing | host == "localhost" -> Nothing
                | otherwise -> Just ("name/" ++ host)

-- | The network of a connected socket's peer; loopback has none.
sockAddrPrefix :: NS.SockAddr -> Maybe String
sockAddrPrefix (NS.SockAddrInet _ h) =
    let (a, b, c, d) = NS.hostAddressToTuple h
        w = foldl (\acc o -> (acc `shiftL` 8) .|. fromIntegral o) 0 [a, b, c, d]
    in prefixKey (IPv4 w)
sockAddrPrefix (NS.SockAddrInet6 _ _ h _) =
    let (a, b, c, d, e, f, g, i) = NS.hostAddress6ToTuple h
    in prefixKey (normaliseV6 [a, b, c, d, e, f, g, i])
sockAddrPrefix _ = Nothing
