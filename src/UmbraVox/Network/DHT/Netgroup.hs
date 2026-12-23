-- SPDX-License-Identifier: Apache-2.0
-- | What counts as one network: the address range an address is in.  Many
-- addresses of one range count as one network, so that one machine or one
-- subnet with many identities does not count as many (owner decisions N2
-- of 2026-12-17 and the announcement limit of 2026-12-22).
--
-- IPv4 is grouped by /24, IPv6 by /48; an IPv4-mapped or 6to4 IPv6 address
-- is the /24 of the IPv4 address inside it.  Private, loopback and
-- documentation addresses follow the same rule: there is no exception for
-- tests.  The prefix lengths are T01/T03 values.
module UmbraVox.Network.DHT.Netgroup
    ( Netgroup
    , netgroupOfAddress
    , netgroupOfHost
    , sockRawAddress
    , isPrivateNetgroup
    , isLoopbackNetgroup
    ) where

import Control.Exception (IOException, try)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Network.Socket as NS

-- | One network: the prefix bytes of its address range (3 for IPv4, 6 for
-- IPv6, so the two families never compare equal).
newtype Netgroup = Netgroup BS.ByteString
    deriving stock (Eq, Ord, Show)

-- | The network of a raw IP address as the transport observed it: 4 bytes
-- (IPv4) or 16 (IPv6); 'Nothing' for any other length.
netgroupOfAddress :: BS.ByteString -> Maybe Netgroup
netgroupOfAddress raw
    | BS.length raw == 4 = Just (v4 raw)
    | BS.length raw == 16 = Just (v6 raw)
    | otherwise = Nothing
  where
    v4 = Netgroup . BS.take 3
    v6 a
        | BS.take 12 a == BS.replicate 10 0 <> BS.pack [0xff, 0xff] = v4 (BS.drop 12 a)
        | BS.take 2 a == BS.pack [0x20, 0x02] = v4 (BS.drop 2 a)
        | otherwise = Netgroup (BS.take 6 a)

-- | Whether a network is one that many places use for themselves: private,
-- link-local or carrier NAT IPv4, unique local or link-local IPv6.
isPrivateNetgroup :: Netgroup -> Bool
isPrivateNetgroup (Netgroup prefix) = case BS.unpack prefix of
    [a, b, _] -> a == 10 || (a == 172 && b >= 16 && b < 32) || (a == 192 && b == 168)
        || (a == 169 && b == 254) || (a == 100 && b >= 64 && b < 128)
    a : b : _ -> a .&. 0xfe == 0xfc || (a == 0xfe && b .&. 0xc0 == 0x80)
    _ -> False

-- | Whether a network is this host's own: IPv4 127\/8, or the IPv6 @::\/48@
-- of @::1@.
isLoopbackNetgroup :: Netgroup -> Bool
isLoopbackNetgroup (Netgroup prefix) = case BS.unpack prefix of
    [a, _, _] -> a == 127
    bytes -> length bytes == 6 && all (== 0) bytes

-- | The network of a host written as an IP literal (the address part of a
-- node's @host:port@).  A name is no network ('Nothing'): it is never
-- looked up, and many names can be one machine.
netgroupOfHost :: String -> IO (Maybe Netgroup)
netgroupOfHost "" = pure Nothing
netgroupOfHost host = do
    let hints = NS.defaultHints { NS.addrFlags = [NS.AI_NUMERICHOST], NS.addrSocketType = NS.Stream }
    r <- try (NS.getAddrInfo (Just hints) (Just host) Nothing)
    pure $ case r of
        Left (_ :: IOException) -> Nothing
        Right (info : _) -> netgroupOfAddress =<< sockRawAddress (NS.addrAddress info)
        Right [] -> Nothing

-- | The raw bytes of an IPv4 or IPv6 socket address.
sockRawAddress :: NS.SockAddr -> Maybe BS.ByteString
sockRawAddress (NS.SockAddrInet _ host) =
    let (a, b, c, d) = NS.hostAddressToTuple host
    in Just (BS.pack [a, b, c, d])
sockRawAddress (NS.SockAddrInet6 _ _ host _) =
    let (a, b, c, d, e, f, g, h) = NS.hostAddress6ToTuple host
        w16 w = [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]
    in Just (BS.pack (concatMap w16 [a, b, c, d, e, f, g, h]))
sockRawAddress _ = Nothing
