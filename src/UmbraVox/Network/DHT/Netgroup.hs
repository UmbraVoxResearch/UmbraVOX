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
    ) where

import qualified Data.ByteString as BS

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
