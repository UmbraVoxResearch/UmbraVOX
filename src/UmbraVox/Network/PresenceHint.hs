-- SPDX-License-Identifier: Apache-2.0
-- | What a presence record tells its one reader (T04 package 1, item 3).
--
-- A presence v2 record ("UmbraVox.Network.DHT.Presence") is encrypted for
-- one contact; its plaintext is a sequence of hints:
--
--   * 'DirectHint': an address to dial (the endpoint format of
--     cards and rendezvous records, entry version 1);
--   * 'ViaRelay': reach me through this relay (entry version 2): the
--     reader derives the rendezvous id of this slot for that relay and
--     joins it;
--   * 'RelayOffer' (entry version 3): "I relay for you", which former
--     versions sent.  It still decodes and is ignored; none is sent now.
--
-- Every hint is untrusted: an address still has to pass the pinned
-- handshake, and a relay is authenticated by its key but trusted with
-- nothing it can read.
--
-- > entry   = "UVEP1" || version(1) || hostLen(1) || host || BE16 port [|| key(32)]
-- > version 1: direct, no key;  2: via relay;  3: relay offer (ignored)
module UmbraVox.Network.PresenceHint
    ( PresenceHint(..)
    , encodeHints
    , decodeHints
    , directEndpoints
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word8)

import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.Rendezvous.Client (encodeEndpointPayload)

data PresenceHint
    = DirectHint !InvEndpoint
    | ViaRelay !RelayEntry
    | RelayOffer !RelayEntry
    deriving stock (Eq, Show)

magic :: ByteString
magic = "UVEP1"

relayEntry :: Word8 -> RelayEntry -> ByteString
relayEntry v e =
    magic <> BS.pack [v, fromIntegral (BS.length host)] <> host
        <> BS.pack [fromIntegral (rePort e `div` 256), fromIntegral (rePort e `mod` 256)]
        <> reKey e
  where
    host = C8.pack (reHost e)

-- | Encode hints; 'Nothing' if any host is empty or longer than 255 bytes,
-- a port is out of range or a relay key is not 32 bytes.
encodeHints :: [PresenceHint] -> Maybe ByteString
encodeHints hints
    | all valid hints = Just (BS.concat (map enc hints))
    | otherwise = Nothing
  where
    enc (DirectHint ep) = encodeEndpointPayload ep
    enc (ViaRelay e) = relayEntry 2 e
    enc (RelayOffer e) = relayEntry 3 e
    valid (DirectHint ep) = hostOk (invHost ep) && invPort ep >= 1
    valid (ViaRelay e) = relayOk e
    valid (RelayOffer e) = relayOk e
    relayOk e = hostOk (reHost e) && rePort e >= 1 && rePort e <= 65535
        && BS.length (reKey e) == 32
    hostOk h = not (null h) && BS.length (C8.pack h) <= 255

-- | Strict decoder: the whole payload must be well-formed entries, at
-- least one.
decodeHints :: ByteString -> Maybe [PresenceHint]
decodeHints = go []
  where
    go acc bs
        | BS.null bs = if null acc then Nothing else Just (reverse acc)
        | BS.length bs < BS.length magic + 2 = Nothing
        | BS.take (BS.length magic) bs /= magic = Nothing
        | otherwise =
            let m = BS.length magic
                v = BS.index bs m
                hostLen = fromIntegral (BS.index bs (m + 1)) :: Int
                keyLen = if v == 1 then 0 else 32
                total = m + 2 + hostLen + 2 + keyLen
            in if v < 1 || v > 3 || hostLen == 0 || BS.length bs < total
                then Nothing
                else
                    let host = C8.unpack (BS.take hostLen (BS.drop (m + 2) bs))
                        pHi = fromIntegral (BS.index bs (m + 2 + hostLen)) :: Int
                        pLo = fromIntegral (BS.index bs (m + 3 + hostLen)) :: Int
                        port = pHi * 256 + pLo
                        key = BS.take 32 (BS.drop (m + 4 + hostLen) bs)
                        hint = case v of
                            1 -> DirectHint (InvEndpoint host (fromIntegral port))
                            2 -> ViaRelay (RelayEntry host port key)
                            _ -> RelayOffer (RelayEntry host port key)
                    in if port < 1
                        then Nothing
                        else go (hint : acc) (BS.drop total bs)

-- | The addresses among the hints.
directEndpoints :: [PresenceHint] -> [InvEndpoint]
directEndpoints hs = [ep | DirectHint ep <- hs]
