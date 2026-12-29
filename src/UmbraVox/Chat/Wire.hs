-- SPDX-License-Identifier: Apache-2.0
-- | Wire format encoding/decoding for chat messages
--
-- Handles on-the-wire message framing: header (44 bytes) || ciphertext || tag (16 bytes).
module UmbraVox.Chat.Wire
  ( encodeWire
  , decodeWire
  , encodeHeader
    -- * Inner payload (M23.1.1d: sender identity in encrypted payload)
  , InnerPayload(..)
  , encodeInnerPayload
  , decodeInnerPayload
  , senderIdSize
  , paddedSize
  , innerSize
    -- * Constants
  , headerSize
  , tagSize
  , minWireSize
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import UmbraVox.Protocol.Encoding (putWord32BE, getWord32BE)

import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetHeader(..))
import UmbraVox.Crypto.Signal.PQRatchet (fieldSize)

-- | Size of the ratchet header on the wire: 32 (DH pub) + 4 + 4 + 4 (epoch).
headerSize :: Int
headerSize = 44

-- | Size of the GCM authentication tag: 16 bytes.
tagSize :: Int
tagSize = 16

-- | Minimum wire message size: header + tag, with zero-length ciphertext.
minWireSize :: Int
minWireSize = headerSize + tagSize

-- | Serialize a ratchet header, ciphertext, and GCM tag into wire bytes.
encodeWire :: RatchetHeader -> ByteString -> ByteString -> ByteString
encodeWire hdr ct tag =
    encodeHeader hdr <> ct <> tag

-- | Deserialize wire bytes into (header, ciphertext, tag).
decodeWire :: ByteString -> Maybe (RatchetHeader, ByteString, ByteString)
decodeWire bs
    | BS.length bs < minWireSize = Nothing
    | otherwise =
        let !dhPub     = BS.take 32 bs
            !prevBytes = BS.take 4 (BS.drop 32 bs)
            !msgBytes  = BS.take 4 (BS.drop 36 bs)
            !epoBytes  = BS.take 4 (BS.drop 40 bs)
            !payload   = BS.drop headerSize bs
            !payLen    = BS.length payload
        in if payLen < tagSize then Nothing else
            let !ct  = BS.take (payLen - tagSize) payload
                !tag = BS.drop (payLen - tagSize) payload
                !hdr = RatchetHeader
                    { rhDHPublic   = dhPub
                    , rhPrevChainN = getWord32BE prevBytes
                    , rhMsgN       = getWord32BE msgBytes
                    , rhEpoch      = getWord32BE epoBytes
                    }
            -- M8.3.1: Reject zero-length ciphertext to prevent trivial
            -- forgery / oracle attacks with an empty plaintext body.
            in if BS.length ct == 0 then Nothing else Just (hdr, ct, tag)

-- | Encode a ratchet header as 44 bytes.
encodeHeader :: RatchetHeader -> ByteString
encodeHeader hdr =
    rhDHPublic hdr
    <> putWord32BE (rhPrevChainN hdr)
    <> putWord32BE (rhMsgN hdr)
    <> putWord32BE (rhEpoch hdr)

------------------------------------------------------------------------
-- M23.1.1d: Sender identity inside the encrypted payload
------------------------------------------------------------------------

-- | Size of the sender identity hash: 32 bytes (SHA-256 of identity key).
senderIdSize :: Int
senderIdSize = 32

-- | The inner payload carries the sender identity alongside the application
-- data.  Only the recipient can see the sender identity after Double Ratchet
-- decryption.  See: attic/doc/ENCRYPTED-ENVELOPE-DESIGN.md Section 4.2.3.
data InnerPayload = InnerPayload
    { ipSenderId :: !ByteString   -- ^ 32 bytes (identity key hash)
    , ipAppData  :: !ByteString   -- ^ application message
    }

-- | Bytes before the application data: sender identity and length.
innerHeaderSize :: Int
innerHeaderSize = senderIdSize + 4

-- | The inner plaintext size for this much content (L22-10): 256, 512 or
-- 1024 bytes, above that a multiple of 1024, so that the frame shows only
-- the size class of a message.
paddedSize :: Int -> Int
paddedSize n
    | n <= 256 = 256
    | n <= 512 = 512
    | otherwise = ((n + 1023) `div` 1024) * 1024

-- | The whole inner plaintext size for this many bytes of application data:
-- the post-quantum field on top of the size class.
innerSize :: Int -> Int
innerSize n = fieldSize + paddedSize (innerHeaderSize + n)

-- | Encode an inner payload:
-- @senderId <> length(4, big endian) <> field(156) <> appData <> zeros@,
-- of 'innerSize' bytes.  The length counts the application data only.
encodeInnerPayload :: ByteString -> ByteString -> ByteString -> ByteString
encodeInnerPayload senderId field appData =
    body <> BS.replicate (innerSize (BS.length appData) - BS.length body) 0
  where
    body = senderId <> putWord32BE (fromIntegral (BS.length appData)) <> field <> appData

-- | Decode an inner payload into sender, field and data.  'Nothing' unless
-- its size is exactly the one of its length and the padding is all zeros.
decodeInnerPayload :: ByteString -> Maybe (ByteString, ByteString, ByteString)
decodeInnerPayload bs
    | BS.length bs < innerHeaderSize + fieldSize = Nothing
    | len > BS.length bs - innerHeaderSize - fieldSize = Nothing
    | innerSize len /= BS.length bs = Nothing
    | BS.any (/= 0) padding = Nothing
    | otherwise = Just (BS.take senderIdSize bs, field, appData)
  where
    len = fromIntegral (getWord32BE (BS.take 4 (BS.drop senderIdSize bs)))
    (field, rest) = BS.splitAt fieldSize (BS.drop innerHeaderSize bs)
    (appData, padding) = BS.splitAt len rest
