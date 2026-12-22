-- SPDX-License-Identifier: Apache-2.0
-- | A QR symbol as terminal half blocks and as a PNG picture, both with the
-- quiet zone of 4 modules.  The PNG is 8-bit grey with stored (uncompressed)
-- deflate blocks, so it needs no compression code.
module UmbraVox.Protocol.QR.Image
    ( quietZone
    , terminalSize
    , terminalLines
    , pngImage
    ) where

import Data.Bits (shiftR, testBit, xor, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LBS
import Data.List (group)
import Data.Word (Word32)

import UmbraVox.Protocol.QR.Encode (Matrix(..))

quietZone :: Int
quietZone = 4

-- | The symbol with its quiet zone.
framed :: Matrix -> [[Bool]]
framed m = margin ++ [ side ++ row ++ side | row <- mxRows m ] ++ margin
  where
    side = replicate quietZone False
    margin = replicate quietZone (replicate (mxSize m + 2 * quietZone) False)

-- | Columns and rows 'terminalLines' takes.
terminalSize :: Matrix -> (Int, Int)
terminalSize m = let n = mxSize m + 2 * quietZone in (n, (n + 1) `div` 2)

-- | One line per two module rows: an upper half block whose colour is the
-- upper module and whose background is the lower one.  Both colours are set
-- explicitly (black and bright white), whatever the terminal's theme;
-- @invert@ swaps them.
terminalLines :: Bool -> Matrix -> [String]
terminalLines invert m = map line (pairs (framed m))
  where
    pairs (a : b : rest) = zip a b : pairs rest
    pairs [a] = [zip a (map (const False) a)]
    pairs [] = []
    line cells = concatMap draw (group cells) ++ "\ESC[0m"
    draw run@(cell : _) = colours cell ++ map (const '\x2580') run
    draw [] = ""
    colours (top, bottom) = "\ESC[" ++ (if top /= invert then "30" else "97") ++ ";"
        ++ (if bottom /= invert then "40" else "107") ++ "m"

-- | A PNG of the symbol, @scale@ pixels to a module.
pngImage :: Int -> Matrix -> BS.ByteString
pngImage scale m = BS.concat
    [ BS.pack [137, 80, 78, 71, 13, 10, 26, 10]
    , chunk "IHDR" (bytes (B.word32BE width <> B.word32BE width <> B.string7 "\8\0\0\0\0"))
    , chunk "IDAT" (zlibStored pixels)
    , chunk "IEND" BS.empty ]
  where
    width = fromIntegral (scale * (mxSize m + 2 * quietZone))
    pixels = BS.concat (concatMap scaled (framed m))
    scaled row = replicate scale
        (BS.cons 0 (BS.pack (concatMap (\dark -> replicate scale (if dark then 0 else 255)) row)))

bytes :: B.Builder -> BS.ByteString
bytes = LBS.toStrict . B.toLazyByteString

chunk :: String -> BS.ByteString -> BS.ByteString
chunk kind body = bytes
    (B.word32BE (fromIntegral (BS.length body)) <> B.byteString named <> B.word32BE (crc32 named))
  where
    named = C8.pack kind <> body

crc32 :: BS.ByteString -> Word32
crc32 = (`xor` 0xFFFFFFFF) . BS.foldl' byte 0xFFFFFFFF
  where
    byte c b = foldl' bit (c `xor` fromIntegral b) [1 .. 8 :: Int]
    bit c _ = if testBit c 0 then (c `shiftR` 1) `xor` 0xEDB88320 else c `shiftR` 1

adler32 :: BS.ByteString -> Word32
adler32 = combine . BS.foldl' step (1, 0)
  where
    step (a, b) x = let a' = (a + fromIntegral x) `mod` 65521
                        !b' = (b + a') `mod` 65521
                    in (a', b')
    combine (a, b) = b * 65536 + a

zlibStored :: BS.ByteString -> BS.ByteString
zlibStored raw = BS.concat [BS.pack [0x78, 0x01], blocks raw, bytes (B.word32BE (adler32 raw))]
  where
    blocks xs =
        let (now, later) = BS.splitAt 65535 xs
            len = BS.length now
            final = if BS.null later then 1 else 0
            header = BS.pack (map fromIntegral
                [ final, len .&. 255, len `shiftR` 8, (65535 - len) .&. 255, (65535 - len) `shiftR` 8 ])
        in header <> now <> (if BS.null later then BS.empty else blocks later)
