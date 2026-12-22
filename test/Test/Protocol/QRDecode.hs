-- SPDX-License-Identifier: Apache-2.0
-- | A QR decoder for the tests only, written from ISO/IEC 18004 and sharing
-- no table or function with the encoder, so that the two cannot be wrong in
-- the same way: the format and version words are the standard's own tables,
-- the block sizes come from the data capacities (Table 7) rather than from
-- the check codewords per block, and the alignment positions are Annex E.
module Test.Protocol.QRDecode
    ( decodeSymbol
    , syndromesZero
    ) where

import Control.Monad (guard)
import Data.Bits (testBit, xor, (.&.), shiftL)
import qualified Data.ByteString as BS
import Data.List (elemIndex, transpose)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)

-- | (level is L, mask) by format word, masked, in the order L0..L7, M0..M7.
formatWords :: [Int]
formatWords =
    [ 0x77C4, 0x72F3, 0x7DAA, 0x789D, 0x662F, 0x6318, 0x6C41, 0x6976
    , 0x5412, 0x5125, 0x5E7C, 0x5B4B, 0x45F9, 0x40CE, 0x4F97, 0x4AA0 ]

-- | Version words of versions 7 to 40.
versionWords :: [Int]
versionWords =
    [ 0x07C94, 0x085BC, 0x09A99, 0x0A4D3, 0x0BBF6, 0x0C762, 0x0D847, 0x0E60D, 0x0F928, 0x10B78
    , 0x1145D, 0x12A17, 0x13532, 0x149A6, 0x15683, 0x168C9, 0x177EC, 0x18EC4, 0x191E1, 0x1AFAB
    , 0x1B08E, 0x1CC1A, 0x1D33F, 0x1ED75, 0x1F250, 0x209D5, 0x216F0, 0x228BA, 0x2379F, 0x24B0B
    , 0x2542E, 0x26A64, 0x27541, 0x28C69 ]

dataL, dataM, blocksL, blocksM :: [Int]
dataL =
    [ 19, 34, 55, 80, 108, 136, 156, 194, 232, 274, 324, 370, 428, 461, 523, 589, 647, 721, 795, 861
    , 932, 1006, 1094, 1174, 1276, 1370, 1468, 1531, 1631, 1735, 1843, 1955, 2071, 2191, 2306, 2434
    , 2566, 2702, 2812, 2956 ]
dataM =
    [ 16, 28, 44, 64, 86, 108, 124, 154, 182, 216, 254, 290, 334, 365, 415, 453, 507, 563, 627, 669
    , 714, 782, 860, 914, 1000, 1062, 1128, 1193, 1267, 1373, 1455, 1541, 1631, 1725, 1812, 1914
    , 1992, 2102, 2216, 2334 ]
blocksL =
    [ 1, 1, 1, 1, 1, 2, 2, 2, 2, 4, 4, 4, 4, 4, 6, 6, 6, 6, 7, 8, 8, 9, 9, 10, 12, 12, 12, 13, 14, 15
    , 16, 17, 18, 19, 19, 20, 21, 22, 24, 25 ]
blocksM =
    [ 1, 1, 1, 2, 2, 4, 4, 4, 5, 5, 5, 8, 9, 9, 10, 10, 11, 13, 14, 16, 17, 17, 18, 20, 21, 23, 25, 26
    , 28, 29, 31, 33, 35, 37, 38, 40, 43, 45, 47, 49 ]

alignment :: [[Int]]
alignment =
    [ [], [6, 18], [6, 22], [6, 26], [6, 30], [6, 34], [6, 22, 38], [6, 24, 42], [6, 26, 46], [6, 28, 50]
    , [6, 30, 54], [6, 32, 58], [6, 34, 62], [6, 26, 46, 66], [6, 26, 48, 70], [6, 26, 50, 74]
    , [6, 30, 54, 78], [6, 30, 56, 82], [6, 30, 58, 86], [6, 34, 62, 90], [6, 28, 50, 72, 94]
    , [6, 26, 50, 74, 98], [6, 30, 54, 78, 102], [6, 28, 54, 80, 106], [6, 32, 58, 84, 110]
    , [6, 30, 58, 86, 114], [6, 34, 62, 90, 118], [6, 26, 50, 74, 98, 122], [6, 30, 54, 78, 102, 126]
    , [6, 26, 52, 78, 104, 130], [6, 30, 56, 82, 108, 134], [6, 34, 60, 86, 112, 138]
    , [6, 30, 58, 86, 114, 142], [6, 34, 62, 90, 118, 146], [6, 30, 54, 78, 102, 126, 150]
    , [6, 24, 50, 76, 102, 128, 154], [6, 28, 54, 80, 106, 132, 158], [6, 32, 58, 84, 110, 136, 162]
    , [6, 26, 54, 82, 110, 138, 166], [6, 30, 58, 86, 114, 142, 170] ]

-- | The function patterns of a version, as the dark and light they must be;
-- 'Nothing' for the format and version areas, read on their own.
patterns :: Int -> Map.Map (Int, Int) (Maybe Bool)
patterns v = Map.unions [finder 0 0, finder 0 (n - 7), finder (n - 7) 0, dark, reserved, aligns, timing]
  where
    n = 17 + 4 * v
    finder r0 c0 = Map.fromList
        [ ((r, c), Just (ring (r - r0) (c - c0)))
        | r <- [r0 - 1 .. r0 + 7], c <- [c0 - 1 .. c0 + 7], r >= 0, c >= 0, r < n, c < n ]
    ring r c = r >= 0 && c >= 0 && r <= 6 && c <= 6
        && (r `elem` [0, 6] || c `elem` [0, 6] || (r >= 2 && r <= 4 && c >= 2 && c <= 4))
    dark = Map.singleton (4 * v + 9, 8) (Just True)
    reserved = Map.fromList (map (\p -> (p, Nothing))
        ([ (8, c) | c <- [0 .. 8] ++ [n - 8 .. n - 1] ] ++ [ (r, 8) | r <- [0 .. 8] ++ [n - 7 .. n - 1] ]
         ++ (if v < 7 then [] else concat [ [(r, c), (c, r)] | r <- [0 .. 5], c <- [n - 11 .. n - 9] ])))
    positions = alignment !! (v - 1)
    ends = [(6, 6), (6, n - 7), (n - 7, 6)]
    aligns = Map.fromList
        [ ((r + i, c + j), Just (max (abs i) (abs j) /= 1))
        | r <- positions, c <- positions, (r, c) `notElem` ends, i <- [-2 .. 2], j <- [-2 .. 2] ]
    timing = Map.fromList ([ ((6, i), Just (even i)) | i <- [8 .. n - 9] ]
        ++ [ ((i, 6), Just (even i)) | i <- [8 .. n - 9] ])

number :: [Bool] -> Int
number = foldl' (\a b -> a * 2 + fromEnum b) 0

maskBit :: Int -> Int -> Int -> Bool
maskBit k i j = [ (i + j) `mod` 2, i `mod` 2, j `mod` 3, (i + j) `mod` 3, (i `div` 2 + j `div` 3) `mod` 2
                , i * j `mod` 2 + i * j `mod` 3, (i * j `mod` 2 + i * j `mod` 3) `mod` 2
                , ((i + j) `mod` 2 + i * j `mod` 3) `mod` 2 ] !! k == 0

-- | Field arithmetic modulo x^8+x^4+x^3+x^2+1.
times :: Int -> Int -> Int
times _ 0 = 0
times a b = (if testBit b 0 then a else 0) `xor` times (step a) (b `div` 2)
  where
    step x = let y = x `shiftL` 1 in if y >= 256 then (y `xor` 0x11D) .&. 255 else y

-- | Whether @block@ (data then @ec@ check codewords) is a codeword: it
-- vanishes at the first @ec@ powers of 2.
syndromesZero :: Int -> [Word8] -> Bool
syndromesZero ec block = all vanishes (take ec (iterate (times 2) 1))
  where
    vanishes x = foldl' (\a c -> times a x `xor` fromIntegral c) 0 block == 0

-- | Read a symbol (rows of modules, 'True' dark, no quiet zone): whether it
-- is level L, and its bytes.  'Nothing' unless every function pattern,
-- both copies of the format and version words, every block's syndromes and
-- the padding are exactly right.
decodeSymbol :: [[Bool]] -> Maybe (Bool, BS.ByteString)
decodeSymbol rows = do
    let n = length rows
        v = (n - 17) `div` 4
        grid = Map.fromList [ ((r, c), b) | (r, row) <- zip [0 ..] rows, (c, b) <- zip [0 ..] row ]
        at p = Map.findWithDefault False p grid
        fixed = patterns v
    guard (v >= 1 && v <= 40 && n == 17 + 4 * v && all ((== n) . length) rows)
    guard (and [ at p == b | (p, Just b) <- Map.toList fixed ])
    let first = [ (8, c) | c <- [0, 1, 2, 3, 4, 5, 7, 8] ] ++ [ (r, 8) | r <- [7, 5, 4, 3, 2, 1, 0] ]
        second = [ (n - k, 8) | k <- [1 .. 7] ] ++ [ (8, c) | c <- [n - 8 .. n - 1] ]
        word = number (map at first)
    guard (word == number (map at second))
    index <- elemIndex word formatWords
    let isL = index < 8
        mask = index `mod` 8
        versionAt f = number [ at (f (n - 11 + k `mod` 3) (k `div` 3)) | k <- [17, 16 .. 0] ]
    guard (v < 7 || (versionAt (,) == versionWords !! (v - 7) && versionAt (flip (,)) == versionWords !! (v - 7)))
    let columns = [n - 1, n - 3 .. 8] ++ [5, 3, 1]  -- column 6 is timing
        order = [ (r, c)
                | (x, k) <- zip columns [0 :: Int ..]
                , r <- if even k then [n - 1, n - 2 .. 0] else [0 .. n - 1]
                , c <- [x, x - 1], c >= 0, not (Set.member (r, c) (Map.keysSet fixed)) ]
        bits = [ at (r, c) /= maskBit mask r c | (r, c) <- order ]
        words8 = map (fromIntegral . number) (chunks 8 (take (8 * (length bits `div` 8)) bits))
        count = (if isL then blocksL else blocksM) !! (v - 1)
        total = (if isL then dataL else dataM) !! (v - 1)
        ec = (length words8 - total) `div` count
        sizes = [ total `div` count + fromEnum (k >= count - total `mod` count) | k <- [0 .. count - 1] ]
    guard ((length words8 - total) `mod` count == 0)
    let (dataPart, checkPart) = splitAt total words8
        dataBlocks = deal sizes dataPart
        checks = transpose (chunks count checkPart)
    guard (length checkPart == ec * count)
    guard (and (zipWith (\d e -> syndromesZero ec (d ++ e)) dataBlocks checks))
    payload <- parsePayload v (concat dataBlocks)
    pure (isL, payload)
  where
    chunks _ [] = []
    chunks k xs = take k xs : chunks k (drop k xs)

-- | Undo the interleaving of blocks of the given sizes.
deal :: [Int] -> [a] -> [[a]]
deal sizes xs = [ [ x | (k', x) <- tagged, k' == k ] | k <- [0 .. length sizes - 1] ]
  where
    tagged = zip [ k | i <- [0 .. maximum sizes - 1], (k, s) <- zip [0 ..] sizes, i < s ] xs

-- | One byte-mode segment, a terminator and the pad codewords.
parsePayload :: Int -> [Word8] -> Maybe BS.ByteString
parsePayload v codewords = do
    let bits = concatMap (\w -> [ testBit w i | i <- [7, 6 .. 0] ]) codewords
        (mode, rest) = splitAt 4 bits
        width = if v <= 9 then 8 else 16
        (count, body) = splitAt width rest
        len = number count
        (content, tail') = splitAt (8 * len) body
        (end, padding) = splitAt (min 4 (length tail')) tail'
        aligned = drop (length padding `mod` 8) padding
        pads = map number (eights aligned)
    guard (number mode == 4 && length content == 8 * len)
    guard (not (or end) && not (or (take (length padding `mod` 8) padding)))
    guard (and (zipWith (==) pads (cycle [0xEC, 0x11])))
    pure (BS.pack (map (fromIntegral . number) (eights content)))
  where
    eights [] = []
    eights xs = take 8 xs : eights (drop 8 xs)
