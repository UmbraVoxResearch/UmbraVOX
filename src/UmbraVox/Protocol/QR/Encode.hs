-- SPDX-License-Identifier: Apache-2.0
-- | A QR Code encoder for byte data, versions 1 to 40, error correction
-- levels L and M (ISO/IEC 18004), written for the contact card link (D22-02).
-- Public data only: it is not written to hide anything in its timing.  The
-- numeric safety-number code of "UmbraVox.Protocol.QRCode" is separate.
module UmbraVox.Protocol.QR.Encode
    ( Level(..)
    , Matrix(..)
    , encodeQR
    , rsRemainder
    ) where

import Data.Array (Array, listArray, (!))
import Data.Bits (shiftL, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.List (minimumBy, transpose)
import Data.Ord (comparing)
import Data.Word (Word8)

data Level = LevelL | LevelM
    deriving stock (Eq, Show)

-- | A finished symbol: its version, its width in modules and its rows, 'True'
-- a dark module.  No quiet zone.
data Matrix = Matrix
    { mxVersion :: !Int
    , mxSize    :: !Int
    , mxRows    :: [[Bool]]
    } deriving stock (Eq, Show)

-- Capacity tables (ISO/IEC 18004 Table 9): error correction codewords of each
-- block, and the number of blocks, by version.
ecPerBlock, blockCount :: Level -> Array Int Int
ecPerBlock LevelL = listArray (1, 40)
    [ 7, 10, 15, 20, 26, 18, 20, 24, 30, 18, 20, 24, 26, 30, 22, 24, 28, 30, 28, 28
    , 28, 28, 30, 30, 26, 28, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30 ]
ecPerBlock LevelM = listArray (1, 40)
    [ 10, 16, 26, 18, 24, 16, 18, 22, 22, 26, 30, 22, 22, 24, 24, 28, 28, 26, 26, 26
    , 26, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28 ]
blockCount LevelL = listArray (1, 40)
    [ 1, 1, 1, 1, 1, 2, 2, 2, 2, 4, 4, 4, 4, 4, 6, 6, 6, 6, 7, 8
    , 8, 9, 9, 10, 12, 12, 12, 13, 14, 15, 16, 17, 18, 19, 19, 20, 21, 22, 24, 25 ]
blockCount LevelM = listArray (1, 40)
    [ 1, 1, 1, 2, 2, 4, 4, 4, 5, 5, 5, 8, 9, 9, 10, 10, 11, 13, 14, 16
    , 17, 17, 18, 20, 21, 23, 25, 26, 28, 29, 31, 33, 35, 37, 38, 40, 43, 45, 47, 49 ]

sizeOf :: Int -> Int
sizeOf v = 17 + 4 * v

-- | Codewords (data and error correction) a version holds.
totalCodewords :: Int -> Int
totalCodewords v = bitsFree `div` 8
  where
    aligns = v `div` 7 + 2
    bitsFree
        | v == 1 = 208
        | otherwise = (16 * v + 128) * v + 64 - ((25 * aligns - 10) * aligns - 55)
            - (if v >= 7 then 36 else 0)

dataCodewords :: Level -> Int -> Int
dataCodewords l v = totalCodewords v - ecPerBlock l ! v * blockCount l ! v

countBits :: Int -> Int
countBits v = if v < 10 then 8 else 16

-- | The smallest version at @level@ that holds @len@ bytes.
versionFor :: Level -> Int -> Maybe Int
versionFor level len =
    case [ v | v <- [1 .. 40], 4 + countBits v + 8 * len <= 8 * dataCodewords level v ] of
        (v : _) -> Just v
        [] -> Nothing

-- Codewords -------------------------------------------------------------------

toBits :: Int -> Int -> [Bool]
toBits n x = [ testBit x i | i <- [n - 1, n - 2 .. 0] ]

-- | Byte mode, terminator and padding.
dataBytes :: Level -> Int -> BS.ByteString -> [Word8]
dataBytes level v payload = bytes ++ take (capacity - length bytes) (cycle [0xEC, 0x11])
  where
    capacity = dataCodewords level v
    stream = toBits 4 4 ++ toBits (countBits v) (BS.length payload)
        ++ concatMap (toBits 8 . fromIntegral) (BS.unpack payload)
    ended = stream ++ replicate (min 4 (8 * capacity - length stream)) False
    bytes = pack ended
    pack [] = []
    pack bs = let (b, rest) = splitAt 8 bs
                  full = b ++ replicate (8 - length b) False
              in foldl' (\a bit -> a * 2 + (if bit then 1 else 0)) 0 full : pack rest

gfMul :: Word8 -> Word8 -> Word8
gfMul a b = fromIntegral (foldl' step (0 :: Int) [7, 6 .. 0])
  where
    step acc i =
        let doubled = acc `shiftL` 1
            reduced = if doubled .&. 0x100 /= 0 then doubled `xor` 0x11D else doubled
        in if testBit b i then reduced `xor` fromIntegral a else reduced

-- | The generator polynomial of @n@ check codewords, without its leading 1.
generator :: Int -> [Word8]
generator n = drop 1 (foldl' times [1] (take n (iterate (gfMul 2) 1)))
  where
    times p root = zipWith xor (p ++ [0]) (0 : map (gfMul root) p)

-- | The Reed-Solomon check codewords (@n@ of them) of a block.
rsRemainder :: Int -> [Word8] -> [Word8]
rsRemainder n = foldl' step (replicate n 0)
  where
    gen = generator n
    step (r : rest) byte =
        let factor = r `xor` byte
        in zipWith (\x g -> x `xor` gfMul g factor) (rest ++ [0]) gen
    step [] _ = []

-- | Data split into blocks (the longer ones last), each with its check
-- codewords, then both interleaved.
codewords :: Level -> Int -> [Word8] -> [Word8]
codewords level v payload = interleave blocks ++ interleave (map (rsRemainder ec) blocks)
  where
    n = blockCount level ! v
    ec = ecPerBlock level ! v
    total = dataCodewords level v
    (short, longer) = total `divMod` n
    blocks = split (replicate (n - longer) short ++ replicate longer (short + 1)) payload
    split [] _ = []
    split (k : ks) xs = take k xs : split ks (drop k xs)
    interleave = concat . transpose

-- Modules ---------------------------------------------------------------------

type Grid = Map.Map (Int, Int) Bool  -- ^ (row, column)

alignmentCentres :: Int -> [Int]
alignmentCentres 1 = []
alignmentCentres v = 6 : reverse (take (n - 1) (iterate (subtract step) (sizeOf v - 7)))
  where
    n = v `div` 7 + 2
    step = if v == 32 then 26 else ((v * 4 + n * 2 + 1) `div` (n * 2 - 2)) * 2

square :: (Int, Int) -> Int -> (Int -> Bool) -> [((Int, Int), Bool)]
square (r, c) radius dark =
    [ ((r + dr, c + dc), dark (max (abs dr) (abs dc))) | dr <- [-radius .. radius], dc <- [-radius .. radius] ]

-- | Finder patterns with separators, timing, alignment patterns and the dark
-- module; the format and version areas are reserved by 'overlay'.
functionModules :: Int -> Grid
functionModules v = Map.fromList (timing ++ finders ++ aligns ++ [((size - 8, 8), True)])
  where
    size = sizeOf v
    inside ((r, c), _) = r >= 0 && c >= 0 && r < size && c < size
    timing = concat [ [((6, i), even i), ((i, 6), even i)] | i <- [0 .. size - 1] ]
    finders = filter inside (concatMap (\p -> square p 4 (\d -> d /= 2 && d /= 4))
        [(3, 3), (3, size - 4), (size - 4, 3)])
    centres = alignmentCentres v
    corner r c = (r == 6 && c == 6) || (r == 6 && c == size - 7) || (r == size - 7 && c == 6)
    aligns = concat [ square (r, c) 2 (/= 1) | r <- centres, c <- centres, not (corner r c) ]

bch :: Int -> Int -> Int -> Int
bch dataBits poly value = foldl' step (value `shiftL` checkBits) [dataBits - 1, dataBits - 2 .. 0]
  where
    checkBits = degree poly
    degree p = length (takeWhile (> 1) (iterate (`shiftR` 1) p))
    step rest i = if testBit rest (i + checkBits) then rest `xor` (poly `shiftL` i) else rest

formatBits :: Level -> Int -> Int
formatBits level mask = ((value `shiftL` 10) .|. bch 5 0x537 value) `xor` 0x5412
  where
    value = (case level of LevelL -> 1; LevelM -> 0) * 8 + mask

-- | Format information, both copies, and version information (from 7).
overlay :: Level -> Int -> Int -> [((Int, Int), Bool)]
overlay level v mask = zip first bits ++ zip second bits ++ version
  where
    size = sizeOf v
    fmt = formatBits level mask
    bits = [ testBit fmt i | i <- [0 .. 14] ]
    first = [ (i, 8) | i <- [0 .. 5] ] ++ [(7, 8), (8, 8), (8, 7)] ++ [ (8, 14 - i) | i <- [9 .. 14] ]
    second = [ (8, size - 1 - i) | i <- [0 .. 7] ] ++ [ (size - 15 + i, 8) | i <- [8 .. 14] ]
    info = (v `shiftL` 12) .|. bch 6 0x1F25 v
    version
        | v < 7 = []
        | otherwise = concat
            [ [((i `div` 3, a), testBit info i), ((a, i `div` 3), testBit info i)]
            | i <- [0 .. 17], let a = size - 11 + i `mod` 3 ]

-- | The data module positions in the order the codeword bits fill them.
dataPositions :: Int -> Grid -> [(Int, Int)]
dataPositions size reserved =
    [ (r, c)
    | (right, upward) <- zip columns (cycle [True, False])
    , r <- if upward then [size - 1, size - 2 .. 0] else [0 .. size - 1]
    , c <- [right, right - 1]
    , not (Map.member (r, c) reserved) ]
  where
    columns = [size - 1, size - 3 .. 8] ++ [5, 3, 1]

masked :: Int -> (Int, Int) -> Bool
masked mask (i, j) = case mask of
    0 -> even (i + j)
    1 -> even i
    2 -> j `mod` 3 == 0
    3 -> (i + j) `mod` 3 == 0
    4 -> even (i `div` 2 + j `div` 3)
    5 -> (i * j) `mod` 2 + (i * j) `mod` 3 == 0
    6 -> even ((i * j) `mod` 2 + (i * j) `mod` 3)
    _ -> even ((i + j) `mod` 2 + (i * j) `mod` 3)

-- | The penalty of a masked symbol (ISO/IEC 18004 section 7.8.3).
penalty :: [[Bool]] -> Int
penalty rows = sum (map linePenalty (rows ++ columns)) + blocks + balance
  where
    columns = transpose rows
    linePenalty line = runs line + 40 * finderLike line
    runs = sum . map (\n -> if n >= 5 then n - 2 else 0) . runLengths
    runLengths [] = []
    runLengths (x : xs) = let (same, rest) = span (== x) xs in (1 + length same) : runLengths rest
    finderLike line = length [ () | w <- windows (replicate 4 False ++ line ++ replicate 4 False)
                                  , w == pattern || w == reverse pattern ]
    pattern = [True, False, True, True, True, False, True, False, False, False, False]
    windows xs = if length (take 11 xs) < 11 then [] else take 11 xs : windows (drop 1 xs)
    blocks = 3 * sum [ length [ () | (a, b, c, d) <- zip4 top (drop 1 top) low (drop 1 low)
                                    , a == b, b == c, c == d ]
                     | (top, low) <- zip rows (drop 1 rows) ]
    zip4 (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4 as bs cs ds
    zip4 _ _ _ _ = []
    dark = length (filter id (concat rows))
    total = length rows * length rows
    balance = 10 * (abs (dark * 20 - total * 10) `div` total)

-- | Encode @payload@ at @level@ in the smallest version that holds it, with
-- the mask of the lowest penalty; 'Nothing' when it fits no version.
encodeQR :: Level -> BS.ByteString -> Maybe Matrix
encodeQR level payload = build <$> versionFor level (BS.length payload)
  where
    build v = Matrix v size (snd (minimumBy (comparing fst) (map try [0 .. 7])))
      where
        size = sizeOf v
        functions = functionModules v
        reserved = Map.union functions (Map.fromList (overlay level v 0))
        positions = dataPositions size reserved
        stream = concatMap (toBits 8 . fromIntegral) (codewords level v (dataBytes level v payload))
        -- The few remainder modules are light before masking.
        placed = zip positions (stream ++ repeat False)
        try mask =
            let grid = Map.unions
                    [ Map.fromList (overlay level v mask), functions
                    , Map.fromList [ (p, bit /= masked mask p) | (p, bit) <- placed ] ]
                rows = [ [ Map.findWithDefault False (r, c) grid | c <- [0 .. size - 1] ] | r <- [0 .. size - 1] ]
            in (penalty rows, rows)
