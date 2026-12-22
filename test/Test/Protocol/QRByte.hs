-- SPDX-License-Identifier: Apache-2.0
-- | The byte-mode QR encoder against the separate decoder of
-- "Test.Protocol.QRDecode" and the standard's worked example.
module Test.Protocol.QRByte (runTests) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Word (Word8)

import Test.Protocol.QRDecode (decodeSymbol, syndromesZero)
import Test.Util (assertEq)
import UmbraVox.Protocol.QR.Encode (Level(..), Matrix(..), encodeQR, rsRemainder)
import UmbraVox.Protocol.QR.Image (terminalSize)

runTests :: IO Bool
runTests = do
    putStrLn "[qr-byte] byte-mode QR encoder"
    and <$> sequence [testAnnex, testRoundTrips, testCapacity, testSizes, testDamaged]

-- | ISO/IEC 18004 Annex I: version 1-M, \"01234567\".
annexData, annexCheck :: [Word8]
annexData = [0x10, 0x20, 0x0C, 0x56, 0x61, 0x80, 0xEC, 0x11, 0xEC, 0x11, 0xEC, 0x11, 0xEC, 0x11, 0xEC, 0x11]
annexCheck = [0xA5, 0x24, 0xD4, 0xC1, 0xED, 0x36, 0xC7, 0x87, 0x2C, 0x55]

testAnnex :: IO Bool
testAnnex = do
    a <- assertEq "the standard's check codewords" annexCheck (rsRemainder 10 annexData)
    b <- assertEq "the decoder accepts them, and no changed word" (True, False)
        (syndromesZero 10 (annexData ++ annexCheck), syndromesZero 10 (0 : drop 1 annexData ++ annexCheck))
    pure (a && b)

payload :: Int -> BS.ByteString
payload n = BS.pack [ fromIntegral (i * 37 + i `div` 7) | i <- [1 .. n] ]

decoded :: Level -> BS.ByteString -> Maybe (Int, Bool, BS.ByteString)
decoded level bytes = do
    m <- encodeQR level bytes
    (isL, out) <- decodeSymbol (mxRows m)
    pure (mxVersion m, isL, out)

-- | The longest payload of every version, at both levels.
longest :: Level -> [Int]
longest LevelL =
    [ 17, 32, 53, 78, 106, 134, 154, 192, 230, 271, 321, 367, 425, 458, 520, 586, 644, 718, 792, 858, 929
    , 1003, 1091, 1171, 1273, 1367, 1465, 1528, 1628, 1732, 1840, 1952, 2068, 2188, 2303, 2431, 2563
    , 2699, 2809, 2953 ]
longest LevelM =
    [ 14, 26, 42, 62, 84, 106, 122, 152, 180, 213, 251, 287, 331, 362, 412, 450, 504, 560, 624, 666, 711
    , 779, 857, 911, 997, 1059, 1125, 1190, 1264, 1370, 1452, 1538, 1628, 1722, 1809, 1911, 1989, 2099
    , 2213, 2331 ]

testRoundTrips :: IO Bool
testRoundTrips = do
    results <- forM [ (l, v, n) | l <- [LevelL, LevelM], (v, n) <- zip [1 ..] (longest l) ] $ \(l, v, n) ->
        assertEq (show l ++ " version " ++ show v ++ " full") (Just (v, l == LevelL, payload n))
            (decoded l (payload n))
    short <- assertEq "one byte and none" (Just (1, True, payload 1), Just (1, False, BS.empty))
        (decoded LevelL (payload 1), decoded LevelM BS.empty)
    pure (and results && short)

testCapacity :: IO Bool
testCapacity = assertEq "one byte too many fits no version" (True, True)
    (encodeQR LevelL (payload 2954) == Nothing, encodeQR LevelM (payload 2332) == Nothing)

-- | The card sizes of the plan: typical and largest.
testSizes :: IO Bool
testSizes = assertEq "columns and rows" [Just (65, 33), Just (97, 49)]
    [ terminalSize <$> encodeQR LevelL (payload n) | n <- [262, 699] ]

testDamaged :: IO Bool
testDamaged = assertEq "the decoder refuses a changed module" (Just Nothing)
    (decodeSymbol . flipAt . mxRows <$> encodeQR LevelL (payload 100))
  where
    flipAt rows = [ [ if (r, c) == (20, 20) then not b else b | (c, b) <- zip [0 :: Int ..] row ]
                  | (r, row) <- zip [0 :: Int ..] rows ]
