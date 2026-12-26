-- SPDX-License-Identifier: Apache-2.0
-- | The @ascii@ option (L22-19): one place in the output path.  It is the
-- encoding of the output handle, so it sees everything drawn and printed,
-- after sanitizing.  Every glyph becomes ASCII of the same width, colour
-- sequences are dropped, and any other character above ASCII is @?@.
-- Nothing stored or sent is touched.
module UmbraVox.TUI.Ascii
    ( asciiEncoding
    , asciiChar
    , Scan(..)
    , scan
    ) where

import Data.Char (isDigit, ord)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (intercalate)
import Data.Word (Word8)
import GHC.IO.Buffer (Buffer(..), readCharBuf, writeWord8Buf)
import GHC.IO.Encoding.Failure (CodingFailureMode(..), recoverEncode)
import GHC.IO.Encoding.Types (BufferCodec(..), CodingProgress(..), TextEncoding(..))
import qualified GHC.IO.Encoding (utf8)

import UmbraVox.TUI.Text (charWidth)

-- | Where the scanner is in an escape sequence.
data Scan = Plain | Escape | Control String
    deriving stock (Eq, Show)

-- | One character in, the ASCII to write and the next state.
scan :: Scan -> Char -> (Scan, String)
scan Plain '\ESC' = (Escape, "")
scan Plain ch = (Plain, asciiChar ch)
scan Escape '[' = (Control "", "")
scan Escape ch = (Plain, ['\ESC', ch])
scan (Control params) ch
    | isDigit ch || ch `elem` (";?" :: String) = (Control (params ++ [ch]), "")
    | otherwise = (Plain, control params ch)

-- | A control sequence as written: of a graphics one, only what is not a
-- colour.
control :: String -> Char -> String
control params 'm'
    | null params = "\ESC[m"
    | null kept = ""
    | otherwise = "\ESC[" ++ intercalate ";" kept ++ "m"
  where
    kept = plainAttributes (splitParams params)
control params final = "\ESC[" ++ params ++ [final]

splitParams :: String -> [String]
splitParams s = case break (== ';') s of
    (a, []) -> [a]
    (a, _ : rest) -> a : splitParams rest

plainAttributes :: [String] -> [String]
plainAttributes (p : "5" : _ : rest) | p `elem` ["38", "48"] = plainAttributes rest
plainAttributes (p : "2" : _ : _ : _ : rest) | p `elem` ["38", "48"] = plainAttributes rest
plainAttributes (p : rest)
    | isColour p = plainAttributes rest
    | otherwise = p : plainAttributes rest
plainAttributes [] = []

isColour :: String -> Bool
isColour p = case p of
    [a, _] | a `elem` ("349" :: String) -> True
    ['1', '0', _] -> True
    _ -> False

-- | The ASCII of one character, as many columns wide as it is drawn.
asciiChar :: Char -> String
asciiChar ch
    | ord ch < 127 = [ch]
    | Just a <- lookup ch glyphs = [a]
    | ch >= '\x2500' && ch <= '\x257F' = "+"
    | ch >= '\x2580' && ch <= '\x259F' = "#"
    | otherwise = replicate (charWidth ch) '?'

glyphs :: [(Char, Char)]
glyphs =
    [ ('\x2503', '#'), ('\x2501', '='), ('\x25D0', '?') ]
    ++ [ (c, '-') | c <- "\x2500\x2501\x2550\x2504\x2508\x254C\x2013\x2014\x2212" ]
    ++ [ (c, '|') | c <- "\x2502\x2503\x2551\x2506\x250A\x254E" ]
    ++ [ ('\x2022', '*'), ('\x25CF', '*'), ('\x25CB', 'o'), ('\x00B7', '.'), ('\x2026', '.')
       , ('\x2192', '>'), ('\x2190', '<'), ('\x2191', '^'), ('\x2193', 'v')
       , ('\x25B6', '>'), ('\x25B8', '>'), ('\x25BA', '>'), ('\x25C0', '<'), ('\x25B2', '^'), ('\x25BC', 'v')
       , ('\x25BE', 'v'), ('\x2713', 'v'), ('\x2714', 'v'), ('\x2717', 'x'), ('\x00D7', 'x')
       , ('\x2018', '\''), ('\x2019', '\''), ('\x201C', '"'), ('\x201D', '"'), ('\x00A0', ' ') ]

-- | The encoding to set on stdout and stderr.
asciiEncoding :: TextEncoding
asciiEncoding = case GHC.IO.Encoding.utf8 of
  TextEncoding { mkTextDecoder = decoder } -> TextEncoding
    { textEncodingName = "ASCII-screen"
    , mkTextDecoder = decoder
    , mkTextEncoder = do
        state <- newIORef Plain
        pure BufferCodec
            { encode = encodeAscii state
            , recover = recoverEncode ErrorOnCodingFailure
            , close = pure ()
            , getState = pure ()
            , setState = const (pure ())
            }
    }

encodeAscii :: IORef Scan -> Buffer Char -> Buffer Word8
            -> IO (CodingProgress, Buffer Char, Buffer Word8)
encodeAscii state input@Buffer{ bufRaw = iraw, bufL = il, bufR = ir }
                  output@Buffer{ bufRaw = oraw, bufR = out, bufSize = size } = go il out
  where
    done progress i o = pure
        ( progress
        , if i == ir then input { bufL = 0, bufR = 0 } else input { bufL = i }
        , output { bufR = o } )
    go i o
        | i >= ir = done InputUnderflow i o
        | otherwise = do
            (ch, i') <- readCharBuf iraw i
            (next, bytes) <- (`scan` ch) <$> readIORef state
            if o + length bytes > size then done OutputUnderflow i o else do
                writeIORef state next
                mapM_ (\(k, b) -> writeWord8Buf oraw k (fromIntegral (ord b))) (zip [o ..] bytes)
                go i' (o + length bytes)
