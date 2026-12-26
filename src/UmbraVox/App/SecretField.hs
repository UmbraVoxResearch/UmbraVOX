-- SPDX-License-Identifier: Apache-2.0
-- | A passphrase being typed (D25-29): its characters in 'SecureBytes', four
-- bytes each, and a cursor.  Nothing here copies or cuts.  Used by the
-- start dialogs, and meant for the lock screen.
module UmbraVox.App.SecretField
    ( Secret
    , emptySecret
    , secretLength
    , secretCursor
    , insertSecret
    , eraseSecretBack
    , eraseSecretForward
    , moveSecret
    , secretText
    , secretBytes
    , sameSecret
    , wipeSecret
    , fieldWindow
    ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (chr, isControl, ord)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.SecureBytes (SecureBytes, fromByteString, toByteString, zeroAndFree)

-- | Characters as big-endian 32-bit words, and the cursor in characters.
data Secret = Secret SecureBytes !Int !Int

-- | The most characters taken.
maxSecret :: Int
maxSecret = 1024

emptySecret :: IO Secret
emptySecret = build "" 0

build :: String -> Int -> IO Secret
build text cursor = do
    buf <- fromByteString (BS.pack (concatMap word text))
    pure (Secret buf (length text) (max 0 (min (length text) cursor)))
  where
    word c = [ fromIntegral ((ord c `shiftR` s) .&. 0xff) | s <- [24, 16, 8, 0] ]

secretLength, secretCursor :: Secret -> Int
secretLength (Secret _ n _) = n
secretCursor (Secret _ _ c) = c

-- | The characters, for Show and for the passphrase bytes.
secretText :: Secret -> IO String
secretText (Secret buf _ _) = decode . BS.unpack <$> toByteString buf
  where
    decode (a : b : c : d : rest) =
        chr (foldl (\acc x -> (acc `shiftL` 8) .|. fromIntegral x) 0 [a, b, c, d]) : decode rest
    decode _ = []

-- | Replace the field; the old buffer is zeroed.
change :: (String -> Int -> (String, Int)) -> Secret -> IO Secret
change f old@(Secret buf _ cursor) = do
    text <- secretText old
    let (text', cursor') = f text cursor
    new <- build (take maxSecret text') cursor'
    zeroAndFree buf
    pure new

-- | Typed or pasted text at the cursor; line breaks and other control
-- characters are left out.
insertSecret :: String -> Secret -> IO Secret
insertSecret typed = change $ \text c ->
    let new = filter (not . isControl) typed
    in (take c text ++ new ++ drop c text, c + length new)

eraseSecretBack, eraseSecretForward :: Secret -> IO Secret
eraseSecretBack = change $ \text c ->
    if c <= 0 then (text, c) else (take (c - 1) text ++ drop c text, c - 1)
eraseSecretForward = change $ \text c -> (take c text ++ drop (c + 1) text, c)

-- | Move the cursor by @d@ characters.
moveSecret :: Int -> Secret -> Secret
moveSecret d (Secret buf n c) = Secret buf n (max 0 (min n (c + d)))

-- | The bytes the store takes, the same as the text prompt gives for typed
-- input.
secretBytes :: Secret -> IO SecureBytes
secretBytes s = fromByteString . C8.pack =<< secretText s

sameSecret :: Secret -> Secret -> IO Bool
sameSecret (Secret a _ _) (Secret b _ _) = constantEq <$> toByteString a <*> toByteString b

wipeSecret :: Secret -> IO ()
wipeSecret (Secret buf _ _) = zeroAndFree buf

-- | A field's line: at most @width@ characters around the cursor.
fieldWindow :: Int -> String -> Int -> String
fieldWindow width chars cursor =
    let start = max 0 (cursor - width)
        (before, after) = splitAt (cursor - start) (drop start chars)
    in "\x25B8 " ++ before ++ "\x2588" ++ take (max 0 (width - length before)) after
