-- SPDX-License-Identifier: Apache-2.0
-- | The full-screen views of Share My Card (D22-02, D22-34, D22-35): the QR
-- code, the link as plain text, saving both, and copying the link.  All are
-- given the one link the Share screen shows; it holds no private key.
module UmbraVox.TUI.Contacts.ShareViews
    ( CardText(..)
    , openQrView
    , openTextView
    , saveCard
    , copyLink
    , copyFingerprint
    , clipboardSequence
    ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isControl)
import Data.IORef (writeIORef)
import System.IO (hFlush, stdout)

import UmbraVox.App.SharedFile (SaveResult(..), saveShared)
import UmbraVox.Protocol.QR.Encode (Level(..), Matrix, encodeQR)
import UmbraVox.Protocol.QR.Image (pngImage, terminalLines, terminalSize)
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.TUI.Contacts.View (leaveModal)
import UmbraVox.TUI.Layout (sizeValid)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types

-- | One card as shown: its link, the day it expires and the name of its
-- files (from the fingerprint and that day, never from a display name).
data CardText = CardText
    { ctLink    :: String
    , ctExpires :: String
    , ctFile    :: String
    , ctOwn     :: Maybe String  -- ^ our full fingerprint, formatted
    }

pngScale :: Int
pngScale = 8

showFull :: AppState -> String -> (Int -> Int -> [String]) -> [(Char, IO ())] -> IO ()
showFull st view draw keys =
    writeIORef (asDialogMode st) (Just (DlgFull (FullView view draw keys)))

wrapped :: Int -> String -> [String]
wrapped width = go . map (\c -> if isControl c then '?' else c)
  where
    go s = case splitAt (max 1 width) s of
        (a, "") -> [a]
        (a, rest) -> a : go rest

-- | What is shown instead below 80x24.
tooSmall :: Int -> Int -> [String]
tooSmall rows cols = concatMap (wrapped cols)
    [ "Terminal size: " ++ show cols ++ "x" ++ show rows ++ "."
    , "Required: min 80x24."
    , "S save QR, Esc close" ]

openQrView :: AppState -> CardText -> Bool -> IO ()
openQrView st card invert = do
    ascii <- (== Just True) . optAscii <$> currentOptions
    if ascii then showFull st "qr" noBlocks [ ('s', saveCard st card False), ('t', openTextView st card) ] else
      showFull st (if invert then "qr-inverted" else "qr") (qrLines invert (encodeQR LevelL (C8.pack (ctLink card))))
        [ ('i', openQrView st card (not invert)), ('s', saveCard st card False), ('t', openTextView st card) ]

noBlocks :: Int -> Int -> [String]
noBlocks _ cols = concatMap (wrapped cols)
    [ "A QR code needs block characters, which ascii mode does not draw."
    , "", "T text  S save  Esc close" ]

qrLines :: Bool -> Maybe Matrix -> Int -> Int -> [String]
qrLines invert code rows cols
    | not (sizeValid rows cols) = tooSmall rows cols
    | otherwise = case code of
        Nothing -> [ "The link is too long for a QR code.", "T text  S save  Esc close" ]
        Just m -> let (w, h) = terminalSize m
                  in if w <= cols && h < rows
                      then terminalLines invert m ++ ["I invert  S save  T text  Esc close"]
                      else [ "The QR code needs a terminal of " ++ show (max 80 w) ++ "x" ++ show (max 24 (h + 1))
                           , "(columns x rows); this one is " ++ show cols ++ "x" ++ show rows ++ "."
                           , "", "T text  S save  Esc close" ]

-- | The link alone, borderless, so it can be selected with the mouse, and
-- our full fingerprint on one unframed line (L22-14).
openTextView :: AppState -> CardText -> IO ()
openTextView st card = textView st card []

-- | The text view; @note@ replaces the lines under the fingerprint.
textView :: AppState -> CardText -> [String] -> IO ()
textView st card note = showFull st "share-text" draw
    (('s', saveCard st card False) : [ ('f', copyFingerprint st card fp) | Just fp <- [ctOwn card] ])
  where
    draw rows cols
        | not (sizeValid rows cols) = tooSmall rows cols
        | otherwise = wrapped cols (ctLink card)
            ++ [ "", "Valid until " ++ ctExpires card ++ " (UTC)." ]
            ++ maybe [] (\fp -> [ "Your fingerprint:", fp ]) (ctOwn card)
            ++ concatMap (wrapped cols) note
            ++ [ "S save" ++ maybe "" (const "  F copy fingerprint") (ctOwn card)
                 ++ "  Esc close (selecting may need Shift)" ]

-- | Only on a press of F, like 'copyLink'.  The status line is hidden behind
-- a full view, so the view says it too.
copyFingerprint :: AppState -> CardText -> String -> IO ()
copyFingerprint st card fp = do
    putStr (clipboardSequence fp)
    hFlush stdout
    let said = copyRequested
    applyRuntimeEvents st [ EventSetStatus said ]
    textView st card [ said ]

-- | Save the picture and the link; ask before replacing a file.  Works at
-- any terminal size (D22-02).
saveCard :: AppState -> CardText -> Bool -> IO ()
saveCard st card replace = case encodeQR LevelM link of
    Nothing -> report "share-save-failed" ["The link is too long for a QR code."] []
    Just m -> saveShared replace (ctFile card)
        [ (".png", pngImage pngScale m), (".txt", link <> C8.pack "\n") ] >>= result
  where
    link = C8.pack (ctLink card)
    result (SavedFiles paths) = report "share-saved" ("Saved (only you can read them):" : paths) []
    result (FilesExist paths) = report "share-exists"
        ("Already there:" : paths ++ ["Y replace   N keep"])
        [ ('y', saveCard st card True), ('n', leaveModal st) ]
    result (SaveFailed why) = report "share-save-failed" ["Not saved:", why] []
    report view body = showFull st view (\_ cols -> concatMap (wrapped cols) (body ++ ["Esc close"]))

-- | The OSC 52 sequence that puts @text@ on the terminal's clipboard.
clipboardSequence :: String -> String
clipboardSequence text = "\ESC]52;c;" ++ base64 (C8.pack text) ++ "\a"

base64 :: BS.ByteString -> String
base64 = go . BS.unpack
  where
    go (a : b : c : rest) = quad 4 [a, b, c] ++ go rest
    go [] = ""
    go left = quad (length left + 1) (take 3 (left ++ [0, 0])) ++ replicate (3 - length left) '='
    quad n group = let v = foldl (\acc x -> (acc `shiftL` 8) .|. fromIntegral x) (0 :: Int) group
                   in take n [ alphabet !! ((v `shiftR` s) .&. 63) | s <- [18, 12, 6, 0] ]
    alphabet = ['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "+/"

-- | The terminal never answers, so nothing says it was copied.
copyRequested :: String
copyRequested = "Copy requested (your terminal may ignore it). Other programs may read it."

-- | Only on a press of the button (D22-35).  The terminal does not answer,
-- so nothing says the link was copied.
copyLink :: AppState -> CardText -> IO ()
copyLink st card = do
    putStr (clipboardSequence (ctLink card))
    hFlush stdout
    applyRuntimeEvents st
        [ EventSetStatus copyRequested ]
