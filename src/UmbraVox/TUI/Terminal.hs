-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Terminal
    ( -- * ANSI helpers
      esc, csi, goto, clearScreen
    , hideCursor, showCursor
    , setFg, resetSGR, bold, inverse
    , padR, isPfx
    , probeColour
    , withRawMode, frame, mouseOff
      -- * Terminal size
    , getTermSize
      -- * Clipboard
    , clipboardSequence
    ) where

import Control.Exception (bracket_, catch, SomeException, throw)
import Text.Read (readMaybe)
import Control.Monad (void)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import System.Timeout (timeout)
import UmbraVox.Edit.Highlight (probeAnswer, probeQuery)
import System.IO (hFlush, hGetChar, stdout, stdin, hSetBuffering, BufferMode(..),
                  hSetEcho)
import System.Process (CreateProcess(close_fds), proc, readCreateProcess)
import UmbraVox.TUI.Constants (defaultTermRows, defaultTermCols)
import UmbraVox.TUI.Text (padRight)

-- ANSI / helpers ----------------------------------------------------------
esc :: String -> String; esc code = "\ESC[" ++ code
csi :: String -> IO (); csi s = putStr (esc s)
goto :: Int -> Int -> IO (); goto r c = csi (show r ++ ";" ++ show c ++ "H")
clearScreen :: IO (); clearScreen = csi "2J" >> csi "H" >> hFlush stdout
hideCursor, showCursor :: IO ()
hideCursor = putStr "\ESC[?25l"; showCursor = putStr "\ESC[?25h"
setFg :: Int -> IO (); setFg c = csi (show c ++ "m")
resetSGR :: IO (); resetSGR = csi "0m"
bold :: IO (); bold = csi "1m"
inverse :: IO (); inverse = csi "7m"
padR :: Int -> String -> String; padR = padRight
isPfx :: String -> String -> Bool
isPfx [] _ = True; isPfx _ [] = False
isPfx (x:xs) (y:ys) = x == y && isPfx xs ys

-- | @stty@ on the terminal; it inherits no other descriptor of the app.
stty :: [String] -> IO String
stty args = readCreateProcess (proc "stty" (["-F", "/dev/tty"] ++ args)) { close_fds = True } ""

withRawMode :: IO a -> IO a
withRawMode act = do
    -- The runtime restores at exit the settings it first saw: let it see the
    -- terminal before stty makes it raw, or the shell is left raw.
    hSetBuffering stdin NoBuffering
    hSetEcho stdin False
    -- Disable XON/XOFF BEFORE entering raw mode (uses /dev/tty explicitly)
    void (stty ["-ixon", "-ixoff", "raw", "-echo"] `catch`
          (\(_ :: SomeException) -> pure ""))
    hideCursor
    putStr mouseOn
    hFlush stdout
    -- A frame goes out in one flush ('frame').
    hSetBuffering stdout (BlockBuffering (Just 262144))
    result <- alternateScreen act `catch` (\(e :: SomeException) -> do
        cleanup
        throw e)
    cleanup
    pure result
  where
    cleanup = do
        -- Disable mouse reporting before restoring line mode.
        putStr mouseOff
        showCursor
        putStr "\ESC[?25h"  -- ensure cursor visible
        hFlush stdout
        hSetBuffering stdout LineBuffering
        -- Restore terminal FIRST via stty before changing Haskell buffering
        void (stty ["sane", "echo", "ixon"] `catch`
              (\(_ :: SomeException) -> pure ""))
        hSetBuffering stdin LineBuffering
        hSetEcho stdin True

-- | Run @act@ on the alternate screen, so that nothing of it stays in the
-- terminal's scrollback; the normal screen is back afterwards.
alternateScreen :: IO a -> IO a
alternateScreen = bracket_ (putStr "\ESC[?1049h" >> clearScreen)
    (clearScreen >> putStr "\ESC[?1049l" >> hFlush stdout)

-- | Whether the terminal answers for colour 1.  Waits at most a fifth of a
-- second for each character of the answer; no answer is "no".
probeColour :: IO Bool
probeColour = do
    putStr probeQuery
    hFlush stdout
    go (0 :: Int) ""
  where
    go n sofar = case probeAnswer sofar of
        Just answer -> pure answer
        Nothing
            | n > 200 -> pure False
            | otherwise -> timeout 200000 (hGetChar stdin) >>= maybe (pure False)
                (\c -> go (n + 1) (sofar ++ [c]))

-- | xterm mouse reporting: 1000 click and release, 1002 motion while a
-- button is held, 1006 SGR coordinates; 2004 marks a paste as one.
mouseOn, mouseOff :: String
mouseOn = "\ESC[?1000h\ESC[?1002h\ESC[?1006h\ESC[?2004h"
mouseOff = "\ESC[?2004l\ESC[?1006l\ESC[?1002l\ESC[?1000l"

-- | One screen update: the terminal shows it whole (synchronized output,
-- ignored by terminals without it) and it is flushed once, at the end.
frame :: IO a -> IO a
frame = bracket_ (csi "?2026h") (csi "?2026l" >> hFlush stdout)

-- Terminal size detection -------------------------------------------------
getTermSize :: IO (Int, Int)  -- (rows, cols)
getTermSize = do
    result <- stty ["size"]
              `catch` (\(_ :: SomeException) ->
                  pure (show defaultTermRows ++ " " ++ show defaultTermCols))
    let cleaned = filter (\ch -> (ch >= '0' && ch <= '9') || ch == ' ') result
        ws = words cleaned
    case ws of
        [r, c'] -> case (readMaybe r, readMaybe c') of
            (Just rows, Just cols) -> pure (rows, cols)
            _                      -> pure (defaultTermRows, defaultTermCols)
        _       -> pure (defaultTermRows, defaultTermCols)

-- | The OSC 52 sequence that puts @text@, as UTF-8, on the terminal's
-- clipboard.
clipboardSequence :: String -> String
clipboardSequence text = "\ESC]52;c;" ++ base64 (BL.toStrict (BB.toLazyByteString (BB.stringUtf8 text))) ++ "\a"

base64 :: BS.ByteString -> String
base64 = go . BS.unpack
  where
    go (a : b : c : rest) = quad 4 [a, b, c] ++ go rest
    go [] = ""
    go left = quad (length left + 1) (take 3 (left ++ [0, 0])) ++ replicate (3 - length left) '='
    quad n group = let v = foldl (\acc x -> (acc `shiftL` 8) .|. fromIntegral x) (0 :: Int) group
                   in take n [ alphabet !! ((v `shiftR` s) .&. 63) | s <- [18, 12, 6, 0] ]
    alphabet = ['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "+/"
