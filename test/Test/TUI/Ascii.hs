-- SPDX-License-Identifier: Apache-2.0
-- | ascii = on (L22-19) and the first start question (L22-18).
module Test.TUI.Ascii (runTests) where

import Control.Exception (bracket)
import Control.Monad (forM)
import Data.Char (ord)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.IO

import Test.TUI.Screens (base, dialogs, sizes)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.TUI.Ascii (asciiChar, asciiEncoding)
import UmbraVox.TUI.FirstStart (firstStartQuestion, isYes)
import UmbraVox.TUI.Guides (gettingStarted, troubleshooting)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeNetwork (inboundPathOpen)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[ascii] ASCII drawing and the first start question"
    and <$> sequence [testWidths, testEveryScreen, testAnswers, testQuestion, testConfigured]

testWidths :: IO Bool
testWidths = assertEq "each character keeps its width" []
    [ c | c <- "\x2500\x2502\x256D\x25B8\x2022\x00B7\x2014\x2026\x2588\x00E9\x6F22\x1F600"
    , length (asciiChar c) /= displayWidth [c] || any ((> 126) . ord) (asciiChar c) ]

-- | What one render writes through the ascii encoding.
written :: AppState -> (Int, Int) -> IO String
written st size@(rows, cols) = do
    writeIORef (asTermSize st) size
    writeIORef (asLayout st) (calcLayout rows cols)
    writeIORef (asLastRenderToken st) Nothing
    dir <- getProjectTmpDir
    let path = dir </> "ascii-screen.txt"
    bracket (openFile path WriteMode) hClose $ \file -> do
        hSetEncoding file asciiEncoding
        hFlush stdout
        bracket (hDuplicate stdout) (\old -> hDuplicateTo old stdout >> hClose old) $ \_ -> do
            hDuplicateTo file stdout
            hSetEncoding stdout asciiEncoding
            render st
            hFlush stdout
    out <- withBinaryFile path ReadMode $ \h -> do
        s <- hGetContents h
        length s `seq` pure s
    removeFile path
    pure out

-- | A byte above 0x7E, or a colour sequence.
foreign' :: String -> [String]
foreign' out = [ "byte " ++ show (ord c) | c <- take 3 (filter ((> 126) . ord) out) ]
    ++ take 3 [ "colour " ++ p | '\ESC' : '[' : rest <- tails' out
              , let (p, end) = break (`elem` ['@' .. '~']) rest, take 1 end == "m"
              , any colour (words (map (\c -> if c == ';' then ' ' else c) p)) ]
  where
    tails' s = case s of
        [] -> []
        (_ : rest) -> s : tails' rest
    colour n = let v = read n :: Int in (v >= 30 && v < 50) || (v >= 90 && v < 108)

testEveryScreen :: IO Bool
testEveryScreen = do
    st <- base
    let shown = ("main", Nothing) : [ (n, Just d) | (n, d) <- dialogs ++
            [ ("getting started", gettingStarted), ("troubleshooting", troubleshooting) ] ]
    bad <- forM [ (s, x) | s <- (20, 60) : sizes, x <- shown ] $ \(size, (name, dlg)) -> do
        writeIORef (asDialogMode st) dlg
        found <- foreign' <$> written st size
        pure [ (size, name, f) | f <- found ]
    menus <- forM [minBound .. maxBound :: MenuTab] $ \tab -> do
        writeIORef (asDialogMode st) Nothing
        writeIORef (asMenuOpen st) (Just tab)
        out <- written st (24, 80)
        pure (foreign' out, tab == MenuQuit || "> " `isInfixOf` out)
    a <- assertEq "no byte above 0x7E and no colour on any screen or dialog" [] (concat bad)
    b <- assertEq "the open menu has no colour and marks its row" ([], True)
        (concatMap fst menus, all snd menus)
    pure (a && b)

testAnswers :: IO Bool
testAnswers = assertEq "only y and yes are yes"
    [True, True, True, False, False, False, False]
    (map isYes ["y", "YES", " yes ", "", "n", "ye", "yess"])

testQuestion :: IO Bool
testQuestion = do
    results <- forM [(Just "y", RequestsCard), (Just "", RequestsNone), (Nothing, RequestsNone)] $
        \(answer, expected) -> do
            st <- mkTestState
            let cfg = asConfig st
            writeIORef (cfgRequestPolicy cfg) RequestsNone
            writeIORef (cfgAdvertisedEndpoints cfg) []
            open <- inboundPathOpen cfg
            said <- newIORef []
            firstStartQuestion (pure answer) (\l -> modifyIORef' said (++ [l])) st
            first <- take 1 <$> readIORef said
            now <- readIORef (cfgRequestPolicy cfg)
            later <- inboundPathOpen cfg
            listener <- readIORef (cfgListenerThread cfg)
            assertEq ("answer " ++ show answer ++ ": the setting; nothing started")
                (expected, False, False, True) (now, open, later, null listener)
                >>= \ok -> (&& ok) <$> assertEq "first: what the card is"
                    ["  Your contact card is what you give to people so that they can reach you."] first
    pure (and results)

-- | With an endpoint in the configuration the path is open whatever is
-- answered: that is the configuration's doing.
testConfigured :: IO Bool
testConfigured = do
    results <- forM ["y", "n"] $ \answer -> do
        st <- mkTestState
        let cfg = asConfig st
        writeIORef (cfgRequestPolicy cfg) RequestsNone
        writeIORef (cfgListenPort cfg) 0
        writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "192.0.2.1" 7853]
        open <- inboundPathOpen cfg
        firstStartQuestion (pure (Just answer)) (const (pure ())) st
        later <- inboundPathOpen cfg
        assertEq ("answer " ++ answer ++ " changes no path") (True, True) (open, later)
    pure (and results)
