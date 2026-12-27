-- SPDX-License-Identifier: Apache-2.0
-- | The QR view, the text view, saving and copying of Share My Card (A7
-- part 4b, D22-02): what the screen, the files and the clipboard hold is
-- read back and compared, at 80x24, below it and where the code fits.
module Test.TUI.ShareViews (runTests) where

import Control.Exception (bracket, evaluate)
import Control.Monad (forM)
import Data.Bits (shiftL, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isControl, isDigit)
import Data.IORef (readIORef, writeIORef)
import Data.List (elemIndex, intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory
    ( createDirectoryIfMissing, createDirectoryLink, createFileLink, doesDirectoryExist, listDirectory
    , removePathForcibly )
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode(..), hClose, hFlush, hGetContents, hSetEncoding, openFile, stdout, utf8)
import System.Posix.Files (fileMode, getFileStatus)

import Test.Protocol.QRDecode (decodeSymbol)
import Test.TUI.Contacts hiding (runTests)
import Test.TUI.Sim.Util (usePlaceholderRelay)
import Test.Util (assertEq, getProjectTmpDir, withLoopback)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.Identity.Card (cardMaxSize)
import UmbraVox.Identity.Pin (formatFingerprint, parseFingerprint)
import UmbraVox.Identity.Store (identityStoreFingerprint)
import UmbraVox.TUI.Contacts.ShareViews (CardText(..), openTextView)
import UmbraVox.TUI.Input (handleDialog)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[share-views] QR view, text, save and copy of the contact card"
    and <$> sequence
        [ testSameBytes, testOwnFingerprint, testLongestLink, testSizes, testSmall, testSave, testLinks
        , testNewCard, testLock ]

-- Setup -----------------------------------------------------------------------

-- | A peer with its own data directory, at Share My Card.
withShare :: String -> String -> (AppState -> FilePath -> IO a) -> IO a
withShare name display act = do
    me <- mkPeer name
    tmp <- getProjectTmpDir
    let dir = tmp </> "share-views" </> name
    removePathForcibly dir
    createDirectoryIfMissing True dir
    writeIORef (cfgDisplayName (asConfig (pSt me))) display
    usePlaceholderRelay (asConfig (pSt me))
    bracket currentOptions setOptions $ \saved -> do
        setOptions saved { optData = Just dir }
        runRuntimeCommand (pSt me) CmdShowContactCard
        act (pSt me) (dir </> "shared")

-- | The bytes written to standard output by @act@.
captured :: IO () -> IO String
captured act = do
    tmp <- getProjectTmpDir
    let path = tmp </> "share-views-capture"
    hFlush stdout
    bracket (hDuplicate stdout) (\old -> hDuplicateTo old stdout >> hClose old) $ \_ -> do
        h <- openFile path WriteMode
        hSetEncoding h utf8
        hDuplicateTo h stdout
        act
        hFlush stdout
        hClose h
    r <- openFile path ReadMode
    hSetEncoding r utf8
    out <- hGetContents r
    _ <- evaluate (length out)
    hClose r
    pure out

-- | Render at @rows@ x @cols@.
screenAt :: AppState -> Int -> Int -> IO String
screenAt st rows cols = do
    writeIORef (asTermSize st) (rows, cols)
    captured (render st)

fullLines :: AppState -> Int -> Int -> IO [String]
fullLines st rows cols = do
    dlg <- readIORef (asDialogMode st)
    pure $ case dlg of
        Just (DlgFull v) -> fvDraw v rows cols
        _ -> []

viewId :: AppState -> IO String
viewId st = do
    dlg <- readIORef (asDialogMode st)
    pure $ case dlg of
        Just (DlgFull v) -> fvId v
        _ -> ""

-- Reading the screen back --------------------------------------------------

-- | The half-block cells of a screen: (row, column) to (upper dark, lower dark).
cells :: String -> Map.Map (Int, Int) (Bool, Bool)
cells = go (1, 1) (False, False) Map.empty
  where
    go _ _ acc [] = acc
    go at colour acc ('\ESC' : '[' : rest) =
        let (params, after) = break (\x -> not (isDigit x || x `elem` (";?" :: String))) rest
            numbers = map (read . ('0' :)) (split params) :: [Int]
        in case after of
            ('H' : more) -> go (pair numbers) colour acc more
            ('m' : more) -> go at (colours colour numbers) acc more
            (_ : more) -> go at colour acc more
            [] -> acc
    go (r, c) colour acc ('\x2580' : rest) = go (r, c + 1) colour (Map.insert (r, c) colour acc) rest
    go (r, c) colour acc (_ : rest) = go (r, c + 1) colour acc rest
    split s = case break (== ';') s of
        (a, []) -> [a]
        (a, _ : b) -> a : split b
    pair (a : b : _) = (a, b)
    pair _ = (1, 1)
    colours = foldl one
    one (top, low) n
        | n == 30 = (True, low)
        | n == 97 = (False, low)
        | n == 40 = (top, True)
        | n == 107 = (top, False)
        | otherwise = (top, low)

-- | The symbol on a screen without its quiet zone, which must be light;
-- @invert@ undoes swapped colours.
symbolOf :: Bool -> String -> Maybe [[Bool]]
symbolOf invert screen
    | Map.null found = Nothing
    | all (not . or) (take 4 grid) && all (\line -> not (or (take 4 line ++ drop (width - 4) line))) grid
        = Just (take size (map (take size . drop 4) (drop 4 grid)))
    | otherwise = Nothing
  where
    found = cells screen
    width = maximum (map snd (Map.keys found))
    size = width - 8
    grid = take width
        [ [ (if half then snd else fst) (Map.findWithDefault (False, False) (r, c) found) /= invert
          | c <- [1 .. width] ]
        | r <- [1 .. maximum (map fst (Map.keys found))], half <- [False, True] ]

decodedScreen :: Bool -> String -> Maybe BS.ByteString
decodedScreen invert screen = snd <$> (symbolOf invert screen >>= decodeSymbol)

-- Reading the PNG back ----------------------------------------------------

word32 :: BS.ByteString -> Word32
word32 = BS.foldl' (\a b -> a * 256 + fromIntegral b) 0 . BS.take 4

crc :: BS.ByteString -> Word32
crc = xor 0xFFFFFFFF . BS.foldl' byte 0xFFFFFFFF
  where
    byte c b = iterate one (c `xor` fromIntegral b) !! 8
    one c = (c `shiftR` 1) `xor` (if testBit c 0 then 0xEDB88320 else 0)

chunksOfPng :: BS.ByteString -> Maybe [(String, BS.ByteString)]
chunksOfPng bs
    | BS.null bs = Just []
    | otherwise =
        let len = fromIntegral (word32 bs)
            named = BS.take (4 + len) (BS.drop 4 bs)
            after = BS.drop (8 + len) bs
        in if BS.length named == 4 + len && crc named == word32 after
            then ((C8.unpack (BS.take 4 named), BS.drop 4 named) :) <$> chunksOfPng (BS.drop 4 after)
            else Nothing

inflateStored :: BS.ByteString -> BS.ByteString
inflateStored bs =
    let len = fromIntegral (BS.index bs 1) .|. (fromIntegral (BS.index bs 2) `shiftL` 8)
        (now, later) = BS.splitAt len (BS.drop 5 bs)
    in if BS.index bs 0 == 1 then now else now <> inflateStored later

adler :: BS.ByteString -> Word32
adler raw = let (a, b) = BS.foldl' step (1, 0) raw in b * 65536 + a
  where
    step (a, b) x = let a' = (a + fromIntegral x) `mod` 65521 in (a', (b + a') `mod` 65521)

-- | The symbol of a saved picture: 8 pixels a module, quiet zone removed.
pngSymbol :: BS.ByteString -> Maybe [[Bool]]
pngSymbol file = do
    found <- if BS.take 8 file == BS.pack [137, 80, 78, 71, 13, 10, 26, 10]
                 then chunksOfPng (BS.drop 8 file) else Nothing
    header <- lookup "IHDR" found
    body <- lookup "IDAT" found
    let width = fromIntegral (word32 header) :: Int
        raw = inflateStored (BS.drop 2 body)
        rows = [ BS.unpack (BS.take width (BS.drop (y * (width + 1) + 1) raw)) | y <- [0, 8 .. width - 1] ]
        side = width `div` 8 - 8
        dark line = [ line !! (8 * x) == 0 | x <- [0 .. width `div` 8 - 1] ]
    if BS.length raw == width * (width + 1) && adler raw == word32 (BS.drop (BS.length body - 4) body)
        then Just (take side (map (take side . drop 4 . dark) (drop 4 rows)))
        else Nothing

-- | The link the Copy button sends.
copied :: AppState -> IO String
copied st = do
    out <- captured (() <$ press st "Copy Link")
    -- The screen stays open with Copy selected; 'press' starts from none.
    modal st >>= mapM_ (\m -> writeIORef (asDialogMode st) (Just (DlgModal m { mdSelected = Nothing })))
    let after = drop 7 out  -- past the OSC 52 header
    pure $ if "\ESC]52;c;" `isPrefixOf` out && "\a" `isSuffixOf` out
        then C8.unpack (unbase64 (takeWhile (/= '\a') after))
        else ""

unbase64 :: String -> BS.ByteString
unbase64 = BS.pack . go . map value . takeWhile (/= '=')
  where
    value ch = fromMaybe 0 (elemIndex ch (['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "+/"))
    go (a : b : c : d : rest) = bytes [a, b, c, d] 3 ++ go rest
    go [] = []
    go left = bytes (take 4 (left ++ [0, 0, 0])) (length left - 1)
    bytes four n = let v = foldl (\acc x -> acc * 64 + x) 0 four
                   in take n [ fromIntegral ((v `shiftR` s) .&. 255) | s <- [16, 8, 0] ]

-- Tests -----------------------------------------------------------------------

testSameBytes :: IO Bool
testSameBytes = withShare "sv-same" "../x[31m;z" $ \st folder -> do
    link <- copied st
    a <- assertEq "Copy sends a card link" True ("umbravox://card#" `isPrefixOf` link)
    _ <- press st "Show QR"
    screen <- screenAt st 60 100
    b <- assertEq "the screen's code is the copied link" (Just (C8.pack link)) (decodedScreen False screen)
    handleDialog st (KeyChar 'i')
    inverted <- screenAt st 60 100
    c <- assertEq "Invert swaps the colours and keeps the link" (Just (C8.pack link)) (decodedScreen True inverted)
    plain <- fullLines st 60 100
    d <- assertEq "no control byte from the card or name" True
        (not (null plain) && all (not . isControl) (stripSgr (concat plain)))
    handleDialog st (KeyChar 't')
    text <- fullLines st 24 80
    e <- assertEq "the text view holds the whole link, borderless" True
        (link `isInfixOf` concat (takeWhile (not . null) text) && all ((<= 80) . length) text)
    handleDialog st (KeyChar 's')
    names <- sort <$> listDirectory folder
    txt <- mapM (BS.readFile . (folder </>)) (filter (".txt" `isSuffixOf`) names)
    png <- mapM (BS.readFile . (folder </>)) (filter (".png" `isSuffixOf`) names)
    f <- assertEq "the text file is the same link" [C8.pack (link ++ "\n")] txt
    g <- assertEq "the picture decodes to the same link" [Just (C8.pack link)]
        (map (\p -> snd <$> (pngSymbol p >>= decodeSymbol)) png)
    pure (a && b && c && d && e && f && g)
  where
    stripSgr ('\ESC' : rest) = stripSgr (drop 1 (dropWhile (/= 'm') rest))
    stripSgr (x : xs) = x : stripSgr xs
    stripSgr [] = []

-- | L22-14: our fingerprint is shown in full and F copies exactly it.
testOwnFingerprint :: IO Bool
testOwnFingerprint = withShare "sv-fp" "Ann" $ \st folder -> do
    link <- copied st
    store <- readIORef (cfgIdentityStore (asConfig st)) >>= maybe (fail "no store") pure
    fp <- identityStoreFingerprint store >>= maybe (fail "no fingerprint") (pure . formatFingerprint)
    opened <- captured (() <$ press st "Text")
    a <- assertEq "nothing is sent before the press" False ("\ESC]52;" `isInfixOf` opened)
    text <- fullLines st 24 80
    b <- assertEq "the full fingerprint on one line of its own" (79, True, True)
        (length fp, fp `elem` text, "Your fingerprint:" `elem` text)
    out <- captured (handleDialog st (KeyChar 'f'))
    let payload = if "\ESC]52;c;" `isPrefixOf` out && "\a" `isSuffixOf` out
            then C8.unpack (unbase64 (takeWhile (/= '\a') (drop 7 out))) else ""
    c <- assertEq "the copy is exactly the fingerprint" fp payload
    -- F9: the next tick must not clear an open full view.
    _ <- screenAt st 24 80
    tick <- screenAt st 24 80
    drawnOnce <- assertEq "a later tick leaves the view drawn" False ("\ESC[2J" `isInfixOf` tick)
    d <- assertEq "the pin parser accepts it" True (sameAs (parseFingerprint payload) fp)
    after <- fullLines st 24 80
    e <- assertEq "the view says others may see it, not that it was copied" (True, False)
        (any ("Other programs may read it" `isInfixOf`) after, any ("copied" `isInfixOf`) after)
    handleDialog st (KeyChar 's')
    names <- listDirectory folder
    txt <- mapM (BS.readFile . (folder </>)) (filter (".txt" `isSuffixOf`) names)
    g <- assertEq "the saved text file is still the link alone" [C8.pack (link ++ "\n")] txt
    pure (and [a, b, c, d, drawnOnce, e, g])
  where
    sameAs parsed fp = fmap formatFingerprint parsed == Just fp

-- | The longest link a 512-byte card can give fits 80x24 with the
-- fingerprint and the footer.
testLongestLink :: IO Bool
testLongestLink = withShare "sv-long" "Ann" $ \st _ -> do
    let link = "umbravox://card#" ++ replicate ((cardMaxSize * 4 + 2) `div` 3) 'A'
        fp = intercalate ":" (replicate 16 "abcd")
    openTextView st (CardText link "2027-01-01" "card-x" (Just fp))
    text <- fullLines st 24 80
    a <- assertEq "within 80x24" (True, True)
        (length text <= 24, all ((<= 80) . length) text)
    b <- assertEq "link, fingerprint and keys all shown" (True, True, True)
        (link `isInfixOf` concat text, fp `elem` text, "F copy fingerprint" `isInfixOf` last text)
    _ <- captured (handleDialog st (KeyChar 'f'))
    after <- fullLines st 24 80
    c <- assertEq "still within 80x24 after the copy" True (length after <= 24 && all ((<= 80) . length) after)
    pure (a && b && c)

testSizes :: IO Bool
testSizes = withShare "sv-sizes" "Ann" $ \st _ -> do
    fitted <- screenFits "Share My Card with its buttons" st
    _ <- press st "Show QR"
    small <- screenAt st 24 80
    a <- assertEq "80x24: the size needed is named, Text and Save offered" (True, True, True)
        ("needs a terminal of " `isInfixOf` small, "T text" `isInfixOf` small, "S save" `isInfixOf` small)
    need <- fullLines st 24 80
    let wanted = [ w | line <- need, w <- words line, 'x' `elem` w, all (\ch -> isDigit ch || ch == 'x') w ]
    b <- case wanted of
        (size : _) -> do
            let (w, rest) = break (== 'x') size
            exact <- screenAt st (read (drop 1 rest)) (read w)
            less <- screenAt st (read (drop 1 rest) - 1) (read w)
            assertEq "the named size shows the code, one row less does not" (True, False)
                (decodedScreen False exact /= Nothing, decodedScreen False less /= Nothing)
        [] -> assertEq "a size is named" True False
    handleDialog st KeyEscape
    after <- screenAt st 24 80
    c <- assertEq "leaving clears the screen and draws the main screen" (True, False)
        ("\ESC[?2026h\ESC[2J" `isPrefixOf` after, '\x2580' `elem` after)
    pure (fitted && a && b && c)

testSmall :: IO Bool
testSmall = do
    results <- forM [("sv-small-share", False), ("sv-small-qr", True)] $ \(name, viaQr) ->
        withShare name "Ann" $ \st folder -> do
            if viaQr then () <$ press st "Show QR" else pure ()
            screen <- screenAt st 20 70
            a <- assertEq "below 80x24: the warning offers saving" (True, True)
                ("80x24" `isInfixOf` screen, "S save QR, Esc close" `isInfixOf` screen)
            handleDialog st (KeyChar 's')
            saved <- doesDirectoryExist folder
            files <- if saved then length <$> listDirectory folder else pure 0
            handleDialog st KeyEscape
            open <- readIORef (asDialogMode st)
            b <- assertEq "S saves both files, Esc closes" (2, Nothing) (files, open)
            pure (a && b)
    large <- withShare "sv-large" "Ann" $ \st folder -> do
        writeIORef (asTermSize st) (24, 80)
        handleDialog st (KeyChar 's')
        saved <- doesDirectoryExist folder
        assertEq "at 80x24 a letter on the Share screen does nothing" False saved
    pure (and results && large)

testSave :: IO Bool
testSave = withShare "sv-save" "../../escape" $ \st folder -> do
    _ <- press st "Save"
    names <- sort <$> listDirectory folder
    a <- assertEq "two files named from the fingerprint and date, not the name" (True, True)
        (length names == 2, all (\n -> "card-" `isPrefixOf` n && not ("escape" `isInfixOf` n)) names)
    modes <- mapM (fmap ((.&. 0o777) . fileMode) . getFileStatus . (folder </>)) names
    b <- assertEq "owner only" [0o600, 0o600] modes
    shown <- concat <$> fullLines st 24 80
    c <- assertEq "the full paths are shown" True (all (\n -> (folder </> n) `isInfixOf` shown) names)
    let one = folder </> takeFileName (head' names)
    BS.writeFile one (C8.pack "mine")
    handleDialog st KeyEscape
    runRuntimeCommand st CmdShowContactCard
    _ <- press st "Save"
    asked <- viewId st
    handleDialog st (KeyChar 'n')
    kept <- BS.readFile one
    d <- assertEq "an existing file: asked, N keeps it" ("share-exists", C8.pack "mine") (asked, kept)
    runRuntimeCommand st CmdShowContactCard
    _ <- press st "Save"
    handleDialog st (KeyChar 'y')
    replaced <- BS.readFile one
    left <- length <$> listDirectory folder
    e <- assertEq "Y replaces it; nothing else is left" (True, 2) (replaced /= C8.pack "mine", left)
    pure (a && b && c && d && e)
  where
    head' = foldr const ""

testLinks :: IO Bool
testLinks = do
    target <- withShare "sv-link-file" "Ann" $ \st folder -> do
        _ <- press st "Save"
        names <- listDirectory folder
        let victim = folder </> "victim"
        BS.writeFile victim (C8.pack "keep")
        mapM_ (\n -> removePathForcibly (folder </> n) >> createFileLink victim (folder </> n)) names
        handleDialog st KeyEscape
        runRuntimeCommand st CmdShowContactCard
        _ <- press st "Save"
        said <- viewId st
        handleDialog st (KeyChar 'y')
        now <- BS.readFile victim
        assertEq "a symlink at the target is refused" ("share-save-failed", C8.pack "keep") (said, now)
    folderLink <- withShare "sv-link-folder" "Ann" $ \st folder -> do
        let elsewhere = folder ++ "-elsewhere"
        createDirectoryIfMissing True elsewhere
        createDirectoryLink elsewhere folder
        _ <- press st "Save"
        said <- viewId st
        inside <- listDirectory elsewhere
        assertEq "a symlinked folder is refused" ("share-save-failed", []) (said, inside)
    pure (target && folderLink)

testNewCard :: IO Bool
testNewCard = withShare "sv-new" "Ann" $ \st _ -> do
    old <- copied st
    _ <- press st "New card"
    _ <- press st "Make it now"
    new <- copied st
    _ <- press st "Show QR"
    screen <- screenAt st 60 100
    assertEq "after New card the QR shows the new one" (True, Just (C8.pack new))
        (old /= new, decodedScreen False screen)

testLock :: IO Bool
testLock = withShare "sv-lock" "Ann" $ \st _ -> do
    tmp <- getProjectTmpDir
    _ <- press st "Show QR"
    _ <- screenAt st 60 100
    current <- currentOptions
    setOptions current
        { optIdentityStore = Just (tmp </> "contacts-screens" </> "sv-lock.store"), optPassphraseFile = Nothing }
    handleDialog st KeyCtrlL
    covered <- screenCovered st
    dlg <- readIORef (asDialogMode st)
    screen <- screenAt st 60 100
    assertEq "Ctrl+L closes the code and clears the screen" (True, Nothing, True, False)
        (covered, dlg, "\ESC[2J" `isInfixOf` screen, '\x2580' `elem` screen)
