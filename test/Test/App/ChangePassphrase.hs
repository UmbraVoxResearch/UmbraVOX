-- SPDX-License-Identifier: Apache-2.0
-- | Change passphrase (D25-25, D25-27): the store, the logic and the dialogs.
module Test.App.ChangePassphrase (runTests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (readIORef, writeIORef)
import Control.Monad (when)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))

import Test.TUI.Contacts (bodyOf, mkIdentity, row, titleOf)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.App.ChangePassphrase
import UmbraVox.App.DurableFile (Steps(..), realSteps)
import UmbraVox.Crypto.SecureBytes (SecureBytes, fromByteString)
import UmbraVox.Identity.Passphrase (passphraseBytes)
import UmbraVox.Identity.Store
import UmbraVox.App.Startup (readPassphraseFile, reopenIdentityStore)
import System.Posix.Files (setFileMode)
import qualified Test.TUI.Screens as Screens
import UmbraVox.TUI.Dialog
import UmbraVox.TUI.Overlay (overlayOf)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.PassphraseChange (openChangePassphrase)
import UmbraVox.TUI.Types

old, new :: String
old = "correct horse battery staple orbit lantern"
new = "velvet harbor mosaic pillow tundra walnut"

runTests :: IO Bool
runTests = do
    putStrLn "[change-passphrase] store, logic, dialogs"
    tmp <- getProjectTmpDir
    let dir = tmp </> "change-passphrase"
    removePathForcibly dir
    createDirectoryIfMissing True dir
    and <$> sequence
        [ testChange dir, testWrongCurrent dir, testWriteFails dir, testLocked dir
        , testDialog dir, testMade dir, testWeakDialog dir, testShow dir
        , testBothFail dir, testNonLatin dir, testOldForm dir, testRewriteFails dir
        , testPassphraseFile dir ]

secret :: String -> IO SecureBytes
secret = fromByteString . C8.pack

-- | A state whose store holds one contact and one setting.
withStore :: FilePath -> String -> IO (AppState, FilePath)
withStore dir name = do
    st <- mkTestState
    (ik, _) <- mkIdentity
    them <- mkIdentity
    let path = dir </> (name ++ ".store")
    pw <- secret old
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    _ <- identityStoreAddContact store (row them (Just "Ann") ContactAccepted)
    _ <- identityStoreSetSetting store "display_name" (Just (C8.pack "Me"))
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    pure (st, path)

opens :: FilePath -> String -> IO Bool
opens path pass = do
    r <- unlockIdentityStore path =<< secret pass
    pure (either (const False) (const True) r)

kept :: FilePath -> String -> IO (Int, Maybe BS.ByteString)
kept path pass = do
    r <- unlockIdentityStore path =<< secret pass
    case r of
        Left e -> ioError (userError (show e))
        Right s -> (,) <$> (length <$> identityStoreContacts s) <*> identityStoreSetting s "display_name"

testChange :: FilePath -> IO Bool
testChange dir = do
    (st, path) <- withStore dir "change"
    before <- BS.readFile path
    c <- checkCurrent (asConfig st) 0 =<< secret old
    r <- changePassphrase (asConfig st) =<< secret new
    after <- BS.readFile path
    a <- assertEq "changed: new opens, old does not" (Right (), Right (), True, False)
        =<< ((,,,) c r <$> opens path new <*> opens path old)
    b <- assertEq "fresh salt" True (BS.take 32 (BS.drop 9 before) /= BS.take 32 (BS.drop 9 after))
    k <- assertEq "contacts and settings survive" (1, Just (C8.pack "Me")) =<< kept path new
    -- The open handle goes on saving under the new passphrase.
    Just store <- readIORef (cfgIdentityStore (asConfig st))
    _ <- identityStoreSetSetting store "display_name" (Just (C8.pack "Again"))
    d <- assertEq "a later save uses the new one" (1, Just (C8.pack "Again")) =<< kept path new
    pure (a && b && k && d)

testWrongCurrent :: FilePath -> IO Bool
testWrongCurrent dir = do
    (st, path) <- withStore dir "wrong"
    before <- BS.readFile path
    let try' t pass = checkCurrent (asConfig st) t =<< secret pass
    r <- mapM (\_ -> try' 100 "nope") [1 :: Int, 2, 3]
    a <- assertEq "three wrong entries" (replicate 3 (Left WrongCurrent)) r
    b <- assertEq "then a wait, even for the right one" (Left (MustWait 1)) =<< try' 100.5 old
    c <- assertEq "after the wait it is taken" (Right ()) =<< try' 102 old
    d <- assertEq "nothing was written" True . (== before) =<< BS.readFile path
    pure (a && b && c && d)

testWriteFails :: FilePath -> IO Bool
testWriteFails dir = do
    (st, path) <- withStore dir "fails"
    Just store <- readIORef (cfgIdentityStore (asConfig st))
    let broken = realSteps { stepRename = \_ _ -> ioError (userError "disk full") }
    writeIORef (cfgIdentityStore (asConfig st)) (Just (identityStoreWithSteps broken store))
    before <- BS.readFile path
    r <- changePassphrase (asConfig st) =<< secret new
    a <- assertEq "the failure is said" True (either isFailed (const False) r)
    b <- assertEq "the old file stays" True . (== before) =<< BS.readFile path
    -- The old passphrase and salt stay in memory: a later save opens with them.
    _ <- identityStoreSetSetting store "display_name" (Just (C8.pack "Later"))
    c <- assertEq "a later save opens with the old one" (1, Just (C8.pack "Later")) =<< kept path old
    pure (a && b && c)
  where
    isFailed (ChangeFailed _) = True
    isFailed _ = False

testLocked :: FilePath -> IO Bool
testLocked dir = do
    (st, path) <- withStore dir "locked"
    writeIORef (cfgLocked (asConfig st)) True
    before <- BS.readFile path
    a <- assertEq "refused while locked" (Left ChangeLocked)
        =<< changePassphrase (asConfig st) =<< secret new
    b <- assertEq "nothing written" True . (== before) =<< BS.readFile path
    plain <- mkTestState
    c <- assertEq "refused without a saved identity" (Left NoSavedIdentity)
        =<< changePassphrase (asConfig plain) =<< secret new
    pure (a && b && c)

enter :: AppState -> String -> IO ()
enter st text = mapM_ (handleEvent st . KeyChar) text >> handleEvent st KeyEnter

-- | The open dialog as drawn: its title and its lines.
dialog :: AppState -> IO (String, [String])
dialog st = readIORef (asDialogMode st) >>= \mode -> case mode of
    Nothing -> pure ("", [])
    Just d -> maybe ("", []) (\o -> (ovTitle o, ovLines o)) <$> overlayOf st d

titleNow :: AppState -> IO String
titleNow st = fst <$> dialog st

textNow :: AppState -> IO String
textNow st = unwords . words . unwords . snd <$> dialog st

says :: AppState -> String -> IO Bool
says st needle = (needle `isInfixOf`) <$> textNow st

-- | The words as the dialog shows them.
wordsNow :: AppState -> IO [String]
wordsNow st = concatMap words . filter ("    " `isPrefixOf`) . snd <$> dialog st

-- | Open Change passphrase and give the current one.
toNew :: AppState -> IO ()
toNew st = openChangePassphrase st >> enter st old

-- | "Type my own" is the button after the chosen one.
typeOwn :: AppState -> IO ()
typeOwn st = mapM_ (handleEvent st) [KeyTab, KeyEnter]

testDialog :: FilePath -> IO Bool
testDialog dir = do
    (st, path) <- withStore dir "dialog"
    openChangePassphrase st
    a <- assertEq "asks the current one first" "Current passphrase" =<< titleNow st
    enter st old
    b <- assertEq "then offers both" (True, True)
        =<< ((,) <$> says st "Make one for me" <*> says st "Type my own")
    typeOwn st
    enter st new
    c <- assertEq "then again" "New passphrase again" =<< titleNow st
    enter st new
    said <- bodyOf st
    d <- assertEq "changed, and copies are named" (True, True)
        ("opens with the new" `isInfixOf` said, "Copies or backups" `isInfixOf` said)
    e <- assertEq "the new one opens" True =<< opens path new
    pure (a && b && c && d && e)

testMade :: FilePath -> IO Bool
testMade dir = do
    (st, path) <- withStore dir "made"
    before <- BS.readFile path
    toNew st
    handleEvent st KeyEnter
    made <- wordsNow st
    a <- assertEq "Make one for me: eight words" 8 (length made)
    handleEvent st KeyEnter
    handleEvent st KeyEscape
    b <- assertEq "Back shows the same words" made =<< wordsNow st
    handleEvent st KeyEnter
    enter st "not the words"
    c <- assertEq "they must be typed" True =<< says st "Those are not the words"
    d <- assertEq "nothing written yet" True . (== before) =<< BS.readFile path
    enter st (unwords made)
    e <- assertEq "changed to the words" ("Passphrase changed", True)
        =<< ((,) <$> titleOf st <*> opens path (unwords made))
    pure (a && b && c && d && e)

testWeakDialog :: FilePath -> IO Bool
testWeakDialog dir = do
    (st, path) <- withStore dir "weak"
    before <- BS.readFile path
    toNew st
    typeOwn st
    enter st "1234"
    a <- assertEq "a weak one asks, with the reason" (True, True, True)
        =<< ((,,) <$> says st "Use it anyway? y/N" <*> says st "too short" <*> says st "Yes, use it")
    mapM_ (handleEvent st) [KeyPaste "y", KeyPaste "n", KeyChar 'x']
    b <- assertEq "a paste and other keys do nothing" True =<< says st "Use it anyway?"
    handleEvent st (KeyChar 'N')
    c <- assertEq "n is no" (False, "New passphrase")
        =<< ((,) <$> says st "Use it anyway?" <*> titleNow st)
    enter st "1234"
    handleEvent st KeyEnter
    d <- assertEq "Enter is no" False =<< says st "Use it anyway?"
    e <- assertEq "nothing written" True . (== before) =<< BS.readFile path
    enter st "1234"
    handleEvent st (KeyChar 'y')
    f <- assertEq "y is yes" "New passphrase again" =<< titleNow st
    enter st "1234"
    g <- assertEq "and it is used" True =<< opens path "1234"
    pure (a && b && c && d && e && f && g)

lay80 :: AppState -> IO Layout
lay80 st = readIORef (asLayout st)

-- | Click the button @label@ of the open dialog.
click :: AppState -> String -> IO Bool
click st label = do
    lay <- lay80 st
    mode <- readIORef (asDialogMode st)
    ov <- maybe (pure Nothing) (overlayOf st) mode
    case ov of
        Nothing -> pure False
        Just o -> do
            let view = overlayView lay o 0
                (r0, c0, w, h) = dvBox view
                hits = [ (r, c) | r <- [r0 .. r0 + h], c <- [c0 .. c0 + w]
                                , fmap snd (viewButtonAt view r c) == Just label ]
            case hits of
                (r, c) : _ -> handleEvent st (KeyMouseLeft r c) >> pure True
                [] -> pure False

-- | Show, never copy, hidden again (D25-43).
testShow :: FilePath -> IO Bool
testShow dir = do
    (st, _) <- withStore dir "show"
    openChangePassphrase st
    handleEvent st (KeyPaste "zebra")
    a <- assertEq "hidden at first" False =<< says st "zebra"
    handleEvent st KeyCtrlR
    b <- assertEq "Ctrl+R shows it" True =<< says st "zebra"
    lay <- lay80 st
    let (r0, c0, w, h) = overlayBounds lay 6
    mapM_ (handleEvent st)
        [ KeyMouseLeft (r0 + 1) (c0 + 1), KeyMouseDrag (r0 + h) (c0 + w - 2)
        , KeyMouseRelease (r0 + h) (c0 + w - 2), KeyCtrlA, KeyCtrlC, KeyCtrlX ]
    c <- assertEq "never copied" "" . euClip =<< readIORef (asEdit st)
    d <- assertEq "a click hides it" (True, False) =<< ((,) <$> click st "Hide" <*> says st "zebra")
    e <- assertEq "a click shows it" (True, True) =<< ((,) <$> click st "Show" <*> says st "zebra")
    handleEvent st KeyEscape
    openChangePassphrase st
    f <- assertEq "gone when the field is left" False =<< says st "zebra"
    handleEvent st (KeyPaste "okapi")
    g <- assertEq "and hidden again" False =<< says st "okapi"
    handleEvent st KeyEscape
    writeIORef (asTermSize st) (24, 80)
    writeIORef (cfgLocked (asConfig st)) True
    mapM_ (handleEvent st) [KeyEnter, KeyPaste "zebra", KeyCtrlR]
    seen <- unwords . Screens.screenLines (24, 80) <$> Screens.shot st (24, 80)
    i <- assertEq "the lock screen has Show too" (True, True)
        ("zebra" `isInfixOf` seen, "[ Hide ]" `isInfixOf` seen)
    mapM_ (handleEvent st) [KeyEscape, KeyEnter]
    seen' <- unwords . Screens.screenLines (24, 80) <$> Screens.shot st (24, 80)
    j <- assertEq "hidden again there" (False, True)
        ("zebra" `isInfixOf` seen', "[ Show ]" `isInfixOf` seen')
    pure (a && b && c && d && e && f && g && i && j)

-- | The write and the writing back both fail after the file was replaced:
-- neither passphrase may be called the one.
testBothFail :: FilePath -> IO Bool
testBothFail dir = do
    (st, _) <- withStore dir "bothfail"
    Just store <- readIORef (cfgIdentityStore (asConfig st))
    let broken = realSteps { stepSyncDir = \_ -> ioError (userError "no sync") }
    writeIORef (cfgIdentityStore (asConfig st)) (Just (identityStoreWithSteps broken store))
    toNew st
    typeOwn st
    enter st new
    enter st new
    said <- bodyOf st
    assertEq "either passphrase may be the right one, neither is promised" (True, False)
        ("Either passphrase" `isInfixOf` said, "old passphrase is still" `isInfixOf` said)

-- | A passphrase that is not Latin keeps every character (review F4).
testNonLatin :: FilePath -> IO Bool
testNonLatin dir = do
    (st, path) <- withStore dir "nonlatin"
    let cyrillic = "\x0430\x0431\x0432\x0433 \x0434\x0435\x0436\x0437 \x0438\x0439\x043A\x043B \x043C\x043D\x043E\x043F"
        twin = map (toEnum . (`mod` 256) . fromEnum) cyrillic :: String
    toNew st
    typeOwn st
    enter st cyrillic
    -- A weak one is asked about first.
    asked <- titleNow st
    when (asked == "Weak passphrase") $ handleEvent st (KeyChar 'y')
    enter st cyrillic
    let utf8 = BS.unpack (TE.encodeUtf8 (T.pack cyrillic))
    a <- assertEq "the typed characters open it, as UTF-8" True
        =<< opens path (map (toEnum . fromIntegral) utf8)
    b <- assertEq "the one-byte look-alike does not" False =<< opens path twin
    pure (a && b)

typed :: String
typed = "\x0430\x0431\x0432\x0433 \x0434\x0435\x0436\x0437 \x0438\x0439\x043A\x043B"

-- | A store as an earlier version made it from 'typed': one byte a character.
oldStore :: FilePath -> String -> IO FilePath
oldStore dir name = do
    (ik, _) <- mkIdentity
    let path = dir </> (name ++ ".store")
    pw <- secret (map (toEnum . (`mod` 256) . fromEnum) typed)
    _ <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    pure path

asToday :: FilePath -> IO Bool
asToday path = either (const False) (const True) <$> (unlockIdentityStore path =<< passphraseBytes typed)

oneByte :: FilePath -> IO Bool
oneByte path = opens path (map (toEnum . (`mod` 256) . fromEnum) typed)

testOldForm :: FilePath -> IO Bool
testOldForm dir = do
    path <- oldStore dir "oldform"
    st <- mkTestState
    before <- BS.readFile path
    a <- assertEq "a look without opening it for use writes nothing" (True, True)
        =<< ((,) <$> asToday path <*> ((== before) <$> BS.readFile path))
    r <- reopenIdentityStore (asConfig st) path =<< passphraseBytes typed
    b <- assertEq "opened" True (either (const False) (const True) r)
    c <- assertEq "and written again: now as typed, the one-byte form no longer" (True, False)
        =<< ((,) <$> asToday path <*> oneByte path)
    pure (a && b && c)

testRewriteFails :: FilePath -> IO Bool
testRewriteFails dir = do
    path <- oldStore dir "rewritefails"
    before <- BS.readFile path
    pw <- passphraseBytes typed
    let broken = realSteps { stepRename = \_ _ -> ioError (userError "disk full") }
    r <- openIdentityStoreWith broken path pw
    a <- case r of
        Left e -> assertEq ("opens: " ++ show e) True False
        Right store -> assertEq "opens, and the screen lock takes the typed passphrase" True
            =<< identityStoreCheckPassphrase store pw
    b <- assertEq "the file is as it was" True . (== before) =<< BS.readFile path
    c <- assertEq "and opens the next time" True =<< asToday path
    pure (a && b && c)

-- | A passphrase file holds UTF-8; it opens a store typed into an earlier
-- version, by the same rule.
testPassphraseFile :: FilePath -> IO Bool
testPassphraseFile dir = do
    path <- oldStore dir "file"
    let file = dir </> "pass.txt"
    BS.writeFile file (TE.encodeUtf8 (T.pack (typed ++ "\n")))
    setFileMode file 0o600
    st <- mkTestState
    r <- reopenIdentityStore (asConfig st) path =<< readPassphraseFile file
    a <- assertEq "opened" True (either (const False) (const True) r)
    b <- assertEq "written again" False =<< oneByte path
    pure (a && b)
