-- SPDX-License-Identifier: Apache-2.0
-- | The covered screen (D25-07, D25-17, D25-18): its keys and its drawing.
-- What a key means is decided by 'UmbraVox.App.Cover'; the passphrase field
-- is the cover's own and is never a dialog.  Its state is checked first by
-- the render and by the input.
module UmbraVox.TUI.Cover
    ( Hooks(..)
    , coverNow
    , coverScreen
    , showLocked
    , uncover
    , coverKey
    , coverTick
    , coverExpire
    , emptyClipboard
    , drawCover
    , unlockTitle
    , waitLeft
    , lockedButtons
    ) where

import Control.Monad (forM_, when)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import Data.List (isPrefixOf, tails)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.ByteString as BS
import GHC.Clock (getMonotonicTime)
import System.IO (hFlush, stdout)

import UmbraVox.App.Backoff
import UmbraVox.App.ChangePassphrase (checkCurrent)
import UmbraVox.App.Cover
import UmbraVox.App.Erase (eraseAll)
import UmbraVox.App.LockPrefs
import UmbraVox.App.Screensaver
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.App.Startup (identityStorePathFromOptions)
import UmbraVox.Identity.Store
    (StoreError(..), identityStoreIdentity, unlockIdentityStore)
import UmbraVox.App.Shutdown (wipeIdentity, wipeStore)
import UmbraVox.Crypto.SecureBytes (SecureBytes, secureBytesLength, zeroAndFree)
import UmbraVox.TUI.Contacts.View (plainModal, showModal)
import UmbraVox.TUI.IdentityWarning (openPendingWarning, takenDown)
import UmbraVox.TUI.SecretEntry
import UmbraVox.TUI.Terminal
import UmbraVox.TUI.Layout (sizeValid)
import UmbraVox.TUI.Text (displayWidth, trimToWidth)
import UmbraVox.TUI.Types

-- | What the cover asks of the client.
data Hooks = Hooks
    { hkLock :: IO ()                     -- ^ the full lock
    , hkUnlock :: SecureBytes -> IO Bool  -- ^ unlock it; 'True': still locked
    , hkQuit :: IO ()
    }

-- | The title of the passphrase field on the locked screen.
unlockTitle :: String
unlockTitle = "Unlock: enter the passphrase"

-- | What was copied out of the app goes from the clipboard, where the
-- terminal lets a program do that (D25-62).  Nothing is sent when nothing
-- was copied.
emptyClipboard :: AppState -> IO ()
emptyClipboard st = do
    used <- cuCopied <$> readIORef (asCover st)
    when used $ do
        putStr (clipboardSequence "")
        hFlush stdout
        modifyIORef' (asCover st) (\u -> u { cuCopied = False })

-- | The cover or the locked screen, if one of them shows.  The full lock
-- ('cfgLocked') decides between them, also when something else locked.
coverNow :: AppState -> IO (Maybe Cover)
coverNow st = do
    locked <- readIORef (cfgLocked (asConfig st))
    stored <- cuCover <$> readIORef (asCover st)
    pure $ case stored of
        Just c | (cvPhase c == Locked) == locked -> Just c
        _ -> if locked then Just lockedCover else Nothing

setCover :: AppState -> Maybe Cover -> IO ()
setCover st c = modifyIORef' (asCover st) (\u -> u { cuCover = c })

-- | Ctrl+L: cover the screen.  Without a saved identity no passphrase could
-- uncover it: that is said first.
coverScreen :: AppState -> IO ()
coverScreen st = do
    there <- coverNow st
    when (isNothing there) $ do
        saved <- savedIdentity st
        if saved then enter st Passphrase else askFirst st

savedIdentity :: AppState -> IO Bool
savedIdentity st = do
    store <- readIORef (cfgIdentityStore (asConfig st))
    path <- identityStorePathFromOptions
    pure (isJust store && isJust path)

askFirst :: AppState -> IO ()
askFirst st = showModal st $ plainModal "cover-no-identity" "Lock screen"
    [ "There is no saved identity, so there is no passphrase"
    , "that could uncover the screen."
    , ""
    , "The only way on will be \"Erase and quit\": press C twice."
    , "The program then ends; chats and keys are gone." ]
    [ ("Cover", enter st EraseAndQuit) ]

-- | Cover first, so that nothing opens while the rest is closed.  Drafts,
-- chats and sessions stay.
enter :: AppState -> WayOn -> IO ()
enter st way = do
    prefs <- loadLockPrefs (asConfig st)
    now <- getMonotonicTime
    wall <- wallNow
    seed <- BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 <$> randomBytes 8
    writeIORef (cfgArrived (asConfig st)) False
    modifyIORef' (asCover st) (\u -> u { cuPrefs = prefs, cuSeed = seed, cuSince = now, cuDrawn = Nothing })
    setCover st (Just (armTimer now wall (lpEraseAfter prefs) (newCover way)))
    closeDialogs st
    closeViews st

wallNow :: IO Double
wallNow = realToFrac <$> getPOSIXTime

-- | Close what is open, the dialog under a menu dialog too; what was typed
-- into a passphrase field or flow is wiped.
closeDialogs :: AppState -> IO ()
closeDialogs st = go (3 :: Int) >> writeIORef (asDialogMode st) Nothing
  where
    go n = readIORef (asDialogMode st) >>= \mode -> case mode of
        Just d | n > 0 -> do
            wipeDialogSecrets st mode
            writeIORef (asDialogMode st) Nothing
            case d of
                DlgModal m -> takenDown m >> go (n - 1)
                _ -> pure ()
        _ -> pure ()

closeViews :: AppState -> IO ()
closeViews st = do
    clearSecret st
    clearSecretIn (coverSlot st)
    mapM_ (\ref -> writeIORef (ref st) "") [asDialogBuf, asStatusMsg, asLinkText, asLinkUrl, asEmojiSearch]
    mapM_ (\ref -> writeIORef (ref st) 0) [asDialogScroll, asDialogTab, asMenuIndex]
    writeIORef (asMenuOpen st) Nothing
    writeIORef (asSelectionStart st) Nothing
    writeIORef (asDrag st) Nothing
    writeIORef (asDrawn st) Nothing
    modifyIORef' (asEdit st) $ \u -> u { euField = euField emptyEdit, euPick = Nothing }

-- | The full lock happened: the locked screen, its field empty.
showLocked :: AppState -> IO ()
showLocked st = do
    clearSecretIn (coverSlot st)
    setCover st (Just lockedCover)

-- | Back to the chats.  A waiting identity warning opens now.
uncover :: AppState -> IO ()
uncover st = do
    clearSecretIn (coverSlot st)
    setCover st Nothing
    writeIORef (asDrawn st) Nothing
    openPendingWarning st

-- | Whole seconds of the wait after wrong passphrases.
waitLeft :: AppState -> IO Int
waitLeft st = remaining <$> getMonotonicTime <*> readIORef (cfgPassphraseMisses (asConfig st))

coverKeyOf :: InputEvent -> Key
coverKeyOf key = case key of
    KeyEnter -> KEnter
    KeyEscape -> KEsc
    KeyChar c -> KChar c
    KeyCtrlQ -> KQuit
    KeyMouseLeft _ _ -> KClick
    KeyMouseRight _ _ -> KClick
    KeyPaste _ -> KPaste
    _ | isNoise key -> KNoise
      | otherwise -> KOther

-- | Input that is no key press.
isNoise :: InputEvent -> Bool
isNoise key = case key of
    KeyIgnored -> True
    KeyUnknown -> True
    KeyPasteLost -> True
    KeyPasteEnd -> True
    KeyMouseDrag _ _ -> True
    KeyMouseRelease _ _ -> True
    KeyMouseScrollUp _ _ -> True
    KeyMouseScrollDown _ _ -> True
    _ -> False

-- | A key, click or paste on the cover or the locked screen.
coverKey :: Hooks -> AppState -> InputEvent -> IO ()
coverKey hooks st raw = coverNow st >>= mapM_ (\c -> do
    key <- hiddenKey st c =<< buttonKey st c raw
    now <- getMonotonicTime
    waiting <- (> 0) <$> waitLeft st
    let (next, act) = step now waiting (coverKeyOf key) c
    setCover st (Just next)
    case act of
        Idle -> pure ()
        Quit -> hkQuit hooks
        Submit -> submit hooks st next
        Edit -> secretKeyIn (coverSlot st) key
        CloseField -> clearSecretIn (coverSlot st))

-- | The buttons of the locked screen and the keys they stand for.
lockedButtons :: [(String, InputEvent)]
lockedButtons =
    [ ("unlock", KeyEnter), ("quit", KeyCtrlQ), ("cancel", KeyEscape), ("show", KeyCtrlR)
    , ("hide", KeyCtrlR), ("delete", KeyChar 'd'), ("yes, delete", KeyChar 'y'), ("no", KeyEscape)
    , ("delete all", KeyEnter), ("back", KeyEscape) ]

-- | Where the warning cannot be seen (a window below 80x24), nothing
-- towards deleting is taken.
hiddenKey :: AppState -> Cover -> InputEvent -> IO InputEvent
hiddenKey st c key = do
    (rows, cols) <- readIORef (asTermSize st)
    pure (if cvPhase c == Locked && not (sizeValid rows cols) && deletes then KeyIgnored else key)
  where
    deletes
        | cvPrompt c = cvAsk c == Confirming && key == KeyEnter
        | otherwise = key `elem` map KeyChar ['d', 'D', 'y', 'Y']

-- | A click on a button of the open field acts as its key does.
buttonKey :: AppState -> Cover -> InputEvent -> IO InputEvent
buttonKey st c raw = case raw of
    KeyMouseLeft row col | cvPhase c == Covered && cvPrompt c -> do
        (rows, cols) <- readIORef (asTermSize st)
        body <- fieldLines st c
        pure (maybe raw id (buttonAt (placed cols (centred rows body)) row col))
    _ -> pure raw

buttonAt :: [(Int, Int, String)] -> Int -> Int -> Maybe InputEvent
buttonAt painted row col = listToMaybe
    [ key | (r, start, text) <- painted, r == row
    , (label, key) <- [ ("[ Show ]", KeyCtrlR), ("[ Hide ]", KeyCtrlR)
                      , ("[ Unlock ]", KeyEnter), ("[ Back ]", KeyEscape) ]
    , Just at <- [offset label text]
    , col >= start + at, col < start + at + length label ]
  where
    offset label text = listToMaybe [ i | (i, rest) <- zip [0 ..] (tails text), label `isPrefixOf` rest ]

-- | Enter in the field.  An empty entry is no miss.
submit :: Hooks -> AppState -> Cover -> IO ()
submit hooks st c = do
    pw <- takeSecretIn (coverSlot st)
    if secureBytesLength pw == 0
        then note st "Enter your passphrase."
        else case cvPhase c of
            Covered -> tryUncover hooks st pw
            Locked | cvAsk c == Confirming -> tryDelete hooks st pw
            Locked -> tryUnlockHere hooks st pw
    zeroAndFree pw

-- | The passphrase before deleting is checked by opening the store file (the
-- keys are gone from memory); what was opened is wiped again.  A miss counts
-- towards the shared wait and deletes nothing.
tryDelete :: Hooks -> AppState -> SecureBytes -> IO ()
tryDelete hooks st pw = identityStorePathFromOptions >>= mapM_ (\path -> do
    now <- getMonotonicTime
    let misses change = atomicModifyIORef' (cfgPassphraseMisses (asConfig st)) (\m -> (change m, ()))
    unlockIdentityStore path pw >>= \r -> case r of
        Left StoreWrongPassphrase -> do
            misses (missed now)
            note st "Wrong passphrase. Nothing was deleted."
        Left _ -> note st "The identity file cannot be read. Nothing was deleted."
        Right probe -> do
            wipeStore probe
            wipeIdentity (identityStoreIdentity probe)
            misses (const noMisses)
            eraseEverything hooks st)

-- | Delete, keep what is to be said for after the screen is left, and quit.
eraseEverything :: Hooks -> AppState -> IO ()
eraseEverything hooks st = do
    clearSecretIn (coverSlot st)
    eraseAll (asConfig st) >>= \r -> case r of
        Left why -> do
            coverNow st >>= setCover st . fmap (\c -> c { cvPrompt = False, cvAsk = NotAsked, cvDeleteAt = Nothing })
            writeIORef (asStatusMsg st) ("Nothing was deleted: " ++ why)
        Right done -> do
            emptyClipboard st
            modifyIORef' (asCover st) (\u -> u { cuErased = Just done })
            hkQuit hooks

note :: AppState -> String -> IO ()
note st text = modifyIORef' (asCover st) (\u -> u { cuCover = fmap (\c -> c { cvNote = text }) (cuCover u) })

-- | Compared with the passphrase the open store holds: nothing is read from
-- the disk and nothing restarts.
-- The time is looked at again first: a passphrase that comes too late
-- finds the full lock.
tryUncover :: Hooks -> AppState -> SecureBytes -> IO ()
tryUncover hooks st pw = do
    now <- getMonotonicTime
    r <- checkCurrent (asConfig st) now pw
    either (const (note st "Wrong passphrase.")) (const (expireOr (uncover st))) r
  where
    expireOr act = coverExpire hooks st >>= \expired -> if expired then pure () else act

tryUnlockHere :: Hooks -> AppState -> SecureBytes -> IO ()
tryUnlockHere hooks st pw = do
    still <- hkUnlock hooks pw
    now <- getMonotonicTime
    atomicModifyIORef' (cfgPassphraseMisses (asConfig st))
        (\m -> (if still then missed now m else noMisses, ()))

-- | The full lock when it is due.  The caller has seen that no input waits.
coverTick :: Hooks -> AppState -> IO ()
coverTick hooks st = coverNow st >>= mapM_ (\c -> do
    now <- getMonotonicTime
    when (deleteDue now c) $ do
        setCover st (Just c { cvDeleteAt = Nothing })
        eraseEverything hooks st
    when (eraseDue now c) $ do
        setCover st (Just c { cvEraseAt = Nothing })
        case cvWayOn c of
            EraseAndQuit -> emptyClipboard st >> hkQuit hooks
            Passphrase -> fullLock hooks st)

-- | The full lock when the cover's time is up, whatever input waits.
coverExpire :: Hooks -> AppState -> IO Bool
coverExpire hooks st = coverNow st >>= maybe (pure False) (\c -> do
    now <- getMonotonicTime
    wall <- wallNow
    let due = timedOut now wall c
    when due $ do
        setCover st (Just c { cvTimer = Nothing, cvEraseAt = Nothing })
        fullLock hooks st
    pure due)

-- | A lock that did not happen leaves nothing to show: quit.
fullLock :: Hooks -> AppState -> IO ()
fullLock hooks st = do
    hkLock hooks
    locked <- readIORef (cfgLocked (asConfig st))
    if locked
        then do
            after <- getMonotonicTime
            free <- lpDeleteFree . cuPrefs <$> readIORef (asCover st)
            coverNow st >>= setCover st . fmap (\c -> quietFrom after c { cvFree = free })
        else emptyClipboard st >> hkQuit hooks

-- Drawing -------------------------------------------------------------------

-- | The cover: the moving name or sign, or nothing, a line that there are new
-- messages if that look is chosen, the hint after a key, or the field.  No
-- name, count or status is on it.
drawCover :: AppState -> Cover -> IO ()
drawCover st c = do
    size@(rows, cols) <- readIORef (asTermSize st)
    now <- getMonotonicTime
    ui <- readIORef (asCover st)
    body <- if cvPrompt c then fieldLines st c else newsLines st (lpLook (cuPrefs ui))
    let hint = [ hintText (cvWayOn c) | not (cvPrompt c), hintShown now c ]
        painted = placed cols (centred rows body ++ zip [rows] hint)
        prefix = "cover|" ++ show size ++ "|"
        token = prefix ++ show painted
        moving = wordText (lpLook (cuPrefs ui)) cols
        word = saverPlace ui c (saverStep (now - cuSince ui)) size
    lastToken <- readIORef (asLastRenderToken st)
    if lastToken == Just token
        then moveWord st moving (cuDrawn ui) word
        else do
            writeIORef (asLastRenderToken st) (Just token)
            writeIORef (asDrawn st) Nothing
            frame $ do
                resetSGR
                -- On covering and after a resize the scrollback goes too.
                when (not (maybe False (prefix `isPrefixOf`) lastToken)) (csi "3J")
                csi "2J" >> csi "H"
                forM_ painted $ \(r, col, t) -> goto r col >> putStr t
                forM_ word $ \(r, col) -> goto r col >> putStr moving
            setDrawn st word

-- | Where the moving text stands: not with a still look or the open field.
saverPlace :: CoverUi -> Cover -> Int -> (Int, Int) -> Maybe (Int, Int)
saverPlace ui c n size
    | cvPrompt c = Nothing
    | otherwise = fmap (\text -> saverAt (cuSeed ui) n (length text) size) (movingText (lpLook (cuPrefs ui)))

-- | The moving text of the look, cut to the width.
wordText :: CoverLook -> Int -> String
wordText look cols = maybe "" (trimToWidth (max 0 (cols - 1))) (movingText look)

setDrawn :: AppState -> Maybe (Int, Int) -> IO ()
setDrawn st word = modifyIORef' (asCover st) (\u -> u { cuDrawn = word })

-- | A step of the screensaver writes the old place blank and the new one,
-- nothing else.
moveWord :: AppState -> String -> Maybe (Int, Int) -> Maybe (Int, Int) -> IO ()
moveWord st text old new = when (old /= new) $ do
    frame $ do
        forM_ old $ \(r, col) -> goto r col >> putStr (map (const ' ') text)
        forM_ new $ \(r, col) -> goto r col >> putStr text
    setDrawn st new

newsLines :: AppState -> CoverLook -> IO [String]
newsLines st look = do
    arrived <- readIORef (cfgArrived (asConfig st))
    pure [ "There are new messages." | look == PlainWithNews, arrived ]

-- | The lines of the middle of the screen with their rows.
centred :: Int -> [String] -> [(Int, String)]
centred rows body = zip [max 1 ((rows - length body) `div` 2) .. rows] body

-- | Centred and cut to the width (one short of it: the last cell would
-- scroll).
placed :: Int -> [(Int, String)] -> [(Int, Int, String)]
placed cols lns =
    [ (r, max 1 ((cols - displayWidth t) `div` 2 + 1), t)
    | (r, line) <- lns, let t = trimToWidth (max 0 (cols - 1)) line, not (null t) ]

hintText :: WayOn -> String
hintText Passphrase = "Enter: unlock   C C: erase"
hintText EraseAndQuit = "C C: erase and quit"

fieldLines :: AppState -> Cover -> IO [String]
fieldLines st c = do
    (shown, field) <- secretViewIn (coverSlot st)
    wait <- waitLeft st
    pure [ "Passphrase:", field, ""
         , unwords ([ cvNote c | not (null (cvNote c)) ]
             ++ [ "Wait " ++ show wait ++ " s." | wait > 0 ])
         , "[ " ++ (if shown then "Hide" else "Show") ++ " ]  [ Unlock ]  [ Back ]"
         , "Enter: unlock   Ctrl+R: show   Esc: back" ]
