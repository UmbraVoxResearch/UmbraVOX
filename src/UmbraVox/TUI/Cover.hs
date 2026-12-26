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
    , drawCover
    , unlockTitle
    , waitLeft
    ) where

import Control.Monad (forM_, when)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Maybe (isJust, isNothing)
import GHC.Clock (getMonotonicTime)

import UmbraVox.App.Backoff
import UmbraVox.App.ChangePassphrase (checkCurrent)
import UmbraVox.App.Cover
import UmbraVox.App.Startup (identityStorePathFromOptions)
import UmbraVox.Crypto.SecureBytes (SecureBytes, secureBytesLength, zeroAndFree)
import UmbraVox.TUI.Contacts.View (plainModal, showModal)
import UmbraVox.TUI.IdentityWarning (openPendingWarning)
import UmbraVox.TUI.SecretEntry
import UmbraVox.TUI.Terminal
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
    setCover st (Just (newCover way))
    closeDialogs st
    closeViews st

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
                DlgModal m -> mdClose m >> go (n - 1)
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
coverKey hooks st key = coverNow st >>= mapM_ (\c -> do
    now <- getMonotonicTime
    waiting <- (> 0) <$> waitLeft st
    let (next, act) = step now waiting (coverKeyOf key) c
    setCover st (Just next)
    case act of
        Idle -> pure ()
        Quit -> hkQuit hooks
        Submit -> submit hooks st (cvPhase next)
        Edit -> secretKeyIn (coverSlot st) key
        CloseField -> clearSecretIn (coverSlot st))

-- | Enter in the field.  An empty entry is no miss.
submit :: Hooks -> AppState -> Phase -> IO ()
submit hooks st phase = do
    pw <- takeSecretIn (coverSlot st)
    if secureBytesLength pw == 0
        then note st "Enter your passphrase."
        else case phase of
            Covered -> tryUncover st pw
            Locked -> tryUnlockHere hooks st pw
    zeroAndFree pw

note :: AppState -> String -> IO ()
note st text = modifyIORef' (asCover st) (\u -> u { cuCover = fmap (\c -> c { cvNote = text }) (cuCover u) })

-- | Compared with the passphrase the open store holds: nothing is read from
-- the disk and nothing restarts.
tryUncover :: AppState -> SecureBytes -> IO ()
tryUncover st pw = do
    now <- getMonotonicTime
    r <- checkCurrent (asConfig st) now pw
    either (const (note st "Wrong passphrase.")) (const (uncover st)) r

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
    when (eraseDue now c) $ do
        setCover st (Just c { cvEraseAt = Nothing })
        case cvWayOn c of
            EraseAndQuit -> hkQuit hooks
            Passphrase -> fullLock hooks st)

-- | A lock that did not happen leaves nothing to show: quit.
fullLock :: Hooks -> AppState -> IO ()
fullLock hooks st = do
    hkLock hooks
    locked <- readIORef (cfgLocked (asConfig st))
    if locked
        then do
            after <- getMonotonicTime
            coverNow st >>= setCover st . fmap (quietFrom after)
        else hkQuit hooks

-- Drawing -------------------------------------------------------------------

-- | The plain cover: nothing, the hint after a key, or the field.  No name,
-- status or count is on it.
drawCover :: AppState -> Cover -> IO ()
drawCover st c = do
    (rows, cols) <- readIORef (asTermSize st)
    now <- getMonotonicTime
    body <- if cvPrompt c then fieldLines st c else pure []
    let hint = [ hintText (cvWayOn c) | not (cvPrompt c), hintShown now c ]
        top = max 1 ((rows - length body) `div` 2)
        painted = placed cols (zip [top .. rows] body ++ zip [rows] hint)
        size = "cover|" ++ show (rows, cols) ++ "|"
        token = size ++ show painted
    lastToken <- readIORef (asLastRenderToken st)
    when (lastToken /= Just token) $ do
        writeIORef (asLastRenderToken st) (Just token)
        writeIORef (asDrawn st) Nothing
        frame $ do
            resetSGR
            -- On covering and after a resize the scrollback goes too.
            when (not (maybe False (size `isPrefixOf`) lastToken)) (csi "3J")
            csi "2J" >> csi "H"
            forM_ painted $ \(r, col, t) -> goto r col >> putStr t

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
    (_, field) <- secretViewIn (coverSlot st)
    wait <- waitLeft st
    pure [ "Passphrase:", field, ""
         , unwords ([ cvNote c | not (null (cvNote c)) ]
             ++ [ "Wait " ++ show wait ++ " s." | wait > 0 ])
         , "Enter: unlock   Ctrl+R: show   Esc: back" ]
