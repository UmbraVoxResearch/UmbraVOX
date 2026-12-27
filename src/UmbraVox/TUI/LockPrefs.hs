-- SPDX-License-Identifier: Apache-2.0
-- | Preferences, "Lock screen" (D25-10, D25-19): what the cover shows and
-- after which time it erases.  Only with a saved identity.
module UmbraVox.TUI.LockPrefs
    ( openLockPrefs
    , toggleDeleteFree
    ) where

import Data.IORef (readIORef, writeIORef)
import Data.Maybe (isJust)
import GHC.Clock (getMonotonicTime)

import UmbraVox.App.ChangePassphrase (ChangeError(..), checkCurrent)
import UmbraVox.App.LockPrefs
import UmbraVox.App.Switches (SaveProblem, withSaveNote)
import UmbraVox.TUI.Contacts.View (plainModal, setStatus, showModal)
import UmbraVox.TUI.SecretEntry (clearSecret)
import UmbraVox.TUI.Types

-- | The row for deleting without the passphrase is not shown while nothing
-- deletes: switching it on would promise what the program does not do.
deleteRowShown :: Bool
deleteRowShown = False

openLockPrefs :: AppState -> IO ()
openLockPrefs st = showPrefs st Nothing

-- | The dialog with the row @chosen@ marked.
showPrefs :: AppState -> Maybe Int -> IO ()
showPrefs st chosen = do
    saved <- isJust <$> readIORef (cfgIdentityStore (asConfig st))
    hidden <- behindCover st
    if not saved || hidden
        then setStatus st "The lock screen settings need a saved identity"
        else do
            prefs <- loadLockPrefs (asConfig st)
            let rows = [ cycleLook st, chooseTime st ] ++ [ toggleDeleteFree st | deleteRowShown ]
            showModal st (plainModal "lock-prefs" "Lock screen" (prefLines prefs) [])
                { mdRows = zip [0 ..] rows, mdSelected = chosen }

-- | The rows come first, in the order of their actions.
prefLines :: LockPrefs -> [String]
prefLines p =
    [ "Look: " ++ lookLabel (lpLook p)
    , "Erase by itself after: " ++ maybe "Off" minutes (lpEraseAfter p) ]
    ++ [ "Delete without the passphrase: " ++ (if lpDeleteFree p then "On" else "Off") | deleteRowShown ]
    ++ [ ""
       , "Covering is not locking: keys and chats stay in memory and"
       , "you stay connected. Erasing after a time is the full lock:"
       , "chats and notes are lost." ]
  where
    minutes 1 = "1 minute"
    minutes n = show n ++ " minutes"

-- | After a save: the dialog again, the failure said.
saved' :: AppState -> Int -> Either SaveProblem () -> IO ()
saved' st row r = do
    showPrefs st (Just row)
    setStatus st (withSaveNote r "Lock screen setting changed")

cycleLook :: AppState -> IO ()
cycleLook st = do
    prefs <- loadLockPrefs (asConfig st)
    saveLook (asConfig st) (nextLook (lpLook prefs)) >>= saved' st 0

chooseTime :: AppState -> IO ()
chooseTime st = showModal st $ plainModal "lock-prefs-time" "Erase after"
    [ "Minutes on the cover before the full lock:" ]
    ( ("Off", set Nothing)
    : [ (show n, set (Just n)) | n <- [5, 10, 15, 30, 60 :: Int] ]
    ++ [ ("Own number", ownNumber st) ] )
  where
    set m = saveEraseAfter (asConfig st) m >>= saved' st 1

ownNumber :: AppState -> IO ()
ownNumber st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) . Just . DlgPrompt "Erase after (minutes)" $ \val ->
        case parseMinutes val of
            Just n -> saveEraseAfter (asConfig st) (Just n) >>= saved' st 1
            Nothing -> do
                showPrefs st (Just 1)
                setStatus st "Enter a whole number of minutes, 1 to 1440. Nothing was changed."

-- | Off needs nothing; on needs the passphrase.
toggleDeleteFree :: AppState -> IO ()
toggleDeleteFree st = do
    prefs <- loadLockPrefs (asConfig st)
    if lpDeleteFree prefs
        then saveDeleteFree (asConfig st) False >>= saved' st 2
        else askPassphrase st

askPassphrase :: AppState -> IO ()
askPassphrase st = do
    clearSecret st
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just . DlgPassphrase "Delete without passphrase: enter it" $ \entry -> do
        now <- getMonotonicTime
        r <- checkCurrent (asConfig st) now entry
        case r of
            Right () -> saveDeleteFree (asConfig st) True >>= saved' st 2
            Left (MustWait n) -> setStatus st ("Too many wrong entries: wait " ++ show n ++ " s")
            Left _ -> setStatus st "Wrong passphrase: nothing was changed"
        pure True
