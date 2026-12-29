-- SPDX-License-Identifier: Apache-2.0
-- | Change passphrase (D25-27, D25-42): the current one, then the new one as
-- at the first start ('UmbraVox.App.StartFlow': made for the user or typed,
-- the question for a weak one, confirmed).
module UmbraVox.TUI.PassphraseChange
    ( openChangePassphrase
    , changeEvent
    ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)

import UmbraVox.App.ChangePassphrase
import UmbraVox.App.SecretField (secretBytes)
import UmbraVox.App.StartFlow
import UmbraVox.Crypto.SecureBytes (zeroAndFree)
import UmbraVox.TUI.Contacts.View (plainModal, setStatus, showModal)
import UmbraVox.TUI.SecretEntry (clearSecret)
import UmbraVox.TUI.Types

openChangePassphrase :: AppState -> IO ()
openChangePassphrase st = do
    saved <- readIORef (cfgIdentityStore (asConfig st))
    hidden <- behindCover st
    case saved of
        Just _ | not hidden -> askCurrent st
        _ -> setStatus st "Only a saved identity has a passphrase to change"

askCurrent :: AppState -> IO ()
askCurrent st = do
    clearSecret st
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just . DlgPassphrase "Current passphrase" $ \entry -> do
        now <- getMonotonicTime
        r <- checkCurrent (asConfig st) now entry
        case r of
            Right () -> askNew st
            Left why -> say st "Change passphrase" [ errorText why, "Nothing was changed." ]
                [ ("Try again", askCurrent st) ]
        -- What was opened stays.
        pure True

say :: AppState -> String -> [String] -> [(String, IO ())] -> IO ()
say st title body actions = showModal st (plainModal "passphrase-change" title body actions)

askNew :: AppState -> IO ()
askNew st = do
    flow <- changeStart
    ref <- newIORef flow
    writeIORef (asDialogMode st) (Just (DlgFlow (flStep flow) ref))

-- | One event of the new-passphrase dialog.  'Quit' is for the caller to
-- close it; 'Done' has changed the store and says so.
changeEvent :: AppState -> IORef Flow -> Event -> IO Outcome
changeEvent st ref event = do
    now <- getMonotonicTime
    (flow, outcome) <- readIORef ref >>= update now event
    writeIORef ref flow
    case outcome of
        Going -> writeIORef (asDialogMode st) (Just (DlgFlow (flStep flow) ref))
        Done -> apply st flow
        Quit -> pure ()
    pure outcome

apply :: AppState -> Flow -> IO ()
apply st flow = do
    new <- secretBytes (chosenPassphrase flow)
    r <- changePassphrase (asConfig st) new
    zeroAndFree new
    wipeFlow flow
    note <- passphraseFileNote
    case r of
        Right () -> say st "Passphrase changed"
            ([ "The store now opens with the new passphrase."
             , "Copies or backups of the store made earlier still open with"
             , "the old one." ] ++ maybe [] pure note) []
        Left why@(ChangeUncertain _) -> say st "Change passphrase"
            [ errorText why, "Either passphrase may be the right one: keep both until"
            , "you have opened UmbraVOX once more." ] []
        Left why -> say st "Change passphrase"
            [ errorText why, "The old passphrase is still the one that opens the store." ] []

errorText :: ChangeError -> String
errorText e = case e of
    WrongCurrent -> "Wrong passphrase."
    MustWait n -> "Too many wrong entries: wait " ++ show n ++ " seconds, then try again."
    EmptyNew -> "The new passphrase must not be empty."
    NoSavedIdentity -> "There is no saved identity."
    ChangeLocked -> "The client is locked."
    ChangeFailed why -> "The store could not be written: " ++ why
    ChangeUncertain why -> "The store could not be written: " ++ why
