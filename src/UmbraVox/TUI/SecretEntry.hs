-- SPDX-License-Identifier: Apache-2.0
-- | The one passphrase field of the app's dialogs and the lock screen
-- (D25-43): the text is in 'SecureBytes' ('UmbraVox.App.SecretField'), shows
-- as dots until Show (Ctrl+R), cannot be copied, and is wiped and hidden
-- when the field is left.
module UmbraVox.TUI.SecretEntry
    ( Slot
    , coverSlot
    , secretKey
    , secretKeyIn
    , toggleShow
    , takeSecret
    , takeSecretIn
    , clearSecret
    , clearSecretIn
    , secretView
    , secretViewIn
    , wipeDialogSecrets
    ) where

import Data.IORef (modifyIORef', readIORef)

import UmbraVox.App.SecretField
import UmbraVox.App.StartFlow (wipeFlow)
import UmbraVox.Crypto.SecureBytes (SecureBytes)
import UmbraVox.TUI.Types

-- | Where a field is kept: the dialogs' or the lock screen's own.
data Slot = Slot (IO SecretEntry) (SecretEntry -> IO ())

dialogSlot, coverSlot :: AppState -> Slot
dialogSlot st = Slot (euSecret <$> readIORef (asEdit st))
    (\e -> modifyIORef' (asEdit st) (\u -> u { euSecret = e }))
coverSlot st = Slot (cuSecret <$> readIORef (asCover st))
    (\e -> modifyIORef' (asCover st) (\u -> u { cuSecret = e }))

change :: Slot -> (Secret -> IO Secret) -> IO ()
change (Slot entry put) f = do
    e <- entry
    new <- f =<< maybe emptySecret pure (seField e)
    put e { seField = Just new }

-- | Typing, pasting and moving in the field; other keys do nothing.
secretKey :: AppState -> InputEvent -> IO ()
secretKey = secretKeyIn . dialogSlot

secretKeyIn :: Slot -> InputEvent -> IO ()
secretKeyIn slot key = case key of
    KeyChar c -> change slot (insertSecret [c])
    KeyPaste t -> change slot (insertSecret t)
    KeyBackspace -> change slot eraseSecretBack
    KeyDelete -> change slot eraseSecretForward
    KeyLeft -> move (-1)
    KeyRight -> move 1
    KeyHome -> move (negate maxBound `div` 2)
    KeyEnd -> move (maxBound `div` 2)
    KeyCtrlU -> clearSecretIn slot
    KeyCtrlR -> toggleShowIn slot
    _ -> pure ()
  where
    move d = change slot (pure . moveSecret d)

toggleShow :: AppState -> IO ()
toggleShow = toggleShowIn . dialogSlot

toggleShowIn :: Slot -> IO ()
toggleShowIn (Slot entry put) = entry >>= \e -> put e { seShown = not (seShown e) }

-- | The bytes typed, for the caller to free; the field is left empty.
takeSecret :: AppState -> IO SecureBytes
takeSecret = takeSecretIn . dialogSlot

takeSecretIn :: Slot -> IO SecureBytes
takeSecretIn slot@(Slot entry put) = do
    e <- entry
    field <- maybe emptySecret pure (seField e)
    bytes <- secretBytes field
    put e { seField = Just field }
    clearSecretIn slot
    pure bytes

clearSecret :: AppState -> IO ()
clearSecret = clearSecretIn . dialogSlot

clearSecretIn :: Slot -> IO ()
clearSecretIn (Slot entry put) = do
    entry >>= mapM_ wipeSecret . seField
    put noSecret

-- | A passphrase dialog that is left, replaced or locked away keeps nothing.
wipeDialogSecrets :: AppState -> Maybe DialogMode -> IO ()
wipeDialogSecrets st dlg = case dlg of
    Just (DlgPassphrase _ _) -> clearSecret st
    Just (DlgFlow _ ref) -> readIORef ref >>= wipeFlow
    _ -> pure ()

-- | Whether the text is shown, and the field's line as it is drawn.
secretView :: AppState -> IO (Bool, String)
secretView = secretViewIn . dialogSlot

secretViewIn :: Slot -> IO (Bool, String)
secretViewIn (Slot entry _) = do
    e <- entry
    (chars, cursor) <- case seField e of
        Nothing -> pure ("", 0)
        Just f -> do
            chars <- if seShown e then secretText f else pure (replicate (secretLength f) '\x25CF')
            pure (chars, secretCursor f)
    pure (seShown e, fieldWindow 32 chars cursor)
