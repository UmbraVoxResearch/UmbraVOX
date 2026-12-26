-- SPDX-License-Identifier: Apache-2.0
-- | The one passphrase field of the app's dialogs and the lock screen
-- (D25-43): the text is in 'SecureBytes' ('UmbraVox.App.SecretField'), shows
-- as dots until Show (Ctrl+R), cannot be copied, and is wiped and hidden
-- when the field is left.
module UmbraVox.TUI.SecretEntry
    ( secretKey
    , toggleShow
    , takeSecret
    , clearSecret
    , secretView
    ) where

import Data.IORef (modifyIORef', readIORef)

import UmbraVox.App.SecretField
import UmbraVox.Crypto.SecureBytes (SecureBytes)
import UmbraVox.TUI.Types

entry :: AppState -> IO SecretEntry
entry st = euSecret <$> readIORef (asEdit st)

put :: AppState -> SecretEntry -> IO ()
put st e = modifyIORef' (asEdit st) (\u -> u { euSecret = e })

change :: AppState -> (Secret -> IO Secret) -> IO ()
change st f = do
    e <- entry st
    new <- f =<< maybe emptySecret pure (seField e)
    put st e { seField = Just new }

-- | Typing, pasting and moving in the field; other keys do nothing.
secretKey :: AppState -> InputEvent -> IO ()
secretKey st key = case key of
    KeyChar c -> change st (insertSecret [c])
    KeyPaste t -> change st (insertSecret t)
    KeyBackspace -> change st eraseSecretBack
    KeyDelete -> change st eraseSecretForward
    KeyLeft -> move (-1)
    KeyRight -> move 1
    KeyHome -> move (negate maxBound `div` 2)
    KeyEnd -> move (maxBound `div` 2)
    KeyCtrlU -> clearSecret st
    KeyCtrlR -> toggleShow st
    _ -> pure ()
  where
    move d = change st (pure . moveSecret d)

toggleShow :: AppState -> IO ()
toggleShow st = entry st >>= \e -> put st e { seShown = not (seShown e) }

-- | The bytes typed, for the caller to free; the field is left empty.
takeSecret :: AppState -> IO SecureBytes
takeSecret st = do
    e <- entry st
    field <- maybe emptySecret pure (seField e)
    bytes <- secretBytes field
    put st e { seField = Just field }
    clearSecret st
    pure bytes

clearSecret :: AppState -> IO ()
clearSecret st = do
    entry st >>= mapM_ wipeSecret . seField
    put st noSecret

-- | Whether the text is shown, and the field's line as it is drawn.
secretView :: AppState -> IO (Bool, String)
secretView st = do
    e <- entry st
    (chars, cursor) <- case seField e of
        Nothing -> pure ("", 0)
        Just f -> do
            chars <- if seShown e then secretText f else pure (replicate (secretLength f) '\x25CF')
            pure (chars, secretCursor f)
    pure (seShown e, fieldWindow 32 chars cursor)
