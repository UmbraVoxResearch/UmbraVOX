-- SPDX-License-Identifier: Apache-2.0
-- | Change the passphrase of the open identity store (D25-27).
module UmbraVox.App.ChangePassphrase
    ( ChangeError(..)
    , checkCurrent
    , changePassphrase
    , passphraseFileNote
    ) where

import Data.IORef (atomicModifyIORef', readIORef)

import UmbraVox.App.Backoff
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.SecureBytes (SecureBytes, secureBytesLength)
import UmbraVox.Identity.Store

data ChangeError
    = NoSavedIdentity
    | ChangeLocked
    | WrongCurrent
    | MustWait Int        -- ^ seconds before another entry is taken
    | EmptyNew
    | ChangeFailed String
    | ChangeUncertain String  -- ^ and the old state could not be written back
    deriving stock (Eq, Show)

-- | The open store, unless there is none or the client is locked.
openStore :: AppConfig -> IO (Either ChangeError IdentityStore)
openStore cfg = do
    locked <- readIORef (cfgLocked cfg)
    if locked
        then pure (Left ChangeLocked)
        else maybe (Left NoSavedIdentity) Right <$> readIORef (cfgIdentityStore cfg)

-- | Check the current passphrase at monotonic time @now@ (seconds).  Wrong
-- entries make the growing wait of the unlock; nothing is checked while it
-- runs.
checkCurrent :: AppConfig -> Double -> SecureBytes -> IO (Either ChangeError ())
checkCurrent cfg now given = openStore cfg >>= either (pure . Left) check
  where
    check store = do
        misses <- readIORef (cfgPassphraseMisses cfg)
        let wait = remaining now misses
        if wait > 0
            then pure (Left (MustWait wait))
            else do
                right <- identityStoreCheckPassphrase store given
                atomicModifyIORef' (cfgPassphraseMisses cfg)
                    (\m -> (if right then noMisses else missed now m, ()))
                pure (if right then Right () else Left WrongCurrent)

-- | Change the passphrase of the open store.  The caller has checked the
-- current one ('checkCurrent') and judged the new one.
changePassphrase :: AppConfig -> SecureBytes -> IO (Either ChangeError ())
changePassphrase cfg new = openStore cfg >>= either (pure . Left) change
  where
    change store
        | secureBytesLength new == 0 = pure (Left EmptyNew)
        | otherwise = do
            r <- identityStoreChangePassphrase store new
            logEvent cfg "identity.passphrase" [("result", either (const "failed") (const "changed") r)]
            pure (either (Left . failed) Right r)
    failed (StoreEitherPassphrase why) = ChangeUncertain why
    failed e = ChangeFailed (show e)

-- | What to say when the passphrase also lives in a file the app does not
-- write.
passphraseFileNote :: IO (Maybe String)
passphraseFileNote = do
    opts <- currentOptions
    pure (fmap (\file -> "Change it in " ++ file ++ " too: the app does not write that file.")
        (optPassphraseFile opts))
