-- SPDX-License-Identifier: Apache-2.0
-- | The highlight preference, kept in the identity store.
module UmbraVox.App.Highlight
    ( loadHighlight, saveHighlight
    ) where

import qualified Data.ByteString.Char8 as C8
import Data.IORef (readIORef)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.Edit.Highlight
import UmbraVox.Identity.Store (identityStoreSetSetting, identityStoreSetting)

highlightKey :: String
highlightKey = "highlight"

loadHighlight :: AppConfig -> IO Choice
loadHighlight cfg = do
    stored <- readIORef (cfgIdentityStore cfg)
        >>= maybe (pure Nothing) (`identityStoreSetting` highlightKey)
    pure (maybe Automatic (parseChoice . C8.unpack) stored)

-- | What to say when it could not be kept.  Without a store it lasts for
-- the run.
saveHighlight :: AppConfig -> Choice -> IO (Maybe String)
saveHighlight cfg choice = readIORef (cfgIdentityStore cfg) >>= maybe (pure Nothing) (\store ->
    either (const (Just "Highlight not saved")) (const Nothing)
        <$> identityStoreSetSetting store highlightKey (Just (C8.pack (choiceName choice))))
