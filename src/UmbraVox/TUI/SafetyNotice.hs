-- SPDX-License-Identifier: Apache-2.0
-- | "Not verified yet" above the message box, and the way to the number.
module UmbraVox.TUI.SafetyNotice
    ( safetyText
    , safetyNotice
    , clickNotice
    ) where

import Control.Monad (when)
import Data.IORef (writeIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.App.SessionTrust (isMarkedUnverified, markUnverified)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.Types

safetyText :: String
safetyText = "Not verified yet: compare the safety number Ctrl+P"

-- | @si@ as the renderer has it, marked when unverified.
safetyNotice :: Maybe SessionInfo -> Maybe String
safetyNotice si = if maybe False isMarkedUnverified si then Just safetyText else Nothing

clickNotice :: AppState -> IO Bool
clickNotice st = syncComposer st >>= \case
    Nothing -> pure False
    Just (sid, si) -> do
        marked <- markUnverified (asConfig st) (Map.singleton sid si)
        let unverified = any isMarkedUnverified (Map.elems marked)
        when unverified (writeIORef (asDialogMode st) (Just DlgVerify))
        pure unverified
