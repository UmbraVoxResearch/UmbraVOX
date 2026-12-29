-- SPDX-License-Identifier: Apache-2.0
-- | What the rest of the program may ask of "UmbraVox.App.Helping", kept in
-- 'UmbraVox.App.Config.AppConfig' without an import cycle.
module UmbraVox.App.HelpControl
    ( HelpControl(..)
    ) where

import UmbraVox.App.HelpRules (HelpAnswer, Progress)

data HelpControl = HelpControl
    { hcEnd    :: IO ()                     -- ^ end the helper now
    , hcView   :: IO (HelpAnswer, Progress)
    , hcAnswer :: HelpAnswer -> IO Bool     -- ^ 'False': it could not be saved
    , hcCode   :: IO (Maybe String)         -- ^ the entry code, code mode only
    }
