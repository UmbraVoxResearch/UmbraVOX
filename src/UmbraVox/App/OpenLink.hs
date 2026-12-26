-- SPDX-License-Identifier: Apache-2.0
-- | Hand a web address to the desktop's opener: the program is run directly,
-- with the address as its one argument, never through a shell.
module UmbraVox.App.OpenLink
    ( OpenRefusal(..), openAddress
    ) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, try)
import Control.Monad (void)
import System.Process

import UmbraVox.Edit.Links (openable)

data OpenRefusal = NotAWebAddress | NoOpener
    deriving stock (Eq, Show)

-- | Not waited for; what the opener prints is discarded.
openAddress :: FilePath -> String -> IO (Either OpenRefusal ())
openAddress program url
    | not (openable url) = pure (Left NotAWebAddress)
    | otherwise = do
        started <- try (createProcess (proc program [url])
            { std_in = NoStream, std_out = NoStream, std_err = NoStream, close_fds = True
            -- A text browser must not take over the terminal of the app.
            , new_session = True })
        case started of
            Left (_ :: IOException) -> pure (Left NoOpener)
            Right (_, _, _, handle) -> do
                void (forkIO (void (waitForProcess handle)))
                pure (Right ())
