-- SPDX-License-Identifier: Apache-2.0
-- | Writes the title sign, from the thread that draws the screen, and its
-- switch in Settings.
module UmbraVox.TUI.TitleTick
    ( titleTick
    , titleRestore
    , markRead
    , toggleTitleSign
    ) where

import Control.Monad (unless, when)
import Data.IORef (readIORef)
import Data.Maybe (isNothing)
import System.IO (hFlush, stdout)

import UmbraVox.App.Switches (storeSwitch, titleSignKey, withSaveNote)
import UmbraVox.App.TitleChats
import UmbraVox.App.TitleSign (TitleState(..))
import UmbraVox.TUI.Contacts.View (setStatus)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.Types

emit :: String -> IO ()
emit out = unless (null out) (putStr out >> hFlush stdout)

titleTick :: AppState -> IO ()
titleTick st = behindCover st >>= titleOutput (asConfig st) >>= emit

titleRestore :: AppState -> IO ()
titleRestore st = titleRestoreOutput (asConfig st) >>= emit

-- | The user did something with the chat in view: it is read.  Not while
-- covered, or while a dialog or menu is over it.
markRead :: AppState -> IO ()
markRead st = do
    hidden <- behindCover st
    dialog <- readIORef (asDialogMode st)
    menu <- readIORef (asMenuOpen st)
    when (not hidden && isNothing dialog && isNothing menu) $
        syncComposer st >>= mapM_ (noteChatRead (asConfig st) . fst)

toggleTitleSign :: AppState -> IO ()
toggleTitleSign st = do
    wanted <- not . tsWanted <$> readIORef (cfgTitle (asConfig st))
    setTitleWanted (asConfig st) wanted
    saved <- storeSwitch (asConfig st) titleSignKey wanted
    setStatus st (withSaveNote saved ("Window title sign " ++ if wanted then "on" else "off"))
