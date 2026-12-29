-- SPDX-License-Identifier: Apache-2.0
-- | The Connection page ("UmbraVox.App.Connection").
module UmbraVox.TUI.ConnectionScreen
    ( openConnection
    , clickMark
    ) where

import Control.Monad (when)
import Data.IORef (readIORef, writeIORef)

import UmbraVox.App.Connection
import UmbraVox.App.PasteField (looksWhole)
import UmbraVox.App.Proxy (proxySentence, proxyStateLine)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.HelpScreen (helpSection, openAdvanced)
import UmbraVox.TUI.PasteInvite (takeCodeText)
import UmbraVox.TUI.RuntimeRelay (applyRelaySetting)
import UmbraVox.TUI.RuntimeNetwork (getOrCreateIdentity)
import UmbraVox.Network.TransportClass (anyHelperRoute, anyInfo)
import UmbraVox.TUI.Types

chatNow :: AppState -> IO ChatNow
chatNow st = syncComposer st >>= \case
    Nothing -> pure NoChat
    Just (_, si) -> do
        status <- readIORef (siStatus si)
        pure $ case (status, anyInfo <$> siTransport si) of
            (Online, Just info)
                | take 6 info == "relay:" -> relayedChat (siTransport si >>= anyHelperRoute)
                | take 6 info == "proxy:" -> NoChat  -- the proxy line says it
                | otherwise -> ChatDirect
            (Offline, _) -> ChatDown
            _ -> NoChat

openConnection :: AppState -> IO ()
openConnection st = do
    offline <- readIORef (cfgOffline (asConfig st))
    helper <- helperNow (asConfig st)
    chat <- chatNow st
    let clean h = h { hnName = safeText 56 (hnName h) }
    (helping, buttons) <- helpSection st (openConnection st)
    proxy <- maybe [] (\line -> ["", proxySentence line]) <$> proxyStateLine
    let advanced = ("Advanced", openAdvanced st (openConnection st))
    showModal st (plainModal "connection" "Connection"
        (connectionLines offline (clean <$> helper) chat ++ proxy ++ helping)
        (("Name my own helper", nameOwn st) : buttons ++ [advanced]))

-- | An entry code, or the relay as its program prints it.
nameOwn :: AppState -> IO ()
nameOwn st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $ DlgPrompt "My helper: entry code or relay" $ \typed ->
        if looksWhole typed then takeCodeText st typed
        else getOrCreateIdentity (asConfig st) >>= \ik -> applyRelaySetting st ik typed

-- | A click on the separator opens the page when the shown chat is carried
-- by a helper.
clickMark :: AppState -> IO ()
clickMark st = chatNow st >>= \now -> when (helped now) (openConnection st)
  where
    helped = \case
        ChatTwo -> True
        ChatOne _ -> True
        ChatAnswered -> True
        _ -> False
