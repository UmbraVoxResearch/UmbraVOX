-- SPDX-License-Identifier: Apache-2.0
-- | The proxy part of the Advanced page ("UmbraVox.App.Proxy").
module UmbraVox.TUI.ProxyScreen
    ( proxySection
    ) where

import Data.Char (isSpace)
import Data.IORef (writeIORef)
import Data.List (dropWhileEnd)

import UmbraVox.App.Proxy (proxyExplanation, switchProxy)
import UmbraVox.Network.ProxyState
    ( ProxyAddr, ProxyRoute(..), parseProxyAddr, proxyRoute, renderProxyAddr )
import UmbraVox.TUI.Contacts.View (setStatus)
import UmbraVox.TUI.RuntimeReach (goOffline, goOnline)
import UmbraVox.TUI.Types

-- | The proxy's lines and buttons.
proxySection :: AppState -> IO ([String], [(String, IO ())])
proxySection st = do
    route <- proxyRoute
    let off = [("Turn proxy off", apply st Nothing)]
        (shown, turnOff) = case route of
            RouteDirect -> ("none", [])
            RouteVia a -> (renderProxyAddr a, off)
            RouteBlocked -> ("unreadable", off)
    pure (("Proxy: " ++ shown) : proxyExplanation, ("Set proxy address", ask st) : turnOff)

ask :: AppState -> IO ()
ask st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $ DlgPrompt "Proxy address, host:port (empty: none)" $ \typed ->
        case dropWhileEnd isSpace (dropWhile isSpace typed) of
            "" -> apply st Nothing
            text -> either (setStatus st . ("Proxy: " ++)) (apply st . Just) (parseProxyAddr text)

apply :: AppState -> Maybe ProxyAddr -> IO ()
apply st new = switchProxy (asConfig st) (goOffline st) (goOnline st) new >>= setStatus st
