-- SPDX-License-Identifier: Apache-2.0
-- | The proxy setting of the app: applying and keeping it, what the screen
-- says, and what is not published behind a proxy.
module UmbraVox.App.Proxy
    ( advertisedNow
    , proxyStateLine
    , proxySentence
    , proxyExplanation
    , switchProxy
    ) where

import Control.Monad (unless, when)
import Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)

import UmbraVox.App.Config (AppConfig(..), BootstrapRun(..))
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.Switches (socksProxyKey, storeSettings, withSaveNote)
import UmbraVox.Identity.Pin (InvEndpoint)
import UmbraVox.Network.ProxyState
    ( ProxyAddr, ProxyRoute(..), proxyDown, proxyInUse, renderProxyAddr, setProxyRoute )

-- | The endpoints to publish: none behind a proxy, since each shows the
-- address.
advertisedNow :: AppConfig -> IO [InvEndpoint]
advertisedNow cfg = do
    proxied <- proxyInUse
    if proxied then pure [] else readIORef (cfgAdvertisedEndpoints cfg)

-- | For the state line; 'Nothing' without a proxy.
proxyStateLine :: IO (Maybe String)
proxyStateLine = do
    proxied <- proxyInUse
    down <- proxyDown
    pure $ if not proxied then Nothing
        else Just (if down then "Your proxy does not answer." else throughProxy)

throughProxy :: String
throughProxy = "through your proxy"

proxySentence :: String -> String
proxySentence line = if line == throughProxy then "Connected through your proxy." else line

proxyExplanation :: [String]
proxyExplanation =
    [ "UmbraVOX then reaches the internet only through this SOCKS5 proxy,"
    , "and waits while it does not answer. Direct connections without it,"
    , "helping others and Find Nearby are then off." ]

-- | Set or remove the proxy.  @goOff@ closes what is open and @goOn@ connects
-- again; neither runs while the user is offline.  A proxy being set holds
-- before anything is closed, and one being removed only afterwards.
switchProxy :: AppConfig -> IO () -> IO () -> Maybe ProxyAddr -> IO String
switchProxy cfg goOff goOn new = do
    offline <- readIORef (cfgOffline cfg)
    -- The helper is a process of its own that knows no proxy: it ends first.
    when (isJust new) $ apply >> endHelping
    unless offline goOff
    apply
    forgetNames
    saved <- storeSettings cfg [(socksProxyKey, maybe "" renderProxyAddr new)]
    unless offline goOn
    pure (withSaveNote saved (maybe "Proxy off" (("Proxy set: " ++) . renderProxyAddr) new))
  where
    apply = setProxyRoute (maybe RouteDirect RouteVia new)
    endHelping = readIORef (cfgHelp cfg) >>= mapM_ hcEnd
    -- A name kept from one side of the change is not an address on the other.
    forgetNames = atomicModifyIORef' (cfgBootstrapRun cfg) (\r -> (r { brNames = Map.empty }, ()))
