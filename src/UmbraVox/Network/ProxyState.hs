-- SPDX-License-Identifier: Apache-2.0
-- | The SOCKS5 proxy of this run.  One value for the process, read by
-- 'UmbraVox.Network.Transport' and by everything that would look up a name,
-- listen or announce.
module UmbraVox.Network.ProxyState
    ( ProxyAddr(..)
    , ProxyRoute(..)
    , parseProxyAddr
    , renderProxyAddr
    , proxyRoute
    , setProxyRoute
    , proxyInUse
    , proxyDown
    , noteProxy
    , proxyCredentials
    , allowProxy
    , passedToProxy
    , proxyLimitUs
    , setProxyLimitUs
    , defaultProxyLimitUs
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isDigit, isHexDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import System.IO.Unsafe (unsafePerformIO)
import Text.Printf (printf)

import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)

-- | A numeric address or @localhost@, and a port.
data ProxyAddr = ProxyAddr
    { pxHost :: !String
    , pxPort :: !Int
    } deriving stock (Eq, Show)

data ProxyRoute
    = RouteDirect
    | RouteVia !ProxyAddr
    | RouteBlocked  -- ^ a proxy was stored that cannot be read: nothing connects
    deriving stock (Eq, Show)

-- | @host:port@ or @[v6]:port@.
parseProxyAddr :: String -> Either String ProxyAddr
parseProxyAddr text = case break (== ':') (reverse text) of
    (portBack, ':' : hostBack)
        | Just h <- proxyHost (reverse hostBack), Just p <- proxyPort (reverse portBack) -> Right (ProxyAddr h p)
    _ -> Left ("host:port with a numeric address or localhost, not " ++ show (take 80 text))

proxyHost :: String -> Maybe String
proxyHost ('[' : rest) = case reverse rest of
    ']' : inner | ipv6 (reverse inner) -> Just (reverse inner)
    _ -> Nothing
proxyHost h
    | h == "localhost" || ipv4 h = Just h
    | otherwise = Nothing

proxyPort :: String -> Maybe Int
proxyPort p
    | null p || length p > 5 || not (all isDigit p) = Nothing
    | n >= 1 && n <= 65535 = Just n
    | otherwise = Nothing
  where
    n = read p :: Int

ipv6 :: String -> Bool
ipv6 h = ':' `elem` h && all (\c -> isHexDigit c || c == ':' || c == '.') h

ipv4 :: String -> Bool
ipv4 h = case splitDots h of
    parts@[_, _, _, _] -> all octet parts
    _ -> False
  where
    octet p = not (null p) && length p <= 3 && all isDigit p && read p <= (255 :: Int)
    splitDots s = case break (== '.') s of
        (a, _ : rest) -> a : splitDots rest
        (a, []) -> [a]

renderProxyAddr :: ProxyAddr -> String
renderProxyAddr (ProxyAddr h p)
    | ':' `elem` h = "[" ++ h ++ "]:" ++ show p
    | otherwise = h ++ ":" ++ show p

data Held = Held
    { hdRoute :: !ProxyRoute
    , hdDown  :: !Bool
    , hdLimit :: !Int
    }

{-# NOINLINE held #-}
held :: IORef Held
held = unsafePerformIO (newIORef (Held RouteDirect False defaultProxyLimitUs))

-- | Most time for reaching the proxy and, through it, the destination.
defaultProxyLimitUs :: Int
defaultProxyLimitUs = 30 * 1000000

proxyRoute :: IO ProxyRoute
proxyRoute = hdRoute <$> readIORef held

setProxyRoute :: ProxyRoute -> IO ()
setProxyRoute route = atomicModifyIORef' held (\h -> (h { hdRoute = route, hdDown = False }, ()))

proxyInUse :: IO Bool
proxyInUse = (/= RouteDirect) <$> proxyRoute

-- | A proxy is set and the last try did not get an answer from it.
proxyDown :: IO Bool
proxyDown = do
    h <- readIORef held
    pure (hdRoute h == RouteBlocked || (hdRoute h /= RouteDirect && hdDown h))

-- | 'True' when the proxy answered.
noteProxy :: Bool -> IO ()
noteProxy answered = atomicModifyIORef' held (\h -> (h { hdDown = not answered }, ()))

proxyLimitUs :: IO Int
proxyLimitUs = hdLimit <$> readIORef held

-- | For tests.
setProxyLimitUs :: Int -> IO ()
setProxyLimitUs us = atomicModifyIORef' held (\h -> (h { hdLimit = us }, ()))

-- | A new user name and password, for every connection: Tor then gives each
-- its own circuit, so that nobody at the far end can link two of them.
proxyCredentials :: IO (ByteString, ByteString)
proxyCredentials = (,) <$> word <*> word
  where
    word = C8.pack . concatMap (printf "%02x") . BS.unpack <$> randomBytes 12

-- | A limit around something that dials: with a proxy, its own limit on top.
allowProxy :: Int -> IO Int
allowProxy us = do
    proxied <- proxyInUse
    limit <- proxyLimitUs
    pure (if proxied then us + limit else us)

-- | 'Nothing' without a proxy: look the name up here.  With one, the name is
-- never looked up: @Just (Just name)@ to hand it to the proxy, @Just
-- Nothing@ for a name of this computer or network.
passedToProxy :: String -> IO (Maybe (Maybe String))
passedToProxy name = do
    proxied <- proxyInUse
    pure $ if not proxied then Nothing
        else Just (if classifyRaw name == RawName then Just name else Nothing)
