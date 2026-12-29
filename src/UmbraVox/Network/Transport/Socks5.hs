-- SPDX-License-Identifier: Apache-2.0
-- | SOCKS5 proxy transport for TCP-over-Tor and other proxy tunnels.
module UmbraVox.Network.Transport.Socks5
    ( Socks5Transport
    , socks5Connect
    , socksConnect
    , SocksAuth
    , ProxyUnanswered(..)
    , defaultSocks5Proxy
    ) where

import Control.Exception (Exception, IOException, SomeException, bracketOnError, catch, throwIO, try)
import Control.Monad (void)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Timeout (timeout)

import UmbraVox.App.Defaults (socks5HandshakeTimeoutUs)
import UmbraVox.Network.DHT.Netgroup (sockRawAddress)
import UmbraVox.Network.TransportClass (TransportHandle(..))

-- | Timeout for the SOCKS5 handshake phase.
-- Sourced from 'UmbraVox.App.Defaults.socks5HandshakeTimeoutUs'.
handshakeTimeoutUs :: Int
handshakeTimeoutUs = socks5HandshakeTimeoutUs

-- | Default SOCKS5 proxy address for a local Tor daemon.
defaultSocks5Proxy :: (String, Int)
defaultSocks5Proxy = ("127.0.0.1", 9050)

-- | A transport handle wrapping a TCP socket tunnelled through a SOCKS5 proxy.
data Socks5Transport = Socks5Transport
    { s5Socket    :: !NS.Socket
    , s5ProxyAddr :: !String   -- ^ proxy host:port for info
    , s5DestAddr  :: !String   -- ^ destination host:port for info
    }

instance TransportHandle Socks5Transport where
    thSend  = s5Send
    thRecv  = s5Recv
    thClose = s5Close
    -- A tunnelled TCP connection: end it from another thread as for
    -- 'TCPTransport' (its reader sees the end of the stream; the thread
    -- that reads it still closes it, once).
    thShutdown t = void (try (NS.shutdown (s5Socket t) NS.ShutdownBoth)
                        :: IO (Either SomeException ()))
    thInfo t = "socks5:" ++ s5ProxyAddr t ++ "->" ++ s5DestAddr t

-- | A user name and password (RFC 1929), each 1 to 255 bytes.
type SocksAuth = (ByteString, ByteString)

-- | The proxy did not do its job: unreachable, silent or not speaking SOCKS5.
data ProxyUnanswered = ProxyUnanswered

instance Show ProxyUnanswered where
    show _ = "Your proxy does not answer."

instance Exception ProxyUnanswered

-- | Connect to a destination through a SOCKS5 proxy with no authentication.
socks5Connect :: (String, Int) -> String -> Int -> IO Socks5Transport
socks5Connect proxy@(proxyHost, proxyPort) destHost destPort = do
    sock <- socksConnect handshakeTimeoutUs proxy Nothing destHost destPort
    pure Socks5Transport
        { s5Socket    = sock
        , s5ProxyAddr = proxyHost ++ ":" ++ show proxyPort
        , s5DestAddr  = destHost ++ ":" ++ show destPort
        }

-- | A socket tunnelled to the destination, all within @us@.  The proxy is a
-- numeric address or @localhost@.  A destination name goes to the proxy as a
-- name; nothing is looked up here.  Throws 'ProxyUnanswered', or an
-- 'IOException' when the proxy answered but did not connect.  The socket is
-- closed on every failure.
socksConnect :: Int -> (String, Int) -> Maybe SocksAuth -> String -> Int -> IO NS.Socket
socksConnect us proxy auth host port = do
    request <- connectRequest host port
    address <- proxyAddress proxy
    greeted <- newIORef False
    done <- timeout us $ bracketOnError (NS.openSocket address) NS.close $ \sock -> do
        openTunnel sock address auth greeted
        askTunnel sock request
        pure sock
    maybe (timedOut greeted) pure done
  where
    timedOut greeted = readIORef greeted >>= \reached ->
        if reached then ioError (userError "SOCKS5 CONNECT timed out") else throwIO ProxyUnanswered

-- | Parsed, never looked up.
numericAddress :: String -> Int -> IO (Maybe NS.AddrInfo)
numericAddress host port = do
    let hints = NS.defaultHints { NS.addrFlags = [NS.AI_NUMERICHOST], NS.addrSocketType = NS.Stream }
    found <- try (NS.getAddrInfo (Just hints) (Just host) (Just (show port)))
    pure $ case found of
        Right (a : _) -> Just a
        Right [] -> Nothing
        Left (_ :: IOException) -> Nothing

proxyAddress :: (String, Int) -> IO NS.AddrInfo
proxyAddress (host, port) = numericAddress numeric port >>= maybe (throwIO ProxyUnanswered) pure
  where
    numeric = if host == "localhost" then "127.0.0.1" else host

-- | The CONNECT request: an address literal as its bytes, anything else as a
-- domain name.
connectRequest :: String -> Int -> IO ByteString
connectRequest host port
    | port < 1 || port > 65535 = ioError (userError "SOCKS5: port out of range")
    | otherwise = numericAddress host port >>= \found ->
        case found >>= sockRawAddress . NS.addrAddress of
            Just raw -> pure (frame (if BS.length raw == 4 then 0x01 else 0x04) raw)
            Nothing
                | validName host -> pure (frame 0x03 (sized (C8.pack host)))
                | otherwise -> ioError (userError "SOCKS5: not a host name")
  where
    frame atyp address = BS.pack [0x05, 0x01, 0x00, atyp] <> address
        <> BS.pack [fromIntegral (port `shiftR` 8 .&. 0xFF), fromIntegral (port .&. 0xFF)]

validName :: String -> Bool
validName name = not (null name) && length name <= 255 && all (\c -> c > ' ' && c <= '~') name

sized :: ByteString -> ByteString
sized b = BS.cons (fromIntegral (BS.length b)) b

-- | Reach the proxy, greet it and authenticate.
openTunnel :: NS.Socket -> NS.AddrInfo -> Maybe SocksAuth -> IORef Bool -> IO ()
openTunnel sock address auth greeted =
    greet `catch` \(_ :: IOException) -> throwIO ProxyUnanswered
  where
    greet = do
        NS.connect sock (NS.addrAddress address)
        let methods = maybe [0x00] (const [0x00, 0x02]) auth
        NSB.sendAll sock (BS.pack (0x05 : fromIntegral (length methods) : methods))
        chosen <- BS.unpack <$> recvExact sock 2
        case (chosen, auth) of
            ([0x05, 0x00], _) -> pure ()
            ([0x05, 0x02], Just pair) -> authenticate sock pair
            _ -> throwIO ProxyUnanswered
        writeIORef greeted True

authenticate :: NS.Socket -> SocksAuth -> IO ()
authenticate sock (user, password) = do
    NSB.sendAll sock (BS.singleton 0x01 <> sized user <> sized password)
    answer <- BS.unpack <$> recvExact sock 2
    case answer of
        [0x01, 0x00] -> pure ()
        _ -> throwIO ProxyUnanswered

-- | Send the request and read the reply, of at most 262 bytes.
askTunnel :: NS.Socket -> ByteString -> IO ()
askTunnel sock request = do
    NSB.sendAll sock request
    header <- BS.unpack <$> recvExact sock 4
    case header of
        [0x05, 0x00, 0x00, atyp] -> consumeBindAddr sock atyp
        [0x05, status, _, _] | status /= 0x00 ->
            -- Numeric codes are never shown: they help to fingerprint the proxy.
            ioError (userError ("SOCKS5 CONNECT failed: " ++ socks5StatusMessage status))
        _ -> throwIO ProxyUnanswered

-- | Map a SOCKS5 reply status code to an opaque human-readable message.
-- Known codes 0x01-0x08 are described generically; unknown codes produce
-- a fixed fallback string with no numeric value in the output.
socks5StatusMessage :: Word8 -> String
socks5StatusMessage code = case code of
    0x01 -> "general failure"
    0x02 -> "connection not allowed by ruleset"
    0x03 -> "network unreachable"
    0x04 -> "host unreachable"
    0x05 -> "connection refused"
    0x06 -> "TTL expired"
    0x07 -> "command not supported"
    0x08 -> "address type not supported"
    _    -> "proxy error"

-- | Consume remaining bind-address bytes from the CONNECT reply.
consumeBindAddr :: NS.Socket -> Word8 -> IO ()
consumeBindAddr sock atyp = case atyp of
    0x01 -> void (recvExact sock 6)  -- IPv4 (4) + port (2)
    0x04 -> void (recvExact sock 18) -- IPv6 (16) + port (2)
    0x03 -> do                         -- domain: 1-byte len + name + port (2)
        lenBs <- recvExact sock 1
        let dlen = fromIntegral (BS.head lenBs)
        void (recvExact sock (dlen + 2))
    _    -> throwIO ProxyUnanswered

-- | Read exactly @n@ bytes from a socket, failing on premature EOF.
recvExact :: NS.Socket -> Int -> IO ByteString
recvExact sock n = go n []
  where
    go 0 acc = pure (BS.concat (reverse acc))
    go remaining acc = do
        chunk <- NSB.recv sock remaining
        if BS.null chunk
            then throwIO ProxyUnanswered
            else go (remaining - BS.length chunk) (chunk : acc)

s5Send :: Socks5Transport -> ByteString -> IO ()
s5Send t bs = NSB.sendAll (s5Socket t) bs

s5Recv :: Socks5Transport -> Int -> IO ByteString
s5Recv t n = go n []
  where
    go 0 acc = pure (BS.concat (reverse acc))
    go remaining acc = do
        chunk <- NSB.recv (s5Socket t) remaining
        if BS.null chunk
            then pure (BS.concat (reverse acc))
            else go (remaining - BS.length chunk) (chunk : acc)

s5Close :: Socks5Transport -> IO ()
s5Close t = NS.gracefulClose (s5Socket t) 5000
