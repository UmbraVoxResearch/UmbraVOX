-- SPDX-License-Identifier: Apache-2.0
-- | TCP connection management
module UmbraVox.Network.Transport
  ( TCPTransport(..)
  , TCPListener
  , listen
  , listenOn
  , listenOnBacklog
  , accept
  , acceptUsing
  , acceptRetrying
  , closeListener
  , connect
  , connectWithTimeoutUs
  , deafListener
  , connectTryPorts
  , connectTryPortsWithProgress
  , send
  , recv
  , close
  ) where

import UmbraVox.Network.DHT.Netgroup (sockRawAddress)
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM
    ( TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, writeTVar )
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Control.Exception
    (IOException, SomeException, bracketOnError, catch, fromException, mask_, onException, throwIO, try)
import Control.Monad (forM, void, when)
import Data.Maybe (isJust)
import Foreign.C.Error (Errno (..), eBADF, eINVAL, eNOTSOCK, eOPNOTSUPP)
import GHC.IO.Exception (IOException (ioe_errno))
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Timeout (timeout)

import UmbraVox.App.Defaults
    ( defaultPort
    , connectTimeoutUs
    , connectTryPortTimeoutUs
    )
import UmbraVox.Network.ProxyState
    ( ProxyAddr(..), ProxyRoute(..), noteProxy, proxyCredentials, proxyInUse, proxyLimitUs, proxyRoute )
import UmbraVox.Network.Transport.Socks5 (ProxyUnanswered(..), socksConnect)
import UmbraVox.Protocol.Encoding (renderHostPort)
import UmbraVox.Network.TransportClass (TransportHandle(..))

-- | A TCP transport handle.
data TCPTransport = TCPTransport
  { tSocket :: !NS.Socket
  , tAddr   :: !NS.SockAddr  -- ^ of the peer of the socket: the proxy, if used
  , tFar    :: !(Maybe (String, Maybe ByteString))
    -- ^ through a proxy: the destination and, for a literal, its address
  }

data TCPListener = TCPListener
  { tlSockets :: ![NS.Socket]
  , tlClosed  :: !(TVar Bool)  -- ^ set by 'closeListener'
  }

instance TransportHandle TCPTransport where
    thSend  = send
    thRecv  = recv
    thClose = close
    -- End the connection from another thread ('thShutdown'): a reader
    -- blocked in 'recv' sees the end of the stream and a blocked send
    -- fails, while the socket stays open for the thread that closes it,
    -- once.  Closing it here instead, under the reader, is unsafe (the
    -- network library's 'close' documentation; D5 for UDP): the descriptor
    -- number can be reused, and the woken reader then reads, or a woken
    -- sender writes, the new connection.  This was the rare failure of the
    -- live relay (2026-12-19, Server.hs).
    thShutdown t = void (try (NS.shutdown (tSocket t) NS.ShutdownBoth)
                        :: IO (Either SomeException ()))
    thInfo t = maybe ("tcp:" ++ renderSockAddr (tAddr t)) (("proxy:" ++) . fst) (tFar t)
    thPeerAddress t = maybe (sockRawAddress (tAddr t)) snd (tFar t)
    -- The local end of a connection to the proxy says nothing about us.
    thLocalAddress t = case tFar t of
        Just _ -> pure Nothing
        Nothing -> either (\(_ :: SomeException) -> Nothing) sockRawAddress
            <$> try (NS.getSocketName (tSocket t))

-- | Listen on the given port and accept one incoming connection.
listen :: Int -> IO TCPTransport
listen port = do
    listener <- listenOn port
    flip onException (closeListener listener) $ do
        transport <- accept listener
        closeListener listener
        pure transport

-- | Bind a listener on @port@.  Fails closed for a port outside 1..65535
-- (M40.60: 'getAddrInfo' accepted "99999" and the socket layer silently
-- bound the wrapped port, so a misconfigured port never failed).
listenOn :: Int -> IO TCPListener
listenOn = listenOnBacklog 16

-- | 'listenOn' with the given queue of connections not yet accepted.
listenOnBacklog :: Int -> Int -> IO TCPListener
listenOnBacklog _ port
    | port < 1 || port > 65535 =
        ioError (userError ("unable to bind tcp listener: port out of range: " ++ show port))
listenOnBacklog backlog port = do
    proxied <- proxyInUse
    when proxied $ ioError (userError "no listening port while a proxy is set")
    let hints = NS.defaultHints
          { NS.addrFlags      = [NS.AI_PASSIVE]
          , NS.addrSocketType = NS.Stream
          , NS.addrFamily     = NS.AF_UNSPEC
          }
    addrs <- NS.getAddrInfo (Just hints) Nothing (Just (show port))
    listeners <- openListeningSockets backlog addrs
    case listeners of
        [] -> ioError (userError ("unable to bind tcp listener on port " ++ show port))
        _ -> TCPListener listeners <$> newTVarIO False

-- Finding: M10.2.12 — 'accept' races one 'forkAccept' thread per listening
-- socket (dual stack).  A connection accepted by a thread that lost the race
-- was never closed, leaking a descriptor.
--
-- Fix: the losing thread closes its own connection; the winning connection is
-- closed by 'accept' if it is interrupted or the listener closed before it
-- returns.
--
-- Finding:       (lane B, 2026-12-22) a failed accept(2) ended its thread
--                without a word, and 'accept' then waited for ever.
-- Vulnerability: one EMFILE, ENFILE or ECONNABORTED, which a remote peer can
--                cause by opening connections, stopped a chat listener, relay
--                or DHT node from taking any connection until restarted; the
--                API server's own loop ended on the same errors.
-- Fix:           'acceptRetrying' retries such errors with a bounded backoff
--                and gives up only on a closed or unusable socket.  'accept'
--                ends with an 'IOException' once the listener is closed or
--                every socket is unusable.
-- Verified:      suite transport: injected transient, lasting and permanent
--                accept errors, close during accept, one dead address family.
accept :: TCPListener -> IO TCPTransport
accept = acceptUsing NS.accept

-- | 'accept' with the socket-level accept action as an argument, so that the
-- tests can inject its failures without using up the machine's descriptors.
acceptUsing
    :: (NS.Socket -> IO (NS.Socket, NS.SockAddr)) -> TCPListener -> IO TCPTransport
acceptUsing acceptOn listener = do
    accepted <- newTVarIO Nothing
    dead <- newTVarIO (0 :: Int)
    tids <- forM (tlSockets listener) (forkAccept acceptOn accepted dead)
    let stop = mapM_ killThread tids
        discard = stop >> readTVarIO accepted >>= mapM_ (closeQuietly . fst)
    flip onException discard $ do
        outcome <- atomically $ do
            closed <- readTVar (tlClosed listener)
            won <- readTVar accepted
            failed <- readTVar dead
            case won of
                _ | closed -> pure (Left "accept: listener closed")
                Just pair -> pure (Right pair)
                Nothing
                    | failed >= length (tlSockets listener) ->
                        pure (Left "accept: no listening socket is usable")
                    | otherwise -> retry
        case outcome of
            Left why -> discard >> ioError (userError why)
            Right (conn, peer) -> do
                stop
                bracketOnError (pure conn) NS.close $ \_ ->
                    pure TCPTransport { tSocket = conn, tAddr = peer, tFar = Nothing }

-- | Run an accept action on a listening socket until it succeeds.  A passing
-- failure (no descriptors, an aborted connection, no buffers) is retried
-- after a delay that doubles from 10 ms to at most 1 s.  The failure is
-- thrown once the socket is closed or can never accept.
acceptRetrying :: (NS.Socket -> IO a) -> NS.Socket -> IO a
acceptRetrying acceptOn sock = go 10000
  where
    go delayUs = do
        result <- try (acceptOn sock)
        case result of
            Right a -> pure a
            Left (e :: IOException) -> do
                fd <- NS.unsafeFdSocket sock
                if fd < 0 || maybe False unusable (ioe_errno e)
                    then throwIO e
                    else do
                        threadDelay delayUs
                        go (min 1000000 (2 * delayUs))
    unusable code = Errno code `elem` [eBADF, eINVAL, eNOTSOCK, eOPNOTSUPP]

closeListener :: TCPListener -> IO ()
closeListener listener = do
    atomically (writeTVar (tlClosed listener) True)
    closeSockets (tlSockets listener)

-- | Establish a TCP connection to the given host and port.
connect :: String -> Int -> IO TCPTransport
connect = connectWithTimeoutUs connectTimeoutUs

-- | The one place a TCP connection to another computer is opened.  With a
-- proxy set it goes through it or fails; @timeoutUs@ bounds a direct connect
-- only.
connectWithTimeoutUs :: Int -> String -> Int -> IO TCPTransport
connectWithTimeoutUs timeoutUs host port = proxyRoute >>= \case
    RouteDirect -> do
        transport <- connectDirect timeoutUs host port
        now <- proxyRoute
        -- A proxy was set while this connected.
        when (now /= RouteDirect) $ do
            NS.close (tSocket transport)
            ioError (userError "a proxy was set during the connect")
        pure transport
    RouteBlocked -> noteProxy False >> throwIO ProxyUnanswered
    RouteVia proxy -> connectProxied proxy host port

connectProxied :: ProxyAddr -> String -> Int -> IO TCPTransport
connectProxied proxy host port = do
    let far = renderHostPort host port
    auth <- proxyCredentials
    limit <- proxyLimitUs
    opened <- try (socksConnect limit (pxHost proxy, pxPort proxy) (Just auth) host port)
    case opened of
        Left (e :: SomeException) -> do
            noteOutcome e
            throwIO e
        Right sock -> flip onException (NS.close sock) $ do
            noteProxy True
            address <- NS.getPeerName sock
            raw <- literalAddress host
            pure TCPTransport { tSocket = sock, tAddr = address, tFar = Just (far, raw) }

-- | An 'IOException' is the proxy's own answer: it works.  An interruption
-- says nothing about it.
noteOutcome :: SomeException -> IO ()
noteOutcome e
    | Just ProxyUnanswered <- fromException e = noteProxy False
    | isJust (fromException e :: Maybe IOException) = noteProxy True
    | otherwise = pure ()

literalAddress :: String -> IO (Maybe ByteString)
literalAddress host = do
    let hints = NS.defaultHints { NS.addrFlags = [NS.AI_NUMERICHOST], NS.addrSocketType = NS.Stream }
    found <- try (NS.getAddrInfo (Just hints) (Just host) Nothing)
    pure $ case found of
        Right (info : _) -> sockRawAddress (NS.addrAddress info)
        Right [] -> Nothing
        Left (_ :: IOException) -> Nothing

-- | A listener on no port: 'accept' on it ends at once.
deafListener :: IO TCPListener
deafListener = TCPListener [] <$> newTVarIO False

connectDirect :: Int -> String -> Int -> IO TCPTransport
connectDirect timeoutUs host port = do
    let hints = NS.defaultHints
          { NS.addrSocketType = NS.Stream
          , NS.addrFamily     = NS.AF_UNSPEC
          }
    addrs <- NS.getAddrInfo (Just hints) (Just host) (Just (show port))
    tryConnectAddrs addrs Nothing
  where
    tryConnectAddrs [] Nothing =
        ioError (userError ("no address candidates for " ++ host ++ ":" ++ show port))
    tryConnectAddrs [] (Just err) = throwIO err
    tryConnectAddrs (addr:rest) _ = do
        result <- try (connectAddr addr) :: IO (Either SomeException TCPTransport)
        case result of
            Right transport -> pure transport
            Left err -> tryConnectAddrs rest (Just err)

    connectAddr addr = bracketOnError
        (NS.openSocket addr)
        NS.close
        $ \sock -> do
            NS.setSocketOption sock NS.ReuseAddr 1
            result <- timeout timeoutUs (NS.connect sock (NS.addrAddress addr))
            case result of
                Just () ->
                    pure TCPTransport { tSocket = sock, tAddr = NS.addrAddress addr, tFar = Nothing }
                Nothing ->
                    ioError (userError ("connect timeout to " ++ host ++ ":" ++ show port))

-- | Try connecting to a host on a sequence of ports, returning the first success.
-- Throws the last error if all ports fail.
connectTryPorts :: String -> [Int] -> IO TCPTransport
connectTryPorts host ports = connectTryPortsWithProgress host ports (\_ -> pure ())

connectTryPortsWithProgress :: String -> [Int] -> (Int -> IO ()) -> IO TCPTransport
connectTryPortsWithProgress host ports reportPort = do
    proxied <- proxyInUse
    -- Every try behind a proxy is slow: only the port named, never the others.
    tryEachPort host (if proxied then take 1 ports else ports) reportPort

tryEachPort :: String -> [Int] -> (Int -> IO ()) -> IO TCPTransport
tryEachPort host [] reportPort = do
    reportPort defaultPort
    connectWithTimeoutUs connectTryPortTimeoutUs host defaultPort
tryEachPort host [p] reportPort = do
    reportPort p
    connectWithTimeoutUs connectTryPortTimeoutUs host p
tryEachPort host (p:ps) reportPort = do
    go [] (p:ps)
  where
    go errs [] =
        case reverse errs of
            [] -> connect host defaultPort
            (lastErr:_) ->
                ioError (userError
                    ("connect failed to " ++ host ++ " on ports "
                    ++ show (reverse (map fst errs))
                    ++ ": " ++ show lastErr
                    ++ " (verify the remote listener is running and reachable, or try an explicit port)"))
    go errs (port:rest) = do
        reportPort port
        result <- try (connectWithTimeoutUs connectTryPortTimeoutUs host port) :: IO (Either SomeException TCPTransport)
        case result of
            Right t -> pure t
            Left err -> go ((port, err) : errs) rest

-- | Send all bytes over the transport.
send :: TCPTransport -> ByteString -> IO ()
send t bs = NSB.sendAll (tSocket t) bs

-- | Receive exactly @n@ bytes from the transport.
recv :: TCPTransport -> Int -> IO ByteString
recv t n = go n []
  where
    go 0 acc = pure (BS.concat (reverse acc))
    go remaining acc = do
        chunk <- NSB.recv (tSocket t) remaining
        if BS.null chunk
            then pure (BS.concat (reverse acc))
            else go (remaining - BS.length chunk) (chunk : acc)

-- | Close the transport connection.
close :: TCPTransport -> IO ()
close t = NS.gracefulClose (tSocket t) 5000

renderSockAddr :: NS.SockAddr -> String
renderSockAddr addr =
    case addr of
        NS.SockAddrInet port host ->
            renderIPv4 host ++ ":" ++ showPort port
        NS.SockAddrInet6 port _ host _ ->
            "[" ++ renderIPv6 host ++ "]:" ++ showPort port
        _ ->
            show addr
  where
    showPort :: NS.PortNumber -> String
    showPort = show . (fromIntegral :: NS.PortNumber -> Int)

renderIPv4 :: NS.HostAddress -> String
renderIPv4 host =
    case NS.hostAddressToTuple host of
        (a, b, c, d) ->
            show a ++ "." ++ show b ++ "." ++ show c ++ "." ++ show d

renderIPv6 :: NS.HostAddress6 -> String
renderIPv6 host =
    case NS.hostAddress6ToTuple host of
        (a, b, c, d, e, f, g, h) ->
            joinColon (map renderWord16 [a, b, c, d, e, f, g, h])
  where
    renderWord16 w = showHex4 (fromIntegral w :: Int)

    showHex4 value =
        let digits = "0123456789abcdef"
            step :: Int -> Char
            step shift = digits !! ((value `div` (16 ^ shift)) `mod` 16)
        in [step 3, step 2, step 1, step 0]

    joinColon [] = ""
    joinColon [x] = x
    joinColon (x:xs) = x ++ ":" ++ joinColon xs

openListeningSockets :: Int -> [NS.AddrInfo] -> IO [NS.Socket]
openListeningSockets backlog = go []
  where
    go opened [] = pure (reverse opened)
    go opened (addr:rest) = do
        mSock <- openListeningSocket backlog addr
        case mSock of
            Just sock -> go (sock : opened) rest
            Nothing -> go opened rest

openListeningSocket :: Int -> NS.AddrInfo -> IO (Maybe NS.Socket)
openListeningSocket backlog addr =
    (do
        sock <- NS.openSocket addr
        when (NS.addrFamily addr == NS.AF_INET6) $
            NS.setSocketOption sock NS.IPv6Only 1 `catch` \(_ :: SomeException) -> pure ()
        (do
            NS.setSocketOption sock NS.ReuseAddr 1
            NS.bind sock (NS.addrAddress addr)
            NS.listen sock backlog
            pure (Just sock)
            ) `onException` NS.close sock
        ) `catch` \(_ :: SomeException) -> pure Nothing

-- | Fork a thread that accepts on @sock@ ('acceptRetrying').
--
-- The first thread to win puts its connection into @accepted@; a thread that
-- loses closes its own.  A thread that can accept no more counts itself in
-- @dead@.  It runs masked, so it is stopped only while it waits and never
-- between accepting a connection and recording it.
forkAccept
    :: (NS.Socket -> IO (NS.Socket, NS.SockAddr))
    -> TVar (Maybe (NS.Socket, NS.SockAddr)) -> TVar Int -> NS.Socket -> IO ThreadId
forkAccept acceptOn accepted dead sock =
    mask_ . forkIO $ do
        result <- try (acceptRetrying acceptOn sock)
        case result of
            Right pair@(conn, _) -> do
                won <- atomically $ do
                    current <- readTVar accepted
                    case current of
                        Nothing -> writeTVar accepted (Just pair) >> pure True
                        Just _ -> pure False
                when (not won) $ closeQuietly conn
            Left (_ :: SomeException) -> atomically (modifyTVar' dead (+ 1))

closeQuietly :: NS.Socket -> IO ()
closeQuietly sock = NS.close sock `catch` \(_ :: SomeException) -> pure ()

closeSockets :: [NS.Socket] -> IO ()
closeSockets = mapM_ closeQuietly
