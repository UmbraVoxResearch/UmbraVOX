-- SPDX-License-Identifier: Apache-2.0
-- | UDP datagram transport with simple seq/ACK reliability layer.
-- Each datagram has a 4-byte big-endian sequence prefix; ACKs echo
-- the sequence with a 0x01 flag byte.  A send is retransmitted with
-- doubling waits (50, 100, 200, 400, 800, 1600 ms) and fails with an
-- 'IOError' if no acknowledgement arrives (about 3.2 s in all).
-- Out-of-order datagrams are buffered and reordered before delivery.
--
-- Finding (D5, 2026-12-15): two defects, measured in the dev VM.  After
--   'thClose' the receive loop never ended: @recv@ on the closed socket
--   threw, the handler turned that into an empty chunk and the @forever@
--   loop went round again, so each closed transport kept a thread
--   spinning (1.76 CPU-seconds in an idle 2 s window for one closed
--   pair).  And a send whose acknowledgement never came blocked forever:
--   after the last retransmission nothing filled the signal it waited
--   on, and the wait swallowed every exception.
-- Vulnerability: availability.  A peer that stops acknowledging hangs
--   the sender for good; closed transports exhaust CPU.  In the test
--   process this stalled @udp-transport@ and slowed every later suite
--   (the cascade of 600 s timeouts in the 2026-12-15 runs).
-- Fix: the receive loop ends when the transport is closed or its socket
--   is gone, and wakes a reader blocked in 'thRecv' (it returns what it
--   has); a send waits for its acknowledgement with a bounded schedule
--   in the caller's thread and throws when it is exhausted or the
--   transport is closed.
-- Verified: suite @udp-transport@ (round trips, a mute peer fails within
--   the bound, a read after close returns).
--
-- No shipped executable imports this module (MVP reachability); only the
-- test suite does.
--
-- See: doc/spec/network.md
module UmbraVox.Network.Transport.UDP
    ( UDPTransport
    , newUDPTransport
    , udpConnect
    , udpListen
    , udpAccept
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, modifyMVar)
import Control.Concurrent.STM
    ( STM, TVar, newTVarIO, readTVar, writeTVar, modifyTVar'
    , TMVar, newEmptyTMVar, putTMVar, takeTMVar
    , TQueue, newTQueueIO, writeTQueue, readTQueue, atomically, check, orElse )
import Control.Exception (SomeException, catch, onException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import UmbraVox.Network.TransportClass (TransportHandle(..))

maxRetries, retryDelayUs, maxDatagram :: Int
maxRetries   = 5       -- retransmissions after the first send
retryDelayUs = 50000   -- first wait 50 ms, doubled after each attempt
maxDatagram  = 65507

-- | UDP transport with a simple reliability layer.
data UDPTransport = UDPTransport
    { utSocket   :: !NS.Socket
    , utPeer     :: !NS.SockAddr
    , utSendSeq  :: !(TVar Word32)
    , utAcks     :: !(TVar (Map Word32 (TMVar ())))
    , utRecvNext :: !(TVar Word32)
    , utRecvBuf  :: !(TVar (Map Word32 ByteString))
    , utDelivery :: !(TQueue ByteString)
    , utReadBuf  :: !(MVar ByteString)
    , utClosed   :: !(TVar Bool) }

instance TransportHandle UDPTransport where
    thSend  = udpSend
    thRecv  = udpRecv
    thClose = udpClose
    thInfo t = "udp:" ++ show (utPeer t)

-- | Build a UDPTransport from an already-connected socket and peer address.
newUDPTransport :: NS.Socket -> NS.SockAddr -> IO UDPTransport
newUDPTransport sock peer = do
    t <- UDPTransport sock peer
        <$> newTVarIO 0 <*> newTVarIO Map.empty
        <*> newTVarIO 0 <*> newTVarIO Map.empty
        <*> newTQueueIO <*> newMVar BS.empty <*> newTVarIO False
    void $ forkIO (recvLoop t)
    pure t

-- | Connect to a remote UDP endpoint.
udpConnect :: String -> Int -> IO UDPTransport
udpConnect host port = do
    let hints = NS.defaultHints { NS.addrSocketType = NS.Datagram, NS.addrFamily = NS.AF_UNSPEC }
    addrs <- NS.getAddrInfo (Just hints) (Just host) (Just (show port))
    case addrs of
        []       -> ioError (userError ("no address for " ++ host ++ ":" ++ show port))
        (addr:_) -> do
            sock <- NS.openSocket addr
            NS.connect sock (NS.addrAddress addr)
            newUDPTransport sock (NS.addrAddress addr)

-- | Bind a UDP socket on the given port, ready for udpAccept.
udpListen :: Int -> IO NS.Socket
udpListen port = do
    let hints = NS.defaultHints
            { NS.addrFlags = [NS.AI_PASSIVE], NS.addrSocketType = NS.Datagram, NS.addrFamily = NS.AF_UNSPEC }
    addrs <- NS.getAddrInfo (Just hints) Nothing (Just (show port))
    case addrs of
        []       -> ioError (userError ("unable to bind udp on port " ++ show port))
        (addr:_) -> do
            sock <- NS.openSocket addr
            NS.setSocketOption sock NS.ReuseAddr 1
            NS.bind sock (NS.addrAddress addr) `onException` NS.close sock
            pure sock

-- | Accept the first datagram on a listening socket, connect to its sender,
-- and return a transport handle.  The initial datagram is fed into the
-- receive pipeline so no data is lost.
udpAccept :: NS.Socket -> IO UDPTransport
udpAccept sock = do
    (firstDg, peer) <- NSB.recvFrom sock maxDatagram
    NS.connect sock peer
    t <- newUDPTransport sock peer
    handleDatagram t firstDg
    pure t

-- Sending ----------------------------------------------------------------

udpSend :: UDPTransport -> ByteString -> IO ()
udpSend t payload = do
    (seq_, signal) <- atomically $ do
        s <- readTVar (utSendSeq t)
        writeTVar (utSendSeq t) (s + 1)
        sig <- newEmptyTMVar
        modifyTVar' (utAcks t) (Map.insert s sig)
        pure (s, sig)
    sendWithRetry t (encodeSeq seq_ <> payload) seq_ signal

-- | Send and wait for the acknowledgement in the caller's thread: each
-- attempt waits twice as long as the one before; after 'maxRetries'
-- retransmissions, or when the transport is closed, the send fails.
-- (It used to fork a timer thread per attempt and wait on the signal
-- with every exception swallowed, so an unacknowledged send never
-- returned.)
sendWithRetry :: UDPTransport -> ByteString -> Word32 -> TMVar () -> IO ()
sendWithRetry t dg seq_ signal = go 0 retryDelayUs
  where
    go :: Int -> Int -> IO ()
    go attempt waitUs = do
        NSB.sendAll (utSocket t) dg `catch` \(_ :: SomeException) -> pure ()
        expired <- newTVarIO False
        void $ forkIO $ threadDelay waitUs >> atomically (writeTVar expired True)
        outcome <- atomically $
                (takeTMVar signal >> pure Acked)
            `orElse` (readTVar (utClosed t) >>= check >> pure Closed)
            `orElse` (readTVar expired >>= check >> pure Expired)
        case outcome of
            Acked -> pure ()
            Expired | attempt < maxRetries -> go (attempt + 1) (waitUs * 2)
            _ -> do
                atomically $ modifyTVar' (utAcks t) (Map.delete seq_)
                ioError (userError ("udp: send to " ++ show (utPeer t) ++ " failed: "
                    ++ (if outcome == Closed then "transport closed"
                        else "no acknowledgement after "
                             ++ show (maxRetries + 1) ++ " attempts")))

data SendOutcome = Acked | Closed | Expired
    deriving stock Eq

-- Receiving --------------------------------------------------------------

-- | Receive until the transport is closed or its socket is gone; then
-- wake a reader blocked in 'thRecv' (an empty chunk ends its read).  A
-- receive error on an open socket (for example ECONNREFUSED after an ICMP
-- port-unreachable on a connected socket) is not fatal.
recvLoop :: UDPTransport -> IO ()
recvLoop t = loop
  where
    loop = do
        r <- try (NSB.recv (utSocket t) maxDatagram)
        closed <- atomically (readTVar (utClosed t))
        gone <- socketGone (utSocket t)
        if closed || gone
            then atomically (writeTQueue (utDelivery t) BS.empty)
            else do
                case r of
                    Right dg | not (BS.null dg) -> handleDatagram t dg
                    Right _ -> pure ()
                    Left (_ :: SomeException) -> pure ()
                loop

-- | True once the socket has been closed (the network library sets its
-- descriptor to -1).
socketGone :: NS.Socket -> IO Bool
socketGone sock = (< 0) <$> NS.withFdSocket sock pure

handleDatagram :: UDPTransport -> ByteString -> IO ()
handleDatagram t dg
    | BS.length dg < 4                        = pure ()
    | BS.length dg == 5 && BS.index dg 4 == 1 = handleAck t dg
    | otherwise                                = handleData t dg

handleAck :: UDPTransport -> ByteString -> IO ()
handleAck t dg = atomically $ do
    let seq_ = decodeSeq (BS.take 4 dg)
    m <- readTVar (utAcks t)
    case Map.lookup seq_ m of
        Just sig -> putTMVar sig () >> writeTVar (utAcks t) (Map.delete seq_ m)
        Nothing  -> pure ()

maxRecvBuf :: Int
maxRecvBuf = 256

handleData :: UDPTransport -> ByteString -> IO ()
handleData t dg = do
    let seq_ = decodeSeq (BS.take 4 dg)
    NSB.sendAll (utSocket t) (BS.take 4 dg <> BS.singleton 0x01)
        `catch` \(_ :: SomeException) -> pure ()
    atomically $ do
        next <- readTVar (utRecvNext t)
        buf  <- readTVar (utRecvBuf t)
        -- Drop datagrams whose sequence number is more than 256 ahead of next expected.
        -- Drop datagrams if the receive buffer is already at capacity.
        let tooFarAhead = seq_ > next + fromIntegral maxRecvBuf
            bufFull     = Map.size buf >= maxRecvBuf
        if tooFarAhead || bufFull
            then pure ()
            else do
                writeTVar (utRecvBuf t) (Map.insert seq_ (BS.drop 4 dg) buf)
                deliverInOrder t

deliverInOrder :: UDPTransport -> STM ()
deliverInOrder t = do
    next <- readTVar (utRecvNext t)
    buf  <- readTVar (utRecvBuf t)
    case Map.lookup next buf of
        Nothing      -> pure ()
        Just payload -> do
            writeTQueue (utDelivery t) payload
            writeTVar (utRecvBuf t) (Map.delete next buf)
            writeTVar (utRecvNext t) (next + 1)
            deliverInOrder t

-- thRecv: exact-byte reads over the delivery queue -----------------------

udpRecv :: UDPTransport -> Int -> IO ByteString
udpRecv t n = modifyMVar (utReadBuf t) $ \buf ->
    if BS.length buf >= n
        then pure (BS.drop n buf, BS.take n buf)
        else go (BS.length buf) [buf]
  where
    go have acc
        | have >= n = let full = BS.concat (reverse acc)
                      in pure (BS.drop n full, BS.take n full)
        | otherwise = do
            chunk <- atomically (readTQueue (utDelivery t))
            if BS.null chunk
                then let full = BS.concat (reverse acc) in pure (BS.empty, full)
                else go (have + BS.length chunk) (chunk : acc)

-- Close ------------------------------------------------------------------

udpClose :: UDPTransport -> IO ()
udpClose t = do
    atomically $ writeTVar (utClosed t) True
    NS.close (utSocket t) `catch` \(_ :: SomeException) -> pure ()

-- Sequence number encoding (big-endian Word32) ---------------------------

encodeSeq :: Word32 -> ByteString
encodeSeq w = BS.pack
    [ fromIntegral (w `div` 0x1000000), fromIntegral ((w `div` 0x10000) `mod` 0x100)
    , fromIntegral ((w `div` 0x100) `mod` 0x100), fromIntegral (w `mod` 0x100) ]

decodeSeq :: ByteString -> Word32
decodeSeq bs = fromIntegral (BS.index bs 0) * 0x1000000
    + fromIntegral (BS.index bs 1) * 0x10000
    + fromIntegral (BS.index bs 2) * 0x100
    + fromIntegral (BS.index bs 3)
