-- SPDX-License-Identifier: Apache-2.0
-- | 'closeChannel' returns while another thread's send is blocked by a peer
-- that does not read.
module Test.Network.RelayClose (runTests) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay, yield)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar, readMVar)
import Control.Exception
    (AsyncException(..), SomeException, finally, fromException, try)
import Control.Monad (unless, void, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.Conc (BlockReason(..), ThreadStatus(..), threadStatus)
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise
    (NoiseState(..), noiseHandshakeInitiatorWhy, noiseHandshakeResponder)
import UmbraVox.Network.Transport
    (TCPTransport, accept, closeListener, connectWithTimeoutUs, listenOn)
import UmbraVox.Network.TransportClass
    (AnyTransport(..), TransportHandle(..), anyClose)

runTests :: IO Bool
runTests = and <$> sequence
    [ testBlockedSend, testSendFinishes, testKilledWhileWaiting, testBlockedSocket ]

-- | Generous bound: a hang is a failure, never a wait.
stepUs :: Int
stepUs = 10 * 1000000

-- | A transport whose send blocks until the gate is opened: with 'True' the
-- bytes go out, with 'False' (a shutdown) the send fails.
data Stuck = Stuck
    { stEntered :: !(MVar ())
    , stGate    :: !(MVar Bool)
    , stSent    :: !(IORef Int)   -- ^ bytes that went out
    , stShuts   :: !(IORef Int)
    , stCloses  :: !(IORef Int)
    }

instance TransportHandle Stuck where
    thSend st bytes = do
        void (tryPutMVar (stEntered st) ())
        out <- readMVar (stGate st)
        unless out (ioError (userError "shut down"))
        atomicModifyIORef' (stSent st) (\n -> (n + BS.length bytes, ()))
    thRecv _ _ = pure BS.empty
    thClose st = bump (stCloses st)
    thShutdown st = do
        bump (stShuts st)
        void (tryPutMVar (stGate st) False)
    thInfo _ = "stuck"

bump :: IORef Int -> IO ()
bump r = atomicModifyIORef' r (\n -> (n + 1, ()))

-- | A channel whose sender of a 100-byte DATA stands in the transport.
stuckChannel :: IO (Stuck, Channel, MVar Bool)
stuckChannel = do
    st <- Stuck <$> newEmptyMVar <*> newEmptyMVar <*> newIORef 0 <*> newIORef 0 <*> newIORef 0
    let zero = BS.replicate 32 0
    ch <- newChannel (AnyTransport st) (NoiseState zero zero 0 0 zero) zero
    sent <- newEmptyMVar
    _ <- forkIO (sendMsg ch (Data (BS.replicate 100 7)) >>= putMVar sent)
    _ <- timeout stepUs (takeMVar (stEntered st))
    pure (st, ch, sent)

-- | (send result, bytes out, shutdowns, closes)
outcome :: Stuck -> MVar Bool -> IO (Maybe Bool, Int, Int, Int)
outcome st sent = (,,,) <$> timeout stepUs (takeMVar sent) <*> readIORef (stSent st)
    <*> readIORef (stShuts st) <*> readIORef (stCloses st)

testBlockedSend :: IO Bool
testBlockedSend = do
    (st, ch, sent) <- stuckChannel
    closed <- timeout stepUs (closeChannel ch)
    got <- outcome st sent
    a <- assertEq "close returns" (Just ()) closed
    b <- assertEq "the blocked send fails; one shutdown, one close" (Just False, 0, 1, 1) got
    pure (a && b)

-- | Wait until @tid@ stands on an MVar: the closer waiting for the lock.
waitBlocked :: ThreadId -> IO ()
waitBlocked tid = threadStatus tid >>= \case
    ThreadBlocked BlockedOnMVar -> pure ()
    _ -> yield >> waitBlocked tid

startClose :: Channel -> IO (ThreadId, MVar (Either SomeException ()))
startClose ch = do
    ended <- newEmptyMVar
    closer <- forkIO (try (closeChannel ch) >>= putMVar ended)
    _ <- timeout stepUs (waitBlocked closer)
    pure (closer, ended)

-- | The send finishes within the grace: whole, and no shutdown.
testSendFinishes :: IO Bool
testSendFinishes = do
    (st, ch, sent) <- stuckChannel
    (_, ended) <- startClose ch
    _ <- tryPutMVar (stGate st) True
    _ <- timeout stepUs (takeMVar ended)
    got <- outcome st sent
    -- length prefix, tag byte, payload, authentication tag
    assertEq "delivered whole, then closed once" (Just True, 4 + 101 + 16, 0, 1) got

testKilledWhileWaiting :: IO Bool
testKilledWhileWaiting = do
    (st, ch, sent) <- stuckChannel
    (closer, ended) <- startClose ch
    killThread closer
    r <- timeout stepUs (takeMVar ended)
    got <- outcome st sent
    a <- assertEq "the exception goes on" (Just (Just ThreadKilled))
        (fmap (either fromException (const Nothing)) r)
    b <- assertEq "shut down and closed once" (Just False, 0, 1, 1) got
    pure (a && b)

-- | The same over TCP: the writer fills the socket buffers until it stands.
testBlockedSocket :: IO Bool
testBlockedSocket = do
    listener <- listenOn 19549
    accepted <- newEmptyMVar
    _ <- forkIO (accept listener >>= putMVar accepted)
    cli <- connectWithTimeoutUs stepUs "127.0.0.1" 19549
    mSrv <- timeout stepUs (takeMVar accepted)
    closeListener listener
    case mSrv of
        Nothing -> assertEq "TCP pair" True False
        Just srv -> stalledWriter srv cli
            `finally` mapM_ quietClose [AnyTransport srv, AnyTransport cli]

quietClose :: AnyTransport -> IO ()
quietClose t = void (try (anyClose t) :: IO (Either SomeException ()))

-- | @cli@ completes the handshake and never reads again.
stalledWriter :: TCPTransport -> TCPTransport -> IO Bool
stalledWriter srv cli = do
    server <- genNodeIdentity
    client <- genNodeIdentity
    ready <- newEmptyMVar
    _ <- forkIO (noiseHandshakeResponder (niSecret server) (niPublic server) (AnyTransport srv)
                    >>= putMVar ready)
    _ <- noiseHandshakeInitiatorWhy (niSecret client) (niPublic client) (niPublic server)
            (const (pure True)) (AnyTransport cli)
    timeout stepUs (takeMVar ready) >>= \case
        Just (Just (ns, peer)) -> closeUnderWriter =<< newChannel (AnyTransport srv) ns peer
        _ -> assertEq "handshake" True False

closeUnderWriter :: Channel -> IO Bool
closeUnderWriter ch = do
    count <- newIORef (0 :: Int)
    done <- newEmptyMVar
    _ <- forkIO (writeUntilFailed ch count >>= putMVar done)
    stood <- timeout (3 * stepUs) (waitStanding count (-1))
    closed <- timeout stepUs (closeChannel ch)
    -- Frees the writer if the close did not.
    when (closed /= Just ()) (shutdownChannel ch)
    ended <- timeout stepUs (takeMVar done)
    assertEq "the writer stands, close returns, the writer ends"
        (Just (), Just (), Just ()) (stood, closed, ended)

writeUntilFailed :: Channel -> IORef Int -> IO ()
writeUntilFailed ch count = do
    ok <- sendMsg ch (Data (BS.replicate maxDataChunk 0))
    when ok $ do
        atomicModifyIORef' count (\n -> (n + 1, ()))
        writeUntilFailed ch count

-- | Return once no frame went out for a whole second: the sign that the
-- writer stands.  Nothing else tells.
waitStanding :: IORef Int -> Int -> IO ()
waitStanding count before = do
    threadDelay 1000000
    n <- readIORef count
    if n == before && n > 0 then pure () else waitStanding count n
