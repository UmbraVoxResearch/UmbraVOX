-- SPDX-License-Identifier: Apache-2.0
-- | One side of an open relay circuit as an ordinary transport.
module UmbraVox.Network.LiveRelay.Circuit
    ( RelayCircuit
    , circuitOf
    ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)

import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..))

-- | One side of an open circuit.  'thSend' splits into DATA frames;
-- 'thRecv' returns exactly the bytes asked for, fewer only at the end of
-- the circuit (any non-DATA message also ends it).
data RelayCircuit = RelayCircuit
    { rcChannel :: !Channel
    , rcBuffer  :: !(IORef ByteString)
    , rcRecv    :: !(MVar ())
    , rcLabel   :: !String
    }

-- | The circuit over a joined channel.  The label starts with @relay:@:
-- relay-only mode depends on it.
circuitOf :: Channel -> String -> IO AnyTransport
circuitOf ch lbl = do
    buf <- newIORef BS.empty
    lock <- newMVar ()
    pure (AnyTransport (RelayCircuit ch buf lock lbl))

instance TransportHandle RelayCircuit where
    thSend rc bytes = mapM_ sendChunk (chunks bytes)
      where
        sendChunk c = do
            ok <- sendMsg (rcChannel rc) (Data c)
            if ok then pure () else ioError (userError "relay circuit closed")
        chunks b
            | BS.null b = []
            | otherwise = let (h, t) = BS.splitAt maxDataChunk b in h : chunks t
    -- Exactly @n@ bytes unless the circuit ends first, like the TCP
    -- transport's 'recv', on which the handshake and session framing rely.
    thRecv rc n = withMVar (rcRecv rc) $ \() -> go (max 0 n) []
      where
        go 0 acc = pure (BS.concat (reverse acc))
        go remaining acc = do
            buf <- readIORef (rcBuffer rc)
            if not (BS.null buf)
                then do
                    let (h, t) = BS.splitAt remaining buf
                    writeIORef (rcBuffer rc) t
                    go (remaining - BS.length h) (h : acc)
                else do
                    m <- recvMsg (rcChannel rc)
                    case m of
                        Just (Data bs) -> writeIORef (rcBuffer rc) bs >> go remaining acc
                        _ -> do
                            closeChannel (rcChannel rc)
                            pure (BS.concat (reverse acc))
    thClose rc = closeChannel (rcChannel rc)
    -- From another thread: end the circuit for a thread blocked in
    -- 'thRecv' (it returns what it has); that thread still closes it.
    thShutdown rc = shutdownChannel (rcChannel rc)
    thInfo = rcLabel
