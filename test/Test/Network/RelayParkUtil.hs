-- SPDX-License-Identifier: Apache-2.0
-- | A parked client for the relay tests.
module Test.Network.RelayParkUtil
    ( Held(..)
    , testTiming
    , padded
    , parkAt
    , parkAs
    , unparkAt
    , nextIncoming
    , acceptNext
    , meet
    , stepUs
    , waitFor
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, readMVar, tryPutMVar)
import Control.Monad (replicateM, void)
import qualified Data.ByteString as BS
import System.Timeout (timeout)

import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.TransportClass (AnyTransport)

-- | Bound for each step: a hang is a failure, never a wait.
stepUs :: Int
stepUs = 20 * 1000000

data Held = Held
    { pdPark     :: !Park
    , pdIncoming :: !(Chan (BS.ByteString, BS.ByteString))
    , pdHelpers  :: !(Chan [HelperEntry])
    , pdEnded    :: !(MVar RelayError)
    }

testTiming :: ParkTiming
testTiming = defaultParkTiming

-- | @ids@ filled up with random ones to the next multiple of 16.
padded :: [BS.ByteString] -> IO [BS.ByteString]
padded ids = (ids ++) <$> replicateM short (randomBytes 32)
  where
    short = (parkStep - length ids `mod` parkStep) `mod` parkStep

-- | Park under @ids@ with a fresh key; returns once the list holds.
parkAt :: RelayEntry -> [BS.ByteString] -> IO (Either RelayError Held)
parkAt entry ids = do
    k <- genNodeIdentity
    padded ids >>= parkAs entry (niSecret k, niPublic k)

-- | 'parkAt' with the given keys and the exact list.
parkAs :: RelayEntry -> (BS.ByteString, BS.ByteString) -> [BS.ByteString]
       -> IO (Either RelayError Held)
parkAs entry keys ids = openPark entry keys ids >>= \case
    Left e -> pure (Left e)
    Right park -> do
        incoming <- newChan
        helpers <- newChan
        ended <- newEmptyMVar
        answer <- newEmptyMVar
        let events = ParkEvents
                { peParked = void (tryPutMVar answer Nothing)
                , peIncoming = curry (writeChan incoming)
                , peHelpers = writeChan helpers }
        _ <- forkIO $ do
            why <- runPark park testTiming events
            void (tryPutMVar answer (Just why))
            putMVar ended why
        timeout stepUs (readMVar answer) >>= \case
            Just Nothing -> pure (Right (Held park incoming helpers ended))
            Just (Just why) -> pure (Left why)
            Nothing -> do
                stopPark park
                pure (Left (RelayUnreachable "no PARKED"))

-- | Stop and wait for the end.
unparkAt :: Held -> IO ()
unparkAt p = do
    stopPark (pdPark p)
    void (timeout stepUs (takeMVar (pdEnded p)))

nextIncoming :: Held -> IO (Maybe (BS.ByteString, BS.ByteString))
nextIncoming p = timeout stepUs (readChan (pdIncoming p))

acceptNext :: RelayEntry -> Held -> IO (Either RelayError AnyTransport)
acceptNext entry p = nextIncoming p >>= \case
    Nothing -> pure (Left (RelayUnreachable "no INCOMING"))
    Just (_, token) -> relayAccept entry token

-- | Join @ids@ and accept at @p@: (joiner, acceptor).
meet :: RelayEntry -> Held -> [BS.ByteString] -> IO (Either RelayError (AnyTransport, AnyTransport))
meet entry p ids = do
    accepted <- newEmptyMVar
    _ <- forkIO (acceptNext entry p >>= putMVar accepted)
    joined <- relayJoin entry ids
    case joined of
        Left e -> pure (Left e)
        Right j -> maybe (Left (RelayUnreachable "no accept")) (fmap ((,) j))
            <$> timeout stepUs (takeMVar accepted)

-- | Poll an observed state until it holds; 'False' after 'stepUs'.
waitFor :: IO Bool -> IO Bool
waitFor cond = maybe False (const True) <$> timeout stepUs go
  where
    go = cond >>= \ok -> if ok then pure () else threadDelay 5000 >> go
