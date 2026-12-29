-- SPDX-License-Identifier: Apache-2.0
-- | What the first of two relays needs for EXTEND: which addresses it dials,
-- how many circuits it holds, and the dial itself
-- (doc/recovery/TWO-RELAYS.md).  The serving is in
-- "UmbraVox.Network.LiveRelay.Server".
module UmbraVox.Network.LiveRelay.Extend
    ( -- * Which targets
      ExtendRule
    , defaultExtendRule
    , allowedTarget
      -- * Counting
    , Slots
    , noSlots
    , slotsTaken
    , takeSlots
    , releaseSlots
      -- * Dialling
    , DialHooks(..)
    , withUndo
    , dialTransit
    ) where

import Control.Exception (bracket, mask_)
import Control.Monad (join, void)
import Data.ByteString (ByteString)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Network.DHT.Netgroup (netgroupOfAddress)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.DialBack (rawHost, userPortOk)
import UmbraVox.Network.LiveRelay.Places (publishSource)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Reach (publicAddress)
import UmbraVox.Network.Noise (noiseHandshakeInitiatorWhyWith)
import UmbraVox.Network.Transport (connectWithTimeoutUs)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyRefuse, anyShutdown)

-- | This computer's own addresses, then the address asked for.
type ExtendRule = [ByteString] -> ByteString -> Bool

-- | Public unicast, and not in a network of this computer's own.
defaultExtendRule :: ExtendRule
defaultExtendRule own address =
    publicAddress address && netgroupOfAddress address `notElem` map netgroupOfAddress own

-- | The port and the key are checked whatever the address rule says.
allowedTarget :: ExtendRule -> ByteString -> [ByteString] -> ExtendTarget -> Bool
allowedTarget rule ownKey own target =
    etKey target /= ownKey
        && (port == 443 || userPortOk port)
        && rule own (etAddress target)
  where
    port = fromIntegral (etPort target)

-- | Places taken, in all and by key; a key without places is not kept.
data Slots = Slots !Int !(Map.Map ByteString Int)

noSlots :: Slots
noSlots = Slots 0 Map.empty

slotsTaken :: Slots -> Int
slotsTaken (Slots n _) = n

-- | One place under every key, each with its own most.
takeSlots :: Int -> [(ByteString, Int)] -> Slots -> Maybe Slots
takeSlots total keys (Slots n held)
    | n < total && all room keys =
        Just (Slots (n + 1) (foldr (\(k, _) -> Map.insertWith (+) k 1) held keys))
    | otherwise = Nothing
  where
    room (k, most) = Map.findWithDefault 0 k held < most

releaseSlots :: [ByteString] -> Slots -> Slots
releaseSlots keys (Slots n held) = Slots (n - 1) (foldr (Map.update fewer) held keys)
  where
    fewer c = if c > 1 then Just (c - 1) else Nothing

-- | What the relay does for one outgoing connection.  Each hook that takes
-- something returns how to give it back.
data DialHooks c = DialHooks
    { dhPlace    :: String -> IO (Maybe (IO ()))
    , dhMeter    :: AnyTransport -> AnyTransport
    , dhRegister :: IO () -> IO (Maybe (c, IO ()))  -- ^ given how to shut it down
    }

-- | Run @act@, then undo what it noted, newest first, also when it was cut off.
withUndo :: (IORef (IO ()) -> IO a) -> IO a
withUndo = bracket (newIORef (pure ())) (join . readIORef)

later :: IORef (IO ()) -> IO () -> IO ()
later undo x = modifyIORef' undo (\older -> void (trySync x) >> older)

-- | Connect to exactly the address given, prove the named key with a fresh one
-- of ours and ask for TRANSIT.  Nothing the client chose is sent before the
-- other side proved that key.  Call under a time limit; 'Nothing' when
-- anything said no.
dialTransit :: DialHooks c -> IORef (IO ()) -> ExtendTarget -> IO (Maybe (Channel, c))
dialTransit hooks undo target = do
    let host = rawHost (etAddress target)
    placed <- mask_ $ do
        taken <- dhPlace hooks ("out " ++ publishSource (host ++ ":0"))
        mapM_ (later undo) taken
        pure (not (null taken))
    if not placed then pure Nothing else do
        t <- mask_ $ do
            tcp <- connectWithTimeoutUs connectUs host (fromIntegral (etPort target))
            let t = dhMeter hooks (AnyTransport tcp)
            later undo (anyRefuse t)
            pure t
        entry <- mask_ $ do
            entered <- dhRegister hooks (anyShutdown t)
            mapM_ (later undo . snd) entered
            pure entered
        maybe (pure Nothing) (askTransit undo target t . fst) entry
  where
    connectUs = 8 * 1000000

askTransit :: IORef (IO ()) -> ExtendTarget -> AnyTransport -> c -> IO (Maybe (Channel, c))
askTransit undo target t conn = do
    fresh <- genNodeIdentity
    hs <- noiseHandshakeInitiatorWhyWith relayPrologue (niSecret fresh) (niPublic fresh)
        (etKey target) (pure . constantEq (etKey target)) t
    case hs of
        Left _ -> pure Nothing
        Right ns -> do
            ch <- mask_ $ do
                ch <- newChannel t ns
                later undo (closeChannel ch)
                pure ch
            sent <- sendFirstMsg ch Transit
            answer <- if sent then recvMsg ch else pure Nothing
            pure (if answer == Just TransitOk then Just (ch, conn) else Nothing)
