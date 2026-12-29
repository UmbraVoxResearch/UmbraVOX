-- SPDX-License-Identifier: Apache-2.0
-- | Joining through two relays (doc/recovery/TWO-RELAYS.md):
--
-- > us -> first relay -> second relay -> the parked contact
--
-- The first relay learns our address and the second relay, never the
-- rendezvous id; the second learns the id and the first relay, never our
-- address.  There is no fall back: every failure is returned, and the caller
-- decides with the user what happens next.
module UmbraVox.Network.LiveRelay.TwoRelay
    ( TwoRelayError(..)
    , relayJoinTwo
    , relayJoinTwoTimeoutUs
    , extendTargetOf
    , numericAddress
    , sameRelay
    ) where

import Control.Exception (bracketOnError)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import System.Timeout (timeout)

import UmbraVox.Identity.HostClass (parseIPv4, parseIPv6)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.DialBack (unmapAddress)
import UmbraVox.Network.LiveRelay.Circuit (circuitOf)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.ProxyState (allowProxy)
import UmbraVox.Network.TransportClass (AnyTransport)
import UmbraVox.Protocol.Encoding (renderHostPort)

-- | Why a join through two relays failed.
data TwoRelayError
    = TwoSameRelay           -- ^ both entries are one relay
    | TwoBadRequest          -- ^ the second relay has no numeric address, or bad ids
    | TwoFirst RelayError    -- ^ the first relay; 'RefuseVersion': it speaks another version
    | TwoNoCircuit           -- ^ the first relay could not open to the second
    | TwoSecond RelayError   -- ^ the second relay, through the first
    | TwoTimedOut
    deriving stock (Eq, Show)

-- | Bound on the whole dial; a proxy's allowance comes on top.
relayJoinTwoTimeoutUs :: Int
relayJoinTwoTimeoutUs = 45 * 1000000

-- | The EXTEND for an entry; 'Nothing' for a name or a port out of range.
extendTargetOf :: RelayEntry -> Maybe ExtendTarget
extendTargetOf entry
    | rePort entry < 1 || rePort entry > 65535 = Nothing
    | otherwise = fmap target (numericAddress (reHost entry))
  where
    target a = ExtendTarget a (fromIntegral (rePort entry)) (reKey entry)

-- | The bytes of an IP literal; 'Nothing' for a name.
numericAddress :: String -> Maybe ByteString
numericAddress host = case (parseIPv4 host, parseIPv6 host) of
    (Just octets, _) -> Just (BS.pack (map fromIntegral octets))
    (_, Just groups) -> Just (unmapAddress (BS.pack (concatMap split groups)))
    _ -> Nothing
  where
    split g = [fromIntegral (g `shiftR` 8), fromIntegral g]

sameRelay :: RelayEntry -> RelayEntry -> Bool
sameRelay a b = reKey a == reKey b || (reHost a, rePort a) == (reHost b, rePort b)

validIds :: [ByteString] -> Bool
validIds ids = decodeRelayMsg (encodeRelayMsg (Connect ids)) == Just (Connect ids)
    && all ((== ridLen) . BS.length) ids

-- | Join the first of 1 to 'connectMax' ids parked at @second@, through
-- @first@.  Keys are fresh for both sessions.  Closing the result, or its end,
-- closes the connection to the first relay.
relayJoinTwo :: RelayEntry -> RelayEntry -> [ByteString] -> IO (Either TwoRelayError AnyTransport)
relayJoinTwo first second ids
    | sameRelay first second = pure (Left TwoSameRelay)
    | otherwise = case extendTargetOf second of
        Just target | validIds ids -> do
            limit <- allowProxy relayJoinTwoTimeoutUs
            maybe (Left TwoTimedOut) id <$> timeout limit (dialBoth first second target ids)
        _ -> pure (Left TwoBadRequest)

dialBoth :: RelayEntry -> RelayEntry -> ExtendTarget -> [ByteString]
         -> IO (Either TwoRelayError AnyTransport)
dialBoth first second target ids = openFresh first >>= \case
    Left e -> pure (Left (TwoFirst e))
    Right outer -> closingOnFailure outer (throughFirst first second target ids outer)

-- | The channel stays open only for a 'Right'.
closingOnFailure :: Channel -> IO (Either e a) -> IO (Either e a)
closingOnFailure ch act = bracketOnError (pure ch) closeChannel $ \_ -> act >>= \case
    Left e -> closeChannel ch >> pure (Left e)
    Right a -> pure (Right a)

throughFirst :: RelayEntry -> RelayEntry -> ExtendTarget -> [ByteString] -> Channel
             -> IO (Either TwoRelayError AnyTransport)
throughFirst first second target ids outer = do
    sent <- sendFirstMsg outer (Extend target)
    answer <- if sent then recvMsg outer else pure Nothing
    case answer of
        Just Extended -> do
            circuit <- circuitOf outer (label first)
            fresh <- genNodeIdentity
            relaySecure second (niSecret fresh, niPublic fresh) circuit >>= \case
                Left e -> pure (Left (TwoSecond e))
                Right inner -> closingOnFailure inner (joinSecond first inner ids)
        Just (Refused RefuseUnavailable) -> pure (Left TwoNoCircuit)
        Just (Refused why) -> pure (Left (TwoFirst (RelayRefusedWith why)))
        _ -> pure (Left (TwoFirst RelayProtocolError))

joinSecond :: RelayEntry -> Channel -> [ByteString] -> IO (Either TwoRelayError AnyTransport)
joinSecond first inner ids = do
    sent <- sendFirstMsg inner (Connect ids)
    answer <- if sent then recvMsg inner else pure Nothing
    case answer of
        Just Connected -> Right <$> circuitOf inner (label first)
        Just (Refused why) -> pure (Left (TwoSecond (RelayRefusedWith why)))
        _ -> pure (Left (TwoSecond RelayProtocolError))

-- | Starts with @relay:@, which relay-only mode depends on.
label :: RelayEntry -> String
label entry = "relay:" ++ renderHostPort (reHost entry) (rePort entry)
