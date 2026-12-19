-- SPDX-License-Identifier: Apache-2.0
-- | A learned address: the address others see this client at, so that a
-- card's owner who set no advertised endpoint can still publish one under
-- the card (owner amendment MVP-S05/S06, work order WF-08, review R03;
-- doc/recovery/CONTACT-CARD.md section 3; NODE-EXCHANGE.md section 3).
--
-- Three steps, in this order:
--
-- 1. __Observe.__ Ask up to 'observersPerRound' DHT peers of the routing
--    table (Noise IK sessions) with @ObservedAddr@; each answers with the
--    address it saw the request come from ('UmbraVox.Network.DHT.RPC').
--    A peer learns nothing from the request it did not already see.
-- 2. __Refuse what must not be published__ ('publicObservedHost'): any
--    address but a global unicast one.  A peer on the same network sees a
--    private or loopback address, and a liar may name anything; a private
--    address is never published to the DHT.
-- 3. __Verify__ with the probe the caller supplies: a dial of the address,
--    on the port this client listens on, through a handshake pinned to the
--    user's own identity ('UmbraVox.TUI.RuntimeNetwork.probeOwnListener',
-- 'UmbraVox.Protocol.Handshake.handshakeProbe').  Only the user's own
--    listener completes it, so an address a liar named fails here whatever
--    it answered, and a stale address (the network moved) fails too.
--
-- What the verification does not show: that the Internet can reach the
-- address.  The probe comes from the same host, so a firewall that admits
-- this host's own connections and refuses others' (a host firewall, a
-- provider) lets an address through that a holder cannot dial; the
-- holder's dial then fails as any address that does not answer, and the
-- holder falls back to the card's addresses and the relays.  Behind a NAT
-- without a port forward the probe normally fails (nothing answers at the
-- public address), and nothing is learned.  Reachability from outside is
-- not claimed.
module UmbraVox.Network.AddressLearn
    ( LearnInputs(..)
    , observersPerRound
    , learnAddress
    , observersOf
    , askObservedAddress
    , publicObservedHost
    ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (readIORef)
import Data.Maybe (isJust)
import Data.Word (Word8)

import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.NodeExchange (isDialable, randomSample)
import UmbraVox.Network.DHT.RPC
    ( decodeObservedAddr, observedAddrV4, observedAddrV6 )
import UmbraVox.Network.DHT.Transport (observedAddrHost)
import UmbraVox.Network.DHT.Types (DHTMessage(..), DHTNode(..), KBucket(..), NodeId(..))
import UmbraVox.Network.DHT.RoutingTable (RoutingTable(..))

-- | What one round needs besides the peers.
data LearnInputs = LearnInputs
    { liSelfId        :: !NodeId  -- ^ our DHT node id (the request's sender)
    , liPort          :: !Int     -- ^ the chat listener's port
    , liAllowLoopback :: !Bool    -- ^ a loopback observation is a candidate (tests)
    }

-- | Peers asked in one round.
observersPerRound :: Int
observersPerRound = 3

-- | Ask one peer what address it sees us at: 'Just' the address when the
-- peer answers as itself with a well-formed one, 'Nothing' otherwise (no
-- answer, another sender, a malformed address).
askObservedAddress :: NodeId -> SendRPC -> DHTNode -> IO (Maybe ByteString)
askObservedAddress self send peer = do
    r <- try (send peer (ObservedAddr self)) :: IO (Either SomeException (Maybe DHTMessage))
    pure $ case r of
        Right (Just (ObservedAddrReply sender addr))
            | sender == dhtNodeId peer, isJust (decodeObservedAddr addr) -> Just addr
        _ -> Nothing

-- | The peers to ask: up to 'observersPerRound' dialable nodes of the
-- routing table at random, never ourselves.
observersOf :: DHTState -> IO [DHTNode]
observersOf st = do
    buckets <- readIORef (rtBuckets (dhRoutingTable st))
    known <- filterM isDialable
        [n | b <- buckets, n <- kbEntries b, dhtNodeId n /= dhSelfId st]
    randomSample observersPerRound known

-- | One round: for each observer in turn, its answer (when publishable)
-- is verified with @probe@; the first address that passes is the result.
-- 'Left' says why nothing was: no peer to ask, no publishable answer, or
-- every probe failed (the first failure's reason).
learnAddress
    :: LearnInputs
    -> [DHTNode]
    -> SendRPC
    -> (InvEndpoint -> IO (Either String ()))  -- ^ the probe of one candidate
    -> IO (Either String InvEndpoint)
learnAddress inputs observers send probe = go observers "no DHT peer to ask"
  where
    go [] why = pure (Left why)
    go (peer : rest) _ = do
        mAddr <- askObservedAddress (liSelfId inputs) send peer
        case mAddr >>= publicObservedHost (liAllowLoopback inputs) of
            Nothing -> go rest "no publishable address was observed"
            Just host -> do
                let ep = InvEndpoint host (fromIntegral (liPort inputs))
                r <- probe ep
                case r of
                    Right () -> pure (Right ep)
                    Left why -> go rest ("the address did not verify: " ++ why)

-- | The host an observed address names, when it may be published: a
-- global unicast address (loopback only where @allowLoopback@, for tests).
-- Refused: loopback, private, link-local, shared (CGNAT), documentation,
-- multicast and reserved IPv4 ranges; the unspecified, loopback,
-- unique-local and link-local IPv6 ranges, and an IPv4-mapped address
-- (judged by its IPv4 rules would be publishable twice over).
publicObservedHost :: Bool -> ByteString -> Maybe String
publicObservedHost allowLoopback bs = do
    (family, raw) <- decodeObservedAddr bs
    host <- observedAddrHost bs
    ok <- case family of
        f | f == observedAddrV4 -> pure (globalV4 allowLoopback (BS.unpack raw))
          | f == observedAddrV6 -> pure (globalV6 allowLoopback (BS.unpack raw))
          | otherwise -> pure False
    if ok then pure host else Nothing

-- | An IPv4 address that may be published: not 0/8, 10/8, 127/8 (unless
-- allowed), 100.64/10, 169.254/16, 172.16/12, 192.0.0/24, 192.0.2/24,
-- 192.168/16, 198.18/15, 198.51.100/24, 203.0.113/24, 224/3 (multicast and
-- reserved) or 255.255.255.255.
globalV4 :: Bool -> [Word8] -> Bool
globalV4 allowLoopback [a, b, c, _]
    | a == 127 = allowLoopback
    | a == 0 = False
    | otherwise = not (a == 10 || (a == 100 && b >= 64 && b <= 127) || (a == 169 && b == 254)
            || (a == 172 && b >= 16 && b <= 31) || (a == 192 && b == 0 && (c == 0 || c == 2))
            || (a == 192 && b == 168) || (a == 198 && (b == 18 || b == 19))
            || (a == 198 && b == 51 && c == 100) || (a == 203 && b == 0 && c == 113)
            || a >= 224)
globalV4 _ _ = False

-- | An IPv6 address that may be published: not the unspecified address,
-- loopback (unless allowed), an IPv4-mapped address, unique-local
-- (fc00::/7), link-local (fe80::/10), documentation (2001:db8::/32) or
-- multicast (ff00::/8).
globalV6 :: Bool -> [Word8] -> Bool
globalV6 allowLoopback ws@[a, b, c, d, _, _, _, _, _, _, k, l, _, _, _, p]
    | all (== 0) (take 15 ws) && p <= 1 = allowLoopback  -- :: and ::1
    | take 10 ws == replicate 10 0 && [k, l] == [0xff, 0xff] = False
    | otherwise = not ((a .&. 0xfe) == 0xfc || (a == 0xfe && (b .&. 0xc0) == 0x80)
            || [a, b, c, d] == [0x20, 0x01, 0x0d, 0xb8] || a == 0xff)
globalV6 _ _ = False
