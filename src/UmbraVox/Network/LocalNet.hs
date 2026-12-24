-- SPDX-License-Identifier: Apache-2.0
-- | The local network in use (L22-17, D02-B): which interface Find Nearby
-- would send on, its subnet and its gateway's hardware address.  Pure
-- parsers over the kernel's own files, with thin IO behind a record so
-- that a suite can give any network.  All addresses are IPv4 numbers in
-- reading order (10.0.0.1 is 0x0A000001).
module UmbraVox.Network.LocalNet
    ( NetInfo(..)
    , Network(..)
    , NetReader(..)
    , systemNetReader
    , LanState(..)
    , newLanState
    , detectNetwork
    , resolveNetwork
    , parseRoutes
    , gatewayMAC
    , inSubnet
    , subnetOf
    , showIPv4
    , parseIPv4
    , hostToNumber
    , numberToHost
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.Bits (complement, popCount, shiftL, shiftR, testBit, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isDigit, toLower)
import Data.IORef (IORef, newIORef)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import Data.Word (Word32, byteSwap32)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import Numeric (readHex)

-- | The recognised local network.  'niGateway' is 'Nothing' when no
-- complete ARP entry names the gateway.
data NetInfo = NetInfo
    { niInterface :: !String
    , niAddress   :: !Word32
    , niPrefix    :: !Int
    , niGateway   :: !(Maybe String)
    } deriving stock (Eq, Show)

data Network
    = NoNetwork
    | PointToPoint !String
    | LocalNet !NetInfo
    deriving stock (Eq, Show)

data NetReader = NetReader
    { nrAddress :: IO (Maybe Word32)   -- ^ our address toward the mDNS group
    , nrRoutes  :: IO String           -- ^ /proc/net/route
    , nrArp     :: IO String           -- ^ /proc/net/arp
    , nrFlags   :: String -> IO String -- ^ /sys/class/net/<if>/flags
    , nrProvoke :: Word32 -> Word32 -> IO ()
      -- ^ from our address, make the kernel resolve this gateway
    }

systemNetReader :: NetReader
systemNetReader = NetReader
    { nrAddress = systemAddress
    , nrRoutes = readText "/proc/net/route"
    , nrArp = readText "/proc/net/arp"
    , nrFlags = \ifName -> readText ("/sys/class/net/" ++ filter (/= '/') ifName ++ "/flags")
    , nrProvoke = provoke
    }

-- | One empty datagram to the gateway's discard port: the kernel has no ARP
-- entry for a gateway until something is sent to it.
provoke :: Word32 -> Word32 -> IO ()
provoke from gate = either (\(_ :: IOException) -> ()) id <$> try send
  where
    send = bracket (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \s -> do
        NS.bind s (NS.SockAddrInet 0 (numberToHost from))
        _ <- NSB.sendTo s BS.empty (NS.SockAddrInet 9 (numberToHost gate))
        pure ()

-- | A file's text; empty when it cannot be read (which recognises nothing).
readText :: FilePath -> IO String
readText path = either (\(_ :: IOException) -> "") C8.unpack <$> try (C8.readFile path)

-- | A UDP connect sends nothing; it only makes the kernel choose a source.
systemAddress :: IO (Maybe Word32)
systemAddress = either (\(_ :: IOException) -> Nothing) id <$> try ask
  where
    ask = bracket (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \s -> do
        NS.connect s (NS.SockAddrInet 5353 (NS.tupleToHostAddress (224, 0, 0, 251)))
        name <- NS.getSocketName s
        pure $ case name of
            NS.SockAddrInet _ h | h /= 0 -> Just (hostToNumber h)
            _ -> Nothing

-- | What the running client knows of the network (volatile).
data LanState = LanState
    { lanReader :: !(IORef NetReader)
    , lanView   :: !(IORef (Either String (Maybe NetInfo)))
      -- ^ why Find Nearby is off here, or the network it runs on
    , lanRun    :: !(IORef [String])
      -- ^ networks turned on in this run (also those without a gateway)
    }

newLanState :: IO LanState
newLanState = LanState <$> newIORef systemNetReader <*> newIORef (Right Nothing) <*> newIORef []

data Route = Route
    { rtIface :: !String
    , rtDest :: !Word32
    , rtGate :: !Word32
    , rtMetric :: !Int
    , rtMask :: !Word32
    }

-- | The up routes of /proc/net/route; lines that do not parse are ignored.
parseRoutes :: String -> [Route]
parseRoutes = mapMaybe (route . words) . drop 1 . lines
  where
    route (i : d : g : f : _ : _ : m : k : _) = do
        flags <- hexWord f
        metric <- decimal m
        dest <- address d
        gate <- address g
        mask <- address k
        if testBit flags 0 then Just (Route i dest gate metric mask) else Nothing
    route _ = Nothing
    address = fmap byteSwap32 . hexWord

hexWord :: String -> Maybe Word32
hexWord s = case readHex s of
    [(n, "")] | length s <= 8 -> Just n
    _ -> Nothing

decimal :: String -> Maybe Int
decimal s = if not (null s) && length s <= 9 && all isDigit s then Just (read s) else Nothing

covers :: Word32 -> Route -> Bool
covers a r = a .&. rtMask r == rtDest r

-- | Longest mask first, then lowest metric.
best :: [Route] -> [Route]
best = sortOn (\r -> (negate (popCount (rtMask r)), rtMetric r))

mdnsGroup :: Word32
mdnsGroup = 0xE00000FB

-- | The network the address is on: its link route gives the interface and
-- prefix.  Without one, the interface the group is routed by is looked at,
-- only to name a point-to-point link.
detectNetwork :: NetReader -> IO Network
detectNetwork reader = fst <$> detectWithGateway reader

-- | 'detectNetwork', and when the gateway has an address but no ARP entry
-- yet, ask for it and look again for at most about a second.
resolveNetwork :: NetReader -> IO Network
resolveNetwork reader = detectWithGateway reader >>= \found -> case found of
    (LocalNet n, Just gate) | niGateway n == Nothing -> do
        nrProvoke reader (niAddress n) gate
        again (10 :: Int)
    (net, _) -> pure net
  where
    again tries = do
        threadDelay 100000
        net <- detectNetwork reader
        case net of
            LocalNet n | niGateway n == Nothing, tries > 1 -> again (tries - 1)
            _ -> pure net

detectWithGateway :: NetReader -> IO (Network, Maybe Word32)
detectWithGateway reader = nrAddress reader >>= maybe (pure (NoNetwork, Nothing)) at
  where
    at addr = do
        routes <- parseRoutes <$> nrRoutes reader
        let links = best [ r | r <- routes, rtGate r == 0, rtMask r /= 0, rtMask r /= maxBound
                             , covers addr r ]
            via = map rtIface (links ++ best (filter (covers mdnsGroup) routes))
        case via of
            [] -> pure (NoNetwork, Nothing)
            (ifName : _) -> do
                p2p <- pointToPoint <$> nrFlags reader ifName
                case links of
                    _ | p2p -> pure (PointToPoint ifName, Nothing)
                    [] -> pure (NoNetwork, Nothing)
                    (link : _) -> do
                        arp <- nrArp reader
                        let gate = gatewayFor ifName routes
                        pure ( LocalNet (NetInfo ifName addr (popCount (rtMask link))
                                  (gate >>= gatewayMAC arp ifName))
                             , gate )

pointToPoint :: String -> Bool
pointToPoint text = case words text of
    ('0' : 'x' : h : more) : _ -> maybe False (\f -> f .&. 0x10 /= 0) (hexWord (h : more))
    _ -> False

-- | The gateway of this interface: its default route, else the widest one
-- (a VPN's two halves).
gatewayFor :: String -> [Route] -> Maybe Word32
gatewayFor ifName routes =
    case sortOn (\r -> (popCount (rtMask r), rtMetric r))
            [ r | r <- routes, rtIface r == ifName, rtGate r /= 0 ] of
        (r : _) -> Just (rtGate r)
        [] -> Nothing

-- | The complete ARP entry's hardware address for this gateway.
gatewayMAC :: String -> String -> Word32 -> Maybe String
gatewayMAC arp ifName gate =
    case [ map toLower mac
         | [ip, _, flags, mac, _, dev] <- map words (drop 1 (lines arp))
         , dev == ifName, parseIPv4 ip == Just gate, complete flags
         , mac /= "00:00:00:00:00:00" ] of
        (m : _) -> Just m
        [] -> Nothing
  where
    complete ('0' : 'x' : h) = maybe False (\f -> f .&. 0x2 /= 0) (hexWord h)
    complete _ = False

inSubnet :: NetInfo -> Word32 -> Bool
inSubnet n a = a .&. netmask (niPrefix n) == subnetOf n

subnetOf :: NetInfo -> Word32
subnetOf n = niAddress n .&. netmask (niPrefix n)

netmask :: Int -> Word32
netmask prefix = if prefix <= 0 then 0 else complement 0 `shiftL` (32 - min 32 prefix)

showIPv4 :: Word32 -> String
showIPv4 a = concatMap (\s -> show ((a `shiftR` s) .&. 0xff) ++ ".") [24, 16, 8]
    ++ show (a .&. 0xff)

parseIPv4 :: String -> Maybe Word32
parseIPv4 s = case map decimal (splitDots s) of
    [Just a, Just b, Just c, Just d] | all (<= 255) [a, b, c, d] ->
        Just (foldl (\acc n -> (acc `shiftL` 8) .|. fromIntegral n) 0 [a, b, c, d])
    _ -> Nothing
  where
    splitDots str = case break (== '.') str of
        (x, '.' : rest) -> x : splitDots rest
        (x, _) -> [x]

hostToNumber :: NS.HostAddress -> Word32
hostToNumber h = case NS.hostAddressToTuple h of
    (a, b, c, d) -> foldl (\acc n -> (acc `shiftL` 8) .|. fromIntegral n) 0 [a, b, c, d]

numberToHost :: Word32 -> NS.HostAddress
numberToHost a = NS.tupleToHostAddress (byte 24, byte 16, byte 8, byte 0)
  where
    byte s = fromIntegral ((a `shiftR` s) .&. 0xff)
