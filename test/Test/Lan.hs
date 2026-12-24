-- SPDX-License-Identifier: Apache-2.0
-- | A network for suites (L22-17): the kernel's files as text, on the
-- loopback address, so that multicast can be joined without a network.
module Test.Lan
    ( Fake(..)
    , home
    , other
    , fakeReader
    , homeLan
    , lanHere
    , lanOnHere
    ) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.LanConsent (allowLan, lanDecision)
import UmbraVox.Network.LocalNet

data Fake = Fake
    { fIface :: String
    , fGate  :: String   -- ^ the gateway's hardware address; "" for none
    , fUp    :: Bool     -- ^ a network at all
    , fP2P   :: Bool
    , fBad   :: Bool     -- ^ an address no socket can join on
    , fLate  :: String   -- ^ the gateway's address once asked for; "" never
    }

home, other :: Fake
home = Fake "eth0" "02:00:00:00:00:01" True False False ""
other = home { fGate = "02:00:00:00:00:02" }

fakeReader :: IORef Fake -> NetReader
fakeReader ref = NetReader
    { nrAddress = (\f -> if fUp f then Just (address f) else Nothing) <$> readIORef ref
    , nrRoutes = routes <$> readIORef ref
    , nrArp = arp <$> readIORef ref
    , nrFlags = \_ -> (\f -> if fP2P f then "0x1091" else "0x1003") <$> readIORef ref
    , nrProvoke = \_ _ -> modifyIORef' ref (\f -> if null (fLate f) then f else f { fGate = fLate f })
    }
  where
    address f = if fBad f then 0xC0000201 else 0x7F000001
    routes f = unlines
        [ "Iface Destination Gateway Flags RefCnt Use Metric Mask MTU Window IRTT"
        , fIface f ++ " 00000000 " ++ (if fBad f then "020200C0" else "0200007F")
            ++ " 0003 0 0 0 00000000 0 0 0"
        , fIface f ++ (if fBad f then " 000200C0 00000000 0001 0 0 0 00FFFFFF 0 0 0"
                       else " 0000007F 00000000 0001 0 0 0 000000FF 0 0 0") ]
    arp f = unlines
        ( "IP address HW type Flags HW address Mask Device"
        : [ (if fBad f then "192.0.2.2" else "127.0.0.2") ++ " 0x1 0x2 " ++ fGate f ++ " * " ++ fIface f
          | not (null (fGate f)) ] )

-- | Give the configuration the home network; nothing is turned on.
homeLan :: AppConfig -> IO (IORef Fake)
homeLan cfg = do
    ref <- newIORef home
    writeIORef (lanReader (cfgLan cfg)) (fakeReader ref)
    pure ref

-- | Whether Find Nearby is wanted and may run on the network now.
lanHere :: AppConfig -> IO Bool
lanHere cfg = do
    wanted <- readIORef (cfgWantLAN cfg)
    decision <- lanDecision cfg
    pure (wanted && either (const False) (const True) decision)

-- | Consent for the home network, the running flags as a start sets them.
lanOnHere :: AppConfig -> IO ()
lanOnHere cfg = do
    _ <- homeLan cfg
    _ <- allowLan cfg
    writeIORef (cfgMDNSEnabled cfg) True
    writeIORef (lanView (cfgLan cfg)) (Right (Just (NetInfo "eth0" 0x7F000001 8 Nothing)))
