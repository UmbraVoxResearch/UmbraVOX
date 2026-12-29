-- SPDX-License-Identifier: Apache-2.0
-- | Consent for Find Nearby, per network (L22-17, D02-B, threat A108).  A
-- network is its interface, subnet and gateway hardware address; only a
-- salted hash is stored, in the encrypted store, for at most
-- 'maxLanNetworks' networks.  A network without a recognisable gateway has
-- consent for this run only.
module UmbraVox.App.LanConsent
    ( lanNetworksKey
    , maxLanNetworks
    , lanDecision
    , lanShown
    , adoptGateway
    , allowLan
    , revokeLan
    , lanNetworksNotice
    , lanSource
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (atomicModifyIORef', readIORef)

import UmbraVox.Network.ProxyState (proxyInUse)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Switches (SaveProblem(..), lanKey, settingBytes)
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Store (IdentityStore, identityStoreSetSettings, identityStoreSetting)
import UmbraVox.Network.LiveRelay.Places (SourceAddress(..), parseSource)
import UmbraVox.Network.LocalNet

lanNetworksKey :: String
lanNetworksKey = "lan_networks"

maxLanNetworks :: Int
maxLanNetworks = 16

saltLength, hashLength :: Int
saltLength = 16
-- SHA-256 cut to 31 bytes: the salt and sixteen of them fill one store
-- setting (512 bytes) exactly.
hashLength = 31

-- | The stored value: the salt, then the hashes, oldest first.  'Nothing'
-- for anything else.
decodeNetworks :: ByteString -> Maybe (ByteString, [ByteString])
decodeNetworks b
    | BS.length b < saltLength = Nothing
    | BS.length rest `mod` hashLength /= 0 || length hashes > maxLanNetworks = Nothing
    | otherwise = Just (salt, hashes)
  where
    (salt, rest) = BS.splitAt saltLength b
    hashes = chunks rest
    chunks x = if BS.null x then [] else BS.take hashLength x : chunks (BS.drop hashLength x)

stored :: IdentityStore -> IO (Maybe (ByteString, [ByteString]))
stored store = (>>= decodeNetworks) <$> identityStoreSetting store lanNetworksKey

-- | The network's name within this run; its parts are what is hashed.
networkName :: NetInfo -> String
networkName n = niInterface n ++ "\0" ++ showIPv4 (subnetOf n) ++ "/" ++ show (niPrefix n)
    ++ "\0" ++ maybe "" id (niGateway n)

networkHash :: ByteString -> NetInfo -> IO ByteString
networkHash salt n = BS.take hashLength <$> SHA256.sha256
    (salt <> C8.pack ("umbravox/nearby-network/v1\0" ++ networkName n))

consented :: AppConfig -> NetInfo -> IO Bool
consented cfg net = do
    run <- readIORef (lanRun (cfgLan cfg))
    if networkName net `elem` run
        then pure True
        else case niGateway net of
            Nothing -> pure False
            Just _ -> readIORef (cfgIdentityStore cfg) >>= maybe (pure False) inStore
  where
    inStore store = stored store >>= maybe (pure False)
        (\(salt, hashes) -> (`elem` hashes) <$> networkHash salt net)

currentNetwork :: AppConfig -> IO Network
currentNetwork cfg = readIORef (lanReader (cfgLan cfg)) >>= resolveNetwork

unusable :: Network -> Maybe String
unusable NoNetwork = Just "Find Nearby is off: no local network"
unusable (PointToPoint ifName) =
    Just ("Find Nearby is off: " ++ take 15 ifName ++ " is a VPN (point-to-point) link")
unusable (LocalNet _) = Nothing

-- | The one gate: the network Find Nearby may run on now, or why not.
lanDecision :: AppConfig -> IO (Either String NetInfo)
lanDecision cfg = proxyInUse >>= \proxied ->
    -- Asked first: behind a proxy not even the network is looked at.
    if proxied then pure (Left lanOffByProxy) else decideOn cfg

lanOffByProxy :: String
lanOffByProxy = "Find Nearby is off: a proxy is set"

decideOn :: AppConfig -> IO (Either String NetInfo)
decideOn cfg = do
    net <- currentNetwork cfg
    case net of
        LocalNet info -> do
            ok <- consented cfg info
            pure $ if ok then Right info
                else Left "Find Nearby is off on this network: turn it on here (Privacy panel)"
        other -> pure (Left (maybe "" id (unusable other)))

-- | The switch as shown, from what is already known (nothing is read).
lanShown :: AppConfig -> IO Bool
lanShown cfg = do
    wanted <- readIORef (cfgWantLAN cfg)
    either (const False) (const wanted) <$> readIORef (lanView (cfgLan cfg))

-- | A network running on this run's consent without a gateway gets its
-- gateway recognised, all else unchanged: the consent holds and it is
-- remembered as the switch would.  Returns it, with the save's result.
adoptGateway :: AppConfig -> NetInfo -> IO (Maybe (NetInfo, Either SaveProblem ()))
adoptGateway cfg running
    | niGateway running /= Nothing = pure Nothing
    | otherwise = do
        net <- currentNetwork cfg
        case net of
            LocalNet n | niGateway n /= Nothing, n { niGateway = Nothing } == running -> do
                atomicModifyIORef' (lanRun (cfgLan cfg))
                    (\r -> (filter (/= networkName running) r, ()))
                Just . (,) n <$> remember cfg n
            _ -> pure Nothing

-- | Turn on here: this network is remembered (the oldest dropped when
-- full), with the switch, in one write.  'Left' with the reason when no
-- network can be used.
allowLan :: AppConfig -> IO (Either String (Either SaveProblem ()))
allowLan cfg = proxyInUse >>= \proxied ->
    if proxied then pure (Left lanOffByProxy) else rememberHere cfg

rememberHere :: AppConfig -> IO (Either String (Either SaveProblem ()))
rememberHere cfg = do
    net <- currentNetwork cfg
    case net of
        LocalNet info -> Right <$> remember cfg info
        other -> pure (Left (maybe "" id (unusable other)))

remember :: AppConfig -> NetInfo -> IO (Either SaveProblem ())
remember cfg info = do
    atomicModifyIORef' (lanRun (cfgLan cfg))
        (\r -> (networkName info : filter (/= networkName info) r, ()))
    writeWant cfg True
    changeStored cfg $ \salt hashes -> do
        h <- networkHash salt info
        let others = filter (/= h) hashes
        pure $ case niGateway info of
            Nothing -> (others, True)
            Just _ -> (drop (length others + 1 - maxLanNetworks) others ++ [h], True)

-- | Turn off here: the network it runs on (@running@) and the one
-- recognised now are forgotten; the switch stays on only while another is
-- remembered.  The caller has stopped the watcher, so nothing is remembered
-- again meanwhile.
revokeLan :: AppConfig -> Maybe NetInfo -> IO (Either SaveProblem ())
revokeLan cfg running = do
    net <- currentNetwork cfg
    let gone = [ n | Just n <- [running] ] ++ [ n | LocalNet n <- [net] ]
        names = concat [ [networkName n, networkName n { niGateway = Nothing }] | n <- gone ]
    left <- atomicModifyIORef' (lanRun (cfgLan cfg))
        (\r -> let r' = filter (`notElem` names) r in (r', r'))
    changeStored cfg $ \salt hashes -> do
        forgotten <- mapM (networkHash salt) [ n | n <- gone, niGateway n /= Nothing ]
        let hashes' = filter (`notElem` forgotten) hashes
            want = not (null hashes' && null left)
        writeWant cfg want
        pure (hashes', want)

writeWant :: AppConfig -> Bool -> IO ()
writeWant cfg on = atomicModifyIORef' (cfgWantLAN cfg) (const (on, ()))

-- | Change the stored networks and the switch together.
changeStored :: AppConfig
             -> (ByteString -> [ByteString] -> IO ([ByteString], Bool))
             -> IO (Either SaveProblem ())
changeStored cfg change = readIORef (cfgIdentityStore cfg) >>= maybe without write
  where
    without = do
        _ <- change BS.empty []
        pure (Left NoStore)
    write store = do
        (salt, hashes) <- stored store >>= maybe ((\s -> (s, [])) <$> randomBytes saltLength) pure
        (hashes', want) <- change salt hashes
        either (Left . SaveFailed . show) Right <$> identityStoreSetSettings store
            [ (lanKey, Just (settingBytes lanKey (if want then "on" else "off")))
            , (lanNetworksKey, Just (salt <> BS.concat hashes')) ]

-- | An unreadable stored value: no consent anywhere, and said.
lanNetworksNotice :: AppConfig -> IO (Maybe String)
lanNetworksNotice cfg = readIORef (cfgIdentityStore cfg) >>= maybe (pure Nothing) check
  where
    check store = do
        raw <- identityStoreSetting store lanNetworksKey
        pure $ case raw of
            Just b | Nothing <- decodeNetworks b ->
                Just "stored Find Nearby networks unreadable: off on every network"
            _ -> Nothing

-- | Whether a source (@ip:port@) is in the subnet Find Nearby runs on;
-- never when it runs on none.
lanSource :: AppConfig -> Bool -> String -> IO Bool
lanSource cfg allowLoopback source = do
    view <- readIORef (lanView (cfgLan cfg))
    let address = case parseSource source of
            SourceV4 v4 -> parseIPv4 v4
            _ -> Nothing
    pure $ case (address, view) of
        (Just a, _) | allowLoopback, a `div` 0x1000000 == 127 -> True
        (Just a, Right (Just info)) -> inSubnet info a
        _ -> False
