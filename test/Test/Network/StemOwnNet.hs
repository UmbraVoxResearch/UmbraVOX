-- SPDX-License-Identifier: Apache-2.0
-- | Which nodes a stem may use (lead decision L22-01; part of the
-- @dandelion@ suite): none of the node's own network, none that never
-- answered.
module Test.Network.StemOwnNet (runOwnNetTests) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word64)

import Test.Util (assertEq)
import UmbraVox.Network.DHT (DHTState(..), newDHTState, publishPresence)
import UmbraVox.Network.DHT.Netgroup (Netgroup, netgroupOfAddress, netgroupOfHost)
import UmbraVox.Network.DHT.NodeExchange (addressHost)
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Stem
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), dhtSendRPC)
import UmbraVox.Network.DHT.Types

runOwnNetTests :: IO [Bool]
runOwnNetTests = sequence
    [ testOwnAndTwoOthers
    , testNeverOwn
    , testPrivateAmongPublic
    , testAllPrivate
    , testSameV6Prefix
    , testReportedOnlyExcludes
    , testAddressChange
    , testUnansweredSeeds
    ]

now0 :: Word64
now0 = 1700000000

nodeAt :: Word8 -> String -> IO DHTNode
nodeAt n host = do
    let key = BS.replicate 32 n
    nid <- deriveNodeId key
    pure (DHTNode nid key (host ++ ":1") 0 Nothing)

-- | Nodes at the hosts, numbered from 1.
nodesAt :: [String] -> IO [DHTNode]
nodesAt hosts = mapM (uncurry nodeAt) (zip [1 ..] hosts)

publisher :: [DHTNode] -> [String] -> IO DHTState
publisher nodes own = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0xEE) Nothing
    setStemClock (dhStem st) (pure now0)
    mapM_ (insertNode (dhRoutingTable st)) nodes
    setDeclaredAddresses (dhStem st) own
    pure st

-- | Records handed to a successor when everything is acknowledged.
publishes :: DHTState -> IO String
publishes st = show <$> publishPresence st (BS.pack [9 .. 40]) (BS.replicate 32 0x6B) "own" now0
    (\n _ -> pure (Just (Pong (dhtNodeId n))))

netOf :: DHTNode -> IO (Maybe Netgroup)
netOf = netgroupOfHost . addressHost . dhtAddress

outcome :: [String] -> [String] -> IO String
outcome own hosts = nodesAt hosts >>= \ns -> publisher ns own >>= publishes

held, sent :: String
held = "Right 0"
sent = "Right 1"

testOwnAndTwoOthers :: IO Bool
testOwnAndTwoOthers = do
    r <- outcome ["198.18.1.9"] ["198.18.1.1", "198.18.2.1", "198.18.3.1"]
    a <- assertEq "own network and two others: held back" held r
    u <- outcome [] ["198.18.1.1", "198.18.2.1", "198.18.3.1"]
    b <- assertEq "own address unknown: as before" sent u
    pure (a && b)

-- | Own plus three others: publishes, and over many epochs and senders (own
-- records and relayed ones) the own network is never a successor.
testNeverOwn :: IO Bool
testNeverOwn = do
    nodes <- nodesAt ["198.18.1.1", "198.18.1.2", "198.18.2.1", "198.18.3.1", "198.18.4.1"]
    st <- publisher nodes ["198.18.1.9"]
    a <- assertEq "publishes" sent =<< publishes st
    own <- netgroupOfHost "198.18.1.9"
    picked <- fmap concat . forM [1 .. 60 :: Int] $ \i -> do
        let t = now0 + fromIntegral i * stemEpochSeconds
        sucs <- stemSuccessors (dhStem st) nodes t
        relayed <- successorFor (dhStem st) nodes t (NodeId (BS.replicate 32 (fromIntegral i)))
        mapM netOf (sucs ++ maybe [] pure relayed)
    b <- assertEq "never the own network, own or relayed" (False, 3)
        (own `elem` picked, length (nub picked))
    pure (a && b)

testPrivateAmongPublic :: IO Bool
testPrivateAmongPublic = do
    r <- outcome [] ["198.18.1.1", "198.18.2.1", "10.1.0.1", "192.168.5.1", "100.64.1.1", "169.254.1.1"]
    a <- assertEq "two public and private ones: held back" held r
    nodes <- nodesAt ["198.18.1.1", "198.18.2.1", "198.18.3.1", "10.1.0.1", "172.20.0.1"]
    st <- publisher nodes []
    b <- assertEq "three public: publishes" sent =<< publishes st
    sucs <- forM [1 .. 30 :: Int] $ \i ->
        stemSuccessors (dhStem st) nodes (now0 + fromIntegral i * stemEpochSeconds)
    c <- assertEq "no private successor" [] (filter ((`notElem` ["198"]) . take 3 . dhtAddress) (concat sucs))
    pure (a && b && c)

testAllPrivate :: IO Bool
testAllPrivate = assertEq "only private ones, three subnets besides the own: publishes" sent
    =<< outcome ["192.168.1.9"] ["10.1.0.1", "10.2.0.1", "10.3.0.1", "192.168.1.1"]

testSameV6Prefix :: IO Bool
testSameV6Prefix = do
    let others = ["[2001:db8:2::1]", "[2001:db8:3::1]", "[2001:db8:1:ffff::1]"]
    r <- outcome ["2001:db8:1::9"] others
    assertEq "a node in the own /48 does not count" held r

testReportedOnlyExcludes :: IO Bool
testReportedOnlyExcludes = do
    nodes <- nodesAt ["198.18.1.1", "198.18.2.1", "198.18.3.1"]
    counts <- forM [[], ["203.0.113.5"], ["198.18.2.200"], ["a.name.test"]] $ \reported -> do
        st <- publisher nodes reported
        networkCount (dhStem st) nodes
    two <- nodesAt ["198.18.1.1", "198.18.2.1"]
    st2 <- publisher two ["203.0.113.5"]
    a <- assertEq "a report never adds, and may exclude" [3, 3, 2, 3] counts
    b <- assertEq "nor makes two networks three" 2 =<< networkCount (dhStem st2) two
    pure (a && b)

testAddressChange :: IO Bool
testAddressChange = do
    nodes <- nodesAt ["198.18.1.1", "198.18.2.1", "198.18.3.1", "198.18.4.1"]
    st <- publisher nodes []
    before <- stemSuccessors (dhStem st) nodes now0
    moved <- mapM (pure . addressHost . dhtAddress) (take 1 before)
    setDeclaredAddresses (dhStem st) moved
    after <- stemSuccessors (dhStem st) nodes (now0 + 1)
    assertEq "a successor now in the own network goes at once" (False, 2)
        (any (`elem` map dhtNodeId after) (map dhtNodeId (take 1 before)), length after)

-- | Real service: bootstrap seeds that never answered do not count; nodes
-- that did do, and the address a connection left from is the own one.
testUnansweredSeeds :: IO Bool
testUnansweredSeeds = do
    seeds <- nodesAt ["127.0.21.1", "127.0.22.1", "127.0.23.1"]
    let cfg = (defaultDHTServiceConfig 19231) { dscBootstrapNodes = map bootstrapNodeSpec seeds }
    started <- startDHTService cfg Nothing
    other <- startDHTService (defaultDHTServiceConfig 19232) Nothing
    case (started, other) of
        (Right s, Right o) -> do
            let st = dsvState s
                count = networkCount (dhStem st) =<< dialableNodes (dhRoutingTable st)
            a <- assertEq "three seeds that never answered count for nothing" 0 =<< count
            -- Seen now: the first maintenance round, under way beside this,
            -- drops a node not seen for long.
            now <- floor <$> getPOSIXTime
            let node = DHTNode (dhSelfId (dsvState o)) (niPublic (dsvIdentity o)) "127.0.24.1:19232" now Nothing
            _ <- insertNode (dhRoutingTable st) node
            answer <- dhtSendRPC (dsvTransport s) node (Ping (dhSelfId st))
            d <- assertEq "the node answers" True (isJust answer)
            own <- ownNetworks (dhStem st)
            b <- assertEq "the source address of a connection is an own network" True
                (maybe False (`elem` own) (netgroupOfAddress (BS.pack [127, 0, 0, 1])))
            c <- assertEq "the node that answered counts" 1 =<< count
            stopDHTService s
            stopDHTService o
            pure (a && b && c && d)
        _ -> assertEq "the services start" True False
