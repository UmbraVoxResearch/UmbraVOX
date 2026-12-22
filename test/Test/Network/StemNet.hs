-- SPDX-License-Identifier: Apache-2.0
-- | Real DHT service nodes of three networks, for the suites that publish
-- through one: a record is published only through a stem over nodes of
-- three distinct networks (N2).  The nodes are on one host; each is known
-- at a loopback address of its own /24.
module Test.Network.StemNet (withStemNet, stemNetNodes) where

import Control.Exception (finally)
import Control.Monad (forM_)

import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Stem (setStemCoin)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), dhtSendRPC)
import UmbraVox.Network.DHT.Types (DHTMessage(..), DHTNode(..))

-- | The entries of @services@, the @i@th at 127.0.@i@.1.
stemNetNodes :: [DHTService] -> [DHTNode]
stemNetNodes services =
    [ DHTNode (dhSelfId (dsvState s)) (niPublic (dsvIdentity s))
        ("127.0." ++ show i ++ ".1:" ++ show (dscPort (dsvConfig s))) 0 Nothing
    | (i, s) <- zip [1 :: Int ..] services ]

-- | Run @act@ with @first@ and two more services on @ports@, all three
-- knowing each other and fluffing what they are sent, so a record given to
-- any of them is soon held by all.  The two are stopped afterwards; @first@
-- is the caller's.  'Nothing' when one did not start.
withStemNet :: DHTService -> (Int, Int) -> DHTServiceConfig
            -> ([DHTService] -> IO a) -> IO (Maybe a)
withStemNet first (p2, p3) cfg act = do
    r2 <- startDHTService cfg { dscPort = p2, dscBootstrapNodes = [] } Nothing
    r3 <- startDHTService cfg { dscPort = p3, dscBootstrapNodes = [] } Nothing
    case (r2, r3) of
        (Right s2, Right s3) ->
            (Just <$> (link [first, s2, s3] >> greet [first, s2, s3] >> act [first, s2, s3]))
                `finally` (stopDHTService s2 >> stopDHTService s3)
        _ -> do
            mapM_ (either (const (pure ())) stopDHTService) [r2, r3]
            putStrLn "  FAIL: the stem net did not start"
            pure Nothing
  where
    -- A node counts for the stem only once it answered (L22-01).
    greet services = forM_ services $ \s ->
        forM_ (filter ((/= dhSelfId (dsvState s)) . dhtNodeId) (stemNetNodes services)) $ \n ->
            dhtSendRPC (dsvTransport s) n (Ping (dhSelfId (dsvState s)))
    link services = forM_ services $ \s -> do
        setStemCoin (dhStem (dsvState s)) (pure True)
        mapM_ (insertNode (dhRoutingTable (dsvState s)))
            (filter ((/= dhSelfId (dsvState s)) . dhtNodeId) (stemNetNodes services))
