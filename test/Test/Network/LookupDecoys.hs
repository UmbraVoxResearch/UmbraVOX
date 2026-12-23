-- SPDX-License-Identifier: Apache-2.0
-- | Decoy lookups (N3, D22-09) on a clock the test gives and with a
-- sender that records instead of sending: the bundle of one real and two
-- random lookups, what the asked nodes see of each, the stop, the times of
-- the background bundles and the bound on them all.
module Test.Network.LookupDecoys (runTests) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

import Test.Util (assertEq)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT (DHTState(..), newDHTState, resolvePresenceAll)
import UmbraVox.Network.DHT.Decoy
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Types
import UmbraVox.Network.LookupCache

runTests :: IO Bool
runTests = and <$> sequence
    [ testBundle, testSameTraffic, testStopped, testBackgroundTimes, testBackgroundStops, testBudget ]

-- | An environment that runs every job at once, in the order started, and
-- records each wait.
recordingEnv :: IORef Bool -> IORef [Int] -> DecoyEnv
recordingEnv running slept = DecoyEnv
    { deRandom = randomBytes
    , deSleep = \us -> atomicModifyIORef' slept (\l -> (us : l, ()))
    , deRunning = readIORef running
    , deFork = id }

testBundle :: IO Bool
testBundle = do
    running <- newIORef True
    results <- mapM (const (once running)) [1 .. 200 :: Int]
    let positions = nub (sort [ i | (i, _, _, _) <- results ])
        counts = nub [ n | (_, n, _, _) <- results ]
        gaps = concat [ g | (_, _, g, _) <- results ]
    a <- assertEq "one real and two decoys, the real one at every position" ([0, 1, 2], [3]) (positions, counts)
    b <- assertEq "starts 0 to 2 s apart (the third at most 4 s in)" True
        (all (\s -> s >= 0 && s <= 4000000) gaps && maximum gaps > 1000000)
    c <- assertEq "decoy keys are 32 bytes and all different" True
        (let ks = concat [ k | (_, _, _, k) <- results ]
         in all ((== 32) . BS.length) ks && length (nub ks) == length ks)
    pure (a && b && c)
  where
    once running = do
        slept <- newIORef []
        ran <- newIORef []
        keys <- newIORef []
        let note x = atomicModifyIORef' ran (\l -> (l ++ [x], ()))
        runBundle (recordingEnv running slept)
            (\owner cap -> note False >> atomicModifyIORef' keys (\l -> (owner : cap : l, ())))
            (Just (note True))
        order <- readIORef ran
        waits <- readIORef slept
        ks <- readIORef keys
        pure (length (takeWhile not order), length order, waits, ks)

-- | What the asked nodes get for one key: the message, without the key.
data Seen = Seen !String !Int
    deriving stock (Eq, Ord, Show)

-- | A node table with @n@ addressed nodes, and a sender that records each
-- request by key and answers that it has nothing.
network :: Int
        -> IO (DHTState, IORef (Map.Map BS.ByteString [(NodeId, Seen)]), DHTNode -> DHTMessage -> IO (Maybe DHTMessage))
network n = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 9) Nothing
    mapM_ (\i -> do
        let public = BS.pack (replicate 31 (fromIntegral i) ++ [1])
        nid <- deriveNodeId public
        _ <- insertNode (dhRoutingTable st) (DHTNode nid public ("10.0." ++ show i ++ ".1:7000") 0 Nothing)
        pure ()) [1 .. n]
    log_ <- newIORef Map.empty
    let send node msg = case msg of
            FindValue _ k -> do
                atomicModifyIORef' log_ (\m ->
                    (Map.insertWith (++) k [(dhtNodeId node, Seen "FindValue" (BS.length k))] m, ()))
                pure (Just (FindValueReply (dhtNodeId node) (Left [])))
            other -> do
                atomicModifyIORef' log_ (\m ->
                    (Map.insertWith (++) (BS.pack [0]) [(dhtNodeId node, Seen (show other) 0)] m, ()))
                pure Nothing
    pure (st, log_, send)

testSameTraffic :: IO Bool
testSameTraffic = do
    (st, log_, send) <- network 6
    running <- newIORef True
    slept <- newIORef []
    let look owner cap = resolvePresenceAll st owner cap 1700000000 send (\_ -> pure ())
    runBundle (recordingEnv running slept) look (Just (look (BS.replicate 32 1) (BS.replicate 32 2)))
    seen <- Map.toList <$> readIORef log_
    let perKey = [ (length asked, nub (map snd asked), length (nub (map fst asked))) | (_, asked) <- seen ]
    a <- assertEq "3 lookups of 3 epochs: 9 keys, only FindValue" (9, True)
        (length seen, all (\(_, kinds, _) -> kinds == [Seen "FindValue" 32]) perKey)
    b <- assertEq "every key asks the same number of nodes, each once" 1
        (length (nub [ (c, d) | (c, _, d) <- perKey ]))
    pure (a && b)

testStopped :: IO Bool
testStopped = do
    running <- newIORef False
    slept <- newIORef []
    ran <- newIORef (0 :: Int)
    runBundle (recordingEnv running slept) (\_ _ -> atomicModifyIORef' ran (\c -> (c + 1, ()))) Nothing
    assertEq "nothing is looked up once stopped" 0 =<< readIORef ran

testBackgroundTimes :: IO Bool
testBackgroundTimes = do
    running <- newIORef True
    slept <- newIORef []
    waits <- mapM (const (backgroundDelayUs (recordingEnv running slept))) [1 .. 4000 :: Int]
    let secs = [ fromIntegral w / 1000000 :: Double | w <- waits ]
        mean = sum secs / fromIntegral (length secs)
    a <- assertEq "between 60 s and 3600 s" True (all (\s -> s >= 60 && s <= 3600) secs)
    b <- assertEq "mean about 900 s" True (mean > 780 && mean < 1000)
    c <- assertEq "not periodic" True (length (nub waits) > 3900)
    pure (a && b && c)

testBackgroundStops :: IO Bool
testBackgroundStops = do
    running <- newIORef True
    clock <- newIORef (0 :: Int)
    fired <- newIORef []
    let env = DecoyEnv
            { deRandom = randomBytes
            , deSleep = \us -> do
                now <- atomicModifyIORef' clock (\t -> (t + us, t + us))
                if now > 20000 * 1000000 then writeIORef running False else pure ()
            , deRunning = readIORef running
            , deFork = id }
    backgroundLoop env (readIORef clock >>= \t -> atomicModifyIORef' fired (\l -> (t : l, ())))
    times <- reverse <$> readIORef fired
    let gaps = zipWith (-) (drop 1 times) times
    a <- assertEq "it fires, never sooner than 60 s after the last, and ends when stopped" True
        (length times > 3 && all (>= 60 * 1000000) gaps)
    pure a

testBudget :: IO Bool
testBudget = do
    ref <- newIORef emptyLookupCache
    real <- mapM (\i -> takeBundle ref i 0) [1 .. 20 :: Word64]
    a <- assertEq "12 bundles in 10 minutes, then none" 12 (length (filter id real))
    later <- takeBundle ref 700 0
    other <- newIORef emptyLookupCache
    background <- mapM (\i -> takeBundle other i 6) [1 .. 20 :: Word64]
    spare <- takeBundle other 21 0
    b <- assertEq "room again later; background ones leave half for the user"
        (True, 6, True) (later, length (filter id background), spare)
    clearLookupCache ref
    c <- assertEq "a clear does not reset the bound" False =<< do
        mapM_ (\i -> takeBundle ref i 0) [1000 .. 1011 :: Word64]
        clearLookupCache ref
        takeBundle ref 1012 0
    pure (a && b && c)
