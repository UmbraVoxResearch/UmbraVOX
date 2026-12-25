-- SPDX-License-Identifier: Apache-2.0
-- | A lookup uses the newest record that opens: the nodes of the round that
-- finds a value may hold different ones (a lagging node, a forged or old
-- record).  A fake sender answers per node and key and records every
-- request: the requests, their targets and their rounds are those of a
-- lookup that reads one answer only.
module Test.Network.LookupNewest (runTests) where

import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Network.DHT
    ( DHTState(..), PresenceError(..), newDHTState, resolvePresenceAll, resolvePresenceExpiry )
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Presence
import UmbraVox.Network.DHT.Record
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Types

runTests :: IO Bool
runTests = do
    putStrLn "Network.LookupNewest"
    fx <- fixture
    and <$> sequence
        [ testNewestWins fx, testRefused fx, testOtherEpoch fx, testRequests fx ]

now :: Word64
now = 1700000000

owner, forger, capability :: BS.ByteString
owner = BS.pack [1 .. 32]
forger = BS.pack [33 .. 64]
capability = BS.pack [65 .. 96]

-- | The records of one slot.  @new@ and @old@ are genuine.
data Fixture = Fixture
    { fxPinned :: BS.ByteString
    , fxKeys   :: [BS.ByteString]   -- ^ slot keys of epochs e, e-1, e+1
    , fxNew, fxOld, fxForgedOld, fxForgedNew, fxFuture, fxEarlier :: BS.ByteString
    }

sealAs :: BS.ByteString -> Word64 -> BS.ByteString -> IO SignedRecord
sealAs secret at endpoints =
    sealPresence secret capability at 3600 endpoints
        >>= either (ioError . userError . show) (pure . snd)

fixture :: IO Fixture
fixture = do
    pinned <- Ed25519FFI.ed25519PublicKey owner
    let e = presenceEpoch now
        keyOf ep = deriveSlotKeys capability ep
            >>= maybe (ioError (userError "no slot keys")) (pure . skStorageKey)
    keys <- mapM keyOf [e, e - 1, e + 1]
    new <- sealAs owner (now - 10) "new"
    old <- sealAs owner (now - 100) "old"
    forgedOld <- sealAs forger (now - 200) "forged"
    forgedNew <- sealAs forger (now + 100) "forged"
    earlier <- sealAs owner (now - 1000) "earlier"
    pure Fixture
        { fxPinned = pinned, fxKeys = keys
        , fxNew = encodeRecord new, fxOld = encodeRecord old
        , fxForgedOld = encodeRecord forgedOld, fxForgedNew = encodeRecord forgedNew
        -- A claimed time far ahead: the newest of all, and not yet valid.
        , fxFuture = encodeRecord new { srTimestamp = maxBound - 1, srExpiry = maxBound }
        , fxEarlier = encodeRecord earlier }

-- | Eight nodes.  @holds@ gives, per key, the values of the nodes in order
-- of distance to it ('Nothing': the node has none).  The second result is
-- the nodes asked for a key, in the order asked.
network :: [(BS.ByteString, [Maybe BS.ByteString])]
        -> IO (DHTState, SendRPC, BS.ByteString -> IO [NodeId], BS.ByteString -> [NodeId])
network holds = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 9) Nothing
    ids <- mapM (\i -> do
        let public = BS.pack (replicate 31 i ++ [1])
        nid <- deriveNodeId public
        _ <- insertNode (dhRoutingTable st) (DHTNode nid public ("10.0." ++ show i ++ ".1:7000") 0 Nothing)
        pure nid) [1 .. 8]
    log_ <- newIORef []
    let byDistance key = sortOn (`xorDistance` NodeId key) ids
        held = Map.fromList
            [ ((key, nid), v) | (key, vs) <- holds, (nid, Just v) <- zip (byDistance key) vs ]
        send node msg = case msg of
            FindValue _ key -> do
                atomicModifyIORef' log_ (\l -> (l ++ [(key, dhtNodeId node)], ()))
                pure (Just (FindValueReply (dhtNodeId node)
                    (maybe (Left []) Right (Map.lookup (key, dhtNodeId node) held))))
            _ -> pure Nothing
        asked key = (\l -> [ n | (k, n) <- l, k == key ]) <$> readIORef log_
    pure (st, send, asked, byDistance)

-- | Both resolve functions on the same holdings.
resolveBoth :: Fixture -> [(BS.ByteString, [Maybe BS.ByteString])]
            -> IO [Either PresenceError BS.ByteString]
resolveBoth fx holds = do
    (st, send, _, _) <- network holds
    one <- resolvePresenceExpiry st (fxPinned fx) capability now send
    out <- newIORef []
    resolvePresenceAll st (fxPinned fx) capability now send
        (\r -> atomicModifyIORef' out (\l -> (l ++ [r], ())))
    every <- readIORef out
    pure (map (fmap fst) (one : every))

current :: Fixture -> [Maybe BS.ByteString] -> [(BS.ByteString, [Maybe BS.ByteString])]
current fx vs = [ (key, vs) | key <- take 1 (fxKeys fx) ]

testNewestWins :: Fixture -> IO Bool
testNewestWins fx = and <$> mapM check
    [ ("an older genuine record", fxOld fx)
    , ("a forged record with an older time", fxForgedOld fx)
    , ("a forged record with a newer time", fxForgedNew fx)
    , ("a forged record dated far ahead", fxFuture fx)
    , ("garbage", "garbage")
    , ("an oversize value", BS.replicate 100000 0) ]
  where
    check (label, bad) = do
        first <- resolveBoth fx (current fx [Just bad, Just (fxNew fx)])
        third <- resolveBoth fx (current fx [Just bad, Just bad, Just (fxNew fx)])
        assertEq ("the closest node holds " ++ label ++ ": the newest genuine record is used")
            (replicate 4 (Right "new")) (first ++ third)

testRefused :: Fixture -> IO Bool
testRefused fx = do
    a <- assertEq "only forged records: refused with the closest node's error"
        (replicate 2 (Left (PresenceRecordError RecordBadSignature)))
        =<< resolveBoth fx (current fx [Just (fxForgedOld fx), Just "garbage", Just (fxForgedNew fx)])
    b <- assertEq "a record dated far ahead is refused by the time check"
        (replicate 2 (Left (PresenceRecordError RecordNotYetValid)))
        =<< resolveBoth fx (current fx [Just (fxFuture fx), Just (fxForgedNew fx)])
    c <- assertEq "nothing held: not found" (replicate 2 (Left PresenceNotFound))
        =<< resolveBoth fx []
    pure (a && b && c)

testOtherEpoch :: Fixture -> IO Bool
testOtherEpoch fx = assertEq "nothing opens in this epoch: the one before is asked"
    (replicate 2 (Right "earlier"))
    =<< resolveBoth fx (zip (fxKeys fx) [[Just (fxForgedNew fx)], [Just (fxEarlier fx)]])

-- | Three nodes a round, in order of distance: a lookup that finds nothing
-- asks all eight, one that finds a value asks no round after that one.
testRequests :: Fixture -> IO Bool
testRequests fx = and <$> mapM check
    [ ("nothing held", [], 8)
    , ("values in the first round", [Just (fxNew fx), Just (fxForgedNew fx)], 3)
    , ("values in the second round", [Nothing, Nothing, Nothing, Just (fxNew fx), Just (fxOld fx)], 6) ]
  where
    rounds [] = []
    rounds l = sort (take 3 l) : rounds (drop 3 l)
    check (label, vs, count) = do
        (st, send, asked, byDistance) <- network (current fx vs)
        _ <- resolvePresenceExpiry st (fxPinned fx) capability now send
        let keys = fxKeys fx
            -- A record found in the first epoch ends the lookup there.
            used = if count < 8 then take 1 keys else keys
            expected key = rounds (take (if key `elem` take 1 keys then count else 8) (byDistance key))
        got <- mapM (fmap rounds . asked) keys
        a <- assertEq (label ++ ": one epoch at a time, the same nodes in the same rounds")
            [ if k `elem` used then expected k else [] | k <- keys ] got
        (st2, send2, asked2, byDistance2) <- network (current fx vs)
        resolvePresenceAll st2 (fxPinned fx) capability now send2 (\_ -> pure ())
        got2 <- mapM (fmap rounds . asked2) keys
        b <- assertEq (label ++ ": the decoy-shaped lookup asks all three epochs, the same way")
            [ rounds (take (if k `elem` take 1 keys then count else 8) (byDistance2 k)) | k <- keys ] got2
        pure (a && b)
