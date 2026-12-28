-- SPDX-License-Identifier: Apache-2.0
-- | The relay's meeting tables: every race between parking, joining,
-- accepting and ending.  Connections are names here.
module Test.Network.RelayMeeting (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import Control.Monad (forM, replicateM)
import qualified Data.ByteString as BS
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Network.LiveRelay.Meeting

runTests :: IO Bool
runTests = do
    results <- sequence
        [ testJoinAccept, testExpiryAgainstAccept, testClaimedOutlivesExpiry, testAbandon
        , testReplaceList, testTakeOver, testControlLost, testWaitingLimit, testConcurrent ]
    pure (and results)

type Conn = String

idA, idB, idC, tok :: BS.ByteString
idA = BS.replicate 32 1
idB = BS.replicate 32 2
idC = BS.replicate 32 3
tok = BS.replicate 16 9

parked :: Meeting Conn -> Conn -> [BS.ByteString] -> IO (Parker Conn, [Conn])
parked mt name ids = atomically $ do
    p <- newParker name
    lost <- parkIds mt p ids
    pure (p, lost)

join :: Meeting Conn -> [BS.ByteString] -> BS.ByteString -> IO (Either JoinRefusal (Invitation Conn))
join mt ids t = atomically (beginJoin mt ids t "joiner")

refusal :: Either JoinRefusal (Invitation Conn) -> Maybe JoinRefusal
refusal = either Just (const Nothing)

reached :: Either JoinRefusal (Invitation Conn) -> Maybe (Conn, BS.ByteString)
reached = either (const Nothing) (\i -> Just (invParked i, invId i))

-- | A join that must have begun.
begun :: Either JoinRefusal (Invitation Conn) -> IO (Waiter Conn)
begun = either (ioError . userError . show) (pure . invWaiter)

waitFor :: Meeting Conn -> TVar Bool -> Waiter Conn -> IO (Maybe (Maybe Conn))
waitFor mt expired w = timeout 20000000 (atomically (awaitAcceptor mt expired w))

claim :: Meeting Conn -> BS.ByteString -> IO (Maybe (Waiter Conn))
claim mt = atomically . claimJoin mt

testJoinAccept :: IO Bool
testJoinAccept = do
    mt <- atomically newMeeting
    _ <- parked mt "bob" [idB, idC]
    r <- join mt [idA, idC, idB] tok
    a <- assertEq "the first parked id is joined" (Just ("bob", idC)) (reached r)
    w <- begun r
    claimed <- claim mt tok
    again <- claim mt tok
    b <- assertEq "a token is taken once" (Just "joiner", False)
        (fmap waiterJoiner claimed, maybe False (const True) again)
    given <- atomically (handOver w "acceptor")
    never <- newTVarIO False
    got <- waitFor mt never w
    c <- assertEq "the joiner gets the acceptor" (True, Just (Just "acceptor")) (given, got)
    nobody <- join mt [idA] tok
    d <- assertEq "nobody parked" (Just NobodyParked) (refusal nobody)
    pure (a && b && c && d)

-- | Time over first: the token is gone and a late ACCEPT finds nothing.
testExpiryAgainstAccept :: IO Bool
testExpiryAgainstAccept = do
    mt <- atomically newMeeting
    _ <- parked mt "bob" [idA]
    w <- begun =<< join mt [idA] tok
    over <- newTVarIO True
    got <- waitFor mt over w
    late <- claim mt tok
    given <- atomically (handOver w "acceptor")
    counts <- atomically (meetingCounts mt)
    assertEq "expired: refused, no claim, no hand over" (Just Nothing, True, False, (1, 0))
        (got, maybe True (const False) late, given, counts)

-- | ACCEPT first: the time running out changes nothing.
testClaimedOutlivesExpiry :: IO Bool
testClaimedOutlivesExpiry = do
    mt <- atomically newMeeting
    _ <- parked mt "bob" [idA]
    w <- begun =<< join mt [idA] tok
    _ <- claim mt tok
    over <- newTVarIO True
    done <- newEmptyMVar
    _ <- forkIO (atomically (awaitAcceptor mt over w) >>= putMVar done)
    given <- atomically (handOver w "acceptor")
    got <- timeout 20000000 (takeMVar done)
    assertEq "claimed before expiry: the joiner gets the acceptor"
        (True, Just (Just "acceptor")) (given, got)

testAbandon :: IO Bool
testAbandon = do
    mt <- atomically newMeeting
    _ <- parked mt "bob" [idA]
    never <- newTVarIO False
    failed <- begun =<< join mt [idA] tok
    _ <- claim mt tok
    atomically (abandonJoin mt failed)
    got <- waitFor mt never failed
    a <- assertEq "the acceptor gives up: the joiner's wait ends" (Just Nothing) got
    gone <- begun =<< join mt [idA] tok
    atomically (abandonJoin mt gone)
    late <- claim mt tok
    counts <- atomically (meetingCounts mt)
    b <- assertEq "the joiner gives up: no claim, nothing waits" (True, (1, 0))
        (maybe True (const False) late, counts)
    pure (a && b)

testReplaceList :: IO Bool
testReplaceList = do
    mt <- atomically newMeeting
    (p, _) <- parked mt "bob" [idA, idB]
    lost <- atomically (parkIds mt p [idB, idC])
    old <- join mt [idA] tok
    new <- join mt [idC] tok
    assertEq "a new list replaces the old; nobody is shut down" ([], Just NobodyParked, Just ("bob", idC))
        (lost, refusal old, reached new)

testTakeOver :: IO Bool
testTakeOver = do
    mt <- atomically newMeeting
    (old, _) <- parked mt "old" [idA, idB]
    (_, partly) <- parked mt "new" [idA]
    a <- assertEq "the older keeps what is left" [] partly
    (_, wholly) <- parked mt "newer" [idB]
    b <- assertEq "nothing left: the older is to be shut down" ["old"] wholly
    atomically (unpark mt old)
    r <- join mt [idA] tok
    s <- join mt [idB] (BS.replicate 16 8)
    c <- assertEq "the old one's end takes nothing from the new"
        (Just ("new", idA), Just ("newer", idB)) (reached r, reached s)
    pure (a && b && c)

testControlLost :: IO Bool
testControlLost = do
    mt <- atomically newMeeting
    (p, _) <- parked mt "bob" [idA]
    w <- begun =<< join mt [idA] tok
    atomically (unpark mt p)
    later <- join mt [idA] (BS.replicate 16 8)
    a <- assertEq "the ids go with the connection" (Just NobodyParked) (refusal later)
    claimed <- claim mt tok
    given <- atomically (handOver w "acceptor")
    b <- assertEq "a waiting join may still be accepted" (True, True)
        (maybe False (const True) claimed, given)
    pure (a && b)

token :: Int -> BS.ByteString
token n = BS.replicate 16 (fromIntegral n)

testWaitingLimit :: IO Bool
testWaitingLimit = do
    mt <- atomically newMeeting
    _ <- parked mt "bob" (idA : idB : map token [100 .. 113])
    _ <- parked mt "carol" [idC]
    firsts <- mapM (join mt [idA] . token) [1 .. maxWaitingPerId]
    more <- join mt [idA, idB] (token 5)
    other <- join mt [idB] (token 5)
    a <- assertEq "one id is full, another of the same connection is not"
        (replicate maxWaitingPerId Nothing, Just TooManyWaiting, Nothing)
        (map refusal firsts, refusal more, refusal other)
    same <- join mt [idC] (token 1)
    b <- assertEq "a token in use is refused" (Just TokenInUse) (refusal same)
    _ <- claim mt (token 1)
    over <- newTVarIO True
    w <- begun =<< join mt [idA] (token 6)
    full <- join mt [idA] (token 7)
    _ <- waitFor mt over w
    afterExpiry <- join mt [idA] (token 7)
    c <- assertEq "a claim and an expiry each free one place"
        (Just TooManyWaiting, Nothing) (refusal full, refusal afterExpiry)
    -- Three wait now; the other ids take the rest of the connection's places.
    rest <- mapM (\n -> join mt [token n] (token n)) [100 .. 113]
    let begunHere = length (filter ((== Nothing) . refusal) rest)
    d <- assertEq "the connection as a whole is limited" (maxWaitingPerParker - 3) begunHere
    pure (a && b && c && d)

-- | Many ACCEPTs of the same tokens against expiry: each join ends once.
testConcurrent :: IO Bool
testConcurrent = do
    mt <- atomically newMeeting
    _ <- forM [1 .. 50 :: Int] (\n -> parked mt (show n) [token n])
    outcomes <- forM [1 .. 50 :: Int] $ \n -> do
        w <- begun =<< join mt [token n] (token n)
        expired <- newTVarIO False
        waited <- newEmptyMVar
        _ <- forkIO (atomically (awaitAcceptor mt expired w) >>= putMVar waited)
        accepts <- replicateM 2 newEmptyMVar
        mapM_ (\out -> forkIO (acceptOnce mt (token n) >>= putMVar out)) accepts
        _ <- forkIO (atomically (writeTVar expired True))
        wins <- mapM (timeout 20000000 . takeMVar) accepts
        got <- timeout 20000000 (takeMVar waited)
        pure (length (filter (== Just True) wins), got)
    let agrees (wins, got) = (wins, got) == (1, Just (Just "acceptor"))
                          || (wins, got) == (0, Just Nothing)
    a <- assertEq "a join is accepted by one or expires, never both" [] (filter (not . agrees) outcomes)
    counts <- atomically (meetingCounts mt)
    b <- assertEq "nothing left waiting" 0 (snd counts)
    pure (a && b)

acceptOnce :: Meeting Conn -> BS.ByteString -> IO Bool
acceptOnce mt t = claim mt t >>= \case
    Nothing -> pure False
    Just w -> atomically (handOver w "acceptor")
