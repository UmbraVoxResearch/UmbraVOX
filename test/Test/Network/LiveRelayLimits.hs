-- SPDX-License-Identifier: Apache-2.0
-- | The relay's connection places (finding WF-05): the counting, the key an
-- address is counted under, and the two pools over real localhost TCP with
-- small limits.  Part of suite @live-relay@.
module Test.Network.LiveRelayLimits (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Places
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.Transport (connectWithTimeoutUs, recv)

runTests :: IO Bool
runTests = do
    results <- sequence
        [ testAddressKey, testOneAddress, testDrain, testFit, testPools, testSilent ]
    pure (and results)

-- | The defaults the pure tests count with.
lim :: PlaceLimits
lim = rlPlaces defaultRelayLimits

testAddressKey :: IO Bool
testAddressKey = do
    plain <- assertEq "IPv4 by address (also mapped into IPv6), IPv6 by /64"
        [ "198.51.100.7", "2001:0db8:0001:0002::/64", "2001:0db8:0001:0002::/64", "198.51.100.7" ]
        (map addressKey
            [ "198.51.100.7:40000"
            , "[2001:0db8:0001:0002:0000:0000:0000:0001]:40000"
            , "[2001:0db8:0001:0002:ffff:ffff:ffff:ffff]:40001"
            , "[0000:0000:0000:0000:0000:ffff:c633:6407]:40000" ])
    -- The exact text a TCP transport gives ('thInfo': "tcp:" first).
    real <- assertEq "a transport's text is grouped the same way"
        [ "198.51.100.7", "2001:0db8:0001:0002::/64", "2001:0db8:0001:0002::/64", "198.51.100.7" ]
        (map addressKey
            [ "tcp:198.51.100.7:40000"
            , "tcp:[2001:0db8:0001:0002:0000:0000:0000:0001]:40000"
            , "tcp:[2001:0db8:0001:0002:ffff:ffff:ffff:ffff]:40001"
            , "tcp:[0000:0000:0000:0000:0000:ffff:c633:6407]:40000" ])
    pure (plain && real)

-- | Connect from @addr@ and be parked, as often as a place is free (at
-- most @n@ times); the places taken and the counts afterwards.
fill :: String -> Int -> Places -> ([Place], Places)
fill addr n ps
    | n <= 0 = ([], ps)
    | otherwise = case takePlace lim addr ps of
        Nothing -> ([], ps)
        Just taken ->
            let (place, held) = identifyPlace lim addr taken
                (more, end) = fill addr (n - 1) held
            in (place : more, end)

testOneAddress :: IO Bool
testOneAddress = do
    let (few, afterFew) = fill "a" 16 noPlaces
        (heavy, full) = fill "a" 1000 noPlaces
        released = foldr (releasePlace "a") full heavy
    a <- assertEq "16 parked connections take no surplus" (16, (16, 0))
        (length few, poolCounts afterFew)
    b <- assertEq "one address holds 256: 32 base, 224 surplus" (256, (32, 224))
        (length heavy, poolCounts full)
    c <- assertEq "released places leave nothing behind" noPlaces released
    -- Unfinished handshakes cannot take what identified ones hold, and an
    -- address with 24 identified in the base pool has 8 places for them.
    let (_, held) = fill "a" 24 noPlaces
        silent = length (takeWhileJust (iterate (>>= takePlace lim "a") (Just held))) - 1
    d <- assertEq "24 identified leave 8 places for handshakes" 8 silent
    pure (a && b && c && d)
  where
    takeWhileJust xs = [ x | Just x <- takeWhile (/= Nothing) xs ]

-- | Greedy addresses one after the other: the surplus runs out after three,
-- and the base pool still needs 32 addresses, as before the surplus.
testDrain :: IO Bool
testDrain = do
    let drain i ps
            | fst (poolCounts ps) >= plBaseTotal lim = (i, ps)
            | otherwise = drain (i + 1) (snd (fill (show (i :: Int)) 1000 ps))
        (addresses, end) = drain 0 noPlaces
        three = foldl (\ps i -> snd (fill (show i) 1000 ps)) noPlaces [1 .. 3 :: Int]
        (fourth, _) = fill "late" 1000 three
    a <- assertEq "addresses needed to fill both pools" (32, (1024, 512)) (addresses, poolCounts end)
    b <- assertEq "surplus gone: the next address has the 32 base places" (32, True)
        (length fourth, all (== InBase) fourth)
    pure (a && b)

testFit :: IO Bool
testFit = assertEq "pools fit the descriptors, the surplus given up first"
    [(1024, 512), (1024, 256), (768, 0), (0, 0)]
    [ (plBaseTotal f, plSurplusTotal f) | n <- [65536, 1536, 1024, 100], let f = fitPlaces n lim ]

small :: PlaceLimits
small = PlaceLimits
    { plBaseTotal = 100, plBasePerAddress = 4, plSurplusTotal = 3
    , plSurplusPerAddress = 3, plHandshakeReserve = 1 }

withRelay :: Int -> RelayLimits -> (RelayServer -> RelayEntry -> IO Bool) -> IO Bool
withRelay port limits act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic limits
    started <- startRelayService rs port
    case started of
        Left e -> assertEq "relay service" "" e
        Right svc -> do
            threadDelay 50000
            ok <- act rs (RelayEntry "127.0.0.1" port (niPublic ident))
            stopRelayService svc
            pure ok

park :: RelayEntry -> Int -> IO (Either RelayError Reservation)
park entry i = do
    k <- genNodeIdentity
    relayReserve entry (niSecret k, niPublic k) (BS.pack (fromIntegral i : replicate 31 0x55))

waitPlaces :: RelayServer -> (Int, Int) -> Int -> IO (Int, Int)
waitPlaces rs want n = do
    got <- relayPlaces rs
    if got == want || n <= 0 then pure got
        else threadDelay 10000 >> waitPlaces rs want (n - 1)

-- | Real connections through both pools: one address gets the base limit
-- and the surplus, is then refused, and every place is returned.
testPools :: IO Bool
testPools = withRelay 19463 defaultRelayLimits { rlPlaces = small } $ \rs entry -> do
    parked <- mapM (park entry) [1 .. 8]
    let held = [ r | Right r <- parked ]
    counts <- relayPlaces rs
    a <- assertEq "one address: 4 base and 3 surplus, the eighth refused" (7, (4, 3))
        (length held, counts)
    mapM_ cancelReservation held
    after <- waitPlaces rs (0, 0) 500
    b <- assertEq "every place returned" (0, 0) after
    pure (a && b)

-- | A connection that never finishes its handshake holds a free base place
-- until the first-message deadline, and no longer; parked ones are not
-- affected.
testSilent :: IO Bool
testSilent = withRelay 19465 defaultRelayLimits
        { rlPlaces = small { plSurplusTotal = 0 }, rlFirstMessageSeconds = 1 } $ \rs entry -> do
    parked <- mapM (park entry) [1 .. 3]
    r <- try (connectWithTimeoutUs (5 * 1000000) "127.0.0.1" 19465)
    case r of
        Left (e :: SomeException) -> assertEq "connect" "" (show e)
        Right tcp -> do
            taken <- waitPlaces rs (4, 0) 100
            refused <- park entry 4
            a <- assertEq "a silent connection holds the last place" ((4, 0), False)
                (taken, either (const False) (const True) refused)
            ended <- timeout (5 * 1000000) (recv tcp 16)
            _ <- waitPlaces rs (3, 0) 500
            again <- park entry 4
            b <- assertEq "until the deadline: then the place is free again" (Just BS.empty, True)
                (ended, either (const False) (const True) again)
            mapM_ cancelReservation [ x | Right x <- again : parked ]
            pure (a && b)
