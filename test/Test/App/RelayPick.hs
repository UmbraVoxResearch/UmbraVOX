-- SPDX-License-Identifier: Apache-2.0
-- | The rules for drawing the own relay, attack cases included.
module Test.App.RelayPick (runTests) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.List as List
import Data.Word (Word64, Word8)

import Test.Util (assertEq)
import UmbraVox.App.RelayPick

runTests :: IO Bool
runTests = do
    putStrLn "[RelayPick] Running relay drawing tests..."
    results <- sequence
        [ testNetworks, testOneNetworkFlood, testNetworkGivesWay, testBounds, testAddressKept, testHosts, testStale
        , testFirstDraw, testChoiceWins, testOwnAndForbidden, testProvisional, testMoreSources
        , testAway, testAwayDays, testDrawnAddress, testFurtherCodes, testLife, testKnockedOver
        , testLimitTable, testNeverAnswered, testAnsweredStays, testUnansweredElsewhere, testUnansweredBound
        , testUnansweredOthers, testPairNetworks, testStandbyNotContact, testStandbyServes, testBothAway
        , testTakeover, testTakeoverLimits
        , testTakeoverOfTwo, testNinthHelper, testTellerBound, testUnnamedGoes, testOlderPreferred, testClaim
        , testToldAddress, testClockAhead, testDeadStandby
        ]
    let passed = length (filter id results)
    putStrLn $ "[RelayPick] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

t0, day :: Word64
t0 = 1800000000
day = 86400

key :: Int -> ByteString
key n = BS.replicate 32 (fromIntegral n :: Word8)

zeros :: ByteString
zeros = BS.replicate 32 0

heard :: String -> Int -> Heard
heard host n = Heard host 7855 (key n) zeros

-- | Relay @n@ in a network of its own.
relay :: Int -> Heard
relay n = heard ("11." ++ show n ++ ".0.1") n

hear :: RelaySource -> [Int] -> RelayState -> RelayState
hear src ns st = List.foldl' (\s n -> hearRelay t0 src (relay n) s) st ns

env :: Word64 -> Env
env now = Env now [] (const Nothing)

dice :: Dice
dice = Dice 0 0

at :: Word64 -> RelayState -> Decision
at now = decide (env now) dice

drawnKey :: RelayState -> Maybe ByteString
drawnKey = fmap drKey . rsDrawn

keysOf :: [KnownRelay] -> [ByteString]
keysOf = map krKey

testNetworks :: IO Bool
testNetworks = do
    let none = const Nothing
        same a b = relayNetwork none a == relayNetwork none b
        table =
            [ ("11.1.0.1", "11.1.200.9", True), ("11.1.0.1", "11.2.0.1", False)
            , ("2001:470::1", "2001:470:ffff::9", True), ("2001:470::1", "2001:471::1", False)
            , ("::ffff:11.1.0.1", "11.1.9.9", True), ("2002:b01:1::1", "11.1.9.9", True)
            , ("a.example.org", "b.example.org", False), ("A.example.org.", "a.example.org", True) ]
    a <- assertEq "what is one network" [ x | (_, _, x) <- table ] [ same p q | (p, q, _) <- table ]
    let resolve name = if name == "a.example.org" then Just "11.1.3.3" else Nothing
    b <- assertEq "a resolved name is in its address's network" True
            (relayNetwork resolve "a.example.org" == relayNetwork resolve "11.1.0.1")
    pure (a && b)

testOneNetworkFlood :: IO Bool
testOneNetworkFlood = do
    let flood = [ heard ("11.9." ++ show n ++ ".1") n | n <- [1 .. 50] ]
        st = List.foldl' (flip (hearRelay t0 FromRelay)) (hear FromEntryCode [60] emptyRelayState) flood
    a <- assertEq "one network keeps two relays" 3 (length (rsKnown st))
    b <- assertEq "and is one candidate" [key 60, key 1] (keysOf (candidates (env t0) st))
    pure (a && b)

testNetworkGivesWay :: IO Bool
testNetworkGivesWay = do
    let inNet n = heard ("11.9." ++ show n ++ ".1") n
        full = List.foldl' (flip (hearRelay t0 FromDHT)) emptyRelayState (map inNet [1, 2])
        st = hearRelay t0 FromEntryCode (inNet 3) full
    a <- assertEq "a more trusted relay gets in where its network is full" (True, 2)
            (key 3 `elem` keysOf (rsKnown st), length (rsKnown st))
    b <- assertEq "and is the network's candidate" [key 3] (keysOf (candidates (env t0) st))
    pure (a && b)

testBounds :: IO Bool
testBounds = do
    let flooded = hear FromDHT [1 .. 40] emptyRelayState
        full = hear FromContact [31 .. 38] (hear FromDHT [21 .. 28] (hear FromRelay [11 .. 18] emptyRelayState))
        better = hear FromEntryCode [50] full
        mine = hear FromUser [101 .. 120] full
    a <- assertEq "one source fills at most its share" maxRelaysPerSource (length (rsKnown flooded))
    b <- assertEq "at most the bound in all" maxKnownRelays (length (rsKnown full))
    c <- assertEq "a more trusted source pushes out a less trusted one" (True, maxKnownRelays)
            (key 50 `elem` keysOf (rsKnown better), length (rsKnown better))
    d <- assertEq "the user's own are counted apart" (maxKnownRelays + maxEnteredRelays)
            (length (rsKnown mine))
    e <- assertEq "the result is storable" [True, True, True] (map relayStateValid [full, better, mine])
    pure (and [a, b, c, d, e])

testAddressKept :: IO Bool
testAddressKept = do
    let st = hear FromEntryCode [1] emptyRelayState
        moved src = map krHost (rsKnown (hearRelay t0 src (heard "11.200.0.1" 1) st))
    a <- assertEq "a less trusted source moves nothing" [["11.1.0.1"], ["11.1.0.1"]]
            (map moved [FromRelay, FromContact])
    b <- assertEq "an equal or better one does" [["11.200.0.1"], ["11.200.0.1"]]
            (map moved [FromEntryCode, FromUser])
    pure (a && b)

testHosts :: IO Bool
testHosts = do
    let kept src h = length (rsKnown (hearRelay t0 src (heard h 1) emptyRelayState))
    a <- assertEq "others cannot name loopback or junk" [0, 0, 0] (map (kept FromRelay) ["127.0.0.1", "::1", "a b"])
    b <- assertEq "the user can name loopback" 1 (kept FromUser "127.0.0.1")
    pure (a && b)

testStale :: IO Bool
testStale = do
    let st = hear FromDHT [1] (hear FromUser [2] emptyRelayState)
        later = hearRelay (t0 + 61 * day) FromDHT (relay 3) st
    assertEq "not heard for 60 days is dropped, the user's stay" [key 2, key 3] (keysOf (rsKnown later))

testFirstDraw :: IO Bool
testFirstDraw = do
    let st = hear FromEntryCode [1, 2, 3] emptyRelayState
        d = decide (env t0) (Dice 4 (60 * day)) st
    a <- assertEq "drawn by the dice" (Just (key 2), Just FirstDraw) (drawnKey (dcState d), dcDrew d)
    b <- assertEq "life of 60 to 120 days, not counted" (Just (t0 + 120 * day), [])
            (drUntil <$> rsDrawn (dcState d), rsDraws (dcState d))
    let again = at (t0 + day) (dcState d)
    c <- assertEq "and kept" (Just (key 2), Nothing) (drawnKey (dcState again), dcDrew again)
    e <- assertEq "nothing known, nothing drawn" NoRelay (dcChoice (at t0 emptyRelayState))
    pure (and [a, b, c, e])

testChoiceWins :: IO Bool
testChoiceWins = do
    let drawn = dcState (at t0 (hear FromEntryCode [1] emptyRelayState))
        d = at t0 (hear FromUser [2] drawn)
        chosen = case dcChoice d of
            Chosen ks -> keysOf ks
            _ -> []
    a <- assertEq "the user's choice wins" [key 2] chosen
    b <- assertEq "nothing is drawn" Nothing (dcDrew d)
    pure (a && b)

testOwnAndForbidden :: IO Bool
testOwnAndForbidden = do
    let st = hear FromEntryCode [1, 2] emptyRelayState
        mine = decide (Env t0 [key 1] (const Nothing)) dice st
        drawn = dcState (at t0 st)
        banned = at t0 (forbidRelay (key 1) drawn)
        all' = at t0 (forbidRelay (key 2) (dcState banned))
    a <- assertEq "never itself" (Just (key 2)) (drawnKey (dcState mine))
    b <- assertEq "a forbidden one is replaced at once" (Just (key 2), Just Unusable)
            (drawnKey (dcState banned), dcDrew banned)
    c <- assertEq "all forbidden" (NoRelay, Nothing) (dcChoice all', drawnKey (dcState all'))
    pure (and [a, b, c])

testProvisional :: IO Bool
testProvisional = do
    let linked = at t0 (hear FromContact [1] emptyRelayState)
        other = at t0 (hear FromEntryCode [2] (dcState linked))
        both = at t0 (hear FromEntryCode [1] (hear FromContact [1] emptyRelayState))
    a <- assertEq "only a link: provisional, not counted" (Just True, [])
            (provisionalOf linked, rsDraws (dcState linked))
    b <- assertEq "replaced at the first other one" (Just (key 2), Just ProvisionalGivesWay, Just False)
            (drawnKey (dcState other), dcDrew other, provisionalOf other)
    c <- assertEq "also in an entry code: not provisional" (Just False) (provisionalOf both)
    let many = hear FromContact [3 .. 9] (dcState other)
    d <- assertEq "links are never candidates beside another" [key 2] (map krKey (candidates (env t0) many))
    pure (and [a, b, c, d])
  where
    provisionalOf d = case dcChoice d of
        Own _ p -> Just p
        _ -> Nothing

testMoreSources :: IO Bool
testMoreSources = do
    let first = dcState (at t0 (hear FromEntryCode [1] emptyRelayState))
        one = hear FromRelay [2] first
        two = hear FromDHT [3] one
        early = at t0 two
        redrawn = decide (env (t0 + day)) (Dice 2 0) two
        later = at (t0 + 9 * day) (hear FromRelay [4] (dcState redrawn))
    a <- assertEq "one further source: kept" Nothing (dcDrew (at (t0 + day) one))
    b <- assertEq "within 24 hours: kept" Nothing (dcDrew early)
    c <- assertEq "two further sources: drawn again" (Just (key 3), Just MoreSources)
            (drawnKey (dcState redrawn), dcDrew redrawn)
    d <- assertEq "once only" Nothing (dcDrew later)
    pure (and [a, b, c, d])

-- | Tries of relay 1 fail on each of these days after 't0'.
failOn :: [Word64] -> RelayState -> RelayState
failOn days st = List.foldl' (\s n -> relayFailed (t0 + n * day) (key 1) s) st days

testAway :: IO Bool
testAway = do
    let first = dcState (at t0 (hear FromEntryCode [1, 2] emptyRelayState))
        down = failOn [1, 2, 3] first
        back = relayReached (t0 + 4 * day) (key 1) down
        alone = failOn [1, 2, 3] (dcState (at t0 (hear FromEntryCode [1] emptyRelayState)))
        gone = at (t0 + 8 * day) down
        stayed = at (t0 + 20 * day) alone
    a <- assertEq "not before 7 days" Nothing (dcDrew (at (t0 + 8 * day - 1) down))
    b <- assertEq "replaced after 7 days away" (Just (key 2), Just LongAway) (drawnKey (dcState gone), dcDrew gone)
    c <- assertEq "reached again: kept" Nothing (dcDrew (at (t0 + 20 * day) back))
    d <- assertEq "with no other it stays" (Just (key 1), Nothing) (drawnKey (dcState stayed), dcDrew stayed)
    pure (and [a, b, c, d])

testAwayDays :: IO Bool
testAwayDays = do
    let first = dcState (at t0 (hear FromEntryCode [1, 2] emptyRelayState))
        twice = failOn [1, 9] first
        oneDay = relayFailed (t0 + day + 60) (key 1) (failOn [1, 1] first)
        days st = fmap flDays (drFailing =<< rsDrawn st)
    a <- assertEq "one failure, a week closed, one failure: kept" Nothing (dcDrew (at (t0 + 9 * day) twice))
    b <- assertEq "days are counted, not tries" (Just 1, Just 2) (days oneDay, days twice)
    c <- assertEq "a third day replaces it" (Just LongAway) (dcDrew (at (t0 + 10 * day) (failOn [10] twice)))
    e <- assertEq "it is storable" True (relayStateValid twice)
    pure (and [a, b, c, e])

testDrawnAddress :: IO Bool
testDrawnAddress = do
    let first = dcState (at t0 (hear FromRelay [1] emptyRelayState))
        hint src st = map krHost (rsKnown (hearRelay t0 src (heard "11.200.0.1" 1) st))
    a <- assertEq "a drawn relay that answers is not moved" (replicate 4 ["11.1.0.1"])
            (map (`hint` first) [FromRelay, FromDHT, FromContact, FromEntryCode])
    b <- assertEq "one that fails is not either: the address is only claimed"
            (replicate 2 (["11.1.0.1"], [("11.200.0.1", 7855)]))
            [ (hint src failing, claimsAfter src failing) | src <- [FromRelay, FromDHT] ]
    c <- assertEq "the user and a newer code move it" (["11.200.0.1"], [["11.200.0.1"]])
            ( hint FromUser first
            , [ map krHost (rsKnown (hearNewerCode t0 (heard "11.200.0.1" 1) first)) ] )
    d <- assertEq "one not drawn takes an equal source" ["11.200.0.1"]
            (hint FromRelay (hear FromRelay [1] emptyRelayState))
    pure (and [a, b, c, d])
  where
    failing = failOn [1] (dcState (at t0 (hear FromRelay [1] emptyRelayState)))
    claimsAfter src st = concatMap krClaims (rsKnown (hearRelay t0 src (heard "11.200.0.1" 1) st))

testFurtherCodes :: IO Bool
testFurtherCodes = do
    let code n st = holdCode (HeldCode (key (100 + n)) 1 (t0 + 90 * day)) (hear FromEntryCode [n] st)
        first = dcState (at t0 (code 1 emptyRelayState))
        drew st = dcDrew (at (t0 + day) st)
    a <- assertEq "one further signer alone: kept" Nothing (drew (code 2 first))
    b <- assertEq "a further signer and a relay's answer" (Just MoreSources)
            (drew (hear FromRelay [30] (code 2 first)))
    c <- assertEq "two further signers" (Just MoreSources) (drew (code 3 (code 2 first)))
    d <- assertEq "the same signer again and a relay's answers: kept" Nothing
            (drew (hear FromRelay [30, 31, 32] (code 1 first)))
    e <- assertEq "once only" Nothing
            (dcDrew (at (t0 + 9 * day) (code 4 (dcState (at (t0 + day) (code 3 (code 2 first)))))))
    pure (and [a, b, c, d, e])

testLife :: IO Bool
testLife = do
    let first = dcState (at t0 (hear FromEntryCode [1, 2] emptyRelayState))
        over = at (t0 + 60 * day) first
    a <- assertEq "kept to the end of its life" Nothing (dcDrew (at (t0 + 60 * day - 1) first))
    b <- assertEq "then another" (Just (key 2), Just LifeOver) (drawnKey (dcState over), dcDrew over)
    pure (a && b)

-- | A relay that is knocked over again and again: every one drawn fails from
-- the next day on.
testKnockedOver :: IO Bool
testKnockedOver = do
    let start = hear FromRelay [11 .. 16] (hear FromEntryCode [1 .. 6] emptyRelayState)
        step (st, days) n =
            let now = t0 + n * day
                failed = maybe st (\k -> relayFailed now k st) (drawnKey st)
                d = at now failed
            in (dcState d, maybe days (const (days ++ [n])) (dcDrew d))
    assertEq "one in 24 hours, three in 30 days" [0, 8, 16, 24, 38, 46, 54]
        (snd (List.foldl' step (start, []) [0 .. 59]))

testLimitTable :: IO Bool
testLimitTable = do
    let table =
            [ ([], True), ([t0 - day + 1], False), ([t0 - day], True)
            , ([t0 - 2 * day, t0 - 3 * day], True)
            , ([t0 - 2 * day, t0 - 3 * day, t0 - 29 * day], False)
            , ([t0 - 2 * day, t0 - 3 * day, t0 - 30 * day], True)
            , ([t0 + 5 * day], False) ]
    assertEq "draw limits" (map snd table) (map (drawAllowed t0 . fst) table)

-- | A code's relays @ns@, one drawn at 't0', and the drawn one failing from
-- @after@ seconds later.
silentFrom :: Word64 -> [Int] -> RelayState
silentFrom after ns = relayFailed (t0 + after) (key 1) (dcState (at t0 (hear FromEntryCode ns emptyRelayState)))

testNeverAnswered :: IO Bool
testNeverAnswered = do
    let st = silentFrom 5 [1, 2]
        due = t0 + 5 + 300
        d = at due st
    a <- assertEq "kept until it has failed for 5 minutes" (Just (key 1), Nothing, False)
            (drawnKey (dcState (at (due - 1) st)), dcDrew (at (due - 1) st), unansweredDue (env (due - 1)) st)
    b <- assertEq "then the other one of the code, although drawn within 24 hours, and not counted"
            (Just (key 2), Just NeverAnswered, [], True)
            (drawnKey (dcState d), dcDrew d, rsDraws (dcState d), unansweredDue (env due) st)
    c <- assertEq "it is storable" True (relayStateValid (dcState d))
    pure (and [a, b, c])

testAnsweredStays :: IO Bool
testAnsweredStays = do
    let late = silentFrom 601 [1, 2]
        edge = silentFrom 600 [1, 2]
        reached = relayFailed (t0 + 3600) (key 1) (relayReached (t0 + 3000) (key 1) (silentFrom 5 [1, 2]))
    a <- assertEq "failing within 10 minutes of the draw is no answer; later it is today's rules"
            (Just NeverAnswered, Nothing) (dcDrew (at (t0 + 3600) edge), dcDrew (at (t0 + 3600) late))
    b <- assertEq "one that answered and fails later is kept for 7 days" (Nothing, False)
            (dcDrew (at (t0 + 9000) reached), unansweredDue (env (t0 + 9000)) reached)
    pure (a && b)

testUnansweredElsewhere :: IO Bool
testUnansweredElsewhere = do
    let failed st = relayFailed (t0 + 5) (key 1) (dcState (at t0 st))
        others = failed (hear FromEntryCode [1] emptyRelayState)
        widened = List.foldl' (\s src -> hear src [2] s) others [FromRelay, FromDHT, FromContact]
        linked = failed (hear FromContact [1] emptyRelayState)
        entries = hear FromUser [1] (silentFrom 5 [1, 2])
        drew = dcDrew . at (t0 + 3600)
    a <- assertEq "no other relay of an entry code: it stays" (Just (key 1), Nothing)
            (drawnKey (dcState (at (t0 + 3600) others)), drew others)
    b <- assertEq "relays of other sources do not count" Nothing (drew widened)
    c <- assertEq "a provisional relay keeps its rules" (Nothing, False)
            (drew linked, unansweredDue (env (t0 + 3600)) linked)
    d <- assertEq "a relay the user entered is never replaced" (Nothing, False)
            (drew entries, unansweredDue (env (t0 + 3600)) entries)
    pure (and [a, b, c, d])

-- | Four relays of a code, none of which ever answers: the state after each
-- hour, and why it was drawn.
silentHours :: Word64 -> RelayState -> [(Maybe DrawReason, RelayState)]
silentHours n st
    | n == 0 = []
    | otherwise = (dcDrew d, dcState d) : silentHours (n - 1) failed
  where
    now = maybe t0 ((+ 3600) . drDrawn) (rsDrawn st)
    d = at now st
    failed = maybe (dcState d) (\k -> relayFailed (now + 5) k (dcState d)) (drawnKey (dcState d))

testUnansweredBound :: IO Bool
testUnansweredBound = do
    let hours = silentHours 6 (hear FromEntryCode [1, 2, 3, 4] emptyRelayState)
        states = map snd hours
        lastSt = last states
        since = maybe t0 drDrawn (rsDrawn lastSt)
        week = at (since + 8 * day) (relayFailed (since + 2 * day) k (relayFailed (since + day) k lastSt))
        k = maybe zeros id (drawnKey lastSt)
    a <- assertEq "three such draws follow the first, then it is kept"
            [Just FirstDraw, Just NeverAnswered, Just NeverAnswered, Just NeverAnswered, Nothing, Nothing]
            (map fst hours)
    b <- assertEq "all four of the code are tried" 4 (length (List.nub (map drawnKey (take 4 states))))
    c <- assertEq "none of them counted" [] (rsDraws lastSt)
    e <- assertEq "after that the 7 days hold" (Just LongAway) (dcDrew week)
    f <- assertEq "and every state is storable" True (all relayStateValid states)
    pure (and [a, b, c, e, f])

-- | An answer ends the run: the count starts again.
testUnansweredOthers :: IO Bool
testUnansweredOthers = do
    let third = snd (last (silentHours 4 (hear FromEntryCode [1, 2, 3, 4] emptyRelayState)))
        k = maybe zeros id (drawnKey third)
        since = maybe t0 drDrawn (rsDrawn third)
        back = relayReached (since + 60) k third
        silentAgain = relayFailed (since + 120) k back
    a <- assertEq "at the bound it is kept" Nothing (dcDrew (at (since + 7200) third))
    b <- assertEq "after an answer the bound is free again" (Just NeverAnswered)
            (dcDrew (at (since + 7200) silentAgain))
    pure (a && b)

-- | Relay 1 drawn, relay 2 its standby, relay 3 a further one.
paired :: RelayState
paired = dcState (at t0 (hear FromEntryCode [1, 2, 3] emptyRelayState))

testPairNetworks :: IO Bool
testPairNetworks = do
    let near = hearRelay t0 FromEntryCode (heard "11.1.9.9" 9) (hear FromEntryCode [1] emptyRelayState)
        alone = at t0 (hear FromEntryCode [1] emptyRelayState)
    a <- assertEq "own and standby" [key 1, key 2] (pairKeys paired)
    b <- assertEq "only the own one is waited at" [key 1] (servingKeys paired)
    c <- assertEq "no standby from the same network, none with one relay" ([key 1], [key 1])
            (pairKeys (dcState (at t0 near)), pairKeys (dcState alone))
    d <- assertEq "it is storable" True (relayStateValid paired)
    pure (and [a, b, c, d])

testStandbyNotContact :: IO Bool
testStandbyNotContact = do
    let st = hear FromContact [2, 3] (hear FromEntryCode [1] emptyRelayState)
    assertEq "a contact's or a link's relay is never the standby" [key 1] (pairKeys (dcState (at t0 st)))

-- | A try at each of these seconds after @start@ fails at each relay of @ns@.
failingAt :: Word64 -> [Int] -> [Word64] -> RelayState -> RelayState
failingAt start ns offsets st =
    List.foldl' (\s (o, n) -> relayFailed (start + o) (key n) s) st [ (o, n) | o <- offsets, n <- ns ]

testStandbyServes :: IO Bool
testStandbyServes = do
    let early = failingAt t0 [1] [10, 100] paired
        down = failingAt t0 [1] [190] early
        gap = failingAt t0 [1] [10, 1000] paired
        back = relayReached (t0 + 300) (key 1) down
        serving s = servingKeys (dcState s)
    a <- assertEq "not before 3 minutes of failure" [key 1] (servingKeys early)
    b <- assertEq "then the standby, with the own one beside it" [key 2, key 1] (servingKeys down)
    c <- assertEq "a gap (no network, asleep) starts anew" [key 1] (servingKeys gap)
    d <- assertEq "back after 10 minutes of answering" ([key 2, key 1], [key 1])
            (serving (at (t0 + 899) back), serving (at (t0 + 900) back))
    e <- assertEq "a failure meanwhile starts the 10 minutes anew" [key 2, key 1]
            (serving (at (t0 + 900) (relayReached (t0 + 500) (key 1) (failingAt t0 [1] [400] back))))
    f <- assertEq "it is storable" True (relayStateValid back)
    pure (and [a, b, c, d, e, f])

testBothAway :: IO Bool
testBothAway = do
    let start = t0 + day
        down = failingAt start [1, 2] [0, 90 .. 3600] paired
        d = at (start + 3600) down
        full = down { rsDraws = [t0 - 2 * day, t0 - 3 * day, t0 - 4 * day] }
    a <- assertEq "not before an hour" Nothing (dcDrew (at (start + 3599) down))
    b <- assertEq "then one new draw, counted" (Just (key 3), Just BothAway, [start + 3600])
            (drawnKey (dcState d), dcDrew d, rsDraws (dcState d))
    c <- assertEq "and no second one" Nothing (dcDrew (at (start + 3601) (dcState d)))
    e <- assertEq "three in 30 days hold" Nothing (dcDrew (at (start + 3600) full))
    f <- assertEq "one in 24 hours holds" Nothing
            (dcDrew (at (start + 3600) down { rsDraws = [start] }))
    pure (and [a, b, c, e, f])

-- | The own relay failing for 3 hours from @start@, the standby serving.
ownDown :: Word64 -> [Int] -> RelayState -> RelayState
ownDown start ns = failingAt start ns [0, 90 .. 10800]

testTakeover :: IO Bool
testTakeover = do
    let start = t0 + day
        down = ownDown start [1] paired
        d = at (start + 10800) down
        new = dcState d
        back = relayReached (start + 9000) (key 1) down
    a <- assertEq "not at 2 h 59" Nothing (dcDrew (at (start + 10799) down))
    b <- assertEq "at 3 h the standby is the own relay, and another one the standby"
            (Just StandbyTakesOver, [key 2, key 3], [start + 10800], noWatch)
            (dcDrew d, pairKeys new, rsDraws new, rsWatch new)
    c <- assertEq "it is storable" True (relayStateValid new)
    -- Closed after ten minutes and started again two hours later.
    let again = failingAt (start + 7200) [1] [0, 90 .. 3600]
            ((failingAt start [1] [0, 90 .. 540] paired) { rsWatch = noWatch })
        soon = failingAt (start + 10800) [1] [0, 90 .. 1710]
            ((failingAt start [1] [0, 90 .. 540] paired) { rsWatch = noWatch })
    f <- assertEq "a restart does not start the hours again" (Just StandbyTakesOver)
            (dcDrew (at (start + 10800) again))
    g <- assertEq "but half an hour of failing now is needed" Nothing (dcDrew (at (start + 12510) soon))
    e <- assertEq "drawn back before 3 hours: no change" (Nothing, [key 1, key 2])
            (dcDrew (at (start + 10800) back), pairKeys (dcState (at (start + 10800) back)))
    pure (and [a, b, c, e, f, g])

testTakeoverLimits :: IO Bool
testTakeoverLimits = do
    let start = t0 + day
        now = start + 10800
        down = ownDown start [1] paired
        both = ownDown start [1, 2] paired
        twice = [start - 2 * day, start - 3 * day]
    a <- assertEq "the standby failing too: not this rule" (Just BothAway) (dcDrew (at now both))
    b <- assertEq "none within 24 hours" Nothing (dcDrew (at now down { rsDraws = [start] }))
    c <- assertEq "not as the third in 30 days, which is left for both away" (Nothing, Just BothAway)
            (dcDrew (at now down { rsDraws = twice }), dcDrew (at now both { rsDraws = twice }))
    pure (and [a, b, c])

testTakeoverOfTwo :: IO Bool
testTakeoverOfTwo = do
    let start = t0 + day
        two = dcState (at t0 (hear FromEntryCode [1, 2] emptyRelayState))
    assertEq "no other relay: the old one is the standby" [key 2, key 1]
        (pairKeys (dcState (at (start + 10800) (ownDown start [1] two))))

answer :: Word64 -> Int -> [Int] -> RelayState -> RelayState
answer now teller ns = hearAnswer now (key teller) [ (FromRelay, relay n) | n <- ns ]

testNinthHelper :: IO Bool
testNinthHelper = do
    let full = hear FromRelay [11 .. 18] emptyRelayState
        after = answer (t0 + day) 99 [50] full
    assertEq "a ninth helper gets in" (maxRelaysPerSource, True)
        (length (rsKnown after), key 50 `elem` keysOf (rsKnown after))

testTellerBound :: IO Bool
testTellerBound = do
    let one = answer t0 99 [1 .. 5] emptyRelayState
        two = answer t0 99 [6 .. 8] one
        three = answer t0 99 [9 .. 10] two
        other = answer t0 98 [9 .. 10] three
    assertEq "2 new per answer, 3 per teller, another teller counts apart" [2, 3, 3, 5]
        (map (length . rsKnown) [one, two, three, other])

testUnnamedGoes :: IO Bool
testUnnamedGoes = do
    let st = hear FromRelay [2] (hear FromEntryCode [1] emptyRelayState)
        left now = keysOf (rsKnown (dropStale now st))
    assertEq "one only a relay named goes after 7 days unnamed" ([key 1, key 2], [key 1])
        (left (t0 + 7 * day - 1), left (t0 + 7 * day))

testOlderPreferred :: IO Bool
testOlderPreferred = do
    let st = hearRelay (t0 + 3 * day) FromEntryCode (relay 2) (hear FromEntryCode [1] emptyRelayState)
    assertEq "a relay known for 3 days is preferred" (Just (key 1))
        (drawnKey (dcState (decide (env (t0 + 3 * day)) (Dice 1 0) st)))

testClaim :: IO Bool
testClaim = do
    let proved = relayReached t0 (key 1) (hear FromRelay [1] emptyRelayState)
        wrong = hearRelay t0 FromRelay (heard "11.200.0.1" 1) proved
        at' st = [ (krHost k, krClaims k) | k <- rsKnown st ]
    a <- assertEq "a claim never replaces a proved address" [("11.1.0.1", [("11.200.0.1", 7855)])] (at' wrong)
    b <- assertEq "an address nobody claimed is not taken" (at' wrong)
            (at' (claimProved t0 (key 1) ("11.201.0.1", 7855) wrong))
    c <- assertEq "the claimed one, once the key was proved there" [("11.200.0.1", [])]
            (at' (claimProved t0 (key 1) ("11.200.0.1", 7855) wrong))
    pure (and [a, b, c])

testToldAddress :: IO Bool
testToldAddress = do
    let st = answer t0 99 [1, 2] emptyRelayState
        elsewhere = [ (FromRelay, heard "11.200.0.1" 1), (FromRelay, heard "11.201.0.1" 2) ]
        other = hearAnswer (t0 + day) (key 98) elsewhere st
        first = hearAnswer (t0 + day) (key 99) elsewhere st
        at' s = [ (krHost k, length (krClaims k), krLast k) | k <- rsKnown s ]
    a <- assertEq "another relay's word for an address is only a claim, and renews nothing"
            [("11.1.0.1", 1, t0), ("11.2.0.1", 1, t0)] (at' other)
    b <- assertEq "the relay that first named it moves it" ["11.200.0.1", "11.201.0.1"]
            (map krHost (rsKnown first))
    pure (a && b)

testClockAhead :: IO Bool
testClockAhead = do
    let ahead = relayFailed (t0 + 8 * 3600) (key 1) paired
        down = failingAt t0 [1] [0, 60 .. 300] ahead
        late = dcState (at t0 paired { rsDraws = [t0 + 10 * day] })
    a <- assertEq "a run from a clock that was ahead starts anew" True (waAway (rsWatch down))
    b <- assertEq "a draw from then counts as made now" [t0] (rsDraws late)
    c <- assertEq "it is storable" True (relayStateValid down)
    pure (a && b && c)

testDeadStandby :: IO Bool
testDeadStandby = do
    let now = t0 + 2 * day + 20
        fails = failingAt t0 [2] [10, day + 10, 2 * day + 10]
        after st = pairKeys (dcState (at now st))
        two = dcState (at t0 (hear FromEntryCode [1, 2] emptyRelayState))
        answered = failingAt t0 [2] [2 * day + 10]
            (relayReached (t0 + day + 100) (key 2) (failingAt t0 [2] [10, day + 10] paired))
    a <- assertEq "a standby that failed on 3 days is replaced" [key 1, key 3] (after (fails paired))
    b <- assertEq "no draw is counted" [] (rsDraws (dcState (at now (fails paired))))
    c <- assertEq "not after 2 days, nor with an answer in between" ([key 1, key 2], [key 1, key 2])
            (after (failingAt t0 [2] [10, 20, day + 10] paired), after answered)
    d <- assertEq "with no other relay it stays" [key 1, key 2] (after (fails two))
    e <- assertEq "it is storable" True (relayStateValid (fails paired))
    pure (and [a, b, c, d, e])
