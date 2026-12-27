-- SPDX-License-Identifier: Apache-2.0
-- | The decision on a knock, over every combination of its facts.
module Test.App.CardDecision (runTests) where

import qualified Data.ByteString as BS

import Test.Util (assertEq)
import UmbraVox.App.CardDecision
import UmbraVox.Identity.Card (CardKind(..))

runTests :: IO Bool
runTests = do
    putStrLn "[CardDecision] Running knock decision tests..."
    results <- sequence [testAcceptedOnlyOneWay, testRefusals, testAsked, testRelation]
    let passed = length (filter id results)
    putStrLn $ "[CardDecision] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

bools :: [Bool]
bools = [False, True]

cards :: [Maybe (CardKind, Bool)]
cards = Nothing : [ Just (k, ask) | k <- [CardOneUse, CardReusable], ask <- bools ]

everything :: [KnockFacts]
everything =
    [ KnockFacts own blocked relation on card waiting full others
    | own <- bools, blocked <- bools, relation <- [minBound .. maxBound], on <- bools, card <- cards
    , waiting <- bools, full <- bools, others <- bools ]

plain :: KnockFacts
plain = KnockFacts False False Unknown True (Just (CardOneUse, False)) False False False

testAcceptedOnlyOneWay :: IO Bool
testAcceptedOnlyOneWay = do
    a <- assertEq "all combinations" 960 (length everything)
    b <- assertEq "one of them is accepted at once" [plain] (filter ((== AcceptAtOnce) . decideKnock) everything)
    pure (a && b)

testRefusals :: IO Bool
testRefusals = assertEq "each refusal"
    (map Refuse [RefuseOwnKey, RefuseBlocked, RefuseRequestsOff, RefuseDeadCard, RefuseWaiting, RefuseFull])
    (map decideKnock
        [ plain { kfOwnKey = True }, plain { kfBlocked = True }, plain { kfRequestsOn = False }
        , plain { kfCard = Nothing }, plain { kfWaiting = True }, plain { kfFull = True } ])

testAsked :: IO Bool
testAsked = do
    a <- assertEq "ticked, several, changed key, others waiting" (replicate 5 AskFirst)
            (map decideKnock
                [ plain { kfCard = Just (CardOneUse, True) }, plain { kfCard = Just (CardReusable, False) }
                , plain { kfCard = Just (CardReusable, True) }, plain { kfRelation = ChangedContact }
                , plain { kfOthersWait = True } ])
    b <- assertEq "a contact is no request" AlreadyContact (decideKnock plain { kfRelation = SameContact })
    c <- assertEq "a block goes before the contact" (Refuse RefuseBlocked)
            (decideKnock plain { kfRelation = SameContact, kfBlocked = True })
    pure (and [a, b, c])

testRelation :: IO Bool
testRelation = do
    let k = BS.replicate 32
        known = [(k 1, k 2)]
    assertEq "both keys, one of them, none" [SameContact, ChangedContact, ChangedContact, Unknown]
        [ relationOf known (k 1) (k 2), relationOf known (k 1) (k 9), relationOf known (k 9) (k 2)
        , relationOf known (k 3) (k 4) ]
