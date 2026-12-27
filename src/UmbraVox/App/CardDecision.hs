-- SPDX-License-Identifier: Apache-2.0
-- | What becomes of a valid knock with one of our cards.  Pure.
--
-- Only a card for one person, not set to "Ask me first", is accepted without
-- the user.  The acceptance itself must use the card up in the write that
-- adds the contact ('UmbraVox.Identity.Store.identityStoreAcceptRequest'),
-- so that of two knocks at once one is refused.
module UmbraVox.App.CardDecision
    ( KnockFacts(..)
    , Relation(..)
    , Verdict(..)
    , Refusal(..)
    , relationOf
    , decideKnock
    ) where

import Data.ByteString (ByteString)

import UmbraVox.Identity.Card (CardKind(..))

-- | How the knocking keys stand to the stored contacts.
data Relation
    = Unknown
    | SameContact      -- ^ both keys are one contact's
    | ChangedContact   -- ^ one key is a contact's and the other is not
    deriving stock (Eq, Show, Enum, Bounded)

data KnockFacts = KnockFacts
    { kfOwnKey      :: !Bool
    , kfBlocked     :: !Bool
    , kfRelation    :: !Relation
    , kfRequestsOn  :: !Bool
    , kfCard        :: !(Maybe (CardKind, Bool))
      -- ^ the live, unused card knocked with and its "Ask me first";
      -- 'Nothing' when it has ended.  The general card is several people.
    , kfWaiting     :: !Bool  -- ^ this key already waits
    , kfFull        :: !Bool  -- ^ the request table or the card's share is full
    , kfOthersWait  :: !Bool  -- ^ somebody else waits on this card
    } deriving stock (Eq, Show)

data Refusal
    = RefuseOwnKey
    | RefuseBlocked
    | RefuseRequestsOff
    | RefuseDeadCard
    | RefuseWaiting
    | RefuseFull
    deriving stock (Eq, Show)

data Verdict
    = AcceptAtOnce
    | AskFirst
    | AlreadyContact   -- ^ not a request: the contact's session
    | Refuse !Refusal
    deriving stock (Eq, Show)

-- | @contacts@ are the (Ed25519, X25519) keys of the stored contacts.
relationOf :: [(ByteString, ByteString)] -> ByteString -> ByteString -> Relation
relationOf contacts ed x
    | (ed, x) `elem` contacts = SameContact
    | any (\(e, k) -> e == ed || k == x) contacts = ChangedContact
    | otherwise = Unknown

-- | The first rule that applies decides.
decideKnock :: KnockFacts -> Verdict
decideKnock f = case [ v | (v, True) <- rules ] of
    (v : _) -> v
    [] -> acceptOrAsk f
  where
    rules =
        [ (Refuse RefuseOwnKey, kfOwnKey f)
        , (Refuse RefuseBlocked, kfBlocked f)
        , (AlreadyContact, kfRelation f == SameContact)
        , (Refuse RefuseRequestsOff, not (kfRequestsOn f))
        , (Refuse RefuseDeadCard, kfCard f == Nothing)
        , (Refuse RefuseWaiting, kfWaiting f)
        , (Refuse RefuseFull, kfFull f)
        ]

-- | A changed key of a contact is never accepted without the user, and
-- neither is a knock on a card somebody else waits on.
acceptOrAsk :: KnockFacts -> Verdict
acceptOrAsk f
    | kfCard f == Just (CardOneUse, False) && kfRelation f == Unknown && not (kfOthersWait f) = AcceptAtOnce
    | otherwise = AskFirst
