-- SPDX-License-Identifier: Apache-2.0
-- | The live cards at a time: the one list every reader of a card's token
-- uses (knock scan, relay slots, reach records, waiting requests).
--
-- A personal card is live when its record is in the state live, it has not
-- expired and its expiry is not impossibly far ahead (the dates rule of the
-- general card, "UmbraVox.Identity.CardLease").  At most 'maxLiveCards' are
-- live, the general card included.  More unexpired records can only follow
-- a clock set back; then the general card and the seven personal cards made
-- last (their place in the stored list, not their date) stay, the older ones
-- are not live until the clock is right again.  Seven personal places are
-- the limit even while the general card is not live.
--
-- A used card is not live.  Until the contact that used it has confirmed,
-- or the card expires, its slot and reach record are kept, in the places
-- the live cards leave, so that that contact can still reach us if our
-- acceptance was lost.
module UmbraVox.Identity.LiveCards
    ( LiveCard(..)
    , liveCardsAt
    , identityStoreLiveCards
    , servedCardsAt
    , identityStoreServedCards
    , identityStoreAwaitedContact
    , identityStoreSpentTokens
    , cardWaitingMax
    , cardQueueFull
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (find)
import Data.Maybe (isJust)
import Data.Word (Word32)

import UmbraVox.Identity.Card (currentCardMinute)
import UmbraVox.Identity.CardLease (identityStoreLiveCardToken)
import UmbraVox.Identity.Cards
import UmbraVox.Identity.Pin (Fingerprint)
import UmbraVox.Identity.Store
    ( IdentityStore, StoredContact(..), identityStoreCards, identityStoreContacts, unconfirmedContact )

data LiveCard = LiveCard
    { lcToken :: !ByteString
    , lcKind  :: !(Maybe CardKind)  -- ^ 'Nothing': the general card
    } deriving stock (Eq)

-- | The token is a secret: it is never shown.
instance Show LiveCard where
    show c = "LiveCard " ++ show (lcKind c)

-- | The live cards at minute @now@, the general one first.  @general@ is the
-- general card's token while it is live, empty otherwise.
liveCardsAt :: Word32 -> ByteString -> [OwnCard] -> [LiveCard]
liveCardsAt now general cards =
    [ LiveCard general Nothing | not (BS.null general) ]
        ++ [ LiveCard (ocToken c) (Just (ocKind c)) | c <- keep ]
  where
    eligible = filter (cardAccepted now) cards
    keep = drop (length eligible - (maxLiveCards - 1)) eligible

identityStoreLiveCards :: IdentityStore -> IO [LiveCard]
identityStoreLiveCards store = do
    general <- identityStoreLiveCardToken store
    cards <- identityStoreCards store
    now <- currentCardMinute
    pure (liveCardsAt now general cards)

-- | The cards that have a relay slot and a reach record: the live ones,
-- then the used ones whose contact is in @waiting@ (has not confirmed), the
-- newest first, never more than 'maxLiveCards' in all.  Not for the knock
-- scan: a used card's own knock is never answered.
servedCardsAt :: Word32 -> ByteString -> [Fingerprint] -> [OwnCard] -> [LiveCard]
servedCardsAt now general waiting cards = take maxLiveCards (liveCardsAt now general cards ++ used)
  where
    used =
        [ LiveCard (ocToken c) (Just (ocKind c))
        | c <- reverse cards, maybe False (`elem` waiting) (cardAwaits now c) ]

identityStoreServedCards :: IdentityStore -> IO [LiveCard]
identityStoreServedCards store = do
    general <- identityStoreLiveCardToken store
    cards <- identityStoreCards store
    contacts <- identityStoreContacts store
    now <- currentCardMinute
    pure (servedCardsAt now general (map scFingerprint (filter unconfirmedContact contacts)) cards)

-- | The used cards that have not expired, newest first: a knock with one is
-- recognised and never answered.
identityStoreSpentTokens :: IdentityStore -> IO [ByteString]
identityStoreSpentTokens store = do
    cards <- identityStoreCards store
    now <- currentCardMinute
    pure [ ocToken c | c <- reverse cards, isJust (cardAwaits now c) ]

-- | The one contact whose pair knock the slot of this used card still
-- takes.
identityStoreAwaitedContact :: IdentityStore -> ByteString -> IO (Maybe StoredContact)
identityStoreAwaitedContact store token = do
    cards <- identityStoreCards store
    contacts <- identityStoreContacts store
    now <- currentCardMinute
    let by = find ((== token) . ocToken) cards >>= cardAwaits now
    pure (find (\c -> unconfirmedContact c && Just (scFingerprint c) == by) contacts)

-- | How many requests may wait that came with this card.
cardWaitingMax :: LiveCard -> Int
cardWaitingMax c = if lcKind c == Just CardOneUse then 2 else 8

-- | Whether the requests @waiting@ (by the card each came with) leave no
-- room for another one of @card@.  Nothing to say of a request without one.
cardQueueFull :: Maybe LiveCard -> [Maybe LiveCard] -> Bool
cardQueueFull Nothing _ = False
cardQueueFull (Just card) waiting =
    length [ () | Just w <- waiting, lcToken w == lcToken card ] >= cardWaitingMax card
