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
module UmbraVox.Identity.LiveCards
    ( LiveCard(..)
    , liveCardsAt
    , identityStoreLiveCards
    , cardWaitingMax
    , cardQueueFull
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word32)

import UmbraVox.Identity.Card (cardClockToleranceMinutes, cardMaxLifetimeMinutes, currentCardMinute)
import UmbraVox.Identity.CardLease (identityStoreLiveCardToken)
import UmbraVox.Identity.Cards
import UmbraVox.Identity.Store (IdentityStore, identityStoreCards)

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

cardAccepted :: Word32 -> OwnCard -> Bool
cardAccepted now c =
    not (cardEnded now c)
        && ocUntil c <= now + cardMaxLifetimeMinutes + cardClockToleranceMinutes

identityStoreLiveCards :: IdentityStore -> IO [LiveCard]
identityStoreLiveCards store = do
    general <- identityStoreLiveCardToken store
    cards <- identityStoreCards store
    now <- currentCardMinute
    pure (liveCardsAt now general cards)

-- | How many requests may wait that came with this card.
cardWaitingMax :: LiveCard -> Int
cardWaitingMax c = if lcKind c == Just CardOneUse then 2 else 8

-- | Whether the requests @waiting@ (by the card each came with) leave no
-- room for another one of @card@.  Nothing to say of a request without one.
cardQueueFull :: Maybe LiveCard -> [Maybe LiveCard] -> Bool
cardQueueFull Nothing _ = False
cardQueueFull (Just card) waiting =
    length [ () | Just w <- waiting, lcToken w == lcToken card ] >= cardWaitingMax card
