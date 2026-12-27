-- SPDX-License-Identifier: Apache-2.0
-- | The personal contact cards of this user: the records the identity store
-- keeps (payload version 10), the rules for changing them and their strict
-- encoding.  The general card is not a record: its token is kept beside the
-- blocked list, as before version 10.
--
-- A record is live until it is used, cancelled or past its expiry.  Expiry
-- is not stored as a state.  Times are Unix minutes.  The label is for this
-- user only and goes nowhere but into the encrypted store.
--
-- > count (1) || per card: token (16) || labelLen (1) || label || kind (1)
-- > || made (4) || until (4) || state (1) [ || usedBy (32) || usedAt (4) || triedAgain (1) ]
--
-- State: 0 live, 1 used, 2 cancelled, 3 used before a reset.  The part in
-- brackets follows a used card (1 or 3) only.
module UmbraVox.Identity.Cards
    ( OwnCard(..)
    , CardKind(..)
    , CardState(..)
    , NewCard(..)
    , CardRefusal(..)
      -- * Bounds
    , cardTokenLen
    , cardLabelMax
    , maxLiveCards
    , maxCardRecords
    , cardLifetimeChoices
      -- * Rules
    , validCardLabel
    , cardEnded
    , cardAccepted
    , cardAwaits
    , useCard
    , noteCardTried
    , cardsValid
    , freshCardToken
    , addCard
    , addCardKeeping
    , cancelCard
    , cancelAllCards
    , deleteCard
      -- * Encoding
    , encodeCards
    , decodeCards
    ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.List (find)
import qualified Data.Set as Set
import Data.Word (Word32, Word8)

import UmbraVox.Identity.Card (cardClockToleranceMinutes, cardMaxLifetimeMinutes)
import UmbraVox.Identity.Pin (Fingerprint(..), fingerprintFromBytes, sanitizeDisplayName)

data CardKind = CardOneUse | CardReusable
    deriving stock (Eq, Show)

data CardState
    = CardLive
    -- | The contact accepted with it, when, and whether somebody else was
    -- waiting on it.
    | CardUsed !Fingerprint !Word32 !Bool
    -- | Used under an identity that a reset has replaced: kept as history.
    -- The card names the old keys, so nothing may answer for it again.
    | CardUsedBefore !Fingerprint !Word32 !Bool
    | CardCancelled
    deriving stock (Eq, Show)

data OwnCard = OwnCard
    { ocToken :: !ByteString
    , ocLabel :: !String
    , ocKind  :: !CardKind
    , ocMade  :: !Word32
    , ocUntil :: !Word32  -- ^ fixed when the card is made
    , ocState :: !CardState
    } deriving stock (Eq)

-- | The token is a secret: it is never shown.
instance Show OwnCard where
    show c = "OwnCard {" ++ show (ocLabel c, ocKind c, ocMade c, ocUntil c, ocState c) ++ "}"

-- | What the user chooses for a new card.
data NewCard = NewCard
    { ncLabel :: !String
    , ncKind  :: !CardKind
    , ncDays  :: !Int
    } deriving stock (Eq, Show)

data CardRefusal
    = CardBadLabel
    | CardBadLifetime
    | CardBadToken    -- ^ not 16 bytes, or the token of another card
    | CardTooManyLive
    | CardListFull    -- ^ no ended record to make room with
    | CardUnknown
    | CardNotLive
    deriving stock (Eq, Show)

cardTokenLen, cardLabelMax, maxLiveCards, maxCardRecords :: Int
cardTokenLen = 16
cardLabelMax = 32
maxLiveCards = 8       -- ^ the general card included
maxCardRecords = 32

maxLivePersonal :: Int
maxLivePersonal = maxLiveCards - 1

-- | The lifetimes offered for a card, in days.
cardLifetimeChoices :: [Int]
cardLifetimeChoices = [1, 7, 14, 30, 90]

-- | Printable ASCII without outer spaces, 1 to 'cardLabelMax' characters.
validCardLabel :: String -> Bool
validCardLabel l = sanitizeDisplayName l == Just l && length l <= cardLabelMax

-- | Used, cancelled or expired at @now@.
cardEnded :: Word32 -> OwnCard -> Bool
cardEnded now c = ocState c /= CardLive || now > ocUntil c + cardClockToleranceMinutes

cardValid :: OwnCard -> Bool
cardValid c =
    BS.length (ocToken c) == cardTokenLen
        && validCardLabel (ocLabel c)
        && ocUntil c > ocMade c
        && ocUntil c - ocMade c <= cardMaxLifetimeMinutes
        && stateValid (ocState c)
  where
    stateValid (CardUsed by _ _) = usedValid by
    stateValid (CardUsedBefore by _ _) = usedValid by
    stateValid _ = True
    usedValid (Fingerprint fp) = ocKind c == CardOneUse && BS.length fp == 32

-- | A card a knock or an acceptance may still use: not ended, and its expiry
-- not impossibly far ahead (the dates rule of the general card).
cardAccepted :: Word32 -> OwnCard -> Bool
cardAccepted now c =
    not (cardEnded now c)
        && ocUntil c <= now + cardMaxLifetimeMinutes + cardClockToleranceMinutes

-- | Who used the card, while a used card may still have to answer them: it
-- has not expired.  'Nothing' for every other state, a card used before a
-- reset too, since answering for it would tie the new identity to the old
-- card.
cardAwaits :: Word32 -> OwnCard -> Maybe Fingerprint
cardAwaits now c = case ocState c of
    CardUsed by _ _ | cardAccepted now c { ocState = CardLive } -> Just by
    _ -> Nothing

-- | A one-use card used by @by@; refused unless it is still live.
useCard :: Word32 -> ByteString -> Fingerprint -> Bool -> [OwnCard] -> Either CardRefusal [OwnCard]
useCard now token by again cards = do
    card <- findCard token cards
    refuseUnless CardNotLive (ocKind card == CardOneUse && cardAccepted now card)
    pure [ if ocToken c == token then c { ocState = CardUsed by now again } else c | c <- cards ]

-- | Somebody else tried the used card.
noteCardTried :: ByteString -> [OwnCard] -> [OwnCard]
noteCardTried token = map (\c -> if ocToken c == token then c { ocState = tried (ocState c) } else c)
  where
    tried (CardUsed by at _) = CardUsed by at True
    tried s = s

-- | A list the rules above could have made, beside the general card's token
-- (empty when there is none).
cardsValid :: ByteString -> [OwnCard] -> Bool
cardsValid general cards =
    length cards <= maxCardRecords
        && all cardValid cards
        && Set.size (Set.fromList tokens) == length tokens
        && all ((<= maxLivePersonal) . liveBeside) live
  where
    tokens = [ general | not (BS.null general) ] ++ map ocToken cards
    live = [ c | c <- cards, ocState c == CardLive ]
    -- The live cards that had not expired when @c@ was made, @c@ included.
    -- It does not depend on the clock of the reader.
    liveBeside c = length
        [ () | d <- live, ocMade d <= ocMade c, not (cardEnded (ocMade c) d) ]

-- | A token from @source@ that is none of @taken@; 'Nothing' when the source
-- keeps giving unusable ones.
freshCardToken :: Monad m => m ByteString -> [ByteString] -> m (Maybe ByteString)
freshCardToken source taken = go (8 :: Int)
  where
    go 0 = pure Nothing
    go n = do
        t <- source
        if BS.length t == cardTokenLen && t `notElem` taken then pure (Just t) else go (n - 1)

-- | A new live card at the end of the list.  A full list loses its oldest
-- ended record.
addCard :: Word32 -> ByteString -> ByteString -> NewCard -> [OwnCard] -> Either CardRefusal [OwnCard]
addCard = addCardKeeping (const False)

-- | 'addCard' that never drops an ended record @keep@ holds on to.
addCardKeeping
    :: (OwnCard -> Bool)
    -> Word32 -> ByteString -> ByteString -> NewCard -> [OwnCard] -> Either CardRefusal [OwnCard]
addCardKeeping keep now general token new cards = do
    refuseUnless CardBadLabel (validCardLabel (ncLabel new))
    refuseUnless CardBadLifetime (ncDays new `elem` cardLifetimeChoices)
    refuseUnless CardBadToken
        (BS.length token == cardTokenLen && token /= general && token `notElem` map ocToken cards)
    refuseUnless CardTooManyLive (length (filter (not . cardEnded now) cards) < maxLivePersonal)
    room <- makeRoom (\c -> cardEnded now c && not (keep c)) cards
    pure (room ++ [card])
  where
    card = OwnCard token (ncLabel new) (ncKind new) now
        (now + fromIntegral (ncDays new) * 24 * 60) CardLive

refuseUnless :: CardRefusal -> Bool -> Either CardRefusal ()
refuseUnless why ok = if ok then Right () else Left why

-- | The list with room for one more record.
makeRoom :: (OwnCard -> Bool) -> [OwnCard] -> Either CardRefusal [OwnCard]
makeRoom droppable cards
    | length cards < maxCardRecords = Right cards
    | otherwise = case break droppable cards of
        (before, _ : after) -> Right (before ++ after)
        _ -> Left CardListFull

findCard :: ByteString -> [OwnCard] -> Either CardRefusal OwnCard
findCard token = maybe (Left CardUnknown) Right . find ((== token) . ocToken)

-- | End a live card.
cancelCard :: ByteString -> [OwnCard] -> Either CardRefusal [OwnCard]
cancelCard token cards = do
    card <- findCard token cards
    refuseUnless CardNotLive (ocState card == CardLive)
    pure [ if ocToken c == token then c { ocState = CardCancelled } else c | c <- cards ]

-- | Every card ended for good (Reset identity).  A used one still says who
-- used it and when.
cancelAllCards :: [OwnCard] -> [OwnCard]
cancelAllCards = map (\c -> c { ocState = ended (ocState c) })
  where
    ended (CardUsed by at again) = CardUsedBefore by at again
    ended s@(CardUsedBefore _ _ _) = s
    ended _ = CardCancelled

-- | Forget a card: its token and its label.
deleteCard :: ByteString -> [OwnCard] -> Either CardRefusal [OwnCard]
deleteCard token cards = do
    _ <- findCard token cards
    pure (filter ((/= token) . ocToken) cards)

------------------------------------------------------------------------
-- Encoding
------------------------------------------------------------------------

-- | Unchecked: the caller refuses a list that is not 'cardsValid'.
encodeCards :: [OwnCard] -> ByteString
encodeCards cards = BS.singleton (fromIntegral (length cards)) <> foldMap encodeCard cards

encodeCard :: OwnCard -> ByteString
encodeCard c =
    ocToken c
        <> BS.singleton (fromIntegral (length (ocLabel c)))
        <> C8.pack (ocLabel c)
        <> BS.singleton (if ocKind c == CardOneUse then 0 else 1)
        <> be32 (ocMade c)
        <> be32 (ocUntil c)
        <> encodeState (ocState c)

encodeState :: CardState -> ByteString
encodeState CardLive = BS.singleton 0
encodeState (CardUsed by at again) = BS.singleton 1 <> encodeUsed by at again
encodeState CardCancelled = BS.singleton 2
encodeState (CardUsedBefore by at again) = BS.singleton 3 <> encodeUsed by at again

encodeUsed :: Fingerprint -> Word32 -> Bool -> ByteString
encodeUsed (Fingerprint by) at again = by <> be32 at <> BS.singleton (if again then 1 else 0)

be32 :: Word32 -> ByteString
be32 w = BS.pack [ fromIntegral (w `div` d) | d <- [16777216, 65536, 256, 1] ]

-- | The card list at the start of @bs@ and what follows it; 'Nothing' when
-- it is truncated, malformed or not 'cardsValid'.
decodeCards :: ByteString -> ByteString -> Maybe ([OwnCard], ByteString)
decodeCards general bs = do
    (n, rest) <- BS.uncons bs
    guard (fromIntegral n <= maxCardRecords)
    (cards, after) <- decodeMany (fromIntegral n) rest
    guard (cardsValid general cards)
    pure (cards, after)

decodeMany :: Int -> ByteString -> Maybe ([OwnCard], ByteString)
decodeMany 0 bs = Just ([], bs)
decodeMany n bs = do
    (card, rest) <- decodeCard bs
    (more, after) <- decodeMany (n - 1) rest
    pure (card : more, after)

decodeCard :: ByteString -> Maybe (OwnCard, ByteString)
decodeCard bs = do
    (token, r1) <- takeExact cardTokenLen bs
    (len, r2) <- BS.uncons r1
    (label, r3) <- takeExact (fromIntegral len) r2
    (kindByte, r4) <- BS.uncons r3
    kind <- decodeKind kindByte
    (made, r5) <- takeWord32 r4
    (expires, r6) <- takeWord32 r5
    (state, r7) <- decodeState r6
    pure (OwnCard token (C8.unpack label) kind made expires state, r7)

decodeKind :: Word8 -> Maybe CardKind
decodeKind 0 = Just CardOneUse
decodeKind 1 = Just CardReusable
decodeKind _ = Nothing

decodeState :: ByteString -> Maybe (CardState, ByteString)
decodeState bs = BS.uncons bs >>= \(tag, rest) -> case tag of
    0 -> Just (CardLive, rest)
    1 -> decodeUsed CardUsed rest
    2 -> Just (CardCancelled, rest)
    3 -> decodeUsed CardUsedBefore rest
    _ -> Nothing

decodeUsed
    :: (Fingerprint -> Word32 -> Bool -> CardState) -> ByteString -> Maybe (CardState, ByteString)
decodeUsed state bs = do
    (by, r1) <- takeExact 32 bs
    fp <- fingerprintFromBytes by
    (at, r2) <- takeWord32 r1
    (again, r3) <- BS.uncons r2
    guard (again <= 1)
    pure (state fp at (again == 1), r3)

takeExact :: Int -> ByteString -> Maybe (ByteString, ByteString)
takeExact n bs
    | BS.length bs < n = Nothing
    | otherwise = Just (BS.splitAt n bs)

takeWord32 :: ByteString -> Maybe (Word32, ByteString)
takeWord32 bs = do
    (raw, rest) <- takeExact 4 bs
    pure (BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 raw, rest)
