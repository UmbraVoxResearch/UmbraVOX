-- SPDX-License-Identifier: Apache-2.0
-- | How long the owner accepts their own card (D22-14 and the owner's
-- answers of 2026-12-22).  Each issue of a card is dated now; the token is
-- accepted until the latest expiry issued for it, which only moves
-- forward.  Every use of the own token goes through
-- 'identityStoreLiveCardToken'.
module UmbraVox.Identity.CardLease
    ( cardLifetimeChoices
    , cardDefaultLifetimeDays
    , issueCardDates
    , identityStoreLiveCardToken
    ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word32)

import UmbraVox.Identity.Card
    (CardDates(..), cardClockToleranceMinutes, cardMaxLifetimeMinutes, currentCardMinute)
import UmbraVox.Identity.Store
    (IdentityStore, cardTokenLen, identityStoreCardToken, identityStoreSetSetting, identityStoreSetting)

cardLifetimeChoices :: [Int]
cardLifetimeChoices = [1, 7, 14, 30, 90]

cardDefaultLifetimeDays :: Int
cardDefaultLifetimeDays = 14

-- | The setting: the token (16) and its latest expiry (4, Unix minutes).
cardUntilKey :: String
cardUntilKey = "card.until"

storedUntil :: IdentityStore -> ByteString -> IO (Maybe Word32)
storedUntil store token = do
    v <- identityStoreSetting store cardUntilKey
    pure $ case v of
        Just bs | BS.length bs == cardTokenLen + 4, BS.take cardTokenLen bs == token ->
            Just (BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.drop cardTokenLen bs))
        _ -> Nothing

-- | Later than any card issued by a right clock can expire.
tooFar :: Word32 -> Word32 -> Bool
tooFar now latest = latest > now + cardMaxLifetimeMinutes + cardClockToleranceMinutes

-- | Dates for a card issued now with @token@, recorded before they are
-- given out.  'Left' when the stored expiry is impossibly far ahead (the
-- clock was or is wrong) or cannot be saved.
issueCardDates :: IdentityStore -> ByteString -> Int -> IO (Either String CardDates)
issueCardDates store token days
    | days `notElem` cardLifetimeChoices = pure (Left "That card lifetime is not offered")
    | otherwise = do
        now <- currentCardMinute
        old <- storedUntil store token
        let expires = now + fromIntegral days * 24 * 60
            latest = maybe expires (max expires) old
            dates = CardDates now expires
        if maybe False (tooFar now) old
            then pure (Left "Your card is dated over 90 days ahead: check the clock, or make a New Card")
            else if old == Just latest then pure (Right dates)
            else do
                saved <- identityStoreSetSetting store cardUntilKey (Just (token <> encode latest))
                pure (either (Left . ("The contact card could not be saved: " ++) . show)
                        (const (Right dates)) saved)
  where
    encode w = BS.pack [ fromIntegral (w `div` d) | d <- [16777216, 65536, 256, 1] ]

-- | The token a card knock is accepted under now: the card token while its
-- latest expiry has not passed; empty otherwise.
identityStoreLiveCardToken :: IdentityStore -> IO ByteString
identityStoreLiveCardToken store = do
    token <- identityStoreCardToken store
    now <- currentCardMinute
    latest <- if BS.null token then pure Nothing else storedUntil store token
    pure $ case latest of
        Just u | now <= u + cardClockToleranceMinutes && not (tooFar now u) -> token
        _ -> BS.empty
