-- SPDX-License-Identifier: Apache-2.0
-- | What the program does with the live cards
-- ("UmbraVox.Identity.LiveCards"): knock entries, relay slots and reach
-- records.  Cards are read at every use, so a card that ended takes effect
-- at the next knock, publication or slot round.
module UmbraVox.App.CardUse
    ( liveCardsNow
    , requestCard
    , cardScanTokens
    , cardScanEntries
    , cardParks
    , ReachTokens(..)
    , reachTokens
    , publishCardRecords
    ) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (replicateM)
import Data.ByteString (ByteString)
import Data.IORef (atomicModifyIORef', readIORef)
import Data.List (find, sort)
import Data.Maybe (catMaybes)
import Data.Word (Word64)

import UmbraVox.App.Config (AppConfig(..), RequestPolicy(..))
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Cards (cardTokenLen, maxLiveCards)
import UmbraVox.Identity.LiveCards
import UmbraVox.Network.CardReach (cardReachCapability, publishCardReach)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Stem (publicationHold, publishHoldText)
import UmbraVox.Network.PresenceHint (PresenceHint)
import UmbraVox.Protocol.Knock (CardName(..), KnockEntry, cardKnockEntry)

-- | The live cards of the unlocked store; none without one.
liveCardsNow :: AppConfig -> IO [LiveCard]
liveCardsNow cfg = readIORef (cfgIdentityStore cfg) >>= maybe (pure []) identityStoreLiveCards

-- | The live card a knock named, if it is still live.
requestCard :: AppConfig -> Maybe CardName -> IO (Maybe LiveCard)
requestCard _ Nothing = pure Nothing
requestCard cfg (Just name) = find ((== name) . CardName . lcToken) <$> liveCardsNow cfg

-- | The tokens a knock scan derives keys for: always 'maxLiveCards', the
-- cards' and random ones in the places left.
cardScanTokens :: [LiveCard] -> IO [ByteString]
cardScanTokens cards = do
    fillers <- replicateM maxLiveCards (randomBytes cardTokenLen)
    pure (take maxLiveCards (map lcToken cards ++ fillers))

-- | The knock entries of the cards under our key @xSelf@.  The same number
-- of keys is derived whatever the number of cards; the entries of the
-- random fillers are dropped ('UmbraVox.Protocol.Knock.scanKnock' makes
-- up their comparisons).
cardScanEntries :: ByteString -> [LiveCard] -> IO [KnockEntry]
cardScanEntries xSelf cards = do
    derived <- mapM (`cardKnockEntry` xSelf) =<< cardScanTokens cards
    pure (catMaybes (take (length cards) derived))

-- | The relay slot (token, slot capability) of every live card, when the
-- user takes card requests.
cardParks :: AppConfig -> ByteString -> IO [(ByteString, ByteString)]
cardParks cfg xSelf = do
    policy <- readIORef (cfgRequestPolicy cfg)
    cards <- if policy == RequestsCard then liveCardsNow cfg else pure []
    catMaybes <$> mapM park cards
  where
    park c = fmap ((,) (lcToken c)) <$> cardReachCapability (lcToken c) xSelf

-- | The tokens whose reach records a round publishes.
newtype ReachTokens = ReachTokens { reachTokenList :: [ByteString] }
    deriving stock (Eq)

instance Show ReachTokens where
    show (ReachTokens t) = "ReachTokens " ++ show (length t)

-- | One record while only the general card is live; otherwise always
-- 'maxLiveCards', the places left filled with random tokens that stay the
-- same for the run.  In token order, so a place says nothing.
reachTokens :: AppConfig -> [LiveCard] -> IO ReachTokens
reachTokens _ [] = pure (ReachTokens [])
reachTokens _ [LiveCard t Nothing] = pure (ReachTokens [t])
reachTokens cfg cards = do
    fillers <- reachFillers cfg (maxLiveCards - length cards)
    pure (ReachTokens (sort (map lcToken cards ++ fillers)))

reachFillers :: AppConfig -> Int -> IO [ByteString]
reachFillers cfg k = do
    new <- replicateM maxLiveCards (randomBytes cardTokenLen)
    atomicModifyIORef' (cfgReachFillers cfg) $ \have ->
        let all' = if null have then new else have in (all', take k all')

-- | Publish one reach record per token, all made the same way.  'True' when
-- at least one was stored at a peer.
publishCardRecords
    :: AppConfig -> DHTState -> SendRPC
    -> ByteString          -- ^ owner Ed25519 secret seed
    -> ByteString          -- ^ owner X25519 public key
    -> [PresenceHint] -> Word64 -> ReachTokens
    -> [(String, String)]  -- ^ what the log line says of the hints
    -> IO Bool
publishCardRecords cfg st send secret x hints now tokens described = do
    results <- mapM one (reachTokenList tokens)
    mapM_ (\why -> logEvent cfg "presence.card.failed" [("reason", why)]) [ w | Left w <- results ]
    reportStored cfg st described [ n | Right n <- results ]
  where
    one token = do
        er <- try (publishCardReach st secret token x hints now send)
        pure $ case er of
            Left (e :: SomeException) -> Left (displayException e)
            Right (Left e) -> Left (show e)
            Right (Right n) -> Right n

reportStored :: AppConfig -> DHTState -> [(String, String)] -> [Int] -> IO Bool
reportStored _ _ _ [] = pure False
reportStored cfg st described counts
    | maximum counts == 0 = do
        hold <- publicationHold (dhStem st)
        logEvent cfg "presence.card.not_stored"
            [("reason", maybe "not sent" publishHoldText hold)]
        pure False
    | otherwise = do
        logEvent cfg "presence.card.announce" (described ++ [("peers", show (maximum counts))])
        pure True
