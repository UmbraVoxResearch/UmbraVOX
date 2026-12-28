-- SPDX-License-Identifier: Apache-2.0
-- | What the program does with the live cards
-- ("UmbraVox.Identity.LiveCards"): knock entries, relay slots and reach
-- records.  Cards are read at every use, so a card that ended takes effect
-- at the next knock, publication or slot round.
--
-- A one-use card is used up by the acceptance of a request that came with
-- it, never by a decline, a block or an expiry.
module UmbraVox.App.CardUse
    ( liveCardsNow
    , requestCard
    , cardUseFor
    , closeSpentRequests
    , orPairKnock
    , cardScanTokens
    , cardScanEntries
    , scanEntriesWith
    , spentTokensNow
    , answerCardKnock
    , somebodyElseTriedLine
    , cardParks
    , ReachTokens(..)
    , reachTokens
    , publishCardRecords
    ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, displayException, throwIO, try)
import Control.Monad (forM, replicateM, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import Data.List (find, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Word (Word64)

import UmbraVox.App.Config (AppConfig(..), PendingRequest(..), RequestPolicy(..))
import UmbraVox.App.RequestClose (closeRequestsWhere)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Card (currentCardMinute)
import UmbraVox.Identity.Cards (CardKind(..), CardState(..), OwnCard(..), cardTokenLen, maxLiveCards)
import UmbraVox.Identity.Pin (Fingerprint, identityFingerprint)
import UmbraVox.Identity.LiveCards
import UmbraVox.Identity.Store
    ( CardUse(..), IdentityStore, StoredContact(..), identityStoreCards, identityStoreContacts
    , identityStoreNoteCardTriedOnce, unconfirmedContact )
import UmbraVox.Network.CardReach (cardReachCapability, publishCardReach)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Stem (publicationHold, publishHoldText)
import UmbraVox.Network.PresenceHint (PresenceHint)
import UmbraVox.Protocol.Handshake (KnockTarget(..), closedUnanswered)
import UmbraVox.Protocol.Knock (CardName(..), KnockEntry, cardKnockEntry, entryCard)

-- | The live cards of the unlocked store; none without one.
liveCardsNow :: AppConfig -> IO [LiveCard]
liveCardsNow cfg = readIORef (cfgIdentityStore cfg) >>= maybe (pure []) identityStoreLiveCards

-- | The live card a knock named, if it is still live.
requestCard :: AppConfig -> Maybe CardName -> IO (Maybe LiveCard)
requestCard _ Nothing = pure Nothing
requestCard cfg (Just name) = find ((== name) . CardName . lcToken) <$> liveCardsNow cfg

-- | The token of a request's card when accepting it uses the card up.
oneUseToken :: Maybe LiveCard -> Maybe ByteString
oneUseToken (Just c) | lcKind c == Just CardOneUse = Just (lcToken c)
oneUseToken _ = Nothing

sameCard :: ByteString -> PendingRequest -> Bool
sameCard token r = fmap lcToken (prCard r) == Just token

-- | What accepting a request with this card has to use up.  The request
-- itself has left the table already, so any left on the card is another's.
cardUseFor :: AppConfig -> Maybe LiveCard -> IO (Maybe CardUse)
cardUseFor cfg card = case oneUseToken card of
    Nothing -> pure Nothing
    Just token -> do
        now <- currentCardMinute
        again <- any (sameCard token) . Map.elems <$> readIORef (cfgRequests cfg)
        pure (Just (CardUse token now again))

-- | Close, saying nothing, the requests waiting on this card if it is a
-- one-use card that is no longer live, and note on a used one that somebody
-- else tried it.  'True' when the card is no longer live.
closeSpentRequests :: AppConfig -> Maybe LiveCard -> IO Bool
closeSpentRequests cfg card = case oneUseToken card of
    Nothing -> pure False
    Just token -> do
        spent <- all ((/= token) . lcToken) <$> liveCardsNow cfg
        when spent $ do
            waiting <- filter (sameCard token) . Map.elems <$> readIORef (cfgRequests cfg)
            closed <- closeRequestsWhere cfg (sameCard token)
            -- The user's own second connection is not somebody else.
            keys <- forM waiting $ \r -> identityFingerprint (prEd25519 r) (prX25519 r)
            when (closed > 0) $ noteTried cfg token (\by _ -> any (/= Just by) keys)
        pure spent

-- | Told once for each used card.
somebodyElseTriedLine :: String
somebodyElseTriedLine = "Somebody else tried this invitation after it was used"

-- | Note on a used card that somebody else tried it, when @counts@ says so
-- of who used it and the stored contacts, and tell the user the first time.
noteTried :: AppConfig -> ByteString -> (Fingerprint -> [StoredContact] -> Bool) -> IO ()
noteTried cfg token counts = readIORef (cfgIdentityStore cfg) >>= mapM_ (\store -> do
    by <- usedByNow store token
    contacts <- identityStoreContacts store
    when (maybe False (`counts` contacts) by) $ identityStoreNoteCardTriedOnce store token >>= \case
        Left _ -> logEvent cfg "request.card_note_failed" []
        Right first -> when first $ writeIORef (cfgNameNotice cfg) (Just somebodyElseTriedLine))

usedByNow :: IdentityStore -> ByteString -> IO (Maybe Fingerprint)
usedByNow store token = do
    cards <- identityStoreCards store
    pure $ case [ ocState c | c <- cards, ocToken c == token ] of
        (CardUsed by _ _ : _) -> Just by
        _ -> Nothing

-- | Whether a knock is answered: a contact's, or a live card's.  A used
-- card's is noted in a thread of its own, so that the caller cannot time
-- the write.  While the contact that used the card has not confirmed, the
-- knock may be their own repeat (our notice was lost) and is not noted.
answerCardKnock :: AppConfig -> KnockEntry -> IO Bool
answerCardKnock cfg entry = case entryCard entry of
    Nothing -> pure True
    Just name@(CardName token) -> do
        live <- any ((== name) . CardName . lcToken) <$> liveCardsNow cfg
        unless live $ void (forkIO (noteTried cfg token confirmed))
        pure live
  where
    confirmed by contacts = not (any (\c -> scFingerprint c == by && unconfirmedContact c) contacts)

spentTokensNow :: AppConfig -> IO [ByteString]
spentTokensNow cfg = readIORef (cfgIdentityStore cfg) >>= maybe (pure []) identityStoreSpentTokens

-- | Dial with a card's knock.  A requester who already waits and gets no
-- answer tries the pair knock: the card may have been used by our own
-- request, and the notice of that lost.
orPairKnock :: Bool -> KnockTarget -> (KnockTarget -> IO a) -> IO a
orPairKnock again target dial = try (dial target) >>= either retry pure
  where
    retry e
        | again && closedUnanswered e = dial target { ktCardToken = BS.empty }
        | otherwise = throwIO e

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
cardScanEntries xSelf cards = scanEntriesWith xSelf (map lcToken cards) []

-- | 'cardScanEntries' of the live tokens, with the used ones in the places
-- left: always 'maxLiveCards' keys are derived.
scanEntriesWith :: ByteString -> [ByteString] -> [ByteString] -> IO [KnockEntry]
scanEntriesWith xSelf live spent = do
    fillers <- replicateM maxLiveCards (randomBytes cardTokenLen)
    let real = take maxLiveCards (live ++ spent)
    derived <- mapM (`cardKnockEntry` xSelf) (take maxLiveCards (real ++ fillers))
    pure (catMaybes (take (length real) derived))

-- | The relay slot (token, slot capability) of every card served
-- ('UmbraVox.Identity.LiveCards.servedCardsAt'), and, in the places left, of
-- every used card until it expires, so that a later try is seen.  Only when
-- the user takes card requests.
cardParks :: AppConfig -> ByteString -> IO [(ByteString, ByteString)]
cardParks cfg xSelf = do
    policy <- readIORef (cfgRequestPolicy cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    tokens <- case mStore of
        Just store | policy == RequestsCard -> do
            served <- map lcToken <$> identityStoreServedCards store
            take maxLiveCards . nub . (served ++) <$> identityStoreSpentTokens store
        _ -> pure []
    catMaybes <$> mapM park tokens
  where
    park token = fmap ((,) token) <$> cardReachCapability token xSelf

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
