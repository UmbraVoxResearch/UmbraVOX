-- SPDX-License-Identifier: Apache-2.0
-- | Knock keys for the contacts in the identity store (handshake version 3,
-- owner decision 2026-12-18, option A; doc/recovery/HANDSHAKE-V3.md).
module UmbraVox.App.KnockKeys
    ( contactKnockEntries
    , contactKnockEntry
    , knockPolicyFor
    , knockPolicyForStop
    , cardSlotEntries
    , knockTargetFor
    , knockTargetOf
    , knockTargetAt, addressOwners, isBlockedFingerprint
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, maybeToList)

import UmbraVox.App.CardUse (answerCardKnock, liveCardsNow, scanEntriesWith, spentTokensNow)
import UmbraVox.App.Config (AppConfig(..), ReachMode(..))
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.LiveCards (LiveCard(..), identityStoreAwaitedContact)
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), deriveInvitationCapability, identityFingerprint)
import UmbraVox.Identity.Store
    ( BlockedKey(..), StoredContact(..), identityStoreAcceptedContacts, identityStoreBlocked
    , identityStoreContacts, lookupContact )
import UmbraVox.Protocol.Handshake (KnockPolicy(..), KnockTarget(..))
import UmbraVox.Protocol.Knock

-- | The knock entries of every contact in the unlocked identity store (none
-- without one).  Keys are computed once per contact and cached; the cache
-- is pruned to this list in the same step (R7).
contactKnockEntries :: AppConfig -> IdentityKey -> IO [KnockEntry]
contactKnockEntries cfg ik = do
    mStore <- readIORef (cfgIdentityStore cfg)
    -- Accepted contacts only (UVS-04, finding WF-04): a pending row (an
    -- imported card, a first use) never knocks in.
    contacts <- maybe (pure []) identityStoreAcceptedContacts mStore
    entries <- catMaybes <$> mapM (contactKnockEntry cfg ik) contacts
    let live = Map.fromList [ (keX25519 e <> keEd25519 e, ()) | e <- entries ]
    atomicModifyIORef' (ksKeys (cfgKnock cfg)) (\m -> (Map.intersection m live, ()))
    pure entries

-- | One contact's entry: the key with the empty salt and the key salted
-- with the capability we issued to it (A-4).  'Nothing' when the DH with
-- its key is all-zero (R6).
contactKnockEntry :: AppConfig -> IdentityKey -> StoredContact -> IO (Maybe KnockEntry)
contactKnockEntry cfg ik c = do
    let cacheKey = scX25519Public c <> scEd25519Public c
    cached <- Map.lookup cacheKey <$> readIORef (ksKeys (cfgKnock cfg))
    case cached of
        Just e -> pure (Just e)
        Nothing -> do
            xSec <- toByteString (ikX25519Secret ik)
            edSec <- toByteString (ikEd25519Secret ik)
            issued <- deriveInvitationCapability edSec (scFingerprint c)
            keys <- catMaybes <$> mapM (pairKnockKey xSec (ikX25519Public ik) (scX25519Public c))
                        [BS.empty, issued]
            if null keys then pure Nothing else do
                let e = KnockEntry { keX25519 = scX25519Public c, keEd25519 = scEd25519Public c
                                   , keKeys = keys }
                atomicModifyIORef' (ksKeys (cfgKnock cfg)) (\m -> (Map.insert cacheKey e m, ()))
                pure (Just e)

-- | The responder's policy: the store's contacts, the run's replay cache
-- and start minute; @required@ when the stop accepts contacts only.
knockPolicyFor :: AppConfig -> IdentityKey -> Bool -> IO KnockPolicy
knockPolicyFor cfg ik required = pure KnockPolicy
    { kpRequired = required
    , kpEntries = contactKnockEntries cfg ik
    , kpReplay = ksReplay (cfgKnock cfg)
    , kpCardReplay = ksCardReplay (cfgKnock cfg)
    , kpStartMinute = ksStartMinute (cfgKnock cfg)
    , kpNearby = pure Nothing
    , kpAnswer = answerCardKnock cfg
    }

-- | The responder's policy for a reach mode (owner decision 2026-12-18,
-- CONTACT-CARD.md section 2; MVP-S08): a knock is required in every
-- setting, so a stranger without one is closed before a byte is sent;
-- with requests set to card every live card is one more entry (Twilight).
knockPolicyForStop :: AppConfig -> IdentityKey -> ReachMode -> IO KnockPolicy
knockPolicyForStop cfg ik stop = do
    base <- knockPolicyFor cfg ik True
    pure $ if stop == Twilight
        then base { kpEntries = (++) <$> kpEntries base <*> cardEntries }
        else base
  where
    -- Used cards take places the live ones leave, so the number of
    -- comparisons stays the same.
    cardEntries = do
        live <- liveCardsNow cfg
        spent <- spentTokensNow cfg
        scanEntriesWith (ikX25519Public ik) (map lcToken live) spent

-- | What the relay slot of the card with @token@ takes: the card's knock
-- while the card is live; after it was used, the pair knock of the contact
-- that used it and has not confirmed, and the card's knock, which is noted
-- and not answered ('answerCardKnock'); else nothing.
cardSlotEntries :: AppConfig -> IdentityKey -> ByteString -> IO [KnockEntry]
cardSlotEntries cfg ik token = do
    live <- filter ((== token) . lcToken) <$> liveCardsNow cfg
    spent <- filter (== token) <$> spentTokensNow cfg
    entries <- scanEntriesWith (ikX25519Public ik) (map lcToken live) spent
    mStore <- readIORef (cfgIdentityStore cfg)
    awaited <- case mStore of
        Just store | null live -> identityStoreAwaitedContact store token
        _ -> pure Nothing
    pair <- mapM (contactKnockEntry cfg ik) (maybeToList awaited)
    pure (entries ++ catMaybes pair)

-- | The knock target of a contact: its X25519 key, and the capability it
-- issued to us as the salt when we hold one.
knockTargetOf :: StoredContact -> KnockTarget
knockTargetOf c = KnockTarget
    { ktFingerprint = scFingerprint c
    , ktX25519 = scX25519Public c
    , ktSalt = if BS.length (scCapability c) == 32 then scCapability c else BS.empty
    , ktCardToken = BS.empty
    }

-- | A typed address (and port, when given) that is an endpoint of exactly
-- one stored contact: that contact's knock target, so the dial knocks and
-- is pinned to it.  Otherwise 'Nothing': the dial sends a random knock,
-- which no setting of the app answers (HANDSHAKE-V3.md section 8).
knockTargetAt :: AppConfig -> String -> Maybe Int -> IO (Maybe KnockTarget)
knockTargetAt cfg host mPort = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreAcceptedContacts mStore
    let at e = invHost e == host && maybe True (== fromIntegral (invPort e)) mPort
    pure $ case [ c | c <- contacts, any at (scEndpoints c) ] of
        [c] -> Just (knockTargetOf c)
        _ -> Nothing

-- | Every stored contact, pending ones too, with an endpoint at a typed
-- address (and port, when given): the identities a dial there is pinned
-- to.  An address with any owner never learns a new key.
addressOwners :: AppConfig -> String -> Maybe Int -> IO [StoredContact]
addressOwners cfg host mPort = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreContacts mStore
    let at e = invHost e == host && maybe True (== fromIntegral (invPort e)) mPort
    pure [ c | c <- contacts, any at (scEndpoints c) ]

-- | Whether the unlocked store blocks the identity with this fingerprint.
isBlockedFingerprint :: AppConfig -> Fingerprint -> IO Bool
isBlockedFingerprint cfg fp = do
    mStore <- readIORef (cfgIdentityStore cfg)
    blocked <- maybe (pure []) identityStoreBlocked mStore
    fps <- mapM (\b -> identityFingerprint (bkEd25519Public b) (bkX25519Public b)) blocked
    pure (Just fp `elem` fps)

-- | The knock target of a stored contact by fingerprint.
knockTargetFor :: AppConfig -> Fingerprint -> IO (Maybe KnockTarget)
knockTargetFor cfg fp = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreAcceptedContacts mStore
    pure (knockTargetOf <$> lookupContact fp contacts)
