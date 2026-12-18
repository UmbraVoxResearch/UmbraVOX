-- SPDX-License-Identifier: Apache-2.0
-- | Knock keys for the contacts in the identity store (handshake version 3,
-- owner decision 2026-12-18, option A; doc/recovery/HANDSHAKE-V3.md).
module UmbraVox.App.KnockKeys
    ( contactKnockEntries
    , contactKnockEntry
    , knockPolicyFor
    , knockPolicyForStop
    , knockTargetFor
    , knockTargetOf
    , knockTargetAt
    ) where

import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)

import UmbraVox.App.Config (AppConfig(..), ReachMode(..))
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), deriveInvitationCapability)
import UmbraVox.Identity.Store
    (StoredContact(..), identityStoreAcceptedContacts, identityStoreCardToken, lookupContact)
import UmbraVox.Protocol.Handshake (KnockPolicy(..), KnockTarget(..))
import UmbraVox.Protocol.Knock

-- | The knock entries of every contact in the unlocked identity store (none
-- without one).  Keys are computed once per contact and cached; the cache
-- is pruned to this list in the same step (R7).
contactKnockEntries :: AppConfig -> IdentityKey -> IO [KnockEntry]
contactKnockEntries cfg ik = do
    mStore <- readIORef (cfgIdentityStore cfg)
    -- Accepted contacts only (UVS-04, finding WF-04): a pending row (an
    -- imported card, an invitation, a first use) never knocks in.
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
    , kpStartMinute = ksStartMinute (cfgKnock cfg)
    }

-- | The responder's policy for a stop (owner decision 2026-12-18,
-- CONTACT-CARD.md section 2): Penumbra and Dusk require a contact's knock;
-- Twilight a contact's or our current card's; Daylight and Glare require
-- none (a contact's knock still names it; a card's is also recognised).
knockPolicyForStop :: AppConfig -> IdentityKey -> ReachMode -> IO KnockPolicy
knockPolicyForStop cfg ik stop = do
    base <- knockPolicyFor cfg ik (stop `notElem` [Daylight, Glare])
    pure $ if stop `elem` [Twilight, Daylight, Glare]
        then base { kpEntries = (++) <$> kpEntries base <*> cardEntries }
        else base
  where
    cardEntries = do
        mStore <- readIORef (cfgIdentityStore cfg)
        token <- maybe (pure BS.empty) identityStoreCardToken mStore
        if BS.null token then pure [] else maybe [] pure <$> cardKnockEntry token (ikX25519Public ik)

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
-- is pinned to it.  Otherwise 'Nothing': the dial sends a random knock and
-- reaches only a peer in Daylight (HANDSHAKE-V3.md section 8).
knockTargetAt :: AppConfig -> String -> Maybe Int -> IO (Maybe KnockTarget)
knockTargetAt cfg host mPort = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreAcceptedContacts mStore
    let at e = invHost e == host && maybe True (== fromIntegral (invPort e)) mPort
    pure $ case [ c | c <- contacts, any at (scEndpoints c) ] of
        [c] -> Just (knockTargetOf c)
        _ -> Nothing

-- | The knock target of a stored contact by fingerprint.
knockTargetFor :: AppConfig -> Fingerprint -> IO (Maybe KnockTarget)
knockTargetFor cfg fp = do
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreAcceptedContacts mStore
    pure (knockTargetOf <$> lookupContact fp contacts)
