-- SPDX-License-Identifier: Apache-2.0
-- | The client's lookups for a connect (N3, D22-10, D22-37): a contact's
-- presence record or a card's reach record, with the cache of
-- "UmbraVox.Network.LookupCache" in front.  Nothing is looked up offline,
-- locked, in relay-only or without a leg (discovery off), and what a
-- lookup finds is kept or used only while no lock and no clear happened.
module UmbraVox.TUI.RuntimeLookup
    ( cachedLookup
    , dropLookup
    , cardLookupKey
    , lookupContactHints
    , lookupCardHints
    , lookupAvailable
    ) where

import Control.Exception (SomeException, try)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.IORef (modifyIORef', readIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (epochCurrent, networkEpoch)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (ContactCard(..))
import UmbraVox.Identity.Pin (Fingerprint(..), deriveInvitationCapability)
import UmbraVox.Identity.Store (StoredContact(..), identityStoreIdentity)
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.DHT (resolvePresenceExpiry)
import UmbraVox.Network.DHT.Service (DHTService(..))
import UmbraVox.Network.DHT.Transport (dhtSendRPC)
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.Network.LookupCache
import UmbraVox.Network.PresenceHint (PresenceHint(..), decodeHints)
import UmbraVox.Network.PresenceSync (ContactSlot(..), resolveContactPresenceUntil)
import UmbraVox.TUI.RuntimeRelay (recordRelayOffers)
import UmbraVox.TUI.Types

-- | Bound on one leg of a lookup: a stalled DHT must not hold the dial.
lookupBoundUs :: Int
lookupBoundUs = 10 * 1000000

monotonicSeconds :: IO Word64
monotonicSeconds = (`div` 1000000000) <$> getMonotonicTimeNSec

cachedLookup :: AppConfig -> LookupKey -> IO (Maybe [PresenceHint])
cachedLookup cfg key = do
    now <- monotonicSeconds
    cachedHints (cfgLookupCache cfg) now key

dropLookup :: AppConfig -> LookupKey -> IO ()
dropLookup cfg = dropCached (cfgLookupCache cfg)

cardLookupKey :: ContactCard -> LookupKey
cardLookupKey card = CardLookup (ccToken card) (ccEd25519Public card)

lookupAllowed :: AppConfig -> IO Bool
lookupAllowed cfg = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    mode <- currentReachMode cfg
    pure (not offline && not locked && mode /= Penumbra)

-- | Whether a contact could be looked up now.
lookupAvailable :: AppState -> IO Bool
lookupAvailable st = do
    let cfg = asConfig st
    allowed <- lookupAllowed cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    pure (allowed && not (null mSvc && null mTarget) && not (null mStore))

-- | One claimed lookup of @key@: what @run@ found, kept in the cache.
-- @[]@ when the floor forbids it, it found nothing or a lock came in
-- between.
cachedRun :: AppConfig -> LookupKey -> ByteString -> IO (Maybe ([PresenceHint], Word64))
          -> IO [PresenceHint]
cachedRun cfg key owner run = do
    g <- networkEpoch cfg
    now <- monotonicSeconds
    claimed <- claimLookup (cfgLookupCache cfg) now key owner
    case claimed of
        Nothing -> pure []
        Just ticket -> do
            r <- try run
            current <- epochCurrent cfg g
            case r of
                Left (_ :: SomeException) -> pure []
                Right (Just (hints, expiry)) | current -> do
                    posix <- floor <$> getPOSIXTime :: IO Word64
                    done <- monotonicSeconds
                    storeLookup (cfgLookupCache cfg) done ticket
                        (if expiry > posix then expiry - posix else 0) hints
                    pure hints
                Right _ -> pure []

-- | A contact's presence, on the enabled legs.  'Nothing' when no lookup
-- may be made (no DHT node and no rendezvous target, or a setting).
--
-- The slot is the capability WE granted this contact
-- ('deriveInvitationCapability' from our Ed25519 seed and their full
-- fingerprint), not the contact's stored capability: the stored one is the
-- slot they granted us, which is where we publish our own presence.
lookupContactHints :: AppState -> Fingerprint -> StoredContact -> IO (Maybe [PresenceHint])
lookupContactHints st fp@(Fingerprint fpBytes) c = do
    let cfg = asConfig st
    allowed <- lookupAllowed cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Just store | allowed, not (null mSvc && null mTarget) -> do
            hints <- cachedRun cfg (ContactLookup fpBytes) fpBytes $ do
                secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
                cap <- deriveInvitationCapability secret fp
                let slot = ContactSlot { csOwner = scEd25519Public c, csCapability = cap }
                fmap (maybe Nothing id) . timeout lookupBoundUs $
                    resolveContactPresenceUntil (dsvState <$> mSvc) (dsvTransport <$> mSvc) mTarget slot
            recordRelayOffers cfg c hints
            let relays = [ e | ViaRelay e <- hints ]
            if null relays then pure ()
                else modifyIORef' (cfgContactRelays cfg) (Map.insert fpBytes relays)
            pure (Just hints)
        _ -> pure Nothing

-- | The owner's published address for a card, looked up under the card's
-- slot on the DHT node the user runs.  'Nothing' when no lookup may be
-- made (no DHT node: Internet discovery off, or a setting).
lookupCardHints :: AppState -> ContactCard -> Fingerprint -> IO (Maybe [PresenceHint])
lookupCardHints st card (Fingerprint fpBytes) = do
    let cfg = asConfig st
    allowed <- lookupAllowed cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    case mSvc of
        Just dsv | allowed -> do
            hints <- cachedRun cfg (cardLookupKey card) fpBytes $ do
                mCap <- cardReachCapability (ccToken card) (ccX25519Public card)
                case mCap of
                    Nothing -> pure Nothing
                    Just cap -> do
                        now <- floor <$> getPOSIXTime :: IO Word64
                        r <- timeout lookupBoundUs $ resolvePresenceExpiry (dsvState dsv)
                            (ccEd25519Public card) cap now (dhtSendRPC (dsvTransport dsv))
                        pure $ case r of
                            Just (Right (payload, expiry)) -> (\hs -> (hs, expiry)) <$> decodeHints payload
                            _ -> Nothing
            logEvent cfg "connect.card.reach" [("found", show (length hints))]
            pure (Just hints)
        _ -> pure Nothing
