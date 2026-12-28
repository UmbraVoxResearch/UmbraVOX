-- SPDX-License-Identifier: Apache-2.0
-- | What a card adds to the stored contacts (STEP-1 section 4): a new
-- pending contact with the card's addresses and relays, or, for keys that
-- already are a contact's, newer places to reach it.  Name, verification and
-- state of a stored contact never change; a blocked identity is never
-- stored.  Nothing is dialled or looked up here.
module UmbraVox.App.CardImport
    ( Imported(..)
    , cardContact
    , cardRoutesOf
    , importCard
    , updateKnownContact
    ) where

import qualified Data.ByteString as BS
import Data.IORef (readIORef)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.OwnRelay (noteCardRelays)
import UmbraVox.App.Startup (addPendingContact, nudgeRelayRuntime, syncContactsFromStore)
import UmbraVox.Identity.Card (CardDates(..), CardRelay(..), ContactCard(..))
import UmbraVox.Identity.CardAddress (HostClass(..), classifyHost)
import UmbraVox.Identity.Pin (Fingerprint, InvRelay(..))
import UmbraVox.Identity.Store
    ( ContactRoutes(..), ContactState(..), StoreError(..), StoredContact(..), identityStoreUpdateRoutes )

data Imported
    = ImportedNew
    | ImportedKnown !Bool  -- ^ stored before; whether where to reach it changed
    deriving stock (Eq, Show)

-- | The card's relays as a contact keeps them: never one in the local
-- network, which a card cannot be ticked for.
contactRelaysOf :: ContactCard -> [InvRelay]
contactRelaysOf card =
    [ InvRelay (crHost r) (crPort r) (crKey r)
    | r <- ccRelays card, classifyHost (crHost r) `notElem` [HostLocal, HostRefused] ]

-- | The pending contact a card gives.  The card's addresses must already be
-- the usable ones.
cardContact :: ContactCard -> Fingerprint -> StoredContact
cardContact card fp = StoredContact
    { scFingerprint = fp, scEd25519Public = ccEd25519Public card, scX25519Public = ccX25519Public card
    , scName = ccName card, scVerified = False, scEndpoints = ccEndpoints card
    , scCapability = BS.empty, scRelays = contactRelaysOf card, scState = ContactPending
    , scCardToken = ccToken card }

cardRoutesOf :: ContactCard -> ContactRoutes
cardRoutesOf card =
    ContactRoutes (cdIssued (ccDates card)) (ccToken card) (ccEndpoints card) (contactRelaysOf card)

-- | Store a card.  A card put together again from a stored row (issue time
-- 0) changes nothing.
importCard :: AppConfig -> ContactCard -> Fingerprint -> IO (Either StoreError Imported)
importCard cfg card fp = do
    added <- addPendingContact cfg (cardContact card fp)
    case added of
        Right () -> do
            _ <- updateKnownContact cfg card fp
            noteCardRelays cfg (ccRelays card)
            pure (Right ImportedNew)
        Left StoreDuplicateContact
            | cdIssued (ccDates card) == 0 -> pure (Right (ImportedKnown False))
            | otherwise -> do
                noteCardRelays cfg (ccRelays card)
                fmap ImportedKnown <$> updateKnownContact cfg card fp
        Left e -> pure (Left e)

-- | Newer places for a contact that is stored; an older card changes nothing.
updateKnownContact :: AppConfig -> ContactCard -> Fingerprint -> IO (Either StoreError Bool)
updateKnownContact cfg card fp = readIORef (cfgIdentityStore cfg) >>= \case
    Nothing -> pure (Left StoreReleased)
    Just store -> do
        r <- identityStoreUpdateRoutes store fp (cardRoutesOf card)
        syncContactsFromStore cfg store
        nudgeRelayRuntime cfg
        pure r
