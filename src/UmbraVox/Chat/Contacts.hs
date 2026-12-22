-- SPDX-License-Identifier: Apache-2.0
-- | Canonical in-memory contact repository (MVP-ID-01).
--
-- This replaces the previous placeholder (@data ContactList = ContactList@).
-- A contact is keyed by its full identity fingerprint, never by a display
-- name or address.  Contacts are /pending/ until the user explicitly marks
-- them verified after comparing the full fingerprint over a separate
-- trusted channel; discovery never promotes a candidate to a trusted
-- contact and never dials a peer automatically.
--
-- The at-rest counterpart is "UmbraVox.Identity.Store".
module UmbraVox.Chat.Contacts
    ( -- * Types
      Contact(..)
    , ContactList
    , ContactError(..)
      -- * Construction
    , emptyContacts
    , contactListFromList
    , contactListToList
      -- * Queries
    , lookupContact
    , contactCount
    , verifiedContacts
    , isVerifiedContact
    , isAcceptedContact
    , acceptedContacts
      -- * Mutation
    , addContact
    , removeContact
    , markContactVerified
    , setContactVerified
      -- * Bounds
    , maxContacts
    ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.ByteString (ByteString)

import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..))
import UmbraVox.Identity.Relationship (ContactState(..))

-- | Maximum contacts held in memory (matches the store bound).
maxContacts :: Int
maxContacts = 256

-- | A contact entry.
data Contact = Contact
    { contactFingerprint :: !Fingerprint
      -- ^ Full identity fingerprint (pin).
    , contactDisplayName :: !(Maybe String)
      -- ^ Local, user-supplied display label; never used for identity.
    , contactVerified    :: !Bool
      -- ^ True only after explicit out-of-band verification.
    , contactEndpoints   :: ![InvEndpoint]
      -- ^ User-entered or card endpoints; untrusted hints.
    , contactEd25519     :: !ByteString
      -- ^ 32-byte Ed25519 public key (from the signed card or handshake).
    , contactX25519      :: !ByteString
      -- ^ 32-byte X25519 public key (from the signed card or handshake).
    , contactState       :: !ContactState
      -- ^ The relationship (MVP-S04): only an accepted contact may chat.
    } deriving stock (Eq, Show)

-- | Contact repository keyed by fingerprint.
newtype ContactList = ContactList (Map.Map Fingerprint Contact)
    deriving stock (Eq, Show)

-- | Fail-closed contact errors.
data ContactError
    = DuplicateContact
    | ContactNotFound
    | ContactLimitReached
    deriving stock (Eq, Show)

-- | Empty contact list.
emptyContacts :: ContactList
emptyContacts = ContactList Map.empty

-- | Build a contact list from entries.  Duplicates resolve to the last
-- entry; callers that need strict behavior should use 'addContact'.
contactListFromList :: [Contact] -> ContactList
contactListFromList = foldl' ins emptyContacts
  where
    ins (ContactList m) c = ContactList (Map.insert (contactFingerprint c) c m)

-- | Contacts sorted by fingerprint for deterministic rendering.
contactListToList :: ContactList -> [Contact]
contactListToList (ContactList m) = sortOn contactFingerprint (Map.elems m)

-- | Look up a contact by fingerprint.
lookupContact :: Fingerprint -> ContactList -> Maybe Contact
lookupContact fp (ContactList m) = Map.lookup fp m

-- | Number of contacts.
contactCount :: ContactList -> Int
contactCount (ContactList m) = Map.size m

-- | Only verified contacts.
verifiedContacts :: ContactList -> [Contact]
verifiedContacts = filter contactVerified . contactListToList

-- | Only accepted contacts (verified or not).
acceptedContacts :: ContactList -> [Contact]
acceptedContacts = filter ((== ContactAccepted) . contactState) . contactListToList

-- | Whether a fingerprint belongs to an accepted contact.
isAcceptedContact :: Fingerprint -> ContactList -> Bool
isAcceptedContact fp cl = maybe False ((== ContactAccepted) . contactState) (lookupContact fp cl)

-- | Whether a fingerprint belongs to a verified contact.
isVerifiedContact :: Fingerprint -> ContactList -> Bool
isVerifiedContact fp cl = maybe False contactVerified (lookupContact fp cl)

-- | Add a contact.  Duplicate fingerprints are rejected; a contact never
-- silently replaces an existing pin (identity changes are hard failures).
addContact :: Contact -> ContactList -> Either ContactError ContactList
addContact c (ContactList m)
    | Map.member (contactFingerprint c) m = Left DuplicateContact
    | Map.size m >= maxContacts = Left ContactLimitReached
    | otherwise = Right (ContactList (Map.insert (contactFingerprint c) c m))

-- | Remove a contact.
removeContact :: Fingerprint -> ContactList -> Either ContactError ContactList
removeContact fp (ContactList m)
    | Map.member fp m = Right (ContactList (Map.delete fp m))
    | otherwise = Left ContactNotFound

-- | Mark a contact verified.  This is the only path to trust.
markContactVerified :: Fingerprint -> ContactList -> Either ContactError ContactList
markContactVerified fp cl = setContactVerified fp True cl

-- | Set the verified flag explicitly.  Un-verifying a contact is an
-- explicit user action, never a side effect of discovery or transport.
setContactVerified :: Fingerprint -> Bool -> ContactList -> Either ContactError ContactList
setContactVerified fp verified (ContactList m) =
    case Map.lookup fp m of
        Nothing -> Left ContactNotFound
        Just c
            | verified && contactState c /= ContactAccepted -> Left ContactNotFound
            | otherwise -> Right (ContactList (Map.insert fp (c { contactVerified = verified }) m))
