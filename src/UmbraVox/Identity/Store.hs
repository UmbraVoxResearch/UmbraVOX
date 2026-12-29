-- SPDX-License-Identifier: Apache-2.0
-- | Encrypted durable identity and verified-contact store (MVP-ID-02).
--
-- This is the single canonical at-rest identity/contact repository.  It
-- replaces the placeholder @Chat.Contacts@ model and the legacy identity
-- export/wrapping paths, which are not used by the production profile.
--
-- == On-disk format
--
-- > "UVSTORE1" (8)  magic
-- > version    (1)  = 1
-- > salt       (32) per-install random salt
-- > nonce      (12) fresh per save
-- > ciphertext (n)  AES-256-GCM over the versioned payload
-- > tag        (16)
--
-- The additional authenticated data is @magic <> version@.  The payload
-- contains the long-term identity keys, the verified-contact list and,
-- from payload version 3, the optional DHT node secret; from version 4
-- each contact also carries the relays it waits at (T04 item 5B).
--
-- == Payload versions
--
-- 1: identity keys, contacts.  2: each contact also carries its presence
-- capability.  3 (owner decision 2026-12-16, "DHT node key in the identity
-- store"): after the contacts, @dhtLen(1) || dhtSecret@ with dhtLen 0 or
-- 32, the X25519 static secret of this user's DHT node.  It is a separate
-- random key, never derived from the identity.  Versions 1 and 2 still
-- open (no DHT secret) and are written as version 3 on the next save.
-- 4 (T04 item 5B): each contact also carries the relays it waits at.
-- 5 (owner decision 2026-12-17, S1: all settings in the encrypted store):
-- after the DHT secret, a settings block @count(1)@ then per entry
-- @keyLen(1) || key || valueLen(2, big-endian) || value@, keys strictly
-- ascending (canonical, no duplicates), at most 'storeMaxSettings'
-- entries, keys of 1..32 characters @[a-z0-9._-]@, values of at most
-- 'storeMaxSettingLen' bytes.  Older versions open with no settings.
-- 6 (privacy review 2026-12-17, F7 in part): a version 5 payload padded
-- with zeros to a multiple of 'storePadBlock' (@6 || bodyLen(4) || body ||
-- zeros@), so the file's length moves only in 4 KiB steps.
-- 7 (owner decision 2026-12-18, contact cards; doc/recovery/CONTACT-CARD.md):
-- padded like version 6 (@7 || bodyLen(4) || body || zeros@), where the
-- body is a version 5 body followed by the blocked list, @count(2,
-- big-endian)@ then per entry @Ed25519 public(32) || X25519 public(32)@,
-- at most 'storeMaxBlocked', no X25519 key twice, and the contact-card
-- token, @len(1) || token@ with len 0 or 16.  Versions 1 to 6 still open
-- (no blocked keys, no card token).
-- 8 (owner decisions MVP-S04/S06, 2026-12-18; UVS-02, findings WF-01 to
-- WF-04): laid out as version 7, except that each contact's status byte is
-- a flag set (bit 0 verified, bit 1 accepted; 0 pending, 2 accepted, 3
-- accepted and verified; anything else, including verified-but-pending, is
-- malformed) and each contact ends with @len(1) || card token@ (len 0 or
-- 16): the card a pending contact was imported from, so a request can be
-- sent again.  A save of this version wrote 8, so a binary that predates the
-- relationship state cannot open the store and read a pending contact as
-- trusted (COMPAT-01: no downgrade writes).
-- 9 (owner decision D22-38): a version 8 body followed by the bootstrap
-- section ('UmbraVox.Identity.BootstrapStore'), padded the same way.  Every
-- save wrote 9, so an older app refuses a converted store; a version 8
-- store opens with no lists.
-- 10: version 9 with the personal cards ('UmbraVox.Identity.Cards') before
-- the bootstrap section.  A save of this version wrote 10, so a program that
-- knows only version 9 refuses the store and leaves it as it is; a version 9
-- store opens with no personal cards and the same card token.
-- 11: version 10 with the relay section ('UmbraVox.Identity.RelayStore')
-- between the personal cards and the bootstrap section.  Every save writes
-- version 11; a version 10 store opens with no relays.  In version 11 each
-- personal card also has its "Ask me first" tick and the relays it names; a
-- version 10 card opens ticked and with none.
-- 12: version 11 with the longer relay section (standby, claimed addresses).
-- Every save wrote version 12.
-- 13: version 12 with the helping section ('UmbraVox.Identity.HelpStore')
-- after the relay section, whose runs count days.  Every save writes
-- version 13; older versions open with no helping state.
-- Migration (FINISH-PRODUCTION-MVP.md section 8): a contact of version 7 or
-- older that is verified becomes accepted and verified (verification was
-- only ever done on a mutual invitation (then) or an explicitly accepted
-- relationship); every other contact becomes pending, never accepted, so a
-- card import, a typed-address first use or a stranger of an earlier build is not
-- promoted by an upgrade.  The user re-sends or re-accepts the request.
-- Every capability of an older store is dropped ('migratedCapability'):
-- nothing is published or parked under a legacy capability until the two
-- sides exchange fresh ones after acceptance.
--
-- == Key derivation
--
-- The wrapping key is HKDF-SHA256(salt, passphrase, info) with a
-- per-install random salt stored beside the ciphertext.  A wrong
-- passphrase fails the GCM tag check; there is no plaintext marker.
--
-- == Durability and permissions
--
-- Writes are atomic: temp file in the same directory, @fsync@, @rename@.
-- The store directory is created @0700@ and the store file @0600@.  No
-- secret, contact or identity material is ever written in plaintext.
--
-- == Limits
--
-- Store size is bounded (@storeMaxSize@), contacts are bounded
-- (@storeMaxContacts@), names and endpoints are bounded, and every parser
-- rejects trailing or malformed data.
module UmbraVox.Identity.Store
    ( -- * Types
      StoredContact(..)
    , ContactState(..)
    , storedAccepted
    , BlockedKey(..)
    , IdentityStore
    , StoreError(..)
    , CardRefusal(..)
      -- * Bounds
    , storeMaxSize
    , storeMaxContacts
      -- * Lifecycle
    , createIdentityStore
    , unlockIdentityStore
    , openIdentityStore
    , openIdentityStoreWith
    , identityStoreIdentity
    , identityStoreReplaceIdentity
    , identityStoreCheckPassphrase
    , identityStoreChangePassphrase
    , identityStoreRelease
    , identityStoreFingerprint
    , identityStoreContacts
    , identityStoreAcceptedContacts
    , identityStorePath
    , identityStoreWithSteps
      -- * Contact management
    , identityStoreAddContact
    , identityStoreWithContacts
    , identityStoreRemoveContact
    , identityStoreMarkVerified
    , identityStoreSetContactName
    , identityStoreAdoptContactName
    , NameRefusal(..)
    , identityStoreAcceptContact
    , identityStoreAcceptRequest
    , CardUse(..)
    , unconfirmedContact
    , identityStoreNoteCardTried
    , identityStoreNoteCardTriedOnce
      -- * Where to reach a contact, from its cards
    , identityStoreUpdateRoutes
    , ContactRoutes(..)
    , routesKey
    , identityStoreChangeSetting
    , identityStoreAddPending
    , identityStoreSetContactRelays
    , identityStoreSetContactEndpoints
    , identityStoreSetContactCapability
    , lookupContact
      -- * Identity binding
    , identityStoreVerifyIdentity
      -- * Blocked keys and the contact card (payload version 7)
    , storeMaxBlocked
    , cardTokenLen
    , identityStoreBlocked
    , identityStoreBlock
    , identityStoreUnblock
    , identityStoreIsBlocked
    , identityStoreCardToken
    , identityStoreSetCardToken
      -- * Personal cards (payload version 10)
    , identityStoreCards
    , identityStoreNewCard
    , identityStoreNewCardWith
    , identityStoreCancelCard
    , identityStoreDeleteCard
    , encodeStorePayloadV10
    , decodeStorePayloadV10
      -- * DHT node secret (payload version 3)
    , identityStoreDHTSecret
    , identityStoreSetDHTSecret
      -- * Settings (payload version 5)
    , storeMaxSettings
    , storeMaxSettingLen
    , validSettingKey
    , identityStoreSetting
    , identityStoreSettings
    , identityStoreSetSetting
    , identityStoreSetSettings
      -- * Encoding helpers (exported for tests)
    , encodeStorePayload
    , encodeStorePayloadWith
    , decodeStorePayload
    , decodeStorePayloadWith
    , encodeStorePayloadFull
    , decodeStorePayloadFull
    , padStorePayload
    , encodeStorePayloadV7
    , encodeStorePayloadV8
    , encodeStorePayloadV9
    , decodeStorePayloadV7
    , decodeStorePayloadV9
      -- * Bootstrap lists (payload version 9)
    , identityStoreBootstrap
    , identityStoreChangeBootstrap
      -- * Relays (payload version 11)
    , identityStoreRelays
    , identityStoreChangeRelays
      -- * Helping others (payload version 13)
    , identityStoreHelp
    , identityStoreChangeHelp
    , encodeStorePayloadV13
    , decodeStorePayloadV13
    , encodeStorePayloadV11
    , encodeStorePayloadV12
    , decodeStorePayloadV11
    , storePadBlock
    , deriveStoreKey
    ) where

import UmbraVox.Crypto.ConstantTime (constantEq)
import Control.Exception
    ( IOException, SomeAsyncException, bracket, SomeException, catch, fromException, onException, throwIO, try
    , uninterruptibleMask_ )
import Control.Monad (unless)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (isJust)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import UmbraVox.Identity.BootstrapStore
    ( BootstrapState, decodeBootstrap, emptyBootstrap, encodeBootstrap )
import UmbraVox.Identity.Cards
    ( CardRefusal(..), CardTerms, NewCard(..), OwnCard(..), addCardWith, cancelAllCards, cancelCard
    , cardAwaits, cardTokenLen, cardsValid, decodeCards, decodeCardsV11, defaultTerms, deleteCard, encodeCards
    , encodeCardsV11, freshCardToken, noteCardTried, useCard )
import UmbraVox.Identity.Relationship (ContactState(..))
import UmbraVox.App.RelayPick (RelayState, emptyRelayState, relayStateValid)
import UmbraVox.App.HelpRules (HelpState, emptyHelpState, helpStateValid)
import UmbraVox.Identity.HelpStore (decodeHelpState, encodeHelpState)
import UmbraVox.Identity.RelayStore
    ( decodeRelayState, decodeRelayStateV11, decodeRelayStateV12, encodeRelayState, encodeRelayStateV11
    , encodeRelayStateV12 )
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32)
import System.Directory
    ( doesFileExist )

import UmbraVox.App.DurableFile (Steps, realSteps, replaceFile)
import UmbraVox.App.SettingRows (lookupRow, putRow, rowBytes, rowKeyLen, rowsOf)
import qualified UmbraVox.Crypto.Generated.FFI.GCM as GCMFFI
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (SecureBytes, copySecureBytes, fromByteString, toByteString, zeroAndFree)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Passphrase (oldForm)
import UmbraVox.Identity.Pin
    ( Fingerprint(..), InvEndpoint(..), InvRelay(..), encodeInvRelays, parseInvRelays
    , invitationMaxRelays, fingerprintFromBytes
    , fingerprintsEqual, identityFingerprint, sanitizeDisplayName
    , NameClash, nameClash )

------------------------------------------------------------------------
-- Errors
------------------------------------------------------------------------

-- | Fail-closed store errors.
data StoreError
    = StoreNotFound
      -- ^ The store file does not exist.
    | StoreCorrupted !String
      -- ^ Malformed, truncated, oversized or otherwise invalid data.
    | StoreWrongPassphrase
      -- ^ AEAD authentication failed.
    | StoreUnsupportedVersion !Word8
      -- ^ Unknown envelope or payload version.
    | StoreTooLarge
      -- ^ Input or decoded payload exceeds a bound.
    | StoreWriteFailed !String
      -- ^ The write failed.  The previous file is preserved unless only the
      -- directory sync failed: then the new one may be in place.
    | StoreIdentityMismatch
      -- ^ Stored identity does not match the pinned identity.
    | StoreInvalidContact !String
      -- ^ Contact failed validation.
    | StoreDuplicateContact
      -- ^ Contact fingerprint already present.
    | StoreReleased
      -- ^ The handle was released (lock, Quit) or replaced (Reset identity):
      -- nothing is written through it.
    | StoreBlockedContact
      -- ^ The identity is on the blocked list.
    | StoreCardRefused !CardRefusal
      -- ^ A change to the personal cards is against their rules.
    | StoreNotAccepted
      -- ^ The contact is pending: not an accepted relationship.
    | StoreEitherPassphrase !String
      -- ^ A passphrase change failed and could not be taken back: the file
      -- opens with the old passphrase or with the new one.
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Types and bounds
------------------------------------------------------------------------

-- | A verified (or pending) contact entry.
data StoredContact = StoredContact
    { scFingerprint   :: !Fingerprint
    , scEd25519Public :: !ByteString
    , scX25519Public  :: !ByteString
    , scName          :: !(Maybe String)
    , scVerified      :: !Bool
    , scEndpoints     :: ![InvEndpoint]
    , scCapability    :: !ByteString
      -- ^ Presence-slot capability granted to this contact by our
      -- contact (32 bytes, 'UmbraVox.Identity.Pin.deriveInvitationCapability'
      -- or received in theirs); empty when none was exchanged.
    , scRelays        :: ![InvRelay]
      -- ^ Relays this contact waits at for us (from a
      -- session message; T04 item 5B); at most 'invitationMaxRelays'.
    , scState         :: !ContactState
      -- ^ The relationship (MVP-S04): only an accepted contact may chat,
      -- knock, publish or look up presence, park at a relay or be accepted
      -- inbound.  Verification ('scVerified') is a separate flag and only
      -- an accepted contact can carry it.
    , scCardToken     :: !ByteString
      -- ^ The card token of the card a pending contact came from (16
      -- bytes), so the request can be sent again; empty otherwise.
    } deriving stock (Eq, Show)

-- | Whether a stored contact is an accepted relationship: the one test
-- every authorization point uses (UVS-04).
storedAccepted :: StoredContact -> Bool
storedAccepted c = scState c == ContactAccepted

-- | A blocked identity: its two public keys (the fingerprint follows from
-- them).  A blocked key is refused before the PQXDH computation.
data BlockedKey = BlockedKey
    { bkEd25519Public :: !ByteString
    , bkX25519Public  :: !ByteString
    } deriving stock (Eq, Show)

-- | In-memory handle to an unlocked store.  The passphrase stays in a
-- pinned, zeroed-on-free buffer of the handle's own (the caller zeroes what
-- it passed in) and is used only to re-encrypt on save.
data IdentityStore = IdentityStore
    { isPath       :: !FilePath
    , isSecret     :: !(IORef (ByteString, SecureBytes))
      -- ^ salt and passphrase; changed only under 'isLock'
    , isIdentity   :: !IdentityKey
    , isContacts   :: !(IORef [StoredContact])
    , isDHTSecret  :: !(IORef (Maybe ByteString))
      -- ^ X25519 static secret of the DHT node (payload version 3)
    , isSettings   :: !(IORef (Map.Map String ByteString))
      -- ^ Settings (payload version 5), bounded and validated
    , isExtras     :: !(IORef StoreExtras)
      -- ^ Blocked identities and the contact-card token (version 7)
    , isCards      :: !(IORef [OwnCard])
      -- ^ Personal cards (version 10)
    , isBootstrap  :: !(IORef BootstrapState)
      -- ^ Imported bootstrap lists and typed entries (version 9)
    , isRelays     :: !(IORef RelayState)
      -- ^ Known relays, the drawn one and the entry codes taken (version 11)
    , isHelp       :: !(IORef HelpState)
      -- ^ Helping others: the answer and the networks (version 13)
    , isLock       :: !(MVar ())
      -- ^ Held across every change and its write (and the restore when the
      -- write fails), so two writers never lose each other's change
      -- (security review 2026-12-17, M3).
    , isCurrent    :: !(IORef Int)
      -- ^ The epoch that may write, shared by the handles derived from one
      -- unlock; 'releasedEpoch' after a release.  Read and set under 'isLock'.
    , isEpoch      :: !Int
    , isSteps      :: !Steps
      -- ^ How a save reaches the disk; 'realSteps' except in tests.
    }

-- | No handle has this epoch: a released store takes no write.
releasedEpoch :: Int
releasedEpoch = -1

-- | Display only; never prints secrets.
instance Show IdentityStore where
    show s = "IdentityStore {path = " ++ show (isPath s) ++ ", <redacted>}"

-- | Maximum store file size in bytes.
storeMaxSize :: Int
storeMaxSize = 65536

-- | Maximum number of contacts.
storeMaxContacts :: Int
storeMaxContacts = 256

storeMagic :: ByteString
storeMagic = "UVSTORE1"

storeVersion :: Word8
storeVersion = 1

payloadVersion :: Word8
payloadVersion = 5

-- | Version 6 is version 5 padded: @6 || bodyLen(4, big-endian) || body ||
-- zeros@, where @5 || body@ is a version 5 payload and the whole is a
-- multiple of 'storePadBlock' (or the largest payload that fits).
-- Finding (privacy review 2026-12-17, F7 in part): the file's length
-- followed the settings and every contact, so a copy of the file told
-- the stop and a contact added.  Fix: 'writeStore' writes version 6.
-- Verified: identity-store (padded lengths, round trip, malformed padding).
paddedPayloadVersion :: Word8
paddedPayloadVersion = 6

-- | The padding step of a written store payload.
storePadBlock :: Int
storePadBlock = 4096

-- | The largest payload that fits the file: 'storeMaxSize' less the
-- envelope (magic, version, salt, nonce, tag).
storeMaxPayload :: Int
storeMaxPayload = storeMaxSize - (8 + 1 + saltLen + nonceLen + tagLen)

-- | A version 5 payload padded as version 6; 'Nothing' when it does not
-- fit the file.
padStorePayload :: ByteString -> Maybe ByteString
padStorePayload p
    | BS.null p || BS.head p /= payloadVersion = Nothing
    | otherwise = padBody paddedPayloadVersion (BS.drop 1 p)

-- | @version || bodyLen(4) || body || zeros@ to the next 'storePadBlock'
-- (or the largest payload that fits); 'Nothing' when it does not fit.
padBody :: Word8 -> ByteString -> Maybe ByteString
padBody version body
    | total > storeMaxPayload = Nothing
    | otherwise = Just (BS.singleton version <> be32 n <> body
                        <> BS.replicate (padded - total) 0)
  where
    n = BS.length body
    total = 1 + 4 + n
    padded = min storeMaxPayload (((total + storePadBlock - 1) `div` storePadBlock) * storePadBlock)
    be32 x = BS.pack [ fromIntegral (x `div` 16777216), fromIntegral (x `div` 65536 `mod` 256)
                     , fromIntegral (x `div` 256 `mod` 256), fromIntegral (x `mod` 256) ]

-- | The body inside a padded payload (version 6 or 7): the length in
-- bounds, the padding all zeros and of the length 'padBody' gives.
unpadBody :: ByteString -> Maybe ByteString
unpadBody bs
    | BS.length bs < 5 || BS.length bs > storeMaxPayload = Nothing
    | n > BS.length bs - 5 = Nothing
    | BS.any (/= 0) pad = Nothing
    | fmap BS.length (padBody (BS.head bs) body) /= Just (BS.length bs) = Nothing
    | otherwise = Just body
  where
    n = foldl (\acc i -> acc * 256 + fromIntegral (BS.index bs i)) 0 [1 .. 4] :: Int
    body = BS.take n (BS.drop 5 bs)
    pad = BS.drop (5 + n) bs

-- | Version 7: padded; the body ends with the blocked list and the card
-- token.
blockedPayloadVersion :: Word8
blockedPayloadVersion = 7

-- | Version 8: version 7 with the relationship state and card token per
-- contact (see the module header).
relationshipPayloadVersion :: Word8
relationshipPayloadVersion = 8

-- | Version 9: version 8 with the bootstrap section after the card token
-- ('UmbraVox.Identity.BootstrapStore').
bootstrapPayloadVersion :: Word8
bootstrapPayloadVersion = 9

-- | Version 10: version 9 with the personal cards before the bootstrap
-- section.
cardsPayloadVersion :: Word8
cardsPayloadVersion = 10

-- | Version 11: version 10 with the relay section before the bootstrap
-- section.  Every save writes it.
relaysPayloadVersion :: Word8
relaysPayloadVersion = 11

pairPayloadVersion :: Word8
pairPayloadVersion = 12

-- | Version 13: version 12 with the helping section after the relays.
helpPayloadVersion :: Word8
helpPayloadVersion = 13

-- | Maximum number of blocked identities.
storeMaxBlocked :: Int
storeMaxBlocked = 256

-- | Blocked keys and the card token (empty before version 7).
type StoreExtras = ([BlockedKey], ByteString)

noExtras :: StoreExtras
noExtras = ([], BS.empty)

-- | Each key 32 bytes, at most 'storeMaxBlocked', no X25519 key twice; the
-- token empty or 'cardTokenLen' bytes.
extrasValid :: StoreExtras -> Bool
extrasValid (blocked, token) =
    length blocked <= storeMaxBlocked
        && all (\b -> BS.length (bkEd25519Public b) == 32 && BS.length (bkX25519Public b) == 32) blocked
        && Map.size (Map.fromList [(bkX25519Public b, ()) | b <- blocked]) == length blocked
        && (BS.null token || BS.length token == cardTokenLen)

encodeExtras :: StoreExtras -> ByteString
encodeExtras (blocked, token) =
    BS.pack [fromIntegral (length blocked `div` 256), fromIntegral (length blocked `mod` 256)]
        <> BS.concat [bkEd25519Public b <> bkX25519Public b | b <- blocked]
        <> BS.singleton (fromIntegral (BS.length token)) <> token

-- | The extras of a payload of @version@ and what follows them: nothing
-- before version 7, the bootstrap section from version 9.
decodeExtrasAt :: Word8 -> ByteString -> Maybe (StoreExtras, ByteString)
decodeExtrasAt version bs
    | version < blockedPayloadVersion = if BS.null bs then Just (noExtras, BS.empty) else Nothing
    | otherwise = do
        let (own, after) = BS.splitAt (extrasLength bs) bs
        extras <- decodeExtras own
        if version >= bootstrapPayloadVersion || BS.null after then Just (extras, after) else Nothing

-- | The length the blocked list and card token at the start of @bs@ claim;
-- 'decodeExtras' checks them.
extrasLength :: ByteString -> Int
extrasLength bs
    | BS.length bs < 2 = BS.length bs
    | otherwise = case BS.uncons (BS.drop tokenAt bs) of
        Just (len, _) -> tokenAt + 1 + fromIntegral len
        Nothing -> BS.length bs
  where
    tokenAt = 2 + 64 * (fromIntegral (BS.index bs 0) * 256 + fromIntegral (BS.index bs 1))

-- | The blocked list and the card token, and nothing after them.
decodeExtras :: ByteString -> Maybe StoreExtras
decodeExtras bs
    | BS.length bs < 3 = Nothing
    | BS.length bs < 2 + 64 * count + 1 = Nothing
    | BS.length rest /= 1 + fromIntegral (BS.head rest) = Nothing
    | not (extrasValid extras) = Nothing
    | otherwise = Just extras
  where
    count = fromIntegral (BS.index bs 0) * 256 + fromIntegral (BS.index bs 1) :: Int
    rest = BS.drop (2 + 64 * count) bs
    extras = ( [ BlockedKey (BS.take 32 e) (BS.drop 32 e)
               | i <- [0 .. count - 1], let e = BS.take 64 (BS.drop (2 + 64 * i) bs) ]
             , BS.drop 1 rest )

-- | Version 4 payloads carry per-contact relays and end after the DHT
-- node secret (no settings).
relayPayloadVersion :: Word8
relayPayloadVersion = 4

-- | Maximum number of settings.
storeMaxSettings :: Int
storeMaxSettings = 32

-- | Maximum length of one setting value in bytes.
storeMaxSettingLen :: Int
storeMaxSettingLen = 512

-- | A setting key: 1..32 characters of @[a-z0-9._-]@.
validSettingKey :: String -> Bool
validSettingKey k =
    not (null k) && length k <= 32 && all (\c -> isAsciiLower c || isDigit c || c `elem` ("._-" :: String)) k

settingsValid :: Map.Map String ByteString -> Bool
settingsValid m =
    Map.size m <= storeMaxSettings
        && all validSettingKey (Map.keys m)
        && all ((<= storeMaxSettingLen) . BS.length) (Map.elems m)

-- | Version 3 payloads carry no per-contact relays; the DHT node secret
-- follows the contacts from this version on.
dhtPayloadVersion :: Word8
dhtPayloadVersion = 3

-- | Version 2 payloads end after the contacts (no DHT node secret).
capabilityPayloadVersion :: Word8
capabilityPayloadVersion = 2

-- | Length of the DHT node secret when present.
dhtSecretLen :: Int
dhtSecretLen = 32

-- | Version 1 payloads carry no contact capabilities; every contact decodes
-- with an empty 'scCapability'.  Version 2 appends @capLen(1) || capability@
-- to each contact (MVP-NET-DHT presence slots, invitation v2).
legacyPayloadVersion :: Word8
legacyPayloadVersion = 1

-- | Length of a contact capability when present.
capabilityLen :: Int
capabilityLen = 32

nonceLen, tagLen, saltLen, keyLen, nameMaxLen, endpointMaxCount :: Int
nonceLen = 12
tagLen = 16
saltLen = 32
keyLen = 32
nameMaxLen = 64
endpointMaxCount = 8

------------------------------------------------------------------------
-- Key derivation
------------------------------------------------------------------------

-- | Derive the 32-byte wrapping key from a passphrase and salt.
--
-- HKDF-SHA256 Extract-then-Expand with a fixed domain-separation info
-- string.  The salt is per-install random (@saltLen@ bytes).
deriveStoreKey :: ByteString -> ByteString -> IO ByteString
deriveStoreKey salt passphrase
    | BS.length salt /= saltLen =
        ioError (userError "deriveStoreKey: salt must be 32 bytes")
    | otherwise = do
        prk <- HKDFFFI.hkdfSHA256Extract salt passphrase
        HKDFFFI.hkdfSHA256Expand prk (C8.pack "UmbraVox_IdentityStore_v1") keyLen

------------------------------------------------------------------------
-- Payload encoding
------------------------------------------------------------------------

-- | Encode the plaintext payload: identity keys plus contacts.
--
-- Returns 'Nothing' when the contact count exceeds @storeMaxContacts@ or a
-- contact cannot be encoded; the caller must refuse to write such a store.
encodeStorePayload :: IdentityKey -> [StoredContact] -> IO (Maybe ByteString)
encodeStorePayload identity contacts = encodeStorePayloadWith identity contacts Nothing

-- | 'encodeStorePayload' with the DHT node secret (32 bytes, or none).
encodeStorePayloadWith :: IdentityKey -> [StoredContact] -> Maybe ByteString -> IO (Maybe ByteString)
encodeStorePayloadWith identity contacts mDHT = encodeStorePayloadFull identity contacts mDHT Map.empty

-- | The current payload (version 5): identity, contacts, the DHT node
-- secret and the settings.  'Nothing' when anything is out of bounds.
encodeStorePayloadFull
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> IO (Maybe ByteString)
encodeStorePayloadFull = encodeStorePayloadAs payloadVersion

-- | 'encodeStorePayloadFull' with the contacts laid out as @layout@ (5 or
-- 8); the version byte is always 5 (the caller pads it as 7 or 8).
encodeStorePayloadAs
    :: Word8 -> IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> IO (Maybe ByteString)
encodeStorePayloadAs layout identity contacts mDHT settings
    | not (settingsValid settings) = pure Nothing
    | length contacts > storeMaxContacts = pure Nothing
    | maybe False ((/= dhtSecretLen) . BS.length) mDHT = pure Nothing
    | otherwise = do
        econtacts <- traverse (encodeContact layout) contacts
        edSecret <- toByteString (ikEd25519Secret identity)
        xSecret <- toByteString (ikX25519Secret identity)
        pure $ case sequence econtacts of
            Nothing -> Nothing
            Just parts -> Just $
                BS.singleton payloadVersion
                    <> edSecret
                    <> ikEd25519Public identity
                    <> xSecret
                    <> ikX25519Public identity
                    <> word16 (fromIntegral (length contacts))
                    <> BS.concat parts
                    <> maybe (BS.singleton 0) (\d -> BS.singleton (fromIntegral dhtSecretLen) <> d) mDHT
                    <> encodeSettings settings
  where
    word16 :: Word16 -> ByteString
    word16 w = BS.pack [fromIntegral (w `div` 256), fromIntegral (w `mod` 256)]

-- | The payload every save writes (version 7, padded): the version 5
-- body, the blocked list and the card token.  'Nothing' when anything is
-- out of bounds or it does not fit the file.
encodeStorePayloadV7
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> IO (Maybe ByteString)
encodeStorePayloadV7 = encodeExtrasPayload blockedPayloadVersion payloadVersion

-- | The payload every save writes (version 8, padded): version 7 with the
-- relationship state and card token of each contact.
encodeStorePayloadV8
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> IO (Maybe ByteString)
encodeStorePayloadV8 = encodeExtrasPayload relationshipPayloadVersion relationshipPayloadVersion

encodeExtrasPayload
    :: Word8 -> Word8 -> IdentityKey -> [StoredContact] -> Maybe ByteString
    -> Map.Map String ByteString -> [BlockedKey] -> ByteString -> IO (Maybe ByteString)
encodeExtrasPayload version layout identity contacts mDHT settings blocked token
    | not (extrasValid (blocked, token)) = pure Nothing
    | otherwise = do
        mv5 <- encodeStorePayloadAs layout identity contacts mDHT settings
        pure (mv5 >>= \v5 -> padBody version (BS.drop 1 v5 <> encodeExtras (blocked, token)))

-- | Version 8 followed by the bootstrap section, padded (before version
-- 10).
encodeStorePayloadV9
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> BootstrapState -> IO (Maybe ByteString)
encodeStorePayloadV9 identity contacts mDHT settings blocked token boot = do
    mv8 <- encodeStorePayloadV8 identity contacts mDHT settings blocked token
    pure (mv8 >>= unpadBody >>= \body -> padBody bootstrapPayloadVersion (body <> encodeBootstrap boot))

-- | Version 8, the personal cards and the bootstrap section, padded (before
-- version 11).
encodeStorePayloadV10
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> [OwnCard] -> BootstrapState -> IO (Maybe ByteString)
encodeStorePayloadV10 identity contacts mDHT settings blocked token cards boot
    | not (cardsValid token cards) = pure Nothing
    | otherwise = do
        mv8 <- encodeStorePayloadV8 identity contacts mDHT settings blocked token
        let tail10 = encodeCards cards <> encodeBootstrap boot
        pure (mv8 >>= unpadBody >>= \body -> padBody cardsPayloadVersion (body <> tail10))

-- | The payload every save writes (version 13, padded): version 12 with the
-- helping section.
encodeStorePayloadV13
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> [OwnCard] -> RelayState -> HelpState -> BootstrapState
    -> IO (Maybe ByteString)
encodeStorePayloadV13 identity contacts mDHT settings blocked token cards relays help boot
    | not (helpStateValid help) = pure Nothing
    | otherwise = encodeRelaysPayload helpPayloadVersion (\r -> encodeRelayState r <> encodeHelpState help)
        identity contacts mDHT settings blocked token cards relays boot

-- | Version 12: version 8, the personal cards, the relays and the bootstrap
-- section.
encodeStorePayloadV12, encodeStorePayloadV11
    :: IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> [OwnCard] -> RelayState -> BootstrapState -> IO (Maybe ByteString)
encodeStorePayloadV12 = encodeRelaysPayload pairPayloadVersion encodeRelayStateV12
-- | The former layout, for the tests of reading it.
encodeStorePayloadV11 = encodeRelaysPayload relaysPayloadVersion encodeRelayStateV11

encodeRelaysPayload
    :: Word8 -> (RelayState -> ByteString)
    -> IdentityKey -> [StoredContact] -> Maybe ByteString -> Map.Map String ByteString
    -> [BlockedKey] -> ByteString -> [OwnCard] -> RelayState -> BootstrapState -> IO (Maybe ByteString)
encodeRelaysPayload version section identity contacts mDHT settings blocked token cards relays boot
    | not (cardsValid token cards && relayStateValid relays) = pure Nothing
    | otherwise = do
        mv8 <- encodeStorePayloadV8 identity contacts mDHT settings blocked token
        let tail11 = encodeCardsV11 cards <> section relays <> encodeBootstrap boot
        pure (mv8 >>= unpadBody >>= \body -> padBody version (body <> tail11))

-- | One contact, laid out as @layout@: before version 8 the status byte is
-- the verified flag alone and there is no card token (the relationship
-- state is lost: only tests write the old layouts).
encodeContact :: Word8 -> StoredContact -> IO (Maybe ByteString)
encodeContact layout c = do
    eeps <- traverse (pure . encodeEndpoint) (scEndpoints c)
    let relayPart = if null (scRelays c) then Just (BS.singleton 0) else encodeInvRelays (scRelays c)
    pure $ case (sequence eeps, relayPart) of
        (Nothing, _) -> Nothing
        (_, Nothing) -> Nothing
        (Just eps, Just relayBytes) -> case scName c of
            Just n | sanitizeDisplayName n /= Just n -> Nothing
            _ | not (BS.null (scCapability c)
                     || BS.length (scCapability c) == capabilityLen) -> Nothing
            _ | not (contactFlagsValid c) || not (cardTokenValid (scCardToken c)) -> Nothing
            _ -> Just $
                let Fingerprint fp = scFingerprint c
                    namePart = case scName c of
                        Nothing -> BS.singleton 0
                        Just n -> let b = C8.pack n
                                  in BS.singleton (fromIntegral (BS.length b)) <> b
                in fp
                    <> scEd25519Public c
                    <> scX25519Public c
                    <> namePart
                    <> BS.singleton (statusByte layout c)
                    <> BS.singleton (fromIntegral (length (scEndpoints c)))
                    <> BS.concat eps
                    <> BS.singleton (fromIntegral (BS.length (scCapability c)))
                    <> scCapability c
                    <> relayBytes
                    <> (if layout >= relationshipPayloadVersion
                            then BS.singleton (fromIntegral (BS.length (scCardToken c))) <> scCardToken c
                            else BS.empty)

-- | The status byte: from version 8 bit 0 verified and bit 1 accepted;
-- before it the verified flag alone.
statusByte :: Word8 -> StoredContact -> Word8
statusByte layout c
    | layout >= relationshipPayloadVersion =
        (if scVerified c then 1 else 0) + (if storedAccepted c then 2 else 0)
    | otherwise = if scVerified c then 1 else 0

-- | The status byte read as (state, verified), with the migration of the
-- layouts before version 8 (module header); 'Nothing' when malformed.
decodeStatus :: Word8 -> Word8 -> Maybe (ContactState, Bool)
decodeStatus layout b
    | layout >= relationshipPayloadVersion = case b of
        0 -> Just (ContactPending, False)
        2 -> Just (ContactAccepted, False)
        3 -> Just (ContactAccepted, True)
        _ -> Nothing
    | b == 1 = Just (ContactAccepted, True)
    | otherwise = Just (ContactPending, False)

-- | Only an accepted contact can be verified.
contactFlagsValid :: StoredContact -> Bool
contactFlagsValid c = storedAccepted c || not (scVerified c)

cardTokenValid :: ByteString -> Bool
cardTokenValid t = BS.null t || BS.length t == cardTokenLen

encodeEndpoint :: InvEndpoint -> Maybe ByteString
encodeEndpoint (InvEndpoint host port)
    | null host || length host > 255 = Nothing
    | port < 1 || port > 65535 = Nothing
    | otherwise =
        let b = C8.pack host
        in Just (BS.singleton (fromIntegral (BS.length b)) <> b
            <> BS.pack [fromIntegral (port `div` 256), fromIntegral (port `mod` 256)])

-- | Strictly decode a payload.  Returns 'Nothing' on any malformed input,
-- including a contact fingerprint that does not match its keys.
decodeStorePayload :: ByteString -> IO (Maybe (IdentityKey, [StoredContact]))
decodeStorePayload bs = fmap (\(i, c, _) -> (i, c)) <$> decodeStorePayloadWith bs

-- | 'decodeStorePayload' with the DHT node secret, if the payload has one.
decodeStorePayloadWith :: ByteString -> IO (Maybe (IdentityKey, [StoredContact], Maybe ByteString))
decodeStorePayloadWith bs = fmap (\(i, c, d, _) -> (i, c, d)) <$> decodeStorePayloadFull bs

-- | Decode any supported payload version, with its settings (empty before
-- version 5).
decodeStorePayloadFull
    :: ByteString
    -> IO (Maybe (IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString))
decodeStorePayloadFull bs = fmap (\(i, c, d, st, _) -> (i, c, d, st)) <$> decodeStorePayloadV7 bs

-- | Decode any supported payload version with everything it holds: the
-- blocked keys and the card token are empty before version 7.
decodeStorePayloadV7
    :: ByteString
    -> IO (Maybe (IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString, StoreExtras))
decodeStorePayloadV7 bs = fmap (\(a, b, c, d, e, _) -> (a, b, c, d, e)) <$> decodeStorePayloadV9 bs

-- | 'decodeStorePayloadV7' with the bootstrap section (empty before
-- version 9).
decodeStorePayloadV9
    :: ByteString
    -> IO (Maybe ( IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString, StoreExtras
                 , BootstrapState ))
decodeStorePayloadV9 bs = fmap fst <$> decodeStorePayloadV10 bs

-- | 'decodeStorePayloadV9' with the personal cards (none before version 10).
decodeStorePayloadV10
    :: ByteString
    -> IO (Maybe (( IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString, StoreExtras
                  , BootstrapState ), [OwnCard]))
decodeStorePayloadV10 bs = fmap (\(six, cards, _) -> (six, cards)) <$> decodeStorePayloadV11 bs

-- | Everything a payload holds: the relays are empty before version 11.
decodeStorePayloadV11
    :: ByteString
    -> IO (Maybe (( IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString, StoreExtras
                  , BootstrapState ), [OwnCard], RelayState))
decodeStorePayloadV11 bs = fmap (\(six, cards, (relays, _)) -> (six, cards, relays)) <$> decodeStorePayloadV13 bs

-- | 'decodeStorePayloadV11' with the helping state (empty before version 13).
decodeStorePayloadV13
    :: ByteString
    -> IO (Maybe (( IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString, StoreExtras
                  , BootstrapState ), [OwnCard], (RelayState, HelpState)))
decodeStorePayloadV13 bs
    | BS.null bs = pure Nothing
    | BS.head bs `elem` paddedVersions = maybe (pure Nothing) (decodeLayout (layoutOf (BS.head bs))) (unpadBody bs)
    | BS.head bs `notElem` [ payloadVersion, relayPayloadVersion, dhtPayloadVersion
                           , capabilityPayloadVersion, legacyPayloadVersion ] = pure Nothing
    | otherwise = decodeLayout (BS.head bs) (BS.drop 1 bs)
  where
    paddedVersions =
        [ helpPayloadVersion, pairPayloadVersion, relaysPayloadVersion, cardsPayloadVersion, bootstrapPayloadVersion
        , relationshipPayloadVersion, blockedPayloadVersion, paddedPayloadVersion ]
    layoutOf v = if v == paddedPayloadVersion then payloadVersion else v

-- | Decode the bytes after the version byte, laid out as @version@.
decodeLayout
    :: Word8 -> ByteString
    -> IO (Maybe (( IdentityKey, [StoredContact], Maybe ByteString, Map.Map String ByteString, StoreExtras
                  , BootstrapState ), [OwnCard], (RelayState, HelpState)))
decodeLayout version afterVersion
    | BS.length afterVersion < 128 + 2 = pure Nothing
    | otherwise = do
        let edSecret = BS.take 32 afterVersion
            edPub = BS.take 32 (BS.drop 32 afterVersion)
            xSecret = BS.take 32 (BS.drop 64 afterVersion)
            xPub = BS.take 32 (BS.drop 96 afterVersion)
            afterKeys = BS.drop 128 afterVersion
            count = fromIntegral (BS.index afterKeys 0) * 256
                  + fromIntegral (BS.index afterKeys 1) :: Int
        if count > storeMaxContacts
            then pure Nothing
            else do
                identity <- generateIdentityKey edSecret xSecret
                if edPub /= ikEd25519Public identity || xPub /= ikX25519Public identity
                    then pure Nothing
                    else case decodeContacts version count (BS.drop 2 afterKeys) of
                        Nothing -> pure Nothing
                        Just (contacts, rest) -> case decodeTail version rest of
                            Nothing -> pure Nothing
                            Just (mDHT, settings, extras, section) -> do
                                ok <- contactsConsistent contacts
                                mSections <- decodeSections version (snd extras) section
                                pure $ case mSections of
                                    Just (cards, relays, boot) | ok ->
                                        Just ((identity, contacts, mDHT, settings, extras, boot), cards, relays)
                                    _ -> Nothing

-- | What follows the card token: the personal cards from version 10, the
-- relays from version 11, the bootstrap section from version 9.
decodeSections
    :: Word8 -> ByteString -> ByteString -> IO (Maybe ([OwnCard], (RelayState, HelpState), BootstrapState))
decodeSections version token section
    | version < bootstrapPayloadVersion = pure (Just ([], (emptyRelayState, emptyHelpState), emptyBootstrap))
    | otherwise = case cardsAndRelays version token section of
        Nothing -> pure Nothing
        Just (cards, relays, rest) -> fmap ((,,) cards relays) <$> decodeBootstrap rest

cardsAndRelays
    :: Word8 -> ByteString -> ByteString -> Maybe ([OwnCard], (RelayState, HelpState), ByteString)
cardsAndRelays version token section
    | version < cardsPayloadVersion = Just ([], (emptyRelayState, emptyHelpState), section)
    | version < relaysPayloadVersion =
        (\(cards, rest) -> (cards, (emptyRelayState, emptyHelpState), rest)) <$> decodeCards token section
    | otherwise = do
        (cards, rest) <- decodeCardsV11 token section
        let readRelays
                | version < pairPayloadVersion = decodeRelayStateV11
                | version == pairPayloadVersion = decodeRelayStateV12
                | otherwise = decodeRelayState
        (relays, afterRelays) <- readRelays rest
        (help, after) <- if version < helpPayloadVersion
            then Just (emptyHelpState, afterRelays)
            else decodeHelpState afterRelays
        pure (cards, (relays, help), after)

-- | The bytes after the contacts: nothing before version 3; from version 3
-- @dhtLen(1) || dhtSecret@ with dhtLen 0 or 32; from version 5 the
-- settings block after it; from version 7 the blocked list and the card
-- token after that.  Anything else, including trailing data, is
-- malformed.
-- The last value is what follows the extras: the sections of a payload of
-- version 9 or later, empty otherwise.
decodeTail
    :: Word8 -> ByteString
    -> Maybe (Maybe ByteString, Map.Map String ByteString, StoreExtras, ByteString)
decodeTail version rest
    | version < dhtPayloadVersion =
        if BS.null rest then Just (Nothing, Map.empty, noExtras, BS.empty) else Nothing
    | BS.null rest = Nothing
    | otherwise = do
        let len = fromIntegral (BS.head rest) :: Int
            body = BS.drop 1 rest
        (mDHT, afterDHT) <-
            if len == 0 then Just (Nothing, body)
            else if len == dhtSecretLen && BS.length body >= dhtSecretLen
                then Just (Just (BS.take dhtSecretLen body), BS.drop dhtSecretLen body)
                else Nothing
        if version < payloadVersion
            then if BS.null afterDHT then Just (mDHT, Map.empty, noExtras, BS.empty) else Nothing
            else do
                (settings, afterSettings) <- decodeSettingsRest afterDHT
                (extras, section) <- decodeExtrasAt version afterSettings
                Just (mDHT, settings, extras, section)

-- | The settings block: canonical (keys strictly ascending), bounded, and
-- nothing after it.
encodeSettings :: Map.Map String ByteString -> ByteString
encodeSettings m =
    BS.singleton (fromIntegral (Map.size m))
        <> BS.concat [ BS.singleton (fromIntegral (length k)) <> C8.pack k
                       <> BS.pack [ fromIntegral (BS.length v `div` 256)
                                  , fromIntegral (BS.length v `mod` 256) ]
                       <> v
                     | (k, v) <- Map.toAscList m ]

-- | The settings block and the bytes after it.
decodeSettingsRest :: ByteString -> Maybe (Map.Map String ByteString, ByteString)
decodeSettingsRest bs
    | BS.null bs = Nothing
    | otherwise =
        let count = fromIntegral (BS.head bs) :: Int
        in if count > storeMaxSettings then Nothing else go count [] (BS.drop 1 bs)
  where
    go 0 acc rest =
        let kvs = reverse acc
            keys = map fst kvs
        in if and (zipWith (<) keys (drop 1 keys)) then Just (Map.fromList kvs, rest) else Nothing
    go n acc rest = do
        (kl, r1) <- BS.uncons rest
        let klen = fromIntegral kl :: Int
        if BS.length r1 < klen + 2 then Nothing else do
            let key = C8.unpack (BS.take klen r1)
                r2 = BS.drop klen r1
                vlen = fromIntegral (BS.index r2 0) * 256 + fromIntegral (BS.index r2 1) :: Int
                r3 = BS.drop 2 r2
            if not (validSettingKey key) || vlen > storeMaxSettingLen || BS.length r3 < vlen
                then Nothing
                else go (n - 1 :: Int) ((key, BS.take vlen r3) : acc) (BS.drop vlen r3)

-- | Every stored contact fingerprint must match its own public keys.
contactsConsistent :: [StoredContact] -> IO Bool
contactsConsistent = go
  where
    go [] = pure True
    go (c:rest) = do
        mfp <- identityFingerprint (scEd25519Public c) (scX25519Public c)
        case mfp of
            Nothing -> pure False
            Just fp
                | fingerprintsEqual fp (scFingerprint c) -> go rest
                | otherwise -> pure False

decodeContacts :: Word8 -> Int -> ByteString -> Maybe ([StoredContact], ByteString)
decodeContacts _ 0 bs = Just ([], bs)
decodeContacts version n bs
    | n < 0 = Nothing
    | BS.length bs < 32 + 32 + 32 + 1 + 1 + 1 = Nothing
    | otherwise = do
        fp <- fingerprintFromBytes (BS.take 32 bs)
        let edPub = BS.take 32 (BS.drop 32 bs)
            xPub = BS.take 32 (BS.drop 64 bs)
            afterKeys = BS.drop 96 bs
            nameLen = fromIntegral (BS.index afterKeys 0) :: Int
        if nameLen > nameMaxLen
            then Nothing
            else do
                let rawName = C8.unpack (BS.take nameLen (BS.drop 1 afterKeys))
                name <- if nameLen == 0
                    then Just Nothing
                    else Just (sanitizeDisplayName rawName)
                let afterName = BS.drop (1 + nameLen) afterKeys
                if BS.length afterName < 2
                    then Nothing
                    else do
                        (state, verified) <- decodeStatus version (BS.index afterName 0)
                        let epCount = fromIntegral (BS.index afterName 1) :: Int
                        if epCount > endpointMaxCount
                            then Nothing
                            else do
                                (eps, rest) <- decodeEndpoints epCount (BS.drop 2 afterName)
                                (capability, afterCap) <- decodeCapability version rest
                                (relays, afterRelays) <- if version >= relayPayloadVersion
                                    then parseInvRelays afterCap
                                    else Just ([], afterCap)
                                (token, afterToken) <- decodeCardToken version afterRelays
                                (more, remaining) <- decodeContacts version (n - 1) afterToken
                                Just (StoredContact
                                    { scFingerprint = fp
                                    , scEd25519Public = edPub
                                    , scX25519Public = xPub
                                    , scName = name
                                    , scVerified = verified
                                    , scEndpoints = eps
                                    , scCapability = migratedCapability version capability
                                    , scRelays = relays
                                    , scState = state
                                    , scCardToken = token
                                    } : more, remaining)

-- | A capability read from a store older than version 8 is dropped
-- (FINISH-PRODUCTION-MVP.md section 8: "do not publish or park based
-- solely on old cap"): it was set one-sidedly by an invitation import,
-- before any mutual acceptance.  The capability of an accepted contact is
-- exchanged again by the acceptance notice at the next session with it;
-- until then it is reached by its addresses (the knock with the empty salt
-- still names it).
migratedCapability :: Word8 -> ByteString -> ByteString
migratedCapability version cap
    | version < relationshipPayloadVersion = BS.empty
    | otherwise = cap

-- | A contact's card token: from version 8 @len(1) || token@ (len 0 or
-- 'cardTokenLen'); none before.
decodeCardToken :: Word8 -> ByteString -> Maybe (ByteString, ByteString)
decodeCardToken version bs
    | version < relationshipPayloadVersion = Just (BS.empty, bs)
    | otherwise = do
        (l, rest) <- BS.uncons bs
        let len = fromIntegral l :: Int
        if (len /= 0 && len /= cardTokenLen) || BS.length rest < len
            then Nothing
            else Just (BS.take len rest, BS.drop len rest)

-- | Decode the per-contact capability.  Version 1 payloads carry none;
-- | version 2 carries @capLen(1) || capability@ with capLen 0 or 32.
decodeCapability :: Word8 -> ByteString -> Maybe (ByteString, ByteString)
decodeCapability version bs
    | version == legacyPayloadVersion = Just (BS.empty, bs)
    | BS.null bs = Nothing
    | otherwise =
        let len = fromIntegral (BS.head bs) :: Int
        in if len /= 0 && len /= capabilityLen
            then Nothing
            else if BS.length bs < 1 + len
                then Nothing
                else Just (BS.take len (BS.drop 1 bs), BS.drop (1 + len) bs)

decodeEndpoints :: Int -> ByteString -> Maybe ([InvEndpoint], ByteString)
decodeEndpoints 0 bs = Just ([], bs)
decodeEndpoints n bs
    | n < 0 = Nothing
    | BS.null bs = Nothing
    | otherwise =
        let hl = fromIntegral (BS.head bs) :: Int
        in if hl == 0 || hl > 255 || BS.length bs < 1 + hl + 2
            then Nothing
            else
                let host = C8.unpack (BS.take hl (BS.drop 1 bs))
                    port = fromIntegral (BS.index bs (1 + hl)) * 256
                         + fromIntegral (BS.index bs (2 + hl)) :: Int
                in if port < 1 || port > 65535
                    then Nothing
                    else case decodeEndpoints (n - 1) (BS.drop (3 + hl) bs) of
                        Nothing -> Nothing
                        Just (rest, remaining) ->
                            Just (InvEndpoint host (fromIntegral port) : rest, remaining)

------------------------------------------------------------------------
-- Lifecycle
------------------------------------------------------------------------

-- | Create a new encrypted store for @identity@.
--
-- Fails closed if the file already exists (no silent overwrite).
createIdentityStore
    :: FilePath
    -> SecureBytes       -- ^ passphrase
    -> IdentityKey
    -> IO (Either StoreError IdentityStore)
createIdentityStore path passphrase identity = do
    exists <- doesFileExist path
    if exists
        then pure (Left (StoreWriteFailed "store already exists"))
        else do
            salt <- randomBytes saltLen
            contactsRef <- newIORef []
            dhtRef <- newIORef Nothing
            settingsRef <- newIORef Map.empty
            extrasRef <- newIORef noExtras
            cardsRef <- newIORef []
            bootRef <- newIORef emptyBootstrap
            relaysRef <- newIORef emptyRelayState
            helpRef <- newIORef emptyHelpState
            lock <- newMVar ()
            current <- newIORef 0
            own <- copySecureBytes passphrase
            secretRef <- newIORef (salt, own)
            let store = IdentityStore
                    { isPath = path
                    , isSecret = secretRef
                    , isIdentity = identity
                    , isContacts = contactsRef
                    , isDHTSecret = dhtRef
                    , isSettings = settingsRef
                    , isExtras = extrasRef
                    , isCards = cardsRef
                    , isBootstrap = bootRef
                    , isRelays = relaysRef
                    , isHelp = helpRef
                    , isLock = lock
                    , isCurrent = current
                    , isEpoch = 0
                    , isSteps = realSteps
                    }
            res <- writeStore store
            case res of
                Left e -> zeroAndFree own >> pure (Left e)
                Right () -> pure (Right store)

-- | Open an existing store to use it: as 'unlockIdentityStore', and a store
-- that opened only with the old one-byte form is written again with the
-- passphrase as it is now.  When that write fails the store stays as it was,
-- opens all the same, and the next opening tries again.
openIdentityStore :: FilePath -> SecureBytes -> IO (Either StoreError IdentityStore)
openIdentityStore = openIdentityStoreWith realSteps

-- | 'openIdentityStore' saving through @steps@.
openIdentityStoreWith :: Steps -> FilePath -> SecureBytes -> IO (Either StoreError IdentityStore)
openIdentityStoreWith steps path passphrase =
    unlockIdentityStore path passphrase >>= traverse (upgrade . identityStoreWithSteps steps)
  where
    upgrade store = do
        (_, own) <- readIORef (isSecret store)
        now <- constantEq <$> toByteString own <*> toByteString passphrase
        unless now (() <$ identityStoreChangePassphrase store passphrase)
        pure store

-- | Unlock an existing store with a passphrase: its UTF-8 first, then the
-- form earlier versions wrote ('oldForm').  Nothing is written.
unlockIdentityStore
    :: FilePath
    -> SecureBytes
    -> IO (Either StoreError IdentityStore)
unlockIdentityStore path passphrase = do
    first <- unlockExactly path passphrase
    case first of
        Left StoreWrongPassphrase ->
            toByteString passphrase >>= maybe (pure first) older . oldForm
        _ -> pure first
  where
    older old = bracket (fromByteString old) zeroAndFree (unlockExactly path)

unlockExactly :: FilePath -> SecureBytes -> IO (Either StoreError IdentityStore)
unlockExactly path passphrase = do
    exists <- doesFileExist path
    if not exists
        then pure (Left StoreNotFound)
        else do
            eraw <- try (BS.readFile path) :: IO (Either IOException ByteString)
            case eraw of
                Left _ -> pure (Left (StoreCorrupted "unreadable file"))
                Right raw -> do
                    eparsed <- parseEnvelope raw
                    case eparsed of
                        Left e -> pure (Left e)
                        Right (salt, nonce, ct, tag) -> do
                            pw <- toByteString passphrase
                            key <- deriveStoreKey salt pw
                            mpt <- GCMFFI.gcmDecrypt key nonce (storeMagic <> BS.singleton storeVersion) ct tag
                            case mpt of
                                Nothing -> pure (Left StoreWrongPassphrase)
                                Just plaintext -> do
                                    mdecoded <- decodeStorePayloadV13 plaintext
                                    case mdecoded of
                                        -- A newer version's payload.
                                        _ | Just (v, _) <- BS.uncons plaintext, v > helpPayloadVersion ->
                                            pure (Left (StoreUnsupportedVersion v))
                                        Nothing -> pure (Left (StoreCorrupted "malformed payload"))
                                        Just (six, cards, (relays, help)) -> do
                                            let (identity, contacts, mDHT, settings, extras, boot) = six
                                            ref <- newIORef contacts
                                            dhtRef <- newIORef mDHT
                                            settingsRef <- newIORef settings
                                            extrasRef <- newIORef extras
                                            cardsRef <- newIORef cards
                                            bootRef <- newIORef boot
                                            relaysRef <- newIORef relays
                                            helpRef <- newIORef help
                                            lock <- newMVar ()
                                            current <- newIORef 0
                                            own <- copySecureBytes passphrase
                                            secretRef <- newIORef (salt, own)
                                            pure (Right IdentityStore
                                                { isPath = path
                                                , isSecret = secretRef
                                                , isIdentity = identity
                                                , isContacts = ref
                                                , isDHTSecret = dhtRef
                                                , isSettings = settingsRef
                                                , isExtras = extrasRef
                                                , isCards = cardsRef
                                                , isBootstrap = bootRef
                                                , isRelays = relaysRef
                                                , isHelp = helpRef
                                                , isLock = lock
                                                , isCurrent = current
                                                , isEpoch = 0
                                                , isSteps = realSteps
                                                })

-- | Parse the outer envelope.  Strict on magic, version, size and lengths.
parseEnvelope :: ByteString -> IO (Either StoreError (ByteString, ByteString, ByteString, ByteString))
parseEnvelope raw
    | BS.length raw > storeMaxSize = pure (Left StoreTooLarge)
    | BS.length raw < 8 + 1 + saltLen + nonceLen + tagLen =
        pure (Left (StoreCorrupted "truncated envelope"))
    | BS.take 8 raw /= storeMagic = pure (Left (StoreCorrupted "bad magic"))
    | otherwise = do
        let version = BS.index raw 8
        if version /= storeVersion
            then pure (Left (StoreUnsupportedVersion version))
            else do
                let salt = BS.take saltLen (BS.drop 9 raw)
                    nonce = BS.take nonceLen (BS.drop (9 + saltLen) raw)
                    body = BS.drop (9 + saltLen + nonceLen) raw
                    ct = BS.take (BS.length body - tagLen) body
                    tag = BS.drop (BS.length body - tagLen) body
                if BS.length ct <= 0 || BS.length tag /= tagLen
                    then pure (Left (StoreCorrupted "invalid envelope lengths"))
                    else pure (Right (salt, nonce, ct, tag))

-- | The same handle saving through other steps (a test that fails or
-- records one).
identityStoreWithSteps :: Steps -> IdentityStore -> IdentityStore
identityStoreWithSteps steps store = store { isSteps = steps }

-- | The stored identity.
identityStoreIdentity :: IdentityStore -> IdentityKey
identityStoreIdentity = isIdentity

-- | Release the handle's secrets (WF-09, UAT-23: the lock and Quit): the
-- passphrase is zeroed and the record emptied (contacts, DHT secret,
-- settings, extras), under the store's lock; every later write through any
-- handle of this unlock is refused ('StoreReleased').  The identity it holds is the app's
-- ('cfgIdentity') and is zeroed by the caller.  The file is untouched.
identityStoreRelease :: IdentityStore -> IO ()
identityStoreRelease store = withMVar (isLock store) $ \_ -> do
    writeIORef (isCurrent store) releasedEpoch
    zeroAndFree . snd =<< readIORef (isSecret store)
    writeIORef (isContacts store) []
    writeIORef (isDHTSecret store) Nothing
    writeIORef (isSettings store) Map.empty
    writeIORef (isExtras store) ([], mempty)
    writeIORef (isCards store) []
    writeIORef (isBootstrap store) emptyBootstrap
    writeIORef (isRelays store) emptyRelayState
    writeIORef (isHelp store) emptyHelpState

-- | Replace the stored identity (Reset Identity; review of v0.7.0, R06:
-- re-authentication and an irreversible confirmation come first, in the
-- interface).  The contacts, the DHT node secret, the settings and the
-- blocked list stay.  The cards name the old keys: every personal card is
-- ended (a used one still says who used it) and the general card's token, if
-- there is one, is made new.
-- Nothing tells the contacts: the
-- old identity no longer reaches us, and they need a new card and verify
-- again.  The caller uses the returned
-- handle; the old one keeps the old identity in memory and can write no
-- more.  After a failed write the old handle stays usable and the old
-- identity is written back: the failure can be the directory sync after the
-- rename, and then the file already holds the new identity, whose secret the
-- caller drops.  If writing back fails before its rename too, the file keeps
-- the new identity until the next successful save.
identityStoreReplaceIdentity
    :: IdentityStore -> IdentityKey -> IO (Either StoreError IdentityStore)
identityStoreReplaceIdentity store ik = withMVar (isLock store) $ \() -> uninterruptibleMask_ $ do
    fresh <- resetCards store ik
    case fresh of
        Left e -> pure (Left e)
        Right store' -> do
            -- The old identity is written back whatever ends the write.
            let restore = () <$ writeStore store
                next = isEpoch store + 1
            r <- writeStore store' `onException` restore
            case r of
                Left e -> do
                    restore
                    pure (Left e)
                Right () -> do
                    writeIORef (isCurrent store) next
                    pure (Right store' { isEpoch = next })

-- | The handle of a reset, not yet written: the new identity, no bootstrap
-- lists, no relays, the cards cancelled and a new general token.  It shares nothing of
-- what it changes with the old handle.
resetCards :: IdentityStore -> IdentityKey -> IO (Either StoreError IdentityStore)
resetCards store ik = do
    (blocked, token) <- readIORef (isExtras store)
    cards <- readIORef (isCards store)
    drawn <- if BS.null token
        then pure (Right (Just BS.empty))
        else (Right <$> drawCardToken token cards) `catch` saveFailed
    case drawn of
        Left e -> pure (Left e)
        Right Nothing -> pure (Left (StoreWriteFailed "no new card token"))
        Right (Just new) -> do
            -- Reset also clears the bootstrap lists, typed entries and relays.
            bootRef <- newIORef emptyBootstrap
            relaysRef <- newIORef emptyRelayState
            helpRef <- newIORef emptyHelpState
            extrasRef <- newIORef (blocked, new)
            cardsRef <- newIORef (cancelAllCards cards)
            pure (Right store
                { isIdentity = ik, isBootstrap = bootRef, isRelays = relaysRef, isExtras = extrasRef
                , isCards = cardsRef, isHelp = helpRef })

-- | A random card token that no card has.
drawCardToken :: ByteString -> [OwnCard] -> IO (Maybe ByteString)
drawCardToken general cards = freshCardToken (randomBytes cardTokenLen) (general : map ocToken cards)

-- | Whether @given@ is the passphrase of this open store, compared in
-- constant time.
identityStoreCheckPassphrase :: IdentityStore -> SecureBytes -> IO Bool
identityStoreCheckPassphrase store given = withMVar (isLock store) $ \_ -> do
    current <- readIORef (isCurrent store)
    if current /= isEpoch store
        then pure False
        else do
            (_, own) <- readIORef (isSecret store)
            held <- toByteString own
            typed <- toByteString given
            -- The old form too: a store that could not be written again.
            pure (constantEq held typed || maybe False (constantEq held) (oldForm typed))

-- | Write the store again under @new@, with a fresh salt and nonce, in one
-- atomic replace.  On any failure the old passphrase and salt stay in
-- memory and the old state is written back (the failure can be the
-- directory sync after the rename).  When writing back fails too the answer
-- is 'StoreEitherPassphrase'.  The old buffer is freed only after the new
-- file is written.
identityStoreChangePassphrase :: IdentityStore -> SecureBytes -> IO (Either StoreError ())
identityStoreChangePassphrase store new = withMVar (isLock store) $ \_ -> uninterruptibleMask_ $ do
    old@(_, oldPw) <- readIORef (isSecret store)
    current <- readIORef (isCurrent store)
    if current /= isEpoch store
        then pure (Left StoreReleased)
        else do
            salt <- randomBytes saltLen
            own <- copySecureBytes new
            before <- readFileNow
            writeIORef (isSecret store) (salt, own)
            let restore = do
                    writeIORef (isSecret store) old
                    back <- writeStore store
                    zeroAndFree own
                    pure back
            r <- writeStore store `onException` restore
            case r of
                Right () -> zeroAndFree oldPw >> pure r
                Left e -> do
                    back <- restore
                    -- Not written back and the file is no longer the one
                    -- there was: it may hold either.
                    now <- readFileNow
                    let unchanged = before /= Nothing && now == before
                    pure $ case back of
                        Left _ | not unchanged -> Left (StoreEitherPassphrase (show e))
                        _ -> r
  where
    readFileNow = either (\(_ :: IOException) -> Nothing) Just <$> try (BS.readFile (isPath store))

-- | Full fingerprint of the stored identity.
identityStoreFingerprint :: IdentityStore -> IO (Maybe Fingerprint)
identityStoreFingerprint store =
    identityFingerprint (ikEd25519Public (isIdentity store)) (ikX25519Public (isIdentity store))

-- | Current contacts.
identityStoreContacts :: IdentityStore -> IO [StoredContact]
identityStoreContacts store = readIORef (isContacts store)

-- | The accepted contacts only: what every authorization point reads
-- (knock entries, inbound acceptance, presence, relay parking, chat).
identityStoreAcceptedContacts :: IdentityStore -> IO [StoredContact]
identityStoreAcceptedContacts store = filter storedAccepted <$> readIORef (isContacts store)

-- | Store path (public metadata only).
identityStorePath :: IdentityStore -> FilePath
identityStorePath = isPath

-- | The DHT node secret, if one has been saved.
identityStoreDHTSecret :: IdentityStore -> IO (Maybe ByteString)
identityStoreDHTSecret store = readIORef (isDHTSecret store)

-- | Save the DHT node secret (exactly 32 bytes).  The previous value is
-- kept in memory and on disk if the write fails.
identityStoreSetDHTSecret :: IdentityStore -> ByteString -> IO (Either StoreError ())
identityStoreSetDHTSecret store secret
    | BS.length secret /= dhtSecretLen =
        pure (Left (StoreCorrupted "DHT node secret must be 32 bytes"))
    | otherwise = changeAndWrite store (isDHTSecret store) (const (Right (Just secret)))

------------------------------------------------------------------------
-- Settings (payload version 5)
------------------------------------------------------------------------

-- | One setting, if set.
identityStoreSetting :: IdentityStore -> String -> IO (Maybe ByteString)
identityStoreSetting store k = Map.lookup k <$> readIORef (isSettings store)

-- | All settings.
identityStoreSettings :: IdentityStore -> IO (Map.Map String ByteString)
identityStoreSettings store = readIORef (isSettings store)

-- | Set (@Just@) or remove (@Nothing@) a setting and save.  Refused when
-- the key or value is invalid or the store would hold too many settings;
-- the previous value is kept in memory and on disk if the write fails.
identityStoreSetSetting :: IdentityStore -> String -> Maybe ByteString -> IO (Either StoreError ())
identityStoreSetSetting store k mv = identityStoreSetSettings store [(k, mv)]

-- | Several settings in one write: all are kept or none (M3: the stop and
-- the switches are saved together).
identityStoreSetSettings :: IdentityStore -> [(String, Maybe ByteString)] -> IO (Either StoreError ())
identityStoreSetSettings store changes = changeAndWrite store (isSettings store) $ \old ->
    let new = foldl (\m (k, mv) -> maybe (Map.delete k m) (\v -> Map.insert k v m) mv) old changes
    in if all (validSettingKey . fst) changes && settingsValid new
        then Right new
        else Left (StoreCorrupted "invalid setting")

-- | Change one setting from its present value, in one write.
identityStoreChangeSetting
    :: IdentityStore -> String -> (Maybe ByteString -> Maybe ByteString) -> IO (Either StoreError ())
identityStoreChangeSetting store k f = changeAndWrite store (isSettings store) $ \old ->
    let new = maybe (Map.delete k old) (\v -> Map.insert k v old) (f (Map.lookup k old))
    in if validSettingKey k && settingsValid new then Right new else Left (StoreCorrupted "invalid setting")

------------------------------------------------------------------------
-- Routes a card names
------------------------------------------------------------------------

-- | What one card says of where its owner is.
data ContactRoutes = ContactRoutes
    { rtIssued    :: !Word32          -- ^ the card's issue minute
    , rtToken     :: !ByteString      -- ^ its token, kept while pending
    , rtEndpoints :: ![InvEndpoint]   -- ^ empty: keep what is stored
    , rtRelays    :: ![InvRelay]      -- ^ likewise
    }

-- | The setting with the issue time of the card each contact's routes came
-- from: rows of eight bytes of the fingerprint and the minute.
routesKey :: String
routesKey = "card.routes"

issuedOf :: ByteString -> Maybe ByteString -> Word32
issuedOf fp v = maybe 0 number (lookupRow fp (rowsOf (rowKeyLen + 4) v))
  where
    number = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 . BS.drop rowKeyLen

stampIssued :: ByteString -> Word32 -> Maybe ByteString -> Maybe ByteString
stampIssued fp at v = rowBytes (putRow row (rowsOf (rowKeyLen + 4) v))
  where
    row = BS.take rowKeyLen fp <> BS.pack [ fromIntegral (at `div` d) | d <- [16777216, 65536, 256, 1] ]

-- | Take where to reach a stored contact from a card with its keys, unless a
-- newer card was already taken ('Right' 'False').  Name, verification and
-- state stay; a pending row also takes the newer card's token.
identityStoreUpdateRoutes :: IdentityStore -> Fingerprint -> ContactRoutes -> IO (Either StoreError Bool)
identityStoreUpdateRoutes store fp@(Fingerprint bytes) routes
    | length (rtEndpoints routes) > endpointMaxCount || length (rtRelays routes) > invitationMaxRelays =
        pure (Left (StoreInvalidContact "too many endpoints or relays"))
    | otherwise = withMVar (isLock store) $ \() -> do
        old <- readIORef (isContacts store)
        settings <- readIORef (isSettings store)
        let stamp = Map.lookup routesKey settings
            stamped = maybe (Map.delete routesKey settings) (\v -> Map.insert routesKey v settings)
                (stampIssued bytes (rtIssued routes) stamp)
            new = map (\c -> if scFingerprint c == fp then applyRoutes routes c else c) old
        case lookupContact fp old of
            Nothing -> pure (Left (StoreInvalidContact "contact not found"))
            Just _ | rtIssued routes < issuedOf bytes stamp -> pure (Right False)
                   | new == old && stamped == settings -> pure (Right False)
                   | not (settingsValid stamped) -> pure (Left (StoreCorrupted "invalid setting"))
                   | otherwise -> fmap (const (new /= old)) <$> commit store
                        (writeIORef (isContacts store) new >> writeIORef (isSettings store) stamped)
                        (writeIORef (isContacts store) old >> writeIORef (isSettings store) settings)

applyRoutes :: ContactRoutes -> StoredContact -> StoredContact
applyRoutes r c = c
    { scEndpoints = if null (rtEndpoints r) then scEndpoints c else rtEndpoints r
    , scRelays = if null (rtRelays r) then scRelays c else rtRelays r
    , scCardToken = if storedAccepted c || BS.null (rtToken r) then scCardToken c else rtToken r }

------------------------------------------------------------------------
-- Bootstrap lists (payload version 9)

identityStoreBootstrap :: IdentityStore -> IO BootstrapState
identityStoreBootstrap = readIORef . isBootstrap

-- | Change the bootstrap state and save; kept as it was if refused or if the
-- write fails.
identityStoreChangeBootstrap
    :: IdentityStore -> (BootstrapState -> Maybe BootstrapState) -> IO (Either StoreError ())
identityStoreChangeBootstrap store f = changeAndWrite store (isBootstrap store) $
    maybe (Left (StoreCorrupted "bootstrap change refused")) Right . f

------------------------------------------------------------------------
-- Relays (payload version 11)

identityStoreRelays :: IdentityStore -> IO RelayState
identityStoreRelays = readIORef . isRelays

-- | Change the relay state and save; kept as it was if the result is out of
-- bounds or the write fails.
identityStoreChangeRelays :: IdentityStore -> (RelayState -> RelayState) -> IO (Either StoreError ())
identityStoreChangeRelays store f = changeAndWrite store (isRelays store) $ \old ->
    let new = f old
    in if relayStateValid new then Right new else Left (StoreCorrupted "relay change refused")

-- | Helping others: the answer and the networks remembered.
identityStoreHelp :: IdentityStore -> IO HelpState
identityStoreHelp = readIORef . isHelp

-- | As 'identityStoreChangeRelays', for the helping state.
identityStoreChangeHelp :: IdentityStore -> (HelpState -> HelpState) -> IO (Either StoreError ())
identityStoreChangeHelp store f = changeAndWrite store (isHelp store) $ \old ->
    let new = f old
    in if helpStateValid new then Right new else Left (StoreCorrupted "help change refused")

------------------------------------------------------------------------
-- Blocked keys and the contact card (payload version 7)
------------------------------------------------------------------------

-- | The blocked identities.
identityStoreBlocked :: IdentityStore -> IO [BlockedKey]
identityStoreBlocked store = fst <$> readIORef (isExtras store)

-- | Whether an X25519 identity key is blocked.
identityStoreIsBlocked :: IdentityStore -> ByteString -> IO Bool
identityStoreIsBlocked store x = any ((== x) . bkX25519Public) <$> identityStoreBlocked store

-- | Block an identity and save; blocking a blocked key changes nothing.
-- Refused when a key is not 32 bytes or 'storeMaxBlocked' are blocked.
--
-- Blocking also removes any stored contact with that X25519 key, pending
-- or accepted, in the same write (MVP-S04: a block revokes the local
-- relationship, its capability and relays; re-adding needs an unblock and
-- a fresh request).
identityStoreBlock :: IdentityStore -> BlockedKey -> IO (Either StoreError ())
identityStoreBlock store b = withMVar (isLock store) $ \() -> do
    oldExtras@(blocked, token) <- readIORef (isExtras store)
    oldContacts <- readIORef (isContacts store)
    let new = if any ((== bkX25519Public b) . bkX25519Public) blocked then blocked else blocked ++ [b]
    if not (extrasValid (new, token))
        then pure (Left (StoreInvalidContact "cannot block this key"))
        else commit store
            (do writeIORef (isExtras store) (new, token)
                writeIORef (isContacts store) (filter ((/= bkX25519Public b) . scX25519Public) oldContacts))
            (writeIORef (isExtras store) oldExtras >> writeIORef (isContacts store) oldContacts)

-- | Remove an X25519 key from the blocked list and save.
identityStoreUnblock :: IdentityStore -> ByteString -> IO (Either StoreError ())
identityStoreUnblock store x = changeAndWrite store (isExtras store) $ \(blocked, token) ->
    Right (filter ((/= x) . bkX25519Public) blocked, token)

-- | The current contact-card token (16 bytes), or empty when no card was
-- made.
identityStoreCardToken :: IdentityStore -> IO ByteString
identityStoreCardToken store = snd <$> readIORef (isExtras store)

-- | Replace the card token (16 bytes, or empty to withdraw the card) and
-- save; the old token no longer knocks.  A personal card's token is refused.
identityStoreSetCardToken :: IdentityStore -> ByteString -> IO (Either StoreError ())
identityStoreSetCardToken store token = withMVar (isLock store) $ \() -> do
    old@(blocked, _) <- readIORef (isExtras store)
    cards <- readIORef (isCards store)
    if not (extrasValid (blocked, token))
        then pure (Left (StoreCorrupted "card token must be 16 bytes"))
        else if token `elem` map ocToken cards
            then pure (Left (StoreCardRefused CardBadToken))
            else commit store (writeIORef (isExtras store) (blocked, token)) (writeIORef (isExtras store) old)

------------------------------------------------------------------------
-- Personal cards (payload version 10)
------------------------------------------------------------------------

-- | The personal cards, oldest first.
identityStoreCards :: IdentityStore -> IO [OwnCard]
identityStoreCards = readIORef . isCards

-- | Make a card at minute @now@ with a new random token and save.
identityStoreNewCard :: IdentityStore -> Word32 -> NewCard -> IO (Either StoreError OwnCard)
identityStoreNewCard store now new = identityStoreNewCardWith store now new (defaultTerms (ncKind new))

-- | 'identityStoreNewCard' with the user's tick and the card's relays.
identityStoreNewCardWith
    :: IdentityStore -> Word32 -> NewCard -> CardTerms -> IO (Either StoreError OwnCard)
identityStoreNewCardWith store now new terms = withMVar (isLock store) $ \() -> do
    released <- (/= isEpoch store) <$> readIORef (isCurrent store)
    if released
        then pure (Left StoreReleased)
        else do
            (_, general) <- readIORef (isExtras store)
            old <- readIORef (isCards store)
            drawn <- (Right <$> drawCardToken general old) `catch` saveFailed
            case drawn of
                Left e -> pure (Left e)
                Right Nothing -> pure (Left (StoreWriteFailed "no new card token"))
                Right (Just token) -> do
                    waits <- map scFingerprint . filter unconfirmedContact <$> readIORef (isContacts store)
                    let keep = maybe False (`elem` waits) . cardAwaits now
                    saveNewCard store old (addCardWith terms keep now general token new old)

-- | Under 'isLock': save the list that ends in the new card.
saveNewCard
    :: IdentityStore -> [OwnCard] -> Either CardRefusal [OwnCard] -> IO (Either StoreError OwnCard)
saveNewCard _ _ (Left why) = pure (Left (StoreCardRefused why))
saveNewCard store old (Right cards) = do
    saved <- commit store (writeIORef (isCards store) cards) (writeIORef (isCards store) old)
    pure (saved >> Right (last cards))

-- | End a live card and save.
identityStoreCancelCard :: IdentityStore -> ByteString -> IO (Either StoreError ())
identityStoreCancelCard store = changeCards store . cancelCard

-- | Forget a card, live or ended, and save.
identityStoreDeleteCard :: IdentityStore -> ByteString -> IO (Either StoreError ())
identityStoreDeleteCard store = changeCards store . deleteCard

-- | Somebody else tried a used card; saved.
identityStoreNoteCardTried :: IdentityStore -> ByteString -> IO (Either StoreError ())
identityStoreNoteCardTried store = changeCards store . (\token -> Right . noteCardTried token)

-- | 'identityStoreNoteCardTried', saying whether this was the first time.
identityStoreNoteCardTriedOnce :: IdentityStore -> ByteString -> IO (Either StoreError Bool)
identityStoreNoteCardTriedOnce store token = withMVar (isLock store) $ \() -> do
    old <- readIORef (isCards store)
    let new = noteCardTried token old
    if new == old
        then pure (Right False)
        else fmap (const True)
            <$> commit store (writeIORef (isCards store) new) (writeIORef (isCards store) old)

changeCards
    :: IdentityStore -> ([OwnCard] -> Either CardRefusal [OwnCard]) -> IO (Either StoreError ())
changeCards store f = changeAndWrite store (isCards store) (either (Left . StoreCardRefused) Right . f)

-- | Under the store lock: change one part of the store, write it, and put
-- the old value back if the write fails, so memory never differs from the
-- disk and no other writer's change is lost (security review 2026-12-17,
-- M3).
changeAndWrite :: IdentityStore -> IORef a -> (a -> Either StoreError a) -> IO (Either StoreError ())
changeAndWrite store ref f = withMVar (isLock store) $ \() -> do
    old <- readIORef ref
    case f old of
        Left e -> pure (Left e)
        Right new -> commit store (writeIORef ref new) (writeIORef ref old)

------------------------------------------------------------------------
-- Contact management
------------------------------------------------------------------------

-- | Run @act@ on the stored contacts while no writer can change them, so a
-- copy made of them is never older than a later change.  Nothing runs after a
-- release: the emptied list is not the contacts.
identityStoreWithContacts :: IdentityStore -> ([StoredContact] -> IO ()) -> IO ()
identityStoreWithContacts store act = withMVar (isLock store) $ \() -> do
    released <- (== releasedEpoch) <$> readIORef (isCurrent store)
    unless released $ readIORef (isContacts store) >>= act

-- | Validate and add a contact.  Duplicate fingerprints are rejected, and
-- so is a blocked identity (unblock first).
identityStoreAddContact :: IdentityStore -> StoredContact -> IO (Either StoreError ())
identityStoreAddContact store contact = do
    v <- validateContact contact
    case v of
        Left e -> pure (Left e)
        -- The blocked list is read under the same lock as the write: a
        -- block made meanwhile wins.
        Right () -> withMVar (isLock store) $ \() -> do
            (blocked, _) <- readIORef (isExtras store)
            old <- readIORef (isContacts store)
            either (pure . Left) (replaceContacts store old) (addInto blocked contact old)

addInto :: [BlockedKey] -> StoredContact -> [StoredContact] -> Either StoreError [StoredContact]
addInto blocked c contacts
    | any ((== scX25519Public c) . bkX25519Public) blocked = Left StoreBlockedContact
    | any ((== scFingerprint c) . scFingerprint) contacts = Left StoreDuplicateContact
    | length contacts >= storeMaxContacts = Left StoreTooLarge
    | otherwise = Right (c : contacts)

-- | Add a pending contact (a card, the first use of a typed
-- address).  An identity already stored is left exactly as it is (never
-- demoted, renamed or un-verified): 'StoreDuplicateContact'.
identityStoreAddPending :: IdentityStore -> StoredContact -> IO (Either StoreError ())
identityStoreAddPending store c =
    identityStoreAddContact store c { scState = ContactPending, scVerified = False }

-- | Accept a relationship (MVP-S04): both sides consented.  A pending row
-- of the same identity becomes accepted, keeping its local name, endpoints
-- and relays and dropping its card token; a new identity is added
-- accepted and unverified.  The fingerprint is a hash of both keys, so the
-- same fingerprint is the same key pair: a different key at the same name
-- or address is another identity and never replaces this one.  A blocked
-- identity is refused, checked under the store lock.
identityStoreAcceptContact :: IdentityStore -> StoredContact -> IO (Either StoreError ())
identityStoreAcceptContact store = identityStoreAcceptRequest store Nothing

-- | The one-use card an accepted request came with.
data CardUse = CardUse
    { cuToken :: !ByteString
    , cuNow   :: !Word32  -- ^ Unix minutes
    , cuAgain :: !Bool    -- ^ somebody else was waiting on it
    }

-- | An accepted contact whose own acceptance has not reached us: they have
-- not issued us a capability yet.
unconfirmedContact :: StoredContact -> Bool
unconfirmedContact c = storedAccepted c && BS.null (scCapability c)

-- | 'identityStoreAcceptContact' that uses up the request's one-use card in
-- the same write: both are saved or neither.  Refused, contact and all,
-- when the card is no longer live.
identityStoreAcceptRequest
    :: IdentityStore -> Maybe CardUse -> StoredContact -> IO (Either StoreError ())
identityStoreAcceptRequest store use c0 = do
    let c = c0 { scState = ContactAccepted, scVerified = False, scCardToken = BS.empty }
    v <- validateContact c
    case v of
        Left e -> pure (Left e)
        Right () -> withMVar (isLock store) $ \() -> do
            (blocked, _) <- readIORef (isExtras store)
            old <- readIORef (isContacts store)
            cards <- readIORef (isCards store)
            case (,) <$> acceptInto blocked c old <*> spendCard use (scFingerprint c) cards of
                Left e -> pure (Left e)
                Right (new, spent) -> commit store
                    (writeIORef (isContacts store) new >> writeIORef (isCards store) spent)
                    (writeIORef (isContacts store) old >> writeIORef (isCards store) cards)

spendCard :: Maybe CardUse -> Fingerprint -> [OwnCard] -> Either StoreError [OwnCard]
spendCard Nothing _ cards = Right cards
spendCard (Just u) by cards =
    either (Left . StoreCardRefused) Right (useCard (cuNow u) (cuToken u) by (cuAgain u) cards)

acceptInto :: [BlockedKey] -> StoredContact -> [StoredContact] -> Either StoreError [StoredContact]
acceptInto blocked c contacts
    | any ((== scX25519Public c) . bkX25519Public) blocked = Left StoreBlockedContact
    | otherwise = case lookupContact (scFingerprint c) contacts of
        Just old -> Right (map (\x -> if scFingerprint x == scFingerprint c then promote old else x) contacts)
        Nothing
            | length contacts >= storeMaxContacts -> Left StoreTooLarge
            | otherwise -> Right (c : contacts)
  where
    promote old = old { scState = ContactAccepted, scCardToken = BS.empty
                      , scName = maybe (scName c) Just (scName old)
                      , scEndpoints = if null (scEndpoints old) then scEndpoints c else scEndpoints old }

-- | Under the store lock: write a new contact list, putting the old one
-- back if the write fails.
replaceContacts :: IdentityStore -> [StoredContact] -> [StoredContact] -> IO (Either StoreError ())
replaceContacts store old new =
    commit store (writeIORef (isContacts store) new) (writeIORef (isContacts store) old)

-- | Remove a contact by fingerprint.
identityStoreRemoveContact :: IdentityStore -> Fingerprint -> IO (Either StoreError ())
identityStoreRemoveContact store fp = changeAndWrite store (isContacts store) $ \contacts ->
    let remaining = filter ((/= fp) . scFingerprint) contacts
    in if length remaining == length contacts
        then Left (StoreInvalidContact "contact not found")
        else Right remaining

-- | Replace the relays a contact waits at (T04 item 5B).  The caller has
-- authenticated the source: a message in a
-- session pinned to it.
identityStoreSetContactRelays :: IdentityStore -> Fingerprint -> [InvRelay] -> IO (Either StoreError ())
identityStoreSetContactRelays store fp relays = do
    contacts0 <- readIORef (isContacts store)
    case lookupContact fp contacts0 of
        Nothing -> pure (Left (StoreInvalidContact "contact not found"))
        Just c -> do
            v <- validateContact c { scRelays = relays }
            case v of
                Left e -> pure (Left e)
                Right () -> changeAndWrite store (isContacts store) $ \contacts ->
                    case lookupContact fp contacts of
                        Nothing -> Left (StoreInvalidContact "contact not found")
                        Just _ -> Right (map (\x -> if scFingerprint x == fp then x { scRelays = relays } else x)
                                             contacts)

-- | Replace the addresses of a stored contact, pending or accepted, and
-- nothing else (from a card with the same keys that the user chose to take
-- the addresses of).  Refused for an unknown or blocked identity.
identityStoreSetContactEndpoints :: IdentityStore -> Fingerprint -> [InvEndpoint] -> IO (Either StoreError ())
identityStoreSetContactEndpoints store fp endpoints
    | length endpoints > endpointMaxCount = pure (Left (StoreInvalidContact "too many endpoints"))
    | otherwise = changeAndWrite store (isContacts store) $ \contacts ->
        case lookupContact fp contacts of
            Nothing -> Left (StoreInvalidContact "contact not found")
            Just _ -> Right (map (\x -> if scFingerprint x == fp then x { scEndpoints = endpoints } else x) contacts)

-- | Keep the presence capability an accepted contact issued us (MVP-S05;
-- the acceptance notice of a session pinned to it).  Refused for a pending
-- or unknown contact and for a capability that is not 32 bytes.
identityStoreSetContactCapability :: IdentityStore -> Fingerprint -> ByteString -> IO (Either StoreError ())
identityStoreSetContactCapability store fp cap
    | BS.length cap /= capabilityLen = pure (Left (StoreInvalidContact "capability must be 32 bytes"))
    | otherwise = changeAndWrite store (isContacts store) $ \contacts ->
        case lookupContact fp contacts of
            Nothing -> Left (StoreInvalidContact "contact not found")
            Just c | not (storedAccepted c) -> Left StoreNotAccepted
            Just _ -> Right (map (\x -> if scFingerprint x == fp then x { scCapability = cap } else x) contacts)

-- | Set the local name of a contact (the alias of Manage Contacts).  It is
-- kept in the field of the name the contact's card claimed, never sent to
-- anyone and never put in our card.  The name must already be sanitized.
identityStoreSetContactName :: IdentityStore -> Fingerprint -> String -> IO (Either StoreError ())
identityStoreSetContactName store fp name
    | sanitizeDisplayName name /= Just name = pure (Left (StoreInvalidContact "invalid display name"))
    | otherwise = changeAndWrite store (isContacts store) $ \contacts ->
        case lookupContact fp contacts of
            Nothing -> Left (StoreInvalidContact "contact not found")
            Just _ -> Right (map (\x -> if scFingerprint x == fp then x { scName = Just name } else x) contacts)

-- | Why a claimed name was not taken.
data NameRefusal = NameNotAccepted | NameHeld | NameTaken NameClash
    deriving stock (Eq, Show)

-- | Take the name an accepted contact gave (L22-22), only where it has none
-- and the name is nobody else's and not ours (@own@).  Decided and written
-- under the store lock.  'Right Nothing' when stored.
identityStoreAdoptContactName
    :: IdentityStore -> String -> Fingerprint -> String -> IO (Either StoreError (Maybe NameRefusal))
identityStoreAdoptContactName store own fp name
    | sanitizeDisplayName name /= Just name = pure (Left (StoreInvalidContact "invalid display name"))
    | otherwise = withMVar (isLock store) $ \() -> do
        old <- readIORef (isContacts store)
        let new = map (\x -> if scFingerprint x == fp then x { scName = Just name } else x) old
        case refusal old of
            Just why -> pure (Right (Just why))
            Nothing -> fmap (const Nothing)
                <$> commit store (writeIORef (isContacts store) new) (writeIORef (isContacts store) old)
  where
    refusal contacts = case lookupContact fp contacts of
        Just c | not (storedAccepted c) -> Just NameNotAccepted
               | isJust (scName c) -> Just NameHeld
               | otherwise -> NameTaken
                    <$> nameClash own [ (scFingerprint x, scName x) | x <- contacts ] fp name
        Nothing -> Just NameNotAccepted

-- | Mark a contact verified or unverified.  Only an accepted contact can
-- be verified (MVP-S06: verification is independent of, and never implies,
-- acceptance); removing the mark is always allowed.
identityStoreMarkVerified :: IdentityStore -> Fingerprint -> Bool -> IO (Either StoreError ())
identityStoreMarkVerified store fp verified = changeAndWrite store (isContacts store) $ \contacts ->
    case lookupContact fp contacts of
        Nothing -> Left (StoreInvalidContact "contact not found")
        Just c
            | verified && not (storedAccepted c) -> Left StoreNotAccepted
            | otherwise -> Right (c { scVerified = verified } : filter ((/= fp) . scFingerprint) contacts)

lookupContact :: Fingerprint -> [StoredContact] -> Maybe StoredContact
lookupContact fp = foldr (\c acc -> if scFingerprint c == fp then Just c else acc) Nothing

-- | Verify that the stored identity matches the pinned public keys.
--
-- This is the hard-fail check used at startup and before every session:
-- an identity change is never silently accepted.  Comparison is
-- constant time.
identityStoreVerifyIdentity
    :: IdentityStore
    -> ByteString      -- ^ expected Ed25519 public key (32 bytes)
    -> ByteString      -- ^ expected X25519 public key (32 bytes)
    -> IO (Either StoreError Fingerprint)
identityStoreVerifyIdentity store expectedEd expectedX = do
    mfp <- identityFingerprint expectedEd expectedX
    case mfp of
        Nothing -> pure (Left (StoreInvalidContact "malformed pinned identity"))
        Just fp -> do
            mStored <- identityStoreFingerprint store
            pure $ case mStored of
                Nothing -> Left StoreIdentityMismatch
                Just stored
                    | fingerprintsEqual stored fp -> Right fp
                    | otherwise -> Left StoreIdentityMismatch

------------------------------------------------------------------------
-- Validation
------------------------------------------------------------------------

validateContact :: StoredContact -> IO (Either StoreError ())
validateContact c
    | BS.length (scEd25519Public c) /= 32 =
        pure (Left (StoreInvalidContact "Ed25519 public key must be 32 bytes"))
    | BS.length (scX25519Public c) /= 32 =
        pure (Left (StoreInvalidContact "X25519 public key must be 32 bytes"))
    | length (scEndpoints c) > endpointMaxCount =
        pure (Left (StoreInvalidContact "too many endpoints"))
    | not (BS.null (scCapability c)) && BS.length (scCapability c) /= capabilityLen =
        pure (Left (StoreInvalidContact "capability must be 32 bytes"))
    | length (scRelays c) > invitationMaxRelays =
        pure (Left (StoreInvalidContact "too many relays"))
    | not (contactFlagsValid c) =
        pure (Left (StoreInvalidContact "only an accepted contact can be verified"))
    | not (cardTokenValid (scCardToken c)) =
        pure (Left (StoreInvalidContact "card token must be 16 bytes"))
    | not (null (scRelays c)) && encodeInvRelays (scRelays c) == Nothing =
        pure (Left (StoreInvalidContact "invalid relay"))
    | otherwise = do
        mfp <- identityFingerprint (scEd25519Public c) (scX25519Public c)
        case mfp of
            Nothing -> pure (Left (StoreInvalidContact "malformed contact keys"))
            Just fp
                | not (fingerprintsEqual fp (scFingerprint c)) ->
                    pure (Left (StoreInvalidContact "fingerprint does not match keys"))
                | otherwise -> case scName c of
                    Just n | sanitizeDisplayName n /= Just n ->
                        pure (Left (StoreInvalidContact "invalid display name"))
                    _ -> case traverse validateEndpoint (scEndpoints c) of
                        Left e -> pure (Left e)
                        Right _ -> pure (Right ())
  where
    validateEndpoint (InvEndpoint host port)
        | null host || length host > 255 =
            Left (StoreInvalidContact "invalid endpoint host")
        | port < 1 || port > 65535 =
            Left (StoreInvalidContact "invalid endpoint port")
        | otherwise = Right ()

------------------------------------------------------------------------
-- Atomic write
------------------------------------------------------------------------

-- | Encrypt and atomically write the store.
--
-- The previous file is preserved on any failure before the rename.  A
-- failure of the directory sync after it is a failed write although the new
-- file may be in place ('UmbraVox.App.DurableFile').  A fresh random nonce is
-- used for every save, so a nonce is never reused with the same key.  Every
-- write goes through here, under 'isLock' (a new store is not shared yet): a
-- released or replaced handle writes nothing.
--
-- Every synchronous failure, from the random source to the file, is
-- 'StoreWriteFailed', so that a mutator rolls memory back.  An asynchronous
-- exception passes; the mutators hold it off until memory and file agree.
writeStore :: IdentityStore -> IO (Either StoreError ())
writeStore store = do
    current <- readIORef (isCurrent store)
    if current /= isEpoch store
        then pure (Left StoreReleased)
        else writeStoreFile store `catch` saveFailed

saveFailed :: SomeException -> IO (Either StoreError a)
saveFailed e = case fromException e :: Maybe SomeAsyncException of
    Just _ -> throwIO e
    Nothing -> pure (Left (StoreWriteFailed (show e)))

-- | Under 'isLock': change memory with @apply@, write, and take the change
-- back with @undo@ if nothing was saved.  No other thread can interrupt
-- between the change and the outcome of the write.
commit :: IdentityStore -> IO () -> IO () -> IO (Either StoreError ())
commit store apply undo = uninterruptibleMask_ $ do
    apply
    r <- writeStore store `onException` undo
    either (const undo) pure r
    pure r

writeStoreFile :: IdentityStore -> IO (Either StoreError ())
writeStoreFile store = do
    contacts <- readIORef (isContacts store)
    mDHT <- readIORef (isDHTSecret store)
    settings <- readIORef (isSettings store)
    (blocked, token) <- readIORef (isExtras store)
    cards <- readIORef (isCards store)
    boot <- readIORef (isBootstrap store)
    relays <- readIORef (isRelays store)
    help <- readIORef (isHelp store)
    mpayload <- encodeStorePayloadV13 (isIdentity store) contacts mDHT settings blocked token cards relays help boot
    case mpayload of
        Nothing -> pure (Left StoreTooLarge)
        Just payload
            | BS.length payload > storeMaxSize -> pure (Left StoreTooLarge)
            | otherwise -> do
                (salt, own) <- readIORef (isSecret store)
                pw <- toByteString own
                key <- deriveStoreKey salt pw
                nonce <- randomBytes nonceLen
                (ct, tag) <- GCMFFI.gcmEncrypt key nonce (storeMagic <> BS.singleton storeVersion) payload
                let blob = storeMagic
                        <> BS.singleton storeVersion
                        <> salt
                        <> nonce
                        <> ct
                        <> tag
                replaceFile (isSteps store) "identity-store.tmp" (isPath store) blob
                pure (Right ())
