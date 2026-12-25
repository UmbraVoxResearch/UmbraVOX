-- SPDX-License-Identifier: Apache-2.0
-- | Canonical identity fingerprints, routes and the contact capability.
--
-- This module implements the user-facing identity pin (MVP-ID-01):
--
--   * A /full fingerprint/ is the SHA-256 digest of a domain-separated,
--     canonical encoding of both long-term public keys.  It is the value
--     users compare over a separate trusted channel.
--   * A /short fingerprint/ is a display-only prefix.  It is never used for
--     authentication or trust decisions.
--   * 'InvEndpoint' and 'InvRelay' are the address and relay of contact
--     cards, presence and the identity store (the names date from the
--     invitations that cards replaced, D22-27).
--   * The /contact capability/ ('deriveInvitationCapability') is the secret
--     an accepted contact gets in the acceptance notice; its derivation and
--     label are unchanged since invitations.
--
-- Design notes:
--
--   * Fingerprint comparison is constant time ('fingerprintsEqual').
--   * Every parser is strict: exact magic, bounded lengths, no trailing
--     garbage, no duplicate fields and no silent truncation.
--   * Display names are restricted to printable ASCII so terminal control
--     characters cannot be smuggled into the TUI.
module UmbraVox.Identity.Pin
    ( -- * Fingerprints
      Fingerprint(..)
    , fingerprintSize
    , identityFingerprint
    , fingerprintFromBytes
    , formatFingerprint
    , shortFingerprint
    , parseFingerprint
    , fingerprintsEqual
      -- * Addresses and relays
    , InvEndpoint(..)
    , InvRelay(..)
    , invitationMaxRelays
    , encodeInvRelays
    , parseInvRelays
    , invitationMaxNameLength
      -- * Contact capability
    , invitationCapabilityLen
    , deriveInvitationCapability
      -- * Helpers (exported for tests)
    , sanitizeDisplayName
    , NameClash(..)
    , nameClash
    , toHex
    , fromHex
    ) where

import Control.Monad (guard)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (intToDigit, isHexDigit, digitToInt, chr, ord)
import qualified Data.Char as Char
import Data.List (intercalate)
import Data.Word (Word8, Word16)

import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Protocol.Encoding (putWord16BE)

------------------------------------------------------------------------
-- Fingerprints
------------------------------------------------------------------------

-- | A 32-byte SHA-256 identity fingerprint.
newtype Fingerprint = Fingerprint ByteString
    deriving stock (Eq, Ord)

-- | Display only; never leaks secret material (fingerprints are public).
instance Show Fingerprint where
    show = formatFingerprint

-- | Fingerprint length in bytes.
fingerprintSize :: Int
fingerprintSize = 32

-- | Domain separation for the identity fingerprint.
fingerprintDomain :: ByteString
fingerprintDomain = "UmbraVox-Identity-v1"

-- | Compute the full fingerprint for a pair of long-term public keys.
--
-- @identityFingerprint ed25519Pub x25519Pub@.  Both keys MUST be 32 bytes;
-- the function returns 'Nothing' for any other length rather than hashing
-- a malformed identity.
identityFingerprint :: ByteString -> ByteString -> IO (Maybe Fingerprint)
identityFingerprint edPub xPub
    | BS.length edPub /= 32 = pure Nothing
    | BS.length xPub /= 32  = pure Nothing
    | otherwise =
        Just . Fingerprint
            <$> SHA256FFI.sha256 (fingerprintDomain <> edPub <> xPub)

-- | Build a fingerprint from exactly 32 bytes.
fingerprintFromBytes :: ByteString -> Maybe Fingerprint
fingerprintFromBytes bs
    | BS.length bs == fingerprintSize = Just (Fingerprint bs)
    | otherwise = Nothing

-- | Render a fingerprint as sixteen groups of four lowercase hex digits.
formatFingerprint :: Fingerprint -> String
formatFingerprint (Fingerprint bs) =
    intercalate ":" (groupsOf 4 (toHex bs))
  where
    groupsOf _ [] = []
    groupsOf n xs = take n xs : groupsOf n (drop n xs)

-- | First eight hex digits, for display only.
shortFingerprint :: Fingerprint -> String
shortFingerprint (Fingerprint bs) = take 8 (toHex bs)

-- | Parse a formatted fingerprint.  Accepts upper or lower case hex and
-- either @:@ or space group separators.  Rejects wrong length, non-hex
-- characters and empty groups.
parseFingerprint :: String -> Maybe Fingerprint
parseFingerprint raw =
    fmap (Fingerprint . BS.pack) (go (filter (not . sep) (map toLower raw)) (0 :: Int) [])
  where
    sep c = c == ':' || c == ' '
    toLower c
        | c >= 'A' && c <= 'F' = chr (ord c + 32)
        | otherwise = c
    go [] _ acc
        | length acc == fingerprintSize = Just (reverse acc)
        | otherwise = Nothing
    go (c:d:rest) n acc
        | isHexDigit c && isHexDigit d =
            let v = fromIntegral (digitToInt c) * 16 + fromIntegral (digitToInt d)
            in go rest (n + 1) (v : acc)
        | otherwise = Nothing
    go _ _ _ = Nothing

-- | Constant-time fingerprint equality.  Length mismatch is still rejected
-- without early content comparison; both inputs are 32 bytes by construction.
fingerprintsEqual :: Fingerprint -> Fingerprint -> Bool
fingerprintsEqual (Fingerprint a) (Fingerprint b) = constantEq a b

------------------------------------------------------------------------
-- Addresses and relays
------------------------------------------------------------------------

-- | A reachable address.
data InvEndpoint = InvEndpoint
    { invHost :: !String
    , invPort :: !Word16
    } deriving stock (Eq, Show)

-- | A relay a contact waits at (T04 item 5B): host, port and the relay's
-- 32-byte X25519 static key, which authenticates it.
data InvRelay = InvRelay
    { irHost :: !String
    , irPort :: !Word16
    , irKey  :: !ByteString
    } deriving stock (Eq, Show)

-- | Maximum display name length in bytes.
invitationMaxNameLength :: Int
invitationMaxNameLength = 64

-- | Maximum relays in one list.
invitationMaxRelays :: Int
invitationMaxRelays = 4

-- | Length of a contact capability.
invitationCapabilityLen :: Int
invitationCapabilityLen = 32

-- | Derive the capability we grant one contact.
--
-- It comes from our own Ed25519 identity seed and the contact's full
-- fingerprint (HKDF-SHA-256 extract-and-expand, domain separated), so it can
-- always be recomputed for any pinned contact and needs no storage on our
-- side.  The contact learns it from the acceptance notice of a session
-- pinned to it, and publishes presence under per-epoch slot keys
-- 'UmbraVox.Network.DHT.Presence.deriveSlotKeys' derives from it (presence
-- v2).
deriveInvitationCapability
    :: ByteString      -- ^ our Ed25519 secret seed (32 bytes)
    -> Fingerprint     -- ^ the contact's full fingerprint
    -> IO ByteString   -- ^ 32-byte capability
deriveInvitationCapability ownSecret (Fingerprint fp) = do
    prk <- HKDFFFI.hkdfSHA256Extract BS.empty ownSecret
    HKDFFFI.hkdfSHA256Expand prk ("UmbraVox_InvitationCapability_v1" <> fp)
        invitationCapabilityLen

-- | A non-empty relay list (at most 'invitationMaxRelays'): a count byte,
-- then each relay as host length, host, big-endian port and 32-byte key.
-- Also the identity store's per-contact encoding.
encodeInvRelays :: [InvRelay] -> Maybe ByteString
encodeInvRelays relays
    | length relays > invitationMaxRelays = Nothing
    | otherwise = do
        parts <- traverse one relays
        pure (BS.singleton (fromIntegral (length relays)) <> BS.concat parts)
  where
    one (InvRelay host port key)
        | not (relayHostOk host) = Nothing
        | port == 0 = Nothing
        | BS.length key /= 32 = Nothing
        | otherwise =
            let b = C8.pack host
            in Just (BS.singleton (fromIntegral (BS.length b)) <> b <> putWord16BE port <> key)

-- | A relay host is a DNS name or an IP address literal: 1 to 255 of
-- letters, digits, @.@, @-@, @:@ (IPv6) and brackets.  Nothing else, so a
-- host shown on screen cannot carry terminal control characters.
relayHostOk :: String -> Bool
relayHostOk host = not (null host) && length host <= 255 && all ok host
  where
    ok ch = (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z')
        || (ch >= '0' && ch <= '9') || ch `elem` (".-:[]" :: String)

-- | Parse what 'encodeInvRelays' writes (the count may be 0), returning the
-- rest.
parseInvRelays :: ByteString -> Maybe ([InvRelay], ByteString)
parseInvRelays b = do
    (n, rest) <- BS.uncons b
    guard (fromIntegral n <= invitationMaxRelays)
    go (fromIntegral n :: Int) rest
  where
    go 0 r = Just ([], r)
    go k r = do
        (hl8, afterLen) <- BS.uncons r
        let hl = fromIntegral hl8 :: Int
        guard (hl > 0 && BS.length afterLen >= hl + 2 + 32)
        let host = C8.unpack (BS.take hl afterLen)
            port = fromIntegral (BS.index afterLen hl) * 256
                 + fromIntegral (BS.index afterLen (hl + 1)) :: Int
            key = BS.take 32 (BS.drop (hl + 2) afterLen)
        guard (port >= 1 && relayHostOk host)
        (more, remaining) <- go (k - 1) (BS.drop (hl + 2 + 32) afterLen)
        pure (InvRelay host (fromIntegral port) key : more, remaining)

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- | Restrict a display name to printable ASCII (0x20-0x7E), trimmed and
-- length-bounded.  Returns 'Nothing' for empty results.
sanitizeDisplayName :: String -> Maybe String
sanitizeDisplayName raw =
    let cleaned = take invitationMaxNameLength
            (filter (\c -> ord c >= 0x20 && ord c <= 0x7E) raw)
        trimmed = dropWhile (== ' ') (reverse (dropWhile (== ' ') (reverse cleaned)))
    in if null trimmed then Nothing else Just trimmed

-- | Whose name a claimed name repeats, ignoring case (L22-22): another
-- contact's, or the user's own.
data NameClash = ClashContact Fingerprint | ClashOwn
    deriving stock (Eq, Show)

-- | @nameClash own contacts peer name@: whether @name@, claimed by @peer@,
-- is already somebody else's.  A contact's clash is told before our own.
nameClash :: String -> [(Fingerprint, Maybe String)] -> Fingerprint -> String -> Maybe NameClash
nameClash own contacts peer name =
    case [ fp | (fp, Just n) <- contacts, fp /= peer, lower n == lower name ] of
        fp : _ -> Just (ClashContact fp)
        [] | lower own == lower name -> Just ClashOwn
           | otherwise -> Nothing
  where
    lower = map Char.toLower

-- | Lowercase hexadecimal encoding.
toHex :: ByteString -> String
toHex = concatMap hex2 . BS.unpack
  where
    hex2 w = [intToDigit (fromIntegral (w `shiftR` 4)), intToDigit (fromIntegral (w .&. 0x0f))]

-- | Strict hexadecimal decoding; rejects odd length and non-hex input.
fromHex :: ByteString -> Maybe ByteString
fromHex bs
    | odd (BS.length bs) = Nothing
    | otherwise = BS.pack <$> go (BS.unpack bs)
  where
    go [] = Just []
    go (hi : lo : rest)
        | isHexDigit (chr (fromIntegral hi)) && isHexDigit (chr (fromIntegral lo)) =
            let v = fromIntegral (digitToInt (chr (fromIntegral hi))) * 16
                    + fromIntegral (digitToInt (chr (fromIntegral lo))) :: Word8
            in (v :) <$> go rest
        | otherwise = Nothing
    go _ = Nothing
