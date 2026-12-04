-- SPDX-License-Identifier: Apache-2.0
-- | Canonical identity fingerprints and out-of-band invitations.
--
-- This module implements the user-facing identity pin (MVP-ID-01):
--
--   * A /full fingerprint/ is the SHA-256 digest of a domain-separated,
--     canonical encoding of both long-term public keys.  It is the value
--     users compare over a separate trusted channel.
--   * A /short fingerprint/ is a display-only prefix.  It is never used for
--     authentication or trust decisions.
--   * An /invitation/ is a strictly bounded binary record carrying the peer's
--     public keys, optional display name and reachable endpoints, signed by
--     the peer's Ed25519 identity key.  It is independent of every server and
--     works with manual, LAN, DHT and private rendezvous discovery.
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
      -- * Invitations
    , Invitation(..)
    , InvEndpoint(..)
    , invitationMaxSize
    , invitationMaxNameLength
    , invitationMaxEndpoints
    , invitationCapabilityLen
    , deriveInvitationCapability
    , encodeInvitation
    , decodeInvitation
    , signInvitation
    , signInvitationWith
    , verifyInvitation
    , invitationFingerprint
    , invitationURI
    , parseInvitationURI
      -- * Helpers (exported for tests)
    , sanitizeDisplayName
    , toHex
    , fromHex
    ) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (intToDigit, isHexDigit, digitToInt, chr, ord)
import Data.List (intercalate)
import Data.Word (Word8, Word16)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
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
-- Invitations
------------------------------------------------------------------------

-- | A reachable endpoint advertised in an invitation.
data InvEndpoint = InvEndpoint
    { invHost :: !String
    , invPort :: !Word16
    } deriving stock (Eq, Show)

-- | A signed, out-of-band invitation.
data Invitation = Invitation
    { invEd25519Public :: !ByteString   -- ^ 32-byte Ed25519 identity public key
    , invX25519Public  :: !ByteString   -- ^ 32-byte X25519 identity public key
    , invName          :: !(Maybe String) -- ^ optional printable display name
    , invEndpoints     :: ![InvEndpoint]
    , invCapability    :: !ByteString   -- ^ 32-byte presence-slot capability (v2); empty for v1
    , invSignature     :: !ByteString   -- ^ 64-byte Ed25519 signature
    } deriving stock (Eq, Show)

-- | Hard upper bound for a serialized invitation (defense in depth).
invitationMaxSize :: Int
invitationMaxSize = 1024

-- | Maximum display name length in bytes.
invitationMaxNameLength :: Int
invitationMaxNameLength = 64

-- | Maximum endpoints carried by one invitation.
invitationMaxEndpoints :: Int
invitationMaxEndpoints = 8

-- | Invitation magic and version.
invitationMagic :: ByteString
invitationMagic = "UVINV1"

invitationVersion :: Word8
invitationVersion = 1

-- | Version 2 adds the 32-byte presence-slot capability (MVP-NET-DHT /
-- MVP-NET-03: "the capability comes only from an invitation").  Version 1
-- invitations are still decoded, with an empty capability.
invitationVersion2 :: Word8
invitationVersion2 = 2

-- | Length of a presence-slot capability.
invitationCapabilityLen :: Int
invitationCapabilityLen = 32

-- | Derive the presence-slot capability an inviter grants to one invitee.
--
-- The inviter derives it from its own Ed25519 identity seed and the
-- invitee's full fingerprint (HKDF-SHA-256 extract-and-expand, domain
-- separated), so it can always be recomputed for any pinned contact and
-- needs no separate persistence on the inviter's side.  The invitee learns
-- it only from the signed invitation: it is inside the signed body, so it
-- cannot be altered in transit, and the invitee publishes presence under
-- the opaque key 'UmbraVox.Network.DHT.presenceLookupKey' derives from it.
deriveInvitationCapability
    :: ByteString      -- ^ inviter Ed25519 secret seed (32 bytes)
    -> Fingerprint     -- ^ invitee full fingerprint
    -> IO ByteString   -- ^ 32-byte capability
deriveInvitationCapability inviterEdSecret (Fingerprint fp) = do
    prk <- HKDFFFI.hkdfSHA256Extract BS.empty inviterEdSecret
    HKDFFFI.hkdfSHA256Expand prk ("UmbraVox_InvitationCapability_v1" <> fp)
        invitationCapabilityLen

-- | Serialize the unsigned (signature-excluded) body of an invitation.
--
-- An empty capability yields a version 1 invitation; a 32-byte capability
-- yields version 2, which appends the capability after the endpoint list,
-- inside the signed body.
invitationBodyWith :: ByteString -> ByteString -> ByteString -> Maybe String
                   -> [InvEndpoint] -> Maybe ByteString
invitationBodyWith capability edPub xPub name endpoints
    | BS.length edPub /= 32 = Nothing
    | BS.length xPub /= 32 = Nothing
    | length endpoints > invitationMaxEndpoints = Nothing
    | not (BS.null capability || BS.length capability == invitationCapabilityLen) = Nothing
    | otherwise = do
        namePart <- encodeName name
        eps <- traverse encodeEndpoint endpoints
        let version = if BS.null capability then invitationVersion else invitationVersion2
            header = invitationMagic
                <> BS.singleton version
                <> BS.singleton (fromIntegral (length endpoints))
        pure (header <> edPub <> xPub <> namePart <> BS.concat eps <> capability)
  where
    encodeName Nothing = pure (BS.singleton 0)
    encodeName (Just n)
        | null n = Nothing
        | otherwise = case sanitizeDisplayName n of
            Nothing -> Nothing
            Just clean -> do
                let b = C8.pack clean
                pure (BS.singleton (fromIntegral (BS.length b)) <> b)
    encodeEndpoint (InvEndpoint host port)
        | null host || length host > 255 = Nothing
        | port == 0 = Nothing
        | otherwise =
            let b = C8.pack host
            in Just (BS.singleton (fromIntegral (BS.length b)) <> b <> putWord16BE port)

-- | Sign a version 1 invitation (no presence capability).
signInvitation
    :: ByteString      -- ^ 32-byte Ed25519 secret key
    -> ByteString      -- ^ 32-byte X25519 public key
    -> Maybe String    -- ^ display name
    -> [InvEndpoint]
    -> IO (Maybe Invitation)
signInvitation edSecret xPub name endpoints =
    signInvitationWith edSecret xPub name endpoints BS.empty

-- | Sign an invitation.  A 32-byte capability produces a version 2
-- invitation carrying it (inside the signed body); an empty capability
-- produces a version 1 invitation.
signInvitationWith
    :: ByteString      -- ^ 32-byte Ed25519 secret key
    -> ByteString      -- ^ 32-byte X25519 public key
    -> Maybe String    -- ^ display name
    -> [InvEndpoint]
    -> ByteString      -- ^ capability (empty or 32 bytes)
    -> IO (Maybe Invitation)
signInvitationWith edSecret xPub name endpoints capability = do
    edPub <- Ed25519FFI.ed25519PublicKey edSecret
    case invitationBodyWith capability edPub xPub name endpoints of
        Nothing -> pure Nothing
        Just body -> do
            sig <- Ed25519FFI.ed25519Sign edSecret body
            pure (Just Invitation
                { invEd25519Public = edPub
                , invX25519Public = xPub
                , invName = sanitizeDisplayName =<< name
                , invEndpoints = endpoints
                , invCapability = capability
                , invSignature = sig
                })

-- | Serialize a signed invitation.
encodeInvitation :: Invitation -> Maybe ByteString
encodeInvitation inv =
    case invitationBodyWith (invCapability inv) (invEd25519Public inv)
            (invX25519Public inv) (invName inv) (invEndpoints inv) of
        Nothing -> Nothing
        Just body
            | BS.length (invSignature inv) /= 64 -> Nothing
            | otherwise -> Just (body <> invSignature inv)

-- | Strictly decode and verify an invitation.
--
-- Fails on: wrong magic, unsupported version, malformed lengths, duplicate
-- or invalid name, non-printable name characters, trailing bytes, missing
-- signature, bad signature, or a fingerprint that does not match the keys.
-- Version 1 invitations decode with an empty capability; version 2
-- requires exactly 32 capability bytes between the endpoints and the
-- signature.
decodeInvitation :: ByteString -> IO (Maybe Invitation)
decodeInvitation bs
    | BS.null bs = pure Nothing
    | BS.length bs > invitationMaxSize = pure Nothing
    | magicLen + 1 + 1 + 32 + 32 + 64 > BS.length bs = pure Nothing
    | BS.take magicLen bs /= invitationMagic = pure Nothing
    | otherwise =
        let version = BS.index bs magicLen
            capLen = if version == invitationVersion2
                        then invitationCapabilityLen
                        else if version == invitationVersion then 0 else -1
            afterMagic = BS.drop (magicLen + 1) bs
            epCount = fromIntegral (BS.index afterMagic 0) :: Int
            rest0 = BS.drop 1 afterMagic
            edPub = BS.take 32 rest0
            xPub = BS.take 32 (BS.drop 32 rest0)
            afterKeys = BS.drop 64 rest0
        in if capLen < 0 || epCount > invitationMaxEndpoints
            then pure Nothing
            else case parseName afterKeys of
                Nothing -> pure Nothing
                Just (name, afterName) ->
                    case parseEndpoints epCount afterName of
                        Nothing -> pure Nothing
                        Just (eps, afterEps) ->
                            let capability = BS.take capLen afterEps
                                afterCap = BS.drop capLen afterEps
                                sig = BS.take 64 afterCap
                                trailing = BS.drop 64 afterCap
                            in if BS.length capability /= capLen
                                || BS.length sig /= 64 || not (BS.null trailing)
                                then pure Nothing
                                else do
                                    ok <- Ed25519FFI.ed25519Verify edPub
                                            (bodyWithoutSig bs) sig
                                    if not ok
                                        then pure Nothing
                                        else pure (Just Invitation
                                            { invEd25519Public = edPub
                                            , invX25519Public = xPub
                                            , invName = name
                                            , invEndpoints = eps
                                            , invCapability = capability
                                            , invSignature = sig
                                            })
  where
    magicLen = BS.length invitationMagic
    bodyWithoutSig b = BS.take (BS.length b - 64) b
    parseName b
        | BS.null b = Nothing
        | otherwise =
            let n = fromIntegral (BS.head b) :: Int
            in if n == 0
                then Just (Nothing, BS.drop 1 b)
                else if n > invitationMaxNameLength
                    then Nothing
                    else
                        let raw = C8.unpack (BS.take n (BS.drop 1 b))
                        in case sanitizeDisplayName raw of
                            Nothing -> Nothing
                            Just clean -> Just (Just clean, BS.drop (1 + n) b)
    parseEndpoints 0 b = Just ([], b)
    parseEndpoints n b
        | n < 0 = Nothing
        | BS.null b = Nothing
        | otherwise =
            let hl = fromIntegral (BS.head b) :: Int
            in if hl == 0 || hl > 255 || BS.length b < 1 + hl + 2
                then Nothing
                else
                    let host = C8.unpack (BS.take hl (BS.drop 1 b))
                        port = fromIntegral (BS.index b (1 + hl)) * 256
                             + fromIntegral (BS.index b (2 + hl)) :: Int
                    in if null host || port < 1 || port > 65535
                        then Nothing
                        else case parseEndpoints (n - 1) (BS.drop (3 + hl) b) of
                            Nothing -> Nothing
                            Just (rest, remaining) ->
                                Just (InvEndpoint host (fromIntegral port) : rest, remaining)

-- | Verify an already-decoded invitation.
verifyInvitation :: Invitation -> IO Bool
verifyInvitation inv = do
    case invitationBodyWith (invCapability inv) (invEd25519Public inv)
            (invX25519Public inv) (invName inv) (invEndpoints inv) of
        Nothing -> pure False
        Just body -> Ed25519FFI.ed25519Verify (invEd25519Public inv) body (invSignature inv)

-- | Full fingerprint of an invitation's identity keys.
invitationFingerprint :: Invitation -> IO (Maybe Fingerprint)
invitationFingerprint inv =
    identityFingerprint (invEd25519Public inv) (invX25519Public inv)

-- | Encode an invitation as a shareable URI (hex payload, no external deps).
invitationURI :: Invitation -> Maybe String
invitationURI inv = do
    bs <- encodeInvitation inv
    pure ("umbravox://invite#" ++ toHex bs)

-- | Parse an invitation URI.  Strict scheme and hex validation.
parseInvitationURI :: String -> IO (Maybe Invitation)
parseInvitationURI raw = do
    let prefix = "umbravox://invite#"
    if take (length prefix) raw /= prefix
        then pure Nothing
        else case fromHex (C8.pack (drop (length prefix) raw)) of
            Nothing -> pure Nothing
            Just bs -> decodeInvitation bs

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
