-- SPDX-License-Identifier: Apache-2.0
-- | Contact cards (owner decision 2026-12-18, option B;
-- doc/recovery/CONTACT-CARD.md).
--
-- A card lets someone the user gave it to knock on the user's node and
-- send a contact request (with requests set to card).  It carries the user's
-- two public identity keys, the current card token, an optional name and
-- up to 'cardMaxEndpoints' endpoints, signed with the Ed25519 identity key
-- under the domain label 'cardSignatureLabel'.  A new card (a new token)
-- revokes the old one: its knock no longer matches.
--
-- > "UVCARD" (6) || 0x01 || Ed25519 public (32) || X25519 public (32)
-- > || token (16) || nameLen (1) || name || endpointCount (1)
-- > || per endpoint: hostLen (1) || host || port (2, big-endian)
-- > || signature (64) over cardSignatureLabel || everything before it
--
-- At most 'cardMaxSize' bytes; shared as @umbravox://card#<hex>@.
module UmbraVox.Identity.Card
    ( ContactCard(..)
    , cardMaxSize
    , cardMaxEndpoints
    , cardSignatureLabel
    , signContactCard
    , encodeContactCard
    , decodeContactCard
    , contactCardURI
    , parseContactCardURI
    , cardFingerprint
    ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Identity.Pin
    ( Fingerprint, InvEndpoint(..), fromHex, identityFingerprint
    , invitationMaxNameLength, sanitizeDisplayName, toHex )

-- | A signed contact card.
data ContactCard = ContactCard
    { ccEd25519Public :: !ByteString     -- ^ 32-byte Ed25519 identity key
    , ccX25519Public  :: !ByteString     -- ^ 32-byte X25519 identity key
    , ccToken         :: !ByteString     -- ^ 16-byte card token
    , ccName          :: !(Maybe String) -- ^ printable display name
    , ccEndpoints     :: ![InvEndpoint]
    , ccSignature     :: !ByteString     -- ^ 64-byte Ed25519 signature
    } deriving stock (Eq, Show)

-- | Upper bound of an encoded card.
cardMaxSize :: Int
cardMaxSize = 512

-- | Endpoints a card carries at most.
cardMaxEndpoints :: Int
cardMaxEndpoints = 4

-- | The domain label of the card signature, so a card signature is never
-- valid as any other signature made with the identity key.
cardSignatureLabel :: ByteString
cardSignatureLabel = C8.pack "UmbraVOX-card-v1"

cardMagic :: ByteString
cardMagic = C8.pack "UVCARD"

cardVersion :: Word
cardVersion = 1

tokenLen :: Int
tokenLen = 16

-- | The signed bytes before the signature; 'Nothing' when out of bounds.
cardBody :: ByteString -> ByteString -> ByteString -> Maybe String -> [InvEndpoint] -> Maybe ByteString
cardBody edPub xPub token name endpoints = do
    guard (BS.length edPub == 32 && BS.length xPub == 32 && BS.length token == tokenLen)
    guard (length endpoints <= cardMaxEndpoints)
    namePart <- encodeName name
    eps <- traverse encodeEndpoint endpoints
    let body = cardMagic <> BS.singleton (fromIntegral cardVersion) <> edPub <> xPub <> token
               <> namePart <> BS.singleton (fromIntegral (length endpoints)) <> BS.concat eps
    guard (BS.length body + 64 <= cardMaxSize)
    pure body
  where
    encodeName Nothing = Just (BS.singleton 0)
    encodeName (Just n) = do
        clean <- sanitizeDisplayName n
        guard (clean == n && length n <= invitationMaxNameLength)
        let b = C8.pack n
        pure (BS.singleton (fromIntegral (BS.length b)) <> b)
    encodeEndpoint (InvEndpoint host port) = do
        guard (not (null host) && length host <= 255 && port >= 1)
        let b = C8.pack host
        pure (BS.singleton (fromIntegral (BS.length b)) <> b
              <> BS.pack [fromIntegral (port `div` 256), fromIntegral (port `mod` 256)])

-- | Make and sign a card with the Ed25519 identity secret.
signContactCard
    :: ByteString      -- ^ 32-byte Ed25519 secret key
    -> ByteString      -- ^ 32-byte X25519 public key
    -> ByteString      -- ^ 16-byte token
    -> Maybe String    -- ^ display name
    -> [InvEndpoint]
    -> IO (Maybe ContactCard)
signContactCard edSecret xPub token name endpoints = do
    edPub <- Ed25519FFI.ed25519PublicKey edSecret
    case cardBody edPub xPub token name endpoints of
        Nothing -> pure Nothing
        Just body -> do
            sig <- Ed25519FFI.ed25519Sign edSecret (cardSignatureLabel <> body)
            pure (Just (ContactCard edPub xPub token name endpoints sig))

-- | The encoded card; 'Nothing' when out of bounds.
encodeContactCard :: ContactCard -> Maybe ByteString
encodeContactCard c = do
    body <- cardBody (ccEd25519Public c) (ccX25519Public c) (ccToken c) (ccName c) (ccEndpoints c)
    guard (BS.length (ccSignature c) == 64)
    pure (body <> ccSignature c)

-- | Strictly decode a card and check its signature.  Refuses a wrong
-- magic or version, bad lengths, a name that is not printable, more than
-- 'cardMaxEndpoints' endpoints, trailing bytes and a bad signature.
decodeContactCard :: ByteString -> IO (Maybe ContactCard)
decodeContactCard bs = case parseCard bs of
    Nothing -> pure Nothing
    Just c -> do
        ok <- Ed25519FFI.ed25519Verify (ccEd25519Public c)
                (cardSignatureLabel <> BS.take (BS.length bs - 64) bs) (ccSignature c)
        pure (if ok && encodeContactCard c == Just bs then Just c else Nothing)

-- | Every check of 'decodeContactCard' but the signature.
parseCard :: ByteString -> Maybe ContactCard
parseCard bs = do
    guard (BS.length bs <= cardMaxSize && BS.length bs >= headerLen + 2 + 64)
    guard (BS.take 6 bs == cardMagic && BS.index bs 6 == fromIntegral cardVersion)
    let keys = BS.drop 7 bs
    (name, afterName) <- parseName (BS.drop (64 + tokenLen) keys)
    (count, afterCount) <- BS.uncons afterName
    guard (fromIntegral count <= cardMaxEndpoints)
    (eps, rest) <- parseEndpoints (fromIntegral count) afterCount
    guard (BS.length rest == 64)
    pure ContactCard
        { ccEd25519Public = BS.take 32 keys
        , ccX25519Public = BS.take 32 (BS.drop 32 keys)
        , ccToken = BS.take tokenLen (BS.drop 64 keys)
        , ccName = name
        , ccEndpoints = eps
        , ccSignature = rest
        }
  where
    headerLen = 7 + 64 + tokenLen

parseName :: ByteString -> Maybe (Maybe String, ByteString)
parseName b = do
    (n0, rest) <- BS.uncons b
    let n = fromIntegral n0 :: Int
    guard (n <= invitationMaxNameLength && BS.length rest >= n)
    let raw = C8.unpack (BS.take n rest)
    name <- if n == 0 then Just Nothing else Just <$> sanitizeDisplayName raw
    guard (maybe True (== raw) name)
    pure (name, BS.drop n rest)

parseEndpoints :: Int -> ByteString -> Maybe ([InvEndpoint], ByteString)
parseEndpoints 0 b = Just ([], b)
parseEndpoints n b = do
    (hl0, rest) <- BS.uncons b
    let hl = fromIntegral hl0 :: Int
    guard (hl > 0 && BS.length rest >= hl + 2)
    let host = C8.unpack (BS.take hl rest)
        port = fromIntegral (BS.index rest hl) * 256 + fromIntegral (BS.index rest (hl + 1)) :: Int
    guard (port >= 1)
    (more, remaining) <- parseEndpoints (n - 1) (BS.drop (hl + 2) rest)
    pure (InvEndpoint host (fromIntegral port) : more, remaining)

-- | The shareable form, @umbravox://card#<hex>@.
contactCardURI :: ContactCard -> Maybe String
contactCardURI c = ("umbravox://card#" ++) . toHex <$> encodeContactCard c

-- | Parse and check a card URI (surrounding spaces ignored).
parseContactCardURI :: String -> IO (Maybe ContactCard)
parseContactCardURI raw =
    case splitAt (length prefix) (trim raw) of
        (p, hex) | p == prefix, Just bs <- fromHex (C8.pack hex) -> decodeContactCard bs
        _ -> pure Nothing
  where
    prefix = "umbravox://card#"
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

-- | The full fingerprint of the card's identity.
cardFingerprint :: ContactCard -> IO (Maybe Fingerprint)
cardFingerprint c = identityFingerprint (ccEd25519Public c) (ccX25519Public c)
