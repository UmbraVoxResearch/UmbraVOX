-- SPDX-License-Identifier: Apache-2.0
-- | Contact cards (owner decisions 2026-12-18, option B, D22-14 and the
-- answers of 2026-12-22; doc/recovery/CONTACT-CARD.md).
--
-- A card lets someone the user gave it to knock on the user's node and
-- send a contact request (with requests set to card).  It carries the user's
-- two public identity keys, the current card token, its dates, an optional
-- name and up to 'cardMaxEndpoints' endpoints, signed with the Ed25519
-- identity key under the domain label 'cardSignatureLabel'.
--
-- > "UVCARD" (6) || 0x02 || network (1) = 0x01
-- > || Ed25519 public (32) || X25519 public (32) || token (16)
-- > || issued (4) || expires (4), both Unix minutes, big-endian
-- > || nameLen (1) || name || endpointCount (1)
-- > || per endpoint: hostLen (1) || host || port (2, big-endian)
-- > || signature (64) over cardSignatureLabel || everything before it
--
-- At most 'cardMaxSize' bytes; shared as a @umbravox://card#@ link
-- ("UmbraVox.Identity.Link").  Decoding does not look at the clock: see
-- 'cardDateProblem'.
module UmbraVox.Identity.Card
    ( ContactCard(..)
    , cardMaxSize
    , cardMaxEndpoints
    , cardSignatureLabel
    , CardDates(..)
    , CardDateProblem(..)
    , cardDateProblem
    , cardMaxLifetimeMinutes
    , cardClockToleranceMinutes
    , currentCardMinute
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
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Identity.CardAddress (refusedCardHost)
import UmbraVox.Identity.Link (LinkKind(..), cleanPastedLink, decodeLinkAs, encodeLink)
import UmbraVox.Identity.Pin
    ( Fingerprint, InvEndpoint(..), identityFingerprint, invitationMaxNameLength, sanitizeDisplayName )

-- | A signed contact card.
data ContactCard = ContactCard
    { ccEd25519Public :: !ByteString     -- ^ 32-byte Ed25519 identity key
    , ccX25519Public  :: !ByteString     -- ^ 32-byte X25519 identity key
    , ccToken         :: !ByteString     -- ^ 16-byte card token
    , ccDates         :: !CardDates
    , ccName          :: !(Maybe String) -- ^ printable display name
    , ccEndpoints     :: ![InvEndpoint]
    , ccSignature     :: !ByteString     -- ^ 64-byte Ed25519 signature
    } deriving stock (Eq, Show)

-- | When a card was issued and when it expires, in Unix minutes.
data CardDates = CardDates
    { cdIssued  :: !Word32
    , cdExpires :: !Word32
    } deriving stock (Eq, Show)

data CardDateProblem
    = CardExpired
    | CardFromFuture
    deriving stock (Eq, Show)

-- | The longest a card may be valid (90 days).
cardMaxLifetimeMinutes :: Word32
cardMaxLifetimeMinutes = 90 * 24 * 60

-- | How far two clocks may differ: the knock's window.
cardClockToleranceMinutes :: Word32
cardClockToleranceMinutes = 10

currentCardMinute :: IO Word32
currentCardMinute = (\t -> floor t `div` 60) <$> getPOSIXTime

-- | Whether a card may be used for a first request at minute @now@.
cardDateProblem :: Word32 -> CardDates -> Maybe CardDateProblem
cardDateProblem now (CardDates issued expires)
    | now > expires && now - expires > cardClockToleranceMinutes = Just CardExpired
    | issued > now && issued - now > cardClockToleranceMinutes = Just CardFromFuture
    | otherwise = Nothing

-- | Expiry after issue, by at most 'cardMaxLifetimeMinutes'.
datesValid :: CardDates -> Bool
datesValid (CardDates issued expires) = expires > issued && expires - issued <= cardMaxLifetimeMinutes

-- | Upper bound of an encoded card.
cardMaxSize :: Int
cardMaxSize = 512

-- | Endpoints a card carries at most.
cardMaxEndpoints :: Int
cardMaxEndpoints = 4

-- | The domain label of the card signature, so a card signature is never
-- valid as any other signature made with the identity key.
cardSignatureLabel :: ByteString
cardSignatureLabel = C8.pack "UmbraVOX-card-v2"

cardMagic :: ByteString
cardMagic = C8.pack "UVCARD"

cardVersion :: Word
cardVersion = 2

-- | The network a card belongs to; every other value is refused.
cardNetwork :: Word
cardNetwork = 1

tokenLen :: Int
tokenLen = 16

-- | The signed bytes before the signature; 'Nothing' when out of bounds.
cardBody :: ByteString -> ByteString -> ByteString -> CardDates -> Maybe String -> [InvEndpoint]
         -> Maybe ByteString
cardBody edPub xPub token dates name endpoints = do
    guard (BS.length edPub == 32 && BS.length xPub == 32 && BS.length token == tokenLen)
    guard (length endpoints <= cardMaxEndpoints && datesValid dates)
    namePart <- encodeName name
    eps <- traverse encodeEndpoint endpoints
    let body = cardMagic <> BS.pack [fromIntegral cardVersion, fromIntegral cardNetwork]
               <> edPub <> xPub <> token <> word32 (cdIssued dates) <> word32 (cdExpires dates)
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
        guard (hostAllowed host && port >= 1)
        let b = C8.pack host
        pure (BS.singleton (fromIntegral (BS.length b)) <> b
              <> BS.pack [fromIntegral (port `div` 256), fromIntegral (port `mod` 256)])

-- | The characters of a host: a name or a numeric address, nothing that
-- could act on a terminal.
hostAllowed :: String -> Bool
hostAllowed host = not (null host) && length host <= 255 && all ok host
  where
    ok c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` (".:-" :: String)

word32 :: Word32 -> ByteString
word32 w = BS.pack [ fromIntegral (w `div` d) | d <- [16777216, 65536, 256, 1] ]

readWord32 :: ByteString -> Word32
readWord32 = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 . BS.take 4

-- | Make and sign a card with the Ed25519 identity secret.
signContactCard
    :: ByteString      -- ^ 32-byte Ed25519 secret key
    -> ByteString      -- ^ 32-byte X25519 public key
    -> ByteString      -- ^ 16-byte token
    -> CardDates
    -> Maybe String    -- ^ display name
    -> [InvEndpoint]
    -> IO (Maybe ContactCard)
signContactCard edSecret xPub token dates name endpoints = do
    edPub <- Ed25519FFI.ed25519PublicKey edSecret
    case cardBody edPub xPub token dates name endpoints of
        Nothing -> pure Nothing
        Just body -> do
            sig <- Ed25519FFI.ed25519Sign edSecret (cardSignatureLabel <> body)
            pure (Just (ContactCard edPub xPub token dates name endpoints sig))

-- | The encoded card; 'Nothing' when out of bounds.
encodeContactCard :: ContactCard -> Maybe ByteString
encodeContactCard c = do
    body <- cardBody (ccEd25519Public c) (ccX25519Public c) (ccToken c) (ccDates c) (ccName c) (ccEndpoints c)
    guard (BS.length (ccSignature c) == 64)
    pure (body <> ccSignature c)

-- | Strictly decode a card and check its signature; no field is given out
-- before it.  Refuses a wrong magic, version or network, bad lengths,
-- dates more than 90 days apart, a name that is not printable, a host
-- outside its characters or unspecified, multicast or loopback (loopback:
-- unless allow_loopback, tests), more than 'cardMaxEndpoints' endpoints,
-- trailing bytes and a bad signature.
decodeContactCard :: ByteString -> IO (Maybe ContactCard)
decodeContactCard bs = case parseCard bs of
    Nothing -> pure Nothing
    Just c -> do
        ok <- Ed25519FFI.ed25519Verify (ccEd25519Public c)
                (cardSignatureLabel <> BS.take (BS.length bs - 64) bs) (ccSignature c)
        refused <- mapM (refusedCardHost . invHost) (ccEndpoints c)
        pure (if ok && not (or refused) && encodeContactCard c == Just bs then Just c else Nothing)

-- | Every check of 'decodeContactCard' but the signature.
parseCard :: ByteString -> Maybe ContactCard
parseCard bs = do
    guard (BS.length bs <= cardMaxSize && BS.length bs >= headerLen + 2 + 64)
    guard (BS.take 6 bs == cardMagic)
    guard (BS.index bs 6 == fromIntegral cardVersion && BS.index bs 7 == fromIntegral cardNetwork)
    let keys = BS.drop 8 bs
        dates = CardDates (readWord32 (BS.drop (64 + tokenLen) keys)) (readWord32 (BS.drop (68 + tokenLen) keys))
    guard (datesValid dates)
    (name, afterName) <- parseName (BS.drop (72 + tokenLen) keys)
    (count, afterCount) <- BS.uncons afterName
    guard (fromIntegral count <= cardMaxEndpoints)
    (eps, rest) <- parseEndpoints (fromIntegral count) afterCount
    guard (BS.length rest == 64)
    pure ContactCard
        { ccEd25519Public = BS.take 32 keys
        , ccX25519Public = BS.take 32 (BS.drop 32 keys)
        , ccToken = BS.take tokenLen (BS.drop 64 keys)
        , ccDates = dates
        , ccName = name
        , ccEndpoints = eps
        , ccSignature = rest
        }
  where
    headerLen = 16 + 64 + tokenLen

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
    guard (hostAllowed host && port >= 1)
    (more, remaining) <- parseEndpoints (n - 1) (BS.drop (hl + 2) rest)
    pure (InvEndpoint host (fromIntegral port) : more, remaining)

-- | The shareable form, a @umbravox://card#@ link.
contactCardURI :: ContactCard -> Maybe String
contactCardURI c = encodeContactCard c >>= encodeLink LinkCard

-- | Parse and check a card link; pasted spaces and line breaks are removed
-- first (D22-20).  The length is bounded before anything is decoded.
parseContactCardURI :: String -> IO (Maybe ContactCard)
parseContactCardURI raw =
    either (const (pure Nothing)) decodeContactCard (decodeLinkAs LinkCard (cleanPastedLink raw))

-- | The full fingerprint of the card's identity.
cardFingerprint :: ContactCard -> IO (Maybe Fingerprint)
cardFingerprint c = identityFingerprint (ccEd25519Public c) (ccX25519Public c)
