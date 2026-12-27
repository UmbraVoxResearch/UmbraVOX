-- SPDX-License-Identifier: Apache-2.0
-- | Contact cards (owner decisions 2026-12-18, option B, D22-14 and the
-- answers of 2026-12-22; doc/recovery/CONTACT-CARD.md).
--
-- A card lets someone the user gave it to knock on the user's node and
-- send a contact request (with requests set to card).  It carries the user's
-- two public identity keys, the card token, its dates, whether it is for one
-- person or several, an optional name, the relays where its owner waits and,
-- only to invite directly, endpoints; signed with the Ed25519 identity key
-- under the domain label 'cardSignatureLabel'.
--
-- > "UVCARD" (6) || 0x03 || network (1) = 0x01
-- > || Ed25519 public (32) || X25519 public (32) || token (16)
-- > || issued (4) || expires (4), both Unix minutes, big-endian
-- > || kind (1: 0 one person, 1 several) || nameLen (1) || name
-- > || relayCount (1, 0 to 2) || per relay: hostLen (1) || host || port (2)
-- >                               || relay key (32) || announce key (32)
-- > || endpointCount (1, 0 to 4) || per endpoint: hostLen (1) || host || port (2)
-- > || signature (64) over cardSignatureLabel || everything before it
--
-- At least one relay or one endpoint; no relay key twice.  An unknown
-- announce key is 32 zeros.  At most 'cardMaxSize' bytes, which is every
-- field at its longest; shared as a @umbravox://card#@ link
-- ("UmbraVox.Identity.Link").  Decoding does not look at the clock: see
-- 'cardDateProblem'.
module UmbraVox.Identity.Card
    ( ContactCard(..)
    , cardMaxSize
    , cardMaxEndpoints
    , cardMaxRelays
    , cardMaxHost
    , CardKind(..)
    , CardRelay(..)
    , CardOffer(..)
    , cardRelaysValid
    , cardSignatureLabel
    , CardDates(..)
    , CardDateProblem(..)
    , cardDateProblem
    , cardMaxLifetimeMinutes
    , cardClockToleranceMinutes
    , currentCardMinute
    , signContactCard
    , signCardFor
    , encodeContactCard
    , decodeContactCard
    , contactCardURI
    , parseContactCardURI
    , CardReadError(..)
    , readContactCard
    , cardReadProblem
    , cardFingerprint
    ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.List (nub)
import Data.Word (Word16, Word32, Word8)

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
    , ccKind          :: !CardKind
    , ccName          :: !(Maybe String) -- ^ printable display name
    , ccRelays        :: ![CardRelay]
    , ccEndpoints     :: ![InvEndpoint]
    , ccSignature     :: !ByteString     -- ^ 64-byte Ed25519 signature
    } deriving stock (Eq, Show)

-- | Whether a card is meant for one person or for several.
data CardKind = CardOneUse | CardReusable
    deriving stock (Eq, Show)

-- | A relay where the card's owner waits.
data CardRelay = CardRelay
    { crHost     :: !String
    , crPort     :: !Word16
    , crKey      :: !ByteString  -- ^ 32 bytes
    , crAnnounce :: !ByteString  -- ^ 32 bytes, zeros if unknown
    } deriving stock (Eq, Show)

-- | What a card offers besides the identity.
data CardOffer = CardOffer
    { coKind   :: !CardKind
    , coRelays :: ![CardRelay]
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

-- | Upper bound of an encoded card: every field at its longest.
cardMaxSize :: Int
cardMaxSize = header + name + relays + endpoints + signature
  where
    header = 6 + 2 + 32 + 32 + tokenLen + 4 + 4 + 1
    name = 1 + invitationMaxNameLength
    relays = 1 + cardMaxRelays * (address + 32 + 32)
    endpoints = 1 + cardMaxEndpoints * address
    address = 1 + cardMaxHost + 2
    signature = 64

-- | Endpoints and relays a card carries at most, and the longest host.
cardMaxEndpoints, cardMaxRelays, cardMaxHost :: Int
cardMaxEndpoints = 4
cardMaxRelays = 2
cardMaxHost = 80

-- | The domain label of the card signature, so a card signature is never
-- valid as any other signature made with the identity key.
cardSignatureLabel :: ByteString
cardSignatureLabel = C8.pack "UmbraVOX-card-v3"

cardMagic :: ByteString
cardMagic = C8.pack "UVCARD"

cardVersion :: Word
cardVersion = 3

-- | The network a card belongs to; every other value is refused.
cardNetwork :: Word
cardNetwork = 1

tokenLen :: Int
tokenLen = 16

-- | The signed bytes before the signature; 'Nothing' when out of bounds.
-- The signature field of the card is not looked at.
cardBody :: ContactCard -> Maybe ByteString
cardBody c = do
    guard (fieldsValid c)
    namePart <- encodeName (ccName c)
    eps <- traverse encodeEndpoint (ccEndpoints c)
    pure $ cardMagic <> BS.pack [fromIntegral cardVersion, fromIntegral cardNetwork]
        <> ccEd25519Public c <> ccX25519Public c <> ccToken c
        <> word32 (cdIssued (ccDates c)) <> word32 (cdExpires (ccDates c))
        <> BS.singleton (kindByte (ccKind c)) <> namePart
        <> BS.singleton (fromIntegral (length (ccRelays c))) <> foldMap encodeRelay (ccRelays c)
        <> BS.singleton (fromIntegral (length eps)) <> BS.concat eps
  where
    encodeName Nothing = Just (BS.singleton 0)
    encodeName (Just n) = do
        clean <- sanitizeDisplayName n
        guard (clean == n && length n <= invitationMaxNameLength)
        let b = C8.pack n
        pure (BS.singleton (fromIntegral (BS.length b)) <> b)
    encodeEndpoint (InvEndpoint host port) = do
        guard (hostAllowed host && port >= 1)
        pure (encodeAddress host port)

-- | The keys, the dates and how many ways in there are.
fieldsValid :: ContactCard -> Bool
fieldsValid c =
    BS.length (ccEd25519Public c) == 32 && BS.length (ccX25519Public c) == 32
        && BS.length (ccToken c) == tokenLen && datesValid (ccDates c)
        && length (ccEndpoints c) <= cardMaxEndpoints && cardRelaysValid (ccRelays c)
        && not (null (ccRelays c) && null (ccEndpoints c))

-- | At most 'cardMaxRelays', each well formed, no relay key twice.
cardRelaysValid :: [CardRelay] -> Bool
cardRelaysValid rs =
    length rs <= cardMaxRelays && all relayValid rs && length (nub (map crKey rs)) == length rs
  where
    relayValid r = hostAllowed (crHost r) && crPort r >= 1
        && BS.length (crKey r) == 32 && BS.length (crAnnounce r) == 32

kindByte :: CardKind -> Word8
kindByte CardOneUse = 0
kindByte CardReusable = 1

encodeAddress :: String -> Word16 -> ByteString
encodeAddress host port =
    BS.singleton (fromIntegral (length host)) <> C8.pack host
        <> BS.pack [fromIntegral (port `div` 256), fromIntegral (port `mod` 256)]

encodeRelay :: CardRelay -> ByteString
encodeRelay r = encodeAddress (crHost r) (crPort r) <> crKey r <> crAnnounce r

-- | The characters of a host: a name or a numeric address, nothing that
-- could act on a terminal.
hostAllowed :: String -> Bool
hostAllowed host = not (null host) && length host <= cardMaxHost && all ok host
  where
    ok c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` (".:-" :: String)

word32 :: Word32 -> ByteString
word32 w = BS.pack [ fromIntegral (w `div` d) | d <- [16777216, 65536, 256, 1] ]

readWord32 :: ByteString -> Word32
readWord32 = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 . BS.take 4

-- | Make and sign a card with the Ed25519 identity secret.
signCardFor
    :: ByteString      -- ^ 32-byte Ed25519 secret key
    -> ByteString      -- ^ 32-byte X25519 public key
    -> ByteString      -- ^ 16-byte token
    -> CardDates
    -> Maybe String    -- ^ display name
    -> CardOffer
    -> [InvEndpoint]
    -> IO (Maybe ContactCard)
signCardFor edSecret xPub token dates name (CardOffer kind relays) endpoints = do
    edPub <- Ed25519FFI.ed25519PublicKey edSecret
    let card = ContactCard edPub xPub token dates kind name relays endpoints BS.empty
    case cardBody card of
        Nothing -> pure Nothing
        Just body -> do
            sig <- Ed25519FFI.ed25519Sign edSecret (cardSignatureLabel <> body)
            pure (Just card { ccSignature = sig })

-- | 'signCardFor' for the general card: several people, addresses only.
signContactCard
    :: ByteString -> ByteString -> ByteString -> CardDates -> Maybe String -> [InvEndpoint]
    -> IO (Maybe ContactCard)
signContactCard edSecret xPub token dates name =
    signCardFor edSecret xPub token dates name (CardOffer CardReusable [])

-- | The encoded card; 'Nothing' when out of bounds.
encodeContactCard :: ContactCard -> Maybe ByteString
encodeContactCard c = do
    body <- cardBody c
    guard (BS.length (ccSignature c) == 64)
    pure (body <> ccSignature c)

-- | Strictly decode a card and check its signature; no field is given out
-- before it.  Refuses a wrong magic, version or network, bad lengths,
-- kind, dates more than 90 days apart, no relay and no endpoint, a name that is not printable, a host
-- outside its characters or unspecified, multicast or loopback (loopback:
-- unless allow_loopback, tests), more than 'cardMaxRelays' relays or
-- 'cardMaxEndpoints' endpoints, trailing bytes and a bad signature.
decodeContactCard :: ByteString -> IO (Maybe ContactCard)
decodeContactCard bs = case parseCard bs of
    Nothing -> pure Nothing
    Just c -> do
        ok <- Ed25519FFI.ed25519Verify (ccEd25519Public c)
                (cardSignatureLabel <> BS.take (BS.length bs - 64) bs) (ccSignature c)
        refused <- mapM refusedCardHost (map invHost (ccEndpoints c) ++ map crHost (ccRelays c))
        pure (if ok && not (or refused) && encodeContactCard c == Just bs then Just c else Nothing)

-- | Every check of 'decodeContactCard' but the signature.
parseCard :: ByteString -> Maybe ContactCard
parseCard bs = do
    guard (BS.length bs <= cardMaxSize && BS.length bs >= headerLen + 3 + 64)
    guard (BS.take 6 bs == cardMagic)
    guard (BS.index bs 6 == fromIntegral cardVersion && BS.index bs 7 == fromIntegral cardNetwork)
    let keys = BS.drop 8 bs
        dates = CardDates (readWord32 (BS.drop (64 + tokenLen) keys)) (readWord32 (BS.drop (68 + tokenLen) keys))
    guard (datesValid dates)
    kind <- parseKind (BS.index keys (72 + tokenLen))
    (name, afterName) <- parseName (BS.drop (73 + tokenLen) keys)
    (relays, afterRelays) <- parseCounted cardMaxRelays parseRelays afterName
    (eps, rest) <- parseCounted cardMaxEndpoints parseEndpoints afterRelays
    guard (BS.length rest == 64)
    pure ContactCard
        { ccEd25519Public = BS.take 32 keys
        , ccX25519Public = BS.take 32 (BS.drop 32 keys)
        , ccToken = BS.take tokenLen (BS.drop 64 keys)
        , ccDates = dates
        , ccKind = kind
        , ccName = name
        , ccRelays = relays
        , ccEndpoints = eps
        , ccSignature = rest
        }
  where
    headerLen = 8 + 64 + tokenLen + 8 + 1

parseKind :: Word8 -> Maybe CardKind
parseKind 0 = Just CardOneUse
parseKind 1 = Just CardReusable
parseKind _ = Nothing

-- | A count of at most @most@, then that many items.
parseCounted :: Int -> (Int -> ByteString -> Maybe (a, ByteString)) -> ByteString -> Maybe (a, ByteString)
parseCounted most items b = do
    (count, rest) <- BS.uncons b
    guard (fromIntegral count <= most)
    items (fromIntegral count) rest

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
    (host, port, rest) <- parseAddress b
    (more, remaining) <- parseEndpoints (n - 1) rest
    pure (InvEndpoint host port : more, remaining)

parseRelays :: Int -> ByteString -> Maybe ([CardRelay], ByteString)
parseRelays 0 b = Just ([], b)
parseRelays n b = do
    (host, port, rest) <- parseAddress b
    guard (BS.length rest >= 64)
    let (keys, after) = BS.splitAt 64 rest
    (more, remaining) <- parseRelays (n - 1) after
    pure (CardRelay host port (BS.take 32 keys) (BS.drop 32 keys) : more, remaining)

parseAddress :: ByteString -> Maybe (String, Word16, ByteString)
parseAddress b = do
    (hl0, rest) <- BS.uncons b
    let hl = fromIntegral hl0 :: Int
    guard (hl > 0 && BS.length rest >= hl + 2)
    let host = C8.unpack (BS.take hl rest)
        port = fromIntegral (BS.index rest hl) * 256 + fromIntegral (BS.index rest (hl + 1)) :: Word16
    guard (hostAllowed host && port >= 1)
    pure (host, port, BS.drop (hl + 2) rest)

-- | The shareable form, a @umbravox://card#@ link.
contactCardURI :: ContactCard -> Maybe String
contactCardURI c = encodeContactCard c >>= encodeLink LinkCard

-- | Parse and check a card link; pasted spaces and line breaks are removed
-- first (D22-20).  The length is bounded before anything is decoded.
parseContactCardURI :: String -> IO (Maybe ContactCard)
parseContactCardURI raw =
    either (const (pure Nothing)) decodeContactCard (decodeLinkAs LinkCard (cleanPastedLink raw))

data CardReadError
    = CardUnreadable
    | CardOldVersion  -- ^ made by a version before 3
    deriving stock (Eq, Show)

cardReadProblem :: CardReadError -> String
cardReadProblem CardUnreadable = "This is not a valid invitation"
cardReadProblem CardOldVersion = "This invitation was made by an older version: ask for a new one"

-- | 'parseContactCardURI' that tells an old card from a bad one.  Nothing of
-- an old card is read.
readContactCard :: String -> IO (Either CardReadError ContactCard)
readContactCard raw = case decodeLinkAs LinkCard (cleanPastedLink raw) of
    Left _ -> pure (Left CardUnreadable)
    Right bytes
        | oldCard bytes -> pure (Left CardOldVersion)
        | otherwise -> maybe (Left CardUnreadable) Right <$> decodeContactCard bytes
  where
    oldCard b = BS.length b > 6 && BS.take 6 b == cardMagic && BS.index b 6 `elem` [1, 2]

-- | The full fingerprint of the card's identity.
cardFingerprint :: ContactCard -> IO (Maybe Fingerprint)
cardFingerprint c = identityFingerprint (ccEd25519Public c) (ccX25519Public c)
