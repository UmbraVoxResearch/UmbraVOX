-- SPDX-License-Identifier: Apache-2.0
-- | The signed bootstrap manifest, version 1 (FINISH-PRODUCTION-MVP.md
-- section 7; owner decisions D22-19 and D22-21).
--
-- A list of bootstrap peers and relay suggestions that one signer offers for
-- import by hand.  It holds no secret and asserts no chat identity, and a
-- valid signature only says which key signed: whether that key is trusted is
-- "UmbraVox.Identity.BootstrapTrust".
--
-- > "UVBOOT" (6) || 0x01 || nsLen (1) || namespace || signer Ed25519 public (32)
-- > || sequence (8) || issued (8) || expires (8)     -- big-endian, POSIX seconds
-- > || labelLen (1) || label
-- > || peerCount (1) || entry* || relayCount (1) || entry*
-- > || cardLen (2) || card
-- > || signature (64) over manifestSignatureLabel || everything before it
-- > entry = hostLen (1) || host || port (2) || X25519 key (32) || opLen (1) || operator
--
-- At most 'manifestMaxSize' bytes; shared as a @umbravox://bootstrap#@ link.
-- The card is an optional public project contact card: carried and checked
-- for its size only, never read, imported or trusted here.
module UmbraVox.Identity.Bootstrap
    ( Manifest(..)
    , Entry(..)
    , ManifestError(..)
    , AddressClass(..)
    , manifestMaxSize
    , manifestMaxPeers
    , manifestMaxRelays
    , manifestMaxLifetime
    , manifestClockSkew
    , manifestSignatureLabel
    , manifestNamespace
    , classifyHost
    , signManifest
    , encodeManifest
    , decodeManifest
    , manifestLink
    , manifestFromText
    , signerId
    , encodeEntry
    , validEntry
    , sameAddress
    , framedEntries
    ) where

import Control.Monad (guard, replicateM, unless, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Char (isAsciiLower, isDigit, isHexDigit, digitToInt, toLower)
import Data.List (nubBy)
import Data.Word (Word16, Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Identity.Card (cardMaxSize)
import UmbraVox.Identity.Link
    ( LinkKind(..), cleanPastedLink, decodeLinkAs, encodeLink, linkMaxPayload )
import UmbraVox.Protocol.Encoding (splitOn)

-- | One bootstrap peer or relay.
data Entry = Entry
    { enHost     :: !String      -- ^ IP literal or lower-case DNS name, no brackets
    , enPort     :: !Word16
    , enKey      :: !ByteString  -- ^ the node's 32-byte X25519 static key
    , enOperator :: !String      -- ^ who runs it, as the signer says
    } deriving stock (Eq, Show)

data Manifest = Manifest
    { mfSigner   :: !ByteString          -- ^ 32-byte Ed25519 public key
    , mfSequence :: !Word64
    , mfIssued   :: !Word64              -- ^ POSIX seconds
    , mfExpires  :: !Word64              -- ^ POSIX seconds
    , mfLabel    :: !String
    , mfPeers    :: ![Entry]
    , mfRelays   :: ![Entry]
    , mfCard     :: !(Maybe ByteString)  -- ^ payload of a card link, unread
    } deriving stock (Eq, Show)

data ManifestError
    = ManifestBadLink       -- ^ not a canonical bootstrap link
    | ManifestMalformed     -- ^ structure, version, namespace or a limit
    | ManifestBadSignature
    deriving stock (Eq, Show)

-- | What an entry's host is.  A name is classed only when it is dialled.
data AddressClass = PublicAddress | PrivateAddress | NamedHost
    deriving stock (Eq, Show)

manifestMaxSize, manifestMaxPeers, manifestMaxRelays :: Int
manifestMaxSize = linkMaxPayload LinkBootstrap
manifestMaxPeers = 16
manifestMaxRelays = 8

maxText, maxHost :: Int
maxText = 64
maxHost = 253

maxOperator :: Int
maxOperator = 32

-- | Longest time from issue to expiry, and how far in the future an issue
-- time may be (seconds).
manifestMaxLifetime, manifestClockSkew :: Word64
manifestMaxLifetime = 400 * 86400
manifestClockSkew = 600

manifestSignatureLabel, signerIdLabel, manifestNamespace, magic :: ByteString
manifestSignatureLabel = C8.pack "UmbraVOX-bootstrap-v1"
signerIdLabel = C8.pack "UmbraVOX-bootstrap-signer-v1"
manifestNamespace = C8.pack "umbravox"
magic = C8.pack "UVBOOT\1"

-- | The signer's identifier, shown in full to the user.
signerId :: ByteString -> IO ByteString
signerId key = SHA256FFI.sha256 (signerIdLabel <> key)

------------------------------------------------------------------------
-- Addresses

-- | The class of a host, or 'Nothing' for one no manifest may name:
-- unspecified, loopback, link-local, multicast or reserved addresses,
-- @localhost@, numeric forms a resolver would read as an address, and
-- anything that is not an IP literal or a lower-case DNS name.  A dialer
-- applies this again to every address a name resolves to.
classifyHost :: String -> Maybe AddressClass
classifyHost host
    | ':' `elem` host = parseV6 host >>= classV6
    | Just octets <- parseV4 host = classV4 octets
    | validName host = Just NamedHost
    | otherwise = Nothing

-- | A canonical dotted quad.
parseV4 :: String -> Maybe [Int]
parseV4 s = case splitOn '.' s of
    parts@[_, _, _, _] -> mapM octet parts
    _ -> Nothing
  where
    octet p = do
        guard (not (null p) && length p <= 3 && all isDigit p)
        guard (p == "0" || take 1 p /= "0")
        let n = read p :: Int
        guard (n <= 255)
        pure n

validName :: String -> Bool
validName s =
    not (null s) && length s <= maxHost && all label labels
        && not (numeric (last labels)) && last labels /= "localhost"
  where
    labels = splitOn '.' s
    label l = not (null l) && length l <= 63 && all nameChar l && take 1 l /= "-" && last l /= '-'
    nameChar c = isAsciiLower c || isDigit c || c == '-' || c == '_'
    -- inet_aton reads "127.1", "2130706433" and "0x7f.1" as addresses.
    numeric l = all isDigit l || (take 2 l == "0x" && all isHexDigit (drop 2 l))

classV4 :: [Int] -> Maybe AddressClass
classV4 [a, b, _, _]
    | a == 0 || a == 127 || (a == 169 && b == 254) || a >= 224 = Nothing
    | a == 10 || (a == 172 && b >= 16 && b <= 31) || (a == 192 && b == 168)
        || (a == 100 && b >= 64 && b <= 127) = Just PrivateAddress
    | otherwise = Just PublicAddress
classV4 _ = Nothing

-- | The eight groups of an IPv6 literal (@::@ and a dotted tail allowed).
parseV6 :: String -> Maybe [Int]
parseV6 s = do
    guard (length s <= 45)
    case breakGap s of
        Nothing -> do
            gs <- groups True s
            guard (length gs == 8)
            pure gs
        Just (l, r) -> do
            guard (breakGap r == Nothing)
            ls <- groups False l
            rs <- groups True r
            let fill = 8 - length ls - length rs
            guard (fill >= 1)
            pure (ls ++ replicate fill 0 ++ rs)
  where
    breakGap (':' : ':' : rest) = Just ("", rest)
    breakGap (c : rest) = fmap (\(l, r) -> (c : l, r)) (breakGap rest)
    breakGap "" = Nothing
    groups _ "" = Just []
    groups tailMayBeV4 part = go (splitOn ':' part)
      where
        go [q] | tailMayBeV4, '.' `elem` q = do
            [a, b, c, d] <- parseV4 q
            pure [a * 256 + b, c * 256 + d]
        go (g : rest) = do
            guard (not (null g) && length g <= 4 && all isHexDigit g && map toLower g == g)
            (foldl (\n c -> n * 16 + digitToInt c) 0 g :) <$> (if null rest then Just [] else go rest)
        go [] = Just []

-- | An address that carries an IPv4 address (mapped, NAT64, 6to4) is classed
-- as that address.
classV6 :: [Int] -> Maybe AddressClass
classV6 gs@[a, b, c, d, e, f, g, h]
    | take 6 gs == [0, 0, 0, 0, 0, 0xffff] = v4 g h
    | take 6 gs == [0x64, 0xff9b, 0, 0, 0, 0] = v4 g h
    | a == 0x2002 = v4 b c
    | a == 0x2001 && b == 0 = Nothing                              -- Teredo
    | a == 0x64 && b == 0xff9b && c == 1 = Just PrivateAddress     -- local-use NAT64
    | all (== 0) [a, b, c, d, e, f] = Nothing                       -- ::, ::1, IPv4-compatible
    | a .&. 0xffc0 == 0xfe80 || a .&. 0xff00 == 0xff00 = Nothing    -- link-local, multicast
    | a .&. 0xfe00 == 0xfc00 || a .&. 0xffc0 == 0xfec0 = Just PrivateAddress
    | otherwise = Just PublicAddress
  where
    v4 x y = classV4 [x `shiftR` 8, x .&. 255, y `shiftR` 8, y .&. 255]
classV6 _ = Nothing

------------------------------------------------------------------------
-- Encoding

-- | Printable ASCII with no space at either end, at most @n@ characters.
validText :: Int -> String -> Bool
validText n s =
    length s <= n && all (\c -> c >= ' ' && c <= '~') s
        && take 1 s /= " " && take 1 (reverse s) /= " "

validEntry :: Entry -> Bool
validEntry (Entry host port key operator) =
    length host <= maxHost && classifyHost host /= Nothing && port >= 1
        && BS.length key == 32 && validText maxOperator operator

-- | The same host and port, however the address is spelled.
sameAddress :: Entry -> Entry -> Bool
sameAddress a b = key a == key b
  where
    key e = (maybe (Left (enHost e)) Right (parseV6 (enHost e)), enPort e)

-- | No address twice.
distinctAddresses :: [Entry] -> Bool
distinctAddresses es = length (nubBy sameAddress es) == length es

-- | The limits that hold for every manifest, signed or read.
validManifest :: Manifest -> Bool
validManifest m =
    BS.length (mfSigner m) == 32
        && mfIssued m < mfExpires m && mfExpires m - mfIssued m <= manifestMaxLifetime
        && validText maxText (mfLabel m)
        && length (mfPeers m) <= manifestMaxPeers && length (mfRelays m) <= manifestMaxRelays
        && not (null (mfPeers m) && null (mfRelays m))
        && all validEntry (mfPeers m ++ mfRelays m)
        && distinctAddresses (mfPeers m) && distinctAddresses (mfRelays m)
        && maybe True (\c -> not (BS.null c) && BS.length c <= cardMaxSize) (mfCard m)

big :: Int -> Word64 -> ByteString
big n v = BS.pack [ fromIntegral (v `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0] ]

short :: ByteString -> ByteString
short b = big 1 (fromIntegral (BS.length b)) <> b

encodeEntry :: Entry -> ByteString
encodeEntry e = short (C8.pack (enHost e)) <> big 2 (fromIntegral (enPort e)) <> enKey e
    <> short (C8.pack (enOperator e))

-- | Exactly @n@ entries (at most @most@) filling the whole input.  The
-- framing only: the caller decides with 'validEntry' what it keeps.
framedEntries :: Int -> Int -> ByteString -> Maybe [Entry]
framedEntries n most bytes = do
    guard (n >= 0 && n <= most)
    (es, rest) <- runGet (replicateM n entryG) bytes
    guard (BS.null rest)
    pure es

-- | The signed bytes; 'Nothing' when the manifest is out of bounds.
manifestBody :: Manifest -> Maybe ByteString
manifestBody m = do
    guard (validManifest m)
    let list es = big 1 (fromIntegral (length es)) <> foldMap encodeEntry es
        card = maybe BS.empty id (mfCard m)
        body = magic <> short manifestNamespace <> mfSigner m
                 <> big 8 (mfSequence m) <> big 8 (mfIssued m) <> big 8 (mfExpires m)
                 <> short (C8.pack (mfLabel m)) <> list (mfPeers m) <> list (mfRelays m)
                 <> big 2 (fromIntegral (BS.length card)) <> card
    guard (BS.length body + 64 <= manifestMaxSize)
    pure body

-- | Sign with the signer's Ed25519 secret; 'mfSigner' is replaced by its
-- public key.  'Nothing' when out of bounds.
signManifest :: ByteString -> Manifest -> IO (Maybe ByteString)
signManifest secret m0 = do
    public <- Ed25519FFI.ed25519PublicKey secret
    case manifestBody m0 { mfSigner = public } of
        Nothing -> pure Nothing
        Just body -> do
            sig <- Ed25519FFI.ed25519Sign secret (manifestSignatureLabel <> body)
            pure (Just (body <> sig))

-- | A manifest with its 64-byte signature.
encodeManifest :: Manifest -> ByteString -> Maybe ByteString
encodeManifest m sig = do
    guard (BS.length sig == 64)
    (<> sig) <$> manifestBody m

-- | Strict: bounded, canonical (re-encoding gives the same bytes) and signed
-- by the key it names.  Times are not compared with the clock here.
decodeManifest :: ByteString -> IO (Either ManifestError Manifest)
decodeManifest bytes
    | BS.length bytes > manifestMaxSize || BS.length bytes < 64 = pure (Left ManifestMalformed)
    | otherwise = do
        let (body, sig) = BS.splitAt (BS.length bytes - 64) bytes
        case parseBody body of
            Just m | encodeManifest m sig == Just bytes -> do
                ok <- Ed25519FFI.ed25519Verify (mfSigner m) (manifestSignatureLabel <> body) sig
                pure (if ok then Right m else Left ManifestBadSignature)
            _ -> pure (Left ManifestMalformed)

-- | A reader of a prefix of the input.
newtype Get a = Get { runGet :: ByteString -> Maybe (a, ByteString) }

instance Functor Get where
    fmap f (Get g) = Get (fmap (\(a, r) -> (f a, r)) . g)
instance Applicative Get where
    pure a = Get (\b -> Just (a, b))
    Get f <*> Get g = Get (\b -> f b >>= \(h, r) -> fmap (\(a, r') -> (h a, r')) (g r))
instance Monad Get where
    Get g >>= k = Get (\b -> g b >>= \(a, r) -> runGet (k a) r)

bytesG :: Int -> Get ByteString
bytesG n = Get (\b -> if BS.length b < n then Nothing else Just (BS.splitAt n b))

numberG :: Int -> Get Word64
numberG n = BS.foldl' (\acc w -> acc `shiftL` 8 .|. fromIntegral w) 0 <$> bytesG n

countG :: Int -> Get Int
countG n = fromIntegral <$> numberG n

shortG :: Get ByteString
shortG = countG 1 >>= bytesG

guardG :: Bool -> Get ()
guardG ok = Get (\b -> if ok then Just ((), b) else Nothing)

entriesG :: Int -> Get [Entry]
entriesG most = do
    n <- countG 1
    guardG (n <= most)
    replicateM n entryG

entryG :: Get Entry
entryG = do
    host <- C8.unpack <$> shortG
    port <- fromIntegral <$> numberG 2
    key <- bytesG 32
    Entry host port key . C8.unpack <$> shortG

parseBody :: ByteString -> Maybe Manifest
parseBody body = do
    (m, rest) <- runGet manifestG body
    unless (BS.null rest) Nothing
    pure m
  where
    manifestG = do
        m <- bytesG (BS.length magic)
        ns <- shortG
        guardG (m == magic && ns == manifestNamespace)
        signer <- bytesG 32
        sequenceNo <- numberG 8
        issued <- numberG 8
        expires <- numberG 8
        label <- C8.unpack <$> shortG
        peers <- entriesG manifestMaxPeers
        relays <- entriesG manifestMaxRelays
        cardLen <- countG 2
        when (cardLen > cardMaxSize) (guardG False)
        card <- bytesG cardLen
        pure (Manifest signer sequenceNo issued expires label peers relays
                (if BS.null card then Nothing else Just card))

------------------------------------------------------------------------
-- Link

manifestLink :: ByteString -> Maybe String
manifestLink = encodeLink LinkBootstrap

-- | A pasted link (D22-20): cleaned, then strictly decoded.
manifestFromText :: String -> IO (Either ManifestError Manifest)
manifestFromText raw = case decodeLinkAs LinkBootstrap (cleanPastedLink raw) of
    Left _ -> pure (Left ManifestBadLink)
    Right bytes -> decodeManifest bytes
