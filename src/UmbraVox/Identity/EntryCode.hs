-- SPDX-License-Identifier: Apache-2.0
-- | The entry code: the signed list of "UmbraVox.Identity.Bootstrap" used for
-- relays only, as its version 2.
--
-- > "UVBOOT" (6) || 0x02 || nsLen (1) || namespace || signer Ed25519 public (32)
-- > || sequence (8) || issued (8) || expires (8)     -- big-endian, POSIX seconds
-- > || relayCount (1, 1 to 4) || per relay: entry || announce key (32)
-- > || signature (64) over manifestSignatureLabel || everything before it
--
-- @entry@ is the entry of version 1; an unknown announce key is 32 zeros.  The
-- version byte is signed, and each version's reader refuses the other.
--
-- The signature says that the code is whole and which key signed it.  No
-- signer is trusted or asked about: a code only names relays to try, and each
-- relay proves its own key when it is dialled.
module UmbraVox.Identity.EntryCode
    ( EntryRelay(..)
    , EntryCode(..)
    , EntryCodeError(..)
    , entryMaxRelays
    , entryCodeVersion
    , signEntryCode
    , decodeEntryCode
    , entryCodeLink
    , entryCodeFromText
      -- * Taking a code
    , CodeStanding(..)
    , EntryImport(..)
    , judgeEntryCode
    , takeEntryCode
      -- * One paste field
    , Pasted(..)
    , readPasted
    ) where

import Control.Monad (guard, replicateM)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.List (find, nub, nubBy)
import Data.Word (Word64)

import UmbraVox.App.RelayPick
    ( HeldCode(..), Heard(..), KnownRelay(..), RelaySource(..), RelayState(..), hearNewerCode, hearRelay
    , holdCode )
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)
import UmbraVox.Identity.Link
    ( LinkError(..), LinkKind(..), cleanPastedLink, decodeLinkAs, encodeLink, linkMaxPayload, parseLink )

data EntryRelay = EntryRelay
    { erEntry    :: !Entry
    , erAnnounce :: !ByteString  -- ^ 32 bytes, zeros if unknown
    } deriving stock (Eq, Show)

data EntryCode = EntryCode
    { ecSigner   :: !ByteString
    , ecSequence :: !Word64
    , ecIssued   :: !Word64
    , ecExpires  :: !Word64
    , ecRelays   :: ![EntryRelay]
    } deriving stock (Eq, Show)

data EntryCodeError
    = EntryBadLink       -- ^ not a canonical entry link
    | EntryMalformed     -- ^ structure, version, namespace or a limit
    | EntryBadSignature
    deriving stock (Eq, Show)

entryMaxRelays :: Int
entryMaxRelays = 4

entryCodeVersion :: ByteString
entryCodeVersion = C8.pack "UVBOOT\2"

validCode :: EntryCode -> Bool
validCode c =
    BS.length (ecSigner c) == 32 && datesValid c && relaysValid (ecRelays c)

datesValid :: EntryCode -> Bool
datesValid c = ecIssued c < ecExpires c && ecExpires c - ecIssued c <= manifestMaxLifetime

-- | One to four, no address and no key twice.
relaysValid :: [EntryRelay] -> Bool
relaysValid rs =
    not (null rs) && length rs <= entryMaxRelays
        && all (\r -> validEntry (erEntry r) && BS.length (erAnnounce r) == 32) rs
        && length (nubBy sameAddress (map erEntry rs)) == length rs
        && length (nub (map (enKey . erEntry) rs)) == length rs

codeBody :: EntryCode -> Maybe ByteString
codeBody c = do
    guard (validCode c)
    let relay r = encodeEntry (erEntry r) <> erAnnounce r
    pure $ entryCodeVersion <> shortBytes manifestNamespace <> ecSigner c
        <> big 8 (ecSequence c) <> big 8 (ecIssued c) <> big 8 (ecExpires c)
        <> big 1 (fromIntegral (length (ecRelays c))) <> foldMap relay (ecRelays c)

-- | Sign with the Ed25519 secret; 'ecSigner' is replaced by its public key.
-- 'Nothing' when out of bounds.
signEntryCode :: ByteString -> EntryCode -> IO (Maybe ByteString)
signEntryCode secret c0 = do
    public <- Ed25519FFI.ed25519PublicKey secret
    case codeBody c0 { ecSigner = public } of
        Nothing -> pure Nothing
        Just body -> Just . (body <>) <$> Ed25519FFI.ed25519Sign secret (manifestSignatureLabel <> body)

-- | Strict: bounded, canonical and signed by the key it names.
decodeEntryCode :: ByteString -> IO (Either EntryCodeError EntryCode)
decodeEntryCode bytes
    | BS.length bytes > linkMaxPayload LinkEntry || BS.length bytes < 64 = pure (Left EntryMalformed)
    | otherwise = do
        let (body, sig) = BS.splitAt (BS.length bytes - 64) bytes
        case runGet codeG body of
            Just (c, rest) | BS.null rest, codeBody c == Just body -> do
                ok <- Ed25519FFI.ed25519Verify (ecSigner c) (manifestSignatureLabel <> body) sig
                pure (if ok then Right c else Left EntryBadSignature)
            _ -> pure (Left EntryMalformed)

codeG :: Get EntryCode
codeG = do
    version <- bytesG (BS.length entryCodeVersion)
    ns <- shortG
    guardG (version == entryCodeVersion && ns == manifestNamespace)
    signer <- bytesG 32
    sequenceNo <- numberG 8
    issued <- numberG 8
    expires <- numberG 8
    n <- countG 1
    guardG (n <= entryMaxRelays)
    EntryCode signer sequenceNo issued expires <$> replicateM n (EntryRelay <$> entryG <*> bytesG 32)

entryCodeLink :: ByteString -> Maybe String
entryCodeLink = encodeLink LinkEntry

entryCodeFromText :: String -> IO (Either EntryCodeError EntryCode)
entryCodeFromText raw = case decodeLinkAs LinkEntry (cleanPastedLink raw) of
    Left _ -> pure (Left EntryBadLink)
    Right bytes -> decodeEntryCode bytes

------------------------------------------------------------------------
-- Taking a code

-- | How a code stands to the one of the same signer taken before.
data CodeStanding = CodeNew | CodeNewer | CodeSame | CodeOlder
    deriving stock (Eq, Show)

data EntryImport = EntryImport
    { eiRelays      :: ![EntryRelay]
    , eiExpires     :: !Word64
    , eiStanding    :: !CodeStanding
    , eiExpired     :: !Bool
    , eiNotYetValid :: !Bool  -- ^ issued in the future: the clock is wrong, or the signer's
    , eiOnlyLocal   :: !Bool  -- ^ every address is private: it works only in its own network
    } deriving stock (Eq, Show)

judgeEntryCode :: Word64 -> [HeldCode] -> EntryCode -> EntryImport
judgeEntryCode now held c = EntryImport
    { eiRelays = ecRelays c
    , eiExpires = ecExpires c
    , eiStanding = standing (find ((== ecSigner c) . hcSigner) held)
    , eiExpired = now >= ecExpires c
    , eiNotYetValid = ecIssued c > now && ecIssued c - now > manifestClockSkew
    , eiOnlyLocal = all (private . enHost . erEntry) (ecRelays c)
    }
  where
    private h = classifyRaw h `elem` [RawLocal, RawLinkLocal]
    standing Nothing = CodeNew
    standing (Just old) = case compare (ecSequence c) (hcSequence old) of
        GT -> CodeNewer
        EQ -> CodeSame
        LT -> CodeOlder

-- | Note the relays and the code, and say how many of its relays are now
-- known from it.  With none the state is unchanged and the code is not
-- held.  'Nothing' for a code that is expired, not yet valid or older than
-- the one held.
takeEntryCode :: Word64 -> EntryCode -> RelayState -> Maybe (Int, RelayState)
takeEntryCode now c st
    | eiExpired judged || eiNotYetValid judged || eiStanding judged == CodeOlder = Nothing
    | taken == 0 = Just (0, st)
    | otherwise = Just (taken, holdCode held noted)
  where
    judged = judgeEntryCode now (rsCodes st) c
    held = HeldCode (ecSigner c) (ecSequence c) (ecExpires c)
    noted = foldl (flip add) st (ecRelays c)
    taken = length (filter fromIt (rsKnown noted))
    fromIt k = FromEntryCode `elem` krSources k && krKey k `elem` map (enKey . erEntry) (ecRelays c)
    add r
        | eiStanding judged == CodeNewer = hearNewerCode now (heard r)
        | otherwise = hearRelay now FromEntryCode (heard r)
    heard (EntryRelay e announce) = Heard (enHost e) (enPort e) (enKey e) announce

------------------------------------------------------------------------
-- One paste field

-- | What was pasted, with line breaks and spaces removed.
data Pasted
    = PastedInvitation !String  -- ^ a card link, for the card reader
    | PastedEntryCode !String   -- ^ an entry link, for 'entryCodeFromText'
    deriving stock (Eq, Show)

-- | A bootstrap list is 'LinkWrongKind': it has its own import.
readPasted :: String -> Either LinkError Pasted
readPasted raw = case parseLink link of
    Left e -> Left e
    Right (LinkCard, _) -> Right (PastedInvitation link)
    Right (LinkEntry, _) -> Right (PastedEntryCode link)
    Right (LinkBootstrap, _) -> Left LinkWrongKind
  where
    link = cleanPastedLink raw
