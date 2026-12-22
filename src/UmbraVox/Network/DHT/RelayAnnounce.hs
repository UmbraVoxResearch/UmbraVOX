-- SPDX-License-Identifier: Apache-2.0
-- | Relay announcements in the DHT (N1 of doc/recovery/NODE-EXCHANGE.md
-- section 5, owner decision 2026-12-17).
--
-- A public relay (@umbravox relay@, 'UmbraVox.Runtime.RelayNode') may
-- announce itself in the DHT through a setting that is off by default and
-- shown with a warning.  Clients list the announced relays and use one only
-- after the user adds it, because an attacker could announce many relays to
-- watch who connects when (a relay sees addresses and timing, not content).
--
-- The announcement is a 'SignedRecord' in 'relayAnnounceNamespace', the
-- second namespace the DHT keeps, under the key of its own owner
-- ('announceSlotKey'), so only the announcer can write its slot:
--
-- > seed   = HKDF-SHA256(salt = "UmbraVOX_RelayAnnounceKey_v1",
-- >                     IKM = relay X25519 secret, info = "ed25519", 32)
-- > owner  = Ed25519 public key of seed
-- > K      = SHA-256("UmbraVOX-DHT-RelayAnnounce-v1" || owner)
-- > payload = version(1) || port(2) || hostLen(1) || host || relayKey(32)
--
-- The relay's only secret is its X25519 key; the signing seed is derived
-- from it, so a relay needs no second key file.  Nothing binds the owner
-- key to the relay key by a proof a reader can check (the reader learns
-- the owner key from the record itself): a signature shows that the
-- announcer holds the owner secret, nothing more.  The relay is
-- authenticated where it matters, by the Noise IK handshake a client runs
-- against the key of the entry it was given, so a record that names the
-- wrong address or key for a relay is refused at the handshake and never
-- used.  The host and port are strictly bounded (ASCII letters, digits,
-- '.', '-' and ':', 1..253 bytes, a digit or letter first and last), so
-- an announcement can never put terminal markup or a name to resolve
-- into a listing.
--
-- Every node keeps an index of the announcements it stored (bounded,
-- newest first) and answers a 'ListRelays' request with the fresh ones
-- ('announcedRecords'); a client merges the answers of a few nodes and
-- checks every record itself ('UmbraVox.Network.DHT.listAnnouncedRelays').
module UmbraVox.Network.DHT.RelayAnnounce
    ( -- * The entry
      AnnounceEntry(..)
    , announceHostOk
    , encodeAnnouncement
    , decodeAnnouncement
      -- * Keys
    , relayAnnounceNamespace
    , relayAnnounceLabel
    , relayAnnounceSlotLabel
    , relayAnnounceSeed
    , relayAnnounceOwner
    , announceSlotKey
      -- * Records
    , relayAnnounceTTL
    , signAnnouncement
    , checkAnnouncement
      -- * What a node keeps
    , RelayAnnounceIndex
    , newRelayAnnounceIndex
    , maxRelayAnnounces
    , maxRelayReply
    , maxRelayReplyBytes
    , rememberAnnouncement
    , admitAnnounceList
    , announcedRecords
    , keptAnnouncements
    ) where

import Control.Monad (foldM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isAscii, isAlphaNum)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Network.DHT.NodeExchange (SampleLimiter, admitSample, newSampleLimiter)
import UmbraVox.Network.DHT.Record
    ( RecordError(..), SignedRecord(..), decodeRecord, signRecord, verifyRecord )
import UmbraVox.Network.DHT.Types (NodeId(..))
import UmbraVox.Protocol.Encoding (putWord16BE)

------------------------------------------------------------------------
-- The entry
------------------------------------------------------------------------

-- | What an announcement names: where the relay listens and its 32-byte
-- X25519 static key (a 'UmbraVox.Network.LiveRelay.Protocol.RelayEntry'
-- once the client has it).
data AnnounceEntry = AnnounceEntry
    { aeHost :: !String
    , aePort :: !Int
    , aeKey  :: !BS.ByteString
    } deriving stock (Eq, Ord, Show)

-- | The host an announcement may name: 1..253 ASCII letters, digits, '.',
-- '-' or ':', a letter or digit first and last, and no empty label.  A
-- name is resolved only when a client dials the relay it added.
announceHostOk :: String -> Bool
announceHostOk host =
    let n = length host
    in n >= 1 && n <= 253
        && maybe False isAlphaNum' (headMay host)
        && maybe False isAlphaNum' (lastMay host)
        && all okChar host
        && not (containsDoubleDot host)
  where
    okChar c = isAscii c && (isAlphaNum c || c `elem` (".-:" :: String))
    isAlphaNum' c = isAscii c && isAlphaNum c
    headMay (c : _) = Just c
    headMay [] = Nothing
    lastMay = headMay . reverse
    containsDoubleDot (a : b : rest) = (a == '.' && b == '.') || containsDoubleDot (b : rest)
    containsDoubleDot _ = False

-- | @version(1) || port(2) || hostLen(1) || host || key(32)@; 'Nothing'
-- for a port out of range, a host that is not 'announceHostOk' or a key
-- that is not 32 bytes.
encodeAnnouncement :: AnnounceEntry -> Maybe BS.ByteString
encodeAnnouncement e
    | aePort e < 1 || aePort e > 65535 = Nothing
    | not (announceHostOk (aeHost e)) = Nothing
    | BS.length (aeKey e) /= 32 = Nothing
    | otherwise = Just $
        BS.singleton 1
        <> putWord16BE (fromIntegral (aePort e))
        <> BS.singleton (fromIntegral (BS.length host))
        <> host
        <> aeKey e
  where
    host = C8.pack (aeHost e)

-- | 'encodeAnnouncement' backwards; anything else (another version, a
-- trailing byte, a short or long field) is 'Nothing'.
decodeAnnouncement :: BS.ByteString -> Maybe AnnounceEntry
decodeAnnouncement bs = do
    (ver, r1) <- BS.uncons bs
    (pHi, r2) <- BS.uncons r1
    (pLo, r3) <- BS.uncons r2
    (lenB, r4) <- BS.uncons r3
    if ver /= 1 then Nothing else do
        let port = fromIntegral pHi * 256 + fromIntegral pLo :: Int
            len = fromIntegral lenB :: Int
            host = C8.unpack (BS.take len r4)
            rest = BS.drop len r4
        if BS.length rest /= 32 || port < 1 || port > 65535 then Nothing else do
            let e = AnnounceEntry host port rest
            if encodeAnnouncement e == Just bs then Just e else Nothing

------------------------------------------------------------------------
-- Keys
------------------------------------------------------------------------

-- | The namespace of relay announcements (the DHT keeps this and presence
-- v2, nothing else).
relayAnnounceNamespace :: BS.ByteString
relayAnnounceNamespace = C8.pack "uv-relay-announce-v1"

-- | The salt of the announcer's signing seed.
relayAnnounceLabel :: BS.ByteString
relayAnnounceLabel = C8.pack "UmbraVOX_RelayAnnounceKey_v1"

-- | The domain label of an announcement's storage key.
relayAnnounceSlotLabel :: BS.ByteString
relayAnnounceSlotLabel = C8.pack "UmbraVOX-DHT-RelayAnnounce-v1"

-- | The Ed25519 seed an announcer signs with, derived from its 32-byte
-- X25519 secret; 'Nothing' for another length.
relayAnnounceSeed :: BS.ByteString -> IO (Maybe BS.ByteString)
relayAnnounceSeed secret
    | BS.length secret /= 32 = pure Nothing
    | otherwise = Just <$> HKDFFFI.hkdfSHA256 relayAnnounceLabel secret (C8.pack "ed25519") 32

-- | The owner key of a seed (the record's signer); 'Nothing' for another
-- length than 32.
relayAnnounceOwner :: BS.ByteString -> IO (Maybe BS.ByteString)
relayAnnounceOwner seed
    | BS.length seed /= 32 = pure Nothing
    | otherwise = Just <$> Ed25519FFI.ed25519PublicKey seed

-- | The key an announcement of @owner@ is stored under.
announceSlotKey :: BS.ByteString -> IO BS.ByteString
announceSlotKey owner = SHA256FFI.sha256 (relayAnnounceSlotLabel <> owner)

------------------------------------------------------------------------
-- Records
------------------------------------------------------------------------

-- | How long an announcement stays fresh; the relay publishes again with
-- each announce period, as presence does.
relayAnnounceTTL :: Word64
relayAnnounceTTL = 3600

-- | Sign an announcement: the storage key and the record.  Fails closed
-- on a bad secret, an entry that does not encode or a signing error.
signAnnouncement
    :: BS.ByteString      -- ^ the relay's X25519 secret key (32 bytes)
    -> AnnounceEntry
    -> Word64             -- ^ now (POSIX seconds)
    -> IO (Either RecordError (BS.ByteString, SignedRecord))
signAnnouncement secret entry now = do
    mSeed <- relayAnnounceSeed secret
    case (mSeed, encodeAnnouncement entry) of
        (Just seed, Just payload) -> do
            mOwner <- relayAnnounceOwner seed
            case mOwner of
                Nothing -> pure (Left (RecordMalformed "relay announce: bad seed"))
                Just owner -> do
                    key <- announceSlotKey owner
                    er <- signRecord relayAnnounceNamespace seed now (now + relayAnnounceTTL) payload
                    pure (fmap (\r -> (key, r)) er)
        _ -> pure (Left (RecordMalformed "relay announce: bad secret or entry"))

-- | Check a raw value found under @key@: a relay announcement of its own
-- slot, fresh and well signed, whose payload decodes.  'Nothing' for
-- anything else (the storer keeps nothing, the client lists nothing).
checkAnnouncement
    :: BS.ByteString      -- ^ the key the value was found under
    -> BS.ByteString      -- ^ the raw value
    -> Word64             -- ^ now (POSIX seconds)
    -> IO (Maybe (AnnounceEntry, SignedRecord))
checkAnnouncement key raw now =
    case decodeRecord raw of
        Left _ -> pure Nothing
        Right record
            | srNamespace record /= relayAnnounceNamespace -> pure Nothing
            | BS.length (srOwner record) /= 32 -> pure Nothing
            | otherwise -> do
                slot <- announceSlotKey (srOwner record)
                if not (constantEq key slot)
                    then pure Nothing
                    else case decodeAnnouncement (srPayload record) of
                        Nothing -> pure Nothing
                        Just entry -> do
                            vr <- verifyRecord record now
                            pure $ case vr of
                                Left _ -> Nothing
                                Right () -> Just (entry, record)

------------------------------------------------------------------------
-- What a node keeps
------------------------------------------------------------------------

-- | Announcements a node remembers answering 'ListRelays' with (the
-- stored value is in the value store): @(slot key, raw record)@, newest
-- first, and who was last answered.
data RelayAnnounceIndex = RelayAnnounceIndex
    { raiEntries :: !(IORef [(BS.ByteString, BS.ByteString)])
    , raiLimiter :: !SampleLimiter
    }

-- | Most announcements remembered; past it the oldest go.
maxRelayAnnounces :: Int
maxRelayAnnounces = 32

-- | Most records in a 'ListRelaysReply'.
maxRelayReply :: Int
maxRelayReply = 8

-- | Most record bytes in a 'ListRelaysReply' (the message stays under the
-- transport's 4096-byte bound with the header).
maxRelayReplyBytes :: Int
maxRelayReplyBytes = 3000

-- | An empty index.
newRelayAnnounceIndex :: IO RelayAnnounceIndex
newRelayAnnounceIndex = RelayAnnounceIndex <$> newIORef [] <*> newSampleLimiter

-- | Remember an announcement this node kept: newest first, one per slot
-- key (a relay's next publication replaces its last), at most
-- 'maxRelayAnnounces'.
rememberAnnouncement :: RelayAnnounceIndex -> BS.ByteString -> BS.ByteString -> IO ()
rememberAnnouncement idx key raw =
    atomicModifyIORef' (raiEntries idx) $ \entries ->
        ( take maxRelayAnnounces ((key, raw) : filter ((/= key) . fst) entries)
        , () )

-- | What the index holds, newest first: @(slot key, raw record)@.  For
-- tests and diagnostics; a listing goes through 'announcedRecords'.
keptAnnouncements :: RelayAnnounceIndex -> IO [(BS.ByteString, BS.ByteString)]
keptAnnouncements idx = readIORef (raiEntries idx)

-- | Whether to answer this requester's 'ListRelays' now (one per
-- requester per interval, as for 'SampleNodes'); records the answer.
admitAnnounceList :: RelayAnnounceIndex -> NodeId -> Word64 -> IO Bool
admitAnnounceList idx requester now = admitSample (raiLimiter idx) requester now

-- | The fresh announcements, newest first: at most 'maxRelayReply'
-- records, together at most 'maxRelayReplyBytes' bytes.  A record that no
-- longer checks (expired, or the clock moved) leaves the index, and only
-- that one does: the checks run outside the 'IORef', and an announcement
-- remembered meanwhile (its own 'atomicModifyIORef'') stays.
announcedRecords :: RelayAnnounceIndex -> Word64 -> IO [BS.ByteString]
announcedRecords idx now = do
    entries <- readIORef (raiEntries idx)
    (fresh, stale) <- foldM keep ([], []) entries
    -- Forget exactly what was found stale (the same key and raw), not the
    -- list read above: an announcement remembered during the checks
    -- ('rememberAnnouncement') stays.
    atomicModifyIORef' (raiEntries idx)
        (\cur -> (filter (`notElem` stale) cur, ()))
    -- The fold prepends, so 'fresh' is oldest first; serve the newest.
    pure (takeWithin maxRelayReplyBytes (map snd (take maxRelayReply (reverse fresh))))
  where
    keep (fresh, stale) (key, raw) = do
        ok <- checkAnnouncement key raw now
        pure $ case ok of
            Nothing -> (fresh, (key, raw) : stale)
            Just _ -> ((key, raw) : fresh, stale)
    takeWithin _ [] = []
    takeWithin room (raw : rest)
        | BS.length raw > room = []
        | otherwise = raw : takeWithin (room - BS.length raw) rest
