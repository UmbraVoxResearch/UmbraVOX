-- SPDX-License-Identifier: Apache-2.0
-- | Private rendezvous service protocol (MVP-NET-03, D05-B).
--
-- The rendezvous service is /opt-in/: a user may self-host it, use a
-- project-operated instance, or run without any service at all (LAN, DHT
-- and contact cards remain fully functional).  It is never a central
-- dependency and never receives plaintext identities.
--
-- == Protocol
--
-- Every message is a bounded frame:
--
-- > "UVREN1" (6) || version (1) || type (1) || length (4 BE) || payload
--
-- Types:
--
--   * @REGISTER@: @lookupKey(32) || SignedRecord@ — publish an opaque
--     endpoint record under a high-entropy capability-derived key.
--   * @LOOKUP@: @lookupKey(32)@ — fetch the records stored under a key.
--   * @RESPONSE@: @count(1) || (len(2) || record)*@ — bounded record list.
--   * @OK@: empty — registration accepted.
--   * @ERROR@: @code(1)@ — fail-closed refusal.
--
-- == Access control and privacy
--
-- The lookup key is @SHA-256(domain || namespace || capability)@ where the
-- capability comes only from the contact's acceptance notice.  The service never sees the
-- capability, a display name, or a stable fingerprint; it sees only the
-- opaque key, the record owner's public key and the opaque payload.  Only a
-- party holding the capability can compute the key, so only invited parties
-- can read or write a given slot.  Records are signed by their owner and
-- bound to the service namespace; raw, unsigned, expired, oversized or
-- replayed records are rejected.
--
-- == Bounds and quotas
--
-- The service enforces bounded keys, bounded records per key, bounded
-- message and record size, TTL expiry and a per-source rate limit.  Every
-- limit fails closed; there is no unbounded fallback path.
module UmbraVox.Network.Rendezvous
    ( -- * Configuration
      RendezvousConfig(..)
    , defaultRendezvousConfig
      -- * Service
    , RendezvousState
    , newRendezvousService
    , handleRendezvous
    , rendezvousStats
      -- * Message codec
    , rendezvousMaxMessageSize
    , rendezvousMaxRecordsPerKey
    , encodeRegister
    , encodeLookup
    , encodeOK
    , encodeError
    , decodeRequest
    , decodeResponse
    , RendezvousMessage(..)
    , RendezvousError(..)
    , RendezvousRequest(..)
      -- * Keys
    , rendezvousLookupKey
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..))
import Data.Word (Word8, Word32, Word64)

import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Network.DHT.Record
    ( SignedRecord(..), RecordError(..), ReplayWindow
    , checkAndRecord, decodeRecord, encodeRecord, newReplayWindow
    , verifyRecord )

------------------------------------------------------------------------
-- Configuration
------------------------------------------------------------------------

-- | Hard bound for one rendezvous frame.
rendezvousMaxMessageSize :: Int
rendezvousMaxMessageSize = 8192

-- | Maximum records retained under one lookup key.
rendezvousMaxRecordsPerKey :: Int
rendezvousMaxRecordsPerKey = 4

-- | Maximum distinct lookup keys retained by one service instance.
rendezvousMaxKeys :: Int
rendezvousMaxKeys = 4096

-- | Per-source request limit inside one fixed 60-second window.
rendezvousRateLimitPerMinute :: Int
rendezvousRateLimitPerMinute = 120

-- | Service configuration.
data RendezvousConfig = RendezvousConfig
    { rvNamespace :: !ByteString
      -- ^ Service namespace; records must carry exactly this namespace.
    , rvMaxKeys :: !Int
    , rvMaxRecordsPerKey :: !Int
    , rvRateLimitPerMinute :: !Int
    } deriving stock (Eq, Show)

-- | Conservative defaults.
defaultRendezvousConfig :: RendezvousConfig
defaultRendezvousConfig = RendezvousConfig
    { rvNamespace = "rendezvous"
    , rvMaxKeys = rendezvousMaxKeys
    , rvMaxRecordsPerKey = rendezvousMaxRecordsPerKey
    , rvRateLimitPerMinute = rendezvousRateLimitPerMinute
    }

------------------------------------------------------------------------
-- Messages
------------------------------------------------------------------------

rendezvousMagic :: ByteString
rendezvousMagic = "UVREN1"

rendezvousVersion :: Word8
rendezvousVersion = 1

msgRegister, msgLookup, msgResponse, msgOK, msgError :: Word8
msgRegister = 1
msgLookup = 2
msgResponse = 3
msgOK = 4
msgError = 5

-- | Decoded request.
data RendezvousRequest
    = Register !ByteString !SignedRecord
        -- ^ lookup key and signed record.
    | Lookup !ByteString
        -- ^ lookup key.
    deriving stock (Eq, Show)

-- | Fail-closed error codes.
data RendezvousError
    = RendezvousMalformed
      -- ^ Bad frame, length, magic or version.
    | RendezvousUnauthorized
      -- ^ Record namespace mismatch or bad signature.
    | RendezvousReplay
    | RendezvousExpired
    | RendezvousQuota
      -- ^ Key, record or size bound exceeded.
    | RendezvousRateLimited
    | RendezvousInternal
    deriving stock (Eq, Show)

errorCode :: RendezvousError -> Word8
errorCode RendezvousMalformed    = 1
errorCode RendezvousUnauthorized = 2
errorCode RendezvousReplay       = 3
errorCode RendezvousExpired      = 4
errorCode RendezvousQuota        = 5
errorCode RendezvousRateLimited  = 6
errorCode RendezvousInternal     = 7

errorFromCode :: Word8 -> Maybe RendezvousError
errorFromCode 1 = Just RendezvousMalformed
errorFromCode 2 = Just RendezvousUnauthorized
errorFromCode 3 = Just RendezvousReplay
errorFromCode 4 = Just RendezvousExpired
errorFromCode 5 = Just RendezvousQuota
errorFromCode 6 = Just RendezvousRateLimited
errorFromCode 7 = Just RendezvousInternal
errorFromCode _ = Nothing

-- | Decoded response.
data RendezvousMessage
    = Response ![SignedRecord]
    | OK
    | Error !RendezvousError
    deriving stock (Eq, Show)

frame :: Word8 -> ByteString -> ByteString
frame ty payload =
    rendezvousMagic
        <> BS.singleton rendezvousVersion
        <> BS.singleton ty
        <> word32 (fromIntegral (BS.length payload))
        <> payload
  where
    word32 :: Word32 -> ByteString
    word32 w = BS.pack
        [ fromIntegral ((w `div` 0x1000000) `mod` 0x100)
        , fromIntegral ((w `div` 0x10000) `mod` 0x100)
        , fromIntegral ((w `div` 0x100) `mod` 0x100)
        , fromIntegral (w `mod` 0x100)
        ]

-- | Encode a registration request.
encodeRegister :: ByteString -> SignedRecord -> ByteString
encodeRegister key record = frame msgRegister (key <> encodeRecord record)

-- | Encode a lookup request.
encodeLookup :: ByteString -> ByteString
encodeLookup key = frame msgLookup key

-- | Encode an acknowledgement.
encodeOK :: ByteString
encodeOK = frame msgOK BS.empty

-- | Encode an error response.
encodeError :: RendezvousError -> ByteString
encodeError e = frame msgError (BS.singleton (errorCode e))

-- | Decode a request frame.  Strict on magic, version, type, length and
-- trailing bytes.
decodeRequest :: ByteString -> Either RendezvousError RendezvousRequest
decodeRequest bs
    | BS.length bs > rendezvousMaxMessageSize = Left RendezvousMalformed
    | BS.length bs < 12 = Left RendezvousMalformed
    | BS.take 6 bs /= rendezvousMagic = Left RendezvousMalformed
    | BS.index bs 6 /= rendezvousVersion = Left RendezvousMalformed
    | otherwise =
        let ty = BS.index bs 7
            len = fromIntegral (word32At bs 8) :: Int
            payload = BS.drop 12 bs
        in if len /= BS.length payload
            then Left RendezvousMalformed
            else case ty of
                t | t == msgRegister ->
                        if BS.length payload < 32
                            then Left RendezvousMalformed
                            else
                                let key = BS.take 32 payload
                                    rest = BS.drop 32 payload
                                in case decodeRecord rest of
                                    Left _ -> Left RendezvousMalformed
                                    Right record -> Right (Register key record)
                  | t == msgLookup ->
                        if BS.length payload /= 32
                            then Left RendezvousMalformed
                            else Right (Lookup payload)
                  | otherwise -> Left RendezvousMalformed
  where
    word32At b i = foldl (\acc w -> acc * 256 + fromIntegral w) 0
        (BS.unpack (BS.take 4 (BS.drop i b))) :: Word32

-- | Decode a response frame.
decodeResponse :: ByteString -> Either RendezvousError RendezvousMessage
decodeResponse bs
    | BS.length bs > rendezvousMaxMessageSize = Left RendezvousMalformed
    | BS.length bs < 12 = Left RendezvousMalformed
    | BS.take 6 bs /= rendezvousMagic = Left RendezvousMalformed
    | BS.index bs 6 /= rendezvousVersion = Left RendezvousMalformed
    | otherwise =
        let ty = BS.index bs 7
            len = fromIntegral (word32At bs 8) :: Int
            payload = BS.drop 12 bs
        in if len /= BS.length payload
            then Left RendezvousMalformed
            else case ty of
                t | t == msgResponse -> parseRecords payload
                  | t == msgOK -> Right OK
                  | t == msgError ->
                        if BS.length payload /= 1
                            then Left RendezvousMalformed
                            else maybe (Left RendezvousMalformed) (Right . Error)
                                (errorFromCode (BS.head payload))
                  | otherwise -> Left RendezvousMalformed
  where
    word32At b i = foldl (\acc w -> acc * 256 + fromIntegral w) 0
        (BS.unpack (BS.take 4 (BS.drop i b))) :: Word32
    parseRecords payload
        | BS.null payload = Left RendezvousMalformed
        | otherwise =
            let count = fromIntegral (BS.head payload) :: Int
            in if count > rendezvousMaxRecordsPerKey
                then Left RendezvousMalformed
                else go count (BS.drop 1 payload) []
    go 0 rest acc
        | not (BS.null rest) = Left RendezvousMalformed
        | otherwise = Right (Response (reverse acc))
    go n rest acc
        | n < 0 = Left RendezvousMalformed
        | BS.length rest < 2 = Left RendezvousMalformed
        | otherwise =
            let rl = fromIntegral (BS.index rest 0) * 256
                   + fromIntegral (BS.index rest 1) :: Int
            in if rl == 0 || BS.length rest < 2 + rl
                then Left RendezvousMalformed
                else case decodeRecord (BS.take rl (BS.drop 2 rest)) of
                    Left _ -> Left RendezvousMalformed
                    Right record -> go (n - 1) (BS.drop (2 + rl) rest) (record : acc)

------------------------------------------------------------------------
-- Lookup keys
------------------------------------------------------------------------

-- | Derive an opaque rendezvous lookup key from the service namespace and
-- a contact capability.  The capability never leaves the two contacts.
rendezvousLookupKey :: ByteString -> ByteString -> IO ByteString
rendezvousLookupKey ns capability
    | BS.null ns || BS.length ns > 64 =
        ioError (userError "rendezvousLookupKey: bad namespace")
    | BS.null capability || BS.length capability > 128 =
        ioError (userError "rendezvousLookupKey: bad capability")
    | otherwise =
        SHA256FFI.sha256 ("UmbraVox-Rendezvous-Key-v1" <> ns <> capability)

------------------------------------------------------------------------
-- Service
------------------------------------------------------------------------

-- | In-memory rendezvous service state.  All state is bounded; no disk
-- persistence is performed by this module (operators may persist the
-- service database, but never message plaintext).
data RendezvousState = RendezvousState
    { rsConfig :: !RendezvousConfig
    , rsEntries :: !(IORef (Map.Map ByteString [(ByteString, SignedRecord)]))
      -- ^ lookup key -> [(owner, record)], latest first.
    , rsReplay :: !ReplayWindow
    , rsRates :: !(IORef (Map.Map ByteString (Word64, Int)))
      -- ^ source -> (window start, request count).
    }

-- | Create a new empty service instance.
newRendezvousService :: RendezvousConfig -> IO RendezvousState
newRendezvousService cfg = do
    entries <- newIORef Map.empty
    replay <- newReplayWindow
    rates <- newIORef Map.empty
    pure RendezvousState
        { rsConfig = cfg
        , rsEntries = entries
        , rsReplay = replay
        , rsRates = rates
        }

-- | Handle one request frame.
--
-- @source@ is an opaque source identifier (e.g. peer address) used only for
-- rate limiting; it is never stored with the records.
handleRendezvous
    :: RendezvousState
    -> ByteString      -- ^ opaque request source (rate limiting only)
    -> ByteString      -- ^ request frame
    -> Word64          -- ^ current POSIX seconds
    -> IO ByteString
handleRendezvous st source request now = do
    allowed <- checkRate st source now
    if not allowed
        then pure (encodeError RendezvousRateLimited)
        else case decodeRequest request of
            Left e -> pure (encodeError e)
            Right (Lookup key) -> handleLookup st key now
            Right (Register key record) -> handleRegister st key record now

-- | Bounded per-source fixed-window rate limit.
checkRate :: RendezvousState -> ByteString -> Word64 -> IO Bool
checkRate st source now = do
    rates <- readIORef (rsRates st)
    let window = now `div` 60
        limit = rvRateLimitPerMinute (rsConfig st)
        current = case Map.lookup source rates of
            Just (w, n) | w == window -> n
            _ -> 0
    if current >= limit
        then pure False
        else do
            let rates' = Map.insert source (window, current + 1) rates
            -- Bound the rate table as well.
                rates'' = if Map.size rates' > 4096
                    then Map.fromList (take 2048 (Map.toList rates'))
                    else rates'
            writeIORef (rsRates st) rates''
            pure True

-- | Serve a lookup.  Expired records are pruned before answering.
handleLookup :: RendezvousState -> ByteString -> Word64 -> IO ByteString
handleLookup st key now = do
    entries <- readIORef (rsEntries st)
    let prune = filter (\(_, r) -> srExpiry r > now)
    case Map.lookup key entries of
        Nothing -> pure (encodeResponse [])
        Just records -> do
            let kept = prune records
            if length kept /= length records
                then do
                    let entries' = if null kept
                            then Map.delete key entries
                            else Map.insert key kept entries
                    writeIORef (rsEntries st) entries'
                    pure (encodeResponse (map snd kept))
                else pure (encodeResponse (map snd records))

-- | Serve a registration.  Records must be signed, fresh, non-replayed,
-- namespace-bound and within quota.
handleRegister
    :: RendezvousState
    -> ByteString
    -> SignedRecord
    -> Word64
    -> IO ByteString
handleRegister st key record now
    | srNamespace record /= rvNamespace (rsConfig st) =
        pure (encodeError RendezvousUnauthorized)
    | otherwise = do
        verified <- verifyRecord record now
        case verified of
            Left RecordExpired -> pure (encodeError RendezvousExpired)
            Left _ -> pure (encodeError RendezvousUnauthorized)
            Right () -> do
                replay <- checkAndRecord (rsReplay st) record
                case replay of
                    Left _ -> pure (encodeError RendezvousReplay)
                    Right () -> do
                        entries <- readIORef (rsEntries st)
                        let existing = Map.lookup key entries
                            owner = srOwner record
                            sameOwner = any ((== owner) . fst) (maybe [] id existing)
                            keyCount = Map.size entries
                            perKeyLimit = rvMaxRecordsPerKey (rsConfig st)
                        if not sameOwner
                            && maybe 0 length existing >= perKeyLimit
                            then pure (encodeError RendezvousQuota)
                            else if not sameOwner
                                && not (Map.member key entries)
                                && keyCount >= rvMaxKeys (rsConfig st)
                                then pure (encodeError RendezvousQuota)
                                else do
                                    let updated = case existing of
                                            Nothing -> [(owner, record)]
                                            Just records ->
                                                (owner, record)
                                                    : filter ((/= owner) . fst) records
                                        entries' = Map.insert key
                                            (sortOn (Down . srTimestamp . snd) updated)
                                            entries
                                    writeIORef (rsEntries st) entries'
                                    pure encodeOK

-- | Encode a record list response.
encodeResponse :: [SignedRecord] -> ByteString
encodeResponse records =
    frame msgResponse (BS.singleton (fromIntegral (length records))
        <> BS.concat (map withLen records))
  where
    withLen r =
        let b = encodeRecord r
        in BS.pack [fromIntegral (BS.length b `div` 256), fromIntegral (BS.length b `mod` 256)]
            <> b

-- | Current number of occupied lookup keys (for operator metrics).
rendezvousStats :: RendezvousState -> IO (Int, Int)
rendezvousStats st = do
    entries <- readIORef (rsEntries st)
    pure (Map.size entries, sum (map length (Map.elems entries)))
