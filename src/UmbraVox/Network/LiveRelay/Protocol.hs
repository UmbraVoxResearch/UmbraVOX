-- SPDX-License-Identifier: Apache-2.0
-- | Live relay protocol (T04 package 1, MVP item 2): messages, rendezvous
-- ids and the encrypted channel shared by the relay server and its clients.
--
-- Design and review status: @doc/recovery/LIVE-RELAY.md@.  Not the offline
-- mailbox of "UmbraVox.Network.Relay", which is excluded from the MVP.
--
-- A client reaches a relay by its entry @host:port#key@ (the shape of a DHT
-- bootstrap entry) and runs Noise IK as initiator against the relay's static
-- key, so the relay is authenticated before anything is sent.  Every message
-- is then one Noise frame (the DHT transport's length-prefixed framing):
--
-- The handshake uses 'relayPrologue', and the client's first message is
-- @version(1) = 3 || message@ ('encodeFirstMessage'); another version is
-- answered REFUSED version.  The prologue did not change with version 3, so
-- that a relay of version 2 can still say so.
--
-- > CONNECT   0x02 || rid(32) x 1..3   join the first of these ids that is parked
-- > PUBLISH   0x03 || record           publish this signed record for me
-- > PUBLISHED 0x84                     handed to the relay's stem
-- > PARK      0x06 || n(1) || rid(32) x n   n = 16, 32 .. 240; replaces the list
-- > PARKED    0x87                     the list holds
-- > INCOMING  0x83 || rid(32) || token(16)  somebody joined this id
-- > ACCEPT    0x07 || token(16)        first message of a second connection
-- > CONNECTED 0x82                     to both sides: the circuit is open
-- > PING      0x08      PONG 0x88      on the parked connection
-- > REACH     0x04 || flags(1: bit 0 = list me) || BE16 port
-- > REACHED   0x85 || result(1) || addrLen(1) || address
-- >           result 1 with 4 or 16 bytes, else result 0 and length 0
-- > HELPERS   0x09                     ask for other relays
-- > HELPERS_ARE 0x89 || n(1) || entry x n   n <= 16
-- >   entry = addrLen(1: 4 or 16) || address || BE16 port || relayKey(32)
-- >           || announceKey(32, zeros if unknown)
-- > EXTEND    0x0A || address(16, IPv4 mapped) || BE16 port || relayKey(32)
-- > EXTENDED  0x8A                     the circuit to that relay is open
-- > TRANSIT   0x0B                     from a relay: I forward one client
-- > TRANSIT_OK 0x8B                    DATA now holds the client's own session
-- > REFUSED   0x8F || reason(1)        then the relay closes, except for HELPERS
-- > DATA      0x10 || bytes            circuit data, forwarded as is
--
-- The relay forwards DATA between the two sides of a circuit; what they send
-- is the end-to-end chat handshake and session, which the relay cannot read.
module UmbraVox.Network.LiveRelay.Protocol
    ( -- * Messages
      RelayMsg(..)
    , RefuseReason(..)
    , HelperEntry(..)
    , ExtendTarget(..)
    , encodeRelayMsg
    , decodeRelayMsg
    , ridLen
    , tokenLen
    , connectMax
    , parkStep
    , parkMax
    , helpersMax
    , maxDataChunk
      -- * Protocol version
    , protocolVersion
    , relayPrologue
    , FirstMessage(..)
    , encodeFirstMessage
    , decodeFirstMessage
      -- * Rendezvous ids
    , relayEpochSeconds
    , relayEpoch
    , deriveRid
      -- * Relay entries
    , RelayEntry(..)
    , parseRelayEntry
    , renderRelayEntry
      -- * Encrypted channel
    , Channel
    , newChannel
    , channelTransport
    , sendMsg
    , recvMsg
    , sendFirstMsg
    , recvFirstMsg
    , shutdownChannel
    , closeChannel
    , trySync
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, putMVar, takeMVar, withMVar)
import Control.Exception
    ( SomeAsyncException, SomeException, finally, fromException, mask_, throwIO, try
    , uninterruptibleMask_ )
import Control.Monad (void)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word16, Word32, Word64)
import System.Timeout (timeout)

import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Network.DHT.Service (decodeHex, encodeHex, parseHostPort)
import UmbraVox.Protocol.Encoding (renderHostPort)
import UmbraVox.Network.DHT.Record (recordMaxSize)
import UmbraVox.Network.DHT.Transport (recvFrame, sendFrame)
import UmbraVox.Network.DialBack (unmapAddress)
import UmbraVox.Network.Noise (NoiseState, noiseDecrypt, noiseEncrypt)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose, anyShutdown)

------------------------------------------------------------------------
-- Messages
------------------------------------------------------------------------

-- | Why a relay refused a request.  The reason is advisory; the relay
-- closes the connection after sending it.
data RefuseReason
    = RefuseQuota        -- ^ a limit of the relay was reached
    | RefuseNotAllowed   -- ^ this relay does not reserve for this client
    | RefuseUnavailable  -- ^ nothing is parked under that rid
    | RefuseProtocol     -- ^ unexpected message
    | RefuseVersion      -- ^ the client speaks another protocol version
    deriving stock (Eq, Show, Enum, Bounded)

-- | One relay protocol message.
data RelayMsg
    = Connect ![ByteString] -- ^ 1 to 'connectMax' ids
    | Connected
    | Publish !ByteString   -- ^ one encoded record ('SignedRecord')
    | Published
    | Refused !RefuseReason
    | Data !ByteString
    | Park ![ByteString]    -- ^ the whole list of ids of this connection
    | Parked
    | Incoming !ByteString !ByteString -- ^ rid and token
    | Accept !ByteString    -- ^ token
    | Ping
    | Pong
    | Helpers
    | HelpersAre ![HelperEntry]
    | Reach !Bool !Word16   -- ^ list me; the port to dial
    | Reached !(Maybe ByteString) -- ^ the address dialled; 'Nothing' for any failure
    | Extend !ExtendTarget  -- ^ first message: connect me to this relay
    | Extended
    | Transit               -- ^ first message, from a relay
    | TransitOk
    deriving stock (Eq, Show)

-- | The relay named in EXTEND: an address, never a name.
data ExtendTarget = ExtendTarget
    { etAddress :: !ByteString   -- ^ 4 or 16 raw bytes; never IPv4 mapped once decoded
    , etPort    :: !Word16       -- ^ not zero
    , etKey     :: !ByteString   -- ^ the relay's 32-byte static key
    } deriving stock (Eq, Show)

-- | One relay named in HELPERS_ARE.
data HelperEntry = HelperEntry
    { heAddress     :: !ByteString         -- ^ 4 or 16 raw address bytes
    , hePort        :: !Word16             -- ^ not zero
    , heRelayKey    :: !ByteString         -- ^ 32 bytes
    , heAnnounceKey :: !(Maybe ByteString) -- ^ 32 bytes; zeros on the wire when unknown
    } deriving stock (Eq, Show)

-- | Length of a rendezvous id.
ridLen :: Int
ridLen = 32

-- | Length of an accept token; of a key in a helper entry.
tokenLen, helperKeyLen :: Int
tokenLen = 16
helperKeyLen = 32

-- | Most ids in one CONNECT; PARK counts are multiples of 'parkStep' up to
-- 'parkMax'; most entries in HELPERS_ARE.
connectMax, parkStep, parkMax, helpersMax :: Int
connectMax = 3
parkStep = 16
parkMax = 240
helpersMax = 16

-- | Largest DATA payload in one frame; larger writes are split.
maxDataChunk :: Int
maxDataChunk = 16384

encodeRelayMsg :: RelayMsg -> ByteString
encodeRelayMsg m = case m of
    Connect ids  -> BS.cons 0x02 (BS.concat ids)
    Connected    -> BS.singleton 0x82
    Publish r    -> BS.cons 0x03 r
    Published    -> BS.singleton 0x84
    Refused r    -> BS.pack [0x8F, fromIntegral (fromEnum r)]
    Data bytes   -> BS.cons 0x10 bytes
    Park ids     -> BS.pack [0x06, fromIntegral (length ids)] <> BS.concat ids
    Parked       -> BS.singleton 0x87
    Incoming rid token -> BS.cons 0x83 (rid <> token)
    Accept token -> BS.cons 0x07 token
    Ping         -> BS.singleton 0x08
    Pong         -> BS.singleton 0x88
    Helpers      -> BS.singleton 0x09
    HelpersAre es ->
        BS.pack [0x89, fromIntegral (length es)] <> BS.concat (map encodeHelper es)
    Reach listMe port ->
        BS.pack [0x04, if listMe then 1 else 0, fromIntegral (port `shiftR` 8), fromIntegral port]
    Reached Nothing -> BS.pack [0x85, 0, 0]
    Reached (Just a) -> BS.pack [0x85, 1, fromIntegral (BS.length a)] <> a
    Extend target -> encodeExtend target
    Extended     -> BS.singleton 0x8A
    Transit      -> BS.singleton 0x0B
    TransitOk    -> BS.singleton 0x8B

-- | One size for both families, so that the size says nothing.
encodeExtend :: ExtendTarget -> ByteString
encodeExtend t = BS.concat
    [ BS.singleton 0x0A, wide (etAddress t)
    , BS.pack [fromIntegral (etPort t `shiftR` 8), fromIntegral (etPort t)]
    , etKey t ]
  where
    wide a
        | BS.length a == 4 = BS.replicate 10 0 <> BS.pack [0xff, 0xff] <> a
        | otherwise = a

decodeExtend :: ByteString -> Maybe RelayMsg
decodeExtend bs
    | BS.length bs /= 16 + 2 + helperKeyLen || port == 0 = Nothing
    | otherwise = Just (Extend (ExtendTarget (unmapAddress address) port key))
  where
    (address, afterAddress) = BS.splitAt 16 bs
    (portBytes, key) = BS.splitAt 2 afterAddress
    port = fromIntegral (getBE32 portBytes) :: Word16

encodeHelper :: HelperEntry -> ByteString
encodeHelper e = BS.concat
    [ BS.singleton (fromIntegral (BS.length (heAddress e))), heAddress e
    , BS.pack [fromIntegral (hePort e `shiftR` 8), fromIntegral (hePort e)]
    , heRelayKey e
    , maybe (BS.replicate helperKeyLen 0) id (heAnnounceKey e) ]

-- | Strict decoder: exact lengths, known tags and reasons, non-empty DATA
-- no larger than 'maxDataChunk'.
decodeRelayMsg :: ByteString -> Maybe RelayMsg
decodeRelayMsg bs = case BS.uncons bs of
    Nothing -> Nothing
    Just (tag, rest) -> case tag of
        0x02 -> Connect <$> decodeConnect rest
        0x06 -> Park <$> decodePark rest
        0x87 | BS.null rest -> Just Parked
        0x83 | BS.length rest == ridLen + tokenLen ->
            Just (uncurry Incoming (BS.splitAt ridLen rest))
        0x07 | BS.length rest == tokenLen -> Just (Accept rest)
        0x08 | BS.null rest -> Just Ping
        0x88 | BS.null rest -> Just Pong
        0x09 | BS.null rest -> Just Helpers
        0x89 -> HelpersAre <$> decodeHelpers rest
        0x04 -> decodeReach rest
        0x0A -> decodeExtend rest
        0x8A | BS.null rest -> Just Extended
        0x0B | BS.null rest -> Just Transit
        0x8B | BS.null rest -> Just TransitOk
        0x85 -> Reached <$> decodeReached rest
        0x03 | not (BS.null rest) && BS.length rest <= recordMaxSize -> Just (Publish rest)
        0x84 | BS.null rest -> Just Published
        0x82 | BS.null rest -> Just Connected
        0x8F | BS.length rest == 1
             , let r = fromIntegral (BS.head rest) :: Int
             , r <= fromEnum (maxBound :: RefuseReason) -> Just (Refused (toEnum r))
        0x10 | not (BS.null rest) && BS.length rest <= maxDataChunk -> Just (Data rest)
        _ -> Nothing

decodeReach :: ByteString -> Maybe RelayMsg
decodeReach bs = case BS.unpack bs of
    [flags, hi, lo] | flags <= 1 ->
        Just (Reach (flags == 1) (fromIntegral hi * 256 + fromIntegral lo))
    _ -> Nothing

decodeReached :: ByteString -> Maybe (Maybe ByteString)
decodeReached bs = case BS.unpack (BS.take 2 bs) of
    [0, 0] | BS.length bs == 2 -> Just Nothing
    [1, n] | n == 4 || n == 16, BS.length bs == 2 + fromIntegral n -> Just (Just (BS.drop 2 bs))
    _ -> Nothing

decodeConnect :: ByteString -> Maybe [ByteString]
decodeConnect bs
    | BS.null bs || BS.length bs > connectMax * ridLen = Nothing
    | BS.length bs `mod` ridLen /= 0 = Nothing
    | otherwise = Just (splitIds bs)

decodePark :: ByteString -> Maybe [ByteString]
decodePark bs = case BS.uncons bs of
    Just (n, ids)
        | validParkCount (fromIntegral n)
        , BS.length ids == fromIntegral n * ridLen -> Just (splitIds ids)
    _ -> Nothing

validParkCount :: Int -> Bool
validParkCount n = n >= parkStep && n <= parkMax && n `mod` parkStep == 0

splitIds :: ByteString -> [ByteString]
splitIds bs
    | BS.null bs = []
    | otherwise = let (h, t) = BS.splitAt ridLen bs in h : splitIds t

-- | The count, then exactly that many entries and nothing after them.
decodeHelpers :: ByteString -> Maybe [HelperEntry]
decodeHelpers bs = case BS.uncons bs of
    Just (n, rest) | fromIntegral n <= helpersMax -> decodeEntries (fromIntegral n) rest
    _ -> Nothing

decodeEntries :: Int -> ByteString -> Maybe [HelperEntry]
decodeEntries 0 bs
    | BS.null bs = Just []
    | otherwise = Nothing
decodeEntries n bs = do
    (e, rest) <- decodeHelper bs
    (e :) <$> decodeEntries (n - 1) rest

decodeHelper :: ByteString -> Maybe (HelperEntry, ByteString)
decodeHelper bs = do
    (len, afterLen) <- BS.uncons bs
    let alen = fromIntegral len :: Int
        need = alen + 2 + 2 * helperKeyLen
        (body, rest) = BS.splitAt need afterLen
    if (alen == 4 || alen == 16) && BS.length body == need
        then (\e -> (e, rest)) <$> helperBody alen body
        else Nothing

-- | An entry after its address length; the body has the exact length.
helperBody :: Int -> ByteString -> Maybe HelperEntry
helperBody alen body
    | port == 0 = Nothing
    | otherwise = Just (HelperEntry addr port relayKey known)
  where
    (addr, afterAddr) = BS.splitAt alen body
    (portBytes, keys) = BS.splitAt 2 afterAddr
    (relayKey, announce) = BS.splitAt helperKeyLen keys
    port = fromIntegral (getBE32 portBytes) :: Word16
    known = if BS.all (== 0) announce then Nothing else Just announce

------------------------------------------------------------------------
-- Protocol version
------------------------------------------------------------------------

-- | The version byte of the client's first message.
protocolVersion :: Word8
protocolVersion = 3

-- | The Noise prologue of relay connections, apart from the DHT's.
relayPrologue :: ByteString
relayPrologue = "UmbraVox_relay_v2"

-- | What a client's first message turned out to be.
data FirstMessage
    = FirstMessage !RelayMsg
    | OtherVersion             -- ^ answer REFUSED version
    | Unreadable
    deriving stock (Eq, Show)

encodeFirstMessage :: RelayMsg -> ByteString
encodeFirstMessage = BS.cons protocolVersion . encodeRelayMsg

decodeFirstMessage :: ByteString -> FirstMessage
decodeFirstMessage bs = case BS.uncons bs of
    Nothing -> Unreadable
    Just (v, rest)
        | v /= protocolVersion -> OtherVersion
        | otherwise -> maybe Unreadable FirstMessage (decodeRelayMsg rest)

getBE32 :: ByteString -> Word32
getBE32 = BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0

be64 :: Word64 -> ByteString
be64 w = BS.pack [fromIntegral (w `shiftR` s) | s <- [56, 48 .. 0]]

------------------------------------------------------------------------
-- Rendezvous ids
------------------------------------------------------------------------

-- | Epoch length of rendezvous ids (the presence epoch).
relayEpochSeconds :: Word64
relayEpochSeconds = 3600

relayEpoch :: Word64 -> Word64
relayEpoch now = now `div` relayEpochSeconds

-- | The rendezvous id of a presence slot at one relay in one epoch:
--
-- > rid = HKDF-Expand(HKDF-Extract("UmbraVox_RelayRid_v1", C),
-- >                   "rid" || relayKey || BE64(epoch), 32)
--
-- Only holders of the slot capability @C@ (the slot's two contacts) and
-- the relay it is shown to know it; it is bound to that relay and epoch
-- and unrelated to the slot's DHT key.  'Nothing' unless @C@ and the relay
-- key are 32 bytes.
deriveRid :: ByteString -> ByteString -> Word64 -> IO (Maybe ByteString)
deriveRid capability relayKey epoch
    | BS.length capability /= 32 || BS.length relayKey /= 32 = pure Nothing
    | otherwise = do
        prk <- HKDFFFI.hkdfSHA256Extract "UmbraVox_RelayRid_v1" capability
        Just <$> HKDFFFI.hkdfSHA256Expand prk ("rid" <> relayKey <> be64 epoch) ridLen

------------------------------------------------------------------------
-- Relay entries
------------------------------------------------------------------------

-- | A relay as a client configures it: address and static key.
data RelayEntry = RelayEntry
    { reHost :: !String
    , rePort :: !Int
    , reKey  :: !ByteString   -- ^ the relay's 32-byte X25519 static key
    } deriving stock (Eq, Show)

-- | Parse @host:port#keyhex@ (64 hex digits); 'Nothing' otherwise.
parseRelayEntry :: String -> Maybe RelayEntry
parseRelayEntry spec = case break (== '#') spec of
    (addr, '#' : hex) | length hex == 64 -> do
        (host, port) <- parseHostPort addr
        key <- decodeHex hex
        if BS.length key == 32 then Just (RelayEntry host port key) else Nothing
    _ -> Nothing

renderRelayEntry :: RelayEntry -> String
renderRelayEntry e = renderHostPort (reHost e) (rePort e) ++ "#" ++ encodeHex (reKey e)

------------------------------------------------------------------------
-- Encrypted channel
------------------------------------------------------------------------

-- | A Noise session over one connection.  Sends are serialised by a lock
-- held across encryption and write, so frames leave in counter order;
-- receives must come from one thread at a time.  The thread that receives
-- is the one that closes ('closeChannel'); any other thread that must end
-- the session calls 'shutdownChannel' (finding 2026-12-19, the live relay:
-- a socket closed under its reader can have its descriptor number reused,
-- and the woken reader then reads the new connection; D5 for UDP).
data Channel = Channel
    { chTransport :: !AnyTransport
    , chState     :: !(MVar NoiseState)
    , chSendLock  :: !(MVar ())
    }

newChannel :: AnyTransport -> NoiseState -> IO Channel
newChannel t ns = do
    st <- newMVar ns
    lock <- newMVar ()
    pure (Channel t st lock)

channelTransport :: Channel -> AnyTransport
channelTransport = chTransport

-- | Send one message; 'False' when the session or the connection failed.
sendMsg :: Channel -> RelayMsg -> IO Bool
sendMsg ch = sendPlain ch . encodeRelayMsg

-- | 'sendMsg' for the client's first message, with the version byte.
sendFirstMsg :: Channel -> RelayMsg -> IO Bool
sendFirstMsg ch = sendPlain ch . encodeFirstMessage

sendPlain :: Channel -> ByteString -> IO Bool
sendPlain ch plain = withMVar (chSendLock ch) $ \() -> do
    mCt <- modifyMVar (chState ch) $ \ns -> pure $ case noiseEncrypt ns plain of
        Nothing -> (ns, Nothing)
        Just (ns', ct) -> (ns', Just ct)
    case mCt of
        Nothing -> pure False
        Just ct -> do
            r <- trySync (sendFrame (chTransport ch) ct)
            pure (either (const False) (const True) r)

-- | Receive one message; 'Nothing' at end of stream or on any frame that
-- fails to decrypt or decode (the caller then closes).
recvMsg :: Channel -> IO (Maybe RelayMsg)
recvMsg ch = (>>= decodeRelayMsg) <$> recvPlain ch

-- | 'recvMsg' for the client's first message; 'Nothing' when no frame
-- arrives that decrypts.
recvFirstMsg :: Channel -> IO (Maybe FirstMessage)
recvFirstMsg ch = fmap decodeFirstMessage <$> recvPlain ch

recvPlain :: Channel -> IO (Maybe ByteString)
recvPlain ch = do
    r <- trySync (recvFrame (chTransport ch))
    case r of
        Right (Just frame) ->
            modifyMVar (chState ch) $ \ns -> pure $ case noiseDecrypt ns frame of
                Nothing -> (ns, Nothing)
                Just (ns', pt) -> (ns', Just pt)
        _ -> pure Nothing

-- | End the session for a thread blocked in 'recvMsg' on this channel in
-- another thread: it sees the end of the stream, and a send in progress
-- fails.  The thread that reads the channel still closes it, once, with
-- 'closeChannel'.
shutdownChannel :: Channel -> IO ()
shutdownChannel ch =
    void (try (anyShutdown (chTransport ch)) :: IO (Either SomeException ()))

-- | Close the session, once, from the thread that reads it, under the send
-- lock.  A send in progress gets 'sendGraceUs' to finish.  After that the
-- peer is taken not to be reading: the connection is shut down, which fails
-- the send and gives the lock back.  The socket is closed on every path, also
-- when this thread is stopped while it waits.
closeChannel :: Channel -> IO ()
closeChannel ch = mask_ $ do
    waited <- try (timeout sendGraceUs (takeMVar (chSendLock ch)))
    case waited of
        Right (Just ()) -> closeHeld
        Right Nothing -> cut
        Left (e :: SomeException) -> cut >> throwIO e
  where
    cut = do
        shutdownChannel ch
        uninterruptibleMask_ (takeMVar (chSendLock ch))
        closeHeld
    closeHeld = void (trySync (anyClose (chTransport ch))) `finally` putMVar (chSendLock ch) ()

sendGraceUs :: Int
sendGraceUs = 1000000

-- | 'try' for failures of the connection only: an asynchronous exception (the
-- thread is being stopped, or a 'System.Timeout.timeout' ran out) goes on.
trySync :: IO a -> IO (Either SomeException a)
trySync act = try act >>= \r -> case r of
    Left e | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
    _ -> pure r
