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
-- > RESERVE   0x01 || rid(32)          park this connection under rid
-- > CONNECT   0x02 || rid(32)          join the connection parked under rid
-- > RESERVED  0x81 || BE32 seconds     the reservation holds this long
-- > CONNECTED 0x82                     joined: the circuit is open
-- > INCOMING  0x83                     (to the parked side) joined
-- > REFUSED   0x8F || reason(1)        then the relay closes
-- > PUBLISH   0x03 || record           publish this signed record for me
-- > PUBLISHED 0x84                     handed to the relay's stem
-- > DATA      0x10 || bytes            circuit data, forwarded as is
--
-- The relay forwards DATA between the two sides of a circuit; what they send
-- is the end-to-end chat handshake and session, which the relay cannot read.
module UmbraVox.Network.LiveRelay.Protocol
    ( -- * Messages
      RelayMsg(..)
    , RefuseReason(..)
    , encodeRelayMsg
    , decodeRelayMsg
    , ridLen
    , maxDataChunk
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
    , channelPeerKey
    , sendMsg
    , recvMsg
    , shutdownChannel
    , closeChannel
    , trySync
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (void)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word32, Word64)

import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Network.DHT.Service (decodeHex, encodeHex, parseHostPort)
import UmbraVox.Protocol.Encoding (renderHostPort)
import UmbraVox.Network.DHT.Record (recordMaxSize)
import UmbraVox.Network.DHT.Transport (recvFrame, sendFrame)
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
    deriving stock (Eq, Show, Enum, Bounded)

-- | One relay protocol message.
data RelayMsg
    = Reserve !ByteString
    | Connect !ByteString
    | Reserved !Word32
    | Connected
    | Incoming
    | Publish !ByteString   -- ^ one encoded record ('SignedRecord')
    | Published
    | Refused !RefuseReason
    | Data !ByteString
    deriving stock (Eq, Show)

-- | Length of a rendezvous id.
ridLen :: Int
ridLen = 32

-- | Largest DATA payload in one frame; larger writes are split.
maxDataChunk :: Int
maxDataChunk = 16384

encodeRelayMsg :: RelayMsg -> ByteString
encodeRelayMsg m = case m of
    Reserve rid  -> BS.cons 0x01 rid
    Connect rid  -> BS.cons 0x02 rid
    Reserved s   -> BS.cons 0x81 (be32 s)
    Connected    -> BS.singleton 0x82
    Incoming     -> BS.singleton 0x83
    Publish r    -> BS.cons 0x03 r
    Published    -> BS.singleton 0x84
    Refused r    -> BS.pack [0x8F, fromIntegral (fromEnum r)]
    Data bytes   -> BS.cons 0x10 bytes

-- | Strict decoder: exact lengths, known tags and reasons, non-empty DATA
-- no larger than 'maxDataChunk'.
decodeRelayMsg :: ByteString -> Maybe RelayMsg
decodeRelayMsg bs = case BS.uncons bs of
    Nothing -> Nothing
    Just (tag, rest) -> case tag of
        0x01 | BS.length rest == ridLen -> Just (Reserve rest)
        0x02 | BS.length rest == ridLen -> Just (Connect rest)
        0x03 | not (BS.null rest) && BS.length rest <= recordMaxSize -> Just (Publish rest)
        0x84 | BS.null rest -> Just Published
        0x81 | BS.length rest == 4 -> Just (Reserved (getBE32 rest))
        0x82 | BS.null rest -> Just Connected
        0x83 | BS.null rest -> Just Incoming
        0x8F | BS.length rest == 1
             , let r = fromIntegral (BS.head rest) :: Int
             , r <= fromEnum (maxBound :: RefuseReason) -> Just (Refused (toEnum r))
        0x10 | not (BS.null rest) && BS.length rest <= maxDataChunk -> Just (Data rest)
        _ -> Nothing

be32 :: Word32 -> ByteString
be32 w = BS.pack [fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0]]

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
    , chPeerKey   :: !ByteString
    }

newChannel :: AnyTransport -> NoiseState -> ByteString -> IO Channel
newChannel t ns peer = do
    st <- newMVar ns
    lock <- newMVar ()
    pure (Channel t st lock peer)

channelTransport :: Channel -> AnyTransport
channelTransport = chTransport

-- | The peer's handshake-authenticated static key.
channelPeerKey :: Channel -> ByteString
channelPeerKey = chPeerKey

-- | Send one message; 'False' when the session or the connection failed.
sendMsg :: Channel -> RelayMsg -> IO Bool
sendMsg ch msg = withMVar (chSendLock ch) $ \() -> do
    mCt <- modifyMVar (chState ch) $ \ns -> pure $ case noiseEncrypt ns (encodeRelayMsg msg) of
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
recvMsg ch = do
    r <- trySync (recvFrame (chTransport ch))
    case r of
        Right (Just frame) -> do
            mPt <- modifyMVar (chState ch) $ \ns -> pure $ case noiseDecrypt ns frame of
                Nothing -> (ns, Nothing)
                Just (ns', pt) -> (ns', Just pt)
            pure (mPt >>= decodeRelayMsg)
        _ -> pure Nothing

-- | End the session for a thread blocked in 'recvMsg' on this channel in
-- another thread: it sees the end of the stream, and a send in progress
-- fails.  The thread that reads the channel still closes it, once, with
-- 'closeChannel'.
shutdownChannel :: Channel -> IO ()
shutdownChannel ch =
    void (try (anyShutdown (chTransport ch)) :: IO (Either SomeException ()))

-- | Close the session, once, from the thread that reads it: under the send
-- lock, so a send in progress from another thread has ended before the
-- socket goes (one that starts later finds the socket closed and fails).
closeChannel :: Channel -> IO ()
closeChannel ch = withMVar (chSendLock ch) $ \() ->
    void (try (anyClose (chTransport ch)) :: IO (Either SomeException ()))

-- | 'try' for failures of the connection only: an asynchronous exception (the
-- thread is being stopped, or a 'System.Timeout.timeout' ran out) goes on.
trySync :: IO a -> IO (Either SomeException a)
trySync act = try act >>= \r -> case r of
    Left e | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
    _ -> pure r
