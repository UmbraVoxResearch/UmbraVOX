-- SPDX-License-Identifier: Apache-2.0
-- | Binary serialization for DHT messages over AnyTransport (M24.3.3).
--
-- Compact wire format with a single type byte prefix followed by
-- message-specific fields.  All multi-byte integers are big-endian.
-- Maximum message size is 4096 bytes.
--
-- Type bytes:
--
-- > 0x01 Ping
-- > 0x02 Pong
-- > 0x03 FindNode
-- > 0x04 FindNodeReply
-- > 0x05 Store
-- > 0x06 FindValue
-- > 0x07 FindValueReply
-- > 0x08 SampleNodes       (node exchange, NODE-EXCHANGE.md section 3)
-- > 0x09 SampleNodesReply  (at most 'maxSampleNodes' nodes)
-- > 0x0A ObservedAddr      (WF-08: the address the responder sees the requester at)
-- > 0x0B ObservedAddrReply (NodeId + addrLen(1) + addr; NODE-EXCHANGE.md section 3)
-- > 0x0C StemStore         (NodeId + key + value + hops(1); NODE-EXCHANGE.md section 4)
-- > 0x0D ListRelays        (NodeId; the relay announcements this node keeps, N1)
-- > 0x0F StemCheck         (NodeId + token(16) + key + hops(1); NODE-EXCHANGE.md section 4)
-- > 0x10 StemCheckReply    (NodeId + token(16) + status(1) + record; status 0 pending,
-- >                         1 found, 2 missing; the record is empty unless found)
-- > 0x11 AnnounceSelf      (NodeId + port(2); D22-06)
-- > 0x12 AnnounceSelfReply (NodeId + status(1): 1 listed, 2 unreachable, 3 refused)
-- > 0x0E ListRelaysReply   (NodeId + count(1) + [len(2) + raw record]; at most
--                          'maxRelayReply' records of at most 'recordMaxSize' bytes)
--
-- See: attic/doc/DHT-NETWORK-PLAN.md section 1.3
module UmbraVox.Network.DHT.RPC
    ( encodeDHTMessage
    , decodeDHTMessage
    , maxDHTMessageSize
      -- * The address of an 'ObservedAddrReply' (WF-08)
    , observedAddrV4
    , observedAddrV6
    , encodeObservedAddr
    , decodeObservedAddr
    ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Word (Word64, Word8)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

import UmbraVox.Network.DHT.Record (recordMaxSize)
import UmbraVox.Network.DHT.RelayAnnounce (maxRelayReply)
import UmbraVox.Network.DHT.Types
    ( AnnounceAnswer(..), CheckAnswer(..), DHTMessage(..), DHTNode(..), NodeId(..), checkTokenLen, maxCheckHops
    , maxSampleNodes, maxStemHops )

------------------------------------------------------------------------
-- Constants
------------------------------------------------------------------------

-- | Maximum DHT message size in bytes.
maxDHTMessageSize :: Int
maxDHTMessageSize = 4096

-- | The family byte of an IPv4 address in an 'ObservedAddrReply'.
observedAddrV4 :: Word8
observedAddrV4 = 0x04

-- | The family byte of an IPv6 address in an 'ObservedAddrReply'.
observedAddrV6 :: Word8
observedAddrV6 = 0x06

-- | The address an 'ObservedAddrReply' carries: @family(1) || raw bytes@,
-- 4 bytes for IPv4 ('observedAddrV4') and 16 for IPv6 ('observedAddrV6').
-- Nothing else is a valid address: no name is ever resolved from a peer's
-- answer, and no port travels (the responder sees a NAT's mapped port,
-- which is not the requester's listen port).
encodeObservedAddr :: Word8 -> ByteString -> ByteString
encodeObservedAddr family raw = BS.cons family raw

-- | 'encodeObservedAddr' backwards: the family byte must be one of the two
-- known ones and the raw part exactly its length.
decodeObservedAddr :: ByteString -> Maybe (Word8, ByteString)
decodeObservedAddr bs
    | BS.null bs = Nothing
    | otherwise =
        let family = BS.head bs
            raw = BS.tail bs
            len = case family of
                f | f == observedAddrV4 -> 4
                  | f == observedAddrV6 -> 16
                  | otherwise -> -1
        in if BS.length raw == len then Just (family, raw) else Nothing

------------------------------------------------------------------------
-- Encoding
------------------------------------------------------------------------

-- | Encode a DHT message to compact binary format.
--
-- Returns a 'ByteString' suitable for transmission over an encrypted
-- transport channel.  The caller is responsible for length-prefixing
-- if the transport requires it.
encodeDHTMessage :: DHTMessage -> ByteString
encodeDHTMessage msg = case msg of
    Ping sender ->
        BS.singleton 0x01 <> encodeNodeId sender

    Pong sender ->
        BS.singleton 0x02 <> encodeNodeId sender

    FindNode sender target ->
        BS.singleton 0x03 <> encodeNodeId sender <> encodeNodeId target

    FindNodeReply sender nodes ->
        BS.singleton 0x04 <> encodeNodeId sender <> encodeNodeList nodes

    Store sender key value ->
        BS.singleton 0x05 <> encodeNodeId sender
            <> encodeBytes key <> encodeBytes value

    FindValue sender key ->
        BS.singleton 0x06 <> encodeNodeId sender <> encodeBytes key

    FindValueReply sender result ->
        BS.singleton 0x07 <> encodeNodeId sender <> case result of
            Left nodes -> BS.singleton 0x00 <> encodeNodeList nodes
            Right val  -> BS.singleton 0x01 <> encodeBytes val

    SampleNodes sender ->
        BS.singleton 0x08 <> encodeNodeId sender

    SampleNodesReply sender nodes ->
        BS.singleton 0x09 <> encodeNodeId sender <> encodeNodeList (take maxSampleNodes nodes)

    ObservedAddr sender ->
        BS.singleton 0x0A <> encodeNodeId sender

    ObservedAddrReply sender addr ->
        BS.singleton 0x0B <> encodeNodeId sender
            <> BS.singleton (fromIntegral (BS.length addr)) <> addr

    StemStore sender key value hops ->
        BS.singleton 0x0C <> encodeNodeId sender
            <> encodeBytes key <> encodeBytes value <> BS.singleton (fromIntegral hops)

    StemCheck sender token key hops ->
        BS.singleton 0x0F <> encodeNodeId sender <> token
            <> encodeBytes key <> BS.singleton (fromIntegral hops)

    StemCheckReply sender token answer ->
        BS.singleton 0x10 <> encodeNodeId sender <> token <> case answer of
            CheckPending -> BS.singleton 0 <> encodeBytes BS.empty
            CheckFound record -> BS.singleton 1 <> encodeBytes record
            CheckMissing -> BS.singleton 2 <> encodeBytes BS.empty

    AnnounceSelf sender port ->
        BS.singleton 0x11 <> encodeNodeId sender <> putBE16 port
    AnnounceSelfReply sender answer ->
        BS.singleton 0x12 <> encodeNodeId sender <> BS.singleton (case answer of
            AnnounceListed -> 1
            AnnounceUnreachable -> 2
            AnnounceRefused -> 3)
    ListRelays sender ->
        BS.singleton 0x0D <> encodeNodeId sender

    ListRelaysReply sender records ->
        BS.singleton 0x0E <> encodeNodeId sender
            <> BS.singleton (fromIntegral (length kept))
            <> BS.concat [putBE16 (BS.length r) <> r | r <- kept]
      where kept = take maxRelayReply records

------------------------------------------------------------------------
-- Decoding
------------------------------------------------------------------------

-- | Decode a DHT message from compact binary format.
--
-- Returns 'Nothing' if the input is malformed, truncated, or exceeds
-- the maximum message size ('maxDHTMessageSize').
decodeDHTMessage :: ByteString -> Maybe DHTMessage
decodeDHTMessage bs
    | BS.null bs                          = Nothing
    | BS.length bs > maxDHTMessageSize    = Nothing
    | otherwise = case BS.index bs 0 of
        0x11 -> decodeAnnounceSelf (BS.drop 1 bs)
        0x12 -> decodeAnnounceSelfReply (BS.drop 1 bs)
        0x01 -> decodePing (BS.drop 1 bs)
        0x02 -> decodePong (BS.drop 1 bs)
        0x03 -> decodeFindNode (BS.drop 1 bs)
        0x04 -> decodeFindNodeReply (BS.drop 1 bs)
        0x05 -> decodeStore (BS.drop 1 bs)
        0x06 -> decodeFindValue (BS.drop 1 bs)
        0x07 -> decodeFindValueReply (BS.drop 1 bs)
        0x08 -> decodeSampleNodes (BS.drop 1 bs)
        0x09 -> decodeSampleNodesReply (BS.drop 1 bs)
        0x0A -> decodeObservedAddrMsg (BS.drop 1 bs)
        0x0B -> decodeObservedAddrReply (BS.drop 1 bs)
        0x0C -> decodeStemStore (BS.drop 1 bs)
        0x0D -> decodeListRelays (BS.drop 1 bs)
        0x0E -> decodeListRelaysReply (BS.drop 1 bs)
        0x0F -> decodeStemCheck (BS.drop 1 bs)
        0x10 -> decodeStemCheckReply (BS.drop 1 bs)
        _    -> Nothing

-- | Decode ListRelays: NodeId(32).
decodeListRelays :: ByteString -> Maybe DHTMessage
decodeListRelays bs = do
    (sender, rest) <- takeNodeId bs
    guardEmpty rest
    Just (ListRelays sender)

-- | Decode ListRelaysReply: NodeId(32) + count(1) + records, at most
-- 'maxRelayReply' of at most 'recordMaxSize' bytes each (a longer count is
-- refused before anything is read); trailing bytes do not decode.
decodeListRelaysReply :: ByteString -> Maybe DHTMessage
decodeListRelaysReply bs = do
    (sender, rest) <- takeNodeId bs
    (countB, r1) <- BS.uncons rest
    let count = fromIntegral countB :: Int
    if count > maxRelayReply then Nothing else do
        (records, r2) <- takeRecords count r1 []
        guardEmpty r2
        Just (ListRelaysReply sender records)

takeRecords :: Int -> ByteString -> [ByteString] -> Maybe ([ByteString], ByteString)
takeRecords 0 rest acc = Just (reverse acc, rest)
takeRecords n rest acc = do
    len <- getBE16Safe rest 0
    if len > recordMaxSize || BS.length rest < 2 + len
        then Nothing
        else takeRecords (n - 1) (BS.drop (2 + len) rest) (BS.take len (BS.drop 2 rest) : acc)

-- | Decode StemStore: NodeId(32) + key + value + hops(1).  A hop count
-- past 'maxStemHops' and trailing bytes do not decode.
decodeStemStore :: ByteString -> Maybe DHTMessage
decodeStemStore bs = do
    (sender, rest1) <- takeNodeId bs
    (key, rest2)    <- takeBytes rest1
    (value, rest3)  <- takeBytes rest2
    (hopsB, rest4)  <- BS.uncons rest3
    guardEmpty rest4
    let hops = fromIntegral hopsB :: Int
    if hops > maxStemHops then Nothing else Just (StemStore sender key value hops)

-- | Decode StemCheck: NodeId(32) + token(16) + key + hops(1).
decodeStemCheck :: ByteString -> Maybe DHTMessage
decodeStemCheck bs = do
    (sender, rest1) <- takeNodeId bs
    (token, rest2)  <- takeToken rest1
    (key, rest3)    <- takeBytes rest2
    (hopsB, rest4)  <- BS.uncons rest3
    guardEmpty rest4
    let hops = fromIntegral hopsB :: Int
    if hops > maxCheckHops then Nothing else Just (StemCheck sender token key hops)

-- | Decode StemCheckReply: NodeId(32) + token(16) + status(1) + record.
decodeStemCheckReply :: ByteString -> Maybe DHTMessage
decodeStemCheckReply bs = do
    (sender, rest1) <- takeNodeId bs
    (token, rest2)  <- takeToken rest1
    (status, rest3) <- BS.uncons rest2
    (record, rest4) <- takeBytes rest3
    guardEmpty rest4
    let size = BS.length record
    answer <- case status of
        0 | size == 0 -> Just CheckPending
        1 | size > 0 && size <= recordMaxSize -> Just (CheckFound record)
        2 | size == 0 -> Just CheckMissing
        _ -> Nothing
    Just (StemCheckReply sender token answer)

takeToken :: ByteString -> Maybe (ByteString, ByteString)
takeToken bs
    | BS.length bs < checkTokenLen = Nothing
    | otherwise = Just (BS.splitAt checkTokenLen bs)

-- | Decode AnnounceSelf: NodeId(32) + port(2).
decodeAnnounceSelf :: ByteString -> Maybe DHTMessage
decodeAnnounceSelf bs = do
    (sender, rest) <- takeNodeId bs
    port <- getBE16Safe rest 0
    guardEmpty (BS.drop 2 rest)
    Just (AnnounceSelf sender port)

-- | Decode AnnounceSelfReply: NodeId(32) + status(1).
decodeAnnounceSelfReply :: ByteString -> Maybe DHTMessage
decodeAnnounceSelfReply bs = do
    (sender, rest1) <- takeNodeId bs
    (status, rest2) <- BS.uncons rest1
    guardEmpty rest2
    answer <- case status of
        1 -> Just AnnounceListed
        2 -> Just AnnounceUnreachable
        3 -> Just AnnounceRefused
        _ -> Nothing
    Just (AnnounceSelfReply sender answer)

-- | Decode SampleNodes: NodeId(32).
decodeSampleNodes :: ByteString -> Maybe DHTMessage
decodeSampleNodes bs = do
    (sender, rest) <- takeNodeId bs
    guardEmpty rest
    Just (SampleNodes sender)

-- | Decode ObservedAddr: NodeId(32).
decodeObservedAddrMsg :: ByteString -> Maybe DHTMessage
decodeObservedAddrMsg bs = do
    (sender, rest) <- takeNodeId bs
    guardEmpty rest
    Just (ObservedAddr sender)

-- | Decode ObservedAddrReply: NodeId(32) + len(1) + addr, the addr exactly
-- as long as the length byte says (at most 255) and a well-formed observed
-- address; trailing bytes are refused.
decodeObservedAddrReply :: ByteString -> Maybe DHTMessage
decodeObservedAddrReply bs = do
    (sender, rest1) <- takeNodeId bs
    (lenB, rest2) <- BS.uncons rest1
    let len = fromIntegral lenB :: Int
        addr = BS.take len rest2
    guardEmpty (BS.drop len rest2)
    _ <- decodeObservedAddr addr
    Just (ObservedAddrReply sender addr)

-- | Decode SampleNodesReply: NodeId(32) + [DHTNode], at most
-- 'maxSampleNodes' nodes (a longer list is refused before it is read).
decodeSampleNodesReply :: ByteString -> Maybe DHTMessage
decodeSampleNodesReply bs = do
    (sender, rest1) <- takeNodeId bs
    count <- getBE16Safe rest1 0
    if count > maxSampleNodes
        then Nothing
        else do
            (nodes, rest2) <- takeNodeList rest1
            guardEmpty rest2
            Just (SampleNodesReply sender nodes)

-- | Decode Ping: NodeId(32).
decodePing :: ByteString -> Maybe DHTMessage
decodePing bs = do
    (sender, rest) <- takeNodeId bs
    guardEmpty rest
    Just (Ping sender)

-- | Decode Pong: NodeId(32).
decodePong :: ByteString -> Maybe DHTMessage
decodePong bs = do
    (sender, rest) <- takeNodeId bs
    guardEmpty rest
    Just (Pong sender)

-- | Decode FindNode: NodeId(32) + NodeId(32).
decodeFindNode :: ByteString -> Maybe DHTMessage
decodeFindNode bs = do
    (sender, rest1) <- takeNodeId bs
    (target, rest2) <- takeNodeId rest1
    guardEmpty rest2
    Just (FindNode sender target)

-- | Decode FindNodeReply: NodeId(32) + [DHTNode].
decodeFindNodeReply :: ByteString -> Maybe DHTMessage
decodeFindNodeReply bs = do
    (sender, rest1) <- takeNodeId bs
    (nodes, rest2) <- takeNodeList rest1
    guardEmpty rest2
    Just (FindNodeReply sender nodes)

-- | Decode Store: NodeId(32) + ByteString + ByteString.
decodeStore :: ByteString -> Maybe DHTMessage
decodeStore bs = do
    (sender, rest1) <- takeNodeId bs
    (key, rest2)    <- takeBytes rest1
    (value, rest3)  <- takeBytes rest2
    guardEmpty rest3
    Just (Store sender key value)

-- | Decode FindValue: NodeId(32) + ByteString.
decodeFindValue :: ByteString -> Maybe DHTMessage
decodeFindValue bs = do
    (sender, rest1) <- takeNodeId bs
    (key, rest2)    <- takeBytes rest1
    guardEmpty rest2
    Just (FindValue sender key)

-- | Decode FindValueReply: NodeId(32) + tag(1) + (nodes | value).
decodeFindValueReply :: ByteString -> Maybe DHTMessage
decodeFindValueReply bs = do
    (sender, rest1) <- takeNodeId bs
    if BS.length rest1 < 1
        then Nothing
        else case BS.index rest1 0 of
            0x00 -> do
                (nodes, rest2) <- takeNodeList (BS.drop 1 rest1)
                guardEmpty rest2
                Just (FindValueReply sender (Left nodes))
            0x01 -> do
                (val, rest2) <- takeBytes (BS.drop 1 rest1)
                guardEmpty rest2
                Just (FindValueReply sender (Right val))
            _    -> Nothing

------------------------------------------------------------------------
-- Primitive codecs
------------------------------------------------------------------------

-- | Encode a NodeId as raw 32 bytes, padded or truncated.
encodeNodeId :: NodeId -> ByteString
encodeNodeId (NodeId raw) = padOrTrunc 32 raw

-- | Try to read a 32-byte NodeId from the front of the buffer.
takeNodeId :: ByteString -> Maybe (NodeId, ByteString)
takeNodeId bs
    | BS.length bs < 32 = Nothing
    | otherwise = Just (NodeId (BS.take 32 bs), BS.drop 32 bs)

-- | Encode a length-prefixed ByteString: len(4) + bytes.
encodeBytes :: ByteString -> ByteString
encodeBytes val =
    putBE32 (BS.length val) <> val

-- | Decode a length-prefixed ByteString: len(4) + bytes.
takeBytes :: ByteString -> Maybe (ByteString, ByteString)
takeBytes bs
    | BS.length bs < 4 = Nothing
    | otherwise = do
        len <- getBE32Safe bs 0
        if BS.length bs < 4 + len
           then Nothing
           else Just (BS.take len (BS.drop 4 bs), BS.drop (4 + len) bs)

-- | Encode a DHTNode.
--
-- Wire format: NodeId(32) + publicKey(32) + addressLen(2) + address(N)
--            + lastSeen(8) + rttFlag(1) + rtt(4 if flag=1)
--
-- The public key is the node's static Noise key; an unknown key is
-- encoded as 32 zero bytes (a real key is never all-zero).  Receivers
-- verify @SHA-256(publicKey) == NodeId@ before trusting the record.
encodeDHTNode :: DHTNode -> ByteString
encodeDHTNode node =
    let !addrBytes = BC.pack (dhtAddress node)
        !addrLen   = BS.length addrBytes
        !pubKey    = if BS.length (dhtPublicKey node) == 32
                        then dhtPublicKey node
                        else BS.replicate 32 0
    in  encodeNodeId (dhtNodeId node)
        <> pubKey
        <> putBE16 addrLen
        <> addrBytes
        <> putBE64 (dhtLastSeen node)
        <> case dhtRTT node of
               Nothing  -> BS.singleton 0x00
               Just rtt -> BS.singleton 0x01 <> putBE32 rtt

-- | Decode a DHTNode from the front of the buffer.
takeDHTNode :: ByteString -> Maybe (DHTNode, ByteString)
takeDHTNode bs = do
    (nid, rest0)  <- takeNodeId bs
    if BS.length rest0 < 32
        then Nothing
        else do
            let !pkRaw   = BS.take 32 rest0
                !pubKey  = if BS.all (== 0x00) pkRaw then BS.empty else pkRaw
                !rest1   = BS.drop 32 rest0
            addrLen       <- getBE16Safe rest1 0
            let !needed = 2 + addrLen + 8 + 1  -- addrLen field + addr + lastSeen + rttFlag
            if BS.length rest1 < needed
                then Nothing
                else do
                    let !addr     = BC.unpack (BS.take addrLen (BS.drop 2 rest1))
                        !tsOff    = 2 + addrLen
                        !lastSeen = getBE64W rest1 tsOff
                        !flagOff  = tsOff + 8
                        !flag     = BS.index rest1 flagOff
                    case flag of
                        0x00 ->
                            let !rest = BS.drop (flagOff + 1) rest1
                                !node = DHTNode nid pubKey addr lastSeen Nothing
                            in Just (node, rest)
                        0x01 ->
                            if BS.length rest1 < flagOff + 1 + 4
                                then Nothing
                                else do
                                    rtt <- getBE32Safe rest1 (flagOff + 1)
                                    let !rest = BS.drop (flagOff + 5) rest1
                                        !node = DHTNode nid pubKey addr lastSeen (Just rtt)
                                    Just (node, rest)
                        _ -> Nothing

-- | Encode a list of DHTNodes: count(2) + entries.
encodeNodeList :: [DHTNode] -> ByteString
encodeNodeList nodes =
    putBE16 (length nodes) <> BS.concat (map encodeDHTNode nodes)

-- | Decode a list of DHTNodes: count(2) + entries.
takeNodeList :: ByteString -> Maybe ([DHTNode], ByteString)
takeNodeList bs = do
    count <- getBE16Safe bs 0
    go count (BS.drop 2 bs) []
  where
    go 0 rest acc = Just (reverse acc, rest)
    go n rest acc = do
        (node, rest') <- takeDHTNode rest
        go (n - 1) rest' (node : acc)

-- | Guard that the remaining buffer is empty.
guardEmpty :: ByteString -> Maybe ()
guardEmpty bs
    | BS.null bs = Just ()
    | otherwise  = Nothing

------------------------------------------------------------------------
-- Big-endian integer helpers
------------------------------------------------------------------------

-- | Encode an 'Int' as 2 big-endian bytes.
putBE16 :: Int -> ByteString
putBE16 v = BS.pack
    [ fromIntegral ((v `shiftR` 8) .&. 0xFF)
    , fromIntegral (v .&. 0xFF)
    ]

-- | Decode 2 big-endian bytes at the given offset.
-- Returns 'Nothing' if the buffer is too short.
getBE16Safe :: ByteString -> Int -> Maybe Int
getBE16Safe bs off
    | off < 0 || off + 2 > BS.length bs = Nothing
    | otherwise = Just $
        fromIntegral (BS.index bs off) `shiftL` 8
        .|. fromIntegral (BS.index bs (off + 1))

-- | Encode an 'Int' as 4 big-endian bytes.
putBE32 :: Int -> ByteString
putBE32 v = BS.pack
    [ fromIntegral ((v `shiftR` 24) .&. 0xFF)
    , fromIntegral ((v `shiftR` 16) .&. 0xFF)
    , fromIntegral ((v `shiftR`  8) .&. 0xFF)
    , fromIntegral (v .&. 0xFF)
    ]

-- | Decode 4 big-endian bytes at the given offset.
-- Returns 'Nothing' if the buffer is too short.
getBE32Safe :: ByteString -> Int -> Maybe Int
getBE32Safe bs off
    | off < 0 || off + 4 > BS.length bs = Nothing
    | otherwise = Just $
        fromIntegral (BS.index bs off) `shiftL` 24
        .|. fromIntegral (BS.index bs (off + 1)) `shiftL` 16
        .|. fromIntegral (BS.index bs (off + 2)) `shiftL` 8
        .|. fromIntegral (BS.index bs (off + 3))

-- | Encode a 'Word64' as 8 big-endian bytes.
putBE64 :: Word64 -> ByteString
putBE64 w = BS.pack
    [ fromIntegral (w `shiftR` 56), fromIntegral (w `shiftR` 48)
    , fromIntegral (w `shiftR` 40), fromIntegral (w `shiftR` 32)
    , fromIntegral (w `shiftR` 24), fromIntegral (w `shiftR` 16)
    , fromIntegral (w `shiftR`  8), fromIntegral w
    ]

-- | Decode 8 big-endian bytes at the given offset to 'Word64'.
-- Returns 0 if the buffer is too short.
getBE64W :: ByteString -> Int -> Word64
getBE64W bs off
    | off < 0 || off + 8 > BS.length bs = 0
    | otherwise =
        (fromIntegral (BS.index bs off)       `shiftL` 56) .|.
        (fromIntegral (BS.index bs (off + 1)) `shiftL` 48) .|.
        (fromIntegral (BS.index bs (off + 2)) `shiftL` 40) .|.
        (fromIntegral (BS.index bs (off + 3)) `shiftL` 32) .|.
        (fromIntegral (BS.index bs (off + 4)) `shiftL` 24) .|.
        (fromIntegral (BS.index bs (off + 5)) `shiftL` 16) .|.
        (fromIntegral (BS.index bs (off + 6)) `shiftL`  8) .|.
         fromIntegral (BS.index bs (off + 7))

-- | Pad or truncate a 'ByteString' to exactly @n@ bytes.
padOrTrunc :: Int -> ByteString -> ByteString
padOrTrunc n bs
    | BS.length bs >= n = BS.take n bs
    | otherwise         = bs <> BS.replicate (n - BS.length bs) 0
