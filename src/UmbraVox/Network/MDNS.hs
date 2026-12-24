-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Standards-conformant mDNS/DNS-SD LAN discovery (MVP-NET-01).
--
-- This module replaces the earlier custom text payload that was sent to the
-- reserved mDNS port.  Announcements and queries are now real DNS messages
-- (RFC 1035 wire format) carrying DNS-SD records (RFC 6763) over multicast
-- DNS (RFC 6762):
--
--   * @PTR _umbravox._tcp.local -> <instance>._umbravox._tcp.local@
--   * @SRV <instance>._umbravox._tcp.local -> port, target@
--   * @TXT <instance>._umbravox._tcp.local -> "id=<ephemeral-id>"@
--
-- Privacy: the TXT @id@ is random for each start of discovery (D22-39); no
-- identity key, fingerprint or display name is broadcast.  Discovery is only a source of untrusted
-- endpoint hints; it never auto-connects or promotes a candidate to a
-- trusted contact.
--
-- The parser is strict and bounded: packet size, record counts, name length,
-- compression-pointer jumps, label length, TXT keys, port range and instance
-- consistency are all enforced.  Duplicate or ambiguous records are
-- rejected.
module UmbraVox.Network.MDNS
    ( MDNSPeer(..)
    , startMDNS
    , stopMDNS
    , newNearbyIdent
    , getDiscoveredPeers
      -- * Internal (exported for testing)
    , parseAnnouncement
    , safeReadPort
    , addrToIP
    , buildAnnouncement
    , buildAnnouncementWithName
    , deriveEphemeralId
    , isSelfAnnouncement
    , updatePeerList
    , prunePeers
      -- * DNS wire helpers (exported for tests)
    , mdnsMaxPacket
    , mdnsMaxPeers
    , mdnsQuery
    , encodeName
    , parseNameAt
    , encodeTXT
    , decodeTXT
    , encodeSRV
    , decodeSRV
    ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar, modifyMVar_)
import Control.Exception
    (AsyncException, SomeException, bracket, bracketOnError, catch, finally, fromException, throwIO)
import Control.Monad (forever)
import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (intToDigit)
import Data.List (sortOn)
import Data.Word (Word16, Word32)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (pokeByteOff)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.Socket as NS
import Network.Socket (tupleToHostAddress)
import qualified Network.Socket.ByteString as NSB
import System.IO (hPutStrLn, stderr)

import UmbraVox.App.Defaults (mdnsAnnounceIntervalUs, mdnsPeerEvictionSeconds)
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.LocalNet (NetInfo(..), hostToNumber, inSubnet, numberToHost)

------------------------------------------------------------------------
-- Types and constants
------------------------------------------------------------------------

-- | A peer discovered via mDNS on the local network.
data MDNSPeer = MDNSPeer
    { mdnsPubkey   :: !ByteString     -- ^ 32-byte ephemeral instance id
    , mdnsName     :: !(Maybe String) -- ^ ephemeral service instance label
    , mdnsIP       :: !String         -- ^ IPv4 address from the packet source
    , mdnsPort     :: !Int            -- ^ TCP listening port
    , mdnsLastSeen :: !Int            -- ^ POSIX timestamp of last announcement
    } deriving stock (Show, Eq)

-- | Standard mDNS port.
mdnsPort_ :: Int
mdnsPort_ = 5353

-- | Maximum accepted mDNS packet size (classic Ethernet MTU).
mdnsMaxPacket :: Int
mdnsMaxPacket = 1500

-- | Maximum peers retained in the bounded cache.
mdnsMaxPeers :: Int
mdnsMaxPeers = 64

-- | Service name for UmbraVOX discovery.
serviceName :: ByteString
serviceName = "_umbravox._tcp.local"

-- | Announcement interval in microseconds.
announceIntervalUs :: Int
announceIntervalUs = mdnsAnnounceIntervalUs

-- | Seconds before a peer is evicted from the peer list.
peerEvictionSeconds :: Int
peerEvictionSeconds = mdnsPeerEvictionSeconds

-- | The derivation of 'newNearbyIdent':
--
-- > ephemeralId = HKDF-SHA-512(salt=nonce, ikm=secret,
-- >                            info="UmbraVox_mDNS_v1", len=32)
deriveEphemeralId :: ByteString -> ByteString -> IO ByteString
deriveEphemeralId identityKey bootNonce =
    HKDFFFI.hkdf bootNonce identityKey "UmbraVox_mDNS_v1" 32

------------------------------------------------------------------------
-- FFI for setsockopt (IP_ADD_MEMBERSHIP)
------------------------------------------------------------------------

foreign import ccall unsafe "setsockopt"
    c_setsockopt :: CInt -> CInt -> CInt -> Ptr () -> CInt -> IO CInt

ipprotoIP :: CInt
ipprotoIP = 0

#if defined(darwin_HOST_OS) || defined(freebsd_HOST_OS) || defined(openbsd_HOST_OS) || defined(netbsd_HOST_OS)
ipAddMembership :: CInt
ipAddMembership = 12
#elif defined(solaris2_HOST_OS)
ipAddMembership :: CInt
ipAddMembership = 19
#else
ipAddMembership :: CInt
ipAddMembership = 35
#endif

#if defined(darwin_HOST_OS) || defined(freebsd_HOST_OS) || defined(openbsd_HOST_OS) || defined(netbsd_HOST_OS)
ipMulticastIf :: CInt
ipMulticastIf = 9
#elif defined(solaris2_HOST_OS)
ipMulticastIf :: CInt
ipMulticastIf = 16
#else
ipMulticastIf :: CInt
ipMulticastIf = 32
#endif

#if defined(linux_HOST_OS)
ipMulticastAll :: CInt
ipMulticastAll = 49
#endif

#if defined(darwin_HOST_OS) || defined(freebsd_HOST_OS) || defined(openbsd_HOST_OS) || defined(netbsd_HOST_OS)
ipMulticastLoop :: CInt
ipMulticastLoop = 11
#elif defined(solaris2_HOST_OS)
ipMulticastLoop :: CInt
ipMulticastLoop = 18
#else
ipMulticastLoop :: CInt
ipMulticastLoop = 34
#endif

------------------------------------------------------------------------
-- Public API
------------------------------------------------------------------------

-- | Start mDNS discovery.
--
-- Spawns a background thread that announces our service periodically and
-- listens for peer announcements.  Discovery never auto-connects; callers
-- consume 'getDiscoveredPeers' and perform their own consent checks.
-- It sends, joins and listens on the interface of the given network only,
-- and takes announcements only from its subnet (L22-17); a socket that
-- cannot be set up so throws.  It announces the given ID ('newNearbyIdent') and the port, nothing else.
startMDNS :: NetInfo -> Int -> ByteString -> IO (MVar [MDNSPeer], ThreadId)
startMDNS net ourPort ephemeralId = do
    peersRef <- newMVar []
    sock <- openMulticastSocket net
    tid <- forkIO (runMDNS net sock ourPort ephemeralId peersRef)
    pure (peersRef, tid)

-- | A random ID for one start of discovery (D22-39): made from fresh
-- randomness only, so it names no identity and links no two starts.
newNearbyIdent :: IO ByteString
newNearbyIdent = do
    secret <- randomBytes 32
    nonce <- randomBytes 32
    deriveEphemeralId secret nonce

-- | Stop the mDNS discovery thread.
stopMDNS :: ThreadId -> IO ()
stopMDNS = killThread

-- | Read the current list of discovered peers.
getDiscoveredPeers :: MVar [MDNSPeer] -> IO [MDNSPeer]
getDiscoveredPeers = readMVar

------------------------------------------------------------------------
-- Internal — event loop
------------------------------------------------------------------------

-- | Main mDNS loop: announce and listen on a shared UDP multicast socket.
runMDNS :: NetInfo -> NS.Socket -> Int -> ByteString -> MVar [MDNSPeer] -> IO ()
runMDNS net sock ourPort ourId peersRef =
    -- The announcing thread stops with this one (security review
    -- 2026-12-17, L1): before, a stopped mDNS left it running until its
    -- next send failed on the closed socket.
    (bracket (forkIO (announceLoop sock ourPort ourId)) killThread (\_ ->
        listenLoop net sock peersRef ourPort ourId) `finally` NS.close sock)
  `catch` \e -> case fromException e of
      -- Being stopped is not a failure: rethrow without a message.
      Just (_ :: AsyncException) -> throwIO e
      Nothing -> do
          -- Worker failures must be visible; a silently dead discovery
          -- thread looks like "no peers" and misleads the user.
          hPutStrLn stderr ("mDNS worker failed: " ++ show (e :: SomeException))
          ioError (userError "mDNS worker terminated")

-- | Open a UDP socket and join the mDNS multicast group on the network's
-- own address.
openMulticastSocket :: NetInfo -> IO NS.Socket
openMulticastSocket net =
    bracketOnError (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \sock -> do
        NS.setSocketOption sock NS.ReuseAddr 1
        NS.setSocketOption sock NS.ReusePort 1
        NS.bind sock (NS.SockAddrInet (fromIntegral mdnsPort_) 0)
        let mcastAddr = tupleToHostAddress (224, 0, 0, 251)
            localAddr = numberToHost (niAddress net)
        joinMulticast sock mcastAddr localAddr
        setIPOption sock ipMulticastIf localAddr
#if defined(linux_HOST_OS)
        -- Only groups this socket joined, not every join on the host.
        setIPOption sock ipMulticastAll 0
#endif
        setIPOption sock ipMulticastLoop 1
        pure sock

joinMulticast :: NS.Socket -> NS.HostAddress -> NS.HostAddress -> IO ()
joinMulticast sock mcastAddr localAddr =
    allocaBytes 8 $ \ptr -> do
        pokeByteOff ptr 0 (mcastAddr :: Word32)
        pokeByteOff ptr 4 (localAddr :: Word32)
        NS.withFdSocket sock $ \fd ->
            throwErrnoIfMinus1_ "join multicast group"
                (c_setsockopt fd ipprotoIP ipAddMembership (castPtr ptr) 8)

setIPOption :: NS.Socket -> CInt -> Word32 -> IO ()
setIPOption sock option value =
    allocaBytes 4 $ \ptr -> do
        pokeByteOff ptr 0 value
        NS.withFdSocket sock $ \fd ->
            throwErrnoIfMinus1_ "setsockopt"
                (c_setsockopt fd ipprotoIP option (castPtr ptr) 4)

-- | Periodically announce our service on the multicast group.
announceLoop :: NS.Socket -> Int -> ByteString -> IO ()
announceLoop sock ourPort ourId = forever $ do
    let payload = buildAnnouncement ourPort ourId
    dest <- multicastDest
    _ <- NSB.sendTo sock payload dest
      `catch` \(_ :: SomeException) -> pure 0
    threadDelay announceIntervalUs

multicastDest :: IO NS.SockAddr
multicastDest =
    pure (NS.SockAddrInet (fromIntegral mdnsPort_) (tupleToHostAddress (224, 0, 0, 251)))

-- | Listen for mDNS announcements and update the bounded peer list.
listenLoop :: NetInfo -> NS.Socket -> MVar [MDNSPeer] -> Int -> ByteString -> IO ()
listenLoop net sock peersRef ourPort ourId = forever $ do
    (payload, srcAddr) <- NSB.recvFrom sock mdnsMaxPacket
    now <- floor <$> getPOSIXTime
    case parseAnnouncement payload srcAddr now >>= fromSubnet net srcAddr of
        Nothing -> pure ()
        Just peer ->
            if isSelfAnnouncement ourPort ourId peer
                then pure ()
                else updatePeerList peersRef peer now

-- | Kept only from a source in the network's subnet.
fromSubnet :: NetInfo -> NS.SockAddr -> a -> Maybe a
fromSubnet net (NS.SockAddrInet _ h) x | inSubnet net (hostToNumber h) = Just x
fromSubnet _ _ _ = Nothing

------------------------------------------------------------------------
-- DNS wire encoding
------------------------------------------------------------------------

-- | Encode a dotted name without compression.
encodeName :: [ByteString] -> ByteString
encodeName labels = BS.concat (map label labels) <> BS.singleton 0
  where
    label l
        | BS.null l || BS.length l > 63 = BS.singleton 0
        | otherwise = BS.singleton (fromIntegral (BS.length l)) <> l

-- | Parse a possibly-compressed name starting at @pos@.
--
-- Returns the name (dot-joined labels) and the offset just after the name
-- at the original position.  Backwards-only compression pointers and a
-- jump budget prevent decompression loops.
parseNameAt :: ByteString -> Int -> Maybe (ByteString, Int)
parseNameAt bs start = go start (0 :: Int) ([] :: [ByteString])
  where
    go pos jumps acc
        | jumps > 128 = Nothing
        | pos < 0 || pos >= BS.length bs = Nothing
        | otherwise =
            let b = BS.index bs pos
            in if b == 0
                then Just (BS.intercalate "." (reverse acc), pos + 1)
                else if b .&. 0xC0 == 0xC0
                    then
                        if pos + 1 >= BS.length bs
                            then Nothing
                            else
                                let ptr = (fromIntegral (b .&. 0x3F) `shiftL` 8)
                                        + fromIntegral (BS.index bs (pos + 1)) :: Int
                                in if ptr >= pos
                                    then Nothing
                                    else go ptr (jumps + 1) acc
                    else
                        let l = fromIntegral b :: Int
                        in if l == 0 || l > 63 || pos + 1 + l > BS.length bs
                            then Nothing
                            else go (pos + 1 + l) jumps (BS.take l (BS.drop (pos + 1) bs) : acc)

-- | Encode a TXT record as a single character-string.
encodeTXT :: ByteString -> ByteString
encodeTXT txt
    | BS.null txt || BS.length txt > 255 = BS.singleton 0
    | otherwise = BS.singleton (fromIntegral (BS.length txt)) <> txt

-- | Decode TXT rdata into its character-strings.
decodeTXT :: ByteString -> Maybe [ByteString]
decodeTXT = go
  where
    go bs
        | BS.null bs = Just []
        | otherwise =
            let l = fromIntegral (BS.head bs) :: Int
            in if l == 0 || BS.length bs < 1 + l
                then Nothing
                else (BS.take l (BS.drop 1 bs) :) <$> go (BS.drop (1 + l) bs)

-- | Encode SRV rdata.
encodeSRV :: Word16 -> Word16 -> Word16 -> ByteString -> ByteString
encodeSRV priority weight port target =
    word16 priority <> word16 weight <> word16 port <> encodeName (splitName target)
  where
    word16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]

-- | Decode SRV rdata (priority, weight, port, target).
decodeSRV :: ByteString -> Maybe (Word16, Word16, Word16, ByteString)
decodeSRV bs
    | BS.length bs < 8 = Nothing
    | otherwise =
        let b i = fromIntegral (BS.index bs i) :: Int
            priority = fromIntegral (b 0 * 256 + b 1)
            weight = fromIntegral (b 2 * 256 + b 3)
            port = fromIntegral (b 4 * 256 + b 5)
        in case parseNameAt bs 6 of
            Nothing -> Nothing
            Just (target, _) -> Just (priority, weight, port, target)

-- | Decode SRV rdata within a DNS message, allowing name compression.
decodeSRVAt :: ByteString -> Int -> Maybe (Word16, Word16, Word16, ByteString)
decodeSRVAt bs rstart
    | rstart + 8 > BS.length bs = Nothing
    | otherwise =
        let b i = fromIntegral (BS.index bs (rstart + i)) :: Int
            priority = fromIntegral (b 0 * 256 + b 1)
            weight = fromIntegral (b 2 * 256 + b 3)
            port = fromIntegral (b 4 * 256 + b 5)
        in case parseNameAt bs (rstart + 6) of
            Nothing -> Nothing
            Just (target, _) -> Just (priority, weight, port, target)

-- | Build a DNS query for the UmbraVOX service (PTR).
mdnsQuery :: ByteString
mdnsQuery =
    header 0 0x0000 1 0 0 0
        <> encodeName ["_umbravox", "_tcp", "local"]
        <> BS.pack [0, 12]   -- QTYPE PTR
        <> BS.pack [0, 1]    -- QCLASS IN
  where
    header :: Word16 -> Word16 -> Word16 -> Word16 -> Word16 -> Word16 -> ByteString
    header ident flags qd an ns ar =
        word16 ident <> word16 flags <> word16 qd <> word16 an
            <> word16 ns <> word16 ar
    word16 :: Word16 -> ByteString
    word16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]

-- | Build a DNS-SD announcement (unsolicited mDNS response).
--
-- Records: PTR service -> instance, SRV instance -> port/target, TXT
-- instance -> ephemeral id.  No display name, no A record; peers use the
-- UDP source address.
buildAnnouncement :: Int -> ByteString -> ByteString
buildAnnouncement port pubkey
    | port < 1 || port > 65535 = BS.empty
    | BS.length pubkey /= 32 = BS.empty
    | otherwise =
        header 0 0x8400 0 3 0 0
            <> rr (encodeName ["_umbravox", "_tcp", "local"]) 12 0x0001 120
                (encodeName [instanceLabel, "_umbravox", "_tcp", "local"])
            <> rr (encodeName [instanceLabel, "_umbravox", "_tcp", "local"])
                33 0x8001 120 srvRData
            <> rr (encodeName [instanceLabel, "_umbravox", "_tcp", "local"])
                16 0x8001 120 txtRData
  where
    instanceLabel = instanceLabelFromId pubkey
    srvRData = encodeSRV 0 0 (fromIntegral port)
        (instanceLabel <> ".local")
    txtRData = encodeTXT ("id=" <> C8.pack (toHex pubkey))
    header :: Word16 -> Word16 -> Word16 -> Word16 -> Word16 -> Word16 -> ByteString
    header ident flags qd an ns ar =
        word16 ident <> word16 flags <> word16 qd <> word16 an
            <> word16 ns <> word16 ar
    word16 :: Word16 -> ByteString
    word16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]
    word32 :: Word32 -> ByteString
    word32 w = BS.pack
        [ fromIntegral (w `shiftR` 24 .&. 0xff)
        , fromIntegral (w `shiftR` 16 .&. 0xff)
        , fromIntegral (w `shiftR` 8 .&. 0xff)
        , fromIntegral (w .&. 0xff)
        ]
    rr :: ByteString -> Word16 -> Word16 -> Word32 -> ByteString -> ByteString
    rr name rtype rclass ttl rdata =
        name <> word16 rtype <> word16 rclass <> word32 ttl
            <> word16 (fromIntegral (BS.length rdata)) <> rdata

-- | Build an announcement, ignoring any display name (privacy).
buildAnnouncementWithName :: Int -> String -> ByteString -> ByteString
buildAnnouncementWithName port _name pubkey = buildAnnouncement port pubkey

instanceLabelFromId :: ByteString -> ByteString
instanceLabelFromId pubkey =
    C8.pack (take 30 (toHex (BS.take 15 pubkey)))

splitName :: ByteString -> [ByteString]
splitName bs
    | BS.null bs = []
    | otherwise = case BS.break (== 46) bs of
        (l, rest) -> l : splitName (BS.drop 1 rest)

toHex :: ByteString -> String
toHex = concatMap hex2 . BS.unpack
  where
    hex2 w = [intToDigit (fromIntegral (w `shiftR` 4)), intToDigit (fromIntegral (w .&. 0x0f))]

------------------------------------------------------------------------
-- DNS wire parsing
------------------------------------------------------------------------

-- | Parse an incoming mDNS DNS-SD response into an 'MDNSPeer'.
--
-- Strict validation:
--
--   * QR must be set and the packet must be bounded.
--   * Record counts are bounded.
--   * Exactly one PTR for @_umbravox._tcp.local@.
--   * Exactly one SRV and one TXT for the same instance.
--   * TXT contains exactly one @id=<64 hex>@ and no other keys.
--   * Port is in 1..65535.
parseAnnouncement :: ByteString -> NS.SockAddr -> Int -> Maybe MDNSPeer
parseAnnouncement payload srcAddr now
    | BS.null payload || BS.length payload > mdnsMaxPacket = Nothing
    | BS.length payload < 12 = Nothing
    | otherwise =
        let flags = word16At payload 2
            qrSet = flags .&. 0x8000 /= 0
            qdCount = word16At payload 4
            anCount = word16At payload 6
            nsCount = word16At payload 8
            arCount = word16At payload 10
        in if not qrSet
            || qdCount > 4 || anCount > 16 || nsCount > 4 || arCount > 8
            then Nothing
            else case skipQuestions payload 12 qdCount of
                Nothing -> Nothing
                Just pos -> parseAnswers payload pos anCount >>= \records ->
                    case matchService payload records of
                        Nothing -> Nothing
                        Just (inst, port, ident) ->
                            if BS.length ident /= 32 || port < 1 || port > 65535
                                then Nothing
                                else Just MDNSPeer
                                    { mdnsPubkey = ident
                                    , mdnsName = Just (C8.unpack inst)
                                    , mdnsIP = addrToIP srcAddr
                                    , mdnsPort = port
                                    , mdnsLastSeen = now
                                    }
  where
    word16At bs i = (fromIntegral (BS.index bs i) `shiftL` 8)
        + fromIntegral (BS.index bs (i + 1)) :: Int

skipQuestions :: ByteString -> Int -> Int -> Maybe Int
skipQuestions _ pos 0 = Just pos
skipQuestions bs pos n
    | n < 0 = Nothing
    | otherwise = do
        (_, p1) <- parseNameAt bs pos
        if p1 + 4 > BS.length bs
            then Nothing
            else skipQuestions bs (p1 + 4) (n - 1)

-- | A parsed resource record.
data DNSRecord = DNSRecord
    { drName :: ByteString
    , drType :: Int
    , drData :: ByteString
    , drRDataStart :: Int
    }

parseAnswers :: ByteString -> Int -> Int -> Maybe [DNSRecord]
parseAnswers _ _ 0 = Just []
parseAnswers bs pos n
    | n < 0 = Nothing
    | otherwise = do
        (name, p1) <- parseNameAt bs pos
        if p1 + 10 > BS.length bs
            then Nothing
            else do
                let rtype = word16 bs p1
                    rdlen = word16 bs (p1 + 8)
                    rstart = p1 + 10
                if rstart + rdlen > BS.length bs
                    then Nothing
                    else do
                        rest <- parseAnswers bs (rstart + rdlen) (n - 1)
                        Just (DNSRecord name rtype (BS.take rdlen (BS.drop rstart bs)) rstart : rest)
  where
    word16 b i = (fromIntegral (BS.index b i) `shiftL` 8) + fromIntegral (BS.index b (i + 1)) :: Int

-- | Match a DNS-SD service instance and extract its port and id.
matchService :: ByteString -> [DNSRecord] -> Maybe (ByteString, Int, ByteString)
matchService payload records = do
    ptrTargets <- collectPTR records
    case ptrTargets of
        [target] -> do
            inst <- validInstance (takeInstance target)
            (_, _, port, _) <- singleSRV inst
            txt <- singleTXT inst
            ident <- parseIdTXT txt
            Just (inst, fromIntegral port, ident)
        _ -> Nothing
  where
    takeInstance target =
        let suffix = "._umbravox._tcp.local"
        in if suffix `BS.isSuffixOf` target
            then BS.take (BS.length target - BS.length suffix) target
            else BS.empty
    validInstance inst
        | BS.null inst || BS.length inst > 63 = Nothing
        | BS.any (\w -> w < 0x20 || w > 0x7E || w == 0x2E) inst = Nothing
        | otherwise = Just inst
    collectPTR rs =
        let targets = [ r | r <- rs, drType r == 12, drName r == serviceName ]
        in mapM (\r -> fst <$> parseNameAt payload (drRDataStart r)) targets
    singleSRV inst =
        case [ r | r <- records, drType r == 33
                 , drName r == inst <> "._umbravox._tcp.local" ] of
            [r] -> decodeSRVAt payload (drRDataStart r)
            _ -> Nothing
    singleTXT inst =
        case [ r | r <- records, drType r == 16
                 , drName r == inst <> "._umbravox._tcp.local" ] of
            [r] -> decodeTXT (drData r)
            _ -> Nothing
    -- M40.48: the TXT value is 64 hex *characters*; the previous code handed
    -- the text to the caller, which requires the 32 decoded key bytes, so
    -- every well-formed announcement (including our own) was rejected.
    parseIdTXT strings =
        let ids = [ BS.drop 3 s | s <- strings, "id=" `BS.isPrefixOf` s ]
        in case (ids, length strings) of
            ([v], 1) -> decodeHexBytes v
            _ -> Nothing

-- | Strict hex decoding: even length, hex digits only, empty input allowed.
decodeHexBytes :: ByteString -> Maybe ByteString
decodeHexBytes = go
  where
    go bs
        | BS.null bs = Just BS.empty
        | BS.length bs < 2 = Nothing
        | otherwise = do
            hi <- hexVal (BS.index bs 0)
            lo <- hexVal (BS.index bs 1)
            rest <- go (BS.drop 2 bs)
            pure (BS.cons (hi * 16 + lo) rest)
    hexVal w
        | w >= 48 && w <= 57  = Just (w - 48)   -- 0-9
        | w >= 97 && w <= 102 = Just (w - 87)   -- a-f
        | w >= 65 && w <= 70  = Just (w - 55)   -- A-F
        | otherwise           = Nothing

------------------------------------------------------------------------
-- Peer list management
------------------------------------------------------------------------

-- | Insert or update a peer, cap the list and evict stale entries.
updatePeerList :: MVar [MDNSPeer] -> MDNSPeer -> Int -> IO ()
updatePeerList ref peer now = modifyMVar_ ref $ \peers -> pure $
    let freshEnough p = now - mdnsLastSeen p < peerEvictionSeconds
        -- An ID announced from a second address replaces nothing: both are
        -- listed (anyone can copy an ID).
        others = filter (\p -> (mdnsPubkey p, mdnsIP p) /= (mdnsPubkey peer, mdnsIP peer) && freshEnough p) peers
        capped = take mdnsMaxPeers (peer : others)
    in sortOn mdnsLastSeen capped

-- | Actively prune stale peers; returns the number removed.
prunePeers :: MVar [MDNSPeer] -> Int -> IO Int
prunePeers ref now = modifyMVar ref $ \peers -> do
    let kept = filter (\p -> now - mdnsLastSeen p < peerEvictionSeconds) peers
    pure (kept, length peers - length kept)

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- | Safely parse a port string, returning 0 on malformed input.
safeReadPort :: String -> Int
safeReadPort s = case reads s of
    [(n, "")] | n >= 1 && n <= 65535 -> n
    _ -> 0

-- | Extract an IPv4 address string from a 'SockAddr'.
addrToIP :: NS.SockAddr -> String
addrToIP (NS.SockAddrInet _ hostAddr) =
    let (a, b, c, d) = NS.hostAddressToTuple hostAddr
    in  show a <> "." <> show b <> "." <> show c <> "." <> show d
addrToIP addr = show addr

-- | Check whether a discovered peer record is our own announcement.
isSelfAnnouncement :: Int -> ByteString -> MDNSPeer -> Bool
isSelfAnnouncement ourPort ourPubkey peer =
    mdnsPort peer == ourPort && mdnsPubkey peer == ourPubkey
