-- SPDX-License-Identifier: Apache-2.0
-- | Relay announcements in the DHT (N1, doc/recovery/NODE-EXCHANGE.md
-- section 5): the entry and its strict bounds, the keys (a seed from the
-- relay's secret, a slot of the owner), the record (fresh, of its own
-- slot, well signed; anything else is nothing), the 'ListRelays' codec
-- (bounds, malformed input), what a node keeps (bounded, newest first,
-- expired gone, one answer per requester per interval) and one leg over a
-- real DHT service node: a relay's record is kept and listed, a record
-- under another key is kept nowhere, and the client lists it without
-- using it (the configured relays do not change until the user adds one
-- in the dialog and confirms the relays prompt).
module Test.Network.RelayAnnounce (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (findIndex, isInfixOf, isPrefixOf, sort, tails)
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import Numeric (showHex)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word64)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.Timeout (timeout)

import Test.TUI.Sim.Util (calcTestLayout, mkTestState)
import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.App.Defaults (connectTimeoutUs)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Network.DHT
    ( DHTState(..), StemOutcome(..), handleMessageObserved, listAnnouncedRelays
    , newDHTState, publishRelayAnnounce, relayStem )
import UmbraVox.Network.DHT.Netgroup (netgroupOfAddress)
import UmbraVox.Network.DHT.Record
    ( RecordError(..), SignedRecord(..), decodeRecord, encodeRecord )
import UmbraVox.Network.DHT.Presence (presenceNamespace, slotStorageKey)
import UmbraVox.Network.DHT.RelayAnnounce
import UmbraVox.Network.DHT.RPC
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Store (localLookup)
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types
    ( DHTMessage(..), DHTNode(..), NodeId(..), defaultDHTConfig, deriveNodeId )
import UmbraVox.Network.Discovery (DiscoveryManager(..), DiscoverySource(..))
import qualified UmbraVox.Network.LiveRelay.Protocol as Relay
import UmbraVox.TUI.Dialog (announcedRelaysOverlayLines, overlayBounds, wrapOverlayLines)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNormal, handleSettingsDlg)
import UmbraVox.TUI.Layout (calcLayout)
import qualified UmbraVox.TUI.RuntimeNetwork as RuntimeNetwork (listAnnouncedRelays)
import UmbraVox.TUI.Types

dhtPort :: Int
dhtPort = 19431

-- | The relay's X25519 secret (32 bytes) and its entry.
relaySecret :: BS.ByteString
relaySecret = BS.pack [11 .. 42]

relayKey :: BS.ByteString
relayKey = BS.pack [201 .. 232]

relayEntry :: AnnounceEntry
relayEntry = AnnounceEntry "relay.example.org" 7855 relayKey

-- | Another relay (the second announcer of the listing).
otherSecret :: BS.ByteString
otherSecret = BS.pack [61 .. 92]

now0 :: Word64
now0 = 1800000000

-- | Bound for one leg of the test: a hang is reported, not waited out.
legLimitUs :: Int
legLimitUs = 60 * 1000000

bounded :: String -> IO a -> IO (Maybe a)
bounded label act = do
    putStrLn ("  ...: " ++ label)
    r <- timeout legLimitUs act
    case r of
        Nothing -> do
            putStrLn ("  FAIL: " ++ label ++ " did not finish within the bound")
            exitWith (ExitFailure 1)
        Just _ -> putStrLn ("  ...: " ++ label ++ " done")
    pure r

runTests :: IO Bool
runTests = do
    hSetBuffering stdout LineBuffering
    putStrLn "Network.RelayAnnounce"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testEntry
        , testKeys
        , testRecords
        , testCodec
        , testIndex
        , testNetgroup
        , testNetworkQuota
        , testFullIndex
        , testStoreSources
        , testThirdPartyCopy
        , testConcurrentStores
        , testDHTLeg
        , testOnePeerCannotFill
        , testClientNeverUses
        , testScrolledClicks
        ]
    pure (and results)

------------------------------------------------------------------------
-- The entry
------------------------------------------------------------------------

testEntry :: IO Bool
testEntry = do
    let roundTrip e = decodeAnnouncement =<< pure (maybe BS.empty id (encodeAnnouncement e))
        v6 = AnnounceEntry "2001:db8::1" 7855 relayKey
    a <- assertEq "an entry encodes and decodes (a name, an IPv6 literal)"
        (Just relayEntry, Just v6) (roundTrip relayEntry, roundTrip v6)
    b <- assertEq "ports out of range, a key of another length, do not encode"
        (Nothing, Nothing, Nothing)
        ( encodeAnnouncement relayEntry { aePort = 0 }
        , encodeAnnouncement relayEntry { aePort = 65536 }
        , encodeAnnouncement relayEntry { aeKey = BS.take 31 relayKey } )
    let withHost h = relayEntry { aeHost = h }
    c <- assertEq "hosts that are empty, too long, or hold a space, an escape, a slash, a leading '-' \
        \or an empty label do not encode"
        (replicate 8 Nothing)
        ( map (encodeAnnouncement . withHost)
            [ "", replicate 254 'a', "relay example.org", "relay.\ESC[2J", "a/b"
            , "-relay.example.org", "relay..example.org", "relay.example.org." ] )
    let raw = maybe BS.empty id (encodeAnnouncement relayEntry)
        n = BS.length raw
    d <- assertEq "another version, a trailing byte, a truncated record and a zero port do not decode"
        (Nothing, Nothing, Nothing, Nothing)
        ( decodeAnnouncement (BS.cons 2 (BS.drop 1 raw))
        , decodeAnnouncement (raw <> BS.singleton 0)
        , decodeAnnouncement (BS.take (n - 1) raw)
        , decodeAnnouncement (BS.pack [1, 0, 0] <> BS.drop 3 raw) )
    e <- assertEq "a record of the exact shape decodes to its fields"
        (Just relayEntry) (decodeAnnouncement raw)
    pure (a && b && c && d && e)

------------------------------------------------------------------------
-- Keys
------------------------------------------------------------------------

testKeys :: IO Bool
testKeys = do
    mSeed <- relayAnnounceSeed relaySecret
    again <- relayAnnounceSeed relaySecret
    other <- relayAnnounceSeed otherSecret
    bad <- relayAnnounceSeed (BS.take 31 relaySecret)
    a <- assertEq "the seed is 32 bytes, deterministic, another for another secret, nothing for a short secret"
        (Just (32, True), True, Nothing)
        ( (\s -> (BS.length s, Just s == again)) <$> mSeed
        , maybe False (\(s, o) -> s /= o) ((,) <$> mSeed <*> other), bad )
    mOwner <- relayAnnounceOwner (maybe BS.empty id mSeed)
    ownerDirect <- Ed25519FFI.ed25519PublicKey (maybe BS.empty id mSeed)
    b <- assertEq "the owner is the Ed25519 public key of the seed" (Just ownerDirect) mOwner
    slot <- announceSlotKey (maybe BS.empty id mOwner)
    slotDirect <- SHA256FFI.sha256 (relayAnnounceSlotLabel <> ownerDirect)
    c <- assertEq "the slot key is SHA-256(label || owner)" slotDirect slot
    presenceSlot <- slotStorageKey ownerDirect
    d <- assertEq "never the presence slot of the same key" True (slot /= presenceSlot)
    e <- assertEq "a seed of another length has no owner" Nothing =<< relayAnnounceOwner (BS.take 16 relaySecret)
    pure (a && b && c && d && e)

------------------------------------------------------------------------
-- Records
------------------------------------------------------------------------

testRecords :: IO Bool
testRecords = do
    er <- signAnnouncement relaySecret relayEntry now0
    case er of
        Left e -> do
            putStrLn ("  FAIL: signing failed: " ++ show e)
            pure False
        Right (key, record) -> do
            let raw = encodeRecord record
            ok <- checkAnnouncement key raw now0
            a <- assertEq "a signed announcement checks under its own slot"
                (Just relayEntry) (fmap fst ok)
            b <- assertEq "the payload is the entry, the namespace the relay one, the TTL an hour"
                (Just (encodeAnnouncement relayEntry), relayAnnounceNamespace, relayAnnounceTTL)
                (Just (Just (srPayload record)), srNamespace record, srExpiry record - srTimestamp record)
            later <- checkAnnouncement key raw (now0 + relayAnnounceTTL)
            c <- assertEq "expired: nothing" Nothing later
            otherSlot <- announceSlotKey (BS.replicate 32 1)
            d <- assertEq "under another key: nothing (the slot binds the owner)"
                Nothing =<< checkAnnouncement otherSlot raw now0
            -- The record is magic(6) version(1) nsLen(1) namespace owner(32)
            -- timestamp(8) expiry(8) length(2) payload nonce signature.  The
            -- payload tampered here still decodes (the last byte of the relay
            -- key in it is flipped), so it is the signature that refuses it;
            -- the last byte of the record is a signature byte (below).
            let payloadAt = 58 + BS.length relayAnnounceNamespace
                keyEnd = payloadAt + BS.length (srPayload record) - 1
                flipByteAt i = BS.take i raw
                    <> BS.singleton (BS.index raw i `xor` 1)
                    <> BS.drop (i + 1) raw
                tampered = flipByteAt keyEnd
                tamperedPayload = either (const Nothing) (Just . srPayload) (decodeRecord tampered)
                    >>= decodeAnnouncement
            refused <- checkAnnouncement key tampered now0
            e <- assertEq "a tampered payload (a relay key byte, still decodable): nothing"
                (Just (), Nothing) (fmap (const ()) tamperedPayload, refused)
            e2 <- assertEq "a tampered signature (the last byte): nothing"
                Nothing =<< checkAnnouncement key (flipByteAt (BS.length raw - 1)) now0
            -- A forger with another secret signs into another slot: kept
            -- nowhere under the real relay's slot.
            ef <- signAnnouncement otherSecret relayEntry now0
            f <- case ef of
                Left _ -> pure False
                Right (_, forged) -> do
                    r <- checkAnnouncement key (encodeRecord forged) now0
                    pure (isNothing r)
            f1 <- assertEq "a forged record under the relay's slot: nothing" True f
            -- A record of the presence namespace is not an announcement.
            let asPresence = encodeRecord record { srNamespace = presenceNamespace }
            g <- assertEq "another namespace: nothing" Nothing =<< checkAnnouncement key asPresence now0
            badEntry <- either (const True) (const False)
                <$> signAnnouncement relaySecret relayEntry { aeHost = "bad host" } now0
            badSecret <- either (const True) (const False)
                <$> signAnnouncement (BS.take 8 relaySecret) relayEntry now0
            h <- assertEq "a bad entry or a bad secret does not sign" (True, True) (badEntry, badSecret)
            pure (a && b && c && d && e && e2 && f1 && g && h)

------------------------------------------------------------------------
-- The ListRelays codec
------------------------------------------------------------------------

testCodec :: IO Bool
testCodec = do
    let sender = NodeId (BS.replicate 32 7)
        raws = [ BS.replicate 200 w | w <- [1 .. 10] ]
        reply = ListRelaysReply sender raws
        enc = encodeDHTMessage reply
    a <- assertEq "a reply encodes its first eight records only, and decodes back"
        (Just (ListRelaysReply sender (take 8 raws))) (decodeDHTMessage enc)
    b <- assertEq "a request round-trips; empty and with trailing bytes"
        (Just (ListRelays sender), Nothing)
        (decodeDHTMessage (encodeDHTMessage (ListRelays sender))
        , decodeDHTMessage (encodeDHTMessage (ListRelays sender) <> BS.singleton 0))
    c <- assertEq "an empty reply round-trips"
        (Just (ListRelaysReply sender []))
        (decodeDHTMessage (encodeDHTMessage (ListRelaysReply sender [])))
    -- Nine records on the wire: refused before anything is read.
    let nine = BS.singleton 0x0E <> BS.replicate 32 7 <> BS.singleton 9
            <> BS.concat [BS.pack [0, 3] <> BS.replicate 3 0 | _ <- [1 :: Int .. 9]]
    d <- assertEq "nine records do not decode" Nothing (decodeDHTMessage nine)
    -- A record longer than recordMaxSize.
    let big = BS.singleton 0x0E <> BS.replicate 32 7 <> BS.singleton 1
            <> BS.pack [0x08, 0x01] <> BS.replicate 2049 0
    e <- assertEq "a record over the record bound does not decode" Nothing (decodeDHTMessage big)
    -- Truncated: the count says two, one is there.
    let trunc = BS.singleton 0x0E <> BS.replicate 32 7 <> BS.singleton 2
            <> BS.pack [0, 3] <> BS.replicate 3 0
    f <- assertEq "a truncated list does not decode" Nothing (decodeDHTMessage trunc)
    g <- assertEq "the type bytes are 0x0D and 0x0E"
        (0x0D, 0x0E) (BS.head (encodeDHTMessage (ListRelays sender)), BS.head enc)
    h <- assertEq "a decoded record is exactly what was encoded"
        (Just (ListRelaysReply sender [BS.replicate 200 1]))
        (decodeDHTMessage (BS.singleton 0x0E <> BS.replicate 32 7 <> BS.singleton 1
            <> BS.pack [0, 200] <> BS.replicate 200 1))
    pure (a && b && c && d && e && f && g && h)

------------------------------------------------------------------------
-- What a node keeps
------------------------------------------------------------------------

-- | @n@ announcements of @n@ announcers, at @now@.
signatures :: Int -> Word64 -> IO [(BS.ByteString, BS.ByteString)]
signatures n now = mapM one [0 .. n - 1]
  where
    one i = do
        let secret = BS.replicate 31 0 <> BS.singleton (fromIntegral i)
            entry = AnnounceEntry ("r" ++ show i ++ ".example.org") 7855 (BS.replicate 32 (fromIntegral i))
        er <- signAnnouncement secret entry now
        pure $ case er of
            Left _ -> (BS.empty, BS.empty)
            Right (key, record) -> (key, encodeRecord record)

testIndex :: IO Bool
testIndex = do
    idx <- newRelayAnnounceIndex
    signed <- signatures 33 now0
    -- Each from a network of its own.
    mapM_ (\(i, (k, raw)) -> rememberAnnouncement idx (fromNet i) k raw) (zip [0 ..] signed)
    let (newestKey, newestRaw) = last signed
    listed <- announcedRecords idx now0
    a <- assertEq "at most eight are served, the newest first (the oldest of 33 went)"
        (take 8 (reverse (map snd signed))) listed
    rememberAnnouncement idx (fromNet 32) newestKey newestRaw
    entries <- keptAnnouncements idx
    c <- assertEq "the same slot replaces its entry, never duplicates (32 kept)"
        (32, True) (length entries, length (uniq (map fst entries)) == length entries)
    gone <- announcedRecords idx (now0 + relayAnnounceTTL)
    left <- keptAnnouncements idx
    d <- assertEq "expired: nothing served, nothing kept" ([] , 0) (gone, length left)
    now <- floor <$> getPOSIXTime :: IO Word64
    let requester = NodeId (BS.replicate 32 1)
    first <- admitAnnounceList idx requester now
    second <- admitAnnounceList idx requester (now + 1)
    later <- admitAnnounceList idx requester (now + 120)
    otherReq <- admitAnnounceList idx (NodeId (BS.replicate 32 2)) (now + 1)
    e <- assertEq "one answer per requester per interval; another requester, or later, yes"
        (True, False, True, True) (first, second, later, otherReq)
    pure (a && c && d && e)
  where
    uniq = foldr (\x acc -> x : filter (/= x) acc) []

------------------------------------------------------------------------
-- One network's share (owner decision 2026-12-22)
------------------------------------------------------------------------

-- | The network 10.n.0.0/24 as the index knows it.
fromNet :: Word8 -> AnnounceSource
fromNet n = maybe AnnounceOwn AnnounceFrom (netgroupOfAddress (BS.pack [10, n, 0, 1]))

-- | The slot keys the index holds, sorted.
keptKeys :: RelayAnnounceIndex -> IO [BS.ByteString]
keptKeys idx = sort . map fst <$> keptAnnouncements idx

-- | The keys of the announcements @is@ of @signed@, sorted.
keysAt :: [(BS.ByteString, BS.ByteString)] -> [Int] -> [BS.ByteString]
keysAt signed is = sort [ fst (signed !! i) | i <- is ]

put :: RelayAnnounceIndex -> AnnounceSource -> (BS.ByteString, BS.ByteString) -> IO ()
put idx source (key, raw) = rememberAnnouncement idx source key raw

testNetgroup :: IO Bool
testNetgroup = do
    let net = netgroupOfAddress . BS.pack
        v6 a b c d = [0x20, 0x01, 0x0d, 0xb8, a, b, c, d] ++ replicate 8 1
    a <- assertEq "IPv4 by /24: the last byte does not count, the third does"
        (True, False) (net [10, 1, 2, 3] == net [10, 1, 2, 200], net [10, 1, 2, 3] == net [10, 1, 3, 3])
    b <- assertEq "IPv6 by /48: another /64 is the same network, another /48 is not"
        (True, False) (net (v6 0 1 0 1) == net (v6 0 1 9 9), net (v6 0 1 0 1) == net (v6 0 2 0 1))
    let mapped = replicate 10 0 ++ [0xff, 0xff, 10, 1, 2, 9]
        sixToFour = [0x20, 0x02, 10, 1, 2, 7] ++ replicate 10 3
    c <- assertEq "an IPv4-mapped and a 6to4 address are the /24 of their IPv4 address"
        (True, True) (net mapped == net [10, 1, 2, 3], net sixToFour == net [10, 1, 2, 3])
    d <- assertEq "loopback follows the same rule" (True, False)
        (net [127, 0, 0, 1] == net [127, 0, 0, 2], net [127, 0, 0, 1] == net [127, 0, 1, 1])
    e <- assertEq "another length is no network" (Nothing, Nothing) (net [1, 2, 3], net [])
    pure (a && b && c && d && e)

testNetworkQuota :: IO Bool
testNetworkQuota = do
    idx <- newRelayAnnounceIndex
    signed <- signatures 34 now0
    again <- signatures 34 (now0 + 1)
    -- The honest relay (32) first, then 32 identities of one network.
    put idx (fromNet 2) (signed !! 32)
    mapM_ (put idx (fromNet 1)) (take 32 signed)
    a <- assertEq "32 identities of one network keep two places, the other network's stays"
        (keysAt signed [30, 31, 32]) =<< keptKeys idx
    put idx (fromNet 1) (again !! 30)
    b <- assertEq "a republication at the quota replaces its own entry and costs no other"
        (keysAt signed [30, 31, 32]) =<< keptKeys idx
    newRaw <- lookup (fst (again !! 30)) <$> keptAnnouncements idx
    c <- assertEq "with the new record" (Just (snd (again !! 30))) newRaw
    put idx (fromNet 2) (again !! 31)
    put idx (fromNet 1) (signed !! 33)
    d <- assertEq "a relay that moved counts in its new network only, its old place is free"
        (keysAt signed [30, 31, 32, 33]) =<< keptKeys idx
    put idx (fromNet 2) (signed !! 30)
    e <- assertEq "one that moves into a full network displaces that network's oldest"
        (keysAt signed [30, 31, 33]) =<< keptKeys idx
    order <- newRelayAnnounceIndex
    put order (fromNet 2) (signed !! 2)
    put order (fromNet 1) (signed !! 0)
    put order (fromNet 1) (signed !! 1)
    served <- announcedRecords order now0
    f <- assertEq "one per network is served first, then the seconds"
        [snd (signed !! 1), snd (signed !! 2), snd (signed !! 0)] served
    pure (a && b && c && d && e && f)

testFullIndex :: IO Bool
testFullIndex = do
    signed <- signatures 34 now0
    -- One entry of its own network, the oldest; then 16 networks of two.
    let fill idx = mapM_ (\i -> put idx (fromNet (fromIntegral (i `div` 2))) (signed !! i)) [0 .. 31]
    idx <- newRelayAnnounceIndex
    put idx (fromNet 200) (signed !! 32)
    fill idx
    a <- assertEq "full: the oldest of the most represented networks goes, not the oldest of all"
        (keysAt signed (32 : [1 .. 31])) =<< keptKeys idx
    own <- newRelayAnnounceIndex
    put own AnnounceOwn (signed !! 33)
    fill own
    b <- assertEq "the node's own entry is never the one to go"
        (keysAt signed (33 : [1 .. 31])) =<< keptKeys own
    pure (a && b)

-- | A 'Store' as the service hands it to the node: with the address the
-- transport saw, or none.
storeFrom :: DHTState -> Maybe BS.ByteString -> (BS.ByteString, BS.ByteString) -> IO ()
storeFrom st observed (key, raw) = () <$ handleMessageObserved st
    (Store (NodeId (BS.replicate 32 5)) key raw) Nothing observed now0

observed4 :: [Word8] -> Maybe BS.ByteString
observed4 = Just . encodeObservedAddr observedAddrV4 . BS.pack

observed6 :: [Word8] -> Maybe BS.ByteString
observed6 = Just . encodeObservedAddr observedAddrV6 . BS.pack

testStoreSources :: IO Bool
testStoreSources = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 9) Nothing
    signed <- signatures 40 now0
    let idx = dhRelayAnnounces st
    storeFrom st (observed4 [10, 2, 0, 1]) (signed !! 32)
    mapM_ (\i -> storeFrom st (observed4 [10, 1, 0, fromIntegral i]) (signed !! i)) [0 .. 31]
    a <- assertEq "32 Stores from addresses of one /24 index two, the honest relay stays"
        (keysAt signed [30, 31, 32]) =<< keptKeys idx
    let (stemKey, stemRaw) = signed !! 33
    outcome <- relayStem st (Just (BS.replicate 32 5)) (NodeId (BS.replicate 32 5))
        stemKey stemRaw 0 now0
    stored <- localLookup (dhStore st) stemKey now0
    b <- assertEq "a StemStore of an announcement is refused and not stored"
        (StemRefused, Nothing) (outcome, stored)
    storeFrom st Nothing (signed !! 34)
    c <- assertEq "a Store from an address nobody observed is not indexed"
        (keysAt signed [30, 31, 32]) =<< keptKeys idx
    storeFrom st (observed6 ([0x20, 1, 0x0d, 0xb8, 0, 1, 0, 1] ++ replicate 8 1)) (signed !! 35)
    storeFrom st (observed6 ([0x20, 1, 0x0d, 0xb8, 0, 1, 0, 2] ++ replicate 8 2)) (signed !! 36)
    storeFrom st (observed6 ([0x20, 1, 0x0d, 0xb8, 0, 1, 0, 3] ++ replicate 8 3)) (signed !! 37)
    storeFrom st (observed6 (replicate 10 0 ++ [0xff, 0xff, 10, 1, 0, 250])) (signed !! 38)
    d <- assertEq "one /48 keeps two; an IPv4-mapped address counts with its /24"
        (keysAt signed [31, 32, 36, 37, 38]) =<< keptKeys idx
    pure (a && b && c && d)

-- | A third party that stores a copy of another relay's record before the
-- relay does uses its own network's share, until the relay's next record.
testThirdPartyCopy :: IO Bool
testThirdPartyCopy = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 9) Nothing
    signed <- signatures 3 now0
    next <- signatures 3 (now0 + 1)
    let idx = dhRelayAnnounces st
        attacker = observed4 [10, 9, 0, 1]
        honest = observed4 [10, 2, 0, 1]
    storeFrom st attacker (signed !! 0)
    storeFrom st honest (signed !! 0)
    storeFrom st attacker (signed !! 1)
    storeFrom st attacker (signed !! 2)
    a <- assertEq "the planted copy is evicted by the attacker's own two (the relay's own Store \
        \of it is a replay)" (keysAt signed [1, 2]) =<< keptKeys idx
    storeFrom st honest (next !! 0)
    b <- assertEq "the relay's next publication is indexed under its own network"
        (keysAt signed [0, 1, 2]) =<< keptKeys idx
    pure (a && b)

testConcurrentStores :: IO Bool
testConcurrentStores = do
    signed <- signatures 48 now0
    rounds <- mapM (const (oneRound signed)) [1 .. 20 :: Int]
    assertEq "48 Stores at once from three networks index exactly two of each, 20 times"
        (replicate 20 (6, [2, 2, 2])) rounds
  where
    oneRound signed = do
        st <- newDHTState defaultDHTConfig (BS.replicate 32 9) Nothing
        done <- mapM (\(i, record) -> do
            v <- newEmptyMVar
            _ <- forkIO (storeFrom st (observed4 [10, fromIntegral (i `mod` 3), 0, 1]) record
                    `finally` putMVar v ())
            pure v) (zip [0 :: Int ..] signed)
        mapM_ takeMVar done
        kept <- keptKeys (dhRelayAnnounces st)
        let ofNet n = length [ () | (i, (k, _)) <- zip [0 :: Int ..] signed
                                  , i `mod` 3 == n, k `elem` kept ]
        pure (length kept, map ofNet [0, 1, 2])

------------------------------------------------------------------------
-- Over a real DHT service node
------------------------------------------------------------------------

serviceNode :: DHTService -> DHTNode
serviceNode dsv = DHTNode
    { dhtNodeId = dhSelfId (dsvState dsv)
    , dhtPublicKey = niPublic (dsvIdentity dsv)
    , dhtAddress = "127.0.0.1:" ++ show (dscPort (dsvConfig dsv))
    , dhtLastSeen = 0
    , dhtRTT = Nothing
    }

newClient :: DHTService -> IO (DHTState, DHTTransport)
newClient dsv = do
    ident <- genNodeIdentity
    transport <- newDHTTransport ident (tcpConnector connectTimeoutUs)
        defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
    st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
    _ <- insertNode (dhRoutingTable st) (serviceNode dsv)
    pure (st, transport)

-- | Whether a publish kept the record here and asked at least one node.
publishWord :: Maybe (Either RecordError (Bool, Int)) -> String
publishWord (Just (Right (True, n))) | n >= 1 = "stored"
publishWord other = "not stored: " ++ show other

testDHTLeg :: IO Bool
testDHTLeg = do
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        cfg = (defaultDHTServiceConfig dhtPort) { dscTransport = dtc }
    r <- startDHTService cfg Nothing
    case r of
        Left e -> do
            putStrLn ("  FAIL: DHT service did not start: " ++ e)
            pure False
        Right dsv -> do
            (stPub, tpPub) <- newClient dsv
            (stList, tpList) <- newClient dsv
            (stRaw, tpRaw) <- newClient dsv
            let cleanup = do
                    closeDHTTransport tpPub
                    closeDHTTransport tpList
                    closeDHTTransport tpRaw
                    stopDHTService dsv
            (`finally` cleanup) $ do
                now <- floor <$> getPOSIXTime :: IO Word64
                mPub <- bounded "publish the relay's announcement"
                    (publishRelayAnnounce stPub relaySecret relayEntry now (dhtSendRPC tpPub))
                a <- assertEq "published (kept here and asked of the service node)"
                    "stored" (publishWord mPub)
                threadDelay 300000
                (key, _) <- either (ioError . userError . show) pure
                    =<< signAnnouncement relaySecret relayEntry now
                kept <- localLookup (dhStore (dsvState dsv)) key now
                -- A signing draws a nonce, so the stored record is not the
                -- one signed here; what is kept must check as the entry.
                keptEntry <- maybe (pure Nothing)
                    (\raw -> fmap fst <$> checkAnnouncement key raw now) kept
                b <- assertEq "the service node kept it under its slot (a fresh, signed record of the entry)"
                    (Just (Just relayEntry)) (Just keptEntry)
                mListed <- bounded "list from another client"
                    (listAnnouncedRelays stList (dhtSendRPC tpList) now)
                c <- assertEq "the other client lists the relay" (Just [relayEntry]) mListed
                -- The listing asks the service node once per interval: a
                -- second listing of the same client gets nothing now.
                mAgain <- bounded "list again within the interval"
                    (listAnnouncedRelays stList (dhtSendRPC tpList) (now + 1))
                d <- assertEq "a second listing within the interval gets nothing (the limiter)"
                    (Just []) mAgain
                -- A record under another key is kept nowhere.
                wrongKey <- announceSlotKey (BS.replicate 32 9)
                _ <- bounded "a record under another key is not stored" $ do
                    _ <- dhtSendRPC tpPub (serviceNode dsv)
                        (Store (dhSelfId stPub) wrongKey (maybe BS.empty id kept))
                    threadDelay 200000
                e <- assertEq "nothing is kept under the other key"
                    Nothing =<< localLookup (dhStore (dsvState dsv)) wrongKey now
                -- A raw ListRelays of the service node, from a third client:
                -- the reply names it and carries a record that checks.
                mReply <- bounded "a raw ListRelays"
                    (dhtSendRPC tpRaw (serviceNode dsv) (ListRelays (dhSelfId stRaw)))
                let reply = mReply >>= id
                carries <- replyCarries key now relayEntry reply
                f <- assertEq "the reply names the service node and carries the record"
                    (True, True) (replyNames dsv reply, carries)
                pure (a && b && c && d && e && f)

-- | One peer asked answers with eight valid announcements of its own,
-- another with one: the one is listed.  The peers are asked in a random
-- order, so the listing is made repeatedly.
testOnePeerCannotFill :: IO Bool
testOnePeerCannotFill = do
    signed <- signatures 9 now0
    let (flood, honest) = splitAt 8 (map snd signed)
        peer w = do
            nid <- deriveNodeId (BS.replicate 32 w)
            pure (DHTNode nid (BS.replicate 32 w) "127.0.0.1:1" 0 Nothing)
        send node _ = pure (Just (ListRelaysReply (dhtNodeId node)
            (if dhtPublicKey node == BS.replicate 32 1 then flood else honest)))
    st <- newDHTState defaultDHTConfig (BS.replicate 32 9) Nothing
    mapM_ (\w -> insertNode (dhRoutingTable st) =<< peer w) [1, 2]
    listings <- mapM (const (listAnnouncedRelays st send now0)) [1 .. 24 :: Int]
    assertEq "a peer that answers eight does not hide the other peer's one (8 listed, 24 times)"
        (True, True)
        ( all (any ((== "r8.example.org") . aeHost)) listings
        , all ((== 8) . length) listings )

------------------------------------------------------------------------
-- The client lists and never uses
------------------------------------------------------------------------

-- | The refusal a listing left, if any.
listedWhy :: Maybe (Either String [Relay.RelayEntry]) -> Maybe String
listedWhy = (>>= either Just (const Nothing))

-- | Wait for the listing to land (the lookup runs in the background).
awaitListing :: AppState -> IO (Maybe (Either String [Relay.RelayEntry]))
awaitListing st = do
    r <- timeout (20 * 1000000) (go (0 :: Int))
    pure (r >>= id)
  where
    go n = do
        m <- readIORef (cfgAnnouncedRelays (asConfig st))
        case m of
            Just r -> pure (Just r)
            Nothing | n > 100 -> pure Nothing
                    | otherwise -> threadDelay 100000 >> go (n + 1)

-- | Click the first occurrence of @needle@ in the Announced relays dialog
-- at the cell the terminal hands to 'handleNormal' for it, in the current
-- layout and at the current scroll offset.  A line that is not on the
-- screen is an error.
clickDialog :: AppState -> String -> IO ()
clickDialog st needle = do
    (r0, c0, window) <- drawnDialog st
    case findIndex (needle `isInfixOf`) window of
        Just lineIx -> do
            let row = r0 + 1 + lineIx
                col = c0 + 2 + columnOf needle (window !! lineIx) + 1
            handleNormal st (KeyMouseLeft row col)
        Nothing -> ioError (userError ("clickDialog: not on the screen: " ++ needle))

-- | The dialog's box (top row, left column) and the lines drawn in it at
-- the current layout and scroll offset.
drawnDialog :: AppState -> IO (Int, Int, [String])
drawnDialog st = do
    rawLines <- announcedRelaysOverlayLines st
    lay <- readIORef (asLayout st)
    scroll <- readIORef (asDialogScroll st)
    let (_, _, w, _) = overlayBounds lay 0
        wrapped = wrapOverlayLines (max 1 (w - 3)) rawLines
        (r0, c0, _, h) = overlayBounds lay (length wrapped)
        off = max 0 (min (length wrapped - (h - 2)) scroll)
    pure (r0, c0, take (h - 2) (drop off wrapped))

-- | Whether a drawn line of the dialog holds @needle@.
drawn :: AppState -> String -> IO Bool
drawn st needle = do
    (_, _, window) <- drawnDialog st
    pure (any (needle `isInfixOf`) window)

-- | The column of the first occurrence of @needle@ in @line@.
columnOf :: String -> String -> Int
columnOf needle line = length (takeWhile (not . (needle `isPrefixOf`)) (tails line))

testClientNeverUses :: IO Bool
testClientNeverUses = do
    -- Nothing to list with: each says what is off, and nothing changes.
    st0 <- mkTestState
    RuntimeNetwork.listAnnouncedRelays st0
    d0 <- readIORef (cfgAnnouncedRelays (asConfig st0))
    a <- assertEq "with Internet discovery off: said so (nothing listed)"
        (Just (Left "Internet discovery is off: announced relays are listed only with it on (Privacy panel, d)")) d0
    writeIORef (cfgOffline (asConfig st0)) True
    RuntimeNetwork.listAnnouncedRelays st0
    d1 <- readIORef (cfgAnnouncedRelays (asConfig st0))
    b <- assertEq "offline: said so" True (maybe False ("Offline" `isInfixOf`) (listedWhy d1))
    writeIORef (cfgOffline (asConfig st0)) False
    writeIORef (cfgRelayOnly (asConfig st0)) True
    RuntimeNetwork.listAnnouncedRelays st0
    d2 <- readIORef (cfgAnnouncedRelays (asConfig st0))
    c <- assertEq "relay-only: said so, nothing listed"
        (True, 0) (maybe False ("Relay-only" `isInfixOf`) (listedWhy d2),
            maybe 0 length (d2 >>= either (const Nothing) Just))
    -- An IPv6 literal is shown bracketed with its port (display only).
    writeIORef (cfgAnnouncedRelays (asConfig st0))
        (Just (Right [Relay.RelayEntry "2001:db8::1" 7855 relayKey]))
    lns0 <- announcedRelaysOverlayLines st0
    d <- assertEq "the dialog shows an IPv6 literal bracketed, with its port"
        True (any ("[2001:db8::1]:7855" `isInfixOf`) lns0)
    -- Over two real DHT service nodes: the first keeps the relay's record
    -- (the publisher's closest node), the second is the client's own node
    -- and asks the first for its listing.
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        cfg = (defaultDHTServiceConfig dhtPort) { dscTransport = dtc }
    r <- startDHTService cfg Nothing
    case r of
        Left e -> do
            putStrLn ("  FAIL: DHT service did not start: " ++ e)
            pure False
        Right dsvKeeper -> do
            rOwn <- startDHTService cfg { dscPort = dhtPort + 1 } Nothing
            case rOwn of
                Left e -> do
                    putStrLn ("  FAIL: the client's DHT service did not start: " ++ e)
                    stopDHTService dsvKeeper
                    pure False
                Right dsv -> do
                    _ <- insertNode (dhRoutingTable (dsvState dsv)) (serviceNode dsvKeeper)
                    (stPub, tpPub) <- newClient dsvKeeper
                    let cleanup = do
                            closeDHTTransport tpPub
                            stopDHTService dsv
                            stopDHTService dsvKeeper
                    (`finally` cleanup) $ do
                        now <- floor <$> getPOSIXTime :: IO Word64
                        _ <- bounded "publish the relay's announcement"
                            (publishRelayAnnounce stPub relaySecret relayEntry now (dhtSendRPC tpPub))
                        threadDelay 300000
                        st <- mkTestState
                        writeIORef (dmDHTService (cfgDiscoveryManager (asConfig st))) (Just dsv)
                        modifyIORef' (cfgDiscoverySources (asConfig st)) (const (Set.singleton DiscDHT))
                        ik <- genIdentity
                        writeIORef (cfgIdentity (asConfig st)) (Just ik)
                        -- The dialog lists it; nothing is used until the user adds it.
                        writeIORef (asDialogTab st) 1
                        -- A refusal is not kept: opened with discovery
                        -- off, then on and opened again, the dialog lists.
                        writeIORef (dmDHTService (cfgDiscoveryManager (asConfig st))) Nothing
                        handleSettingsDlg st (KeyChar '6')
                        offWhy <- listedWhy <$> readIORef (cfgAnnouncedRelays (asConfig st))
                        n <- assertEq "opened with discovery off: said so"
                            True (maybe False ("discovery is off" `isInfixOf`) offWhy)
                        handleDialog st KeyEscape
                        writeIORef (dmDHTService (cfgDiscoveryManager (asConfig st))) (Just dsv)
                        writeIORef (asDialogMode st) (Just DlgSettings)
                        handleSettingsDlg st (KeyChar '6')
                        dlg <- readIORef (asDialogMode st)
                        e <- assertEq "Discovery > 6 opens the Announced relays dialog" (Just DlgAnnouncedRelays) dlg
                        mFound <- awaitListing st
                        f <- assertEq "the client lists the relay"
                            (Just (Right [Relay.RelayEntry "relay.example.org" 7855 relayKey])) mFound
                        configured <- readIORef (cfgRelayEntries (asConfig st))
                        g <- assertEq "listing it configures nothing" [] configured
                        lns <- announcedRelaysOverlayLines st
                        h <- assertEq "the dialog shows the entry, the warning and the add control"
                            (True, True, True)
                            ( any ("relay.example.org:7855" `isInfixOf`) lns
                            , any ("None of these is" `isInfixOf`) lns
                            , any ("[ Add selected ]" `isInfixOf`) lns )
                        -- Enter adds through the relays prompt: still nothing until
                        -- the user confirms the list.
                        handleDialog st KeyEnter
                        dlg2 <- readIORef (asDialogMode st)
                        buf <- readIORef (asDialogBuf st)
                        still <- readIORef (cfgRelayEntries (asConfig st))
                        i <- assertEq "Enter opens the relays prompt with the entry; nothing stored yet"
                            (True, "relay.example.org:7855#" ++ hexOf relayKey, [])
                            ( isPrompt "Relays" dlg2, buf, still )
                        handleDialog st KeyEnter
                        added <- readIORef (cfgRelayEntries (asConfig st))
                        j <- assertEq "confirming the prompt adds it (the only way a relay is added)"
                            [Relay.RelayEntry "relay.example.org" 7855 relayKey] added
                        -- Added: the dialog says so for the entry.
                        writeIORef (asDialogMode st) (Just DlgAnnouncedRelays)
                        lns2 <- announcedRelaysOverlayLines st
                        k <- assertEq "the dialog marks the relay as in your relays"
                            True (any ("in your relays" `isInfixOf`) lns2)
                        -- r lists again: the last listing is forgotten and a
                        -- new one lands (the node asked answers once a
                        -- minute, so it is empty now); the button does the
                        -- same, from a listing no round would produce.
                        handleDialog st (KeyChar 'r')
                        mAgain <- awaitListing st
                        l <- assertEq "r lists again: a new listing lands"
                            (Just (Right [])) mAgain
                        writeIORef (asLayout st) calcTestLayout
                        writeIORef (cfgAnnouncedRelays (asConfig st))
                            (Just (Left "an old listing"))
                        clickDialog st "[ List again ]"
                        mBtn <- awaitListing st
                        m <- assertEq "the List again button lists again"
                            (Just (Right [])) mBtn
                        pure (a && b && c && d && e && f && g && h && i && j && k && l && m && n)
  where
    isPrompt t (Just (DlgPrompt title _)) = t `isInfixOf` title
    isPrompt _ _ = False
    hexOf = concatMap (\w -> let h = showHex w "" in if length h == 1 then '0' : h else h) . BS.unpack

-- | On an 80x24 terminal a full listing does not fit: the page keys reach
-- its end, and there a click hits the entry and the button that are
-- drawn under it, as the keys would.
testScrolledClicks :: IO Bool
testScrolledClicks = do
    st <- mkTestState
    let entry i = Relay.RelayEntry ("relay" ++ show i ++ ".example.org") 7855 relayKey
        sel = readIORef (cfgAnnouncedRelaySel (asConfig st))
    writeIORef (asLayout st) (calcLayout 24 80)
    writeIORef (cfgAnnouncedRelays (asConfig st)) (Just (Right (map entry [1 .. 8 :: Int])))
    writeIORef (asDialogMode st) (Just DlgAnnouncedRelays)
    mapM_ (const (handleDialog st KeyDown)) [1 .. 7 :: Int]
    lastDrawn <- drawn st "> 8. relay8"
    f <- assertEq "Down to the last entry: its line is drawn" True lastDrawn
    h <- assertEq "and the last entry is the selected one" 7 =<< sel
    mapM_ (const (handleDialog st KeyUp)) [1 .. 7 :: Int]
    firstDrawn <- drawn st "> 1. relay1"
    g <- assertEq "Up to the first entry: its line is drawn" True firstDrawn
    mapM_ (const (handleDialog st KeyPageDown)) [1 .. 4 :: Int]
    scrolled <- readIORef (asDialogScroll st)
    a <- assertEq "the dialog is scrolled" True (scrolled > 0)
    clickDialog st "8. relay8"
    b <- assertEq "a click on an entry of the scrolled dialog selects that entry" 7 =<< sel
    clickDialog st "[ Add selected ]"
    buf <- readIORef (asDialogBuf st)
    c <- assertEq "the Add selected button of the scrolled dialog adds that entry"
        True ("relay8.example.org:7855#" `isPrefixOf` buf)
    writeIORef (asDialogMode st) (Just DlgAnnouncedRelays)
    writeIORef (asDialogScroll st) scrolled
    clickDialog st "[ List again ]"
    again <- readIORef (cfgAnnouncedRelays (asConfig st))
    d <- assertEq "the List again button of the scrolled dialog lists again (here: says what is off)"
        True (maybe False ("discovery is off" `isInfixOf`) (listedWhy again))
    writeIORef (asDialogScroll st) scrolled
    clickDialog st "[ Close ]"
    e <- assertEq "the Close button of the scrolled dialog closes it" Nothing
        =<< readIORef (asDialogMode st)
    pure (a && b && c && d && e && f && g && h)

-- | Whether a reply is a 'ListRelaysReply' of @dsv@.
replyNames :: DHTService -> Maybe DHTMessage -> Bool
replyNames dsv (Just (ListRelaysReply s _)) = s == dhSelfId (dsvState dsv)
replyNames _ _ = False

-- | Whether a reply carries, among its records, an announcement of
-- @entry@ that checks under @key@.
replyCarries :: BS.ByteString -> Word64 -> AnnounceEntry -> Maybe DHTMessage -> IO Bool
replyCarries key now entry (Just (ListRelaysReply _ rs)) = do
    oks <- mapM (\raw -> maybe False ((== entry) . fst) <$> checkAnnouncement key raw now) rs
    pure (or oks)
replyCarries _ _ _ _ = pure False
