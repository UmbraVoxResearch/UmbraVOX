-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NumericUnderscores #-}
-- | Tests for UmbraVox.Network.DHT.Record and authenticated DHT store
-- integration (MVP-NET-DHT, DHT-NET:M24.4 / M40).
module Test.Network.DHTRecord (runTests) where

import Control.Monad (forM)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import Test.Util (assertEq, together)
import Test.Network.DHT (mkLoopbackRPC, registerNode)
import UmbraVox.Network.DHT
    ( DHTState(..)
    , DHTRoutingPolicy(..)
    , PresenceError(..)
    , announcePresence
    , defaultPresenceTTL
    , handleMessage
    , handleMessageWith
    , newDHTState
    , presenceNamespace
    , resolvePresence
    , routingPolicy
    )
import UmbraVox.Network.DHT.RoutingTable (findClosest, insertNode, lookupNode)
import UmbraVox.Network.DHT.Record
import UmbraVox.Network.DHT.Presence
    ( SlotKeys(..), deriveSlotKeys, openPresence, presenceEpoch
    , presenceEpochSeconds, presenceMaxEndpoints, sealPresence, slotStorageKey )
import UmbraVox.Network.DHT.Types
    ( DHTConfig(..), DHTMessage(..), DHTNode(..), NodeId(..), defaultDHTConfig
    , deriveNodeId )

ownerSecret :: ByteString
ownerSecret = BS.pack [7 .. 38]

testNamespace, testCapability :: ByteString
testNamespace = "presence-test"
testCapability = "invite-capability-0123456789abcdef"

now :: Word64
now = 1_700_000_000

-- | A record the DHT stores: presence namespace, under the slot key of its
-- owner (here the test seed stands in for a slot seed).
slotRecord :: Word64 -> Word64 -> IO (Either RecordError (ByteString, SignedRecord))
slotRecord ts expiry = do
    er <- signRecord presenceNamespace ownerSecret ts expiry (BS.pack [1, 2, 3])
    case er of
        Left e -> pure (Left e)
        Right r -> do
            key <- slotStorageKey (srOwner r)
            pure (Right (key, r))

-- | Two 32-byte capabilities.
capA, capB :: ByteString
capA = BS.replicate 32 0x5A
capB = BS.replicate 32 0xA5

runTests :: IO Bool
runTests = do
    putStrLn "Network.DHT.Record"
    putStrLn (replicate 40 '-')
    mrec <- signRecord testNamespace ownerSecret now (now + 3600) (BS.pack [1, 2, 3])
    case mrec of
        Left e -> do
            putStrLn ("  FAIL: signRecord: " ++ show e)
            pure False
        Right rec -> do
            results <- sequence
                [ testVerify rec
                , testFreshness rec
                , testBadSignature rec
                , testTamperedPayload rec
                , testCodec rec
                , testMalformed
                , testLookupKey
                , testReplayWindow rec
                , testConcurrentReplay rec
                , testDHTStore
                , testDHTRejectsRaw
                , testDHTRejectsExpired
                , testDHTRejectsReplay
                , testSlotLifetime
                , testDHTRejectsForeignRecords rec
                , testSlotKeys
                , testPresence rec
                , testPresenceRound
                , testPresenceEpochBoundary
                , testNodeIdBinding
                ]
            pure (and results)

testVerify :: SignedRecord -> IO Bool
testVerify rec = do
    ok <- verifyRecord rec now
    assertEq "verifyRecord accepts fresh record" (Right ()) ok

testFreshness :: SignedRecord -> IO Bool
testFreshness rec = do
    expired <- verifyRecord rec (srExpiry rec)
    a <- assertEq "expired record rejected" (Left RecordExpired) expired
    future <- verifyRecord rec (srTimestamp rec - 301)
    b <- assertEq "future record rejected" (Left RecordNotYetValid) future
    tooLong <- signRecord testNamespace ownerSecret now (now + recordMaxTTL + 1)
        (BS.pack [1])
    c <- assertEq "TTL bound enforced" (Left RecordTTLTooLong) tooLong
    pure (a && b && c)

testBadSignature :: SignedRecord -> IO Bool
testBadSignature rec = do
    let sig = srSignature rec
        pos = 5
        b = BS.index sig pos
        forged = rec { srSignature = BS.take pos sig
            <> BS.singleton (b `xor` 1) <> BS.drop (pos + 1) sig }
    e <- verifyRecord forged now
    assertEq "bad signature rejected" (Left RecordBadSignature) e

testTamperedPayload :: SignedRecord -> IO Bool
testTamperedPayload rec = do
    let tampered = rec { srPayload = srPayload rec <> BS.singleton 0xFF }
    e <- verifyRecord tampered now
    assertEq "tampered payload rejected" (Left RecordBadSignature) e

testCodec :: SignedRecord -> IO Bool
testCodec rec = do
    let encoded = encodeRecord rec
    case decodeRecord encoded of
        Left e -> do
            putStrLn ("  FAIL: decodeRecord: " ++ show e)
            pure False
        Right decoded -> do
            a <- assertEq "record roundtrip" rec decoded
            b <- assertEq "encoded size bounded" True
                (BS.length encoded <= recordMaxSize)
            pure (a && b)

testMalformed :: IO Bool
testMalformed = do
    a <- assertEq "empty record rejected" True (isLeft (decodeRecord BS.empty))
    b <- assertEq "bad magic rejected" True (isLeft (decodeRecord (BS.replicate 64 0)))
    c <- assertEq "oversized record rejected" True
        (isLeft (decodeRecord (BS.replicate (recordMaxSize + 1) 0)))
    pure (a && b && c)
  where
    isLeft (Left _) = True
    isLeft _ = False

testLookupKey :: IO Bool
testLookupKey = do
    k1 <- recordLookupKey testNamespace testCapability
    k2 <- recordLookupKey testNamespace testCapability
    k3 <- recordLookupKey testNamespace "other-capability"
    a <- assertEq "lookup key deterministic" k1 k2
    b <- assertEq "lookup key length" 32 (BS.length k1)
    c <- assertEq "lookup key differs by capability" True (k1 /= k3)
    pure (a && b && c)

testReplayWindow :: SignedRecord -> IO Bool
testReplayWindow rec = do
    w <- newReplayWindow
    e1 <- checkAndRecord w rec
    a <- assertEq "first record accepted" (Right ()) e1
    e2 <- checkAndRecord w rec
    b <- assertEq "identical record rejected as replay" (Left RecordReplay) e2
    let newer = rec { srTimestamp = srTimestamp rec + 1
                    , srExpiry = srExpiry rec + 1
                    , srNonce = BS.replicate 16 0xAB }
    e3 <- checkAndRecord w newer
    c <- assertEq "newer record accepted" (Right ()) e3
    let reuseNonce = newer { srTimestamp = srTimestamp newer + 1
                           , srExpiry = srExpiry newer + 1 }
    e4 <- checkAndRecord w reuseNonce
    d <- assertEq "nonce reuse rejected" (Left RecordReplay) e4
    pure (a && b && c && d)

-- | Threads offering the same records at once: each is accepted exactly once.
testConcurrentReplay :: SignedRecord -> IO Bool
testConcurrentReplay rec = do
    let offer w i = checkAndRecord w rec
            { srOwner = BS.pack [fromIntegral (i `div` 256), fromIntegral (i :: Int)] }
    accepted <- forM [1 .. 100 :: Int] $ \_ -> do
        w <- newReplayWindow
        results <- together (replicate 4 (mapM (offer w) [1 .. 500]))
        pure (length (filter (== Right ()) (concat results)))
    assertEq "race: acceptances of 100 x 500 records" 50000 (sum accepted)

testDHTStore :: IO Bool
testDHTStore = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    er <- slotRecord now (now + 3600)
    case er of
        Left e -> do
            putStrLn ("  FAIL: slot record: " ++ show e)
            pure False
        Right (key, rec) -> do
            let sender = NodeId (BS.replicate 32 0x22)
            r1 <- handleMessage st (Store sender key (encodeRecord rec)) now
            a <- assertEq "authenticated store accepted" Nothing r1
            r2 <- handleMessage st (FindValue sender key) now
            b <- case r2 of
                Just (FindValueReply _ (Right bytes)) ->
                    case decodeRecord bytes of
                        Left e -> do
                            putStrLn ("  FAIL: stored record decode: " ++ show e)
                            pure False
                        Right decoded -> assertEq "stored record roundtrip" rec decoded
                other -> do
                    putStrLn ("  FAIL: FindValue returned " ++ show other)
                    pure False
            pure (a && b)

testDHTRejectsRaw :: IO Bool
testDHTRejectsRaw = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    key <- recordLookupKey testNamespace testCapability
    let sender = NodeId (BS.replicate 32 0x22)
    _ <- handleMessage st (Store sender key (BS.pack [1, 2, 3])) now
    r <- handleMessage st (FindValue sender key) now
    case r of
        Just (FindValueReply _ (Left _)) -> do
            putStrLn "  PASS: raw value not stored"
            pure True
        other -> do
            putStrLn ("  FAIL: raw store accepted: " ++ show other)
            pure False

testDHTRejectsExpired :: IO Bool
testDHTRejectsExpired = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    let sender = NodeId (BS.replicate 32 0x22)
    mrec <- slotRecord (now - 7200) (now - 3600)
    case mrec of
        Left e -> do
            putStrLn ("  FAIL: expired sign: " ++ show e)
            pure False
        Right (key, rec) -> do
            _ <- handleMessage st (Store sender key (encodeRecord rec)) now
            r <- handleMessage st (FindValue sender key) now
            case r of
                Just (FindValueReply _ (Left _)) -> do
                    putStrLn "  PASS: expired record not stored"
                    pure True
                other -> do
                    putStrLn ("  FAIL: expired record stored: " ++ show other)
                    pure False

testDHTRejectsReplay :: IO Bool
testDHTRejectsReplay = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    er <- slotRecord now (now + 3600)
    case er of
        Left e -> do
            putStrLn ("  FAIL: slot record: " ++ show e)
            pure False
        Right (key, rec) -> do
            let sender = NodeId (BS.replicate 32 0x22)
            _ <- handleMessage st (Store sender key (encodeRecord rec)) now
            _ <- handleMessage st (Store sender key (encodeRecord rec)) now
            r <- handleMessage st (FindValue sender key) now
            case r of
                Just (FindValueReply _ (Right _)) -> do
                    putStrLn "  PASS: replay did not corrupt stored record"
                    pure True
                other -> do
                    putStrLn ("  FAIL: replay lost record: " ++ show other)
                    pure False

-- | UAT-15: a slot's record is served up to its expiry and not at it, is not
-- taken at or after it, and an older copy does not replace a newer one.
testSlotLifetime :: IO Bool
testSlotLifetime = do
    let node = newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
            (BS.replicate 32 0x11) Nothing
        sender = NodeId (BS.replicate 32 0x22)
        rec ts = slotRecord ts (now + 3600) >>= either (ioError . userError . show) pure
        put st (key, r) at = () <$ handleMessage st (Store sender key (encodeRecord r)) at
        got st key at = do
            r <- handleMessage st (FindValue sender key) at
            pure $ case r of
                Just (FindValueReply _ (Right bytes)) -> either (const Nothing) Just (decodeRecord bytes)
                _ -> Nothing
    first@(key, old) <- rec (now - 10)
    newer@(_, new) <- rec now
    st <- node
    put st first now
    a <- assertEq "served one second before its expiry, not at it"
        (Just old, Nothing) =<< ((,) <$> got st key (now + 3599) <*> got st key (now + 3600))
    late <- node
    put late newer (now + 3600)
    b <- assertEq "a record handed over at its expiry is not taken" Nothing =<< got late key now
    st2 <- node
    put st2 newer now
    put st2 first now
    c <- assertEq "an older copy does not replace a newer one" (Just new) =<< got st2 key now
    later@(_, latest) <- rec (now + 1)
    put st2 later now
    d <- assertEq "control: a later copy does replace it" (Just latest) =<< got st2 key now
    pure (a && b && c && d)

-- | Presence v2 storage rule: a valid record in another namespace, and a
-- presence record under a key other than its owner's slot key (an attempt
-- to write someone else's slot), are not stored.
testDHTRejectsForeignRecords :: SignedRecord -> IO Bool
testDHTRejectsForeignRecords other = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    let sender = NodeId (BS.replicate 32 0x22)
    otherKey <- slotStorageKey (srOwner other)
    _ <- handleMessage st (Store sender otherKey (encodeRecord other)) now
    a <- notStored "record of another namespace not stored" st sender otherKey
    er <- slotRecord now (now + 3600)
    case er of
        Left e -> do
            putStrLn ("  FAIL: slot record: " ++ show e)
            pure False
        Right (_, rec) -> do
            victimKey <- slotStorageKey (BS.replicate 32 0x77)
            _ <- handleMessage st (Store sender victimKey (encodeRecord rec)) now
            b <- notStored "presence record under another slot's key not stored"
                st sender victimKey
            pure (a && b)
  where
    notStored label st sender key = do
        r <- handleMessage st (FindValue sender key) now
        case r of
            Just (FindValueReply _ (Left _)) -> do
                putStrLn ("  PASS: " ++ label)
                pure True
            got -> do
                putStrLn ("  FAIL: " ++ label ++ ": " ++ show got)
                pure False

-- | Slot keys: deterministic per (capability, epoch), different across
-- epochs and capabilities, never the identity key, 32-byte capability only.
testSlotKeys :: IO Bool
testSlotKeys = do
    let e = presenceEpoch now
    m1 <- deriveSlotKeys capA e
    m2 <- deriveSlotKeys capA e
    m3 <- deriveSlotKeys capA (e + 1)
    m4 <- deriveSlotKeys capB e
    short <- deriveSlotKeys (BS.replicate 31 0x5A) e
    identityPub <- Ed25519FFI.ed25519PublicKey ownerSecret
    case (m1, m2, m3, m4) of
        (Just k1, Just k2, Just k3, Just k4) -> do
            a <- assertEq "slot key deterministic" (skStorageKey k1) (skStorageKey k2)
            b <- assertEq "storage key rotates per epoch" True
                (skStorageKey k1 /= skStorageKey k3 && skSignPub k1 /= skSignPub k3
                 && skEncKey k1 /= skEncKey k3)
            c <- assertEq "slots differ by capability" True
                (skStorageKey k1 /= skStorageKey k4 && skEncKey k1 /= skEncKey k4)
            d <- assertEq "slot key is not the identity key" True
                (skSignPub k1 /= identityPub)
            f <- assertEq "short capability refused" True (maybe True (const False) short)
            bound <- slotStorageKey (skSignPub k1)
            g <- assertEq "storage key bound to the slot public key" bound (skStorageKey k1)
            pure (a && b && c && d && f && g)
        _ -> do
            putStrLn "  FAIL: deriveSlotKeys returned Nothing"
            pure False

-- | Presence v2: seal, store, open; owner hidden, endpoints encrypted, and
-- every tampering or substitution fails closed.
testPresence :: SignedRecord -> IO Bool
testPresence other = do
    identityPub <- Ed25519FFI.ed25519PublicKey ownerSecret
    let endpoints = BS.pack [0xDE, 0xAD, 0xBE, 0xEF, 0x01, 0x02]
    sealed <- sealPresence ownerSecret capA now 3600 endpoints
    zeroTtl <- sealPresence ownerSecret capA now 0 endpoints
    tooBig <- sealPresence ownerSecret capA now 3600
        (BS.replicate (presenceMaxEndpoints + 1) 1)
    shortCap <- sealPresence ownerSecret (BS.replicate 16 1) now 3600 endpoints
    noEps <- sealPresence ownerSecret capA now 3600 BS.empty
    p0 <- assertEq "zero TTL, oversized or empty endpoints, short capability refused"
        True (all isLeft [ fmap fst zeroTtl, fmap fst tooBig, fmap fst shortCap
                         , fmap fst noEps ])
    Just keys <- deriveSlotKeys capA (presenceEpoch now)
    Just keysB <- deriveSlotKeys capB (presenceEpoch now)
    case sealed of
        Left e -> do
            putStrLn ("  FAIL: sealPresence: " ++ show e)
            pure False
        Right (key, ann) -> do
            a <- assertEq "presence namespace" presenceNamespace (srNamespace ann)
            b <- assertEq "record owner is the slot key, not the identity"
                (skSignPub keys) (srOwner ann)
            c <- assertEq "stored under the slot's key" (skStorageKey keys) key
            d <- assertEq "endpoints not in the clear" False
                (endpoints `BS.isInfixOf` srPayload ann)
            g <- assertEq "identity key not in the record" False
                (identityPub `BS.isInfixOf` encodeRecord ann)
            st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
                (BS.replicate 32 0x11) Nothing
            msg <- announcePresence st key ann
            _ <- handleMessage st msg now
            r <- handleMessage st (FindValue (NodeId (BS.replicate 32 0x22)) key) now
            case r of
                Just (FindValueReply _ (Right bytes)) -> do
                    good <- openPresence identityPub keys now bytes
                    k1 <- assertEq "openPresence returns the endpoints" (Right endpoints) good
                    wrongId <- openPresence (BS.replicate 32 0x99) keys now bytes
                    k2 <- assertEq "another identity's pin rejected"
                        (Left RecordBadSignature) wrongId
                    wrongSlot <- openPresence identityPub keysB now bytes
                    k3 <- assertEq "another slot's keys rejected"
                        (Left (RecordMalformed "not this slot")) wrongSlot
                    otherNs <- openPresence identityPub keys now (encodeRecord other)
                    k4 <- assertEq "non-presence record rejected"
                        (Left (RecordMalformed "not a presence record")) otherNs
                    expired <- openPresence identityPub keys (now + 3600) bytes
                    k5 <- assertEq "expired record rejected" (Left RecordExpired) expired
                    lastSecond <- openPresence identityPub keys (now + 3599) bytes
                    k9 <- assertEq "opens one second before its expiry" (Right endpoints) lastSecond
                    -- Ciphertext changed and re-signed with the slot key (a
                    -- holder of the capability, e.g. the reader itself):
                    -- the record signature holds, decryption does not.
                    let p = srPayload ann
                        flipped = BS.take 20 p <> BS.singleton (BS.index p 20 `xor` 1)
                                  <> BS.drop 21 p
                    reSigned <- signRecord presenceNamespace (skSignSeed keys)
                        (srTimestamp ann) (srExpiry ann) flipped
                    k6 <- case reSigned of
                        Left e -> do
                            putStrLn ("  FAIL: re-sign: " ++ show e)
                            pure False
                        Right forged -> do
                            o <- openPresence identityPub keys now (encodeRecord forged)
                            assertEq "altered ciphertext does not open"
                                (Left (RecordMalformed "presence does not open")) o
                    -- Same ciphertext under a different timestamp: the GCM
                    -- AAD holds, the inner identity signature does not.
                    moved <- signRecord presenceNamespace (skSignSeed keys)
                        (srTimestamp ann + 1) (srExpiry ann + 1) (srPayload ann)
                    k7 <- case moved of
                        Left e -> do
                            putStrLn ("  FAIL: re-sign: " ++ show e)
                            pure False
                        Right forged -> do
                            o <- openPresence identityPub keys now (encodeRecord forged)
                            assertEq "re-timed record rejected by the identity signature"
                                (Left RecordBadSignature) o
                    pol <- routingPolicy st msg
                    k8 <- assertEq "presence store classified stem-route" DHTStemRoute pol
                    pure (p0 && a && b && c && d && g && k1 && k2 && k3 && k4 && k5
                          && k6 && k7 && k8 && k9)
                got -> do
                    putStrLn ("  FAIL: presence FindValue returned " ++ show got)
                    pure False
  where
    isLeft (Left _) = True
    isLeft _ = False

-- | Two loopback nodes with A knowing B.
loopbackPair :: IO (DHTState, SendRPCLike)
loopbackPair = do
    nodesRef <- newIORef Map.empty
    stA <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    stB <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x22) Nothing
    registerNode nodesRef stA
    registerNode nodesRef stB
    _ <- insertNode (dhRoutingTable stA) DHTNode
        { dhtNodeId = dhSelfId stB
        , dhtPublicKey = BS.empty
        , dhtAddress = "peer-b"
        , dhtLastSeen = now
        , dhtRTT = Nothing
        }
    pure (stA, SendRPCLike nodesRef)

newtype SendRPCLike = SendRPCLike (IORef (Map.Map ByteString DHTState))

-- | Seal a record of the owner and 'Store' it at the peer, as the node at
-- the end of a stem does (the publisher itself never stores directly, N2).
storeAtPeer :: DHTState -> ByteString -> ByteString -> Word64
            -> (DHTNode -> DHTMessage -> IO (Maybe DHTMessage)) -> IO Bool
storeAtPeer stA cap payload at sendRPC = do
    er <- sealPresence ownerSecret cap at defaultPresenceTTL payload
    case er of
        Left e -> do
            putStrLn ("  FAIL: seal: " ++ show e)
            pure False
        Right (key, record) -> do
            peers <- findClosest (dhRoutingTable stA) (NodeId key) 1
            mapM_ (\p -> sendRPC p (Store (dhSelfId stA) key (encodeRecord record))) peers
            assertEq "stored at one peer" 1 (length peers)

-- | Presence publish/resolve round over the loopback RPC network.
testPresenceRound :: IO Bool
testPresenceRound = do
    owner <- Ed25519FFI.ed25519PublicKey ownerSecret
    let payload = BS.pack [0xCA, 0xFE]
    (stA, SendRPCLike nodesRef) <- loopbackPair
    let sendRPC = mkLoopbackRPC nodesRef now
    a <- storeAtPeer stA capA payload now sendRPC
    res <- resolvePresence stA owner capA now sendRPC
    b <- assertEq "resolved payload" (Right payload) res
    wrong <- resolvePresence stA (BS.replicate 32 0x99) capA now sendRPC
    c <- assertEq "identity pinning rejects the record"
        (Left (PresenceRecordError RecordBadSignature)) wrong
    missing <- resolvePresence stA owner capB now sendRPC
    d <- assertEq "unknown capability not found" (Left PresenceNotFound) missing
    short <- resolvePresence stA owner "short" now sendRPC
    e <- assertEq "short capability refused"
        (Left (PresenceRecordError (RecordMalformed "bad capability"))) short
    pure (a && b && c && d && e)

-- | A record published just before an epoch ends is found just after it
-- (previous-epoch lookup), and not under the new epoch's key.
testPresenceEpochBoundary :: IO Bool
testPresenceEpochBoundary = do
    owner <- Ed25519FFI.ed25519PublicKey ownerSecret
    let payload = BS.pack [0xBE, 0xEF]
        t0 = (presenceEpoch now + 1) * presenceEpochSeconds - 10
        t1 = t0 + 20
    (stA, SendRPCLike nodesRef) <- loopbackPair
    a <- storeAtPeer stA capA payload t0 (mkLoopbackRPC nodesRef t0)
    a2 <- assertEq "the lookup crosses an epoch" True
        (presenceEpoch t1 == presenceEpoch t0 + 1)
    res <- resolvePresence stA owner capA t1 (mkLoopbackRPC nodesRef t1)
    b <- assertEq "found after the epoch changed" (Right payload) res
    Just newKeys <- deriveSlotKeys capA (presenceEpoch t1)
    r <- handleMessage stA (FindValue (NodeId (BS.replicate 32 0x33))
            (skStorageKey newKeys)) t1
    c <- assertEq "nothing under the new epoch's key yet" True
        (case r of
            Just (FindValueReply _ (Right _)) -> False
            _ -> True)
    pure (a && a2 && b && c)

-- | handleMessageWith binds the sender NodeId to the transport-authenticated
-- static key (DHT-NET: NodeId == SHA-256(static public key)).
--
--   * matching key: message answered and the key recorded;
--   * mismatched key: dropped without response, nothing learned;
--   * unauthenticated path: a previously learned key is preserved;
--   * unknown unauthenticated sender: recorded with no key.
testNodeIdBinding :: IO Bool
testNodeIdBinding = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x33) Nothing
    let secret = BS.pack [41 .. 72]
    pub <- Ed25519FFI.ed25519PublicKey secret
    peerId <- deriveNodeId pub
    -- Matching key: processed, answered, and recorded with the key.
    r1 <- handleMessageWith st (Ping peerId) (Just pub) now
    a <- assertEq "bound sender gets Pong" (Just (Pong (dhSelfId st))) r1
    learned <- lookupNode (dhRoutingTable st) peerId
    b <- case learned of
        Nothing -> do
            putStrLn "  FAIL: bound sender not recorded"
            pure False
        Just n -> assertEq "bound sender key recorded" pub (dhtPublicKey n)
    -- Mismatched key: dropped silently, key not overwritten.
    otherPub <- Ed25519FFI.ed25519PublicKey (BS.pack [81 .. 112])
    r2 <- handleMessageWith st (Ping peerId) (Just otherPub) now
    c <- assertEq "mismatched key dropped" Nothing r2
    still <- lookupNode (dhRoutingTable st) peerId
    d <- case still of
        Nothing -> do
            putStrLn "  FAIL: bound sender vanished after mismatch"
            pure False
        Just n -> assertEq "mismatch did not overwrite key" pub (dhtPublicKey n)
    -- Unauthenticated path: no key supplied, learned key is preserved.
    _ <- handleMessage st (Ping peerId) now
    after <- lookupNode (dhRoutingTable st) peerId
    e <- case after of
        Nothing -> do
            putStrLn "  FAIL: sender vanished after unauthenticated ping"
            pure False
        Just n -> assertEq "unauthenticated ping preserves learned key"
            pub (dhtPublicKey n)
    -- Unknown unauthenticated sender: recorded with an empty key.
    anonId <- deriveNodeId (BS.replicate 16 0x5A)
    _ <- handleMessage st (Ping anonId) now
    anon <- lookupNode (dhRoutingTable st) anonId
    f <- case anon of
        Nothing -> do
            putStrLn "  FAIL: unauthenticated sender not recorded"
            pure False
        Just n -> assertEq "unauthenticated unknown sender has no key"
            BS.empty (dhtPublicKey n)
    pure (a && b && c && d && e && f)
