-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NumericUnderscores #-}
-- | Tests for UmbraVox.Network.DHT.Record and authenticated DHT store
-- integration (MVP-NET-DHT, DHT-NET:M24.4 / M40).
module Test.Network.DHTRecord (runTests) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (newIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import Test.Util (assertEq)
import Test.Network.DHT (mkLoopbackRPC, registerNode)
import UmbraVox.Network.DHT
    ( DHTState(..)
    , DHTRoutingPolicy(..)
    , PresenceError(..)
    , announcePresence
    , buildPresenceAnnouncement
    , handleMessage
    , handleMessageWith
    , lookupPresence
    , newDHTState
    , presenceLookupKey
    , presenceNamespace
    , publishPresence
    , resolvePresence
    , routingPolicy
    )
import UmbraVox.Network.DHT.RoutingTable (insertNode, lookupNode)
import UmbraVox.Network.DHT.Record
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
                , testDHTStore rec
                , testDHTRejectsRaw
                , testDHTRejectsExpired
                , testDHTRejectsReplay rec
                , testPresence rec
                , testPresenceRound rec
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

testDHTStore :: SignedRecord -> IO Bool
testDHTStore rec = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    key <- recordLookupKey testNamespace testCapability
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
    key <- recordLookupKey testNamespace testCapability
    let sender = NodeId (BS.replicate 32 0x22)
    mrec <- signRecord testNamespace ownerSecret (now - 7200) (now - 3600)
        (BS.pack [9])
    case mrec of
        Left e -> do
            putStrLn ("  FAIL: expired sign: " ++ show e)
            pure False
        Right rec -> do
            _ <- handleMessage st (Store sender key (encodeRecord rec)) now
            r <- handleMessage st (FindValue sender key) now
            case r of
                Just (FindValueReply _ (Left _)) -> do
                    putStrLn "  PASS: expired record not stored"
                    pure True
                other -> do
                    putStrLn ("  FAIL: expired record stored: " ++ show other)
                    pure False

testDHTRejectsReplay :: SignedRecord -> IO Bool
testDHTRejectsReplay rec = do
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
        (BS.replicate 32 0x11) Nothing
    key <- recordLookupKey testNamespace testCapability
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

-- | Presence announcements: build, announce, store, resolve, pin owner.
testPresence :: SignedRecord -> IO Bool
testPresence rec = do
    let owner = srOwner rec
        capability = "presence-capability-0123456789abcdef"
        payload = BS.pack [0xDE, 0xAD, 0xBE, 0xEF]
    mAnn <- buildPresenceAnnouncement ownerSecret now 3600 payload
    case mAnn of
        Left e -> do
            putStrLn ("  FAIL: buildPresenceAnnouncement: " ++ show e)
            pure False
        Right ann -> do
            a <- assertEq "presence namespace" presenceNamespace (srNamespace ann)
            b <- assertEq "presence owner" owner (srOwner ann)
            zeroTtl <- buildPresenceAnnouncement ownerSecret now 0 payload
            c <- assertEq "zero TTL rejected" True (isLeft zeroTtl)
            longTtl <- buildPresenceAnnouncement ownerSecret now (recordMaxTTL + 1) payload
            d <- assertEq "oversized TTL rejected" (Left RecordTTLTooLong) longTtl
            st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] }
                (BS.replicate 32 0x11) Nothing
            msg <- announcePresence st capability ann
            case msg of
                Store sender key _ -> do
                    k1 <- assertEq "presence sender is self" (dhSelfId st) sender
                    expectedKey <- presenceLookupKey capability
                    k2 <- assertEq "presence key is capability-derived" expectedKey key
                    _ <- handleMessage st msg now
                    r <- handleMessage st (FindValue (NodeId (BS.replicate 32 0x22)) key) now
                    case r of
                        Just (FindValueReply _ (Right bytes)) -> do
                            good <- lookupPresence owner now bytes
                            k3 <- case good of
                                Right decoded -> assertEq "lookupPresence returns record" ann decoded
                                Left e -> do
                                    putStrLn ("  FAIL: lookupPresence: " ++ show e)
                                    pure False
                            badOwner <- lookupPresence (BS.replicate 32 0x99) now bytes
                            k4 <- assertEq "presence owner mismatch rejected"
                                (Left (RecordMalformed "presence owner mismatch")) badOwner
                            otherNs <- lookupPresence owner now (encodeRecord rec)
                            k5 <- assertEq "non-presence record rejected"
                                (Left (RecordMalformed "not a presence record")) otherNs
                            pol <- routingPolicy st msg
                            k6 <- assertEq "presence store stem-routed" DHTStemRoute pol
                            pure (a && b && c && d && k1 && k2 && k3 && k4 && k5 && k6)
                        other -> do
                            putStrLn ("  FAIL: presence FindValue returned " ++ show other)
                            pure False
                other -> do
                    putStrLn ("  FAIL: announcePresence produced " ++ show other)
                    pure False
  where
    isLeft (Left _) = True
    isLeft _ = False

-- | Presence publish/resolve round over the loopback RPC network.
testPresenceRound :: SignedRecord -> IO Bool
testPresenceRound rec = do
    let owner = srOwner rec
        capability = "presence-round-capability-0123456789"
        payload = BS.pack [0xCA, 0xFE]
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
    let sendRPC = mkLoopbackRPC nodesRef now
    pub <- publishPresence stA ownerSecret capability payload now sendRPC
    a <- assertEq "publishPresence contacted one peer" (Right 1) pub
    res <- resolvePresence stA owner capability now sendRPC
    b <- case res of
        Right r -> do
            b1 <- assertEq "resolved payload" payload (srPayload r)
            b2 <- assertEq "resolved namespace" presenceNamespace (srNamespace r)
            pure (b1 && b2)
        Left e -> do
            putStrLn ("  FAIL: resolvePresence: " ++ show e)
            pure False
    wrong <- resolvePresence stA (BS.replicate 32 0x99) capability now sendRPC
    c <- assertEq "owner pinning rejects substituted record"
        (Left (PresenceRecordError (RecordMalformed "presence owner mismatch"))) wrong
    missing <- resolvePresence stA owner "unknown-capability-xyz" now sendRPC
    d <- assertEq "unknown capability not found" (Left PresenceNotFound) missing
    pure (a && b && c && d)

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
