-- SPDX-License-Identifier: Apache-2.0
-- Test-only oracle/attack-input use of WARNING-annotated reference primitives; not production.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | End-to-end integration tests: PQXDH + Double Ratchet message flow,
-- out-of-order delivery, key exhaustion, and stealth address integration.
module Test.Integration (runTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import Test.Util
import UmbraVox.Crypto.Ed25519 (ed25519Sign)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.MLKEM (mlkemKeyGen, MLKEMEncapKey(..), MLKEMDecapKey)
import UmbraVox.Crypto.Signal.DoubleRatchet
    (RatchetState, ratchetInitAlice, ratchetInitBob,
     ratchetEncrypt, ratchetDecrypt, RatchetHeader)
import UmbraVox.Crypto.Signal.PQXDH (pqKeySignedMessage)
import UmbraVox.Crypto.Signal.PQXDH
    (PQPreKeyBundle(..), PQXDHResult(..),
     pqxdhInitiate, pqxdhRespond)
import UmbraVox.Crypto.Signal.X3DH
    (IdentityKey(..), generateIdentityKey, generateKeyPair,
     KeyPair(..), signPreKey)
import UmbraVox.Crypto.StealthAddress
    (generateStealthKeys, deriveStealthAddress, scanForPayment,
     StealthKeys(..), StealthAddress(..))

runTests :: IO Bool
runTests = do
    putStrLn "[Integration] Running PQXDH + DoubleRatchet tests..."
    r1 <- testPQXDHDoubleRatchet
    putStrLn "[Integration] Running session resumption test..."
    r2 <- testSessionResumption
    putStrLn "[Integration] Running out-of-order delivery test..."
    r3 <- testOutOfOrderDelivery
    putStrLn "[Integration] Running key exhaustion test..."
    r4 <- testKeyExhaustion
    putStrLn "[Integration] Running stealth address integration test..."
    r5 <- testStealthAddressIntegration
    let results = [r1, r2, r3, r4, r5]
        passed  = length (filter id results)
        total   = length results
    putStrLn $ "[Integration] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

------------------------------------------------------------------------
-- Session setup: PQXDH key exchange + Double Ratchet init
------------------------------------------------------------------------

-- | All key material needed for a PQXDH + Double Ratchet session.
data SessionSetup = SessionSetup
    { ssAliceIK    :: !IdentityKey
    , ssBobIK      :: !IdentityKey
    , ssSPKSecret  :: !ByteString
    , ssSPKPublic  :: !ByteString
    , ssEKSecret   :: !ByteString
    , ssMLKEMRand  :: !ByteString
    , ssPQDK       :: !MLKEMDecapKey
    , ssBundle     :: !PQPreKeyBundle
    , ssAliceDHSec :: !ByteString
    }

-- | Generate all key material from a deterministic PRNG.
makeSetup :: PRNG -> IO SessionSetup
makeSetup g0 = do
    let (aEdSec,  g1) = nextBytes 32 g0
        (aXSec,   g2) = nextBytes 32 g1
        (bEdSec,  g3) = nextBytes 32 g2
        (bXSec,   g4) = nextBytes 32 g3
        (spkSec,  g5) = nextBytes 32 g4
        (ekSec,   g6) = nextBytes 32 g5
        (mlkemD,  g7) = nextBytes 32 g6
        (mlkemZ,  g8) = nextBytes 32 g7
        (mlkRand, g9) = nextBytes 32 g8
        (aDHSec,  _)  = nextBytes 32 g9
    aliceIK <- generateIdentityKey aEdSec aXSec
    bobIK   <- generateIdentityKey bEdSec bXSec
    spkKP   <- generateKeyPair spkSec
    spkSig  <- signPreKey bobIK (kpPublic spkKP)
    let (pqEK, pqDK) = mlkemKeyGen mlkemD mlkemZ
        MLKEMEncapKey pqEKBytes = pqEK
    bobEdSec <- toByteString (ikEd25519Secret bobIK)
    let pqSig   = ed25519Sign bobEdSec (pqKeySignedMessage (ikEd25519Public bobIK) pqEKBytes)
        bundle  = PQPreKeyBundle
            { pqpkbIdentityKey     = ikX25519Public bobIK
            , pqpkbSignedPreKey    = kpPublic spkKP
            , pqpkbSPKSignature    = spkSig
            , pqpkbIdentityEd25519 = ikEd25519Public bobIK
            , pqpkbOneTimePreKey   = Nothing
            , pqpkbPQPreKey        = pqEK
            , pqpkbPQKeySignature  = pqSig
            }
    pure $ SessionSetup aliceIK bobIK spkSec (kpPublic spkKP)
                    ekSec mlkRand pqDK bundle aDHSec

-- | Run PQXDH and initialize Double Ratchet for both parties.
initSession :: SessionSetup -> IO (Maybe (RatchetState, RatchetState))
initSession ss = do
    mResult <- pqxdhInitiate (ssAliceIK ss) (ssBundle ss) (ssEKSecret ss) (ssMLKEMRand ss)
    case mResult of
        Nothing -> pure Nothing
        Just result -> do
            mBobSS <- pqxdhRespond (ssBobIK ss) (ssSPKSecret ss) Nothing
                    (ssPQDK ss) (ikX25519Public (ssAliceIK ss))
                    (pqxdhEphemeralKey result)
                    (pqxdhPQCiphertext result)
            case mBobSS of
                Nothing    -> pure Nothing  -- low-order point in PQXDH respond
                Just bobSS -> do
                    mAlice <- ratchetInitAlice (pqxdhSharedSecret result)
                             (ssSPKPublic ss) (ssAliceDHSec ss)
                    case mAlice of
                        Nothing    -> pure Nothing  -- low-order point in DH ratchet init
                        Just alice -> do
                            bob <- ratchetInitBob bobSS (ssSPKSecret ss)
                            pure (Just (alice, bob))

-- | Fixed session from seed 42.
setupFixedSession :: IO (Maybe (RatchetState, RatchetState))
setupFixedSession = do
    ss <- makeSetup (mkPRNG 42)
    initSession ss

------------------------------------------------------------------------
-- Test 1: PQXDH + DoubleRatchet — 100 bidirectional messages
------------------------------------------------------------------------

testPQXDHDoubleRatchet :: IO Bool
testPQXDHDoubleRatchet = do
    mSession <- setupFixedSession
    case mSession of
        Nothing -> putStrLn "  FAIL: PQXDH key agreement failed" >> pure False
        Just (alice0, bob0) -> do
            r <- exchangeMessages alice0 bob0 100 (mkPRNG 99)
            case r of
                Nothing -> putStrLn "  FAIL: bidi 100-msg exchange" >> pure False
                Just _  -> assertEq "PQXDH + DR: 100 bidirectional messages" True True

-- | Exchange n messages bidirectionally (alternating sender each round).
exchangeMessages :: RatchetState -> RatchetState -> Int -> PRNG
                 -> IO (Maybe (RatchetState, RatchetState))
exchangeMessages alice bob 0 _  = pure (Just (alice, bob))
exchangeMessages alice bob n g0 = do
    let (msg, g1) = nextBytesRange 1 64 g0
    if even n
        then do
            encR <- ratchetEncrypt alice msg
            case encR of
                Left _                     -> pure Nothing
                Right (alice', hdr, ct, tag) -> do
                    r <- ratchetDecrypt bob hdr ct tag
                    case r of
                        Right (Just (bob', pt)) | pt == msg -> exchangeMessages alice' bob' (n-1) g1
                        _ -> pure Nothing
        else do
            encR <- ratchetEncrypt bob msg
            case encR of
                Left _                    -> pure Nothing
                Right (bob', hdr, ct, tag) -> do
                    r <- ratchetDecrypt alice hdr ct tag
                    case r of
                        Right (Just (alice', pt)) | pt == msg -> exchangeMessages alice' bob' (n-1) g1
                        _ -> pure Nothing

------------------------------------------------------------------------
-- Test 2: Session resumption — state consistent after 50 messages
------------------------------------------------------------------------

testSessionResumption :: IO Bool
testSessionResumption = do
    mSession <- setupFixedSession
    case mSession of
        Nothing -> putStrLn "  FAIL: session setup failed" >> pure False
        Just (alice0, bob0) -> do
            r <- sendN alice0 bob0 50 (mkPRNG 200)
            case r of
                Nothing -> putStrLn "  FAIL: first 50 messages" >> pure False
                Just (a50, b50) -> do
                    r2 <- sendN a50 b50 10 (mkPRNG 300)
                    case r2 of
                        Nothing -> putStrLn "  FAIL: post-50 messages" >> pure False
                        Just _  -> assertEq "Session resumption after 50" True True

-- | Send n messages from sender to receiver.
sendN :: RatchetState -> RatchetState -> Int -> PRNG
      -> IO (Maybe (RatchetState, RatchetState))
sendN s r 0 _ = pure (Just (s, r))
sendN s r n g = do
    let (msg, g') = nextBytesRange 1 32 g
    encR <- ratchetEncrypt s msg
    case encR of
        Left _                 -> pure Nothing
        Right (s', hdr, ct, tag) -> do
            result <- ratchetDecrypt r hdr ct tag
            case result of
                Right (Just (r', pt)) | pt == msg -> sendN s' r' (n-1) g'
                _ -> pure Nothing

------------------------------------------------------------------------
-- Test 3: Out-of-order delivery — 10 messages delivered in reverse
------------------------------------------------------------------------

testOutOfOrderDelivery :: IO Bool
testOutOfOrderDelivery = do
    mSession <- setupFixedSession
    case mSession of
        Nothing -> putStrLn "  FAIL: session setup failed" >> pure False
        Just (alice0, bob0) -> do
            (_, batch) <- encryptBatch alice0 10 (mkPRNG 400)
            ok <- deliverAll bob0 (reverse batch)
            assertEq "Out-of-order: 10 msgs reversed" True ok

-- | Encrypt a batch of messages, collecting (header, ct, tag, plaintext).
encryptBatch :: RatchetState -> Int -> PRNG
             -> IO (RatchetState, [(RatchetHeader, ByteString, ByteString, ByteString)])
encryptBatch st 0 _ = pure (st, [])
encryptBatch st n g = do
    let (msg, g') = nextBytesRange 1 32 g
    encR <- ratchetEncrypt st msg
    case encR of
        Left _               -> pure (st, [])  -- counter exhausted; return state as-is
        Right (st', hdr, ct, tag) -> do
            (st'', rest) <- encryptBatch st' (n-1) g'
            pure (st'', (hdr, ct, tag, msg) : rest)

-- | Deliver messages in order, verifying each decrypts correctly.
deliverAll :: RatchetState -> [(RatchetHeader, ByteString, ByteString, ByteString)]
           -> IO Bool
deliverAll _ [] = pure True
deliverAll st ((hdr, ct, tag, expected):rest) = do
    r <- ratchetDecrypt st hdr ct tag
    case r of
        Right (Just (st', pt)) | pt == expected -> deliverAll st' rest
        _ -> pure False

------------------------------------------------------------------------
-- Test 4: Key exhaustion — 1001 messages in one direction
------------------------------------------------------------------------

testKeyExhaustion :: IO Bool
testKeyExhaustion = do
    mSession <- setupFixedSession
    case mSession of
        Nothing -> putStrLn "  FAIL: session setup failed" >> pure False
        Just (alice0, bob0) -> do
            r <- sendN alice0 bob0 1001 (mkPRNG 500)
            case r of
                Nothing -> putStrLn "  FAIL: key exhaustion at <1001" >> pure False
                Just _  -> assertEq "Key exhaustion: 1001 msgs" True True

------------------------------------------------------------------------
-- Test 5: Stealth address integration
------------------------------------------------------------------------

testStealthAddressIntegration :: IO Bool
testStealthAddressIntegration = do
    keys <- generateStealthKeys
    mAddr <- deriveStealthAddress (skScanPublic keys) (skSpendPublic keys)
    case mAddr of
        Nothing -> putStrLn "  FAIL: deriveStealthAddress returned Nothing" >> pure False
        Just addr -> do
            let result = scanForPayment
                    (skScanSecret keys)
                    (skSpendSecret keys)
                    (skSpendPublic keys)
                    (saEphemeral addr)
                    (saAddress addr)
            case result of
                Nothing -> putStrLn "  FAIL: stealth scan did not match" >> pure False
                Just spendKey -> do
                    ok1 <- assertEq "Stealth: scan matched" True True
                    ok2 <- assertEq "Stealth: spend key 32 bytes" 32 (BS.length spendKey)
                    pure (ok1 && ok2)
