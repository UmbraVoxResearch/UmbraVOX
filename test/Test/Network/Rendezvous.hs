-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NumericUnderscores #-}
-- | Tests for UmbraVox.Network.Rendezvous (MVP-NET-03).
module Test.Network.Rendezvous (runTests) where

import Control.Monad (forM)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Word (Word64)

import Test.Util (assertEq, together)
import UmbraVox.Network.DHT.Record (SignedRecord(..), signRecord)
import UmbraVox.Network.Rendezvous

-- | Distinct owner secrets.
owner :: Int -> BS.ByteString
owner n = BS.pack (replicate 31 (fromIntegral n) <> [fromIntegral (n + 1)])

now :: Word64
now = 1_700_000_000

-- | Sign a fresh record for @ownerN@ in the service namespace.
mkRecord :: Int -> Word64 -> Word64 -> IO (Either () SignedRecord)
mkRecord ownerN ts expiry = do
    er <- signRecord (rvNamespace defaultRendezvousConfig) (owner ownerN) ts expiry
        (BS.pack [fromIntegral ownerN, 1, 2, 3])
    pure (either (const (Left ())) Right er)

unwrapRec :: IO (Either () SignedRecord) -> IO SignedRecord
unwrapRec action = do
    r <- action
    case r of
        Left () -> error "record signing failed"
        Right rec -> pure rec

runTests :: IO Bool
runTests = do
    putStrLn "Network.Rendezvous"
    putStrLn (replicate 40 '-')
    key <- rendezvousLookupKey (rvNamespace defaultRendezvousConfig) "cap-0123456789abcdef"
    rec1 <- unwrapRec (mkRecord 1 now (now + 600))
    results <- sequence
        [ testKeyDerivation
        , testRegisterLookup key rec1
        , testWrongNamespace key
        , testBadSignature key
        , testExpired key
        , testReplay key rec1
        , testQuota key
        , testRateLimit
        , testConcurrentRateLimit
        , testMalformed
        , testUnknownKey
        , testExpiredPruned key
        ]
    pure (and results)

testKeyDerivation :: IO Bool
testKeyDerivation = do
    k1 <- rendezvousLookupKey "rendezvous" "cap-abc"
    k2 <- rendezvousLookupKey "rendezvous" "cap-abc"
    k3 <- rendezvousLookupKey "rendezvous" "cap-other"
    a <- assertEq "key length" 32 (BS.length k1)
    b <- assertEq "key deterministic" k1 k2
    c <- assertEq "key differs by capability" True (k1 /= k3)
    pure (a && b && c)

testRegisterLookup :: BS.ByteString -> SignedRecord -> IO Bool
testRegisterLookup key rec = do
    st <- newRendezvousService defaultRendezvousConfig
    resp <- handleRendezvous st "source-a" (encodeRegister key rec) now
    a <- assertEq "register accepted" (Right OK) (decodeResponse resp)
    resp2 <- handleRendezvous st "source-a" (encodeLookup key) now
    b <- case decodeResponse resp2 of
        Right (Response [r]) -> assertEq "lookup returns record" rec r
        other -> do
            putStrLn ("  FAIL: lookup response: " ++ show other)
            pure False
    (keys, count) <- rendezvousStats st
    c <- assertEq "one key" 1 keys
    d <- assertEq "one record" 1 count
    pure (a && b && c && d)

testWrongNamespace :: BS.ByteString -> IO Bool
testWrongNamespace key = do
    st <- newRendezvousService defaultRendezvousConfig
    er <- signRecord "other-namespace" (owner 2) now (now + 600) (BS.pack [9])
    case er of
        Left _ -> do
            putStrLn "  FAIL: wrong namespace signing"
            pure False
        Right rec -> do
            resp <- handleRendezvous st "source-a" (encodeRegister key rec) now
            assertEq "wrong namespace rejected"
                (Right (Error RendezvousUnauthorized)) (decodeResponse resp)

testBadSignature :: BS.ByteString -> IO Bool
testBadSignature key = do
    st <- newRendezvousService defaultRendezvousConfig
    rec <- unwrapRec (mkRecord 3 now (now + 600))
    let sig = srSignature rec
        pos = 10
        b = BS.index sig pos
        forged = rec { srSignature = BS.take pos sig
            <> BS.singleton (b `xor` 1) <> BS.drop (pos + 1) sig }
    resp <- handleRendezvous st "source-a" (encodeRegister key forged) now
    assertEq "bad signature rejected"
        (Right (Error RendezvousUnauthorized)) (decodeResponse resp)

testExpired :: BS.ByteString -> IO Bool
testExpired key = do
    st <- newRendezvousService defaultRendezvousConfig
    rec <- unwrapRec (mkRecord 4 (now - 7200) (now - 3600))
    resp <- handleRendezvous st "source-a" (encodeRegister key rec) now
    assertEq "expired record rejected"
        (Right (Error RendezvousExpired)) (decodeResponse resp)

testReplay :: BS.ByteString -> SignedRecord -> IO Bool
testReplay key rec = do
    st <- newRendezvousService defaultRendezvousConfig
    _ <- handleRendezvous st "source-a" (encodeRegister key rec) now
    resp <- handleRendezvous st "source-a" (encodeRegister key rec) now
    assertEq "replayed registration rejected"
        (Right (Error RendezvousReplay)) (decodeResponse resp)

testQuota :: BS.ByteString -> IO Bool
testQuota key = do
    st <- newRendezvousService defaultRendezvousConfig
        { rvMaxRecordsPerKey = 2 }
    recA <- unwrapRec (mkRecord 10 now (now + 600))
    recB <- unwrapRec (mkRecord 11 now (now + 600))
    recC <- unwrapRec (mkRecord 12 now (now + 600))
    _ <- handleRendezvous st "s" (encodeRegister key recA) now
    _ <- handleRendezvous st "s" (encodeRegister key recB) now
    resp <- handleRendezvous st "s" (encodeRegister key recC) now
    assertEq "record quota enforced"
        (Right (Error RendezvousQuota)) (decodeResponse resp)

testRateLimit :: IO Bool
testRateLimit = do
    st <- newRendezvousService defaultRendezvousConfig
        { rvRateLimitPerMinute = 2 }
    key <- rendezvousLookupKey "rendezvous" "cap-rate"
    rec <- unwrapRec (mkRecord 20 now (now + 600))
    _ <- handleRendezvous st "noisy" (encodeRegister key rec) now
    _ <- handleRendezvous st "noisy" (encodeLookup key) now
    resp <- handleRendezvous st "noisy" (encodeLookup key) now
    a <- assertEq "rate limit enforced"
        (Right (Error RendezvousRateLimited)) (decodeResponse resp)
    -- A different source is unaffected.
    resp2 <- handleRendezvous st "quiet" (encodeLookup key) now
    b <- case decodeResponse resp2 of
        Right (Response _) -> pure True
        other -> do
            putStrLn ("  FAIL: other source response: " ++ show other)
            pure False
    pure (a && b)

-- | Requests of one source arriving at once are all counted.
testConcurrentRateLimit :: IO Bool
testConcurrentRateLimit = do
    over <- forM [1 .. 10 :: Int] $ \_ -> do
        st <- newRendezvousService defaultRendezvousConfig { rvRateLimitPerMinute = 20000 }
        let ask _ = handleRendezvous st "noisy" BS.empty now
            limited r = decodeResponse r == Right (Error RendezvousRateLimited)
        answers <- together (replicate 8 (mapM ask [1 .. 5000 :: Int]))
        pure (length (filter (not . limited) (concat answers)) - 20000)
    assertEq "race: requests let through over the limit" 0 (sum over)

testMalformed :: IO Bool
testMalformed = do
    st <- newRendezvousService defaultRendezvousConfig
    a <- assertEq "empty frame rejected" True (isMalformed (decodeRequest BS.empty))
    b <- assertEq "truncated frame rejected" True
        (isMalformed (decodeRequest (BS.pack (replicate 11 0))))
    c <- assertEq "unknown type rejected" True
        (isMalformed (decodeRequest ("UVREN1" <> BS.pack [1, 9, 0, 0, 0, 0])))
    d <- assertEq "wrong version rejected" True
        (isMalformed (decodeRequest ("UVREN1" <> BS.pack [2, 1, 0, 0, 0, 0])))
    e <- assertEq "service rejects malformed" True
        =<< (do resp <- handleRendezvous st "s" (BS.pack (replicate 12 0)) now
                pure (decodeResponse resp == Right (Error RendezvousMalformed)))
    pure (a && b && c && d && e)
  where
    isMalformed (Left RendezvousMalformed) = True
    isMalformed _ = False

testUnknownKey :: IO Bool
testUnknownKey = do
    st <- newRendezvousService defaultRendezvousConfig
    key <- rendezvousLookupKey "rendezvous" "cap-unknown"
    resp <- handleRendezvous st "s" (encodeLookup key) now
    assertEq "unknown key returns empty list"
        (Right (Response [])) (decodeResponse resp)

testExpiredPruned :: BS.ByteString -> IO Bool
testExpiredPruned key = do
    st <- newRendezvousService defaultRendezvousConfig
    rec <- unwrapRec (mkRecord 30 now (now + 60))
    _ <- handleRendezvous st "s" (encodeRegister key rec) now
    -- Advance well past the record expiry.
    resp <- handleRendezvous st "s" (encodeLookup key) (now + 3600)
    a <- assertEq "expired record pruned from lookup"
        (Right (Response [])) (decodeResponse resp)
    (keys, count) <- rendezvousStats st
    b <- assertEq "expired key removed" 0 keys
    c <- assertEq "no records remain" 0 count
    pure (a && b && c)
