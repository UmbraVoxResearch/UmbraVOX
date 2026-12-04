-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE NumericUnderscores #-}
-- | Tests for UmbraVox.Network.Rendezvous.Client (MVP-NET-03).
--
-- Exercises the untrusted-service boundary: every record returned by a
-- rendezvous service must be re-verified (signature, namespace, freshness)
-- before an endpoint hint is usable, and every frame must be bounded.
module Test.Network.RendezvousClient (runTests) where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Word (Word64)

import Test.Util (assertEq)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.DHT.Record
    ( SignedRecord(..), signRecord, verifyRecord )
import UmbraVox.Network.Rendezvous
    ( RendezvousConfig(..), RendezvousRequest(..), decodeRequest
    , defaultRendezvousConfig )
import UmbraVox.Network.Rendezvous.Client

now :: Word64
now = 1_700_000_000

ownerSecret :: BS.ByteString
ownerSecret = BS.pack [7 .. 38]

mkRecord :: BS.ByteString -> Word64 -> Word64 -> IO SignedRecord
mkRecord ns ts expiry = do
    er <- signRecord ns ownerSecret ts expiry (BS.pack [1, 2, 3])
    case er of
        Left e -> error ("mkRecord: " ++ show e)
        Right r -> pure r

runTests :: IO Bool
runTests = do
    putStrLn "Network.Rendezvous.Client"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testEndpointCodec
        , testFrameHeader
        , testLookupFrameDecodes
        , testVerifiedRecords
        ]
    pure (and results)

-- | Endpoint payload round-trips and rejects malformed input.
testEndpointCodec :: IO Bool
testEndpointCodec = do
    let ep = InvEndpoint "198.51.100.7" 8443
        encoded = encodeEndpointPayload ep
    a <- assertEq "endpoint roundtrip" (Just ep) (decodeEndpointPayload encoded)
    b <- assertEq "bad magic rejected" Nothing
        (decodeEndpointPayload (BS.pack [88, 86, 69, 80, 1, 1, 1] <> BS.pack [0]))
    c <- assertEq "truncated rejected" Nothing
        (decodeEndpointPayload (BS.take 5 encoded))
    d <- assertEq "empty host rejected" Nothing
        (decodeEndpointPayload ("UVEP1" <> BS.pack [1, 0, 0, 0]))
    e <- assertEq "bad version rejected" Nothing
        (decodeEndpointPayload ("UVEP1" <> BS.pack [2, 3, 120, 121, 122, 0, 1]))
    pure (a && b && c && d && e)

-- | Frame header parsing is strict on magic, version and the size bound.
testFrameHeader :: IO Bool
testFrameHeader = do
    let payload = BS.pack [1, 2, 3]
        frame = buildFrame 2 payload
    a <- case parseFrameHeader frame of
        Just (ty, len) -> do
            ok1 <- assertEq "frame type" 2 ty
            ok2 <- assertEq "frame length" 3 len
            pure (ok1 && ok2)
        Nothing -> do
            putStrLn "  FAIL: valid frame header rejected"
            pure False
    b <- assertEq "truncated header rejected" Nothing (parseFrameHeader (BS.take 11 frame))
    c <- assertEq "bad magic rejected" Nothing
        (parseFrameHeader ("XXXXX1" <> BS.pack [1, 1, 0, 0, 0, 0]))
    d <- assertEq "bad version rejected" Nothing
        (parseFrameHeader ("UVREN1" <> BS.pack [2, 1, 0, 0, 0, 0]))
    e <- assertEq "oversized payload rejected" Nothing
        (parseFrameHeader ("UVREN1" <> BS.pack [1, 1, 0, 0, 0xFF, 0xFF]))
    pure (a && b && c && d && e)

-- | A built lookup frame decodes as a lookup request with the same key.
testLookupFrameDecodes :: IO Bool
testLookupFrameDecodes = do
    let key = BS.replicate 32 0xAB
        frame = buildFrame 2 key
    case decodeRequest frame of
        Right (Lookup k) -> assertEq "lookup frame key" key k
        other -> do
            putStrLn ("  FAIL: lookup frame decode: " ++ show other)
            pure False

-- | Only fresh, correctly signed records in the expected namespace are
-- returned; poisoned records are dropped, not fatal.
testVerifiedRecords :: IO Bool
testVerifiedRecords = do
    let cfg = defaultRendezvousConfig
    good <- mkRecord (rvNamespace cfg) now (now + 600)
    otherNs <- mkRecord "other-namespace" now (now + 600)
    expired <- mkRecord (rvNamespace cfg) (now - 7200) (now - 3600)
    let tampered = good { srSignature = BS.take 10 (srSignature good)
            <> BS.singleton (BS.index (srSignature good) 10 `xor` 1)
            <> BS.drop 11 (srSignature good) }
    kept <- verifiedLookupRecords cfg now [good, otherNs, expired, tampered]
    a <- assertEq "one valid record kept" 1 (length kept)
    b <- case kept of
        [r] -> assertEq "valid record preserved" good r
        _ -> do
            putStrLn "  FAIL: wrong record kept"
            pure False
    -- A record that is valid but outside the expected namespace is dropped
    -- even when its signature verifies.
    okSig <- verifyRecord otherNs now
    c <- assertEq "other-namespace record has a valid signature" (Right ()) okSig
    pure (a && b && c)
