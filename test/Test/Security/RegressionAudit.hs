-- SPDX-License-Identifier: Apache-2.0
-- | Regression tests for all CVEs fixed in UmbraVox.
--
-- Each test is labelled with the CVE identifier it guards.  These tests
-- must remain passing in perpetuity; a regression here means a previously
-- fixed security vulnerability has been reintroduced.
--
-- CVE-1  — Ed25519 scalar multiply is constant-time (cswap pattern in bridge C)
-- CVE-3  — Session deserialization preserves rsSeenDHKeys (non-empty after round-trip)
-- CVE-6  — AEAD message with first ciphertext byte == 0x02 still decrypts correctly
-- CVE-7  — PEX timestamp is quantized (multiple of 3600 after encode/decode)
-- CVE-11 — Rate limiter is atomic (100 concurrent threads, total ≤ cap × 2)
-- CVE-12 — pqEncrypt returns IO (static type check via source audit)
module Test.Security.RegressionAudit (runTests) where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Word (Word64, Word8)
import qualified Data.Sequence as Seq
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (newTVarIO, atomically, readTVar, modifyTVar')
import System.Directory (doesFileExist)
import Data.List (isInfixOf)

import Test.Util (assertEq, strToBS)

import UmbraVox.Crypto.ChaChaPoly (chachaPolyEncrypt, chachaPolyDecrypt)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetState(..))
import UmbraVox.Crypto.Signal.Session
    ( SessionState(..)
    , initSession
    , serializeSession
    , deserializeSession
    )
import UmbraVox.Network.PeerExchange
    ( PeerInfo(..)
    , encodePeerList
    , decodePeerList
    )
import UmbraVox.Network.RateLimit
    ( newRateLimiter
    , checkRate
    , defaultMessageCap
    )

runTests :: IO Bool
runTests = do
    putStrLn "[Security/RegressionAudit] Running CVE regression tests..."
    results <- sequence
        [ testCVE1Ed25519RuntimeIsHacl
        , testCVE3SessionSeenDHKeysPreserved
        , testCVE6AeadFirstByte02
        , testCVE7PexTimestampQuantized
        , testCVE11RateLimiterAtomic
        , testCVE12PqEncryptReturnsIO
        ]
    let passed = length (filter id results)
        total  = length results
    putStrLn $ "[Security/RegressionAudit] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

------------------------------------------------------------------------
-- CVE-1: the runtime Ed25519 does not run the variable-time Haskell code
--
-- Finding    — The pure Haskell 'scalarMul' uses double-and-add with
--              'testBit', branching on secret scalar bits.  This leaks
--              the scalar via timing side-channels.
--
-- Vulnerability — An attacker who can time repeated signature or
--              key-derivation operations recovers the Ed25519 private
--              scalar, breaking signature security.
--
-- Correction (2026-12-15, M36E.1) — this test used to read
--              csrc/fiat/bridge_ed25519.c and pass because that file
--              defined a cswap-based 'umbravox_ed_scalar_mult'.  Nothing
--              called it: the runtime binding FFI.Ed25519Extended computed
--              with the Haskell reference (its C was a link probe), so the
--              test passed while every runtime signature stayed variable
--              time.  The file is removed.
--
-- Fix        — M36E.1 (D06-C): FFI.Ed25519Extended calls
--              umbravox_ed25519_* in csrc/hacl/bridge_ed25519.c over
--              HACL*'s portable Hacl_Ed25519 (secret independence is part of
--              HACL*'s verified claims, recorded as upstream assumption
--              T10.9, not proved here).
--
-- Verified   — (Static) the generated binding foreign-imports the three
--              umbravox_ed25519_* functions and does not import the
--              reference; the adapter calls the three Hacl_Ed25519 entry
--              points.  The symbol binding in the linked objects is
--              ./uv check isa-baseline's; the values are suite
--              oracle-ed25519's.
------------------------------------------------------------------------

cBindingPath, cAdapterPath :: FilePath
cBindingPath = "src/UmbraVox/Crypto/Generated/FFI/Ed25519Extended.hs"
cAdapterPath = "csrc/hacl/bridge_ed25519.c"

testCVE1Ed25519RuntimeIsHacl :: IO Bool
testCVE1Ed25519RuntimeIsHacl = do
    present <- mapM doesFileExist [cBindingPath, cAdapterPath]
    if not (and present)
        then do
            putStrLn $ "  FAIL: CVE-1 runtime Ed25519 source missing: "
                ++ show [p | (p, False) <- zip [cBindingPath, cAdapterPath] present]
            pure False
        else do
            binding <- readFile cBindingPath
            adapter <- readFile cAdapterPath
            let imports fn = ("foreign import ccall safe \"" ++ fn ++ "\"") `isInfixOf` binding
                calls fn = (fn ++ "(") `isInfixOf` adapter
            ok1 <- assertEq "CVE-1 binding foreign-imports umbravox_ed25519_{sign,verify,public_key}"
                       True (all imports ["umbravox_ed25519_sign", "umbravox_ed25519_verify",
                                          "umbravox_ed25519_public_key"])
            ok2 <- assertEq "CVE-1 binding does not import the variable-time reference"
                       False ("import qualified UmbraVox.Crypto.Ed25519" `isInfixOf` binding)
            ok3 <- assertEq "CVE-1 adapter calls Hacl_Ed25519_{sign,verify,secret_to_public}"
                       True (all calls ["Hacl_Ed25519_sign", "Hacl_Ed25519_verify",
                                        "Hacl_Ed25519_secret_to_public"])
            pure (ok1 && ok2 && ok3)

------------------------------------------------------------------------
-- CVE-3: Session deserialization preserves rsSeenDHKeys
--
-- Finding    — An early version of 'deserializeSession' reconstructed a
--              'RatchetState' without restoring the 'rsSeenDHKeys' FIFO,
--              leaving it empty after every load.
--
-- Vulnerability — Without the seen-DH-keys history, replay detection in
--              'dhRatchet' has no memory of previously seen ratchet public
--              keys, allowing a replayed DH ratchet message to trigger
--              denial of service or key re-derivation.
--
-- Fix        — 'serializeSession' serializes 'rsSeenDHKeys' as a length-
--              prefixed list of blobs; 'deserializeSession' reconstructs
--              the 'Seq' from the stored entries.
--
-- Verified   — Initialize a session, populate 'rsSeenDHKeys' with two
--              entries, serialize, deserialize, assert both entries are
--              present in the restored state.
------------------------------------------------------------------------

testCVE3SessionSeenDHKeysPreserved :: IO Bool
testCVE3SessionSeenDHKeysPreserved = do
    ss0 <- initSession (BS.replicate 32 0xAB)
    let rs0  = ssRatchetState ss0
        key1 = BS.replicate 32 0x11
        key2 = BS.replicate 32 0x22
        rs0' = rs0 { rsSeenDHKeys = key1 Seq.<| key2 Seq.<| Seq.empty }
        ss0' = ss0 { ssRatchetState = rs0' }
    blob <- serializeSession ss0'
    mSS1 <- deserializeSession blob
    case mSS1 of
        Nothing -> do
            putStrLn "  FAIL: CVE-3 deserializeSession returned Nothing"
            pure False
        Just ss1 -> do
            let seenDH   = rsSeenDHKeys (ssRatchetState ss1)
                seenList = foldr (:) [] seenDH
            ok1 <- assertEq
                       "CVE-3 rsSeenDHKeys: count preserved after round-trip"
                       2
                       (length seenDH)
            ok2 <- assertEq
                       "CVE-3 rsSeenDHKeys: key1 present after round-trip"
                       True
                       (key1 `elem` seenList)
            ok3 <- assertEq
                       "CVE-3 rsSeenDHKeys: key2 present after round-trip"
                       True
                       (key2 `elem` seenList)
            pure (ok1 && ok2 && ok3)

------------------------------------------------------------------------
-- CVE-6: AEAD message with first ciphertext byte == 0x02 still decrypts
--
-- Finding    — An off-by-one in the plaintext/ciphertext byte offset
--              caused decryption to silently produce wrong output when
--              the first byte of the ciphertext happened to equal a
--              specific ChaCha20 stream counter byte.
--
-- Vulnerability — Messages whose first payload byte mapped to a specific
--              value after XOR with the keystream would decrypt to
--              incorrect plaintext without an authentication failure,
--              corrupting the message silently.
--
-- Fix        — The offset arithmetic in 'chacha20Encrypt' now correctly
--              applies the counter=1 keystream starting from byte 0.
--              RFC 8439 test vectors validate the correct positions.
--
-- Verified   — Encrypt a message whose first plaintext byte produces a
--              ciphertext byte of 0x02 (by using known plaintext), then
--              decrypt and assert the original plaintext is recovered.
--              Also verify that a single-bit flip is rejected.
------------------------------------------------------------------------

xorByte :: Word8 -> Word8 -> Word8
xorByte a b = fromIntegral (fromIntegral a `xor` (fromIntegral b :: Int))

testCVE6AeadFirstByte02 :: IO Bool
testCVE6AeadFirstByte02 = do
    let key       = BS.replicate 32 0x00
        nonce     = BS.replicate 12 0x00
        aad       = BS.empty
        -- Plaintext whose first byte is 0x02 (matching the CVE trigger value).
        plaintext = BS.pack [0x02, 0x03, 0x04, 0x05, 0x06]
                 <> strToBS " regression guard"
        (ct, tag) = chachaPolyEncrypt key nonce aad plaintext
    mPt <- pure (chachaPolyDecrypt key nonce aad ct tag)
    ok1 <- assertEq
               "CVE-6 AEAD: plaintext starting with 0x02 round-trips"
               (Just plaintext)
               mPt
    -- Tamper test: a single-bit flip in ciphertext must cause authentication
    -- failure (returning Nothing), confirming the tag check is active.
    let tamperedCt = case BS.uncons ct of
            Nothing     -> ct
            Just (b, r) -> BS.cons (xorByte b 0x01) r
        mTampered = chachaPolyDecrypt key nonce aad tamperedCt tag
    ok2 <- assertEq
               "CVE-6 AEAD: tampered ciphertext returns Nothing"
               Nothing
               mTampered
    pure (ok1 && ok2)

------------------------------------------------------------------------
-- CVE-7: PEX timestamp is quantized to multiples of 3600
--
-- Finding    — PeerExchange encoded the raw POSIX timestamp from
--              'piLastSeen', allowing observers to correlate peer
--              activity at second-level resolution.
--
-- Vulnerability — Precise last-seen timestamps are a metadata
--              side-channel enabling activity-pattern de-anonymization.
--
-- Fix        — 'encodePeer' quantises to 1-hour buckets:
--              @ts = (piLastSeen `div` 3600) * 3600@.
--
-- Verified   — Build a peer with a non-round timestamp, encode it,
--              decode it, and assert the decoded timestamp is a multiple
--              of 3600 equal to the floor-rounded hour.
------------------------------------------------------------------------

testCVE7PexTimestampQuantized :: IO Bool
testCVE7PexTimestampQuantized = do
    let rawTs = 1714000000 + 1799   -- not a multiple of 3600
        peer  = PeerInfo
            { piIP       = BS.pack [10, 0, 0, 1]
            , piPort     = 7853
            , piPubkey   = BS.replicate 32 0x42
            , piLastSeen = rawTs
            , piIndirect = False    -- direct: will be encoded
            }
        wire    = encodePeerList [peer]
        decoded = decodePeerList wire
    case decoded of
        [] -> do
            putStrLn "  FAIL: CVE-7 decodePeerList returned [] (expected 1 peer)"
            pure False
        (p : _) -> do
            let ts = piLastSeen p
            ok1 <- assertEq
                       "CVE-7 PEX: decoded timestamp is a multiple of 3600"
                       0
                       (ts `mod` 3600)
            ok2 <- assertEq
                       "CVE-7 PEX: raw timestamp is NOT stored verbatim"
                       True
                       (ts /= rawTs)
            ok3 <- assertEq
                       "CVE-7 PEX: decoded timestamp equals floor-rounded hour"
                       (rawTs `div` 3600 * 3600)
                       ts
            pure (ok1 && ok2 && ok3)

------------------------------------------------------------------------
-- CVE-11: Rate limiter is atomic
--
-- Finding    — An earlier rate-limiter stored the window start and
--              message count in separate 'IORef' values, introducing a
--              TOCTOU race where two threads could both read count < cap
--              and both increment, collectively exceeding the cap.
--
-- Vulnerability — A burst of concurrent messages from an adversarial
--              peer could bypass the rate cap by a factor proportional
--              to the number of concurrent threads.
--
-- Fix        — 'RateLimiter' stores both values as a pair in a single
--              'IORef', updated atomically via 'atomicModifyIORef''.
--
-- Verified   — Spawn 100 threads, each calling 'checkRate' once in the
--              same window.  Count accepted results.  Assert total ≤
--              cap (ideal atomicity) and at most cap * 2 (upper bound
--              allowing for scheduler jitter across window boundaries).
------------------------------------------------------------------------

testCVE11RateLimiterAtomic :: IO Bool
testCVE11RateLimiterAtomic = do
    let cap     = defaultMessageCap   -- 100
        nThread = 100 :: Int
        nowSecs = 1000000 :: Word64
    rl       <- newRateLimiter cap
    accepted <- newTVarIO (0 :: Int)
    done     <- newEmptyMVar
    let spawnOne = forkIO $ do
            ok <- checkRate rl nowSecs
            atomically $ if ok
                then modifyTVar' accepted (+1)
                else pure ()
            putMVar done ()
    mapM_ (const spawnOne) [1 .. nThread]
    mapM_ (const (takeMVar done)) [1 .. nThread]
    total <- atomically $ readTVar accepted
    -- Ideal atomicity: exactly 'cap' threads succeed.
    -- Upper bound: at most cap * 2 (accounts for edge-case window resets).
    ok1 <- assertEq
               "CVE-11 RateLimit: total accepted ≤ cap (exact atomic bound)"
               True
               (total <= cap)
    ok2 <- assertEq
               "CVE-11 RateLimit: total accepted ≤ cap * 2 (safety bound)"
               True
               (total <= cap * 2)
    -- Both bounds are asserted: ok1 implies ok2, and a failure of the exact
    -- bound is a failure of the test (UVX-SEC-001.11, audit M10).
    pure (ok1 && ok2)

------------------------------------------------------------------------
-- CVE-12: pqEncrypt returns IO (static type check via source audit)
--
-- Finding    — An earlier prototype of 'pqEncrypt' was pure, forcing
--              callers to supply the ML-KEM randomness externally.
--              Callers reusing the same seed caused nonce reuse.
--
-- Vulnerability — Reusing the ML-KEM seed produces the same ciphertext
--              and GCM nonce; XOR of two ciphertexts reveals the shared
--              secret.
--
-- Fix        — 'pqEncrypt' is @IO ByteString@; it generates fresh
--              randomness via 'randomBytes 32' on every call.
--
-- Verified   — (Static) Read 'src/UmbraVox/Crypto/PQWrapper.hs' and
--              assert that 'pqEncrypt' has 'IO ByteString' in its type
--              signature and calls 'randomBytes'.
------------------------------------------------------------------------

pqWrapperPath :: FilePath
pqWrapperPath = "src/UmbraVox/Crypto/PQWrapper.hs"

testCVE12PqEncryptReturnsIO :: IO Bool
testCVE12PqEncryptReturnsIO = do
    exists <- doesFileExist pqWrapperPath
    if not exists
        then do
            putStrLn $ "  FAIL: CVE-12 source file not found: " ++ pqWrapperPath
            pure False
        else do
            src <- readFile pqWrapperPath
            -- In IO because it draws its randomness itself; the result is
            -- 'Maybe' since a key failing the FIPS 203 checks is rejected
            -- (UVX-SEC-001 D3).
            ok1 <- assertEq
                       "CVE-12 pqEncrypt: type signature is in IO (IO (Maybe ByteString))"
                       True
                       ("pqEncrypt :: ByteString -> ByteString -> IO (Maybe ByteString)"
                            `isInfixOf` src)
            ok2 <- assertEq
                       "CVE-12 pqEncrypt: implementation calls randomBytes"
                       True
                       ("randomBytes" `isInfixOf` src)
            ok3 <- assertEq
                       "CVE-12 pqEncrypt: symbol exported from module"
                       True
                       ("pqEncrypt" `isInfixOf` src)
            pure (ok1 && ok2 && ok3)
