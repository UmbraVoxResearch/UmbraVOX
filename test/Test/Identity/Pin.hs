-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Identity.Pin (MVP-ID-01).
module Test.Identity.Pin (runTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString as BS
import Data.Maybe (isNothing)

import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Protocol.ControlPayload
import UmbraVox.Identity.Pin

-- | Deterministic Ed25519 secret for tests.
testSecret :: ByteString
testSecret = BS.pack [1 .. 32]

-- | Deterministic X25519 public key bytes (not a real DH key; the pin
-- module only requires 32 bytes).
testXPub :: ByteString
testXPub = BS.pack [101 .. 132]

runTests :: IO Bool
runTests = do
    putStrLn "Identity.Pin"
    putStrLn (replicate 40 '-')
    edPub <- Ed25519FFI.ed25519PublicKey testSecret
    let xPub = testXPub
    mfp <- identityFingerprint edPub xPub
    results <- sequence
        [ testFingerprintShape mfp
        , testFormatRoundtrip mfp
        , testParseRejects
        , testFingerprintEquality mfp
        , testSanitizeName
        , testCapabilityDerivation
        , testRelayCodec
        , testControlPayloads
        , testNameNotice
        , testAcceptNotice
        ]
    pure (and results)

testFingerprintShape :: Maybe Fingerprint -> IO Bool
testFingerprintShape mfp = case mfp of
    Nothing -> do
        putStrLn "  FAIL: identityFingerprint returned Nothing"
        pure False
    Just fp@(Fingerprint raw) -> do
        a <- assertEq "fingerprint length" 32 (BS.length raw)
        let grouped = formatFingerprint fp
        b <- assertEq "fingerprint group count" 16 (length (splitOn ':' grouped))
        c <- assertEq "short fingerprint length" 8 (length (shortFingerprint fp))
        pure (a && b && c)

testFormatRoundtrip :: Maybe Fingerprint -> IO Bool
testFormatRoundtrip mfp = case mfp of
    Nothing -> pure False
    Just fp -> do
        a <- assertEq "format/parse roundtrip" (Just fp) (parseFingerprint (formatFingerprint fp))
        b <- assertEq "parse rejects short" Nothing (parseFingerprint "abcd")
        c <- assertEq "parse rejects non-hex" Nothing
            (parseFingerprint (formatFingerprint fp ++ "zz"))
        d <- assertEq "parse rejects odd length" Nothing
            (parseFingerprint (replicate 63 'a'))
        e <- assertEq "parse rejects too short" Nothing
            (parseFingerprint (replicate 62 'a'))
        pure (a && b && c && d && e)

testParseRejects :: IO Bool
testParseRejects = do
    a <- assertEq "parse rejects empty" Nothing (parseFingerprint "")
    b <- assertEq "parse accepts 64 hex chars" True
        (case parseFingerprint (replicate 64 'a') of Just _ -> True; Nothing -> False)
    pure (a && b)

testFingerprintEquality :: Maybe Fingerprint -> IO Bool
testFingerprintEquality mfp = case mfp of
    Nothing -> pure False
    Just fp -> do
        other <- identityFingerprint (BS.replicate 32 0xAA) (BS.replicate 32 0xBB)
        let expected = case other of
                Just o -> not (fingerprintsEqual fp o)
                Nothing -> False
        a <- assertEq "distinct fingerprints differ" True expected
        b <- assertEq "same fingerprint equal" True (fingerprintsEqual fp fp)
        pure (a && b)

-- | Control characters are stripped, not trusted; the result is trimmed.
testSanitizeName :: IO Bool
testSanitizeName = do
    a <- assertEq "control characters stripped" (Just "badname") (sanitizeDisplayName "bad\nname")
    b <- assertEq "sanitize rejects empty" Nothing (sanitizeDisplayName "   ")
    c <- assertEq "sanitize trims" (Just "alice") (sanitizeDisplayName "  alice  ")
    pure (a && b && c)

-- | The contact capability is stored with contacts and names their relay and
-- presence slots, so its bytes must never change.  The expected value was
-- computed outside this code (Python hmac, HKDF-SHA-256 with an empty salt,
-- info "UmbraVox_InvitationCapability_v1" then the fingerprint).
testCapabilityDerivation :: IO Bool
testCapabilityDerivation = do
    cap <- deriveInvitationCapability testSecret (Fingerprint (BS.pack [201 .. 232]))
    other <- deriveInvitationCapability testSecret (Fingerprint (BS.replicate 32 0xAA))
    let expected = fromHex (C8.pack "a54ae3feb4f15f3e70659180cd0d2b6af8fcecd28fd095e05b6fcd12d40314b4")
    a <- assertEq "known answer" expected (Just cap)
    b <- assertEq "one per contact, 32 bytes" (True, invitationCapabilityLen)
        (cap /= other, BS.length other)
    pure (a && b)

-- | The relay list codec (store and relay notice): at most 4, a host-name
-- host, a port and a 32-byte key.
testRelayCodec :: IO Bool
testRelayCodec = do
    let relay = InvRelay "relay.example" 7855 (BS.replicate 32 9)
        relay6 = InvRelay "[2001:db8::7]" 443 (BS.replicate 32 3)
        refused = isNothing . encodeInvRelays
    a <- assertEq "round trip" (Just ([relay, relay6], BS.empty))
        (encodeInvRelays [relay, relay6] >>= parseInvRelays)
    b <- assertEq "5, a bad host, port or key refused" (True, True, True, True)
        ( refused (replicate 5 relay), refused [relay { irHost = "a b" }]
        , refused [relay { irPort = 0 }], refused [relay { irKey = BS.pack [1] }] )
    pure (a && b)

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn c (x:xs)
    | x == c = "" : splitOn c xs
    | otherwise = case splitOn c xs of
        (h:t) -> (x : h) : t
        [] -> [[x]]

-- | Control payloads: 0xFF-prefixed, never valid UTF-8 text; relay
-- notices decode strictly.
testControlPayloads :: IO Bool
testControlPayloads = do
    let relay = InvRelay "relay.example" 7855 (BS.replicate 32 9)
        notice = maybe BS.empty id (encodeRelayNotice [relay])
        empty = maybe BS.empty id (encodeRelayNotice [])
    a <- assertEq "notice roundtrip, empty notice, session start is control, text is not"
        (Just [relay], Just [], True, False, False)
        ( decodeRelayNotice notice, decodeRelayNotice empty
        , isControlPayload sessionStartPayload && isSessionStart sessionStartPayload
        , isControlPayload (BS.pack [104, 105])
        , isRelayNotice sessionStartPayload )
    b <- assertEq "trailing byte, truncation and 5 relays refused" (Nothing, Nothing, Nothing)
        ( decodeRelayNotice (notice <> BS.singleton 0)
        , decodeRelayNotice (BS.init notice)
        , encodeRelayNotice (replicate 5 relay) )
    pure (a && b)

-- | The name notice (L22-22): 1 to 64 printable bytes, exact length.
testNameNotice :: IO Bool
testNameNotice = do
    let tag = BS.pack [0xFF, 0x55, 0x56, 0x44, 0x4E, 0x01]
        raw len body = tag <> BS.singleton len <> BS.pack body
        a64 = replicate 64 'a'
    a <- assertEq "1 and 64 round trip; 0 and 65 are not encoded"
        (Just "a", Just a64, Nothing, Nothing, Just 71)
        ( encodeNameNotice "a" >>= decodeNameNotice, encodeNameNotice a64 >>= decodeNameNotice
        , encodeNameNotice "", encodeNameNotice (a64 ++ "a"), BS.length <$> encodeNameNotice a64 )
    b <- assertEq "refused: len 0 or 65, wrong total, control, non-ASCII, padding, edge space, version"
        (replicate 10 Nothing)
        (map decodeNameNotice
            [ raw 0 [], raw 65 (replicate 65 97), raw 2 [97], raw 1 [97, 98], raw 1 [27], raw 1 [0xE9]
            , raw 2 [97, 32], raw 1 [10], BS.pack [0xFF, 0x55, 0x56, 0x44, 0x4E, 0x02, 1, 97], tag ])
    pure (a && b)

-- | The acceptance notice (MVP-S05; wire value pending T01/T03 review):
-- exactly the 6-byte tag and a 32-byte capability; anything else is
-- refused, and it is a control payload that no other parser takes.
testAcceptNotice :: IO Bool
testAcceptNotice = do
    let cap = BS.replicate 32 7
        notice = maybe BS.empty id (encodeAcceptNotice cap)
    assertEq "acceptance notice: 38 bytes round trip; short/long/other caps and truncations refused"
        ( 38, Just cap, True, True, False, False
        , (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing) )
        ( BS.length notice, decodeAcceptNotice notice
        , isControlPayload notice, isAcceptNotice notice
        , isRelayNotice notice, isSessionStart notice
        , ( encodeAcceptNotice (BS.replicate 31 7), encodeAcceptNotice (BS.replicate 33 7)
          , decodeAcceptNotice (BS.take 37 notice), decodeAcceptNotice (notice <> BS.singleton 0)
          , decodeAcceptNotice (BS.take 6 notice), decodeAcceptNotice (BS.drop 1 notice) ) )
