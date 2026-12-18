-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Identity.Pin (MVP-ID-01).
module Test.Identity.Pin (runTests) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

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
        , testInvitationRoundtrip edPub xPub
        , testInvitationTamper xPub
        , testInvitationBadName xPub
        , testInvitationURIRoundtrip xPub
        , testInvitationURIBadScheme
        , testInvitationTooManyEndpoints xPub
        , testInvitationV1HasNoCapability xPub
        , testInvitationV2 edPub xPub
        , testInvitationV3 xPub
        , testControlPayloads
        , testAcceptNotice
        ]
    pure (and results)

-- | A version 1 invitation decodes with an empty capability (no presence slot).
testInvitationV1HasNoCapability :: ByteString -> IO Bool
testInvitationV1HasNoCapability xPub = do
    mInv <- signInvitation testSecret xPub Nothing []
    case mInv of
        Nothing -> pure False
        Just inv -> case encodeInvitation inv of
            Nothing -> pure False
            Just bytes -> do
                -- Wire constants: "UVINV1" magic, then the version byte.
                a <- assertEq "v1 version byte" True
                    (BS.index bytes (BS.length "UVINV1") == 1)
                mdec <- decodeInvitation bytes
                pure (a && fmap invCapability mdec == Just BS.empty)

-- | Invitation v2: the 32-byte presence capability is inside the signed body,
-- derived deterministically for one invitee, round-trips, and cannot be
-- altered or shortened without invalidating the invitation.
testInvitationV2 :: ByteString -> ByteString -> IO Bool
testInvitationV2 edPub xPub = do
    mfp <- identityFingerprint edPub xPub
    case mfp of
        Nothing -> pure False
        Just fp -> do
            cap <- deriveInvitationCapability testSecret fp
            capAgain <- deriveInvitationCapability testSecret fp
            a <- assertEq "capability deterministic" cap capAgain
            b <- assertEq "capability length" invitationCapabilityLen (BS.length cap)
            capOther <- deriveInvitationCapability testSecret (Fingerprint (BS.replicate 32 7))
            c <- assertEq "capability bound to invitee" False (cap == capOther)
            mBad <- signInvitationWith testSecret xPub Nothing [] (BS.pack [1 .. 16])
            d <- assertEq "16-byte capability rejected at signing" Nothing mBad
            mInv <- signInvitationWith testSecret xPub (Just "bob")
                [InvEndpoint "203.0.113.7" 8443] cap
            case mInv of
                Nothing -> pure False
                Just inv -> case encodeInvitation inv of
                    Nothing -> pure False
                    Just bytes -> do
                        e <- assertEq "v2 version byte" True
                            (BS.index bytes (BS.length "UVINV1") == 2)
                        mdec <- decodeInvitation bytes
                        f <- assertEq "v2 decode roundtrip" (Just inv) mdec
                        okv <- verifyInvitation inv
                        g <- assertEq "v2 verifyInvitation" True okv
                        let capPos = BS.length bytes - 64 - invitationCapabilityLen
                            tb = BS.index bytes capPos
                            tampered = BS.take capPos bytes
                                <> BS.singleton (tb `xor` 1)
                                <> BS.drop (capPos + 1) bytes
                        mdec2 <- decodeInvitation tampered
                        h <- assertEq "tampered capability rejected" Nothing mdec2
                        let short = BS.take (BS.length bytes - 1) bytes
                        mdec3 <- decodeInvitation short
                        i <- assertEq "truncated capability rejected" Nothing mdec3
                        pure (a && b && c && d && e && f && g && h && i)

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

testInvitationRoundtrip :: ByteString -> ByteString -> IO Bool
testInvitationRoundtrip edPub xPub = do
    let eps = [InvEndpoint "203.0.113.7" 8443, InvEndpoint "2001:db8::1" 8443]
    mInv <- signInvitation testSecret xPub (Just "alice") eps
    case mInv of
        Nothing -> do
            putStrLn "  FAIL: signInvitation returned Nothing"
            pure False
        Just inv -> do
            ok <- verifyInvitation inv
            a <- assertEq "verifyInvitation" True ok
            mfp <- invitationFingerprint inv
            b <- case mfp of
                Nothing -> pure False
                Just fp -> do
                    mfp2 <- identityFingerprint edPub xPub
                    pure (fmap (\f -> fingerprintsEqual fp f) mfp2 == Just True)
            case encodeInvitation inv of
                Nothing -> do
                    putStrLn "  FAIL: encodeInvitation returned Nothing"
                    pure False
                Just bytes -> do
                    mdec <- decodeInvitation bytes
                    c <- assertEq "decode roundtrip" (Just inv) mdec
                    pure (a && b && c)

testInvitationTamper :: ByteString -> IO Bool
testInvitationTamper xPub = do
    mInv <- signInvitation testSecret xPub Nothing []
    case mInv of
        Nothing -> pure False
        Just inv -> case encodeInvitation inv of
            Nothing -> pure False
            Just bytes -> do
                let pos = 8  -- first byte of the Ed25519 public key
                    b = BS.index bytes pos
                    tampered = BS.take pos bytes
                        <> BS.singleton (b `xor` 1)
                        <> BS.drop (pos + 1) bytes
                mdec <- decodeInvitation tampered
                assertEq "tampered invitation rejected" Nothing mdec

testInvitationBadName :: ByteString -> IO Bool
testInvitationBadName xPub = do
    mInv <- signInvitation testSecret xPub (Just "bad\nname") []
    -- Control characters are stripped rather than silently trusted; the
    -- resulting name must be the sanitized printable form.
    a <- case mInv of
        Nothing -> do
            putStrLn "  FAIL: sanitized name rejected outright"
            pure False
        Just inv -> assertEq "control characters sanitized"
            (Just "badname") (invName inv)
    b <- assertEq "sanitize rejects empty" Nothing (sanitizeDisplayName "   ")
    c <- assertEq "sanitize trims" (Just "alice") (sanitizeDisplayName "  alice  ")
    pure (a && b && c)

testInvitationURIRoundtrip :: ByteString -> IO Bool
testInvitationURIRoundtrip xPub = do
    mInv <- signInvitation testSecret xPub (Just "bob") [InvEndpoint "198.51.100.5" 9000]
    case mInv of
        Nothing -> pure False
        Just inv -> case invitationURI inv of
            Nothing -> do
                putStrLn "  FAIL: invitationURI returned Nothing"
                pure False
            Just uri -> do
                mdec <- parseInvitationURI uri
                assertEq "URI roundtrip" (Just inv) mdec

testInvitationURIBadScheme :: IO Bool
testInvitationURIBadScheme = do
    mdec <- parseInvitationURI "https://example.invalid/invite#00"
    assertEq "URI bad scheme rejected" Nothing mdec

testInvitationTooManyEndpoints :: ByteString -> IO Bool
testInvitationTooManyEndpoints xPub = do
    let eps = replicate (invitationMaxEndpoints + 1) (InvEndpoint "192.0.2.1" 8000)
    mInv <- signInvitation testSecret xPub Nothing eps
    assertEq "too many endpoints rejected" Nothing mInv

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn c (x:xs)
    | x == c = "" : splitOn c xs
    | otherwise = case splitOn c xs of
        (h:t) -> (x : h) : t
        [] -> [[x]]

-- | Invitation v3 (T04 item 5B): the relays the inviter waits at, inside
-- the signed body; at most 4, each with a host-name host and a 32-byte
-- key; they need the capability; no relays gives v2.
testInvitationV3 :: ByteString -> IO Bool
testInvitationV3 xPub = do
    let cap = BS.pack [1 .. 32]
        relay = InvRelay "relay.example" 7855 (BS.replicate 32 9)
        relay6 = InvRelay "[2001:db8::7]" 443 (BS.replicate 32 3)
    mInv <- signInvitationWithRelays testSecret xPub (Just "alice") [] cap [relay, relay6]
    mNoRelays <- signInvitationWithRelays testSecret xPub Nothing [] cap []
    mNoCap <- signInvitationWithRelays testSecret xPub Nothing [] BS.empty [relay]
    mFive <- signInvitationWithRelays testSecret xPub Nothing [] cap (replicate 5 relay)
    mBadHost <- signInvitationWithRelays testSecret xPub Nothing [] cap [relay { irHost = "a b" }]
    mBadKey <- signInvitationWithRelays testSecret xPub Nothing [] cap [relay { irKey = BS.pack [1] }]
    a <- assertEq "no relays: version 2; relays need the capability; 5, a bad host or key refused"
        (Just (Just 2), True, True, True, True)
        ( fmap (\i -> fmap (`BS.index` 6) (encodeInvitation i)) mNoRelays
        , isNothing' mNoCap, isNothing' mFive, isNothing' mBadHost, isNothing' mBadKey )
    case mInv >>= \i -> fmap ((,) i) (encodeInvitation i) of
        Nothing -> assertEq "v3 signed and encoded" True False
        Just (inv, bytes) -> do
            dec <- decodeInvitation bytes
            okv <- verifyInvitation inv
            b <- assertEq "v3 version byte, decode roundtrip, signature" (3, Just inv, True)
                (BS.index bytes 6, dec, okv)
            -- Flip a byte of the first relay key (just before the second
            -- relay and the signature): the signature fails.
            let keyAt = BS.length bytes - 64 - (1 + 13 + 2 + 32) - 5
                tampered = BS.take keyAt bytes
                    <> BS.singleton (BS.index bytes keyAt `xor` 1) <> BS.drop (keyAt + 1) bytes
            dt <- decodeInvitation tampered
            c <- assertEq "a tampered relay key refused" Nothing dt
            pure (a && b && c)
  where
    isNothing' = maybe True (const False)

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
