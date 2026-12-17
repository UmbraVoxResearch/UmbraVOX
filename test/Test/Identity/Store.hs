-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Identity.Store (MVP-ID-02).
module Test.Identity.Store (runTests) where

import Control.Exception (IOException, try)
import Data.Bits (xor, (.&.))
import qualified Data.ByteString as BS
import System.Directory
    ( createDirectoryIfMissing, removeDirectoryRecursive )
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus)

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Pin (InvEndpoint(..), InvRelay(..), identityFingerprint)
import UmbraVox.Identity.Store

runTests :: IO Bool
runTests = do
    putStrLn "Identity.Store"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "identity-store-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    let path = dir </> "identity.store"
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    results <- sequence
        [ testCreateUnlock path identity
        , testWrongPassphrase path
        , testContacts path identity
        , testIdentityBinding path identity
        , testTamper path
        , testTruncated path
        , testOversize path
        , testDHTSecret (dir </> "dht.store") identity
        , testPayloadVersions identity
        ]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    pure (and results)

-- | True when neither long-term secret appears verbatim in the file.
noPlaintext :: FilePath -> IdentityKey -> IO Bool
noPlaintext path identity = do
    raw <- BS.readFile path
    ed <- toByteString (ikEd25519Secret identity)
    x <- toByteString (ikX25519Secret identity)
    pure (not (BS.isInfixOf ed raw) && not (BS.isInfixOf x raw))

testCreateUnlock :: FilePath -> IdentityKey -> IO Bool
testCreateUnlock path identity = do
    pw <- fromByteString (strToBS "correct horse battery staple")
    eres <- createIdentityStore path pw identity
    case eres of
        Left e -> do
            putStrLn ("  FAIL: createIdentityStore: " ++ show e)
            pure False
        Right store -> do
            a <- assertEq "created store path" path (identityStorePath store)
            pw2 <- fromByteString (strToBS "correct horse battery staple")
            eunlock <- unlockIdentityStore path pw2
            case eunlock of
                Left e -> do
                    putStrLn ("  FAIL: unlock: " ++ show e)
                    pure False
                Right store2 -> do
                    b <- assertEq "restarted identity Ed25519 pub"
                        (ikEd25519Public identity) (ikEd25519Public (identityStoreIdentity store2))
                    mfp <- identityStoreFingerprint store2
                    c <- case mfp of
                        Nothing -> pure False
                        Just fp -> do
                            expected <- identityFingerprint
                                (ikEd25519Public identity) (ikX25519Public identity)
                            pure (expected == Just fp)
                    mode <- getFileStatus path
                    d <- assertEq "store file mode 0600" (0o600 :: Int)
                        (fromIntegral (fileMode mode .&. 0o777))
                    noPlain <- noPlaintext path identity
                    e <- assertEq "no plaintext secret on disk" True noPlain
                    pure (a && b && c && d && e)

-- | Assert that an unlock attempt fails with a specific error.  Written as
-- a pattern match because 'IdentityStore' deliberately has no Eq instance
-- (it holds a pinned secret and an IORef).
expectStoreError :: String -> StoreError -> Either StoreError IdentityStore -> IO Bool
expectStoreError label expected eres =
    case eres of
        Left e -> assertEq label expected e
        Right _ -> do
            putStrLn ("  FAIL: " ++ label ++ ": unlock unexpectedly succeeded")
            pure False

testWrongPassphrase :: FilePath -> IO Bool
testWrongPassphrase path = do
    pw <- fromByteString (strToBS "wrong passphrase")
    eres <- unlockIdentityStore path pw
    expectStoreError "wrong passphrase rejected" StoreWrongPassphrase eres

testContacts :: FilePath -> IdentityKey -> IO Bool
testContacts path _identity = do
    pw <- fromByteString (strToBS "correct horse battery staple")
    eStore <- unlockIdentityStore path pw
    case eStore of
        Left e -> do
            putStrLn ("  FAIL: contacts unlock: " ++ show e)
            pure False
        Right store -> do
            contactKeys <- generateIdentityKey (BS.pack [201 .. 232]) (BS.pack [100 .. 131])
            mfp <- identityFingerprint (ikEd25519Public contactKeys) (ikX25519Public contactKeys)
            case mfp of
                Nothing -> pure False
                Just fp -> do
                    let contact = StoredContact
                            { scFingerprint = fp
                            , scEd25519Public = ikEd25519Public contactKeys
                            , scX25519Public = ikX25519Public contactKeys
                            , scName = Just "bob"
                            , scVerified = False
                            , scEndpoints = [InvEndpoint "198.51.100.9" 8443]
                            , scCapability = BS.pack [70 .. 101]
                            , scRelays = []
                            }
                    eAdd <- identityStoreAddContact store contact
                    a <- assertEq "add contact" (Right ()) eAdd
                    eDup <- identityStoreAddContact store contact
                    b <- assertEq "duplicate contact rejected" (Left StoreDuplicateContact) eDup
                    -- MVP-NET-DHT: a capability that is neither empty nor 32 bytes is rejected.
                    eBadCap <- identityStoreAddContact store contact { scCapability = BS.pack [1 .. 16] }
                    b2 <- case eBadCap of
                        Left (StoreInvalidContact _) -> pure True
                        _ -> pure False
                    contacts <- identityStoreContacts store
                    c <- assertEq "contact count" 1 (length contacts)
                    eVer <- identityStoreMarkVerified store fp True
                    d <- assertEq "mark verified" (Right ()) eVer
                    contacts2 <- identityStoreContacts store
                    e <- assertEq "verified flag" True (map scVerified contacts2 == [True])
                    pw2 <- fromByteString (strToBS "correct horse battery staple")
                    eRestart <- unlockIdentityStore path pw2
                    f <- case eRestart of
                        Left _ -> pure False
                        Right s2 -> do
                            cs <- identityStoreContacts s2
                            -- The presence capability (payload v2) survives lock/unlock.
                            pure (length cs == 1 && map scVerified cs == [True]
                                && map scCapability cs == [BS.pack [70 .. 101]])
                    -- T04 item 5B: relays per contact (payload v4), bounded
                    -- and validated, survive lock/unlock.
                    let relay = InvRelay "relay.example" 7855 (BS.replicate 32 7)
                    eRel <- identityStoreSetContactRelays store fp [relay]
                    eTooMany <- identityStoreSetContactRelays store fp (replicate 5 relay)
                    eBadHost <- identityStoreSetContactRelays store fp [relay { irHost = "evil\ESC[2J" }]
                    eBadKey <- identityStoreSetContactRelays store fp [relay { irKey = BS.replicate 31 7 }]
                    pw3 <- fromByteString (strToBS "correct horse battery staple")
                    eRestart3 <- unlockIdentityStore path pw3
                    relaysKept <- case eRestart3 of
                        Left _ -> pure []
                        Right s3 -> concatMap scRelays <$> identityStoreContacts s3
                    r1 <- assertEq "contact relays set, then 5, a control-character host and a short key refused"
                        (True, True, True, True)
                        (eRel == Right (), isLeft' eTooMany, isLeft' eBadHost, isLeft' eBadKey)
                    r2 <- assertEq "contact relays survive unlock" [relay] relaysKept
                    eRem <- identityStoreRemoveContact store fp
                    g <- assertEq "remove contact" (Right ()) eRem
                    h <- do
                        cs <- identityStoreContacts store
                        assertEq "contact removed" 0 (length cs)
                    pure (a && b && b2 && c && d && e && f && g && h && r1 && r2)
  where
    isLeft' = either (const True) (const False)

testIdentityBinding :: FilePath -> IdentityKey -> IO Bool
testIdentityBinding path identity = do
    pw <- fromByteString (strToBS "correct horse battery staple")
    eStore <- unlockIdentityStore path pw
    case eStore of
        Left e -> do
            putStrLn ("  FAIL: binding unlock: " ++ show e)
            pure False
        Right store -> do
            ok <- identityStoreVerifyIdentity store
                (ikEd25519Public identity) (ikX25519Public identity)
            a <- case ok of
                Right _ -> do
                    putStrLn "  PASS: identity binding accepts matching pin"
                    pure True
                Left e -> do
                    putStrLn ("  FAIL: identity binding: " ++ show e)
                    pure False
            bad <- identityStoreVerifyIdentity store
                (ikEd25519Public identity) (BS.replicate 32 0xEE)
            b <- assertEq "identity binding rejects substituted key"
                (Left StoreIdentityMismatch) bad
            pure (a && b)

testTamper :: FilePath -> IO Bool
testTamper path = do
    raw <- BS.readFile path
    -- Flip a byte inside the ciphertext region (after magic+version+salt+nonce).
    let pos = 8 + 1 + 32 + 12 + 1
        b = BS.index raw pos
        tampered = BS.take pos raw <> BS.singleton (b `xor` 1) <> BS.drop (pos + 1) raw
    BS.writeFile path tampered
    pw <- fromByteString (strToBS "correct horse battery staple")
    eres <- unlockIdentityStore path pw
    expectStoreError "tampered store rejected" StoreWrongPassphrase eres

testTruncated :: FilePath -> IO Bool
testTruncated path = do
    raw <- BS.readFile path
    BS.writeFile path (BS.take 10 raw)
    pw <- fromByteString (strToBS "x")
    eres <- unlockIdentityStore path pw
    case eres of
        Left (StoreCorrupted _) -> do
            putStrLn "  PASS: truncated store rejected"
            pure True
        other -> do
            putStrLn ("  FAIL: truncated store: " ++ show other)
            pure False

testOversize :: FilePath -> IO Bool
testOversize path = do
    BS.writeFile path (BS.concat (replicate 2000 (BS.replicate 64 0)))
    pw <- fromByteString (strToBS "x")
    eres <- unlockIdentityStore path pw
    expectStoreError "oversized store rejected" StoreTooLarge eres

-- | The DHT node secret (payload version 3, owner decision 2026-12-16):
-- absent in a new store, kept across unlocks once set, never on disk in
-- plaintext, and refused unless exactly 32 bytes.
testDHTSecret :: FilePath -> IdentityKey -> IO Bool
testDHTSecret path identity = do
    pw <- fromByteString (strToBS "dht secret store passphrase")
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: dht store create: " ++ show e) >> pure False
        Right store -> do
            none <- identityStoreDHTSecret store
            a <- assertEq "new store has no DHT secret" Nothing none
            let secret = BS.pack [77 .. 108]
            short <- identityStoreSetDHTSecret store (BS.take 31 secret)
            b <- assertEq "31-byte DHT secret refused" True (either (const True) (const False) short)
            set <- identityStoreSetDHTSecret store secret
            c <- assertEq "DHT secret saved" True (either (const False) (const True) set)
            raw <- BS.readFile path
            d <- assertEq "DHT secret not on disk in plaintext" False (secret `BS.isInfixOf` raw)
            pw2 <- fromByteString (strToBS "dht secret store passphrase")
            eAgain <- unlockIdentityStore path pw2
            e <- case eAgain of
                Left err -> putStrLn ("  FAIL: dht store unlock: " ++ show err) >> pure False
                Right store2 -> do
                    kept <- identityStoreDHTSecret store2
                    assertEq "DHT secret survives unlock" (Just secret) kept
            pure (a && b && c && d && e)

-- | Version 4 payloads carry per-contact relays and the DHT secret; version
-- 3 (no relay field) and version 2 (no DHT field) payloads still decode;
-- malformed DHT fields and trailing data are refused.
testPayloadVersions :: IdentityKey -> IO Bool
testPayloadVersions identity = do
    let secret = BS.pack [1 .. 32]
    mWith <- encodeStorePayloadWith identity [] (Just secret)
    mWithout <- encodeStorePayloadWith identity [] Nothing
    mBad <- encodeStorePayloadWith identity [] (Just (BS.take 31 secret))
    a <- assertEq "31-byte DHT secret not encoded" Nothing mBad
    case (mWith, mWithout) of
        (Just pWith, Just pWithout) -> do
            b <- assertEq "version 4 payload" 4 (BS.head pWith)
            dWith <- decodeStorePayloadWith pWith
            c <- assertEq "version 4 decodes its DHT secret" (Just (Just secret))
                    (fmap (\(_, _, m) -> m) dWith)
            -- A version 2 payload: no DHT field at all.
            let v2 = BS.cons 2 (BS.init (BS.tail pWithout))
            d2 <- decodeStorePayloadWith v2
            d <- assertEq "version 2 payload still decodes, no DHT secret" (Just Nothing)
                    (fmap (\(_, _, m) -> m) d2)
            dTrail <- decodeStorePayloadWith (v2 <> BS.singleton 0)
            e <- assertEq "version 2 with trailing data refused" True (isNothingM dTrail)
            dShort <- decodeStorePayloadWith (BS.init pWith)
            f <- assertEq "truncated DHT secret refused" True (isNothingM dShort)
            dLen <- decodeStorePayloadWith (BS.init pWithout <> BS.singleton 16 <> BS.take 16 secret)
            g <- assertEq "DHT secret of another length refused" True (isNothingM dLen)
            dExtra <- decodeStorePayloadWith (pWith <> BS.singleton 0)
            h <- assertEq "version 4 with trailing data refused" True (isNothingM dExtra)
            -- Without contacts versions 3 and 4 differ only in the version byte.
            d3 <- decodeStorePayloadWith (BS.cons 3 (BS.tail pWith))
            i <- assertEq "version 3 payload still decodes its DHT secret" (Just (Just secret))
                    (fmap (\(_, _, m) -> m) d3)
            j <- testV3Contact identity
            pure (a && b && c && d && e && f && g && h && i && j)
        _ -> putStrLn "  FAIL: payload encode" >> pure False
  where
    isNothingM :: Maybe x -> Bool
    isNothingM = maybe True (const False)

-- | A version 3 payload with a contact (no relay field) decodes with no
-- relays; the same bytes as version 4 are refused (the relay field is
-- missing).
testV3Contact :: IdentityKey -> IO Bool
testV3Contact identity = do
    contactKeys <- generateIdentityKey (BS.pack [201 .. 232]) (BS.pack [100 .. 131])
    mfp <- identityFingerprint (ikEd25519Public contactKeys) (ikX25519Public contactKeys)
    case mfp of
        Nothing -> pure False
        Just fp -> do
            let contact = StoredContact
                    { scFingerprint = fp, scEd25519Public = ikEd25519Public contactKeys
                    , scX25519Public = ikX25519Public contactKeys, scName = Nothing
                    , scVerified = True, scEndpoints = [], scCapability = BS.pack [70 .. 101]
                    , scRelays = [] }
            mP4 <- encodeStorePayloadWith identity [contact] Nothing
            case mP4 of
                Nothing -> putStrLn "  FAIL: v4 encode" >> pure False
                Just p4 -> do
                    -- v4 ends with relayCount 0 then dhtLen 0; v3 has only the dhtLen.
                    let v3 = BS.cons 3 (BS.init (BS.tail p4))
                        v4Short = BS.cons 4 (BS.init (BS.tail p4))
                    d3 <- decodeStorePayloadWith v3
                    d4 <- decodeStorePayloadWith v4Short
                    a <- assertEq "version 3 contact decodes without relays" (Just [[]])
                        (fmap (\(_, cs, _) -> map scRelays cs) d3)
                    b <- assertEq "version 4 without the relay field refused" True
                        (maybe True (const False) d4)
                    pure (a && b)
