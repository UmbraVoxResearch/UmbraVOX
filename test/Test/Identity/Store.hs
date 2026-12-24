-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Identity.Store (MVP-ID-02).
module Test.Identity.Store (runTests) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception
    ( AsyncException(..), ErrorCall(..), IOException, SomeException, bracket, finally, throwIO, try )
import Control.Monad (forM, void)
import Data.Bits (xor, (.&.))
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Foreign.C.Error (eINVAL, eIO, eNOTSUP, errnoToIOError)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Map.Strict as Map
import System.Directory
    ( createDirectoryIfMissing, doesFileExist, listDirectory, removeDirectoryRecursive, renameFile )
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stdout)
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.Resource
    ( Resource(..), ResourceLimit(..), ResourceLimits(..), getResourceLimit, setResourceLimit )
import System.Posix.Signals (Handler(..), installHandler, sigXFSZ)

import Test.Util (assertEq, getProjectTmpDir, strToBS, together)
import UmbraVox.App.DurableFile (Steps(..), createFile, realSteps, replaceFile, syncDirectoryWith)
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
        , testStoreSettings (dir </> "settings.store") identity
        , testPayloadVersions identity
        , testPaddedPayload identity
        , testPaddedFile (dir </> "padded.store") identity
        , testBlockedPayload identity
        , testBlockedFile (dir </> "blocked.store") identity
        , testRelationshipPayload identity
        , testRelationshipMigration identity
        , testRelationshipStore (dir </> "relationship.store") identity
        , testFailedWrite (dir </> "full.store") identity
        , testDirSyncFailed (dir </> "sync.store") identity
        , testResetSyncFailed (dir </> "reset-sync.store") identity
        , testSaveThrows (dir </> "throws.store") identity
        , testSaveInterrupted (dir </> "killed.store") identity
        , testDurableSteps (dir </> "steps")
        , testBlockAddRace (dir </> "race.store") identity
        , testNoTempLeft (dir </> "full") identity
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
                            , scState = ContactAccepted, scCardToken = BS.empty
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

-- | Version 5 payloads end with the settings block; version 4 (no
-- settings), version 3 (no relay field) and version 2 (no DHT field)
-- payloads still decode; malformed DHT fields and trailing data are
-- refused.  With no settings, a version 5 payload is the version 4 bytes
-- plus one count byte 0.
testPayloadVersions :: IdentityKey -> IO Bool
testPayloadVersions identity = do
    let secret = BS.pack [1 .. 32]
    mWith <- encodeStorePayloadWith identity [] (Just secret)
    mWithout <- encodeStorePayloadWith identity [] Nothing
    mBad <- encodeStorePayloadWith identity [] (Just (BS.take 31 secret))
    a <- assertEq "31-byte DHT secret not encoded" Nothing mBad
    case (mWith, mWithout) of
        (Just pWith, Just pWithout) -> do
            b <- assertEq "version 5 payload" 5 (BS.head pWith)
            dWith <- decodeStorePayloadWith pWith
            c <- assertEq "version 5 decodes its DHT secret" (Just (Just secret))
                    (fmap (\(_, _, m) -> m) dWith)
            let v4With = BS.cons 4 (BS.init (BS.tail pWith))
            dV4 <- decodeStorePayloadWith v4With
            c4 <- assertEq "version 4 payload still decodes its DHT secret" (Just (Just secret))
                    (fmap (\(_, _, m) -> m) dV4)
            -- A version 2 payload: no DHT field at all.
            let v2 = BS.cons 2 (BS.init (BS.init (BS.tail pWithout)))
            d2 <- decodeStorePayloadWith v2
            d <- assertEq "version 2 payload still decodes, no DHT secret" (Just Nothing)
                    (fmap (\(_, _, m) -> m) d2)
            dTrail <- decodeStorePayloadWith (v2 <> BS.singleton 0)
            e <- assertEq "version 2 with trailing data refused" True (isNothingM dTrail)
            dShort <- decodeStorePayloadWith (BS.init v4With)
            f <- assertEq "truncated DHT secret refused" True (isNothingM dShort)
            dNoSettings <- decodeStorePayloadWith (BS.init pWith)
            f5 <- assertEq "version 5 without its settings block refused" True (isNothingM dNoSettings)
            dLen <- decodeStorePayloadWith
                (BS.init (BS.init pWithout) <> BS.singleton 16 <> BS.take 16 secret <> BS.singleton 0)
            g <- assertEq "DHT secret of another length refused" True (isNothingM dLen)
            dExtra <- decodeStorePayloadWith (pWith <> BS.singleton 0)
            h <- assertEq "version 5 with trailing data refused" True (isNothingM dExtra)
            dExtra4 <- decodeStorePayloadWith (v4With <> BS.singleton 0)
            h4 <- assertEq "version 4 with trailing data refused" True (isNothingM dExtra4)
            -- Without contacts versions 3 and 4 differ only in the version byte.
            d3 <- decodeStorePayloadWith (BS.cons 3 (BS.tail v4With))
            i <- assertEq "version 3 payload still decodes its DHT secret" (Just (Just secret))
                    (fmap (\(_, _, m) -> m) d3)
            j <- testV3Contact identity
            k <- testSettingsPayload identity
            pure (and [a, b, c, c4, d, e, f, f5, g, h, h4, i, j, k])
        _ -> putStrLn "  FAIL: payload encode" >> pure False
  where
    isNothingM :: Maybe x -> Bool
    isNothingM = maybe True (const False)

-- | A version 3 payload with a contact (no relay field) decodes with no
-- relays; the same bytes as version 4 are refused (the relay field is
-- missing).  The version 5 encoding ends with relayCount 0, dhtLen 0 and
-- the settings count 0.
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
                    , scRelays = [], scState = ContactAccepted, scCardToken = BS.empty }
            mP5 <- encodeStorePayloadWith identity [contact] Nothing
            case mP5 of
                Nothing -> putStrLn "  FAIL: v5 encode" >> pure False
                Just p5 -> do
                    -- v4 ends with relayCount 0 then dhtLen 0; v3 has only the dhtLen.
                    let p4 = BS.init (BS.tail p5)
                        v3 = BS.cons 3 (BS.init p4)
                        v4Short = BS.cons 4 (BS.init p4)
                    d3 <- decodeStorePayloadWith v3
                    d4 <- decodeStorePayloadWith v4Short
                    a <- assertEq "version 3 contact decodes without relays" (Just [[]])
                        (fmap (\(_, cs, _) -> map scRelays cs) d3)
                    b <- assertEq "version 4 without the relay field refused" True
                        (maybe True (const False) d4)
                    pure (a && b)

-- | Settings (payload version 5, owner decision 2026-12-17 S1): they round
-- trip; the encoding is canonical and bounded; a settings block in a
-- version 4 payload, keys out of order or repeated, a bad key, an
-- oversize value and too many settings are refused.
testSettingsPayload :: IdentityKey -> IO Bool
testSettingsPayload identity = do
    let settings = Map.fromList [("dht.consent", BS.singleton 1), ("reach", C8.pack "dusk")]
    mP <- encodeStorePayloadFull identity [] Nothing settings
    mBadKey <- encodeStorePayloadFull identity [] Nothing (Map.singleton "Bad Key" BS.empty)
    mLong <- encodeStorePayloadFull identity [] Nothing
        (Map.singleton "x" (BS.replicate (storeMaxSettingLen + 1) 0))
    mMany <- encodeStorePayloadFull identity [] Nothing
        (Map.fromList [ ("k" ++ show i, BS.empty) | i <- [1 .. storeMaxSettings + 1] ])
    a <- assertEq "invalid key, oversize value and too many settings not encoded"
        (True, True, True) (isNothingM mBadKey, isNothingM mLong, isNothingM mMany)
    case mP of
        Nothing -> putStrLn "  FAIL: settings encode" >> pure False
        Just p -> do
            d <- decodeStorePayloadFull p
            b <- assertEq "settings round trip" (Just settings) (fmap (\(_, _, _, m) -> m) d)
            -- The block: count 2, then "dht.consent" and "reach" in order.
            let entry k v = BS.singleton (fromIntegral (length k)) <> C8.pack k
                    <> BS.pack [0, fromIntegral (BS.length v)] <> v
                e1 = entry "dht.consent" (BS.singleton 1)
                e2 = entry "reach" (C8.pack "dusk")
                prefix = BS.take (BS.length p - 1 - BS.length e1 - BS.length e2) p
            c <- assertEq "the block is count, then entries in key order" True
                (prefix <> BS.singleton 2 <> e1 <> e2 == p)
            dSwap <- decodeStorePayloadFull (prefix <> BS.singleton 2 <> e2 <> e1)
            dDup <- decodeStorePayloadFull (prefix <> BS.singleton 2 <> e1 <> e1)
            dV4 <- decodeStorePayloadFull (BS.cons 4 (BS.tail p))
            dShortCount <- decodeStorePayloadFull (prefix <> BS.singleton 3 <> e1 <> e2)
            e <- assertEq "keys out of order, repeated, in a version 4 payload, or a wrong count refused"
                (True, True, True, True)
                (isNothingM dSwap, isNothingM dDup, isNothingM dV4, isNothingM dShortCount)
            pure (a && b && c && e)
  where
    isNothingM :: Maybe x -> Bool
    isNothingM = maybe True (const False)

-- | Version 6 (F7 in part): a payload padded to 4 KiB steps decodes as
-- its version 5 content; non-zero padding, a wrong length or a wrong pad
-- size is refused.
testPaddedPayload :: IdentityKey -> IO Bool
testPaddedPayload identity = do
    let settings = Map.fromList [("dht", BS.singleton 1), ("reach", BS.singleton 1)]
    mP <- encodeStorePayloadFull identity [] Nothing settings
    case mP >>= \p -> (,) p <$> padStorePayload p of
        Nothing -> putStrLn "  FAIL: padded payload encode" >> pure False
        Just (p, padded) -> do
            want <- decodeStorePayloadFull p
            got <- decodeStorePayloadFull padded
            let flipLast = BS.init padded <> BS.singleton 1
                lenPlus = BS.take 4 padded <> BS.singleton (BS.index padded 4 + 1) <> BS.drop 5 padded
                cut = BS.take (BS.length padded - 1) padded
                extra = padded <> BS.replicate storePadBlock 0
            bad <- mapM decodeStorePayloadFull [flipLast, lenPlus, cut, extra]
            a <- assertEq "padded payload: version 6, one 4 KiB step, same content"
                (6, storePadBlock, True) (BS.head padded, BS.length padded, fmap strip got == fmap strip want)
            b <- assertEq "non-zero pad, wrong length, short or long padding refused"
                [True, True, True, True] (map (maybe True (const False)) bad)
            c <- assertEq "a payload too large for the file is not padded" Nothing
                (padStorePayload (BS.cons 5 (BS.replicate storeMaxSize 0)))
            pure (a && b && c)
  where
    strip (_, cs, d, m) = (length cs, d, m)

-- | Version 7 (contact cards): the blocked list and the card token round
-- trip; a version 6 payload opens with neither; a repeated key, a short
-- token, a wrong count or trailing bytes are refused.
testBlockedPayload :: IdentityKey -> IO Bool
testBlockedPayload identity = do
    let bk i = BlockedKey (BS.replicate 32 i) (BS.replicate 32 (i + 100))
        token = BS.replicate cardTokenLen 7
        settings = Map.fromList [("reach", BS.singleton 1)]
    m7 <- encodeStorePayloadV7 identity [] Nothing settings [bk 1, bk 2] token
    m6 <- (>>= padStorePayload) <$> encodeStorePayloadFull identity [] Nothing settings
    case (m7, m6) of
        (Just p7, Just p6) -> do
            d7 <- decodeStorePayloadV7 p7
            d6 <- decodeStorePayloadV7 p6
            a <- assertEq "version 7: blocked keys and token kept, one 4 KiB step"
                (Just ([bk 1, bk 2], token), 7, storePadBlock)
                (fmap extras d7, BS.head p7, BS.length p7)
            b <- assertEq "version 6 opens with no blocked keys and no token"
                (Just ([], BS.empty)) (fmap extras d6)
            dup <- encodeStorePayloadV7 identity [] Nothing settings [bk 1, bk 1] token
            short <- encodeStorePayloadV7 identity [] Nothing settings [] (BS.take 8 token)
            c <- assertEq "a repeated blocked key or a short token is not written"
                (True, True) (isNothing' dup, isNothing' short)
            let n = fromIntegral (BS.index p7 4) + fromIntegral (BS.index p7 3) * 256 :: Int
                body = BS.take n (BS.drop 5 p7)
                cnt = BS.length body - (2 + 2 * 64 + 1 + cardTokenLen)
                badCount = BS.take cnt body <> BS.pack [0, 3] <> BS.drop (cnt + 2) body
                trailing = body <> BS.singleton 0
                repad b' = padStorePayloadAs7 b'
            bad <- mapM decodeStorePayloadV7 (maybe [] pure (repad badCount) ++ maybe [] pure (repad trailing))
            d <- assertEq "a wrong blocked count or trailing bytes refused"
                [True, True] (map isNothing' bad)
            pure (a && b && c && d)
        _ -> putStrLn "  FAIL: version 7 payload encode" >> pure False
  where
    extras (_, _, _, _, x) = x
    isNothing' :: Maybe x -> Bool
    isNothing' = maybe True (const False)
    -- A body padded as version 7, the way 'encodeStorePayloadV7' pads.
    padStorePayloadAs7 b' = fmap (\p -> BS.cons 7 (BS.drop 1 p)) (padStorePayload (BS.cons 5 b'))

-- | Blocking and the card token in a file: kept across an unlock, a key
-- blocked twice listed once, unblocked, the token replaced.
testBlockedFile :: FilePath -> IdentityKey -> IO Bool
testBlockedFile path identity = do
    pw <- fromByteString (strToBS "blocked store passphrase")
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: blocked store create: " ++ show e) >> pure False
        Right store -> do
            let k1 = BlockedKey (BS.replicate 32 1) (BS.replicate 32 2)
                k2 = BlockedKey (BS.replicate 32 3) (BS.replicate 32 4)
            r1 <- identityStoreBlock store k1
            r2 <- identityStoreBlock store k1
            r3 <- identityStoreBlock store k2
            r4 <- identityStoreSetCardToken store (BS.replicate cardTokenLen 9)
            rBad <- identityStoreSetCardToken store (BS.replicate 3 9)
            pw2 <- fromByteString (strToBS "blocked store passphrase")
            eAgain <- unlockIdentityStore path pw2
            case eAgain of
                Left e -> putStrLn ("  FAIL: blocked store unlock: " ++ show e) >> pure False
                Right again -> do
                    blocked <- identityStoreBlocked again
                    token <- identityStoreCardToken again
                    isB <- identityStoreIsBlocked again (BS.replicate 32 4)
                    _ <- identityStoreUnblock again (BS.replicate 32 2)
                    after <- identityStoreBlocked again
                    a <- assertEq "blocked keys and token kept across an unlock"
                        ([k1, k2], BS.replicate cardTokenLen 9, True) (blocked, token, isB)
                    b <- assertEq "blocking twice, unblocking, a bad token refused"
                        ([Right (), Right (), Right (), Right ()], [k2], True)
                        ([r1, r2, r3, r4], after, either (const True) (const False) rBad)
                    pure (a && b)

-- | The file's length does not follow a setting or its value (F7 in part).
testPaddedFile :: FilePath -> IdentityKey -> IO Bool
testPaddedFile path identity = do
    pw <- fromByteString (strToBS "padded store passphrase")
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: padded store create: " ++ show e) >> pure False
        Right store -> do
            size0 <- BS.length <$> BS.readFile path
            _ <- identityStoreSetSetting store "reach" (Just (BS.singleton 2))
            _ <- identityStoreSetSetting store "relays" (Just (C8.pack (replicate 300 'r')))
            size1 <- BS.length <$> BS.readFile path
            pw2 <- fromByteString (strToBS "padded store passphrase")
            eAgain <- unlockIdentityStore path pw2
            kept <- either (const (pure Nothing)) (`identityStoreSetting` "reach") eAgain
            assertEq "file length unchanged by settings; the setting kept"
                (size0, Just (BS.singleton 2)) (size1, kept)

-- | Settings in the store (S1): none in a new store; set, kept across an
-- unlock, removed; never on disk in plaintext; an invalid key refused
-- with nothing changed.
testStoreSettings :: FilePath -> IdentityKey -> IO Bool
testStoreSettings path identity = do
    pw <- fromByteString (strToBS "settings store passphrase")
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: settings store create: " ++ show e) >> pure False
        Right store -> do
            none <- identityStoreSettings store
            a <- assertEq "new store has no settings" Map.empty none
            let marker = C8.pack "settings-plaintext-marker"
            set1 <- identityStoreSetSetting store "dht.consent" (Just marker)
            bad <- identityStoreSetSetting store "Not A Key" (Just BS.empty)
            b <- assertEq "valid key saved, invalid key refused" (True, True)
                (either (const False) (const True) set1, either (const True) (const False) bad)
            raw <- BS.readFile path
            c <- assertEq "setting not on disk in plaintext" False (marker `BS.isInfixOf` raw)
            pw2 <- fromByteString (strToBS "settings store passphrase")
            eAgain <- unlockIdentityStore path pw2
            d <- case eAgain of
                Left err -> putStrLn ("  FAIL: settings store unlock: " ++ show err) >> pure False
                Right store2 -> do
                    kept <- identityStoreSettings store2
                    r <- identityStoreSetSetting store2 "dht.consent" Nothing
                    gone <- identityStoreSetting store2 "dht.consent"
                    assertEq "the setting survives an unlock and can be removed"
                        (Map.singleton "dht.consent" marker, True, Nothing)
                        (kept, either (const False) (const True) r, gone)
            pure (a && b && c && d)


------------------------------------------------------------------------
-- Relationship state (MVP-S04/S06, UVS-02; findings WF-01 to WF-04)
------------------------------------------------------------------------

-- | A contact with keys from @n@, in state @st@.
relContact :: Int -> ContactState -> Bool -> IO StoredContact
relContact n st verified = do
    keys <- generateIdentityKey (BS.replicate 32 (fromIntegral n)) (BS.replicate 32 (fromIntegral (n + 100)))
    mfp <- identityFingerprint (ikEd25519Public keys) (ikX25519Public keys)
    case mfp of
        Nothing -> error "relContact: fingerprint"
        Just fp -> pure StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public keys
            , scX25519Public = ikX25519Public keys, scName = Nothing, scVerified = verified
            , scEndpoints = [InvEndpoint "198.51.100.7" 7000], scCapability = BS.empty
            , scRelays = [], scState = st, scCardToken = BS.empty }

-- | Version 8 keeps the state, the verified flag and the card token; the
-- flag byte of a verified pending contact, an unknown flag and a card
-- token of a bad length are malformed; a verified pending contact cannot
-- be encoded.
testRelationshipPayload :: IdentityKey -> IO Bool
testRelationshipPayload identity = do
    pending <- (\c -> c { scCardToken = BS.replicate cardTokenLen 5 }) <$> relContact 11 ContactPending False
    accepted <- relContact 12 ContactAccepted False
    verified <- relContact 13 ContactAccepted True
    let contacts = [pending, accepted, verified]
    mP <- encodeStorePayloadV8 identity contacts Nothing Map.empty [] BS.empty
    mBad <- encodeStorePayloadV8 identity [pending { scVerified = True }] Nothing Map.empty [] BS.empty
    case mP of
        Nothing -> putStrLn "  FAIL: v8 encode" >> pure False
        Just p -> do
            d <- decodeStorePayloadV7 p
            a <- assertEq "version 8 round trip keeps state, verification and card token"
                (Just contacts) (fmap (\(_, cs, _, _, _) -> cs) d)
            b <- assertEq "verified-but-pending is not encodable" True (maybe True (const False) mBad)
            -- Corrupt the first contact's status byte: 1 (verified, pending) and 4 (unknown).
            let body = maybe BS.empty id (unpadV8 p)
                statusAt = 128 + 2 + 32 + 64 + 1
                setStatus v = repad (BS.take statusAt body <> BS.singleton v <> BS.drop (statusAt + 1) body)
            d1 <- decodeStorePayloadV7 (setStatus 1)
            d4 <- decodeStorePayloadV7 (setStatus 4)
            d2 <- decodeStorePayloadV7 (setStatus 2)
            c <- assertEq "status bytes 1 and 4 refused, 2 accepted" (True, True, True)
                (isNothingD d1, isNothingD d4, not (isNothingD d2))
            pure (a && b && c)
  where
    isNothingD = maybe True (const False)
    unpadV8 p = let n = foldl (\acc i -> acc * 256 + fromIntegral (BS.index p i)) 0 [1 .. 4 :: Int] :: Int
                in Just (BS.take n (BS.drop 5 p))
    repad body = let n = BS.length body
                     total = 1 + 4 + n
                     padded = ((total + storePadBlock - 1) `div` storePadBlock) * storePadBlock
                 in BS.singleton 8 <> BS.pack [ fromIntegral (n `div` 16777216), fromIntegral (n `div` 65536 `mod` 256)
                                               , fromIntegral (n `div` 256 `mod` 256), fromIntegral (n `mod` 256) ]
                    <> body <> BS.replicate (padded - total) 0

-- | Migration (FINISH-PRODUCTION-MVP.md section 8): a version 7 store's
-- verified contact opens accepted and verified; an unverified one opens
-- pending (never promoted by an upgrade).
testRelationshipMigration :: IdentityKey -> IO Bool
testRelationshipMigration identity = do
    old0 <- relContact 21 ContactAccepted False
    oldVerified0 <- relContact 22 ContactAccepted True
    let old = old0 { scCapability = BS.replicate 32 5 }
        oldVerified = oldVerified0 { scCapability = BS.replicate 32 6 }
    mP <- encodeStorePayloadV7 identity [old, oldVerified] Nothing Map.empty [] BS.empty
    case mP of
        Nothing -> putStrLn "  FAIL: v7 encode" >> pure False
        Just p -> do
            d <- decodeStorePayloadV7 p
            assertEq "version 7: unverified -> pending, verified -> accepted and verified, legacy capabilities dropped"
                (Just [(ContactPending, False, BS.empty), (ContactAccepted, True, BS.empty)])
                (fmap (\(_, cs, _, _, _) -> [ (scState c, scVerified c, scCapability c) | c <- cs ]) d)

-- | The store operations: only accepted contacts are listed as accepted,
-- verification needs acceptance, acceptance promotes a pending row in place
-- (keeping its name), adding it again changes nothing (WF-02), a
-- blocked identity cannot be accepted and blocking removes the row, and a
-- capability is kept for an accepted contact only.  Everything survives an
-- unlock.
testRelationshipStore :: FilePath -> IdentityKey -> IO Bool
testRelationshipStore path identity = do
    pw <- fromByteString (strToBS "relationship store passphrase")
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: relationship store create: " ++ show e) >> pure False
        Right store -> do
            p0 <- relContact 31 ContactPending False
            let p = p0 { scName = Just "carol", scCardToken = BS.replicate cardTokenLen 3 }
            q <- relContact 32 ContactPending False
            rAddP <- identityStoreAddPending store p
            rAddQ <- identityStoreAddPending store q { scVerified = True, scState = ContactAccepted }
            accepted0 <- identityStoreAcceptedContacts store
            rVerPending <- identityStoreMarkVerified store (scFingerprint p) True
            rCapPending <- identityStoreSetContactCapability store (scFingerprint p) (BS.replicate 32 8)
            a <- assertEq "pending rows: none accepted, verify and capability refused"
                (Right (), Right (), 0, Left StoreNotAccepted, Left StoreNotAccepted)
                (rAddP, rAddQ, length accepted0, rVerPending, rCapPending)
            -- Accepting promotes the pending row in place: name kept, token dropped.
            rAcc <- identityStoreAcceptContact store p { scName = Just "other", scVerified = True }
            cs1 <- identityStoreContacts store
            let p' = findFp (scFingerprint p) cs1
            b <- assertEq "accept promotes in place, keeps the local name, unverified, no token"
                (Right (), ContactAccepted, Just "carol", False, BS.empty, 2)
                (rAcc, scState p', scName p', scVerified p', scCardToken p', length cs1)
            rVer <- identityStoreMarkVerified store (scFingerprint p) True
            rCap <- identityStoreSetContactCapability store (scFingerprint p) (BS.replicate 32 8)
            -- Adding the accepted identity again changes nothing (WF-02).
            rAgain <- identityStoreAddPending store p
                { scEndpoints = [InvEndpoint "203.0.113.5" 7001], scName = Just "mallory" }
            cs2 <- identityStoreContacts store
            let p'' = findFp (scFingerprint p) cs2
            c <- assertEq "a second add keeps state, verification, name, endpoints and capability"
                (Right (), Right (), Left StoreDuplicateContact, ContactAccepted, True, Just "carol"
                , scEndpoints p', BS.replicate 32 8)
                (rVer, rCap, rAgain, scState p'', scVerified p'', scName p'', scEndpoints p'', scCapability p'')
            -- Block q: its row goes; accepting it is refused until unblocked.
            rBlock <- identityStoreBlock store (BlockedKey (scEd25519Public q) (scX25519Public q))
            rAccBlocked <- identityStoreAcceptContact store q
            rAddBlocked <- identityStoreAddPending store q
            cs3 <- identityStoreContacts store
            d <- assertEq "block removes the row; a blocked identity cannot be accepted or added"
                (Right (), Left StoreBlockedContact, Left StoreBlockedContact, [scFingerprint p])
                (rBlock, rAccBlocked, rAddBlocked, map scFingerprint cs3)
            pw2 <- fromByteString (strToBS "relationship store passphrase")
            eAgain <- unlockIdentityStore path pw2
            e <- case eAgain of
                Left err -> putStrLn ("  FAIL: relationship unlock: " ++ show err) >> pure False
                Right again -> do
                    accepted <- identityStoreAcceptedContacts again
                    assertEq "accepted and verified state survives an unlock"
                        [(scFingerprint p, True)] [ (scFingerprint x, scVerified x) | x <- accepted ]
            pure (a && b && c && d && e)
  where
    findFp fp cs = case [ x | x <- cs, scFingerprint x == fp ] of
        (x : _) -> x
        [] -> error "relationship test: contact missing"

-- | Run @act@ while no file of this process can grow past @n@ bytes, so
-- that a write fails part way as on a full disk (UAT-08, UAT-24).  Nothing
-- may be printed inside: the log is a file too.
withFileSizeLimit :: Integer -> IO a -> IO a
withFileSizeLimit n act = do
    hFlush stdout
    bracket (installHandler sigXFSZ Ignore Nothing)
            (\handler -> installHandler sigXFSZ handler Nothing) $ \_ ->
        bracket (getResourceLimit ResourceFileSize) (setResourceLimit ResourceFileSize) $ \old -> do
            setResourceLimit ResourceFileSize old { softLimit = ResourceLimit n }
            act

-- | A save that fails part way: accepting, verifying and blocking report
-- it, memory keeps what it had, the file is byte for byte the old one and
-- still unlocks.  The control is the same accept without the limit.
testFailedWrite :: FilePath -> IdentityKey -> IO Bool
testFailedWrite path identity = do
    pw <- fromByteString (strToBS "full disk passphrase")
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: full store create: " ++ show e) >> pure False
        Right store -> do
            peer <- generateIdentityKey (BS.pack [65 .. 96]) (BS.pack [97 .. 128])
            mfp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
            fp <- maybe (ioError (userError "no fingerprint")) pure mfp
            let row = StoredContact
                    { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
                    , scX25519Public = ikX25519Public peer, scName = Nothing, scVerified = False
                    , scEndpoints = [], scCapability = BS.empty, scRelays = []
                    , scState = ContactPending, scCardToken = BS.empty }
                key = BlockedKey (ikEd25519Public peer) (ikX25519Public peer)
            added <- identityStoreAddPending store row
            before <- BS.readFile path
            (accepted, blockedR, states, keys) <- withFileSizeLimit 64 $ do
                r1 <- identityStoreAcceptContact store row
                r2 <- identityStoreBlock store key
                cs <- identityStoreContacts store
                bs <- identityStoreBlocked store
                pure (r1, r2, map scState cs, bs)
            after <- BS.readFile path
            a <- assertEq "a failed save is reported for accept and for block"
                (Right (), True, True) (added, isWriteFailure accepted, isWriteFailure blockedR)
            b <- assertEq "memory keeps the pending row and blocks nothing" ([ContactPending], []) (states, keys)
            c <- assertEq "the stored file is byte for byte unchanged" True (before == after)
            pw2 <- fromByteString (strToBS "full disk passphrase")
            again <- unlockIdentityStore path pw2
            reopened <- either (const (pure [])) (fmap (map scState) . identityStoreContacts) again
            d <- assertEq "it still unlocks, the row still pending" [ContactPending] reopened
            ok <- identityStoreAcceptContact store row
            e <- assertEq "control: the same accept succeeds without the limit" (Right ()) ok
            pure (and [a, b, c, d, e])
  where
    isWriteFailure (Left (StoreWriteFailed _)) = True
    isWriteFailure _ = False

-- | Steps whose directory sync fails, as on a failing disk.
noDirSync :: Steps
noDirSync = realSteps { stepSyncDir = \_ -> ioError (userError "directory sync failed") }

openStore :: FilePath -> String -> IO (Either StoreError IdentityStore)
openStore path phrase = fromByteString (strToBS phrase) >>= unlockIdentityStore path

pendingRow :: IO (StoredContact, BlockedKey)
pendingRow = do
    peer <- generateIdentityKey (BS.pack [65 .. 96]) (BS.pack [97 .. 128])
    mfp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    fp <- maybe (ioError (userError "no fingerprint")) pure mfp
    pure ( StoredContact
             { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
             , scX25519Public = ikX25519Public peer, scName = Nothing, scVerified = False
             , scEndpoints = [], scCapability = BS.empty, scRelays = []
             , scState = ContactPending, scCardToken = BS.empty }
         , BlockedKey (ikEd25519Public peer) (ikX25519Public peer) )

-- | A save whose directory sync fails is a failed save (L22-13): memory
-- keeps what it had although the new file is in place, and the next
-- successful save makes the file agree with memory again.
testDirSyncFailed :: FilePath -> IdentityKey -> IO Bool
testDirSyncFailed path identity = do
    let phrase = "sync failure passphrase"
    pw <- fromByteString (strToBS phrase)
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: sync store create: " ++ show e) >> pure False
        Right store -> do
            (row, key) <- pendingRow
            added <- identityStoreAddPending store row
            let failing = identityStoreWithSteps noDirSync store
            accepted <- identityStoreAcceptContact failing row
            blockedR <- identityStoreBlock failing key
            states <- map scState <$> identityStoreContacts store
            keys <- identityStoreBlocked store
            a <- assertEq "a failed directory sync is a failed save"
                (Right (), True, True) (added, isWriteFailure accepted, isWriteFailure blockedR)
            b <- assertEq "memory keeps the pending row and blocks nothing" ([ContactPending], []) (states, keys)
            next <- identityStoreSetSetting store "name" (Just (strToBS "n"))
            again <- openStore path phrase
            onDisk <- either (const (pure ([], [])))
                (\s -> (,) <$> (map scState <$> identityStoreContacts s) <*> identityStoreBlocked s) again
            c <- assertEq "after the next save the file agrees with memory"
                (Right (), ([ContactPending], [])) (next, onDisk)
            pure (and [a, b, c])
  where
    isWriteFailure (Left (StoreWriteFailed _)) = True
    isWriteFailure _ = False

-- | The names of the contacts' states in memory and in the file.
memoryAndFile :: IdentityStore -> FilePath -> String -> IO ([ContactState], [ContactState])
memoryAndFile store path phrase = do
    here <- map scState <$> identityStoreContacts store
    again <- openStore path phrase
    there <- either (const (pure [])) (fmap (map scState) . identityStoreContacts) again
    pure (here, there)

-- | Any synchronous exception during a save is a failed save; an
-- asynchronous one passes.  Both leave memory equal to the file.
testSaveThrows :: FilePath -> IdentityKey -> IO Bool
testSaveThrows path identity = do
    let phrase = "throwing save passphrase"
    pw <- fromByteString (strToBS phrase)
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: throwing store create: " ++ show e) >> pure False
        Right store -> do
            (row, _) <- pendingRow
            _ <- identityStoreAddPending store row
            let throwing ex = identityStoreWithSteps realSteps { stepSyncFile = \_ _ -> throwIO ex } store
            sync <- try (identityStoreAcceptContact (throwing (ErrorCall "no random bytes")) row)
            a <- assertEq "a thrown error is a failed save" True (isFailed sync)
            b <- memoryAndFile store path phrase >>= assertEq "nothing changed" ([ContactPending], [ContactPending])
            killed <- try (identityStoreAcceptContact (throwing ThreadKilled) row)
            c <- assertEq "an asynchronous exception passes" (Left ThreadKilled) (either Left (const (Right ())) killed)
            d <- memoryAndFile store path phrase >>= assertEq "nothing changed" ([ContactPending], [ContactPending])
            good <- identityStoreAcceptContact store row
            e <- memoryAndFile store path phrase >>= assertEq "the next save works"
                ([ContactAccepted], [ContactAccepted])
            f <- assertEq "and says so" (Right ()) good
            pure (and [a, b, c, d, e, f])
  where
    isFailed :: Either SomeException (Either StoreError ()) -> Bool
    isFailed (Right (Left (StoreWriteFailed _))) = True
    isFailed _ = False

-- | A thread killed while it saves is stopped only after memory and file
-- agree.
testSaveInterrupted :: FilePath -> IdentityKey -> IO Bool
testSaveInterrupted path identity = do
    let phrase = "killed save passphrase"
    pw <- fromByteString (strToBS phrase)
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: killed store create: " ++ show e) >> pure False
        Right store -> do
            (row, _) <- pendingRow
            _ <- identityStoreAddPending store row
            inside <- newEmptyMVar
            release <- newEmptyMVar
            done <- newEmptyMVar
            let slow = identityStoreWithSteps realSteps
                    { stepRename = \from to -> putMVar inside () >> takeMVar release >> renameFile from to } store
            saver <- forkIO (void (identityStoreAcceptContact slow row) `finally` putMVar done ())
            takeMVar inside
            _ <- forkIO (killThread saver)
            threadDelay 100000
            putMVar release ()
            takeMVar done
            memoryAndFile store path phrase
                >>= assertEq "the save completed and memory has it" ([ContactAccepted], [ContactAccepted])

-- | A reset whose directory sync fails keeps the old identity in the file
-- as well as in memory, although the new one had been renamed into place.
testResetSyncFailed :: FilePath -> IdentityKey -> IO Bool
testResetSyncFailed path identity = do
    let phrase = "reset sync passphrase"
    pw <- fromByteString (strToBS phrase)
    eStore <- createIdentityStore path pw identity
    other <- generateIdentityKey (BS.pack [3 .. 34]) (BS.pack [35 .. 66])
    case eStore of
        Left e -> putStrLn ("  FAIL: reset store create: " ++ show e) >> pure False
        Right store -> do
            r <- identityStoreReplaceIdentity (identityStoreWithSteps noDirSync store) other
            again <- openStore path phrase
            let onDisk = either (const Nothing) (Just . ikX25519Public . identityStoreIdentity) again
            a <- assertEq "the reset is refused" True (either (const True) (const False) r)
            b <- assertEq "the file holds the old identity" (Just (ikX25519Public identity)) onDisk
            later <- identityStoreSetSetting store "name" (Just (strToBS "n"))
            c <- assertEq "the old handle still saves" (Right ()) later
            pure (and [a, b, c])

-- | The durable write: the order of its steps, the directories it creates,
-- a file system that cannot sync a directory, and what a failure leaves.
testDurableSteps :: FilePath -> IO Bool
testDurableSteps root = do
    createDirectoryIfMissing True root
    seen <- newIORef []
    let note x = modifyIORef seen (++ [x])
        target = root </> "new" </> "deeper" </> "file"
        content = strToBS "content"
        recording = Steps
            { stepSyncFile = \tmp _ -> do
                written <- BS.readFile tmp
                there <- doesFileExist target
                note ("sync file " ++ show (written == content, there))
            , stepRename = \from to -> note "rename" >> renameFile from to
            , stepSyncDir = \d -> doesFileExist target >>= \there -> note ("sync dir " ++ d ++ " " ++ show there) }
        fails = ioError (userError "step failed")
        attempt act = either (const False) (const True) <$> (try act :: IO (Either IOException ()))
    replaceFile recording "t.tmp" target content
    order <- readIORef seen
    a <- assertEq "write, sync, rename, then the directory and the parents of those created"
        ( [ "sync file (True,False)", "rename" ]
          ++ [ "sync dir " ++ d ++ " True" | d <- [root </> "new" </> "deeper", root </> "new", root] ] )
        order
    writeIORef seen []
    replaceFile recording "t.tmp" target content
    order2 <- readIORef seen
    b <- assertEq "an existing directory is synced alone"
        [ "sync file (True,True)", "rename", "sync dir " ++ (root </> "new" </> "deeper") ++ " True" ] order2
    let refuses errno = attempt (syncDirectoryWith (\_ -> ioError (errnoToIOError "sync" errno Nothing Nothing)) root)
    codes <- mapM refuses [eINVAL, eNOTSUP, eIO]
    c <- assertEq "EINVAL and ENOTSUP are no failure, EIO is" [True, True, False] codes
    let dir = takeDirectory target
    failed <- mapM (\steps -> attempt (replaceFile steps "t.tmp" target (strToBS "other")))
        [ realSteps { stepSyncFile = \_ _ -> fails }, realSteps { stepRename = \_ _ -> fails } ]
    old <- BS.readFile target
    left <- listDirectory dir
    d <- assertEq "a failed sync or rename keeps the old file and leaves nothing"
        ([False, False], content, ["file"]) (failed, old, left)
    made <- attempt (createFile noDirSync "t.tmp" (dir </> "key") content)
    left2 <- listDirectory dir
    e <- assertEq "a new file whose directory sync fails is not there" (False, ["file"]) (made, left2)
    first <- attempt (createFile realSteps "t.tmp" (dir </> "key") content)
    second <- attempt (createFile realSteps "t.tmp" (dir </> "key") (strToBS "other"))
    kept <- BS.readFile (dir </> "key")
    mode <- fileMode <$> getFileStatus (dir </> "key")
    f <- assertEq "a new file is owner-only and never overwritten"
        (True, False, content, 0o600) (first, second, kept, mode .&. 0o777)
    pure (and [a, b, c, d, e, f])

-- | A block made while the same identity is being added wins: never both.
testBlockAddRace :: FilePath -> IdentityKey -> IO Bool
testBlockAddRace path identity = do
    pw <- fromByteString (strToBS "race store passphrase")
    eStore <- createIdentityStore path pw identity
    peer <- generateIdentityKey (BS.pack [11 .. 42]) (BS.pack [51 .. 82])
    mfp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    case (eStore, mfp) of
        (Right store, Just fp) -> do
            let x = ikX25519Public peer
                contact = StoredContact
                    { scFingerprint = fp, scEd25519Public = ikEd25519Public peer, scX25519Public = x
                    , scName = Nothing, scVerified = False, scEndpoints = []
                    , scCapability = BS.empty, scRelays = []
                    , scState = ContactAccepted, scCardToken = BS.empty }
            both <- forM [1 .. 30 :: Int] $ \_ -> do
                _ <- identityStoreUnblock store x
                _ <- identityStoreRemoveContact store fp
                _ <- together
                    [ void (identityStoreSetCardToken store (BS.replicate 16 7))
                    , threadDelay 200 >> void (identityStoreBlock store (BlockedKey (ikEd25519Public peer) x))
                    , threadDelay 400 >> void (identityStoreAddContact store contact)
                    ]
                contacts <- identityStoreContacts store
                blocked <- identityStoreIsBlocked store x
                pure (blocked && any ((== fp) . scFingerprint) contacts)
            assertEq "race: rounds with a blocked contact stored" 0 (length (filter id both))
        _ -> putStrLn "  FAIL: race store setup" >> pure False

-- | A save that fails part way (no room) leaves only the old store file.
testNoTempLeft :: FilePath -> IdentityKey -> IO Bool
testNoTempLeft dir identity = do
    createDirectoryIfMissing True dir
    pw <- fromByteString (strToBS "temp file passphrase")
    let path = dir </> "identity.store"
    eStore <- createIdentityStore path pw identity
    case eStore of
        Left e -> putStrLn ("  FAIL: temp store create: " ++ show e) >> pure False
        Right store -> do
            before <- BS.readFile path
            r <- withFileSizeLimit 64 (identityStoreSetCardToken store (BS.replicate 16 9))
            after <- BS.readFile path
            left <- listDirectory dir
            a <- assertEq "no room: the save is refused" True (either (const True) (const False) r)
            b <- assertEq "no room: the store file is unchanged" True (before == after)
            c <- assertEq "no room: no temporary file is left" ["identity.store"] left
            pure (a && b && c)
