-- SPDX-License-Identifier: Apache-2.0
-- | Bootstrap lists in the identity store (payload version 9) and the nodes
-- a DHT start takes from them.
module Test.Identity.BootstrapStore (runTests) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Word (Word64, Word8)
import System.Directory
    ( createDirectoryIfMissing, removeDirectoryRecursive, removeFile )
import System.FilePath ((</>))

import Test.Util
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519
import qualified UmbraVox.Crypto.Generated.FFI.GCM as GCMFFI
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapStore
import UmbraVox.Identity.BootstrapTrust
import UmbraVox.Identity.Pin (InvEndpoint(..), identityFingerprint, toHex)
import UmbraVox.Identity.Store
import UmbraVox.Network.BootstrapPeers

runTests :: IO Bool
runTests = do
    putStrLn "[Bootstrap-Runtime] Running bootstrap storage and peer tests..."
    dir <- (</> "bootstrap-store-test") <$> getProjectTmpDir
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    results <- sequence
        [ testEncoding
        , testImportRules
        , testEffectiveNodes
        , testNames
        , testSources
        , testMigration identity
        , testStoreFile (dir </> "lists.store") identity
        , testBadFiles (dir </> "bad.store") identity
        , testOutdated (dir </> "old.store") identity
        ]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    let passed = length (filter id results)
    putStrLn $ "[Bootstrap-Runtime] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

t0, day :: Word64
t0 = 1800000000
day = 86400

entry :: String -> Word8 -> Entry
entry host k = Entry host 7854 (BS.replicate 32 k) "op"

specOf :: String -> Word8 -> String
specOf host k = host ++ ":7854#" ++ toHex (BS.replicate 32 k)

-- | A signed list of one signer (@n@ picks the key): its bytes and contents.
listOf :: Word8 -> Word64 -> [Entry] -> [Entry] -> IO (ByteString, Manifest)
listOf n number peers relays = do
    let m = Manifest BS.empty number t0 (t0 + 30 * day) "list" peers relays Nothing
    bytes <- signManifest (BS.replicate 32 n) m >>= maybe (ioError (userError "refused")) pure
    decoded <- decodeManifest bytes >>= either (ioError . userError . show) pure
    pure (bytes, decoded)

imported :: (ByteString, Manifest) -> (Int, Int) -> BootstrapState -> IO BootstrapState
imported (bytes, m) (peers, relays) s =
    either (ioError . userError . show) pure
        (importList t0 True bytes m (fromIntegral peers, fromIntegral relays) s)

mixed :: [Entry]
mixed = [entry "1.1.1.1" 1, entry "192.168.1.5" 2, entry "seed.example" 3]

sample :: IO BootstrapState
sample = do
    a <- listOf 1 1 mixed [entry "9.9.9.9" 4]
    s <- imported a (7, 0) emptyBootstrap
    maybe (ioError (userError "typed")) pure (addTyped (entry "10.0.0.9" 9) s)

testEncoding :: IO Bool
testEncoding = do
    s <- sample
    let bytes = encodeBootstrap s
    a <- decodeBootstrap bytes >>= assertEq "round trip" (Just s)
    b <- decodeBootstrap (encodeBootstrap emptyBootstrap) >>= assertEq "empty" (Just emptyBootstrap)
    cuts <- mapM (\n -> decodeBootstrap (BS.take n bytes)) [0 .. BS.length bytes - 1]
    c <- assertEq "every truncation refused" True (all (== Nothing) cuts)
    d <- decodeBootstrap (bytes <> BS.singleton 0) >>= assertEq "trailing byte refused" Nothing
    -- A changed signature byte, a tick past the list, a list twice.
    list <- case bsLists s of
        (l : _) -> pure l
        [] -> ioError (userError "no list")
    let flipped = s { bsLists = [list { slBytes = BS.init (slBytes list) <> BS.singleton 0 }] }
        beyond = s { bsLists = [list { slPeerTicks = 8 }] }
        twice = s { bsLists = [list, list] }
    bad <- mapM (decodeBootstrap . encodeBootstrap) [beyond, twice]
    e <- assertEq "tick past the list, duplicate signer refused" (replicate 2 Nothing) bad
    f <- decodeBootstrap (encodeBootstrap flipped)
        >>= assertEq "a bad signature drops the list, not the section" (Just ([], bsTyped s))
            . fmap (\x -> (bsLists x, bsTyped x))
    pure (and [a, b, c, d, e, f])

testImportRules :: IO Bool
testImportRules = do
    first <- listOf 1 2 mixed []
    older <- listOf 1 1 mixed []
    a <- assertEq "default ticks leave the private address out" 5 (defaultPeerTicks (snd first))
    s <- imported first (5, 0) emptyBootstrap
    let try1 (bytes, m) trust = either Just (const Nothing) (importList t0 trust bytes m (7, 0) s)
    b <- assertEq "an older list is refused" (Just OlderSequence) (try1 older True)
    other <- listOf 2 1 mixed []
    c <- assertEq "a new signer needs trust" (Just SignerNotTrusted) (try1 other False)
    more <- mapM (\n -> listOf n 1 mixed []) [2, 3, 4]
    four <- foldr (\l acc -> acc >>= imported l (1, 0)) (pure s) more
    (bytes, m) <- listOf 5 1 mixed []
    d <- assertEq "a fifth signer is refused" (Left TooManySigners) (importList t0 True bytes m (1, 0) four)
    let gone = removeList (mfSigner (snd first)) s
    e <- assertEq "removing a signer removes its nodes" ([], []) (tickedEntries t0 gone)
    pure (and [a, b, c, d, e])

testEffectiveNodes :: IO Bool
testEffectiveNodes = do
    s <- sample
    let resolve _ = pure ["1.0.0.1"]
        typed = specOf "10.0.0.9" 9
    unticked <- listOf 1 1 mixed [entry "9.9.9.9" 4] >>= \l -> imported l (5, 0) emptyBootstrap
    a <- listedSpecs resolve t0 unticked
        >>= assertEq "an unticked private node is not used" [specOf "1.1.1.1" 1, specOf "1.0.0.1" 3]
    b <- listedSpecs resolve t0 s >>= assertEq "typed first, then ticked, private included"
            [typed, specOf "1.1.1.1" 1, specOf "192.168.1.5" 2, specOf "1.0.0.1" 3]
    c <- listedSpecs resolve (t0 + 30 * day) s >>= assertEq "an expired list stops, typed stays" [typed]
    d <- assertEq "relays need their own tick" [] (snd (tickedEntries t0 s))
    let cleared = s { bsLists = [] }
    e <- listedSpecs resolve t0 cleared >>= assertEq "no list, typed only" [typed]
    pure (and [a, b, c, d, e])

testNames :: IO Bool
testNames = do
    s <- listOf 1 1 [entry "seed.example" 3] [] >>= \l -> imported l (1, 0) emptyBootstrap
    asked <- newIORef []
    let answering as name = modifyIORef' asked (name :) >> pure as
        run as = listedSpecs (answering as) t0 s
    local <- run ["127.0.0.1", "10.0.0.1", "192.168.0.1", "169.254.1.1", "::1", "fe80::1%eth0", "fd00::1"
                 , "::ffff:10.0.0.1", "100.64.0.1", "0.0.0.0", "seed.example"]
    a <- assertEq "a name resolving only to local addresses is not dialled" [] local
    b <- run ["10.0.0.1", "2001:470::7"]
        >>= assertEq "the public address among them is what is dialled" [specOf "[2001:470::7]" 3]
    c <- run [] >>= assertEq "no answer, no node" []
    _ <- listedSpecs (answering []) (t0 + 31 * day) s
    d <- readIORef asked >>= assertEq "an expired list's names are not looked up" 3 . length
    pure (and [a, b, c, d])

testSources :: IO Bool
testSources = do
    a <- assertEq "DNS failure with other nodes: start" (Right ["a"]) (joinSources (Left "dns") ["a"])
    b <- assertEq "DNS failure alone: fatal" (Left "dns") (joinSources (Left "dns") [])
    c <- assertEq "both" (Right ["a", "b"]) (joinSources (Right ["b", "a"]) ["a"])
    d <- assertEq "cap" maxBootstrapNodes (length (effectiveNodes (map show [1 .. 40 :: Int])
            (map show [41 .. 100 :: Int])))
    pure (a && b && c && d)

testMigration :: IdentityKey -> IO Bool
testMigration identity = do
    v8 <- encodeStorePayloadV8 identity [] Nothing Map.empty [] BS.empty
        >>= maybe (ioError (userError "v8")) pure
    old <- decodeStorePayloadV9 v8
    a <- assertEq "a version 8 payload opens with no lists" (Just emptyBootstrap)
            (fmap (\(_, _, _, _, _, b) -> b) old)
    s <- sample
    v9 <- encodeStorePayloadV9 identity [] Nothing Map.empty [] BS.empty s
        >>= maybe (ioError (userError "v9")) pure
    new <- decodeStorePayloadV9 v9
    b <- assertEq "version 9 round trip" (9, Just s) (BS.head v9, fmap (\(_, _, _, _, _, x) -> x) new)
    c <- decodeStorePayloadV9 (BS.cons 8 (BS.drop 1 v9))
    d <- assertEq "a version 8 reader's layout refuses the section" True (maybe True (const False) c)
    pure (a && b && d)

passphrase :: ByteString
passphrase = strToBS "bootstrap store passphrase"

testStoreFile :: FilePath -> IdentityKey -> IO Bool
testStoreFile path identity = do
    pw <- fromByteString passphrase
    store <- createIdentityStore path pw identity >>= either (ioError . userError . show) pure
    s <- sample
    set <- identityStoreChangeBootstrap store (const (Just s))
    let reopen = fromByteString passphrase >>= unlockIdentityStore path
        stored r = either (const (pure Nothing)) (fmap Just . identityStoreBootstrap) r
    a <- reopen >>= stored >>= assertEq "kept across an unlock" (Just s)
    -- A write cut short leaves its temporary file beside the store.
    BS.writeFile (path ++ ".tmp-cut") (BS.replicate 10 1)
    b <- reopen >>= stored >>= assertEq "a half-written temporary file changes nothing" (Just s)
    -- A write that cannot finish: the store's place is a directory.
    saved <- BS.readFile path
    removeFile path
    createDirectoryIfMissing True (path </> "x")
    failed <- identityStoreChangeBootstrap store (const (Just emptyBootstrap))
    kept <- identityStoreBootstrap store
    c <- assertEq "a failed write is reported and memory keeps the old state" (True, s)
            (either (const True) (const False) failed, kept)
    removeDirectoryRecursive path
    BS.writeFile path saved
    replaced <- identityStoreReplaceIdentity store identity
    after <- reopen >>= stored
    d <- assertEq "Reset clears the lists and typed entries" (Right (), Just emptyBootstrap)
            (either Left (const (Right ())) set, after)
    e <- assertEq "reset succeeded" True (either (const False) (const True) replaced)
    pure (and [a, b, c, d, e])

-- | A store file around a payload, as the store writes it.
storeFile :: ByteString -> IO ByteString
storeFile payload = do
    let salt = BS.replicate 32 3
        nonce = BS.replicate 12 4
        magic = strToBS "UVSTORE1"
    key <- deriveStoreKey salt passphrase
    (ct, tag) <- GCMFFI.gcmEncrypt key nonce (magic <> BS.singleton 1) payload
    pure (magic <> BS.singleton 1 <> salt <> nonce <> ct <> tag)

testBadFiles :: FilePath -> IdentityKey -> IO Bool
testBadFiles path identity = do
    s <- sample
    v9 <- encodeStorePayloadV9 identity [] Nothing Map.empty [] BS.empty s
        >>= maybe (ioError (userError "v9")) pure
    let open payload = do
            storeFile payload >>= BS.writeFile path
            fromByteString passphrase >>= unlockIdentityStore path >>= pure . either Just (const Nothing)
        used = fromIntegral (BS.index v9 3) * 256 + fromIntegral (BS.index v9 4) :: Int
        -- the last byte of the body is the last of the typed entry
        corrupt = BS.take (used + 2) v9 <> BS.singleton 0xff <> BS.drop (used + 3) v9
    good <- open v9
    a <- assertEq "the built file opens" Nothing good
    b <- open corrupt >>= assertEq "a corrupt section is refused" (Just (StoreCorrupted "malformed payload"))
    c <- open (BS.cons 10 (BS.drop 1 v9))
        >>= assertEq "a version 10 store is refused" (Just (StoreUnsupportedVersion 10))
    pure (a && b && c)

-- | A signed list the present rules refuse: a valid one with a host swapped
-- for one of the same length, signed again.
refusedList :: Word8 -> IO ByteString
refusedList n = do
    (bytes, _) <- listOf n 1 [entry "1.1.1.1" 1] []
    let body = BS.take (BS.length bytes - 64) bytes
        (before, at) = BS.breakSubstring (strToBS "1.1.1.1") body
        changed = before <> strToBS "0.0.0.0" <> BS.drop 7 at
    sig <- Ed25519.ed25519Sign (BS.replicate 32 n) (manifestSignatureLabel <> changed)
    pure (changed <> sig)

testOutdated :: FilePath -> IdentityKey -> IO Bool
testOutdated path identity = do
    good <- listOf 1 1 mixed [] >>= \l -> imported l (7, 0) emptyBootstrap
    bytes <- refusedList 2
    kept <- case bsLists good of
        (l : _) -> pure l
        [] -> ioError (userError "no list")
    let refused = kept { slBytes = bytes }
        -- the store wants one list per signer in ascending order
        signerOf l = mfSigner (slManifest l)
    other <- listOf 2 1 [entry "1.1.1.1" 1] []
    let ordered = sortOn signerOf [kept, refused { slManifest = snd other }]
        typed = [ entry "127.0.0.1" 8, entry "10.0.0.9" 9, entry "10.0.0.9" 7 ]
        stored = BootstrapState ordered typed 0
        settings = Map.fromList [("reach", BS.singleton 1)]
        token = BS.replicate 16 5
    contact <- relContact 1
    payload <- encodeStorePayloadV9 identity [contact] Nothing settings [] token stored
        >>= maybe (ioError (userError "v9")) pure
    storeFile payload >>= BS.writeFile path
    opened <- fromByteString passphrase >>= unlockIdentityStore path
    case opened of
        Left e -> assertEq "a store with a refused list opens" "opened" (show e)
        Right store -> do
            boot <- identityStoreBootstrap store
            a <- assertEq "only the good list and the good typed entry remain"
                    (map slBytes [kept], [entry "10.0.0.9" 9]) (map slBytes (bsLists boot), bsTyped boot)
            contacts <- identityStoreContacts store
            stored' <- identityStoreSettings store
            b <- assertEq "contacts and settings are intact" ([contact], settings) (contacts, stored')
            c <- assertEq "the kept ticks" [7] (map slPeerTicks (bsLists boot))
            d <- assertEq "three were dropped, and the user is told"
                    (3, Just "A saved bootstrap list is no longer valid and was removed")
                    (bsDropped boot, droppedNotice boot)
            _ <- identityStoreChangeBootstrap store Just
            again <- fromByteString passphrase >>= unlockIdentityStore path
            after <- either (const (pure Nothing)) (fmap Just . identityStoreBootstrap) again
            e <- assertEq "the next save writes the store without them"
                    (Just (boot { bsDropped = 0 })) after
            f <- assertEq "a typed entry for the same address replaces the old one"
                    (Just [entry "10.0.0.9" 7]) (bsTyped <$> addTyped (entry "10.0.0.9" 7) boot)
            g <- assertEq "an invalid typed entry is refused" Nothing (addTyped (entry "127.0.0.1" 8) boot)
            pure (and [a, b, c, d, e, f, g])

relContact :: Int -> IO StoredContact
relContact n = do
    keys <- generateIdentityKey (BS.replicate 32 (fromIntegral n)) (BS.replicate 32 (fromIntegral (n + 100)))
    fp <- identityFingerprint (ikEd25519Public keys) (ikX25519Public keys)
        >>= maybe (ioError (userError "fingerprint")) pure
    pure StoredContact
        { scFingerprint = fp, scEd25519Public = ikEd25519Public keys
        , scX25519Public = ikX25519Public keys, scName = Just "friend", scVerified = True
        , scEndpoints = [InvEndpoint "198.51.100.7" 7000], scCapability = BS.empty
        , scRelays = [], scState = ContactAccepted, scCardToken = BS.empty }
