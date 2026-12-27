-- SPDX-License-Identifier: Apache-2.0
-- | The signed bootstrap manifest and its trust rules, with hostile inputs.
module Test.Identity.Bootstrap (runTests) where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing, removeFile, doesFileExist)
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import Data.Bits ((.&.))

import Test.Util
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapTrust
import UmbraVox.Identity.Card (cardMaxSize)
import UmbraVox.Identity.Link (LinkKind(..), encodeLink)
import UmbraVox.Runtime.BootstrapSign

runTests :: IO Bool
runTests = do
    putStrLn "[Bootstrap] Running bootstrap manifest tests..."
    results <- sequence
        [ testRoundTripAndLink
        , testBitFlipsAndTruncation
        , testWrongLabelAndKey
        , testNonCanonical
        , testLimits
        , testText
        , testAddressClasses
        , testTimeRules
        , testTrustRules
        , testDescription
        , testKeyFile
        ]
    let passed = length (filter id results)
    putStrLn $ "[Bootstrap] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

secret, otherSecret :: ByteString
secret = BS.pack [1 .. 32]
otherSecret = BS.pack [101 .. 132]

t0, day :: Word64
t0 = 1800000000
day = 86400

entry :: String -> Entry
entry host = Entry host 7854 (BS.replicate 32 7) "Op One"

sample :: Manifest
sample = Manifest BS.empty 5 t0 (t0 + 90 * day) "Community list"
    [entry "203.0.114.5", entry "boot.example.org"] [entry "2001:470::1"] (Just (C8.pack "card bytes"))

signed :: ByteString -> Manifest -> IO ByteString
signed key m = signManifest key m >>= maybe (ioError (userError "refused")) pure

decoded :: ByteString -> Manifest -> IO Manifest
decoded key m = signed key m >>= decodeManifest >>= either (ioError . userError . show) pure

refused :: Manifest -> IO Bool
refused m = (== Nothing) <$> signManifest secret m

testRoundTripAndLink :: IO Bool
testRoundTripAndLink = do
    public <- Ed25519FFI.ed25519PublicKey secret
    bytes <- signed secret sample
    r <- decodeManifest bytes
    a <- assertEq "round trip" (Right sample { mfSigner = public }) r
    link <- maybe (ioError (userError "no link")) pure (manifestLink bytes)
    let (l, rest) = splitAt 30 link
    wrapped <- manifestFromText (" " ++ l ++ "\r\n" ++ rest ++ "\n")
    b <- assertEq "wrapped pasted link" r wrapped
    other <- manifestFromText (maybe "" id (encodeLink LinkCard bytes))
    c <- assertEq "a card link is not a list" (Left ManifestBadLink) other
    ident <- signerId public
    d <- assertEq "signer id is 32 bytes and not the key" (32, False) (BS.length ident, ident == public)
    pure (a && b && c && d)

testBitFlipsAndTruncation :: IO Bool
testBitFlipsAndTruncation = do
    bytes <- signed secret sample
    let flipped i = BS.take i bytes <> BS.singleton (BS.index bytes i `xor` 1) <> BS.drop (i + 1) bytes
    flips <- mapM (fmap isLeft . decodeManifest . flipped) [0 .. BS.length bytes - 1]
    cuts <- mapM (\n -> isLeft <$> decodeManifest (BS.take n bytes)) [0 .. BS.length bytes - 1]
    longer <- decodeManifest (bytes <> BS.singleton 0)
    a <- assertEq "every bit flip refused" True (and flips)
    b <- assertEq "every truncation refused" True (and cuts)
    c <- assertEq "trailing byte refused" True (isLeft longer)
    pure (a && b && c)

testWrongLabelAndKey :: IO Bool
testWrongLabelAndKey = do
    bytes <- signed secret sample
    let body = BS.take (BS.length bytes - 64) bytes
        resign key label = (body <>) <$> Ed25519FFI.ed25519Sign key (label <> body)
    none <- resign secret BS.empty >>= decodeManifest
    card <- resign secret (C8.pack "UmbraVOX-card-v1") >>= decodeManifest
    foreignKey <- resign otherSecret manifestSignatureLabel >>= decodeManifest
    a <- assertEq "no label" (Left ManifestBadSignature) none
    b <- assertEq "card label" (Left ManifestBadSignature) card
    c <- assertEq "signed by another key" (Left ManifestBadSignature) foreignKey
    pure (a && b && c)

-- | A body the encoder never writes, correctly signed.
testNonCanonical :: IO Bool
testNonCanonical = do
    bytes <- signed secret sample
    let body = BS.take (BS.length bytes - 64) bytes
        resigned b = ((b <>) <$> Ed25519FFI.ed25519Sign secret (manifestSignatureLabel <> b)) >>= decodeManifest
        swap old new b = let (x, y) = BS.breakSubstring old b in x <> new <> BS.drop (BS.length old) y
    version <- resigned (swap (C8.pack "UVBOOT\1") (C8.pack "UVBOOT\2") body)
    namespace <- resigned (swap (C8.pack "umbravox") (C8.pack "umbravoy") body)
    padded <- resigned (body <> BS.singleton 0)
    upper <- resigned (swap (C8.pack "boot.example.org") (C8.pack "Boot.example.org") body)
    control <- resigned (swap (C8.pack "Community") (C8.pack "Com\ESCunity") body)
    assertEq "non-canonical bodies refused" (replicate 5 (Left ManifestMalformed))
        [version, namespace, padded, upper, control]

testLimits :: IO Bool
testLimits = do
    let peers n = [ entry ("198.41.0." ++ show i) | i <- [1 .. n :: Int] ]
        with f = f sample
        cases =
            [ ("17 peers", with (\m -> m { mfPeers = peers 17 }))
            , ("9 relays", with (\m -> m { mfRelays = peers 9 }))
            , ("no entry", with (\m -> m { mfPeers = [], mfRelays = [] }))
            , ("duplicate peer", with (\m -> m { mfPeers = [entry "a.example", entry "a.example"] }))
            , ("duplicate v6 spelling", with (\m -> m { mfRelays = [entry "2001:470::1", entry "2001:470:0::1"] }))
            , ("long label", with (\m -> m { mfLabel = replicate 65 'a' }))
            , ("long operator", with (\m -> m { mfPeers = [(entry "a.example") { enOperator = replicate 33 'a' }] }))
            , ("long host", with (\m -> m { mfPeers = [entry (concat (replicate 64 "abc.") ++ "de")] }))
            , ("port 0", with (\m -> m { mfPeers = [(entry "a.example") { enPort = 0 }] }))
            , ("short key", with (\m -> m { mfPeers = [(entry "a.example") { enKey = BS.empty }] }))
            , ("big card", with (\m -> m { mfCard = Just (BS.replicate (cardMaxSize + 1) 0) }))
            , ("empty card", with (\m -> m { mfCard = Just BS.empty }))
            , ("over 3000 bytes", with (\m -> m
                { mfPeers = [ entry (replicate 60 'a' ++ "." ++ replicate 60 'b' ++ show i ++ ".example")
                            | i <- [1 .. 16 :: Int] ]
                , mfCard = Just (BS.replicate 512 1) }))
            , ("over 400 days", with (\m -> m { mfExpires = mfIssued m + 401 * day }))
            , ("expires at issue", with (\m -> m { mfExpires = mfIssued m }))
            ]
    results <- mapM (\(name, m) -> refused m >>= assertEq name True) cases
    full <- signManifest secret sample { mfPeers = peers 16, mfRelays = peers 8 }
    ok <- assertEq "16 peers and 8 relays fit" True (full /= Nothing)
    pure (and results && ok)

testText :: IO Bool
testText = do
    let bad = ["a\ESC[2J", "a\nb", "a\0", "caf\233", " a", "a "]
    a <- mapM (\s -> refused sample { mfLabel = s }) bad
    b <- mapM (\s -> refused sample { mfPeers = [(entry "a.example") { enOperator = s }] }) bad
    assertEq "control and non-ASCII text refused" True (and a && and b)

testAddressClasses :: IO Bool
testAddressClasses = do
    let check name want hosts = assertEq name (map (const want) hosts) (map classifyHost hosts)
    a <- check "public" (Just PublicAddress)
            ["1.1.1.1", "203.0.114.5", "2001:470::1", "::ffff:1.1.1.1", "2002:101:101::1"]
    b <- check "private" (Just PrivateAddress)
            [ "10.0.0.1", "172.16.0.1", "172.31.255.255", "192.168.1.1", "100.64.0.1", "fc00::1", "fd12::1"
            , "fec0::1", "64:ff9b:1::1", "::ffff:10.0.0.1", "::ffff:a00:1", "64:ff9b::192.168.0.1", "2002:c0a8:1::1" ]
    c <- check "named" (Just NamedHost) ["a.example", "router", "x-1.example.org", "1a.example"]
    d <- check "refused" Nothing
            [ "127.0.0.1", "127.255.0.1", "0.0.0.0", "169.254.1.1", "224.0.0.1", "255.255.255.255"
            , "::", "::1", "2001:0:4136:e378::1", "::127.0.0.1", "fe80::1", "ff02::1"
             , "::ffff:127.0.0.1", "::ffff:7f00:1"
            , "64:ff9b::127.0.0.1", "2002:7f00:1::", "localhost", "x.localhost", "127.1", "2130706433"
            , "0x7f.0.0.1", "0x7f000001", "010.0.0.1", "1.2.3.4.", "a..example", "-a.example", "A.example"
            , "a b", "fe80::1%eth0", "[::1]", "1::2::3", "1:2:3:4:5:6:7:8:9", "2001:DB8::1", "" ]
    pure (a && b && c && d)

testTimeRules :: IO Bool
testTimeRules = do
    m <- decoded secret sample
    let expires = mfExpires m
        status n = listStatus n m
    a <- assertEq "status at the edges" [ListValid, ListExpiresSoon, ListExpiresSoon, ListExpired]
            (map status [expires - 14 * day - 1, expires - 14 * day, expires - 1, expires])
    b <- assertEq "issue time within the skew" (Right NewSigner) (checkImport (t0 - 600) Map.empty m)
    c <- assertEq "issued in the future" (Left IssuedInFuture) (checkImport (t0 - 601) Map.empty m)
    d <- assertEq "expired" (Left ListIsExpired) (checkImport expires Map.empty m)
    pure (a && b && c && d)

testTrustRules :: IO Bool
testTrustRules = do
    m <- decoded secret sample
    older <- decoded secret sample { mfSequence = 4 }
    forked <- decoded secret sample { mfLabel = "Other" }
    newer <- decoded secret sample { mfSequence = 6, mfPeers = [entry "new.example"] }
    other <- decoded otherSecret sample
    let imp = importManifest t0
    a <- assertEq "no trust, no import" (Left SignerNotTrusted) (imp False Map.empty m)
    trusted <- either (ioError . userError . show) pure (imp True Map.empty m)
    b <- assertEq "older" (Left OlderSequence) (imp True trusted older)
    c <- assertEq "same sequence, other content" (Left ConflictingContent) (imp True trusted forked)
    d <- assertEq "the same list again" (Right SameList) (checkImport t0 trusted m)
    e <- assertEq "a new key is a new signer" (Left SignerNotTrusted) (imp False trusted other)
    updated <- either (ioError . userError . show) pure (imp False trusted newer)
    f <- assertEq "newer replaces the list" [entry "new.example"] (usablePeers t0 updated)
    g <- assertEq "expired list gives nothing" ([], [])
            (usablePeers (mfExpires m) trusted, usableRelays (mfExpires m) trusted)
    let removed = removeSigner (mfSigner m) updated
    h <- assertEq "removing a signer removes its entries" ([], []) (usablePeers t0 removed, usableRelays t0 removed)
    pure (and [a, b, c, d, e, f, g, h])

description :: String
description = unlines
    [ "# a list", "sequence = 3", "lifetime_days = 30", "label = Test list"
    , "peer = boot.example.org:7854#" ++ concat (replicate 32 "07") ++ "  Op One"
    , "relay = [2001:470::1]:7855#" ++ concat (replicate 32 "07") ]

testDescription :: IO Bool
testDescription = do
    public <- Ed25519FFI.ed25519PublicKey secret
    r <- signDescription secret t0 description
    m <- either (ioError . userError) manifestFromText r
    a <- assertEq "signed description"
            (Right (Manifest public 3 t0 (t0 + 30 * day) "Test list"
                [Entry "boot.example.org" 7854 (BS.replicate 32 7) "Op One"]
                [Entry "2001:470::1" 7855 (BS.replicate 32 7) ""] Nothing))
            m
    bad <- mapM (signDescription secret t0)
            [ "", "sequence = 1\nlifetime_days = 30\n", description ++ "nonsense\n"
            , description ++ "lifetime_days = 9\n", "sequence = -1\n" ++ description
            , description ++ "peer = 127.0.0.1:1#" ++ concat (replicate 32 "07") ++ "\n"
            , description ++ "card = umbravox://card#00\n" ]
    b <- assertEq "bad descriptions refused" True (all isLeft bad)
    pure (a && b)

testKeyFile :: IO Bool
testKeyFile = do
    dir <- (</> "bootstrap-key") <$> getProjectTmpDir
    createDirectoryIfMissing True dir
    let path = dir </> "signer.key"
    exists <- doesFileExist path
    if exists then removeFile path else pure ()
    made <- createSignerKey path
    mode <- fileMode <$> getFileStatus path
    loaded <- loadSignerKey path
    public <- either (ioError . userError) Ed25519FFI.ed25519PublicKey loaded
    a <- assertEq "key file is 0600" 0o600 (mode .&. 0o777)
    b <- assertEq "it loads" (Right public) made
    again <- createSignerKey path
    still <- loadSignerKey path
    c <- assertEq "an existing file is refused and kept" (True, loaded) (isLeft again, still)
    setFileMode path 0o640
    open <- loadSignerKey path
    d <- assertEq "a readable key file is refused" True (isLeft open)
    removeFile path
    pure (a && b && c && d)
