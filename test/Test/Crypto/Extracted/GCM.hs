-- SPDX-License-Identifier: Apache-2.0
-- | AES-256-GCM: the implementation that actually runs, against independent input.
--
-- Since M40.87 the runtime AES-256-GCM is UmbraVOX's own: the C that
-- @scripts/fstar-extract.sh@ extracts with KaRaMeL from the Low* implementation
-- in @test/evidence/formal-proofs/fstar/Impl.AES256GCM.*.fst@, reached through
-- "UmbraVox.Crypto.Generated.FFI.GCM".  The F* gate (@./uv verify@) proves the
-- Low* code functionally correct against the specification, with bounds and
-- aliasing for every buffer access.  It does not prove constant time (that is
-- by construction of the Low* code, a reviewed property), the C compiler, the
-- extraction, or that the specification itself is GCM.  These tests are that
-- evidence:
--
--   * NIST SP 800-38D vectors (@test/vectors/rfc/aes256gcm-nist.json@),
--     byte-exact, plus its negative vector;
--   * NIST CAVP GCM known-answer tests, 256-bit key, 96-bit IV, 128-bit tag
--     (@test/vectors/cavp@): 375 encryption and 375 decryption cases over
--     plaintext lengths 0, 13, 16, 32, 51 and AAD lengths 0, 16, 20, 48, 90
--     bytes (whole and partial final blocks); 191 decryption cases carry an
--     invalid tag and must be rejected;
--   * negative tests: every flipped tag byte, every flipped ciphertext, AAD,
--     key and nonce byte, and a wrong tag length are rejected;
--   * a three-way differential over the block-boundary length classes: the
--     extracted C, the independent Haskell implementation
--     ("UmbraVox.Crypto.GCM") and round trips through both;
--   * a 256 KiB message: round trip, and agreement of its ciphertext with the
--     encryption of its own 4 KiB prefix (GCM is CTR under the hood);
--   * a throughput measurement, reported only.
--
-- Nothing here skips: the implementation has one code path on every CPU.
module Test.Crypto.Extracted.GCM (runTests) where

import Control.Monad (forM_)
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isSuffixOf, isPrefixOf, tails)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (doesFileExist)
import Text.Read (readMaybe)

import Test.Util (hexDecode, hexEncode, mkPRNG, nextBytes)
import qualified UmbraVox.Crypto.GCM as GCM
import qualified UmbraVox.Crypto.Generated.FFI.GCM as FFI

-- | A running tally: passed, failed, and how many failures were printed.
type Tally = IORef (Int, Int, Int)

newTally :: IO Tally
newTally = newIORef (0, 0, 0)

check :: Tally -> String -> Bool -> IO ()
check t label = checkDetail t label (pure "")

-- | Like 'check', with a detail line for a failure (computed only then).
checkDetail :: Tally -> String -> IO String -> Bool -> IO ()
checkDetail t label detail ok = do
    (p, f, s) <- readIORef t
    if ok
        then writeIORef t (p + 1, f, s)
        else if s < 10
            then do
                d <- detail
                putStrLn $ "  FAIL: " ++ label ++ (if null d then "" else " [" ++ d ++ "]")
                writeIORef t (p, f + 1, s + 1)
            else writeIORef t (p, f + 1, s)

-- | Report a tally; a group with no checks is a failure (a lost vector file).
finish :: String -> Tally -> IO Bool
finish name t = do
    (p, f, s) <- readIORef t
    putStrLn $ "  [Extracted/GCM] " ++ name ++ ": " ++ show p ++ "/" ++ show (p + f)
        ++ " passed" ++ (if s < f then " (" ++ show (f - s) ++ " further failures not printed)" else "")
    pure (f == 0 && p > 0)

runTests :: IO Bool
runTests = do
    putStrLn "[Extracted/GCM] AES-256-GCM, the runtime implementation (extracted from the verified Low* code)"
    r1 <- nistVectors
    r2 <- cavpEncrypt "test/vectors/cavp/gcmEncryptExtIV256-iv96-tag128.rsp"
    r3 <- cavpDecrypt "test/vectors/cavp/gcmDecrypt256-iv96-tag128.rsp"
    r4 <- negatives
    r5 <- threeWay
    r6 <- longMessage
    throughput
    pure (and [r1, r2, r3, r4, r5, r6])

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- | A file that must exist: a missing vector file fails the group.
needFile :: String -> Tally -> IO (Maybe String)
needFile path t = do
    ok <- doesFileExist path
    if ok
        then Just <$> readFile path
        else do
            putStrLn $ "  FAIL: vector file " ++ path ++ " not found"
            modifyIORef' t $ \(p, f, s) -> (p, f + 1, s + 1)
            pure Nothing

-- | Flip one bit (bit 0) of byte @i@ (modulo the length) of a strict byte string.
flipByte :: Int -> ByteString -> ByteString
flipByte i b
    | BS.null b = b
    | otherwise = BS.concat [BS.take j b, BS.singleton (BS.index b j `xor` 1), BS.drop (j + 1) b]
  where
    j = i `mod` BS.length b

------------------------------------------------------------------------
-- NIST SP 800-38D (the repository's vector file)
------------------------------------------------------------------------

-- | The objects of a JSON array of objects, given by array name.
jsonObjects :: String -> String -> [String]
jsonObjects name s =
    let marker = "\"" ++ name ++ "\": ["
    in case break (isPrefixOf marker) (tails s) of
         (_, []) -> []
         (_, t : _) -> objects (drop (length marker) t)
  where
    objects u = case dropWhile (\c -> c == ' ' || c == '\t' || c == '\r' || c == '\n') u of
        ']' : _ -> []
        ',' : rest -> objects rest
        '{' : rest -> let (obj, rest') = grab 1 rest in obj : objects rest'
        _ -> []
    grab :: Int -> String -> (String, String)
    grab 0 rest = ("", rest)
    grab d (c : rest)
        | c == '{' = let (o, r) = grab (d + 1) rest in (c : o, r)
        | c == '}' = let (o, r) = grab (d - 1) rest in (c : o, r)
        | otherwise = let (o, r) = grab d rest in (c : o, r)
    grab _ [] = ("", "")

jsonField :: String -> String -> Maybe String
jsonField key obj =
    let marker = "\"" ++ key ++ "\": \""
    in case break (isPrefixOf marker) (tails obj) of
         (_, []) -> Nothing
         (_, s : _) -> case stripPrefix' marker s of
             Nothing -> Nothing
             Just rest -> Just (takeWhile (/= '"') rest)

nistVectors :: IO Bool
nistVectors = do
    t <- newTally
    mcontent <- needFile "test/vectors/rfc/aes256gcm-nist.json" t
    case mcontent of
        Nothing -> pure False
        Just content -> do
            let vectors = jsonObjects "vectors" content
                negVectors = jsonObjects "negative_vectors" content
            check t "aes256gcm-nist.json holds at least 2 vectors" (length vectors >= 2)
            check t "aes256gcm-nist.json holds a negative vector" (not (null negVectors))
            forM_ vectors $ \obj -> do
                let vid = maybe "?" id (jsonField "id" obj)
                    fld k = maybe BS.empty hexDecode (jsonField k obj)
                    key = fld "key_hex"
                    iv = fld "iv_hex"
                    pt = fld "plaintext_hex"
                    aad = fld "aad_hex"
                    ct = fld "ciphertext_hex"
                    tag = fld "tag_hex"
                    complete = all (\k -> jsonField k obj /= Nothing)
                        ["key_hex", "iv_hex", "plaintext_hex", "aad_hex", "ciphertext_hex", "tag_hex"]
                if not complete
                    then check t (vid ++ ": vector fields parse") False
                    else do
                        r <- FFI.gcmEncrypt key iv aad pt
                        checkDetail t (vid ++ ": encrypt is byte-exact")
                            (pure ("ct " ++ show (fst r == ct) ++ ", tag " ++ hexEncode (snd r))) (r == (ct, tag))
                        d <- FFI.gcmDecrypt key iv aad ct tag
                        checkDetail t (vid ++ ": decrypt returns the plaintext") (pure (show d)) (d == Just pt)
                        -- the Haskell implementation agrees on the same vector
                        check t (vid ++ ": Haskell implementation agrees") (GCM.gcmEncrypt key iv aad pt == (ct, tag))
            forM_ negVectors $ \obj -> do
                let vid = maybe "?" id (jsonField "id" obj)
                    fld k = hexDecode (maybe "" id (jsonField k obj))
                    key = fld "key_hex"
                    iv = fld "iv_hex"
                    aad = fld "aad_hex"
                    ct = fld "ciphertext_hex"
                    tag = fld "tag_hex"
                d <- FFI.gcmDecrypt key iv aad ct tag
                checkDetail t (vid ++ ": decrypt is rejected") (pure (show d)) (d == Nothing)
            finish "NIST SP 800-38D" t

------------------------------------------------------------------------
-- NIST CAVP known-answer tests (.rsp)
------------------------------------------------------------------------

-- | Section parameters of a CAVP record, in bits.
data CavpSec = CavpSec { csIv :: Int, csTag :: Int, csPt :: Int, csAad :: Int }
    deriving stock (Eq, Show)

-- | The records of a CAVP .rsp file with their section parameters and fields,
-- in file order.  Lines are taken verbatim; an unparsable line becomes an
-- @UNPARSED@ field so that a format surprise fails the tests instead of
-- silently dropping cases.
cavpRecords :: String -> [(CavpSec, [(String, ByteString)])]
cavpRecords content = cavpGo (CavpSec 0 0 0 0) [] [] (map cavpDropCR (lines content))

cavpDropCR :: String -> String
cavpDropCR l = takeWhile (/= '\r') l

cavpIsBlank :: String -> Bool
cavpIsBlank = null . dropWhile (\c -> c == ' ' || c == '\t')

-- | A pending record ends here (the file may end with it).
cavpFlush :: CavpSec -> [(String, ByteString)] -> [(CavpSec, [(String, ByteString)])]
    -> [(CavpSec, [(String, ByteString)])]
cavpFlush sec cur acc = if null cur then acc else (sec, reverse cur) : acc

cavpGo :: CavpSec -> [(String, ByteString)] -> [(CavpSec, [(String, ByteString)])]
    -> [String] -> [(CavpSec, [(String, ByteString)])]
cavpGo sec cur acc [] = reverse (cavpFlush sec cur acc)
cavpGo sec cur acc (l : ls)
    | Just (name, val) <- cavpBracket l = cavpGo (cavpSetSec sec name val) cur acc ls
    | cavpIsBlank l = cavpGo sec [] (cavpFlush sec cur acc) ls
    | otherwise = case cavpLineField l of
        Just f -> cavpGo sec (f : cur) acc ls
        Nothing -> cavpGo sec cur acc ls

-- | A section header @[IVlen = 96]@ as a name and a value; anything else is
-- Nothing.
cavpBracket :: String -> Maybe (String, Int)
cavpBracket l = do
    r0 <- stripPrefix' "[" l
    let (n, r1) = breakSubstring " = " r0
    r2 <- stripSuffix' "]" r1
    (,) <$> pure n <*> readMaybe (drop 3 r2)

-- | A data line as a field.  @Key = 00..@ is a field; the bare @FAIL@ line that
-- marks an invalid case of a decrypt file is a field with no value; a comment
-- is Nothing.  Any other line becomes an @UNPARSED@ field, so that a format
-- surprise fails the tests instead of silently dropping cases.
cavpLineField :: String -> Maybe (String, ByteString)
cavpLineField l
    | take 1 l == "#" = Nothing
    | l == "FAIL" = Just ("FAIL", BS.empty)
    | Just (k, v) <- cavpField l = Just (k, C8.pack v)
    | otherwise = Just ("UNPARSED", C8.pack l)

cavpField :: String -> Maybe (String, String)
cavpField l =
    let (k, v) = breakSubstring " = " l
    in if take 3 v == " = " then Just (k, drop 3 v) else Nothing

breakSubstring :: String -> String -> (String, String)
breakSubstring p xs = go' [] xs
  where
    go' acc [] = (reverse acc, [])
    go' acc ys@(y : ys')
        | p `isPrefixOf` ys = (reverse acc, ys)
        | otherwise = go' (y : acc) ys'

stripPrefix' :: String -> String -> Maybe String
stripPrefix' p xs = if p `isPrefixOf` xs then Just (drop (length p) xs) else Nothing

stripSuffix' :: String -> String -> Maybe String
stripSuffix' sfx xs =
    if sfx `isSuffixOf` xs then Just (take (length xs - length sfx) xs) else Nothing

cavpSetSec :: CavpSec -> String -> Int -> CavpSec
cavpSetSec sec name v = case name of
    "IVlen" -> sec { csIv = v }
    "Taglen" -> sec { csTag = v }
    "PTlen" -> sec { csPt = v }
    "AADlen" -> sec { csAad = v }
    _ -> sec

-- | Fields of a record as a map; unknown or unparsable fields make it Nothing.
recordFields :: [(String, ByteString)] -> Maybe [(String, ByteString)]
recordFields fs
    | any ((== "UNPARSED") . fst) fs = Nothing
    | otherwise = Just fs

lookupHex :: [(String, ByteString)] -> String -> ByteString
lookupHex fs k = maybe BS.empty (hexDecode . C8.unpack) (lookup k fs)

-- | A record is well formed when its section is the one this file is meant to
-- hold (96-bit IV, 128-bit tag), it has only the allowed fields, and every
-- field's length agrees with the section parameters.  A surprise in the file
-- fails the tests instead of silently dropping cases.
recordWellFormed :: CavpSec -> [(String, ByteString)] -> [String] -> Bool
recordWellFormed sec fields allowed =
    all (\(k, _) -> k == "Count" || k `elem` allowed) fields
        && lookup "Count" fields /= Nothing
        && BS.length (lookupHex fields "Key") == 32
        && csIv sec == 96 && BS.length (lookupHex fields "IV") == 12
        && csTag sec == 128 && BS.length (lookupHex fields "Tag") == 16
        && BS.length (lookupHex fields "AAD") * 8 == csAad sec
        && all (\f -> BS.length (lookupHex fields f) * 8 == csPt sec)
               [f | f <- ["PT", "CT"], f `elem` allowed]

cavpEncrypt :: String -> IO Bool
cavpEncrypt path = do
    t <- newTally
    mcontent <- needFile path t
    case mcontent of
        Nothing -> pure False
        Just content -> do
            let recs = cavpRecords content
            check t "CAVP encrypt: 375 records" (length recs == 375)
            forM_ recs $ \(sec, fs) ->
                case recordFields fs of
                    Nothing -> check t "CAVP encrypt record parses" False
                    Just fields -> do
                        let cnt = maybe "?" C8.unpack (lookup "Count" fields)
                            key = lookupHex fields "Key"
                            iv = lookupHex fields "IV"
                            pt = lookupHex fields "PT"
                            aad = lookupHex fields "AAD"
                            ct = lookupHex fields "CT"
                            tag = lookupHex fields "Tag"
                            wellFormed = recordWellFormed sec fields ["Key", "IV", "PT", "AAD", "CT", "Tag"]
                        if not wellFormed
                            then checkDetail t ("CAVP encrypt record " ++ show sec)
                                    (pure ("count " ++ cnt ++ " is well formed")) False
                            else do
                                r <- FFI.gcmEncrypt key iv aad pt
                                let same = r == (ct, tag)
                                    detail = "ct " ++ show (fst r == ct) ++ ", tag " ++ hexEncode (snd r)
                                checkDetail t ("CAVP encrypt count " ++ cnt) (pure detail) same
            finish "NIST CAVP GCM encrypt (256-bit key, 96-bit IV, 128-bit tag)" t

cavpDecrypt :: String -> IO Bool
cavpDecrypt path = do
    t <- newTally
    mcontent <- needFile path t
    case mcontent of
        Nothing -> pure False
        Just content -> do
            let recs = cavpRecords content
            check t "CAVP decrypt: 375 records" (length recs == 375)
            forM_ recs $ \(sec, fs) ->
                case recordFields fs of
                    Nothing -> check t "CAVP decrypt record parses" False
                    Just fields -> do
                        let cnt = maybe "?" C8.unpack (lookup "Count" fields)
                            key = lookupHex fields "Key"
                            iv = lookupHex fields "IV"
                            ct = lookupHex fields "CT"
                            aad = lookupHex fields "AAD"
                            tag = lookupHex fields "Tag"
                            pt = lookupHex fields "PT"
                            reject = lookup "FAIL" fields /= Nothing
                            wellFormed = recordWellFormed sec fields
                                (["Key", "IV", "CT", "AAD", "Tag"] ++ (if reject then ["FAIL"] else ["PT"]))
                        if not wellFormed
                            then checkDetail t ("CAVP decrypt record " ++ show sec)
                                    (pure ("count " ++ cnt ++ " is well formed")) False
                            else do
                                d <- FFI.gcmDecrypt key iv aad ct tag
                                if reject
                                    then checkDetail t ("CAVP decrypt count " ++ cnt ++ " rejects an invalid tag")
                                             (pure (show (maybe 0 BS.length d))) (d == Nothing)
                                    else checkDetail t ("CAVP decrypt count " ++ cnt ++ " returns the plaintext")
                                             (pure (show (maybe (-1) BS.length d))) (d == Just pt)
            -- The file must contain both kinds, or the group proves only half.
            let rejects = length [() | (_, fs) <- recs, lookup "FAIL" fs /= Nothing]
            check t "CAVP decrypt: 191 cases with an invalid tag" (rejects == 191)
            finish "NIST CAVP GCM decrypt (256-bit key, 96-bit IV, 128-bit tag)" t

------------------------------------------------------------------------
-- Negative tests
------------------------------------------------------------------------

negatives :: IO Bool
negatives = do
    t <- newTally
    let key = hexDecode "feffe9928665731c6d6a8f9467308308feffe9928665731c6d6a8f9467308308"
        nonce = hexDecode "cafebabefacedbaddecaf888"
        pt = hexDecode (concat
            [ "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72"
            , "1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255" ])
        aad = hexDecode "feedfacedeadbeeffeedfacedeadbeefabaddad2"
    (ct, tag) <- FFI.gcmEncrypt key nonce aad pt
    d0 <- FFI.gcmDecrypt key nonce aad ct tag
    checkDetail t "control: the valid ciphertext decrypts" (pure (show (maybe (-1) BS.length d0))) (d0 == Just pt)
    forM_ [0 .. BS.length tag - 1] $ \i -> do
        d <- FFI.gcmDecrypt key nonce aad ct (flipByte i tag)
        check t ("flipped tag byte " ++ show i ++ " is rejected") (d == Nothing)
    forM_ [0 .. BS.length ct - 1] $ \i -> do
        d <- FFI.gcmDecrypt key nonce aad (flipByte i ct) tag
        check t ("flipped ciphertext byte " ++ show i ++ " is rejected") (d == Nothing)
    forM_ [0 .. BS.length aad - 1] $ \i -> do
        d <- FFI.gcmDecrypt key nonce (flipByte i aad) ct tag
        check t ("flipped AAD byte " ++ show i ++ " is rejected") (d == Nothing)
    forM_ [0 .. BS.length key - 1] $ \i -> do
        d <- FFI.gcmDecrypt (flipByte i key) nonce aad ct tag
        check t ("flipped key byte " ++ show i ++ " is rejected") (d == Nothing)
    forM_ [0 .. BS.length nonce - 1] $ \i -> do
        d <- FFI.gcmDecrypt key (flipByte i nonce) aad ct tag
        check t ("flipped nonce byte " ++ show i ++ " is rejected") (d == Nothing)
    -- Truncating or extending the message under the same tag is rejected.
    d1 <- FFI.gcmDecrypt key nonce aad (BS.drop 1 ct) tag
    check t "a truncated ciphertext is rejected" (d1 == Nothing)
    d2 <- FFI.gcmDecrypt key nonce aad (BS.append ct (BS.singleton 0)) tag
    check t "an extended ciphertext is rejected" (d2 == Nothing)
    d3 <- FFI.gcmDecrypt key nonce aad ct (BS.take 15 tag)
    check t "a 15-byte tag is rejected" (d3 == Nothing)
    d4 <- FFI.gcmDecrypt key nonce aad ct (BS.append tag (BS.singleton 0))
    check t "a 17-byte tag is rejected" (d4 == Nothing)
    -- An empty message with an empty AAD still authenticates its tag.
    let allZeroKey = BS.replicate 32 0
        zeroNonce = BS.replicate 12 0
    d5 <- FFI.gcmDecrypt allZeroKey zeroNonce BS.empty BS.empty (hexDecode "530f8afbc74536b9a963b4f1c4cb738b")
    checkDetail t "empty message, empty AAD: the SP 800-38D tag verifies" (pure (show d5)) (d5 == Just BS.empty)
    d6 <- FFI.gcmDecrypt allZeroKey zeroNonce BS.empty BS.empty (hexDecode "000000000000000000000000deadbeef")
    check t "empty message, empty AAD: a wrong tag is rejected" (d6 == Nothing)
    finish "negative tests" t

------------------------------------------------------------------------
-- Three-way differential: extracted C, Haskell implementation, round trips
------------------------------------------------------------------------

threeWay :: IO Bool
threeWay = do
    t <- newTally
    let ptLens = [0, 1, 15, 16, 17, 31, 32, 33, 47, 48, 49, 64, 65]
        aadLens = [0, 1, 15, 16, 17, 20, 32, 33, 48]
    forM_ ptLens $ \pl -> forM_ aadLens $ \al -> do
        let g0 = mkPRNG (fromIntegral (pl * 131 + al + 1))
            (key, g1) = nextBytes 32 g0
            (nonce, g2) = nextBytes 12 g1
            (aad, g3) = nextBytes al g2
            (pt, _) = nextBytes pl g3
            label = "pt " ++ show pl ++ ", aad " ++ show al
            (hsCt, hsTag) = GCM.gcmEncrypt key nonce aad pt
        (ct, tag) <- FFI.gcmEncrypt key nonce aad pt
        checkDetail t (label ++ ": C and Haskell encrypt identically")
            (pure ("ct " ++ show (hsCt == ct) ++ ", tag " ++ show (hsTag == tag))) (hsCt == ct && hsTag == tag)
        cDec <- FFI.gcmDecrypt key nonce aad hsCt hsTag
        check t (label ++ ": C decrypts what Haskell encrypted") (cDec == Just pt)
        check t (label ++ ": Haskell decrypts what the C encrypted") (GCM.gcmDecrypt key nonce aad ct tag == Just pt)
    finish ("three-way differential, " ++ show (length ptLens * length aadLens) ++ " length classes") t

longMessage :: IO Bool
longMessage = do
    t <- newTally
    let n = 262144
        (key, g1) = nextBytes 32 (mkPRNG 20261213)
        (nonce, g2) = nextBytes 12 g1
        (aad, g3) = nextBytes 90 g2
        (pt, _) = nextBytes n g3
    (ct, tag) <- FFI.gcmEncrypt key nonce aad pt
    check t "256 KiB: ciphertext has the plaintext's length" (BS.length ct == n && BS.length tag == 16)
    d <- FFI.gcmDecrypt key nonce aad ct tag
    check t "256 KiB: round trip" (d == Just pt)
    (ct', _) <- FFI.gcmEncrypt key nonce aad (BS.take 4096 pt)
    check t "256 KiB: ciphertext starts with the encryption of its 4 KiB prefix (CTR keystream)"
        (BS.take 4096 ct == ct')
    d' <- FFI.gcmDecrypt key nonce aad ct (flipByte (n - 1) tag)
    check t "256 KiB: a flipped tag byte is rejected" (d' == Nothing)
    finish "256 KiB message" t

-- | Reported, not asserted: the implementation is portable constant-time C
-- and makes no claim of speed.  Recorded in the status document.
throughput :: IO ()
throughput = do
    let n = 262144
        (key, g1) = nextBytes 32 (mkPRNG 7)
        (nonce, g2) = nextBytes 12 g1
        (pt, _) = nextBytes n g2
    t0 <- getMonotonicTimeNSec
    (ct, tag) <- FFI.gcmEncrypt key nonce BS.empty pt
    t1 <- getMonotonicTimeNSec
    _ <- FFI.gcmDecrypt key nonce BS.empty ct tag
    t2 <- getMonotonicTimeNSec
    let rate a b = fromIntegral n / (fromIntegral (b - a) / 1e9) / 1e6 :: Double
    putStrLn $ "  [Extracted/GCM] throughput (not asserted): encrypt " ++ showF (rate t0 t1)
        ++ " MB/s, decrypt " ++ showF (rate t1 t2) ++ " MB/s, 256 KiB message"
  where
    showF x = show (fromIntegral (round (x * 100) :: Int) / 100 :: Double)
