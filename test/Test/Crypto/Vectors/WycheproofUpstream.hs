-- SPDX-License-Identifier: Apache-2.0
-- The file hash uses the Haskell reference SHA-256 on test data only.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | Upstream Wycheproof vectors on the runtime bindings of Ed25519 (HACL*),
-- X25519 (HACL*) and AES-256-GCM (our extracted C): TODO M36E.4.
--
-- The files are the C2SP/wycheproof revision 032b56ab pinned under
-- contrib/oracles/vectors/wycheproof-classical/ (PROVENANCE.md there).  How
-- each verdict is read is stated there and below; the local files in
-- test/vectors/wycheproof/ are not these.
--
-- Fails closed (UVX-SEC-001.11): a missing or altered file, a parse failure,
-- a result string or count other than the pinned ones, an exception and any
-- verdict that differs are failures.  Vectors of another primitive (AES-128,
-- AES-192) are counted and reported, never run; an AES-256 vector whose IV
-- length the binding does not accept is run and must be refused.
module Test.Crypto.Vectors.WycheproofUpstream (runTests) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (chr, isHexDigit)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Test.Crypto.Vectors.JSON (JValue, arrayOf, field, numberOf, parseJSON, stringOf)
import Test.Util (hexDecode, hexEncode)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as RtEd25519
import qualified UmbraVox.Crypto.Generated.FFI.GCM as RtGCM
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as RtX25519
import UmbraVox.Crypto.SHA256 (sha256)

vectorDir :: FilePath
vectorDir = "contrib/oracles/vectors/wycheproof-classical/032b56abd1368843e4def50b4975032ec1ec7ba4"

-- | A pinned file: name, SHA-256 and declared number of tests.
data Pinned = Pinned FilePath String Integer

ed25519File, x25519File, aesGcmFile :: Pinned
ed25519File = Pinned "ed25519_test.json" "70471c053c711731f2195ef4875b60ea7f5d6793939d99058ac12da810cb8e00" 150
x25519File = Pinned "x25519_test.json" "35c3f5231cf25cc640b524d403461deee9e49441d5d915a3a25b2c8ff5adbe7d" 518
aesGcmFile = Pinned "aes_gcm_test.json" "985e5ecc172e181eaf49e89508b9470dcf478002eb7e8559c707eb42dc97dfe7" 316

runTests :: IO Bool
runTests = do
    putStrLn "[Wycheproof upstream 032b56ab] runtime Ed25519 (HACL*), X25519 (HACL*), AES-256-GCM (extracted C)"
    r1 <- withFile ed25519File runEd25519
    r2 <- withFile x25519File runX25519
    r3 <- withFile aesGcmFile runAesGcm
    pure (r1 && r2 && r3)

------------------------------------------------------------------------
-- Loading (fail closed)
------------------------------------------------------------------------

-- | A test with the group it belongs to.
data Vector = Vector { vGroup :: JValue, vTest :: JValue, vId :: Integer, vResult :: String }

withFile :: Pinned -> ([Vector] -> IO Bool) -> IO Bool
withFile (Pinned name digest declared) run = do
    let path = vectorDir </> name
    exists <- doesFileExist path
    if not exists then failWith ("missing " ++ path) else do
        bytes <- BS.readFile path
        if hexEncode (sha256 bytes) /= digest
            then failWith (name ++ " does not match its pinned SHA-256")
            else case load (map (chr . fromIntegral) (BS.unpack bytes)) declared of
                Left err -> failWith (name ++ ": " ++ err)
                Right vs -> run vs

failWith :: String -> IO Bool
failWith msg = putStrLn ("  FAIL: " ++ msg) >> pure False

load :: String -> Integer -> Either String [Vector]
load text declared = do
    root <- note "is not valid JSON" (parseJSON text)
    stated <- note "has no numberOfTests" (field "numberOfTests" root >>= numberOf)
    unless (stated == declared) (Left ("declares " ++ show stated ++ " tests; pinned " ++ show declared))
    groups <- note "has no testGroups" (field "testGroups" root >>= arrayOf)
    vs <- concat <$> mapM groupVectors groups
    unless (toInteger (length vs) == stated) (Left ("holds " ++ show (length vs) ++ " tests"))
    pure vs
  where
    groupVectors g = do
        tests <- note "a group has no tests" (field "tests" g >>= arrayOf)
        mapM (oneVector g) tests
    oneVector g t = do
        ident <- note "a test has no tcId" (field "tcId" t >>= numberOf)
        result <- note ("test " ++ show ident ++ " has no result") (field "result" t >>= stringOf)
        pure (Vector g t ident result)

note :: String -> Maybe a -> Either String a
note msg = maybe (Left msg) Right

-- | A hex string member; malformed hex is Nothing (and fails the vector).
hexAt :: String -> JValue -> Maybe ByteString
hexAt name v = do
    s <- field name v >>= stringOf
    if even (length s) && all isHexDigit s then Just (hexDecode s) else Nothing

numAt :: String -> JValue -> Maybe Integer
numAt name v = field name v >>= numberOf

-- | Runs every check; prints each failing tcId and a summary line.
report :: String -> [(Integer, IO Bool)] -> String -> Bool -> IO Bool
report name checks summary countsOk = do
    results <- mapM (\(i, act) -> do
                        ok <- act >>= evaluate
                        unless ok (putStrLn ("  FAIL: " ++ name ++ " tcId " ++ show i))
                        pure ok) checks
    let passed = length (filter id results)
    putStrLn ("  " ++ name ++ ": " ++ show passed ++ "/" ++ show (length results) ++ " verdicts match; " ++ summary)
    unless countsOk (putStrLn ("  FAIL: " ++ name ++ ": the result counts differ from the pinned counts"))
    pure (countsOk && and results && not (null results))

count :: (a -> Bool) -> [a] -> Int
count p = length . filter p

------------------------------------------------------------------------
-- Ed25519: runtime verdict = the file's verdict, all 150
------------------------------------------------------------------------

runEd25519 :: [Vector] -> IO Bool
runEd25519 vs = do
    let valid = count ((== "valid") . vResult) vs
        invalid = count ((== "invalid") . vResult) vs
        pkOf v = field "publicKey" (vGroup v) >>= hexAt "pk"
        check v = (vId v, case (pkOf v, hexAt "msg" (vTest v), hexAt "sig" (vTest v)) of
            (Just pk, Just msg, Just sig) -> (== (vResult v == "valid")) <$> RtEd25519.ed25519Verify pk msg sig
            _ -> pure False)
    report "ed25519_test.json" (map check vs)
        (show valid ++ " valid accepted and " ++ show invalid ++ " invalid refused expected (pinned 88 and 62)")
        (valid == 88 && invalid == 62)

------------------------------------------------------------------------
-- X25519: valid = known answer; acceptable with a zero secret = refused;
-- other acceptable (twist, non-canonical) = known answer
------------------------------------------------------------------------

runX25519 :: [Vector] -> IO Bool
runX25519 vs = do
    let valid = count ((== "valid") . vResult) vs
        acceptable = count ((== "acceptable") . vResult) vs
        isZero v = maybe False (BS.all (== 0)) (hexAt "shared" (vTest v))
        zeroAcc = count (\v -> vResult v == "acceptable" && isZero v) vs
        zeroValid = count (\v -> vResult v == "valid" && isZero v) vs
        check v = (vId v, case (hexAt "private" (vTest v), hexAt "public" (vTest v), hexAt "shared" (vTest v)) of
            (Just sk, Just pk, Just shared)
                | vResult v `notElem` ["valid", "acceptable"] -> pure False
                | BS.all (== 0) shared -> (== Nothing) <$> RtX25519.x25519 sk pk
                | otherwise -> (== Just shared) <$> RtX25519.x25519 sk pk
            _ -> pure False)
    report "x25519_test.json" (map check vs)
        (show valid ++ " valid and " ++ show (acceptable - zeroAcc) ++ " acceptable known answers, "
         ++ show zeroAcc ++ " low-order inputs (zero secret) refused (pinned 264, 223, 31)")
        (valid == 264 && acceptable == 254 && zeroAcc == 31 && zeroValid == 0)

------------------------------------------------------------------------
-- AES-GCM: AES-256 with a 96-bit IV runs; AES-256 with another IV must be
-- refused by the binding; AES-128/192 are another primitive
------------------------------------------------------------------------

runAesGcm :: [Vector] -> IO Bool
runAesGcm vs = do
    let keyBits v = numAt "keySize" (vGroup v)
        ivBits v = numAt "ivSize" (vGroup v)
        tagBits v = numAt "tagSize" (vGroup v)
        aes256 = filter (\v -> keyBits v == Just 256) vs
        runnable = filter (\v -> ivBits v == Just 96 && tagBits v == Just 128) aes256
        otherIv = filter (\v -> ivBits v /= Just 96) aes256
        otherKey = length vs - length aes256
        validRun = count ((== "valid") . vResult) runnable
        invalidRun = count ((== "invalid") . vResult) runnable
        countsOk = length aes256 == 105 && validRun == 39 && invalidRun == 27 && length otherIv == 39
                   && length runnable + length otherIv == length aes256
                   && all (\v -> vResult v `elem` ["valid", "invalid"]) vs
    report "aes_gcm_test.json" (map gcmRun runnable ++ map gcmRefused otherIv)
        (show validRun ++ " valid and " ++ show invalidRun ++ " invalid AES-256/96-bit-IV vectors run, "
         ++ show (length otherIv) ++ " AES-256 vectors with another IV length refused by the binding, "
         ++ show otherKey ++ " AES-128/192 vectors are another primitive and not run "
         ++ "(pinned 39, 27, 39, 211)")
        (countsOk && otherKey == 211)

gcmFields :: Vector -> Maybe (ByteString, ByteString, ByteString, ByteString, ByteString, ByteString)
gcmFields v = (,,,,,) <$> hexAt "key" t <*> hexAt "iv" t <*> hexAt "aad" t <*> hexAt "msg" t
                      <*> hexAt "ct" t <*> hexAt "tag" t
  where t = vTest v

gcmRun :: Vector -> (Integer, IO Bool)
gcmRun v = (vId v, case gcmFields v of
    Nothing -> pure False
    Just (key, iv, aad, msg, ct, tag)
        | vResult v == "valid" -> do
            (ct', tag') <- RtGCM.gcmEncrypt key iv aad msg
            opened <- RtGCM.gcmDecrypt key iv aad ct tag
            pure (ct' == ct && tag' == tag && opened == Just msg)
        | otherwise -> (== Nothing) <$> RtGCM.gcmDecrypt key iv aad ct tag)

-- | The binding accepts 12-byte nonces only: both directions must refuse.
gcmRefused :: Vector -> (Integer, IO Bool)
gcmRefused v = (vId v, case gcmFields v of
    Nothing -> pure False
    Just (key, iv, aad, msg, ct, tag) -> do
        e <- try (RtGCM.gcmEncrypt key iv aad msg >>= evaluate)
        d <- try (RtGCM.gcmDecrypt key iv aad ct tag >>= evaluate)
        pure (refused e && refused d))
  where
    refused :: Either ErrorCall a -> Bool
    refused = either (const True) (const False)
