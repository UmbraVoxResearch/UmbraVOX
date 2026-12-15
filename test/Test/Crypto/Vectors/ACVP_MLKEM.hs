-- SPDX-License-Identifier: Apache-2.0
-- The Haskell reference ML-KEM (and SHA-256 for the file hash) is called on
-- purpose here, as an oracle leg on test data only.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | NIST ACVP ML-KEM-768 vectors on the runtime binding (mlkem-native,
-- decision T13) and on the Haskell reference: TODO M36E.8.
--
-- The files are the internal projections (inputs and expected results) of
-- usnistgov/ACVP-Server c719d09b (release v1.1.0.44), pinned under
-- contrib/oracles/vectors/acvp/ (PROVENANCE.md there).  ML-KEM-768 runs:
--
--   * keyGen (25): (d, z) -> ek, dk on both legs
--   * encapsulation (25): (ek, m) -> c, K on both legs
--   * decapsulation (10): (dk, c) -> K on both legs, five of them with a
--     modified ciphertext, whose K is the implicit-rejection value
--   * encapsulationKeyCheck (10): the FIPS 203 7.2 modulus check; the runtime
--     encapsulation refuses exactly the five keys ACVP marks as failing
--   * decapsulationKeyCheck (10): the FIPS 203 7.3 hash check; the runtime
--     decapsulation refuses exactly the five keys ACVP marks as failing
--
-- ML-KEM-512 and ML-KEM-1024 are other parameter sets: counted and reported,
-- not run.  Fails closed (UVX-SEC-001.11): a missing or altered file, a parse
-- failure, counts other than the pinned ones, an exception where none is
-- expected and any differing output are failures.
module Test.Crypto.Vectors.ACVP_MLKEM (runTests) where

import Control.Exception (IOException, evaluate, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (chr, isHexDigit)
import Data.Maybe (fromMaybe, isJust)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Test.Crypto.Vectors.JSON (JValue (..), arrayOf, field, numberOf, parseJSON, stringOf)
import Test.Util (hexDecode, hexEncode)
import qualified UmbraVox.Crypto.Generated.FFI.MLKEM768 as Runtime
import qualified UmbraVox.Crypto.MLKEM as Reference
import UmbraVox.Crypto.MLKEM.Types (MLKEMCiphertext (..), MLKEMDecapKey (..), MLKEMEncapKey (..))
import UmbraVox.Crypto.SHA256 (sha256)

acvpDir :: FilePath
acvpDir = "contrib/oracles/vectors/acvp/c719d09ba78c58c8a2083f0967c23fafb2e088bc"

keyGenFile, encapDecapFile :: (FilePath, String)
keyGenFile = ( "ML-KEM-keyGen-FIPS203" </> "internalProjection.json"
             , "1708c2d54d17a53577cd56694c002ef7a6687baaf05d567a077fee770a56d713" )
encapDecapFile = ( "ML-KEM-encapDecap-FIPS203" </> "internalProjection.json"
                 , "42d4cf0816c9998fd43259ffd28773944be096a94dff2140346fa3f6de75f055" )

-- | One ACVP test with its group's parameter set and function.
data Case = Case { cSet :: String, cFunction :: String, cId :: Integer, cTest :: JValue }

runTests :: IO Bool
runTests = do
    putStrLn "[ACVP ML-KEM c719d09b] runtime (mlkem-native) and Haskell reference, ML-KEM-768"
    kg <- loadFile keyGenFile
    ed <- loadFile encapDecapFile
    case (kg, ed) of
        (Right keyGen, Right encapDecap) -> do
            let only768 = filter ((== "ML-KEM-768") . cSet)
                byFunction f = filter ((== f) . cFunction) (only768 encapDecap)
                otherSets = length keyGen + length encapDecap
                            - length (only768 keyGen) - length (only768 encapDecap)
            r1 <- section "keyGen" (only768 keyGen) 25 0 keyGenCase
            r2 <- section "encapsulation" (byFunction "encapsulation") 25 0 encapsCase
            r3 <- section "decapsulation" (byFunction "decapsulation") 5 5 decapsCase
            r4 <- section "encapsulationKeyCheck" (byFunction "encapsulationKeyCheck") 5 5 ekCheckCase
            r5 <- section "decapsulationKeyCheck" (byFunction "decapsulationKeyCheck") 5 5 dkCheckCase
            let pinnedOther = otherSets == 2 * 25 + 2 * (25 + 10 + 10 + 10)
            putStrLn ("  " ++ show otherSets ++ " ML-KEM-512/1024 vectors are other parameter sets, not run "
                      ++ "(pinned 160)")
            unless pinnedOther (putStrLn "  FAIL: the ML-KEM-512/1024 count differs from the pinned count")
            pure (and [r1, r2, r3, r4, r5, pinnedOther])
        (a, b) -> do
            mapM_ (\e -> putStrLn ("  FAIL: " ++ e)) [e | Left e <- [a, b]]
            pure False

-- | Loads a pinned file: SHA-256 first, then every test of every group.
loadFile :: (FilePath, String) -> IO (Either String [Case])
loadFile (name, digest) = do
    let path = acvpDir </> name
    exists <- doesFileExist path
    if not exists then pure (Left ("missing " ++ path)) else do
        bytes <- BS.readFile path
        pure $ if hexEncode (sha256 bytes) /= digest
            then Left (name ++ " does not match its pinned SHA-256")
            else do
                let text = map (chr . fromIntegral) (BS.unpack bytes)
                root <- note (name ++ " is not valid JSON") (parseJSON text)
                groups <- note (name ++ " has no testGroups") (field "testGroups" root >>= arrayOf)
                concat <$> mapM (groupCases name) groups

groupCases :: FilePath -> JValue -> Either String [Case]
groupCases name g = do
    set <- note (name ++ ": a group has no parameterSet") (field "parameterSet" g >>= stringOf)
    let function = fromMaybe "keyGen" (field "function" g >>= stringOf)
    tests <- note (name ++ ": a group has no tests") (field "tests" g >>= arrayOf)
    mapM (\t -> do
            i <- note (name ++ ": a test has no tcId") (field "tcId" t >>= numberOf)
            pure (Case set function i t)) tests

note :: String -> Maybe a -> Either String a
note msg = maybe (Left msg) Right

hexAt :: String -> JValue -> Maybe ByteString
hexAt name v = do
    s <- field name v >>= stringOf
    if even (length s) && all isHexDigit s then Just (hexDecode s) else Nothing

-- | testPassed of a VAL test; a missing or non-boolean value is Nothing.
passedOf :: Case -> Maybe Bool
passedOf c = case field "testPassed" (cTest c) of
    Just (JBool b) -> Just b
    _ -> Nothing

-- | Runs one function's cases; the number expected to pass and to fail
-- (testPassed) is pinned.  For AFT functions every case is "pass".
section :: String -> [Case] -> Int -> Int -> (Case -> IO Bool) -> IO Bool
section name cases pinnedPass pinnedFail check = do
    results <- mapM (\c -> do
                        ok <- check c >>= evaluate
                        unless ok (putStrLn ("  FAIL: " ++ name ++ " tcId " ++ show (cId c)))
                        pure ok) cases
    let failing = length [ () | c <- cases, passedOf c == Just False ]
        passing = length cases - failing
        countsOk = passing == pinnedPass && failing == pinnedFail
    putStrLn ("  " ++ name ++ ": " ++ show (length (filter id results)) ++ "/" ++ show (length cases)
              ++ " match (" ++ show passing ++ " expected to pass, " ++ show failing
              ++ " to fail; pinned " ++ show pinnedPass ++ " and " ++ show pinnedFail ++ ")")
    unless countsOk (putStrLn ("  FAIL: " ++ name ++ ": counts differ from the pinned counts"))
    pure (countsOk && and results && not (null cases))

keyGenCase :: Case -> IO Bool
keyGenCase c = case (hexAt "d" t, hexAt "z" t, hexAt "ek" t, hexAt "dk" t) of
    (Just d, Just z, Just ek, Just dk) -> do
        (rtEk, rtDk) <- Runtime.mlkemKeyGen d z
        let (refEk, refDk) = Reference.mlkemKeyGen d z
        pure (rtEk == MLKEMEncapKey ek && rtDk == MLKEMDecapKey dk
              && refEk == MLKEMEncapKey ek && refDk == MLKEMDecapKey dk)
    _ -> pure False
  where t = cTest c

encapsCase :: Case -> IO Bool
encapsCase c = case (hexAt "ek" t, hexAt "m" t, hexAt "c" t, hexAt "k" t) of
    (Just ek, Just m, Just ct, Just k) -> do
        rt <- Runtime.mlkemEncaps (MLKEMEncapKey ek) m
        let ref = Reference.mlkemEncaps (MLKEMEncapKey ek) m
            want = Just (MLKEMCiphertext ct, k)
        pure (rt == want && ref == want)
    _ -> pure False
  where t = cTest c

decapsCase :: Case -> IO Bool
decapsCase c = case (hexAt "dk" t, hexAt "c" t, hexAt "k" t, passedOf c) of
    (Just dk, Just ct, Just k, Just _) -> do
        rt <- Runtime.mlkemDecaps (MLKEMDecapKey dk) (MLKEMCiphertext ct)
        let ref = Reference.mlkemDecaps (MLKEMDecapKey dk) (MLKEMCiphertext ct)
        pure (rt == k && ref == k)
    _ -> pure False
  where t = cTest c

-- | The runtime encapsulation refuses (Nothing) exactly the failing keys.
ekCheckCase :: Case -> IO Bool
ekCheckCase c = case (hexAt "ek" (cTest c), passedOf c) of
    (Just ek, Just passed) -> do
        r <- Runtime.mlkemEncaps (MLKEMEncapKey ek) (BS.replicate 32 0x5a)
        pure (isJust r == passed)
    _ -> pure False

-- | The runtime decapsulation refuses (IOError) exactly the failing keys.
dkCheckCase :: Case -> IO Bool
dkCheckCase c = case (hexAt "dk" (cTest c), passedOf c) of
    (Just dk, Just passed) -> do
        let ct = MLKEMCiphertext (BS.replicate 1088 0x5a)
        r <- try (Runtime.mlkemDecaps (MLKEMDecapKey dk) ct >>= evaluate)
        pure (either (\(_ :: IOException) -> False) (const True) r == passed)
    _ -> pure False
