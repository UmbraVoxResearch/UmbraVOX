-- SPDX-License-Identifier: Apache-2.0
-- | ML-KEM-768 known-answer tests against the pinned Wycheproof corpus.
--
-- The corpus is the vendored C2SP/wycheproof revision under
-- contrib/oracles/vectors/wycheproof/: the same files that the native oracle
-- gate (scripts/oracle-wycheproof.sh) runs through liboqs.  It is independent
-- of this implementation.  Three files are exercised:
--
--   * keygen    seed (d || z) -> encapsulation key, decapsulation key
--   * encaps    encapsulation key, message -> ciphertext, shared secret
--   * decaps    seed -> decapsulation key, ciphertext -> shared secret; 22 of
--     these vectors carry the implicit-rejection secret J(z || c) of FIPS 203
--
-- Vectors whose inputs this API does not accept (a key, seed or ciphertext of
-- the wrong length; result "invalid", no expected output) are counted and
-- reported, never executed.  The 100 encapsulation vectors with a key that is
-- not reduced (a coefficient >= q) are executed: they must be rejected
-- (FIPS 203 section 7.2, UVX-SEC-001 D3).
--
-- Every vector runs twice: against the runtime binding
-- UmbraVox.Crypto.Generated.FFI.MLKEM768 (mlkem-native, decision T13) and
-- against the Haskell reference UmbraVox.Crypto.MLKEM, which is an oracle.
--
-- This suite fails closed (UVX-SEC-001.11, audit H1): a missing or altered
-- file, a parse failure, a vector count that differs from the pinned counts,
-- and any mismatching output are failures.  Nothing is skipped.
module Test.Crypto.Vectors.MLKEM_KAT (runTests) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Char (chr, digitToInt, isDigit, isHexDigit)
import qualified Data.ByteString as BS
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Test.Util (hexDecode, hexEncode)
import Data.ByteString (ByteString)
import qualified UmbraVox.Crypto.Generated.FFI.MLKEM768 as Runtime
import UmbraVox.Crypto.MLKEM
    ( MLKEMCiphertext(..)
    , MLKEMDecapKey(..)
    , MLKEMEncapKey(..)
    , mlkemDecaps
    , mlkemEncaps
    , mlkemKeyGen
    )
import UmbraVox.Crypto.SHA256 (sha256)
import Data.Maybe (isNothing)

------------------------------------------------------------------------
-- Pinned corpus
------------------------------------------------------------------------

corpusRevision :: String
corpusRevision = "032b56abd1368843e4def50b4975032ec1ec7ba4"

corpusDir :: FilePath
corpusDir = "contrib/oracles/vectors/wycheproof" </> corpusRevision

-- | A corpus file: its pinned SHA-256 (the value in the corpus SHA256SUMS),
-- the number of tests it declares, and the number of valid and invalid
-- vectors it must hold.  Any other result string is a failure.
data CorpusFile = CorpusFile
    { cfName :: FilePath
    , cfSha256 :: String
    , cfTests :: Integer
    , cfValid :: Int
    , cfInvalid :: Int
    , cfRejected :: Int
      -- ^ invalid vectors executed: the API must reject their input
    }

keyGenFile :: CorpusFile
keyGenFile = CorpusFile
    { cfName = "mlkem_768_keygen_seed_test.json"
    , cfSha256 = "fde5abe284396f4cb3c4610b90d680f0b57782e94c3365c97aee59e24881ebe4"
    , cfTests = 100
    , cfValid = 100
    , cfInvalid = 0
    , cfRejected = 0
    }

encapsFile :: CorpusFile
encapsFile = CorpusFile
    { cfName = "mlkem_768_encaps_test.json"
    , cfSha256 = "861c1b8710081c07013802733dce84859cc1d84a8ec7cadcedae176f2e1a04eb"
    , cfTests = 265
    , cfValid = 133
    , cfInvalid = 132
    , cfRejected = 100
    }

decapsFile :: CorpusFile
decapsFile = CorpusFile
    { cfName = "mlkem_768_test.json"
    , cfSha256 = "c2bc0264a150c3a4399da72701d154672e9f708420cff8f01340ef0b1f17f4f7"
    , cfTests = 193
    , cfValid = 153
    , cfInvalid = 40
    , cfRejected = 0
    }

-- ML-KEM-768 lengths in bytes (FIPS 203).
seedLength, encapsKeyLength, sharedSecretLength, ciphertextLength :: Int
seedLength = 64          -- d || z
encapsKeyLength = 1184   -- 384k + 32
ciphertextLength = 1088  -- 320k + 32 (du + dv + 32)
sharedSecretLength = 32

------------------------------------------------------------------------
-- Entry point
------------------------------------------------------------------------

-- | An implementation under test.
data Impl = Impl
    { implLabel :: String
    , implKeyGen :: ByteString -> ByteString -> IO (MLKEMEncapKey, MLKEMDecapKey)
    , implEncaps :: MLKEMEncapKey -> ByteString -> IO (Maybe (MLKEMCiphertext, ByteString))
    , implDecaps :: MLKEMDecapKey -> MLKEMCiphertext -> IO ByteString
    }

runtimeImpl, referenceImpl :: Impl
runtimeImpl = Impl
    { implLabel = "runtime FFI.MLKEM768 (mlkem-native, T13)"
    , implKeyGen = Runtime.mlkemKeyGen
    , implEncaps = Runtime.mlkemEncaps
    , implDecaps = Runtime.mlkemDecaps
    }
referenceImpl = Impl
    { implLabel = "Haskell reference UmbraVox.Crypto.MLKEM (oracle)"
    , implKeyGen = \d z -> pure (mlkemKeyGen d z)
    , implEncaps = \ek m -> pure (mlkemEncaps ek m)
    , implDecaps = \dk c -> pure (mlkemDecaps dk c)
    }

runTests :: IO Bool
runTests = do
    putStrLn "[MLKEM-KAT] ML-KEM-768 known-answer tests (pinned Wycheproof corpus)"
    keyGen <- loadCorpus keyGenFile
    encaps <- loadCorpus encapsFile
    decaps <- loadCorpus decapsFile
    results <- mapM (\impl -> do
        putStrLn ("  -- " ++ implLabel impl)
        r1 <- runCorpus keyGenFile (checkKeyGen impl) keyGen
        r2 <- runCorpus encapsFile (checkEncaps impl) encaps
        r3 <- runCorpus decapsFile (checkDecaps impl) decaps
        pure (r1 && r2 && r3)) [runtimeImpl, referenceImpl]
    pure (and results)

------------------------------------------------------------------------
-- Known-answer checks
--
-- A check returns Nothing when the vector's inputs are not accepted by this
-- API (a key, seed or ciphertext of the wrong length), and the comparison
-- otherwise.
------------------------------------------------------------------------

checkKeyGen :: Impl -> KatVector -> Maybe (IO Bool)
checkKeyGen impl vector = case (kvSeed vector, kvEk vector, kvDk vector) of
    (Just seed, Just ek, Just dk)
        | BS.length seed == seedLength -> Just $ do
            keys <- implKeyGen impl (BS.take 32 seed) (BS.drop 32 seed)
            pure (keys == (MLKEMEncapKey ek, MLKEMDecapKey dk))
    _ -> Nothing

-- | A valid vector must encapsulate to its known answer.  An invalid vector
-- whose key and message have the API's lengths ("Public key not reduced":
-- a coefficient >= q) must be rejected: 'mlkemEncaps' gives 'Nothing'
-- (FIPS 203 section 7.2, UVX-SEC-001 D3).
checkEncaps :: Impl -> KatVector -> Maybe (IO Bool)
checkEncaps impl vector = case (kvResult vector, kvEk vector, kvM vector, kvC vector, kvK vector) of
    ("valid", Just ek, Just m, Just c, Just k)
        | BS.length ek == encapsKeyLength
        , BS.length m == sharedSecretLength -> Just $ do
            r <- implEncaps impl (MLKEMEncapKey ek) m
            pure $ case r of
                Just (MLKEMCiphertext c', k') -> c' == c && k' == k
                Nothing -> False
    ("invalid", Just ek, Just m, Nothing, Nothing)
        | BS.length ek == encapsKeyLength
        , BS.length m == sharedSecretLength ->
            Just (isNothing <$> implEncaps impl (MLKEMEncapKey ek) m)
    _ -> Nothing

checkDecaps :: Impl -> KatVector -> Maybe (IO Bool)
checkDecaps impl vector = case (kvSeed vector, kvEk vector, kvC vector, kvK vector) of
    (Just seed, Just ek, Just c, Just k)
        | BS.length seed == seedLength
        , BS.length ek == encapsKeyLength
        , BS.length c == ciphertextLength
        , BS.length k == sharedSecretLength -> Just $ do
            (ek', dk) <- implKeyGen impl (BS.take 32 seed) (BS.drop 32 seed)
            k' <- implDecaps impl dk (MLKEMCiphertext c)
            pure (ek' == MLKEMEncapKey ek && k' == k)
    _ -> Nothing

------------------------------------------------------------------------
-- A small strict JSON reader (the corpus is ASCII JSON)
------------------------------------------------------------------------

data JValue
    = JString String
    | JNumber Integer
    | JBool Bool
    | JNull
    | JArray [JValue]
    | JObject [(String, JValue)]
    deriving stock (Show)

type Parser a = String -> Maybe (a, String)

skipWs :: String -> String
skipWs = dropWhile (\c -> c == ' ' || c == '\t' || c == '\n' || c == '\r')

parseJSON :: String -> Maybe JValue
parseJSON text = do
    (value, rest) <- pValue text
    if null (skipWs rest) then Just value else Nothing

pValue :: Parser JValue
pValue input = case skipWs input of
    [] -> Nothing
    '"' : rest -> do
        (text, rest') <- pString rest ""
        pure (JString text, rest')
    '[' : rest -> do
        (items, rest') <- pArray rest
        pure (JArray items, rest')
    '{' : rest -> do
        (members, rest') <- pObject rest
        pure (JObject members, rest')
    't' : 'r' : 'u' : 'e' : rest -> Just (JBool True, rest)
    'f' : 'a' : 'l' : 's' : 'e' : rest -> Just (JBool False, rest)
    'n' : 'u' : 'l' : 'l' : rest -> Just (JNull, rest)
    skipped -> pNumber skipped

pString :: String -> String -> Maybe (String, String)
pString [] _ = Nothing
pString ('"' : rest) acc = Just (reverse acc, rest)
pString ('\\' : escape : rest) acc = do
    (char, rest') <- unescape escape rest
    pString rest' (char : acc)
pString (c : rest) acc = pString rest (c : acc)

unescape :: Char -> String -> Maybe (Char, String)
unescape escape rest
    | Just char <- lookup escape simpleEscapes = Just (char, rest)
    | escape == 'u', (hex, rest') <- splitAt 4 rest, length hex == 4, all isHexDigit hex =
        Just (chr (hexValue hex), rest')
    | otherwise = Nothing

simpleEscapes :: [(Char, Char)]
simpleEscapes =
    [ ('b', '\b'), ('f', '\f'), ('n', '\n'), ('r', '\r'), ('t', '\t')
    , ('"', '"'), ('\\', '\\'), ('/', '/')
    ]

hexValue :: String -> Int
hexValue = foldl (\acc c -> acc * 16 + digitToInt c) 0

pNumber :: Parser JValue
pNumber input =
    let (token, rest) = span numberChar input
    in if validInteger token then Just (JNumber (integerValue token), rest) else Nothing
  where
    numberChar c = c == '-' || c >= '0' && c <= '9'

validInteger :: String -> Bool
validInteger [] = False
validInteger ['-'] = False
validInteger token =
    length (takeWhile (== '-') token) <= 1 && all isDigit (dropWhile (== '-') token)

integerValue :: String -> Integer
integerValue token
    | '-' : _ <- token = negate (decimal (dropWhile (== '-') token))
    | otherwise = decimal token
  where
    decimal = foldl (\acc c -> acc * 10 + toInteger (digitToInt c)) 0

-- | Array members after the opening bracket; a member must follow every comma.
pArray :: Parser [JValue]
pArray = pFirst []
  where
    pFirst acc input = case skipWs input of
        ']' : rest -> Just (reverse acc, rest)
        _ -> do
            (value, rest) <- pValue input
            pNext (value : acc) rest
    pNext acc input = case skipWs input of
        ']' : rest -> Just (reverse acc, rest)
        ',' : rest -> do
            (value, rest') <- pValue rest
            pNext (value : acc) rest'
        _ -> Nothing

-- | Object members after the opening brace, in corpus order.
pObject :: Parser [(String, JValue)]
pObject = pFirst []
  where
    pFirst acc input = case skipWs input of
        '}' : rest -> Just (reverse acc, rest)
        _ -> do
            (member, rest) <- pMember input
            pNext (member : acc) rest
    pNext acc input = case skipWs input of
        '}' : rest -> Just (reverse acc, rest)
        ',' : rest -> do
            (member, rest') <- pMember rest
            pNext (member : acc) rest'
        _ -> Nothing

pMember :: Parser (String, JValue)
pMember input = case skipWs input of
    '"' : rest -> do
        (key, rest') <- pString rest ""
        rest'' <- expectColon rest'
        (value, rest''') <- pValue rest''
        pure ((key, value), rest''')
    _ -> Nothing

expectColon :: String -> Maybe String
expectColon input = case skipWs input of
    ':' : rest -> Just rest
    _ -> Nothing

------------------------------------------------------------------------
-- Corpus loading (fail closed)
------------------------------------------------------------------------

data Corpus = Corpus
    { cVectors :: [KatVector]
    , cValid :: Int
    , cInvalid :: Int
    , cOther :: Int
    }

-- | One corpus vector.  A field the corpus leaves out is Nothing; a field
-- that is present but not well-formed hex is a parse failure.
data KatVector = KatVector
    { kvId :: Integer
    , kvResult :: String
    , kvSeed :: Maybe BS.ByteString
    , kvEk :: Maybe BS.ByteString
    , kvDk :: Maybe BS.ByteString
    , kvM :: Maybe BS.ByteString
    , kvC :: Maybe BS.ByteString
    , kvK :: Maybe BS.ByteString
    }

field :: String -> JValue -> Maybe JValue
field name (JObject members) = lookup name members
field _ _ = Nothing

stringOf :: JValue -> Maybe String
stringOf (JString text) = Just text
stringOf _ = Nothing

numberOf :: JValue -> Maybe Integer
numberOf (JNumber n) = Just n
numberOf _ = Nothing

arrayOf :: JValue -> Maybe [JValue]
arrayOf (JArray items) = Just items
arrayOf _ = Nothing

orFail :: String -> Maybe a -> Either String a
orFail message = maybe (Left message) Right

require :: Bool -> String -> Either String ()
require ok message = if ok then Right () else Left message

parseCorpus :: String -> Integer -> Either String Corpus
parseCorpus text declared = do
    root <- orFail "is not valid JSON" (parseJSON text)
    groups <- orFail "has no testGroups array" (field "testGroups" root >>= arrayOf)
    count <- orFail "has no numberOfTests" (field "numberOfTests" root >>= numberOf)
    require (count == declared) ("declares " ++ show count ++ " tests; pinned: " ++ show declared)
    vectors <- concat <$> mapM parseGroup groups
    require (toInteger (length vectors) == count)
        ("declares " ++ show count ++ " tests but holds " ++ show (length vectors))
    pure (tally vectors)

parseGroup :: JValue -> Either String [KatVector]
parseGroup group = do
    tests <- orFail "a test group has no tests array" (field "tests" group >>= arrayOf)
    mapM parseVector tests

parseVector :: JValue -> Either String KatVector
parseVector test = do
    ident <- orFail "a test has no tcId" (field "tcId" test >>= numberOf)
    result <- orFail ("test " ++ show ident ++ " has no result") (field "result" test >>= stringOf)
    seed <- hexField ident "seed" test
    ek <- hexField ident "ek" test
    dk <- hexField ident "dk" test
    m <- hexField ident "m" test
    c <- hexField ident "c" test
    k <- hexField ident "K" test
    pure KatVector
        { kvId = ident
        , kvResult = result
        , kvSeed = seed
        , kvEk = ek
        , kvDk = dk
        , kvM = m
        , kvC = c
        , kvK = k
        }

-- | A hex field.  Absent or empty means the corpus gives no value (Nothing);
-- anything else must be well-formed hex.
hexField :: Integer -> String -> JValue -> Either String (Maybe BS.ByteString)
hexField ident name test = case field name test of
    Nothing -> Right Nothing
    Just (JString "") -> Right Nothing
    Just (JString text)
        | even (length text) && all isHexDigit text -> Right (Just (hexDecode text))
    Just value -> Left (describe ident name value)

describe :: Integer -> String -> JValue -> String
describe ident name value =
    "test " ++ show ident ++ ": field " ++ name ++ " is not well-formed hex: " ++ take 60 (show value)

tally :: [KatVector] -> Corpus
tally vectors =
    let valid = length (filter ((== "valid") . kvResult) vectors)
        invalid = length (filter ((== "invalid") . kvResult) vectors)
    in Corpus
        { cVectors = vectors
        , cValid = valid
        , cInvalid = invalid
        , cOther = length vectors - valid - invalid
        }

-- | The corpus is ASCII JSON; every byte is one character, so the parse does
-- not depend on the locale.
bytesToString :: BS.ByteString -> String
bytesToString = map (chr . fromIntegral) . BS.unpack

loadCorpus :: CorpusFile -> IO (Either String Corpus)
loadCorpus spec = do
    let path = corpusDir </> cfName spec
    exists <- doesFileExist path
    if not exists
        then pure (Left ("missing corpus file " ++ path))
        else do
            bytes <- BS.readFile path
            if hexEncode (sha256 bytes) /= cfSha256 spec
                then pure (Left (cfName spec ++ " does not match its pinned SHA-256"))
                else pure (parseCorpus (bytesToString bytes) (cfTests spec))

------------------------------------------------------------------------
-- Execution and verdict
------------------------------------------------------------------------

runCorpus :: CorpusFile -> (KatVector -> Maybe (IO Bool)) -> Either String Corpus -> IO Bool
runCorpus _ _ (Left message) = do
    putStrLn ("  FAIL: " ++ message)
    pure False
runCorpus spec check (Right corpus) = do
    results <- mapM (runVector (cfName spec) check) (cVectors corpus)
    let executed = length [ () | Just _ <- results ]
        failed = length [ () | Just False <- results ]
        notExecuted = length [ () | Nothing <- results ]
        countsOk =
            cValid corpus == cfValid spec && cInvalid corpus == cfInvalid spec && cOther corpus == 0
        ok = countsOk && failed == 0 && executed == cfValid spec + cfRejected spec
             && notExecuted == cfInvalid spec - cfRejected spec
    putStrLn ("  " ++ cfName spec ++ ": " ++ show (executed - failed) ++ "/" ++ show executed
              ++ " known answers and rejections match (" ++ show (cfRejected spec)
              ++ " invalid inputs expected to be rejected); " ++ show notExecuted
              ++ " vectors hold inputs this API does not accept and were not executed; the file holds "
              ++ show (cValid corpus) ++ " valid, " ++ show (cInvalid corpus) ++ " invalid and "
              ++ show (cOther corpus) ++ " other results (pinned: " ++ show (cfValid spec)
              ++ " valid, " ++ show (cfInvalid spec) ++ " invalid)")
    pure ok

-- | Runs one comparison to completion; an exception it raises escapes and
-- fails the suite.  Only mismatches are printed.
runVector :: FilePath -> (KatVector -> Maybe (IO Bool)) -> KatVector -> IO (Maybe Bool)
runVector name check vector = case check vector of
    Nothing -> pure Nothing
    Just outcome -> do
        ok <- outcome >>= evaluate
        unless ok $
            putStrLn ("  FAIL: " ++ name ++ " test " ++ show (kvId vector) ++ " ("
                      ++ kvResult vector ++ "): the output differs from the known answer, "
                      ++ "or an input that must be rejected was accepted")
        pure (Just ok)
