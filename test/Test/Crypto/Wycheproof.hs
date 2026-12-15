-- SPDX-License-Identifier: Apache-2.0
-- Test-only use of WARNING-annotated reference primitives (Ed25519 verify,
-- X25519) against the Wycheproof vectors; not production.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | Wycheproof-format test vector harness.
--
-- Loads AES-256-GCM, Ed25519, and X25519 test vectors from JSON files
-- under test/vectors/wycheproof/.  These are local files in the Wycheproof
-- format (generatorVersion umbravox-0.1: three or four RFC/NIST cases each),
-- not upstream Wycheproof vectors (nix/oracles/wycheproof-pin.json).  The
-- upstream files for these primitives run in suite wycheproof-upstream
-- (Test.Crypto.Vectors.WycheproofUpstream, M36E.4).  Ed25519 runs on the
-- reference and on the runtime binding (M36E.1).  JSON parsing is
-- hand-rolled (no aeson dependency).
--
-- Fails closed (UVX-SEC-001.11, audit M4): a missing file, an unparsable
-- object, an unknown result string and an empty run are failures.
module Test.Crypto.Wycheproof (runTests) where

import Data.List (isPrefixOf, tails, stripPrefix)
import System.Directory (doesFileExist)

import Test.Util (hexDecode, hexEncode)
import UmbraVox.Crypto.GCM (gcmEncrypt, gcmDecrypt)
import qualified UmbraVox.Crypto.Generated.FFI.GCM as FFIGCM
import UmbraVox.Crypto.Ed25519 (ed25519Verify)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Crypto.Curve25519 (x25519)

------------------------------------------------------------------------
-- Top-level runner
------------------------------------------------------------------------

runTests :: IO Bool
runTests = do
    putStrLn "[Wycheproof] Running AES-256-GCM vectors (Haskell oracle)..."
    r1 <- runAesGcmVectors
    putStrLn "[Wycheproof] Running AES-256-GCM vectors (runtime FFI: extracted C)..."
    r2 <- runAesGcmVectorsFFI
    putStrLn "[Wycheproof] Running Ed25519 vectors..."
    r3 <- runEddsaVectors
    putStrLn "[Wycheproof] Running X25519 vectors..."
    r4 <- runX25519Vectors
    pure (r1 && r2 && r3 && r4)

------------------------------------------------------------------------
-- JSON parsing helpers (hand-rolled, no aeson)
------------------------------------------------------------------------

-- | Extract the string value after @"key": "@ in a block of text.
-- Returns Nothing if the key is not found.
extractStr :: String -> String -> Maybe String
extractStr key text =
    let marker = "\"" ++ key ++ "\": \""
    in case break (isPrefixOf marker) (tails text) of
         (_, [])  -> Nothing
         (_, s:_) ->
             case stripPrefix marker s of
                 Nothing  -> Nothing
                 Just rest -> Just (takeWhile (/= '"') rest)

-- | Split JSON into top-level test objects by scanning for @{@ ... @}@
-- blocks within a @"tests": [@ array.  Uses a simple depth-tracking
-- approach: we find the array start and then split on balanced braces.
splitTestObjects :: String -> [String]
splitTestObjects text =
    case break (isPrefixOf "\"tests\": [") (tails text) of
        (_, [])  -> []
        (_, s:_) ->
            case stripPrefix "\"tests\": [" s of
                Nothing   -> []
                Just rest -> extractObjects rest

-- | Extract balanced brace objects from a JSON array body.
extractObjects :: String -> [String]
extractObjects [] = []
extractObjects (c:cs)
    | c == ']'  = []          -- end of array
    | c == '{'  = let (obj, remainder) = collectObject cs 1 ['{']
                  in obj : extractObjects remainder
    | otherwise = extractObjects cs

-- | Collect characters until the opening brace is matched.
-- 'depth' starts at 1 (we have already consumed one '{').
-- Returns (complete-object-string, remaining-input).
collectObject :: String -> Int -> String -> (String, String)
collectObject [] _ acc = (reverse acc, [])
collectObject (c:cs) depth acc
    | c == '{' = collectObject cs (depth + 1) (c:acc)
    | c == '}' =
        let acc' = c : acc
        in if depth == 1
           then (reverse acc', cs)
           else collectObject cs (depth - 1) acc'
    | otherwise = collectObject cs depth (c:acc)

-- | Split JSON into test group objects (top-level @"testGroups": [@ array).
splitGroupObjects :: String -> [String]
splitGroupObjects text =
    case break (isPrefixOf "\"testGroups\": [") (tails text) of
        (_, [])  -> []
        (_, s:_) ->
            case stripPrefix "\"testGroups\": [" s of
                Nothing   -> []
                Just rest -> extractObjects rest

------------------------------------------------------------------------
-- AES-256-GCM runner
------------------------------------------------------------------------

runAesGcmVectors :: IO Bool
runAesGcmVectors = do
    let path = "test/vectors/wycheproof/aesgcm_test.json"
    exists <- doesFileExist path
    if not exists
        then putStrLn ("  [Wycheproof/AES-GCM] FAIL: " ++ path ++ " not found") >> pure False
        else do
            content <- readFile path
            let groups = splitGroupObjects content
            results <- mapM runAesGcmGroup groups
            let passed = length (filter id (concat results))
                total  = length (concat results)
            putStrLn $ "  [Wycheproof/AES-GCM] " ++ show passed ++ "/" ++ show total ++ " passed."
            pure (total > 0 && and (concat results))

runAesGcmGroup :: String -> IO [Bool]
runAesGcmGroup groupText = do
    let tests = splitTestObjects groupText
    mapM runAesGcmTest tests

runAesGcmTest :: String -> IO Bool
runAesGcmTest obj = do
    let tcId    = maybe "?" id (extractStr "comment" obj)
        mKey    = extractStr "key" obj
        mIv     = extractStr "iv" obj
        mAad    = extractStr "aad" obj
        mMsg    = extractStr "msg" obj
        mCt     = extractStr "ct" obj
        mTag    = extractStr "tag" obj
        mResult = extractStr "result" obj
    case (mKey, mIv, mAad, mMsg, mCt, mTag, mResult) of
        (Just keyH, Just ivH, Just aadH, Just msgH, Just ctH, Just tagH, Just res) ->
            let key   = hexDecode keyH
                nonce = hexDecode ivH
                aad   = hexDecode aadH
                msg   = hexDecode msgH
                ct    = hexDecode ctH
                tag   = hexDecode tagH
            in case res of
                "valid" -> do
                    let (ct', tag') = gcmEncrypt key nonce aad msg
                        encOk = hexEncode ct' == ctH && hexEncode tag' == tagH
                    if not encOk
                        then putStrLn ("  FAIL [AES-GCM] tcId=" ++ tcId ++ " encrypt mismatch") >> pure False
                        else case gcmDecrypt key nonce aad ct tag of
                            Nothing  ->
                                putStrLn ("  FAIL [AES-GCM] tcId=" ++ tcId
                                    ++ " decrypt rejected valid tag") >> pure False
                            Just pt' -> if pt' == msg
                                then pure True
                                else putStrLn ("  FAIL [AES-GCM] tcId=" ++ tcId
                                        ++ " decrypt plaintext mismatch") >> pure False
                "invalid" -> do
                    case gcmDecrypt key nonce aad ct tag of
                        Nothing -> pure True
                        Just _  -> putStrLn ("  FAIL [AES-GCM] tcId=" ++ tcId ++ " accepted invalid tag") >> pure False
                _ -> putStrLn ("  FAIL [AES-GCM] tcId=" ++ tcId ++ " unknown result=" ++ res) >> pure False
        _ -> putStrLn ("  FAIL [AES-GCM] could not parse test object") >> pure False

------------------------------------------------------------------------
-- AES-256-GCM runner: the runtime implementation (FFI to the extracted C)
-- Fail-closed since M40.87: AES-256-GCM has one code path for every CPU, so an
-- exception here is a failure, not a reason to skip.
------------------------------------------------------------------------

runAesGcmVectorsFFI :: IO Bool
runAesGcmVectorsFFI = do
    let path = "test/vectors/wycheproof/aesgcm_test.json"
    exists <- doesFileExist path
    if not exists
        then putStrLn ("  [Wycheproof/AES-GCM FFI] FAIL: " ++ path ++ " not found") >> pure False
        else do
            content <- readFile path
            let groups = splitGroupObjects content
            results <- mapM runAesGcmGroupFFI groups
            let passed = length (filter id (concat results))
                total  = length (concat results)
            putStrLn $ "  [Wycheproof/AES-GCM FFI] " ++ show passed ++ "/" ++ show total ++ " passed."
            pure (total > 0 && and (concat results))

runAesGcmGroupFFI :: String -> IO [Bool]
runAesGcmGroupFFI groupText = mapM runAesGcmTestFFI (splitTestObjects groupText)

runAesGcmTestFFI :: String -> IO Bool
runAesGcmTestFFI obj = do
    let tcId    = maybe "?" id (extractStr "comment" obj)
        mKey    = extractStr "key" obj
        mIv     = extractStr "iv" obj
        mAad    = extractStr "aad" obj
        mMsg    = extractStr "msg" obj
        mCt     = extractStr "ct" obj
        mTag    = extractStr "tag" obj
        mResult = extractStr "result" obj
    case (mKey, mIv, mAad, mMsg, mCt, mTag, mResult) of
        (Just keyH, Just ivH, Just aadH, Just msgH, Just ctH, Just tagH, Just res) ->
            let key   = hexDecode keyH
                nonce = hexDecode ivH
                aad   = hexDecode aadH
                msg   = hexDecode msgH
                ct    = hexDecode ctH
                tag   = hexDecode tagH
            in if length keyH /= 64 || length ivH /= 24
                -- The interface is AES-256-GCM with a 96-bit IV and throws on any
                -- other size; a vector outside that shape must not reach it.
                then putStrLn ("  FAIL [AES-GCM FFI] tcId=" ++ tcId
                        <> " is not a 256-bit-key, 96-bit-IV vector") >> pure False
                else case res of
                "valid" -> do
                    encResult <- FFIGCM.gcmEncrypt key nonce aad msg
                    let (ct', tag') = encResult
                        encOk = hexEncode ct' == ctH && hexEncode tag' == tagH
                    if not encOk
                        then putStrLn ("  FAIL [AES-GCM FFI] tcId=" ++ tcId ++ " encrypt mismatch") >> pure False
                        else do
                            decResult <- FFIGCM.gcmDecrypt key nonce aad ct tag
                            case decResult of
                                Nothing  -> putStrLn ("  FAIL [AES-GCM FFI] tcId=" ++ tcId ++ (" decrypt rejected valid"
                                        <> " tag")) >> pure False
                                Just pt' -> if pt' == msg
                                    then pure True
                                    else putStrLn ("  FAIL [AES-GCM FFI] tcId=" ++ tcId ++ (" decrypt plaintext mismatc"
                                            <> "h")) >> pure False
                "invalid" -> do
                    decResult <- FFIGCM.gcmDecrypt key nonce aad ct tag
                    case decResult of
                        Nothing -> pure True
                        Just _  ->
                            putStrLn ("  FAIL [AES-GCM FFI] tcId=" ++ tcId
                                ++ " accepted invalid tag") >> pure False
                _ -> putStrLn ("  FAIL [AES-GCM FFI] tcId=" ++ tcId ++ " unknown result=" ++ res) >> pure False
        _ -> putStrLn ("  FAIL [AES-GCM FFI] could not parse test object") >> pure False

------------------------------------------------------------------------
-- Ed25519 runner
------------------------------------------------------------------------

runEddsaVectors :: IO Bool
runEddsaVectors = do
    let path = "test/vectors/wycheproof/eddsa_test.json"
    exists <- doesFileExist path
    if not exists
        then putStrLn ("  [Wycheproof/Ed25519] FAIL: " ++ path ++ " not found") >> pure False
        else do
            content <- readFile path
            let groups = splitGroupObjects content
            results <- mapM runEddsaGroup groups
            let passed = length (filter id (concat results))
                total  = length (concat results)
            putStrLn $ "  [Wycheproof/Ed25519] " ++ show passed ++ "/" ++ show total ++ " passed."
            pure (total > 0 && and (concat results))

runEddsaGroup :: String -> IO [Bool]
runEddsaGroup groupText = do
    -- Extract the group-level "key" object for pk
    let mPk = extractGroupPk groupText
    let tests = splitTestObjects groupText
    case mPk of
        Nothing -> do
            putStrLn "  FAIL [Ed25519] could not parse group key"
            pure [False]
        Just pkH -> mapM (runEddsaTest pkH) tests

-- | Extract the \"pk\" field from the nested \"key\": { ... } object in a group.
extractGroupPk :: String -> Maybe String
extractGroupPk groupText =
    case break (isPrefixOf "\"key\": {") (tails groupText) of
        (_, [])  -> Nothing
        (_, s:_) ->
            case stripPrefix "\"key\": {" s of
                Nothing    -> Nothing
                Just kbody -> extractStr "pk" kbody

runEddsaTest :: String -> String -> IO Bool
runEddsaTest pkH obj = do
    let tcId    = maybe "?" id (extractStr "comment" obj)
        mMsg    = extractStr "msg" obj
        mSig    = extractStr "sig" obj
        mResult = extractStr "result" obj
    case (mMsg, mSig, mResult) of
        (Just msgH, Just sigH, Just res) -> do
            let pk  = hexDecode pkH
                msg = hexDecode msgH
                sig = hexDecode sigH
                -- Two legs (M36E.1): the Haskell reference and the runtime
                -- binding (HACL* Hacl_Ed25519 behind csrc/hacl/bridge_ed25519.c).
                -- Each must give the vector's verdict on its own.
                refOk = ed25519Verify pk msg sig
            rtOk <- Ed25519FFI.ed25519Verify pk msg sig
            let leg name verified = case res of
                    "valid" ->
                        if verified
                            then pure True
                            else putStrLn ("  FAIL [Ed25519/" ++ name ++ "] tcId=" ++ tcId
                                           ++ " valid sig rejected") >> pure False
                    "invalid" ->
                        if not verified
                            then pure True
                            else putStrLn ("  FAIL [Ed25519/" ++ name ++ "] tcId=" ++ tcId
                                           ++ " invalid sig accepted") >> pure False
                    _ -> putStrLn ("  FAIL [Ed25519] tcId=" ++ tcId ++ " unknown result=" ++ res)
                         >> pure False
            a <- leg "reference" refOk
            b <- leg "runtime" rtOk
            pure (a && b)
        _ -> putStrLn ("  FAIL [Ed25519] could not parse test object") >> pure False

------------------------------------------------------------------------
-- X25519 runner
------------------------------------------------------------------------

runX25519Vectors :: IO Bool
runX25519Vectors = do
    let path = "test/vectors/wycheproof/x25519_test.json"
    exists <- doesFileExist path
    if not exists
        then putStrLn ("  [Wycheproof/X25519] FAIL: " ++ path ++ " not found") >> pure False
        else do
            content <- readFile path
            let groups = splitGroupObjects content
            results <- mapM runX25519Group groups
            let passed = length (filter id (concat results))
                total  = length (concat results)
            putStrLn $ "  [Wycheproof/X25519] " ++ show passed ++ "/" ++ show total ++ " passed."
            pure (total > 0 && and (concat results))

runX25519Group :: String -> IO [Bool]
runX25519Group groupText = do
    let tests = splitTestObjects groupText
    mapM runX25519Test tests

runX25519Test :: String -> IO Bool
runX25519Test obj = do
    let tcId    = maybe "?" id (extractStr "comment" obj)
        mPub    = extractStr "public" obj
        mPriv   = extractStr "private" obj
        mShared = extractStr "shared" obj
        mResult = extractStr "result" obj
    case (mPub, mPriv, mShared, mResult) of
        (Just pubH, Just privH, Just sharedH, Just res) ->
            let pub    = hexDecode pubH
                priv   = hexDecode privH
                mOut   = x25519 priv pub
            in case res of
                "valid" ->
                    case mOut of
                        Nothing  ->
                            putStrLn ("  FAIL [X25519] tcId=" ++ tcId
                                ++ " returned Nothing for valid vector") >> pure False
                        Just out -> if hexEncode out == sharedH
                            then pure True
                            else putStrLn ("  FAIL [X25519] tcId=" ++ tcId ++ " wrong shared secret") >> pure False
                "invalid" ->
                    case mOut of
                        Nothing -> pure True
                        Just _  -> putStrLn ("  FAIL [X25519] tcId=" ++ tcId ++ " accepted invalid input") >> pure False
                _ -> putStrLn ("  FAIL [X25519] tcId=" ++ tcId ++ " unknown result=" ++ res) >> pure False
        _ -> putStrLn ("  FAIL [X25519] could not parse test object") >> pure False
