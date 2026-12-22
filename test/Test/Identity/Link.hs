-- SPDX-License-Identifier: Apache-2.0
-- | The link codec (doc/URI-FORMAT.md), with hostile inputs.
module Test.Identity.Link (runTests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import Test.Util
import UmbraVox.Identity.Link

runTests :: IO Bool
runTests = do
    putStrLn "[URI-Link] Running link codec tests..."
    results <- sequence
        [ testKnownVectors
        , testRoundTripEveryLengthAndByte
        , testOnlyOneWrittenForm
        , testHostileText
        , testLimits
        , testKinds
        , testPastedText
        , testEveryShortStringIsCanonical
        ]
    let passed = length (filter id results)
    putStrLn $ "[URI-Link] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

card :: String -> String
card = ("umbravox://card#" ++)

testKnownVectors :: IO Bool
testKnownVectors = do
    -- RFC 4648 section 10, without padding, and the two URL-safe characters.
    let vectors =
            [ (C8.pack "f", "Zg"), (C8.pack "fo", "Zm8"), (C8.pack "foo", "Zm9v")
            , (C8.pack "foob", "Zm9vYg"), (C8.pack "fooba", "Zm9vYmE")
            , (C8.pack "foobar", "Zm9vYmFy"), (BS.pack [0xfb, 0xff], "-_8") ]
    a <- assertEq "encode known vectors" (map (Just . card . snd) vectors)
            (map (encodeLink LinkCard . fst) vectors)
    b <- assertEq "decode known vectors" (map (Right . fst) vectors)
            (map (decodeLinkAs LinkCard . card . snd) vectors)
    pure (a && b)

testRoundTripEveryLengthAndByte :: IO Bool
testRoundTripEveryLengthAndByte = do
    let payloads = [ BS.pack (take n (cycle [0 .. 255])) | n <- [1 .. 512] ]
                ++ [ BS.singleton w | w <- [0 .. 255] ]
        ok p = fmap (decodeLinkAs LinkCard) (encodeLink LinkCard p) == Just (Right p)
    assertEq "round trip of every length and byte" True (all ok payloads)

testOnlyOneWrittenForm :: IO Bool
testOnlyOneWrittenForm = do
    let refused name text = assertEq name (Left LinkBadEncoding)
            (decodeLinkAs LinkCard (card text))
    and <$> sequence
        [ refused "non-zero unused bits (one byte)" "Zh"
        , refused "non-zero unused bits (two bytes)" "Zm9"
        , refused "padding" "Zg=="
        , refused "one padding character" "Zm8="
        , refused "impossible length" "Z"
        , refused "impossible length after a group" "Zm9vY"
        , refused "standard alphabet plus" "+_8"
        , refused "standard alphabet slash" "-/8"
        , refused "percent escape" "Zm9%76"
        , refused "second fragment mark" "Zm9v#Zm9v"
        , refused "query" "Zm9v?a=1"
        ]

testHostileText :: IO Bool
testHostileText = do
    let bad = [ "Zm9v\0", "Zm\t9v", "Zm9v\n", " Zm9v", "Zm9v ", "\ESC[2J", "Zm9\233"
              , "Zm9\65334", "Zm9v\8232", "Zm9v\160", "\1040m9v" ]
    a <- assertEq "control and non-ASCII characters" (replicate (length bad) (Left LinkBadEncoding))
            (map (decodeLinkAs LinkCard . card) bad)
    let notLinks = [ "", "umbravox:", "umbravox://", "umbravox://card", "UMBRAVOX://card#Zm9v"
                   , " umbravox://card#Zm9v", "https://card#Zm9v", "umbravox:card#Zm9v" ]
    b <- assertEq "not a link" (replicate (length notLinks) (Left LinkNotALink))
            (map parseLink notLinks)
    let unknown = [ "umbravox://Card#Zm9v", "umbravox://#Zm9v", "umbravox://relay#Zm9v"
                  , "umbravox://card/#Zm9v", "umbravox://bootstraps#Zm9v"
                  , "umbravox://" ++ replicate 100000 'a' ]
    c <- assertEq "unknown kind" (replicate (length unknown) (Left LinkUnknownKind))
            (map parseLink unknown)
    d <- assertEq "empty payload" (Left LinkEmpty) (parseLink (card ""))
    pure (and [a, b, c, d])

testLimits :: IO Bool
testLimits = do
    let atLimit k = BS.replicate (linkMaxPayload k) 0xff
        kinds = [minBound .. maxBound] :: [LinkKind]
    a <- assertEq "each kind takes its limit" (map (Right . atLimit) kinds)
            [ maybe (Left LinkEmpty) (decodeLinkAs k) (encodeLink k (atLimit k)) | k <- kinds ]
    b <- assertEq "nothing over the limit is encoded" (map (const Nothing) kinds)
            [ encodeLink k (BS.snoc (atLimit k) 0) | k <- kinds ]
    c <- assertEq "an over-long link is refused" (map (const (Left LinkTooLong)) kinds)
            [ maybe (Right BS.empty) (\l -> decodeLinkAs k (l ++ "AAAA")) (encodeLink k (atLimit k))
            | k <- kinds ]
    d <- assertEq "an endless link is refused" (Left LinkTooLong)
            (decodeLinkAs LinkBootstrap ("umbravox://bootstrap#" ++ repeat 'A'))
    e <- assertEq "empty payload is not encoded" Nothing (encodeLink LinkCard BS.empty)
    f <- assertEq "the longest bootstrap link fits an input field" (Just True)
            ((<= 4096) . length <$> encodeLink LinkBootstrap (atLimit LinkBootstrap))
    pure (and [a, b, c, d, e, f])

testKinds :: IO Bool
testKinds = do
    let p = C8.pack "foo"
    a <- assertEq "the kind is returned" [Right (k, p) | k <- [minBound .. maxBound]]
            [ maybe (Left LinkEmpty) parseLink (encodeLink k p) | k <- [minBound .. maxBound] ]
    b <- assertEq "wrong kind" (Left LinkWrongKind)
            (decodeLinkAs LinkBootstrap (card "Zm9v"))
    pure (a && b)

testPastedText :: IO Bool
testPastedText = do
    a <- assertEq "line breaks and spaces are removed" (Right (C8.pack "foobar"))
            (decodeLinkAs LinkCard (cleanPastedLink "  umbravox://card#Zm9v\r\n  YmFy \n"))
    b <- assertEq "the codec itself refuses them" (Left LinkBadEncoding)
            (decodeLinkAs LinkCard "umbravox://card#Zm9v\nYmFy")
    c <- assertEq "tabs and non-ASCII spaces are not removed" "a\tb\160c\8232d"
            (cleanPastedLink "a\tb\160c\8232d")
    pure (and [a, b, c])

-- | Every payload text of up to three characters over the alphabet and some
-- others: what is accepted encodes back to the same text.
testEveryShortStringIsCanonical :: IO Bool
testEveryShortStringIsCanonical = do
    let chars = ['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "-_=+/ .\233"
        texts = concat [ sequence (replicate n chars) | n <- [1 .. 3] ]
        canonical t = case decodeLinkAs LinkCard (card t) of
            Right p -> encodeLink LinkCard p == Just (card t)
            Left _ -> True
        accepted = length [ () | t <- texts, Right _ <- [decodeLinkAs LinkCard (card t)] ]
    a <- assertEq "accepted text is canonical" True (all canonical texts)
    -- Exactly one text per byte string of one and of two bytes.
    b <- assertEq "one text per byte string" (256 + 65536) accepted
    pure (a && b)
