-- SPDX-License-Identifier: Apache-2.0
-- | A small strict JSON reader for the pinned test-vector corpora (ASCII
-- JSON, integer numbers only).  Shared by the ML-KEM known-answer suite and
-- the upstream Wycheproof suite; moved here unchanged from
-- "Test.Crypto.Vectors.MLKEM_KAT".  A malformed document is Nothing, never a
-- partial value.
module Test.Crypto.Vectors.JSON
    ( JValue (..)
    , parseJSON
    , field
    , stringOf
    , numberOf
    , arrayOf
    ) where

import Data.Char (chr, digitToInt, isDigit, isHexDigit)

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
