-- SPDX-License-Identifier: Apache-2.0
-- | Small tables kept as one setting of the identity store: rows of one
-- size, each found by its first eight bytes (of a contact's fingerprint),
-- newest first, at most as many as a setting holds.  Pure.
module UmbraVox.App.SettingRows
    ( rowKeyLen
    , rowsOf
    , rowBytes
    , lookupRow
    , putRow
    , dropRow
    , maxRows
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (find)

rowKeyLen :: Int
rowKeyLen = 8

-- | As many rows of @size@ bytes as fit one setting (512 bytes).
maxRows :: Int -> Int
maxRows size = 512 `div` size

-- | The rows of a value; a value of another shape holds none.
rowsOf :: Int -> Maybe ByteString -> [ByteString]
rowsOf size (Just bs) | size > 0, BS.length bs `mod` size == 0 = go bs
  where
    go b = if BS.null b then [] else BS.take size b : go (BS.drop size b)
rowsOf _ _ = []

rowBytes :: [ByteString] -> Maybe ByteString
rowBytes [] = Nothing
rowBytes rows = Just (BS.concat rows)

keyOf :: ByteString -> ByteString
keyOf = BS.take rowKeyLen

lookupRow :: ByteString -> [ByteString] -> Maybe ByteString
lookupRow k = find ((== keyOf k) . keyOf)

dropRow :: ByteString -> [ByteString] -> [ByteString]
dropRow k = filter ((/= keyOf k) . keyOf)

-- | @row@ in front, replacing the one with its key; the oldest is dropped
-- from a full table.
putRow :: ByteString -> [ByteString] -> [ByteString]
putRow row rows = take (maxRows (BS.length row)) (row : dropRow row rows)
