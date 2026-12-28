-- SPDX-License-Identifier: Apache-2.0
-- | The @relay_helpers@ option.
module Test.Network.HelperList (runTests) where

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.List (intercalate)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.App.Options (Options(..), noOptions, parseConfigText)
import UmbraVox.Network.LiveRelay.HelperList
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry(..))
import UmbraVox.Runtime.RelayNode

runTests :: IO Bool
runTests = and <$> sequence [testEntries, testRefused, testLimit, testOption, testStart]

key, other :: String
key = concat (replicate 32 "ab")
other = concat (replicate 32 "cd")

keyBytes :: BS.ByteString
keyBytes = BS.replicate 32 0xab

v4 :: Int -> String
v4 n = "203.0.113." ++ show n ++ ":7855#" ++ keyOf n
  where
    keyOf i = let t = show (1000 + i) in concat (replicate 16 t)

testEntries :: IO Bool
testEntries = do
    a <- assertEq "IPv4 without announce key"
            (Right [HelperEntry (BS.pack [203, 0, 113, 7]) 7855 keyBytes Nothing])
            (parseHelperList (" 203.0.113.7:7855#" ++ key ++ " "))
    b <- assertEq "IPv6 with announce key"
            (Right [HelperEntry (BS.pack ([0x20, 0x01, 0x0d, 0xb8] ++ replicate 11 0 ++ [1])) 443
                        keyBytes (Just (BS.replicate 32 0xcd))])
            (parseHelperList ("[2001:db8::1]:443#" ++ key ++ "#" ++ other))
    c <- assertEq "nothing listed" (Right []) (parseHelperList "  ")
    pure (and [a, b, c])

testRefused :: IO Bool
testRefused = do
    let good = "203.0.113.7:7855#" ++ key
    a <- assertEq "bad entries refused" [] (filter (not . isLeft . parseHelperList)
            [ "helper.example.org:7855#" ++ key, "127.0.0.1:7855#" ++ key, "0.0.0.0:7855#" ++ key
            , "203.0.113.7#" ++ key, "203.0.113.7:0#" ++ key, "203.0.113.7:7855#abcd"
            , good ++ "#abcd", good ++ "#" ++ other ++ "#" ++ other, good ++ ",", good ++ ",," ++ good
            , good ++ ",198.51.100.1:7855#" ++ key ])
    b <- assertEq "a name is refused with a reason"
            (Left "relay_helpers: entry 1: the address must be numeric; names are not accepted here")
            (parseHelperList ("helper.example.org:7855#" ++ key))
    pure (a && b)

testLimit :: IO Bool
testLimit = do
    let list n = intercalate "," (map v4 [1 .. n])
    a <- assertEq "64 accepted" (Right 64) (length <$> parseHelperList (list helperListMax))
    b <- assertEq "65 refused" True (isLeft (parseHelperList (list (helperListMax + 1))))
    pure (a && b)

testOption :: IO Bool
testOption = assertEq "the configuration file carries it" (Right (Just (v4 1)))
    (optRelayHelpers . ($ noOptions) <$> parseConfigText ("relay_helpers = " ++ v4 1 ++ "\n"))

testStart :: IO Bool
testStart = do
    dir <- (</> "helper-list") <$> getProjectTmpDir
    createDirectoryIfMissing True dir
    let keyPath = dir </> "never.key"
    r <- startRelayNode defaultRelayNodeConfig
        { rnKeyFile = keyPath, rnHelpers = "helper.example.org:7855#" ++ key }
    made <- doesFileExist keyPath
    assertEq "a bad line stops the start before anything is made" (True, False) (isLeft r, made)
