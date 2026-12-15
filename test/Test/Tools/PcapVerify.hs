-- SPDX-License-Identifier: Apache-2.0
-- | Fail-closed behaviour of the pcap traffic verifier (M40.71b): a check
-- that cannot run (no capture, tcpdump missing or failing) is a failure,
-- never a pass.
module Test.Tools.PcapVerify (runTests) where

import Test.Util (assertEq)
import UmbraVox.Tools.PcapVerify
    ( analyzeAndCheckEntropy, analyzeCiphertextEntropy, analyzePcapFile
    , checkAndReportNonces, checkNonceUniqueness )

-- | A capture that does not exist: tcpdump fails (or is absent) on it.
missing :: FilePath
missing = "build/test-tmp/pcap-verify-no-such-capture.pcap"

runTests :: IO Bool
runTests = do
    putStrLn "Test.Tools.PcapVerify"
    putStrLn (replicate 40 '-')
    leak <- analyzePcapFile missing ["hello"]
    a <- assertEq "plaintext check of an unreadable capture fails" False leak
    ent <- analyzeCiphertextEntropy missing
    b <- assertEq "no entropy measured for an unreadable capture" Nothing ent
    entOk <- analyzeAndCheckEntropy missing
    c <- assertEq "entropy check of an unreadable capture fails" False entOk
    (total, _, _) <- checkNonceUniqueness missing
    d <- assertEq "no nonce candidates in an unreadable capture" 0 total
    nonceOk <- checkAndReportNonces missing
    e <- assertEq "nonce check with no candidates fails" False nonceOk
    pure (and [a, b, c, d, e])
