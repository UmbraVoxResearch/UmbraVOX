-- SPDX-License-Identifier: Apache-2.0
-- | Relay protocol 3 codec: every message, exact lengths, the version byte of
-- the first message and the relay's Noise prologue.
module Test.Network.RelayCodec (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import qualified Data.ByteString as BS
import Data.Maybe (isJust, isNothing)
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise (noiseHandshakeInitiatorWhyWith, noiseHandshakeResponderWith)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)

runTests :: IO Bool
runTests = do
    results <- sequence
        [ testMessages, testConnect, testPark, testFixed, testHelpers, testReach, testExtend
        , testFirst, testPrologue ]
    pure (and results)

rid, token, key :: BS.ByteString
rid = BS.replicate 32 0x31
token = BS.replicate 16 0x41
key = BS.replicate 32 0x51

helper4, helper6 :: HelperEntry
helper4 = HelperEntry (BS.pack [198, 51, 100, 4]) 7855 key (Just (BS.replicate 32 0x52))
helper6 = HelperEntry (BS.replicate 16 0x20) 65535 key Nothing

extend4, extend6 :: RelayMsg
extend4 = Extend (ExtendTarget (BS.pack [198, 51, 100, 4]) 443 key)
extend6 = Extend (ExtendTarget (BS.replicate 16 0x20) 65535 key)

roundTrips :: RelayMsg -> Bool
roundTrips m = decodeRelayMsg (encodeRelayMsg m) == Just m

rejected :: [BS.ByteString] -> Bool
rejected = all (isNothing . decodeRelayMsg)

testMessages :: IO Bool
testMessages = do
    let msgs = [ Connect [rid], Connect [rid, key], Connect [rid, key, rid]
               , Park (replicate 16 rid), Park (replicate 240 rid), Parked, Connected
               , Incoming rid token, Accept token, Ping, Pong, Helpers, HelpersAre []
               , HelpersAre [helper4, helper6], HelpersAre (replicate 16 helper6)
               , Extended, Transit, TransitOk, extend4, extend6
               , Refused RefuseVersion ]
    a <- assertEq "every protocol 3 message round-trips" [] (filter (not . roundTrips) msgs)
    b <- assertEq "protocol 1 tags and empty INCOMING rejected" True
        (rejected [BS.cons 0x01 rid, BS.pack [0x81, 0, 0, 15, 60], BS.singleton 0x83])
    pure (a && b)

testConnect :: IO Bool
testConnect = do
    a <- assertEq "one id is the same bytes as before" (BS.cons 0x02 rid)
        (encodeRelayMsg (Connect [rid]))
    let lengths = [0, 1, 31, 33, 63, 65, 95, 97, 128]
    b <- assertEq "CONNECT takes 32, 64 or 96 bytes only" True
        (rejected [BS.cons 0x02 (BS.replicate n 0) | n <- lengths])
    pure (a && b)

park :: Int -> Int -> BS.ByteString
park n bytes = BS.pack [0x06, fromIntegral n] <> BS.replicate bytes 0

testPark :: IO Bool
testPark = do
    a <- assertEq "n must be 16, 32 .. 240" True
        (rejected [park n (n * 32) | n <- [0, 1, 15, 17, 31, 241, 255]])
    b <- assertEq "the ids must be exactly n" True
        (rejected [BS.singleton 0x06, park 16 (16 * 32 - 1), park 16 (16 * 32 + 1)
                  , park 32 (16 * 32)])
    pure (a && b)

testFixed :: IO Bool
testFixed = do
    let exact = [ (0x87, 0), (0x83, 48), (0x07, 16), (0x08, 0), (0x88, 0), (0x09, 0) ]
        wrong = [ BS.cons t (BS.replicate n 0)
                | (t, len) <- exact, n <- [len - 1, len + 1], n >= 0 ]
    a <- assertEq "fixed messages take their exact length" True (rejected wrong)
    b <- assertEq "unknown refusal reason" True (rejected [BS.pack [0x8F, 5]])
    pure (a && b)

testHelpers :: IO Bool
testHelpers = do
    let one = encodeRelayMsg (HelpersAre [helper4])
        entry = BS.drop 2 one
        withCount n es = BS.pack [0x89, n] <> BS.concat es
        badAddress len = withCount 1 [BS.cons len (BS.replicate (fromIntegral len + 66) 1)]
        noPort = encodeRelayMsg (HelpersAre [helper4 { hePort = 0 }])
    a <- assertEq "address length 4 or 16 only" True (rejected (map badAddress [0, 3, 5, 15, 17]))
    b <- assertEq "count and length must agree" True
        (rejected [ BS.singleton 0x89, withCount 0 [entry], withCount 2 [entry]
                  , BS.init one, BS.snoc one 0 ])
    c <- assertEq "at most 16 entries" True (rejected [withCount 17 (replicate 17 entry)])
    d <- assertEq "port 0 refused" True (rejected [noPort])
    pure (a && b && c && d)

testReach :: IO Bool
testReach = do
    let v4 = BS.pack [198, 51, 100, 4]
        msgs = [ Reach True 7855, Reach False 0, Reach True 65535, Reached Nothing
               , Reached (Just v4), Reached (Just (BS.replicate 16 0x20)) ]
    a <- assertEq "REACH and its answer round-trip" [] (filter (not . roundTrips) msgs)
    b <- assertEq "REACH bytes" (BS.pack [0x04, 1, 0x1e, 0xaf]) (encodeRelayMsg (Reach True 7855))
    c <- assertEq "malformed REACH and answers rejected" True (rejected
        [ BS.pack [0x04, 1, 0], BS.pack [0x04, 2, 0, 1], BS.pack [0x04, 1, 0, 1, 0]
        , BS.pack [0x85], BS.pack [0x85, 0], BS.pack [0x85, 0, 4], BS.pack [0x85, 0, 0, 0]
        , BS.pack [0x85, 2, 0], BS.pack [0x85, 1, 0], BS.pack [0x85, 1, 4, 1, 2, 3]
        , BS.pack [0x85, 1, 5, 1, 2, 3, 4, 5], BS.pack [0x85, 1, 4, 1, 2, 3, 4, 5] ])
    pure (a && b && c)

-- | One size for both families; every cut and any trailing byte refused.
testExtend :: IO Bool
testExtend = do
    let sizes = map (BS.length . encodeRelayMsg) [extend4, extend6]
    a <- assertEq "EXTEND is 51 bytes for both families" [51, 51] sizes
    let cuts m = [ BS.take n (encodeRelayMsg m) | n <- [1 .. BS.length (encodeRelayMsg m) - 1] ]
        longer m = BS.snoc (encodeRelayMsg m) 0
    b <- assertEq "every cut and a trailing byte refused" True
        (rejected (concatMap cuts [extend4, extend6] ++ map longer [extend4, extend6, Extended, Transit, TransitOk]))
    c <- assertEq "port 0 refused" True
        (rejected [encodeRelayMsg (Extend (ExtendTarget (BS.replicate 16 0x20) 0 key))])
    pure (a && b && c)

testFirst :: IO Bool
testFirst = do
    let msg = Connect [rid]
    a <- assertEq "first message carries version 3" (BS.cons 3 (encodeRelayMsg msg))
        (encodeFirstMessage msg)
    b <- assertEq "first message decodes" (FirstMessage msg)
        (decodeFirstMessage (encodeFirstMessage msg))
    c <- assertEq "another version is told apart" [OtherVersion, OtherVersion]
        (map decodeFirstMessage [BS.cons 2 (encodeRelayMsg msg), BS.singleton 4])
    d <- assertEq "empty or malformed" [Unreadable, Unreadable, Unreadable]
        (map decodeFirstMessage [BS.empty, BS.singleton 3, BS.pack [3, 0x7F]])
    pure (a && b && c && d)

-- | The relay prologue on both sides completes; on one side only it fails.
testPrologue :: IO Bool
testPrologue = do
    a <- assertEq "same prologue: handshake completes" (True, True)
        =<< handshakeWith relayPrologue relayPrologue
    b <- assertEq "different prologue: neither side completes" (False, False)
        =<< handshakeWith relayPrologue "UmbraVox_v1"
    pure (a && b)

handshakeWith :: BS.ByteString -> BS.ByteString -> IO (Bool, Bool)
handshakeWith mine theirs = do
    server <- genNodeIdentity
    client <- genNodeIdentity
    (c, s) <- newLoopbackPair "prologue"
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- noiseHandshakeResponderWith theirs (niSecret server) (niPublic server) (AnyTransport s)
        -- A refusing responder sends nothing: closing ends the initiator's read.
        if isJust r then pure () else anyClose (AnyTransport s)
        putMVar done (isJust r)
    i <- timeout 20000000 (noiseHandshakeInitiatorWhyWith mine (niSecret client) (niPublic client)
            (niPublic server) (const (pure True)) (AnyTransport c))
    responded <- timeout 20000000 (takeMVar done)
    pure (maybe False (either (const False) (const True)) i, responded == Just True)
