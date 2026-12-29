-- SPDX-License-Identifier: Apache-2.0
-- | Helpers know helpers: which relays the app gives the child, and how the
-- child proves them before it names them.
module Test.App.HelperProve (runTests) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Exception (bracket, finally)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef (modifyIORef', newIORef, readIORef)
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.Util (assertEq)
import UmbraVox.App.HelpRules (checkingRelays, listingRelays)
import UmbraVox.App.RelayPick
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client (askHelpers)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.Transport (accept, close, closeListener, listenOn)
import UmbraVox.Runtime.HelperProve

runTests :: IO Bool
runTests = do
    putStrLn "[helper-prove] the relays a helper names have proved their key"
    and <$> sequence [ testGiven, testListedAt, testPauses, testProved, testRefused ]

b32 :: Int -> ByteString
b32 = BS.replicate 32 . fromIntegral

heard :: RelaySource -> String -> Int -> RelayState -> RelayState
heard src host n = hearRelay 1800000000 src (Heard host 7855 (b32 n) (b32 0))

testGiven :: IO Bool
testGiven = do
    let st = heard FromRelay "11.1.0.1" 1 . heard FromRelay "11.2.0.1" 2
            . heard FromContact "11.2.0.1" 2 . heard FromRelay "192.168.1.5" 3
            . heard FromRelay "relay.example" 4 . heard FromEntryCode "11.5.0.1" 5
            . heard FromRelay "11.6.0.1" 6 . heard FromUser "11.6.0.1" 6
            . heard FromRelay "11.7.0.1" 7 $ emptyRelayState
        many = foldr (\n -> heard FromRelay ("11." ++ show n ++ ".0.1") n) emptyRelayState [1 .. 30]
    a <- assertEq "only what another relay alone or with a code named, public, not excluded"
        [b32 1] (map heRelayKey (checkingRelays [b32 7] st))
    b <- assertEq "never more than 16" True (length (checkingRelays [] many) <= helpersMax)
    pure (a && b)

-- | The own pair only when nothing outside it fits.
testListedAt :: IO Bool
testListedAt = do
    let drawn ns = dcState (decide (Env 1800000000 [] (const Nothing)) (Dice 0 0) (foldr entry emptyRelayState ns))
        entry n = heard FromEntryCode ("11." ++ show n ++ ".0.1") n
        at never avoid = map krKey . listingRelays never avoid . drawn
    a <- assertEq "one server, also when a contact uses it" ([b32 1], [b32 1])
        (at [] [] [1], at [] [b32 1] [1])
    b <- assertEq "two, both of the pair" 2 (length (at [] [] [1, 2]))
    c <- assertEq "three: only the one outside" 1 (length (at [] [] [1, 2, 3]))
    d <- assertEq "a relay of the settings never" [] (at [b32 1] [] [1])
    pure (and [a, b, c, d])

testPauses :: IO Bool
testPauses = assertEq "pauses grow to an hour"
    [60, 120, 240, 3600, 3600] (map retrySeconds [1, 2, 3, 7, 1000])

entryAt :: Int -> DHTNodeIdentity -> HelperEntry
entryAt port who = HelperEntry (BS.pack [127, 0, 0, 1]) (fromIntegral port) (niPublic who) Nothing

withRelay :: Int -> DHTNodeIdentity -> (RelayServer -> RelayService -> IO Bool) -> IO Bool
withRelay port ident act = do
    rs <- newRelayServer ident defaultRelayLimits (pure [])
    startRelayService rs port >>= \case
        Left e -> assertEq "relay service" "" e
        Right svc -> act rs svc `finally` stopRelayService svc

helpersAt :: RelayEntry -> IO (Maybe [HelperEntry])
helpersAt entry = parkAt entry [b32 0x71] >>= \case
    Left _ -> pure Nothing
    Right p -> do
        _ <- askHelpers (pdPark p)
        got <- timeout stepUs (readChan (pdHelpers p))
        unparkAt p
        pure got

-- | A prover whose sleeps are told and wait for leave; time moves by them.
stepped :: RelayServer -> IO (Prover, Chan Double, Chan ())
stepped rs = do
    asked <- newChan
    go <- newChan
    clock <- newIORef 0
    let sleep s = writeChan asked s >> readChan go >> modifyIORef' clock (+ s)
        how = (defaultProver rs) { pvAllowed = const True, pvClock = readIORef clock, pvSleep = sleep }
    pure (how, asked, go)

-- | Named once proved, not when the key is another, dropped when it is gone.
testProved :: IO Bool
testProved = do
    helper <- genNodeIdentity
    target <- genNodeIdentity
    other <- genNodeIdentity
    withRelay 19796 helper $ \rs _ -> do
        (how, asked, go) <- stepped rs
        let at = RelayEntry "127.0.0.1" 19796 (niPublic helper)
            given = [ entryAt 19797 target, entryAt 19797 other ]
        withRelay 19797 target $ \_ service ->
            bracket (forkIO (proveRelays how (niPublic helper) given)) killThread $ \_ -> do
                first <- timeout stepUs (readChan asked)
                named <- helpersAt at
                a <- assertEq "only the one that holds its key, after its failure's pause"
                    (Just 60, Just [entryAt 19797 target]) (first, named)
                stopRelayService service
                gone <- waitGone at go asked 8
                b <- assertEq "dropped when it proves itself no longer" True gone
                pure (a && b)

-- | Let the prover sleep and check until nothing is named.
waitGone :: RelayEntry -> Chan () -> Chan Double -> Int -> IO Bool
waitGone _ _ _ 0 = pure False
waitGone at go asked n = do
    writeChan go ()
    _ <- timeout stepUs (readChan asked)
    named <- helpersAt at
    if named == Just [] then pure True else waitGone at go asked (n - 1 :: Int)

-- | The shipped rule: a loopback address is never dialled.
testRefused :: IO Bool
testRefused = do
    helper <- genNodeIdentity
    target <- genNodeIdentity
    withRelay 19798 helper $ \rs _ ->
        bracket (listenOn 19799) closeListener $ \listener -> do
            proveRelays (defaultProver rs) (niPublic helper) [entryAt 19799 target]
            got <- timeout 500000 (accept listener)
            mapM_ close got
            assertEq "no connection to a private address" True (maybe True (const False) got)
