-- SPDX-License-Identifier: Apache-2.0
-- | What imported bootstrap lists do to a running client: the relays in use,
-- and that removal and expiry end the use at once (A6 part 5).
module Test.Network.BootstrapEffect (runTests, signed, importInto, importAt, nodeAt) where

import Control.Concurrent (myThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64, Word8)

import Test.TUI.Contacts (Peer(..), mkPeer, storeOf)
import Test.Util (assertEq, withLoopback)
import UmbraVox.App.Relays (offCallerIfLookup, usableRelaysWith)
import UmbraVox.App.Shutdown (dhtGeneration, shutdownNetworking)
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapStore
import UmbraVox.Identity.Store (identityStoreChangeBootstrap)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.Service (DHTService(..), DHTServiceConfig(..))
import UmbraVox.Network.DHT.Types (DHTNode(..))
import UmbraVox.Network.DHT.Stem (dialableNodes)
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.TUI.BootstrapApply (applyBootstrapChange)
import UmbraVox.TUI.RuntimeBootstrap (bootstrapStep, listedPeersNow, noticeExpiry)
import UmbraVox.TUI.RuntimeNetwork (restartDHT, startDHTParticipation, stopDHTParticipation)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[Bootstrap-Effect] relays in use; removal and expiry act at once"
    and <$> sequence [testDerived, testOffline, testExpired, testRestart, testStep, testStops
                  , testNotice, testOffCaller]

nodeAt :: String -> Word8 -> Entry
nodeAt host k = Entry host 7854 (BS.replicate 32 k) "op"

-- | A list of signer @n@: bytes and contents.
signed :: Word8 -> Word64 -> Word64 -> Word64 -> [Entry] -> [Entry] -> IO (ByteString, Manifest)
signed n number issued expires peers relays = do
    let m = Manifest BS.empty number issued expires "list" peers relays Nothing
    bytes <- signManifest (BS.replicate 32 n) m >>= maybe (ioError (userError "refused")) pure
    decoded <- decodeManifest bytes >>= either (ioError . userError . show) pure
    pure (bytes, decoded)

importAt :: Word64 -> AppState -> (ByteString, Manifest) -> (Int, Int) -> IO ()
importAt now st (bytes, m) (peers, relays) = do
    store <- storeOf (Peer st)
    let apply = importList now True bytes m (fromIntegral peers, fromIntegral relays)
    r <- identityStoreChangeBootstrap store (either (const Nothing) Just . apply)
    either (ioError . userError . show) pure r

importInto :: AppState -> (ByteString, Manifest) -> (Int, Int) -> IO ()
importInto st l ticks = do
    now <- clock
    importAt now st l ticks

clock :: IO Word64
clock = floor <$> getPOSIXTime

removeAll :: AppState -> IO ()
removeAll st = do
    store <- storeOf (Peer st)
    void (identityStoreChangeBootstrap store (const (Just emptyBootstrap)))

hosts :: AppState -> IO [String]
hosts st = do
    let resolve name = pure (if name == "local.example" then ["10.0.0.9"] else ["192.0.2.7"])
    map reHost <$> usableRelaysWith resolve (asConfig st)

testDerived :: IO Bool
testDerived = do
    Peer st <- mkPeer "effect-derived"
    now <- clock
    let relays = [ nodeAt "192.0.2.5" 1, nodeAt "192.0.2.6" 2, nodeAt "local.example" 3
                 , nodeAt "relay.example" 4 ]
    l <- signed 1 1 (now - 10) (now + 86400) [] relays
    importInto st l (0, 13)  -- ticks 1, 3 and 4
    got <- hosts st
    configured <- readIORef (cfgRelayEntries (asConfig st))
    a <- assertEq "ticked relays only, a name only at a public address" ["192.0.2.5", "192.0.2.7"] got
    b <- assertEq "the relays setting is not written" [] configured
    removeAll st
    c <- assertEq "removal ends the use" [] =<< hosts st
    pure (a && b && c)

testOffline :: IO Bool
testOffline = do
    Peer st <- mkPeer "effect-offline"
    now <- clock
    l <- signed 1 1 (now - 10) (now + 86400) [] [nodeAt "relay.example" 1]
    importInto st l (0, 1)
    writeIORef (cfgOffline (asConfig st)) True
    looked <- newIORef (0 :: Int)
    r <- usableRelaysWith (\_ -> modifyIORef' looked (+ 1) >> pure ["192.0.2.7"]) (asConfig st)
    n <- readIORef looked
    assertEq "offline: no name is looked up" (0, 0) (n, length r)

testExpired :: IO Bool
testExpired = do
    Peer st <- mkPeer "effect-expired"
    now <- clock
    l <- signed 1 1 (now - 1000) (now - 1) [] [nodeAt "192.0.2.5" 1]
    importAt (now - 500) st l (0, 1)
    assertEq "an expired list's relay is not used" [] =<< hosts st

inTable :: AppState -> IO [String]
inTable st = do
    mDHT <- readIORef (dmDHTState (cfgDiscoveryManager (asConfig st)))
    maybe (pure []) (\d -> map dhtAddress <$> dialableNodes (dhRoutingTable d)) mDHT

-- | The nodes the running service was started with.  The table is no witness
-- of them: a node that does not answer the first round leaves it at once.
startedWith :: AppState -> IO [String]
startedWith st = do
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager (asConfig st)))
    pure (maybe [] (map (takeWhile (/= '#')) . dscBootstrapNodes . dsvConfig) mSvc)

-- | A restarted node has a new key.
selfId :: AppState -> IO String
selfId st = do
    mDHT <- readIORef (dmDHTState (cfgDiscoveryManager (asConfig st)))
    pure (maybe "" (show . dhSelfId) mDHT)

testRestart :: IO Bool
testRestart = do
    Peer st <- mkPeer "effect-restart"
    now <- clock
    l <- signed 1 1 (now - 10) (now + 86400) [nodeAt "192.0.2.1" 1] []
    importInto st l (1, 0)
    writeIORef (cfgDHTPort (asConfig st)) 23471
    started <- startDHTParticipation st
    before <- startedWith st
    firstNode <- selfId st
    removeAll st
    applyBootstrapChange st
    after <- (,) <$> startedWith st <*> inTable st
    secondNode <- selfId st
    on <- readIORef (cfgDHTEnabled (asConfig st))
    stopDHTParticipation st
    a <- assertEq "discovery starts with the listed node" (Right (), ["192.0.2.1:7854"]) (started, before)
    b <- assertEq "removal restarts discovery at once, without the node" (True, True, ([], []))
            (on, firstNode /= secondNode, after)
    pure (a && b)

-- | Discovery on with one listed node that expires 100 s from @now@.
watched :: String -> IO (AppState, Word64, [Entry])
watched name = do
    Peer st <- mkPeer name
    now <- clock
    l <- signed 1 1 (now - 10) (now + 100) [nodeAt "192.0.2.1" 1] []
    importInto st l (1, 0)
    used <- listedPeersNow (asConfig st) now
    writeIORef (cfgDHTPort (asConfig st)) 23471
    startDHTParticipation st >>= either (ioError . userError) pure
    pure (st, now, used)

running :: AppState -> IO Bool
running st = readIORef (cfgDHTEnabled (asConfig st))

testStep :: IO Bool
testStep = do
    (st, now, used) <- watched "effect-step"
    g <- dhtGeneration (asConfig st)
    restarts <- newIORef (0 :: Int)
    let step t = bootstrapStep st g used t (modifyIORef' restarts (+ 1))
    same <- step now
    later <- step (now + 101)
    n <- readIORef restarts
    said <- readIORef (asStatusMsg st)
    stopDHTParticipation st
    stale <- step (now + 101)
    a <- assertEq "nothing changed: keep watching" (True, 1) (same, length used)
    b <- assertEq "expiry restarts discovery once and says so" (False, 1, True)
            (later, n, not (null said))
    c <- assertEq "an older watcher ends" False stale
    pure (a && b && c)

-- | The list expires after @stop@: the watcher starts nothing.  With
-- @between@ the stop happens after its check, before its restart.
stopped :: String -> Bool -> (AppState -> IO ()) -> IO Bool
stopped name between stop = do
    (st, now, used) <- watched ("effect-" ++ name ++ show between)
    g <- dhtGeneration (asConfig st)
    let restart = (if between then stop st else pure ()) >> restartDHT st g
    if between then pure () else stop st
    _ <- bootstrapStep st g used (now + 101) restart
    on <- running st
    stopDHTParticipation st
    assertEq (name ++ (if between then " between check and restart" else "") ++ ": nothing starts") False on

testStops :: IO Bool
testStops = fmap and . sequence $
    [ stopped name between stop | (name, stop) <- stops, between <- [False, True] ]
  where
    stops =
        [ ("offline", \st -> writeIORef (cfgOffline (asConfig st)) True >> shut st)
        , ("lock", \st -> writeIORef (cfgLocked (asConfig st)) True >> shut st)
        , ("discovery off", stopDHTParticipation) ]
    shut st = void (shutdownNetworking (asConfig st) "test")

-- | F5: a list with only relays is warned about too, once per list and run.
testNotice :: IO Bool
testNotice = do
    Peer st <- mkPeer "effect-notice"
    now <- clock
    l <- signed 1 1 (now - 10) (now + 86400) [] [nodeAt "192.0.2.5" 1]
    importInto st l (0, 1)
    first <- noticeExpiry (asConfig st) now
    again <- noticeExpiry (asConfig st) now
    assertEq "a relay-only list is warned about once" (True, False) (first /= Nothing, again /= Nothing)

-- | F6: work that would wait for a name lookup leaves the caller's thread.
testOffCaller :: IO Bool
testOffCaller = do
    Peer st <- mkPeer "effect-off-caller"
    now <- clock
    l <- signed 1 1 (now - 10) (now + 86400) [] [nodeAt "relay.invalid" 1]
    importInto st l (0, 1)
    ran <- newEmptyMVar
    caller <- myThreadId
    offCallerIfLookup (asConfig st) (myThreadId >>= putMVar ran)
    worker <- takeMVar ran
    assertEq "a pending lookup is not made on the caller" False (worker == caller)
