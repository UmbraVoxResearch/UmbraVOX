-- SPDX-License-Identifier: Apache-2.0
-- | Client self-announcement (D22-06, doc/recovery/NODE-EXCHANGE.md
-- section 3): the wire values; what a node checks before it lists a client;
-- that a client with the setting off is findable by no path; and the switch.
module Test.Network.SelfAnnounce (runTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (finally)
import Control.Monad (replicateM_)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (isInfixOf)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq)
import UmbraVox.App.Findable
import UmbraVox.Network.DHT (DHTState(..), handleMessageObserved)
import UmbraVox.Network.DHT.RoutingTable (RoutingTable, insertNode, lookupNode, newRoutingTable)
import UmbraVox.Network.DHT.RPC (decodeDHTMessage, encodeDHTMessage, encodeObservedAddr
    , observedAddrV4, observedAddrV6)
import UmbraVox.Network.DHT.SelfAnnounce
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport (dhtSendRPC, niPublic)
import UmbraVox.Network.DHT.Types
import UmbraVox.Network.Discovery (DiscoveryManager(..), stopDHT)
import UmbraVox.Network.LiveRelay.Protocol (parseRelayEntry)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Dialog (privacyOverlayLines)
import UmbraVox.TUI.RuntimeFindable (setFindable, toggleFindable)
import UmbraVox.TUI.RuntimeNetwork (startDHTParticipation)
import UmbraVox.TUI.RuntimeReach (setRelayOnly, setRequestPolicy)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    results <- sequence
        [ testEncoding, testPorts, testTargetAndListing, testLimits, testNetworkCap
        , testPrivateSources, testCapUnderWay, testNotFindableWhenOff, testUnreachable, testSwitch
        , testOffWhileOffline ]
    pure (and results)

testEncoding :: IO Bool
testEncoding = do
    self <- deriveNodeId (BS.replicate 32 1)
    let rt m = decodeDHTMessage (encodeDHTMessage m)
        req = encodeDHTMessage (AnnounceSelf self 7854)
        rep = encodeDHTMessage (AnnounceSelfReply self AnnounceListed)
    a <- assertEq "request and every answer round trip" True
        (all (\m -> rt m == Just m)
            (AnnounceSelf self 65535 : map (AnnounceSelfReply self)
                [AnnounceListed, AnnounceUnreachable, AnnounceRefused]))
    b <- assertEq "truncated, long and unknown values are refused" (replicate 5 Nothing)
        [ decodeDHTMessage (BS.init req), decodeDHTMessage (req <> BS.singleton 0)
        , decodeDHTMessage (BS.init rep), decodeDHTMessage (BS.init rep <> BS.singleton 4)
        , decodeDHTMessage (rep <> BS.singleton 0) ]
    pure (a && b)

testPorts :: IO Bool
testPorts = assertEq "system ports are never dialled; 1024-65535 are"
    [False, False, False, True, True, False]
    (map announcePortOk [0, 22, 1023, 1024, 65535, 65536])

-- | A node's table and announcer with a dialler that records its targets.
data Lister = Lister RoutingTable Announcer (IORef [String])

mkLister :: AnnounceLimits -> Bool -> IO Lister
mkLister lim answers = do
    rt <- newRoutingTable (NodeId (BS.replicate 32 0)) 20
    an <- newAnnouncer lim
    dialled <- newIORef []
    installDialBack an (\n -> modifyIORef' dialled (dhtAddress n :) >> pure answers)
    pure (Lister rt an dialled)

quick :: AnnounceLimits
quick = defaultAnnounceLimits { alDeadlineUs = 200000 }

keyOf :: Int -> BS.ByteString
keyOf i = BS.pack (map fromIntegral [i, i `div` 256] ++ replicate 30 5)

from :: [Int] -> Maybe BS.ByteString
from = Just . encodeObservedAddr observedAddrV4 . BS.pack . map fromIntegral

announce :: Lister -> Int -> [Int] -> Int -> Word64 -> IO AnnounceAnswer
announce (Lister rt an _) i ip port now = handleAnnounce an rt (Just (keyOf i)) (from ip) port now

testTargetAndListing :: IO Bool
testTargetAndListing = do
    l@(Lister rt an dialled) <- mkLister quick True
    r <- announce l 1 [198, 51, 100, 7] 7854 1000
    nid <- deriveNodeId (keyOf 1)
    listed <- fmap dhtAddress <$> lookupNode rt nid
    targets <- readIORef dialled
    a <- assertEq "only the observed source is dialled, then listed"
        (AnnounceListed, Just "198.51.100.7:7854", ["198.51.100.7:7854"]) (r, listed, targets)
    noAddr <- handleAnnounce an rt (Just (keyOf 2)) Nothing 7854 1000
    noKey <- handleAnnounce an rt Nothing (from [198, 51, 100, 8]) 7854 1000
    low <- announce l 3 [198, 51, 100, 9] 22 1000
    n <- length <$> readIORef dialled
    b <- assertEq "no source, no key or a system port: refused, nothing dialled"
        ([AnnounceRefused, AnnounceRefused, AnnounceRefused], 1) ([noAddr, noKey, low], n)
    dead@(Lister rt2 _ _) <- mkLister quick False
    t0 <- getMonotonicTimeNSec
    u <- announce dead 1 [198, 51, 100, 7] 7854 1000
    t1 <- getMonotonicTimeNSec
    absent <- lookupNode rt2 nid
    c <- assertEq "a failed check: unreachable, not listed, answered no sooner than the deadline"
        (AnnounceUnreachable, Nothing, True) (u, absent, t1 - t0 >= 200000000)
    pure (a && b && c)

testLimits :: IO Bool
testLimits = do
    l <- mkLister quick { alListedPerNetwork = 100 } True
    first <- announce l 1 [203, 0, 113, 1] 7854 1000
    again <- announce l 1 [203, 0, 113, 1] 7854 1059
    later <- announce l 1 [203, 0, 113, 1] 7854 1060
    a <- assertEq "one check a minute per node" [AnnounceListed, AnnounceRefused, AnnounceListed]
        [first, again, later]
    net <- mkLister quick { alListedPerNetwork = 100 } True
    rs <- mapM (\i -> announce net i [203, 0, 113, i] 7854 1000) [1 .. 7]
    other <- announce net 8 [192, 0, 2, 1] 7854 1000
    aged <- announce net 9 [203, 0, 113, 9] 7854 1600
    b <- assertEq "six checks per source network in ten minutes; another network is free"
        (6, AnnounceRefused, AnnounceListed, AnnounceListed)
        (length (filter (== AnnounceListed) rs), last rs, other, aged)
    glob <- mkLister quick True
    gs <- mapM (\i -> announce glob i [10, i, 0, 1] 7854 1000) [1 .. 31]
    c <- assertEq "thirty checks a minute in all" (30, AnnounceRefused)
        (length (filter (== AnnounceListed) gs), last gs)
    -- Four checks under way: the fifth is refused.
    rt <- newRoutingTable (NodeId (BS.replicate 32 0)) 20
    an <- newAnnouncer defaultAnnounceLimits
    gate <- newEmptyMVar
    inDial <- newIORef (0 :: Int)
    installDialBack an (\_ -> do
        atomicModifyIORef' inDial (\n -> (n + 1, ()))
        takeMVar gate
        pure False)
    let ask i = handleAnnounce an rt (Just (keyOf i)) (from [10, i, 0, 1]) 7854 1000
    mapM_ (\i -> forkIO (ask i >> pure ())) [1 .. 4]
    threadDelay 200000
    fifth <- ask 5
    running <- readIORef inDial
    mapM_ (\_ -> putMVar gate ()) [1 .. 4 :: Int]
    d <- assertEq "four checks at once" (4, AnnounceRefused) (running, fifth)
    pure (a && b && c && d)

testNetworkCap :: IO Bool
testNetworkCap = do
    l <- mkLister quick True
    rs <- mapM (\i -> announce l i [203, 0, 113, i] 7854 1000) [1 .. 3]
    other <- announce l 4 [192, 0, 2, 1] 7854 1000
    relisted <- announce l 1 [203, 0, 113, 1] 7854 1100
    assertEq "two announced nodes per network; one of them may come again"
        ([AnnounceListed, AnnounceListed, AnnounceRefused], AnnounceListed, AnnounceListed) (rs, other, relisted)

-- | A node that knows a public node never lists a private, loopback or
-- link-local source; a purely private table (a test network) does.
testPrivateSources :: IO Bool
testPrivateSources = do
    let holding host = do
            l@(Lister rt _ _) <- mkLister quick { alListedPerNetwork = 100 } True
            nid <- deriveNodeId (keyOf 500)
            _ <- insertNode rt (DHTNode nid (keyOf 500) (host ++ ":7854") 1000 Nothing)
            pure l
        v6 bytes = Just (encodeObservedAddr observedAddrV6 (BS.pack bytes))
        v4 = [ from [10, 0, 0, 5], from [172, 16, 0, 1], from [192, 168, 1, 2], from [100, 64, 0, 1]
             , from [127, 0, 0, 1], from [169, 254, 1, 1] ]
        local = v4 ++ [ v6 (replicate 15 0 ++ [1]), v6 ([0xfe, 0x80] ++ replicate 13 0 ++ [1])
                      , v6 ([0xfd] ++ replicate 14 0 ++ [1]) ]
        askAll (Lister rt an _) = mapM (\(i, src) -> handleAnnounce an rt (Just (keyOf i)) src 7854 1000)
            (zip [1 ..] local)
    public@(Lister _ _ dialled) <- holding "192.0.2.50"
    refused <- askAll public
    n <- length <$> readIORef dialled
    a <- assertEq "a node knowing a public node refuses every local source, dialling none"
        (map (const AnnounceRefused) local, 0) (refused, n)
    other <- announce public 40 [198, 51, 100, 7] 7854 1000
    b <- assertEq "a public source is still listed" AnnounceListed other
    private <- holding "10.9.9.9"
    listed <- askAll private
    c <- assertEq "a purely private table lists them" (map (const AnnounceListed) local) listed
    pure (a && b && c)

-- | The two-per-network cap counts the checks under way.
testCapUnderWay :: IO Bool
testCapUnderWay = do
    rt <- newRoutingTable (NodeId (BS.replicate 32 0)) 20
    an <- newAnnouncer defaultAnnounceLimits
    gate <- newEmptyMVar
    inDial <- newIORef (0 :: Int)
    answers <- newIORef []
    installDialBack an (\_ -> do
        atomicModifyIORef' inDial (\k -> (k + 1, ()))
        takeMVar gate
        pure True)
    let ask i = handleAnnounce an rt (Just (keyOf i)) (from [203, 0, 113, i]) 7854 1000
            >>= \r -> atomicModifyIORef' answers (\rs -> (r : rs, ()))
    mapM_ (\i -> forkIO (ask i) >> threadDelay 100000) [1, 2, 3]
    under <- readIORef inDial
    early <- readIORef answers
    replicateM_ under (putMVar gate ())
    threadDelay 200000
    done <- readIORef answers
    assertEq "two checks of one network under way: the third is refused undialled"
        (2, [AnnounceRefused], 2) (under, early, length (filter (== AnnounceListed) done))

-- Live nodes on loopback ----------------------------------------------------

start :: Int -> [String] -> IO DHTService
start port boot = startDHTService (defaultDHTServiceConfig port) { dscBootstrapNodes = boot } Nothing
    >>= either (ioError . userError) pure

idOf :: DHTService -> IO NodeId
idOf = deriveNodeId . niPublic . dsvIdentity

-- | The address node @s@ holds for @c@, and what it tells a third node.
seenBy :: Int -> DHTService -> DHTService -> IO (Maybe String, Bool, Bool)
seenBy asker s c = do
    cid <- idOf c
    stranger <- deriveNodeId (keyOf asker)   -- one sample a minute each
    held <- fmap dhtAddress <$> lookupNode (dhRoutingTable (dsvState s)) cid
    now <- floor <$> getPOSIXTime
    found <- handleMessageObserved (dsvState s) (FindNode stranger cid) Nothing Nothing now
    sample <- handleMessageObserved (dsvState s) (SampleNodes stranger) Nothing Nothing now
    let has ns = cid `elem` map dhtNodeId ns
    pure ( held
         , case found of Just (FindNodeReply _ ns) -> has ns; _ -> False
         , case sample of Just (SampleNodesReply _ ns) -> has ns; _ -> False )

round' :: DHTService -> IO ()
round' c = do
    now <- floor <$> getPOSIXTime
    announceRound (dhSelfAnnounce (dsvState c)) (dhRoutingTable (dsvState c)) (dhtSendRPC (dsvTransport c)) now

-- | A client with the setting off talks to a node (lookups, node exchange,
-- inbound connections) and is findable through none of it; with it on, the
-- node lists it and passes it on.
testNotFindableWhenOff :: IO Bool
testNotFindableWhenOff = do
    s <- start 19670 []
    let boot = [serviceNodeSpec s "127.0.0.1"]
    c <- start 19671 boot
    (`finally` (stopDHTService c >> stopDHTService s)) $ do
        threadDelay 1500000
        round' c
        off <- seenBy 90 s c
        status <- announceStatus (dhSelfAnnounce (dsvState c))
        a <- assertEq "setting off: known to the node, without an address, passed to nobody"
            ((Just "", False, False), FindableOff) (off, status)
        setAnnounceGate (dhSelfAnnounce (dsvState c)) (pure True)
        round' c
        on <- seenBy 91 s c
        status' <- announceStatus (dhSelfAnnounce (dsvState c))
        b <- assertEq "setting on: listed at its own address and passed on, status says since when"
            ((Just "127.0.0.1:19671", True, True), True)
            (on, case status' of FindableSince _ -> True; _ -> False)
        later <- (+ announceAgainSeconds) . floor <$> getPOSIXTime
        announceRound (dhSelfAnnounce (dsvState c)) (dhRoutingTable (dsvState c)) (\_ _ -> pure Nothing) later
        silent <- announceStatus (dhSelfAnnounce (dsvState c))
        d <- assertEq "no node answers any more: no claim of being announced" FindableWaiting silent
        pure (a && b && d)

testUnreachable :: IO Bool
testUnreachable = do
    s <- start 19672 []
    c <- start 19673 [serviceNodeSpec s "127.0.0.1"]
    (`finally` (stopDHTService c >> stopDHTService s)) $ do
        threadDelay 1500000
        let sa = dhSelfAnnounce (dsvState c)
        setAnnouncePort sa 19674    -- nothing listens there
        setAnnounceGate sa (pure True)
        round' c
        status <- announceStatus sa
        (held, _, _) <- seenBy 92 s c
        assertEq "a port that does not answer: not listed, and the status says so"
            (FindableUnreachable, Just "") (status, held)

-- The switch ------------------------------------------------------------------

testSwitch :: IO Bool
testSwitch = do
    st <- mkTestState
    let cfg = asConfig st
        dm = cfgDiscoveryManager cfg
        key = fmap (fmap (niPublic . dsvIdentity)) (readIORef (dmDHTService dm))
    writeIORef (cfgDHTPort cfg) 19675
    a <- assertEq "off by default" FindableSettingOff =<< findableState cfg
    toggleFindable st
    dlg <- readIORef (asDialogMode st)
    early <- readIORef (cfgFindable cfg)
    b <- assertEq "switching on shows the warning first" (True, False)
        (case dlg of
            Just (DlgModal m) -> mdId m == "findable"
                && any ("address" `isInfixOf`) (mdBody m) && map fst (mdActions m) == ["Switch on"]
            _ -> False, early)
    case dlg of
        Just (DlgModal m) -> mapM_ snd (mdActions m)
        _ -> pure ()
    c <- assertEq "Switch on: set, not in effect without Internet discovery"
        (FindableNotInEffect "Internet discovery is off") =<< findableState cfg
    (`finally` stopDHT dm) $ do
        startDHTParticipation st >>= either (ioError . userError) pure
        allowed <- findableAllowed cfg
        panel <- unlines <$> privacyOverlayLines st
        d <- assertEq "in effect with discovery on, and the panel says it" (True, True)
            (allowed, "[a] Findable  ON" `isInfixOf` panel)
        writeIORef (cfgOffline cfg) True
        off <- findableAllowed cfg
        writeIORef (cfgOffline cfg) False
        writeIORef (cfgLocked cfg) True
        locked <- findableAllowed cfg
        writeIORef (cfgLocked cfg) False
        writeIORef (cfgRelayOnly cfg) True
        relay <- findableAllowed cfg
        writeIORef (cfgRelayOnly cfg) False
        e <- assertEq "never offline, locked or relay-only" (False, False, False) (off, locked, relay)
        before <- key
        setFindable st False
        after <- key
        f <- assertEq "off: the DHT node runs on with a new key" (True, True, False)
            (before /= after, after /= Nothing, allowed == False)
        g <- assertEq "and the setting is off" FindableSettingOff =<< findableState cfg
        setFindable st True
        _ <- setRequestPolicy st RequestsCard
        h <- assertEq "who may send requests leaves it on" True =<< readIORef (cfgFindable cfg)
        startDHTParticipation st >>= either (ioError . userError) pure
        runRuntimeCommand st CmdToggleDHT
        i <- assertEq "Internet discovery off switches it off" False =<< readIORef (cfgFindable cfg)
        setFindable st True
        relayEntry <- maybe (ioError (userError "relay entry")) pure
            (parseRelayEntry ("192.0.2.9:7853#" ++ replicate 64 'a'))
        writeIORef (cfgRelayEntries cfg) [relayEntry]
        _ <- setRelayOnly st True
        j <- assertEq "relay-only switches it off" False =<< readIORef (cfgFindable cfg)
        pure (a && b && c && d && e && f && g && h && i && j)

-- | Off works while offline; a locked app refuses it.
testOffWhileOffline :: IO Bool
testOffWhileOffline = do
    st <- mkTestState
    let cfg = asConfig st
        press = runRuntimeCommand st CmdToggleFindable >> readIORef (cfgFindable cfg)
    setFindable st True
    writeIORef (cfgLocked cfg) True
    locked <- press
    writeIORef (cfgLocked cfg) False
    writeIORef (cfgOffline cfg) True
    off <- press
    again <- press
    dlg <- readIORef (asDialogMode st)
    assertEq "locked keeps it; offline switches it off and never on" (True, False, False, True)
        (locked, off, again, case dlg of Just (DlgModal _) -> False; _ -> True)
