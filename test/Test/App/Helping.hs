-- SPDX-License-Identifier: Apache-2.0
-- | Helping others: the rules, the network, what is stored, the question and
-- the runner with a false child, false time and a false relay.
module Test.App.Helping (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally, uninterruptibleMask_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.Map.Strict as Map
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, removeFile, removePathForcibly)
import System.FilePath ((</>))

import Test.Network.RelayParkUtil (waitFor)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.HelpRules
    ( Action(..), Facts(..), HelpAnswer(..), HelpNet(..), HelpState(..), NetKey(..), Progress(..), decide
    , chooseAddress, dayOf, emptyHelpState, netOf, notAhead, noteAsked, noteTried, noteWorks )
import UmbraVox.App.HelperProcess (HelperEnv(..), HelperState(..), defaultHelperEnv)
import UmbraVox.App.Helping
    ( Helping, HelpingEnv(..), HelpingHooks(..), defaultHelpingEnv, helpingChildState, helpingControl
    , helpingIdle, helpingTick, newHelping )
import UmbraVox.App.NetworkId (networkFacts)
import UmbraVox.App.OwnRelay (ownRelayKeys)
import UmbraVox.App.RelayPick (DrawnRelay(..), Heard(..), RelaySource(..), RelayState(..), emptyRelayState, hearRelay)
import UmbraVox.App.Switches (relayOnlyKey, settingBytes)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Identity.BootstrapStore (emptyBootstrap)
import UmbraVox.Identity.Store
    ( IdentityStore, createIdentityStore, decodeStorePayloadV13, encodeStorePayloadV12, identityStoreChangeHelp
    , identityStoreChangeRelays, identityStoreHelp, identityStoreSetSettings, unlockIdentityStore )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Client (RelayError(..))
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.HelpScreen (showHelpQuestion)
import UmbraVox.TUI.RuntimeReach (goOffline)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[helping] when and whether this computer helps others"
    and <$> sequence
        [ testRules, testNetworks, testNetworkFacts, testStore, testQuestion
        , testAskOnce, testListing, testCodeOnly, testFailedCheck
        , testUnsavedOff, testUnsavedSwitchOff, testUnsavedCheck, testRunOnly, testAddressTaken
        , testSilentFallsBack, testNetworkMissed, testEndNotHeld, testOfflineOrder ]

t0 :: Num a => a
t0 = 1800000000

b32 :: Int -> ByteString
b32 = BS.replicate 32 . fromIntegral

netKey :: NetKey
netKey = NetKey (b32 1) 30000 (BS.pack [11, 1, 2, 3])

ready :: HelpState
ready = emptyHelpState { hpDays = 3, hpChatted = True }

goodFacts :: Facts
goodFacts = Facts t0 4000 400 1200 False False False False False (Just (b32 7))

testRules :: IO Bool
testRules = do
    let f = goodFacts
        known = noteWorks (b32 7) t0 netKey ready
        on = known { hpAnswer = HelpEveryone }
    a <- assertEq "check, then ask" (Check, Ask) (decide ready f, decide known f)
    z <- assertEq "a day ahead of the clock counts as today" (dayOf t0, dayOf t0)
        ( hpAsked (notAhead t0 ready { hpAsked = dayOf t0 + 9 })
        , hpDay (notAhead t0 ready { hpDay = dayOf t0 + 9 }) )
    b <- assertEq "not before all is met" (replicate 5 Stop)
        [ decide ready { hpDays = 2 } f, decide ready { hpChatted = False } f
        , decide ready f { faUptime = 3000 }, decide ready f { faIdle = 100 }
        , decide ready f { faLocked = True } ]
    c <- assertEq "closing is no answer: again on a later day only" (Stop, Ask)
        (decide (noteAsked t0 known) f, decide (noteAsked t0 known) f { faNow = t0 + 86400 })
    d <- assertEq "offline, proxy, off; More privacy switches it off" [Stop, Stop, Stop, SwitchOff]
        [ decide on f { faOffline = True }, decide on f { faProxy = True }
        , decide on { hpAnswer = HelpOff } f, decide on f { faRelayOnly = True } ]
    e <- assertEq "the child waits, unless turned on by hand" (Stop, Start netKey)
        (decide on f { faUptime = 100 }, decide on f { faUptime = 100, faByHand = True })
    g <- assertEq "a locked app keeps it running" (Start netKey) (decide on f { faLocked = True })
    h <- assertEq "another network: a new check, no new question" Check
        (decide on f { faNet = Just (b32 8) })
    pure (and [a, b, c, d, e, g, h, z])

testNetworks :: IO Bool
testNetworks = do
    let day n = t0 + n * 86400
        full = foldl (\s n -> noteTried (b32 n) (day (fromIntegral n)) s) ready [1 .. 9]
    assertEq "eight are remembered, the least recently used goes" (8, Nothing)
        (length (hpNets full), netOf (b32 1) full)

testNetworkFacts :: IO Bool
testNetworkFacts = do
    let routes = "Iface Destination Gateway Flags RefCnt Use Metric Mask\n\
                 \wlan0 00000000 0102A8C0 0003 0 0 600 00000000\n"
        arp = "IP HW Flags HWaddress Mask Device\n192.168.2.1 0x1 0x2 aa:bb:cc:dd:ee:ff * wlan0\n"
    let shared mac = "192.168.2.1 0x1 0x2 " ++ mac ++ " * wlan0\n"
    a <- assertEq "redundant routers' fixed addresses do not tell a network" (replicate 4 Nothing)
        (map (networkFacts routes . shared)
            ["00:00:5e:00:01:0a", "00:00:5E:00:02:0a", "00:00:0c:07:ac:01", "00:00:0c:9f:f0:01"])
    b <- assertEq "the gateway's hardware address, or nothing"
        (Just (C8.pack "gw:aa:bb:cc:dd:ee:ff"), Nothing, Nothing, Nothing)
        ( networkFacts routes arp, networkFacts routes ""
        , networkFacts "tun0 00000000 00000000 0001 0 0 50 00000000" "", networkFacts "" arp )
    pure (a && b)

storeAt :: String -> IO (FilePath, IdentityStore)
storeAt name = do
    dir <- (</> ("helping-" ++ name)) <$> getProjectTmpDir
    removePathForcibly dir
    createDirectoryIfMissing True dir
    let path = dir </> "identity.store"
    pw <- fromByteString (strToBS "pw")
    ik <- genIdentity
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    pure (path, store)

testStore :: IO Bool
testStore = do
    (path, store) <- storeAt "store"
    let want = (noteWorks (b32 7) t0 netKey ready) { hpAnswer = HelpCode, hpSalt = b32 9, hpAsked = 5 }
    saved <- identityStoreChangeHelp store (const want)
    pw <- fromByteString (strToBS "pw")
    again <- unlockIdentityStore path pw >>= either (ioError . userError . show) pure
    kept <- identityStoreHelp again
    a <- assertEq "kept across an unlock" (True, True) (either (const False) (const True) saved, kept == want)
    ik <- genIdentity
    old <- encodeStorePayloadV12 ik [] Nothing Map.empty [] BS.empty [] emptyRelayState emptyBootstrap
        >>= maybe (ioError (userError "v12")) pure
    new <- decodeStorePayloadV13 old
    b <- assertEq "version 12 opens with no helping state" (Just True)
        (fmap (\(_, _, (_, help)) -> help == emptyHelpState) new)
    pure (a && b)

testQuestion :: IO Bool
testQuestion = do
    st <- mkTestState
    answers <- newIORef ([] :: [HelpAnswer])
    showHelpQuestion st (\a -> modifyIORef' answers (a :))
    readIORef (asDialogMode st) >>= \case
        Just (DlgModal m) -> do
            a <- assertEq "the words of the question" (words expected) (words (unwords (mdBody m)))
            b <- assertEq "the choices, Help everyone selected"
                (["Help everyone", "Off"], Just 1) (map fst (mdActions m), mdSelected m)
            mdClose m
            c <- assertEq "closing answers nothing" [] =<< readIORef answers
            pure (a && b && c)
        _ -> assertEq "a dialog opens" True False
  where
    expected = "This computer can help others connect. Its internet address will then be public, \
        \and others can see when UmbraVOX runs here. A contact might work out that it is yours. It \
        \does not show your name or your messages. You can change this in Settings. If you switch \
        \it off later, others may still remember the address."

-- | What the false world saw.
data World = World
    { wClock   :: IORef Double
    , wAsked   :: IORef Int
    , wReached :: IORef [(Int, Bool, ByteString)]  -- ^ relay port, list me, asker's key
    , wReaches :: IORef Bool                       -- ^ whether the check succeeds
    , wNet     :: IORef (Maybe ByteString)
    , wReply   :: IORef (Int -> Maybe (Either RelayError (Maybe ByteString)))  -- ^ by relay port
    , wHang    :: IORef (IO ())                    -- ^ run while the relays in use are asked for
    }

-- | A child that says it listens and waits for the end of its input.
falseChild :: HelperEnv
falseChild = defaultHelperEnv
    { heCommand = pure ("/bin/sh", ["-c", "printf '\\000\\002\\001\\201'; while read -r x; do :; done"]) }

current :: RelayEntry
current = RelayEntry "11.5.0.1" 7001 (b32 50)

falseEnv :: World -> HelpingEnv
falseEnv w = defaultHelpingEnv
    { enHelper = falseChild
    , enNow = (+ t0) . floor <$> readIORef (wClock w)
    , enClock = readIORef (wClock w)
    , enRandom = pure 0
    , enNetwork = readIORef (wNet w)
    , enRelays = \_ -> readIORef (wHang w) >>= \hang -> hang >> pure [current]
    , enReach = \entry (_, public) listMe _ -> do
        atomicModifyIORef' (wReached w) (\l -> (l ++ [(rePort entry, listMe, public)], ()))
        reached <- readIORef (wReaches w)
        other <- readIORef (wReply w)
        let usual = Right (if reached then Just (BS.pack [11, 1, 2, 3]) else Nothing)
        pure (maybe usual id (other (rePort entry)))
    }

later :: World -> Double -> IO ()
later w s = modifyIORef' (wClock w) (+ s)

-- | A runner over a fresh store in which all conditions but time are met,
-- with one relay to be listed at.
withRunner :: String -> HelpAnswer -> (Helping -> World -> AppConfig -> IdentityStore -> IO Bool) -> IO Bool
withRunner name given act = do
    st <- mkTestState
    let cfg = asConfig st
    (_, store) <- storeAt name
    writeIORef (cfgIdentityStore cfg) (Just store)
    _ <- identityStoreChangeHelp store (const ready { hpAnswer = given })
    _ <- identityStoreChangeRelays store
        (hearRelay t0 FromRelay (Heard "11.6.0.1" 7002 (b32 60) (b32 0)))
    w <- World <$> newIORef 0 <*> newIORef 0 <*> newIORef [] <*> newIORef True
        <*> newIORef (Just (C8.pack "gw:test")) <*> newIORef (const Nothing) <*> newIORef (pure ())
    let hooks = HelpingHooks (pure 0) (\_ -> modifyIORef' (wAsked w) (+ 1) >> pure True)
    h <- newHelping (falseEnv w) hooks cfg
    act h w cfg store `finally` hcEnd (helpingControl h)

-- | Tick, then wait for the check or listing it started.
step :: Helping -> IO Bool
step h = helpingTick h >> waitFor (helpingIdle h)

running :: Helping -> IO Bool
running h = waitFor ((== HelperRunning 0) <$> helpingChildState h)

testAskOnce :: IO Bool
testAskOnce = withRunner "ask" Unanswered $ \h w cfg store -> do
    _ <- step h
    later w 4000
    _ <- step h
    later w 400
    _ <- step h
    checked <- readIORef (wReached w)
    a <- assertEq "one unlisted check through the current relay" [(7001, False)]
        [ (p, l) | (p, l, _) <- checked ]
    _ <- step h
    _ <- step h
    asked <- readIORef (wAsked w)
    child <- helpingChildState h
    b <- assertEq "asked once today, and nothing runs before the answer" (1, HelperStopped) (asked, child)
    later w 86400
    _ <- step h
    c <- assertEq "no answer: asked again on a later day" 2 =<< readIORef (wAsked w)
    keys <- map hnWorks . hpNets <$> identityStoreHelp store
    own <- ownRelayKeys cfg
    publics <- mapM (maybe (pure Nothing) (fmap (fmap niPublic) . mkNodeIdentity . nkSecret)) keys
    d <- assertEq "the stored key is one of the app's own" [True]
        [ p `elem` own | Just p <- publics ]
    e <- assertEq "the check used another key" True
        (and [ Just k `notElem` publics | (_, _, k) <- checked ])
    pure (and [a, b, c, d, e])

-- | Turn on by hand, check, start, list.
turnOn :: Helping -> HelpAnswer -> IO Bool
turnOn h given = do
    _ <- hcAnswer (helpingControl h) given
    _ <- step h
    _ <- step h
    up <- running h
    _ <- step h
    pure up

testListing :: IO Bool
testListing = withRunner "listing" Unanswered $ \h w cfg _ -> do
    up <- turnOn h HelpEveryone
    a <- assertEq "turned on by hand it starts at once" True up
    seen <- readIORef (wReached w)
    b <- assertEq "listed only at the relay that is not in use" [(7001, False), (7002, True)]
        [ (p, l) | (p, l, _) <- seen ]
    later w 1800
    _ <- step h
    again <- length <$> readIORef (wReached w)
    c <- assertEq "listed again after 30 minutes" 3 again
    writeIORef (cfgLocked cfg) True
    _ <- step h
    d <- assertEq "it goes on while locked" (HelperRunning 0) =<< helpingChildState h
    hcEnd (helpingControl h)
    e <- assertEq "an end stops it (Quit, Offline, Delete)" HelperStopped =<< helpingChildState h
    _ <- step h
    g <- assertEq "and nothing starts it while locked" HelperStopped =<< helpingChildState h
    writeIORef (cfgLocked cfg) False
    writeIORef (cfgOffline cfg) True
    _ <- step h
    i <- assertEq "nor while offline" HelperStopped =<< helpingChildState h
    pure (and [a, b, c, d, e, g, i])

testCodeOnly :: IO Bool
testCodeOnly = withRunner "code" Unanswered $ \h w _ _ -> do
    up <- turnOn h HelpCode
    seen <- readIORef (wReached w)
    code <- hcCode (helpingControl h)
    assertEq "code mode runs, is never listed and has a code" (True, False, True)
        (up, or [ l | (_, l, _) <- seen ], maybe False (not . null) code)

testFailedCheck :: IO Bool
testFailedCheck = withRunner "failed" HelpEveryone $ \h w _ _ -> do
    writeIORef (wReaches w) False
    _ <- step h
    later w 1300
    _ <- step h
    _ <- step h
    once <- length <$> readIORef (wReached w)
    a <- assertEq "once a day on a network" 1 once
    shown <- snd <$> hcView (helpingControl h)
    b <- assertEq "it says the computer cannot be reached" Unreachable shown
    later w 86400
    _ <- step h
    c <- assertEq "tried again the next day" 2 . length =<< readIORef (wReached w)
    pure (a && b && c)

-- | Every later write of the store of 'withRunner' @name@ fails: a folder
-- stands where the file was.
breakStore :: String -> IO ()
breakStore name = do
    path <- (\tmp -> tmp </> ("helping-" ++ name) </> "identity.store") <$> getProjectTmpDir
    removeFile path
    createDirectoryIfMissing True (path </> "in-the-way")

testUnsavedOff :: IO Bool
testUnsavedOff = withRunner "unsaved-off" Unanswered $ \h _ _ _ -> do
    up <- turnOn h HelpEveryone
    breakStore "unsaved-off"
    saved <- hcAnswer (helpingControl h) HelpOff
    child <- helpingChildState h
    shown <- hcView (helpingControl h)
    a <- assertEq "off stops though it cannot be saved" (True, False, HelperStopped, (HelpOff, ProgressOff))
        (up, saved, child, shown)
    _ <- step h
    b <- assertEq "and stays off for this run" HelperStopped =<< helpingChildState h
    pure (a && b)

storeRelayOnly :: IdentityStore -> IO ()
storeRelayOnly store = do
    _ <- identityStoreSetSettings store [(relayOnlyKey, Just (settingBytes relayOnlyKey "on"))]
    pure ()

testUnsavedSwitchOff :: IO Bool
testUnsavedSwitchOff = withRunner "unsaved-private" Unanswered $ \h _ cfg store -> do
    up <- turnOn h HelpEveryone
    storeRelayOnly store
    breakStore "unsaved-private"
    writeIORef (cfgRelayOnly cfg) True
    _ <- step h
    child <- helpingChildState h
    assertEq "More privacy stops it though the answer cannot be saved" (True, HelperStopped) (up, child)

testUnsavedCheck :: IO Bool
testUnsavedCheck = withRunner "unsaved-check" HelpEveryone $ \h w _ _ -> do
    writeIORef (wReaches w) False
    _ <- step h
    breakStore "unsaved-check"
    later w 1300
    _ <- step h
    _ <- step h
    n <- length <$> readIORef (wReached w)
    assertEq "a check that cannot be saved is not repeated at once" 1 n

testRunOnly :: IO Bool
testRunOnly = withRunner "run-only" Unanswered $ \h _ cfg store -> do
    up <- turnOn h HelpEveryone
    writeIORef (cfgRelayOnly cfg) True
    _ <- step h
    child <- helpingChildState h
    kept <- hpAnswer <$> identityStoreHelp store
    a <- assertEq "relay-only for one run stops it and writes nothing" (True, HelperStopped, HelpEveryone)
        (up, child, kept)
    storeRelayOnly store
    _ <- step h
    b <- assertEq "the stored setting turns it off" HelpOff . hpAnswer =<< identityStoreHelp store
    pure (a && b)

testAddressTaken :: IO Bool
testAddressTaken = withRunner "address" Unanswered $ \h w _ store -> do
    let four a b c d = BS.pack [a, b, c, d]
        here = four 11 1 2 3
        there = four 12 1 1 1
    a <- assertEq "only public; of differing ones that two gave, else none"
        [Just there, Just there, Nothing, Nothing]
        (map chooseAddress
            [ [there], [here, there, there], [here, there], [four 192 168 1 1] ])
    writeIORef (wReply w) (\port ->
        if port == 7002 then Just (Right (Just (four 192 168 1 1))) else Nothing)
    _ <- turnOn h HelpEveryone
    kept <- map (fmap nkAddress . hnWorks) . hpNets <$> identityStoreHelp store
    b <- assertEq "a private address is not stored" [Just here] kept
    pure (a && b)

testSilentFallsBack :: IO Bool
testSilentFallsBack = withRunner "silent" Unanswered $ \h w _ store -> do
    _ <- identityStoreChangeRelays store (\s ->
        (hearRelay t0 FromRelay (Heard "11.5.0.1" 7001 (b32 50) (b32 0)) s)
            { rsDrawn = Just (DrawnRelay (b32 50) t0 (t0 + 8640000) Nothing) })
    writeIORef (wReply w) (\port ->
        if port == 7002 then Just (Left (RelayUnreachable "x")) else Nothing)
    _ <- turnOn h HelpEveryone
    later w 1800
    _ <- step h
    ports <- map (\(p, l, _) -> (p, l)) <$> readIORef (wReached w)
    assertEq "no other relay answered: the next round asks the own one too"
        [(7001, False), (7002, True), (7002, True), (7001, True)] ports

testNetworkMissed :: IO Bool
testNetworkMissed = withRunner "missed" Unanswered $ \h w _ _ -> do
    up <- turnOn h HelpEveryone
    writeIORef (wNet w) Nothing
    _ <- step h
    _ <- step h
    twice <- helpingChildState h
    _ <- step h
    thrice <- helpingChildState h
    assertEq "gone after 3 ticks without it" (True, HelperRunning 0, HelperStopped) (up, twice, thrice)

-- | The wait stands for a name lookup, which nothing interrupts.
testEndNotHeld :: IO Bool
testEndNotHeld = withRunner "held" Unanswered $ \h w _ _ -> do
    entered <- newEmptyMVar
    writeIORef (wHang w) (putMVar entered () >> uninterruptibleMask_ (threadDelay (60 * 1000000)))
    _ <- hcAnswer (helpingControl h) HelpEveryone
    helpingTick h
    takeMVar entered
    before <- getMonotonicTime
    hcEnd (helpingControl h)
    after <- getMonotonicTime
    writeIORef (wHang w) (pure ())
    assertEq "an end does not wait for the lookup" True (after - before < 30)

testOfflineOrder :: IO Bool
testOfflineOrder = do
    st <- mkTestState
    let cfg = asConfig st
    seen <- newIORef Nothing
    nudge <- newEmptyMVar
    relay <- forkIO (threadDelay (60 * 1000000))
    writeIORef (cfgRelayThread cfg) (Just (relay, nudge))
    let end = readIORef (cfgRelayThread cfg) >>= writeIORef seen . Just . null
    writeIORef (cfgHelp cfg) (Just (HelpControl end (pure (HelpOff, ProgressOff))
        (\_ -> pure True) (pure Nothing)))
    goOffline st `finally` killThread relay
    assertEq "the helper is ended after the network is stopped" (Just True) =<< readIORef seen
