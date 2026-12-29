-- SPDX-License-Identifier: Apache-2.0
-- | Helping others: the rules, the network, what is stored, the question and
-- the runner with a false child, false time and a false relay.
module Test.App.Helping (runTests) where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))

import Test.Network.RelayParkUtil (waitFor)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.HelpRules
    ( Action(..), Facts(..), HelpAnswer(..), HelpNet(..), HelpState(..), NetKey(..), Progress(..), decide
    , emptyHelpState, netOf, noteAsked, noteTried, noteWorks )
import UmbraVox.App.HelperProcess (HelperEnv(..), HelperState(..), defaultHelperEnv)
import UmbraVox.App.Helping
    ( Helping, HelpingEnv(..), HelpingHooks(..), defaultHelpingEnv, helpingChildState, helpingControl
    , helpingIdle, helpingTick, newHelping )
import UmbraVox.App.NetworkId (networkFacts)
import UmbraVox.App.OwnRelay (ownRelayKeys)
import UmbraVox.App.RelayPick (Heard(..), RelaySource(..), emptyRelayState, hearRelay)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Identity.BootstrapStore (emptyBootstrap)
import UmbraVox.Identity.Store
    ( IdentityStore, createIdentityStore, decodeStorePayloadV13, encodeStorePayloadV12, identityStoreChangeHelp
    , identityStoreChangeRelays, identityStoreHelp, unlockIdentityStore )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.HelpScreen (showHelpQuestion)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[helping] when and whether this computer helps others"
    and <$> sequence
        [ testRules, testNetworks, testNetworkFacts, testStore, testQuestion
        , testAskOnce, testListing, testCodeOnly, testFailedCheck ]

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
    pure (and [a, b, c, d, e, g, h])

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
    assertEq "the gateway's hardware address, or nothing"
        (Just (C8.pack "gw:aa:bb:cc:dd:ee:ff"), Nothing, Just (C8.pack "link:tun0"), Nothing)
        ( networkFacts routes arp, networkFacts routes ""
        , networkFacts "tun0 00000000 00000000 0001 0 0 50 00000000" "", networkFacts "" arp )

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
    , enNetwork = pure (Just (C8.pack "gw:test"))
    , enRelays = \_ -> pure [current]
    , enReach = \entry (_, public) listMe _ -> do
        atomicModifyIORef' (wReached w) (\l -> (l ++ [(rePort entry, listMe, public)], ()))
        reached <- readIORef (wReaches w)
        pure (Right (if reached then Just (BS.pack [11, 1, 2, 3]) else Nothing))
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
    let hooks = HelpingHooks (pure 0) (\_ -> modifyIORef' (wAsked w) (+ 1) >> pure True)
    h <- newHelping (falseEnv w) hooks cfg
    act h w cfg store `finally` hcEnd (helpingControl h)

-- | Tick, then wait for the check or listing it started.
step :: Helping -> IO Bool
step h = helpingTick h >> waitFor (helpingIdle h)

running :: Helping -> IO Bool
running h = waitFor ((== HelperRunning 0) <$> helpingChildState h)

testAskOnce :: IO Bool
testAskOnce = withRunner "ask" Unanswered $ \h w _ store -> do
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
    own <- ownRelayKeys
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
