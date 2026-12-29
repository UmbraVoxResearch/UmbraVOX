-- SPDX-License-Identifier: Apache-2.0
-- | Which helpers carry a join, what is said about it, and one join through
-- two real relays.  Part of suite @live-relay@.
module Test.Network.RelayRoute (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, finally)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Connection
import UmbraVox.App.RelayPick (Heard(..), RelaySource(..), hearRelay, relayReached)
import UmbraVox.App.RelayJoin (dialContact)
import UmbraVox.App.RelayRoute
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Identity.Store (createIdentityStore, identityStoreChangeRelays, identityStoreRelays)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.LiveRelay.TwoRelay (TwoRelayError(..))
import UmbraVox.Network.TransportClass
    (AnyTransport(..), HelperRoute(..), OneWhy(..), anyClose, anyHelperRoute)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Protocol.Handshake (genIdentity, handshakeResponderOpen)
import UmbraVox.TUI.Types (AppState, asConfig)

runTests :: IO Bool
runTests = and <$> sequence
    [ testTwoByDefault
    , testOneCases, testNames, testRetry, testSharedDown, testNeverFewer, testDrawn, testTexts, testRealJoin ]

relay :: String -> Int -> RelayEntry
relay host n = RelayEntry host 7855 (BS.replicate 32 (fromIntegral n))

mineA, mineB, theirs, named :: RelayEntry
mineA = relay "8.8.8.8" 1
mineB = relay "9.9.9.9" 2
theirs = relay "1.1.1.1" 3
named = relay "relay.example" 3

env :: [RelayEntry] -> RouteEnv
env mine = RouteEnv mine False (\_ -> pure (Just "1.0.0.1")) mine (\_ _ -> pure Nothing)

testTwoByDefault :: IO Bool
testTwoByDefault = do
    a <- planFor (env [mineA, mineB]) [theirs] theirs
    b <- planFor (env [theirs, mineB]) [theirs] theirs
    x <- assertEq "own first, the other as the spare" (Right (PlanTwo [mineA, mineB] theirs)) a
    y <- assertEq "own helper is the contact's: the standby" (Right (PlanTwo [mineB] theirs)) b
    pure (x && y)

testOneCases :: IO Bool
testOneCases = do
    a <- planFor (env []) [theirs] theirs
    b <- planFor (env [theirs]) [theirs] theirs
    c <- planFor (env []) [theirs, mineB] theirs
    x <- assertEq "only one known, and the contact's is all we have"
        (Right (PlanTwo [] theirs), Right (PlanTwo [] theirs)) (a, b)
    y <- assertEq "two known but none of ours: no join" True (either (const True) (const False) c)
    pure (x && y)

testNames :: IO Bool
testNames = do
    let behind known = (env [mineA]) { rvProxy = True, rvKnown = known
                                     , rvLookup = \_ -> ioError (userError "looked up behind a proxy") }
    a <- planFor (env [mineA]) [named] named
    b <- planFor (env [mineA]) { rvLookup = \_ -> pure Nothing } [named] named
    c <- planFor (behind [theirs]) [named] named
    d <- planFor (behind []) [named] named
    w <- assertEq "a name is looked up here" (Right (PlanTwo [mineA] named { reHost = "1.0.0.1" })) a
    x <- assertEq "no public address: no join" True (either (const True) (const False) b)
    y <- assertEq "behind a proxy the number known for the key" (Right (PlanTwo [mineA] theirs)) c
    z <- assertEq "behind a proxy without one: one helper, said so"
        (Right (PlanOne NameBehindProxy named)) d
    pure (and [w, x, y, z])

-- | A plan and then 'lastResort' against made-up outcomes; (result, first
-- relays dialled, one-helper dials).
dry :: RouteEnv -> Plan -> [Either TwoRelayError ()]
    -> IO (Either String (Maybe HelperRoute), [RelayEntry], Int)
dry at plan outcomes = do
    left <- newIORef outcomes
    dialled <- newIORef []
    ones <- newIORef (0 :: Int)
    (t, _) <- newLoopbackPair "dry"
    let next = readIORef left >>= \case
            o : rest -> writeIORef left rest >> pure o
            [] -> pure (Left TwoTimedOut)
        ops = JoinOps
            (\_ -> modifyIORef' ones (+ 1) >> pure (Right (AnyTransport t)))
            (\first _ -> modifyIORef' dialled (++ [first]) >> fmap (const (AnyTransport t)) <$> next)
    r <- runPlan (rvMine at) ops plan >>= \case
        Right c -> pure (Right c)
        Left (Miss why Nothing) -> pure (Left why)
        Left (Miss _ (Just retry)) -> lastResort at ops [theirs] retry
    (,,) (fmap anyHelperRoute r) <$> readIORef dialled <*> readIORef ones

down, full, refusing :: Either TwoRelayError ()
down = Left (TwoFirst (RelayUnreachable "down"))
full = Left (TwoFirst (RelayRefusedWith RefuseQuota))
refusing = Left (TwoFirst (RelayRefusedWith RefuseProtocol))

testRetry :: IO Bool
testRetry = do
    let at = env [mineA, mineB]
        plan = PlanTwo [mineA, mineB] theirs
    (r1, d1, _) <- dry at plan [Left TwoNoCircuit, Right ()]
    (r2, d2, _) <- dry at plan [down, Right ()]
    (_, d3, _) <- dry at plan [Left (TwoSecond (RelayRefusedWith RefuseUnavailable)), Right ()]
    a <- assertEq "no circuit, or our helper: the other once"
        ((Right (Just ViaTwoHelpers), [mineA, mineB]), (Right (Just ViaTwoHelpers), [mineA, mineB]))
        ((r1, d1), (r2, d2))
    b <- assertEq "the contact's side failed: no second try" [mineA] d3
    pure (a && b)

-- | Both sides share two relays and one is down: drawn first, else alone.
testSharedDown :: IO Bool
testSharedDown = do
    let at = env [mineA, theirs]
        drawing = at { rvOther = \_ _ -> pure (Just mineB) }
        plan = PlanTwo [mineA] theirs
    (r1, d1, o1) <- dry drawing plan [down, Right ()]
    (r2, _, o2) <- dry at plan [down]
    (r3, _, o3) <- dry drawing plan [full, down]
    a <- assertEq "another known relay stands first" (Right (Just ViaTwoHelpers), [mineA, mineB], 0) (r1, d1, o1)
    b <- assertEq "none known: the shared one alone, and said why"
        (Right (Just (ViaOneHelper OtherDown)), 1) (r2, o2)
    c <- assertEq "the drawn one fails too: alone" (Right (Just (ViaOneHelper OtherDown)), 1) (r3, o3)
    pure (and [a, b, c])

-- | Refusals, and a second relay that is not ours, never cost a helper.
testNeverFewer :: IO Bool
testNeverFewer = do
    let shared = env [mineA, theirs]
        plan = PlanTwo [mineA] theirs
    refused <- mapM (dry shared plan . pure) [refusing, Left TwoNoCircuit, Left TwoTimedOut]
    (r, _, o) <- dry (env [mineA, mineB]) (PlanTwo [mineA, mineB] theirs) [down, down]
    a <- assertEq "a hostile first relay that refuses: no one-helper dial" [(True, 0), (True, 0), (True, 0)]
        [ (failed x, n) | (x, _, n) <- refused ]
    b <- assertEq "not a relay of ours: an error, never one helper" (True, 0) (failed r, o)
    pure (a && b)
  where
    failed = either (const True) (const False)

testTexts :: IO Bool
testTexts = do
    let lines_ = connectionLines False Nothing
        says now = filter ("helper can see" `isInfixOf`) (lines_ now)
    a <- assertEq "the one-helper line exactly with one helper" [0, 1, 1, 0, 0]
        (map (length . says) [ChatTwo, ChatOne OnlyHelper, ChatOne NameBehindProxy, ChatAnswered, ChatDirect])
    b <- assertEq "two, one, unknown" ["[2 helpers]", "[1 helper]", "[helper]"]
        (map routeMark [Just ViaTwoHelpers, Just (ViaOneHelper OnlyHelper), Nothing])
    c <- assertEq "the proxy case says it" True
        (any ("proxy hides" `isInfixOf`) (lines_ (relayedChat (Just (ViaOneHelper NameBehindProxy)))))
    d <- assertEq "the reason leads the status line" True
        ("Update needed: your helper. Helpers" `isPrefixOf`
            withReason (failureText (TwoFirst (RelayRefusedWith RefuseVersion))) "Helpers")
    e <- assertEq "every reason fits beside the settings at 80 columns" []
        [ t | t <- map failureText every ++ map oneFailureText refusals ++ [tooLong, noAnswer], length t > 34 ]
    pure (and [a, b, c, d, e])
  where
    refusals = map RelayRefusedWith [RefuseVersion, RefuseQuota, RefuseUnavailable] ++ [RelayProtocolError]
    every = [TwoSameRelay, TwoBadRequest, TwoNoCircuit, TwoTimedOut] ++ map TwoFirst refusals

-- | The relay drawn for one dial: proved, unnamed by contacts, another
-- network, and nothing stored for it.
testDrawn :: IO Bool
testDrawn = do
    st <- mkTestState
    ik <- genIdentity
    tmp <- getProjectTmpDir
    let path = tmp </> "relay-route-drawn.store"
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS "relay route test passphrase")
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    now <- floor <$> getPOSIXTime
    let key n = BS.replicate 32 n
        hear source n host = hearRelay now source (Heard host 7855 (key n) (key 0))
        fill = relayReached now (key 5) . relayReached now (key 6) . relayReached now (key 7)
            . hear FromDHT 8 "14.0.0.1" . hear FromDHT 7 "1.1.9.9" . hear FromContact 6 "13.0.0.1"
            . hear FromDHT 5 "12.0.0.1"
    _ <- identityStoreChangeRelays store fill
    before <- identityStoreRelays store
    at <- routeEnv (asConfig st)
    drawn <- rvOther at [theirs] theirs
    after <- identityStoreRelays store
    entries <- readIORef (cfgRelayEntries (asConfig st))
    assertEq "only the proved, unnamed one in another network; nothing stored"
        (Just "12.0.0.1", True, []) (reHost <$> drawn, before == after, entries)

-- | 'dialContact' with a helper of our own reaches the contact's through it.
testRealJoin :: IO Bool
testRealJoin = do
    identOne <- genNodeIdentity
    identTwo <- genNodeIdentity
    one <- newRelayServer identOne defaultRelayLimits (pure [])
    two <- newRelayServer identTwo defaultRelayLimits (pure [])
    setExtendRule one (\_ _ -> True)
    startRelayService one 18746 >>= \case
        Left e -> assertEq "first relay" "" e
        Right svcOne -> startRelayService two 18747 >>= \case
            Left e -> assertEq "second relay" "" e
            Right svcTwo -> do
                st <- mkTestState
                let own = RelayEntry "127.0.0.1" 18746 (niPublic identOne)
                    contact = RelayEntry "127.0.0.1" 18747 (niPublic identTwo)
                writeIORef (cfgRelayEntries (asConfig st)) [own]
                realJoin st contact `finally` (stopRelayService svcOne >> stopRelayService svcTwo)

realJoin :: AppState -> RelayEntry -> IO Bool
realJoin st contact = do
    alice <- genIdentity
    bob <- genIdentity
    let cap = BS.replicate 32 0x5A
    mFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    now <- floor <$> getPOSIXTime
    rid <- deriveRid cap (reKey contact) (relayEpoch now)
    case (mFp, rid) of
        (Just fp, Just r) -> parkAt contact [r] >>= \case
            Left e -> assertEq "park" "" (show e)
            Right p -> do
                answered <- newEmptyMVar
                _ <- forkIO $ acceptNext contact p >>= \case
                    Left _ -> putMVar answered False
                    Right q -> do
                        _ <- handshakeResponderOpen q bob (const (pure True))
                        putMVar answered True
                got <- dialContact (\_ -> pure ()) (asConfig st) alice fp cap [contact]
                ok <- timeout stepUs (takeMVar answered)
                r2 <- case got of
                    Left why -> assertEq "join" "" why
                    Right (t, _, _) -> do
                        a <- assertEq "joined through two helpers" (Just ViaTwoHelpers, Just True)
                            (anyHelperRoute t, ok)
                        anyClose t
                        pure a
                unparkAt p
                pure r2
        _ -> assertEq "fingerprint and id" True False
