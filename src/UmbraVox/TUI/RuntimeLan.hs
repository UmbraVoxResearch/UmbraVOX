-- SPDX-License-Identifier: Apache-2.0
-- | Find Nearby while it runs (L22-17): one gate for every path that starts
-- it, and the periodic look at the network, which stops it at once when the
-- network changes and starts it again, with a new ID, on a network that has
-- consent.
module UmbraVox.TUI.RuntimeLan
    ( restartLan
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception
    (SomeAsyncException, SomeException, bracket, catch, fromException, mask_, throwIO)
import Control.Monad (void, when)
import Data.IORef (readIORef, writeIORef)
import Data.Maybe (isJust)

import UmbraVox.App.Defaults (mdnsPollIntervalUs)
import UmbraVox.App.LanConsent (adoptGateway, lanDecision)
import UmbraVox.App.Nearby (endNearbyRequests)
import UmbraVox.App.Shutdown (stopMDNSRuntime)
import UmbraVox.App.Switches (withSaveNote)
import UmbraVox.BuildProfile (BuildPluginId(..), pluginEnabled)
import UmbraVox.Network.LocalNet (LanState(..), NetInfo(..))
import UmbraVox.Network.MDNS (getDiscoveredPeers, newNearbyIdent, startMDNS, stopMDNS)
import UmbraVox.Protocol.Knock (KnockState(..))
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types

-- | How the listener is matched to the switches.
type Sync = AppState -> String -> IO Bool

-- | Start watching the network, and Find Nearby if it may run here.  Nothing
-- with relay-only on; offline and locked, the gate says no.
restartLan :: Sync -> AppState -> IO ()
restartLan sync st = do
    let cfg = asConfig st
    relayOnly <- readIORef (cfgRelayOnly cfg)
    hasIdentity <- maybe False (const True) <$> readIORef (cfgIdentity cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    wanted <- readIORef (cfgWantLAN cfg)
    when (pluginEnabled PluginDiscovery && wanted && not (relayOnly || offline || locked)) $ do
        stopMDNSRuntime cfg
        here <- decide st
        enter st here
        -- Without an identity there is nothing to announce yet.
        when hasIdentity (forkIO (watch sync st here) >>= writeIORef (cfgMDNSThread cfg) . Just)

decide :: AppState -> IO (Either String NetInfo)
decide = lanDecision . asConfig

-- | The flags for this decision, with a new ID on every network (D22-39).
enter :: AppState -> Either String NetInfo -> IO ()
enter st here = do
    let cfg = asConfig st
    ident <- either (const (pure Nothing)) (const (Just <$> newNearbyIdent)) here
    writeIORef (ksNearbyId (cfgKnock cfg)) ident
    writeIORef (lanView (cfgLan cfg)) (Just <$> here)
    writeIORef (cfgMDNSEnabled cfg) (either (const False) (const True) here)
    either (say st) (const (pure ())) here

say :: AppState -> String -> IO ()
say st msg = applyRuntimeEvents st [EventSetStatus msg]

watch :: Sync -> AppState -> Either String NetInfo -> IO ()
watch sync st here = do
    case here of
        Left _ -> pollUntilChange st here (pure ())
        Right net -> run st net `catch` failed st here
    next <- leave st here
    -- A listener that cannot open is said and never ends the watch.
    mask_ (void (sync st "nearby") `catch` \e -> do
        when (isJust (fromException e :: Maybe SomeAsyncException)) (throwIO e)
        say st ("Find Nearby: no listener: " ++ show e))
    watch sync st next

-- | Announce and listen until the decision changes.
run :: AppState -> NetInfo -> IO ()
run st net = do
    let cfg = asConfig st
    port <- readIORef (cfgListenPort cfg)
    ident <- readIORef (ksNearbyId (cfgKnock cfg))
    -- Security review 2026-12-17, L1: 'bracket' masks the start, so a kill
    -- that arrives while mDNS starts still stops the announcing thread.
    mapM_ (\i -> bracket (startMDNS net port i) (stopMDNS . snd) $ \(peersRef, _) ->
              pollUntilChange st (Right net)
                  (getDiscoveredPeers peersRef >>= writeIORef (cfgMDNSPeers cfg))) ident

-- | A socket that cannot be set up: said, off, and tried again when the
-- decision changes, on the same network at most once a minute.  Being
-- stopped still ends the worker.
failed :: AppState -> Either String NetInfo -> SomeException -> IO ()
failed st here e = do
    when (isJust (fromException e :: Maybe SomeAsyncException)) (throwIO e)
    let cfg = asConfig st
        why = "Find Nearby could not start on this network"
    writeIORef (cfgMDNSEnabled cfg) False
    writeIORef (lanView (cfgLan cfg)) (Left why)
    say st (why ++ ": " ++ show e)
    waitRetry st here (retryAfterUs `div` mdnsPollIntervalUs)

retryAfterUs :: Int
retryAfterUs = 60 * 1000000

waitRetry :: AppState -> Either String NetInfo -> Int -> IO ()
waitRetry st here polls = when (polls > 0) $ do
    threadDelay mdnsPollIntervalUs
    now <- decide st
    when (now == here) (waitRetry st here (polls - 1))

pollUntilChange :: AppState -> Either String NetInfo -> IO () -> IO ()
pollUntilChange st here each = do
    each
    threadDelay mdnsPollIntervalUs
    kept <- recognised st here
    now <- decide st
    when (now == kept) (pollUntilChange st kept each)

-- | The running network, with its gateway once it is recognised
-- ('adoptGateway').
recognised :: AppState -> Either String NetInfo -> IO (Either String NetInfo)
recognised _ here@(Left _) = pure here
recognised st here@(Right net) = adoptGateway (asConfig st) net >>= maybe (pure here) adopted
  where
    adopted (n, saved) = do
        writeIORef (lanView (cfgLan (asConfig st))) (Right (Just n))
        either (const (say st (withSaveNote saved "Find Nearby: this network is now known")))
            (const (pure ())) saved
        pure (Right n)

-- | Forget what the old network gave and take the new decision.
leave :: AppState -> Either String NetInfo -> IO (Either String NetInfo)
leave st old = do
    let cfg = asConfig st
    next <- decide st
    ended <- either (const (pure False)) (const (endNearbyRequests cfg)) old
    writeIORef (cfgMDNSPeers cfg) []
    enter st next
    when (next /= old && either (const False) (const True) next) $
        say st ("Network changed: Find Nearby is on again with a new ID"
            ++ if ended then "; nearby requests ended" else "")
    pure next
