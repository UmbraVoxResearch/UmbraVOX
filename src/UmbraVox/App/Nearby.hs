-- SPDX-License-Identifier: Apache-2.0
-- | Requests from nearby users (A8, decisions D22-23/39/40, L22-05): the
-- switch that takes them for ten minutes, from which sources, how often,
-- and what ends it.  It is never stored and leaves the request setting
-- (none or card) as it is.
--
-- A nearby request knocks with a key made from the random ID we announce
-- while Find Nearby runs ('UmbraVox.Protocol.Knock.nearbyKnock').  Whoever
-- saw the ID can send one, and our reply carries our identity keys: that is
-- what the user switches on.  Everyone else stays refused before a byte.
module UmbraVox.App.Nearby
    ( localNetworkSource
    , startNearbyRequests
    , stopNearbyRequests
    , endNearbyRequests
    , nearbyRemaining
    , timeLeft
    , nearbyOpen
    , nearbyAllowed
    , nearbyGate
    , releaseNearby
    , gaveLine
    , nearbyPeers
      -- * Bounds
    , nearbyWindowSeconds
    , nearbyPerSource
    , nearbyPerWindow
    , nearbyMaxPending
    , nearbyRateMinutes
    ) where

import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import Data.List (isPrefixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.Config (AppConfig(..), PendingRequest(..))
import UmbraVox.App.LanConsent (lanSource)
import UmbraVox.App.Defaults (maxPendingRequests, mdnsPeerEvictionSeconds)
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.App.RequestClose (closeRequestsWhere)
import UmbraVox.Network.LiveRelay.Places (SourceAddress(..), addressKey, parseSource)
import UmbraVox.Network.MDNS (MDNSPeer(..))
import UmbraVox.Protocol.Handshake (NearbyGate(..))
import UmbraVox.Protocol.Knock (KnockState(..), currentMinute)

-- | How long the switch lasts.
nearbyWindowSeconds :: Int
nearbyWindowSeconds = 600

-- | Nearby requests answered per source address, and in all, in any
-- 'nearbyRateMinutes'; and how many may wait at once, so that card holders
-- keep room among 'maxPendingRequests'.
nearbyPerSource, nearbyPerWindow, nearbyMaxPending :: Int
nearbyPerSource = 3
nearbyPerWindow = 16
nearbyMaxPending = 8

nearbyRateMinutes :: Num a => a
nearbyRateMinutes = 10

-- | Whether a transport's source (@[tcp:]host:port@, 'parseSource') is on a
-- local network: private (RFC 1918, IPv6 unique local) or link-local.
-- Only a literal address counts, never a name.  Loopback counts only with
-- the allow_loopback option (tests).
localNetworkSource :: Bool -> String -> Bool
localNetworkSource allowLoopback info = case parseSource info of
    SourceV4 v4 -> case map (read :: String -> Int) (dots v4) of
        [a, b, _, _] -> a == 10 || (a == 172 && b >= 16 && b <= 31) || (a == 192 && b == 168)
            || (a == 169 && b == 254) || (allowLoopback && a == 127)
        _ -> False
    SourceV6 groups@(first : _) ->
        any (`isPrefixOf` first) ["fe8", "fe9", "fea", "feb", "fc", "fd"]
        || (allowLoopback && groups == replicate 7 "0000" ++ ["0001"])
    _ -> False
  where
    dots s = case break (== '.') s of
        (x, _ : rest) -> x : dots rest
        (x, []) -> [x]

loopbackToo :: IO Bool
loopbackToo = (== Just True) . optAllowLoopback <$> currentOptions

nowSeconds :: IO Int
nowSeconds = floor <$> getPOSIXTime

-- | Find Nearby running, and neither relay-only, offline nor locked.
nearbyAllowed :: AppConfig -> IO Bool
nearbyAllowed cfg = do
    lan <- readIORef (cfgMDNSEnabled cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    pure (lan && not relayOnly && not offline && not locked)

-- | Take nearby requests for 'nearbyWindowSeconds' from now; 'Left' with
-- the reason when that is not possible.
startNearbyRequests :: AppConfig -> IO (Either String ())
startNearbyRequests cfg = do
    allowed <- nearbyAllowed cfg
    if not allowed
        then pure (Left "Nearby requests need Find Nearby on (F4), online and not relay-only")
        else do
            now <- nowSeconds
            writeIORef (ksNearbyUntil (cfgKnock cfg)) (now + nearbyWindowSeconds)
            writeIORef (ksNearbyGiven (cfgKnock cfg)) 0
            pure (Right ())

-- | No new nearby requests; the waiting ones keep their own lifetime.
stopNearbyRequests :: AppConfig -> IO ()
stopNearbyRequests cfg = writeIORef (ksNearbyUntil (cfgKnock cfg)) 0

-- | Find Nearby was turned off: the switch ends and the waiting nearby
-- requests close.  'True' when either was the case.
endNearbyRequests :: AppConfig -> IO Bool
endNearbyRequests cfg = do
    left <- nearbyRemaining cfg
    stopNearbyRequests cfg
    closed <- closeRequestsWhere cfg prByNearby
    pure (left > 0 || closed > 0)

-- | Seconds the switch still lasts; 0 when it is off.
nearbyRemaining :: AppConfig -> IO Int
nearbyRemaining cfg = do
    end <- readIORef (ksNearbyUntil (cfgKnock cfg))
    max 0 . (end -) <$> nowSeconds

-- | Seconds as minutes and seconds, for the screens.
timeLeft :: Int -> String
timeLeft n = show (n `div` 60) ++ ":" ++ (if n `mod` 60 < 10 then "0" else "") ++ show (n `mod` 60)

-- | Whether requests from nearby users are taken now.
nearbyOpen :: AppConfig -> IO Bool
nearbyOpen cfg = do
    left <- nearbyRemaining cfg
    (left > 0 &&) <$> nearbyAllowed cfg

-- | What the listener needs to answer a nearby request from @source@;
-- 'Nothing' when none is taken from there.
nearbyGate :: AppConfig -> String -> IO (Maybe NearbyGate)
nearbyGate cfg source = do
    open <- nearbyOpen cfg
    loop <- loopbackToo
    inside <- lanSource cfg loop source
    ident <- readIORef (ksNearbyId (cfgKnock cfg))
    pure $ case ident of
        Just i | open, localNetworkSource loop source, inside -> Just NearbyGate
            { ngIdent = i, ngAdmit = admit cfg (addressKey source)
            , ngReplay = ksNearbyReplay (cfgKnock cfg), ngGave = pure () }
        _ -> Nothing

-- | Reserve a place among the waiting requests, then count the rate, both
-- before we reply.  The place is given back by 'releaseNearby'.  It is
-- reserved before the waiting requests are read, so handshakes running at
-- once never pass the limit.
admit :: AppConfig -> String -> IO Bool
admit cfg source = do
    let seenRef = ksNearbySeen (cfgKnock cfg)
    held <- atomicModifyIORef' (ksNearbyHeld (cfgKnock cfg)) (\n -> (n + 1, n + 1))
    waiting <- Map.elems <$> readIORef (cfgRequests cfg)
    now <- currentMinute
    ok <- if length waiting + held > maxPendingRequests
                || length (filter prByNearby waiting) + held > nearbyMaxPending
        then pure False
        else atomicModifyIORef' seenRef $ \seen ->
            let live = [ e | e@(t, _) <- seen, t + nearbyRateMinutes > now ]
            in if length live >= nearbyPerWindow
                    || length (filter ((== source) . snd) live) >= nearbyPerSource
                then (live, False)
                else ((now, source) : live, True)
    if ok then pure () else releaseNearby cfg
    pure ok

-- | Give back the place a handshake reserved.
releaseNearby :: AppConfig -> IO ()
releaseNearby cfg = atomicModifyIORef' (ksNearbyHeld (cfgKnock cfg)) (\n -> (max 0 (n - 1), ()))

-- | The status line for our identity given to a nearby device that sent no
-- request: one line with a count, never the device's text.
gaveLine :: AppConfig -> String -> IO String
gaveLine cfg source = do
    n <- atomicModifyIORef' (ksNearbyGiven (cfgKnock cfg)) (\c -> (c + 1, c + 1))
    pure $ if n == 1
        then "A device got your identity, no request followed: " ++ addressKey source
        else "Devices got your identity " ++ show n ++ " times with no request (last: " ++ addressKey source ++ ")"

-- | The IDs found nearby: on, seen lately, at a local address, newest
-- first.  Nothing about them is authenticated.
nearbyPeers :: AppConfig -> IO [MDNSPeer]
nearbyPeers cfg = do
    on <- readIORef (cfgMDNSEnabled cfg)
    peers <- readIORef (cfgMDNSPeers cfg)
    loop <- loopbackToo
    now <- nowSeconds
    pure $ if not on then [] else sortOn (negate . mdnsLastSeen)
        [ p | p <- peers, now - mdnsLastSeen p < mdnsPeerEvictionSeconds
            , localNetworkSource loop (mdnsIP p ++ ":0") ]
