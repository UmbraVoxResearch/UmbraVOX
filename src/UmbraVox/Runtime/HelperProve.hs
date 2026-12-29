-- SPDX-License-Identifier: Apache-2.0
-- | The helper process proves the relays it was given and names in HELPERS
-- only those that hold their key at their address (doc/recovery/STEP-2.md,
-- part E).  One check at a time; it dials the given addresses and no other,
-- and only public ones.
module UmbraVox.Runtime.HelperProve
    ( Prover(..)
    , defaultProver
    , proveRelays
    , againSeconds
    , retrySeconds
    ) where

import Control.Concurrent (threadDelay)
import Data.ByteString (ByteString)
import Data.Function (on)
import Data.List (minimumBy, nubBy)
import Data.Ord (comparing)
import GHC.Clock (getMonotonicTime)

import UmbraVox.Network.DialBack (provedWithin, rawHost, userPortOk)
import UmbraVox.Network.LiveRelay.Client (relayProves)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Reach (Share(..), publicAddress)
import UmbraVox.Network.LiveRelay.Server (RelayServer, listRelayHelper, unlistRelayHelper)

data Prover = Prover
    { pvAllowed :: ByteString -> Bool  -- ^ which raw addresses may be dialled
    , pvList    :: HelperEntry -> IO ()
    , pvUnlist  :: HelperEntry -> IO ()
    , pvClock   :: IO Double           -- ^ seconds
    , pvSleep   :: Double -> IO ()     -- ^ seconds
    }

defaultProver :: RelayServer -> Prover
defaultProver rs = Prover publicAddress (listRelayHelper rs FromRelay)
    (unlistRelayHelper rs FromRelay . heRelayKey) getMonotonicTime
    (\s -> threadDelay (round (s * 1000000)))

-- | When the next check of a relay is due, and its failures in a row.
data Due = Due !Double !Int !HelperEntry

-- | A proved relay is checked again well before its entry ends.
againSeconds :: Double
againSeconds = 1800

-- | 1, 2, 4, ... minutes, at most an hour.
retrySeconds :: Int -> Double
retrySeconds failures = min 3600 (60 * 2 ^ max 0 (min 10 failures - 1))

proveUs :: Int
proveUs = 5 * 1000000

-- | Never returns while there is a relay to check.  @own@ is this helper's key.
proveRelays :: Prover -> ByteString -> [HelperEntry] -> IO ()
proveRelays how own given = do
    start <- pvClock how
    loop how (map (Due start 0) (take helpersMax (nubBy ((==) `on` heRelayKey) (filter fits given))))
  where
    fits e = pvAllowed how (heAddress e) && userPortOk (fromIntegral (hePort e)) && heRelayKey e /= own

loop :: Prover -> [Due] -> IO ()
loop _ [] = pure ()
loop how dues = do
    let next@(Due at _ entry) = minimumBy (comparing (\(Due t _ _) -> t)) dues
    now <- pvClock how
    if at > now then pvSleep how (at - now) >> loop how dues else do
        after <- checked how next
        loop how [ if heRelayKey e == heRelayKey entry then after else d | d@(Due _ _ e) <- dues ]

checked :: Prover -> Due -> IO Due
checked how (Due _ failures entry) = do
    proved <- provedWithin proveUs
        (relayProves (RelayEntry (rawHost (heAddress entry)) (fromIntegral (hePort entry)) (heRelayKey entry)))
    now <- pvClock how
    if proved
        then do
            pvList how entry { heAnnounceKey = Nothing }
            pure (Due (now + againSeconds) 0 entry)
        else do
            pvUnlist how entry
            pure (Due (now + retrySeconds (failures + 1)) (failures + 1) entry)
