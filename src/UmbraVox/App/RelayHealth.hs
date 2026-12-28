-- SPDX-License-Identifier: Apache-2.0
-- | What this run knows of each relay it waited at: when it last answered and
-- since when every try has failed.  Kept in memory only, fed by
-- "UmbraVox.App.RelayPark" and cleared at a lock.  Pure.
module UmbraVox.App.RelayHealth
    ( RelayHealth(..)
    , HealthMap
    , healthReached
    , healthFailed
    , isFailing
    , CodeReach(..)
    , codeReach
    ) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

data RelayHealth = RelayHealth
    { rhReached :: !(Maybe Word64)  -- ^ seconds since 1970
    , rhFailing :: !(Maybe Word64)  -- ^ since when every try has failed
    } deriving stock (Eq, Show)

-- | By relay key.
type HealthMap = Map.Map ByteString RelayHealth

healthReached :: Word64 -> ByteString -> HealthMap -> HealthMap
healthReached now key = Map.insert key (RelayHealth (Just now) Nothing)

healthFailed :: Word64 -> ByteString -> HealthMap -> HealthMap
healthFailed now key m = Map.insert key (RelayHealth (rhReached =<< old) since) m
  where
    old = Map.lookup key m
    since = maybe (Just now) Just (rhFailing =<< old)

isFailing :: HealthMap -> ByteString -> Bool
isFailing m key = maybe False ((/= Nothing) . rhFailing) (Map.lookup key m)

data CodeReach
    = CodeSomeReached
    | CodeNoneReached  -- ^ every one of them was tried and failed
    | CodeNotKnown
    deriving stock (Eq, Show)

-- | What is known of the helpers with @keys@.
codeReach :: [ByteString] -> HealthMap -> CodeReach
codeReach keys m
    | any reached keys = CodeSomeReached
    | not (null keys), all (isFailing m) keys = CodeNoneReached
    | otherwise = CodeNotKnown
  where
    reached k = maybe False (\h -> rhFailing h == Nothing && rhReached h /= Nothing) (Map.lookup k m)
