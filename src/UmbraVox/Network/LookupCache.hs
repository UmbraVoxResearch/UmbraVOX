-- SPDX-License-Identifier: Apache-2.0
-- | What recent presence and card reach lookups found (N3, D22-10, D22-37):
-- in memory only, never written and never logged.  Only hints that passed
-- the record's verification are kept, for at most the record's own
-- remaining lifetime and 'maxHintSeconds'; a lookup that found nothing
-- keeps nothing, and no key is looked up again within 'lookupFloorSeconds'.
-- Clearing and dropping raise a generation, so a lookup that was under way
-- cannot put its answer back.  Times are monotonic seconds the caller
-- gives.  The hints are addresses to try, never proof of identity.
module UmbraVox.Network.LookupCache
    ( LookupKey(..)
    , LookupCache
    , Ticket
    , maxHintSeconds
    , lookupFloorSeconds
    , maxLookupEntries
    , emptyLookupCache
    , cachedHints
    , claimLookup
    , storeLookup
    , dropCached
    , forgetOwner
    , clearLookupCache
    , lookupCacheSize
    , takeBundle
    , bundleWindowSeconds
    , maxBundlesPerWindow
    ) where

import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (minimumBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word64)

import UmbraVox.Network.PresenceHint (PresenceHint)

-- | What is looked up: a contact by its fingerprint, a card by its token
-- and its owner's Ed25519 key (another card with the same token is another
-- entry).
data LookupKey
    = ContactLookup !ByteString
    | CardLookup !ByteString !ByteString
    deriving stock (Eq, Ord)

data Entry = Entry
    { enOwner  :: !ByteString   -- ^ the contact's fingerprint bytes
    , enLooked :: !Word64       -- ^ when the last lookup began
    , enHints  :: !(Maybe (Word64, [PresenceHint]))  -- ^ (deadline, hints)
    }

-- | Generation, entries, and when each recent bundle of lookups began
-- (kept through a clear: it bounds what this node asks of others).
data LookupCache = LookupCache !Int !(Map.Map LookupKey Entry) ![Word64]

-- | One claimed lookup.
data Ticket = Ticket !Int !LookupKey

maxHintSeconds, lookupFloorSeconds :: Word64
maxHintSeconds = 3600
lookupFloorSeconds = 60

maxLookupEntries :: Int
maxLookupEntries = 512

emptyLookupCache :: LookupCache
emptyLookupCache = LookupCache 0 Map.empty []

-- | At most 'maxBundlesPerWindow' bundles (a lookup with its decoys, 3
-- lookups of 3 epochs) start within 'bundleWindowSeconds'.
bundleWindowSeconds :: Word64
bundleWindowSeconds = 600

maxBundlesPerWindow :: Int
maxBundlesPerWindow = 12

-- | Count one bundle, unless that would leave fewer than @reserve@ for
-- others.
takeBundle :: IORef LookupCache -> Word64 -> Int -> IO Bool
takeBundle ref now reserve = atomicModifyIORef' ref $ \(LookupCache gen m times) ->
    let recent = [ t | t <- times, now < t + bundleWindowSeconds ]
    in if length recent + reserve >= maxBundlesPerWindow
        then (LookupCache gen m recent, False)
        else (LookupCache gen m (now : recent), True)

-- | The hints still valid for @key@.
cachedHints :: IORef LookupCache -> Word64 -> LookupKey -> IO (Maybe [PresenceHint])
cachedHints ref now key = do
    LookupCache _ m _ <- readIORef ref
    pure $ case Map.lookup key m >>= enHints of
        Just (deadline, hints) | now < deadline -> Just hints
        _ -> Nothing

-- | Claim a lookup of @key@: 'Nothing' within the floor of the last one.
claimLookup :: IORef LookupCache -> Word64 -> LookupKey -> ByteString -> IO (Maybe Ticket)
claimLookup ref now key owner = atomicModifyIORef' ref $ \c@(LookupCache gen m times) ->
    case Map.lookup key m of
        Just e | now < enLooked e + lookupFloorSeconds -> (c, Nothing)
        _ -> ( LookupCache gen (bounded key (Map.insert key (Entry owner now Nothing) m)) times
             , Just (Ticket gen key) )
  where
    -- The entry looked up longest ago goes first.
    bounded new m
        | Map.size m <= maxLookupEntries = m
        | otherwise = Map.delete (fst (minimumBy (comparing (enLooked . snd))
            (Map.toList (Map.delete new m)))) m

-- | Keep what a claimed lookup found, for at most @lifetime@ seconds.
-- Nothing is kept after a drop or a clear since the claim.
storeLookup :: IORef LookupCache -> Word64 -> Ticket -> Word64 -> [PresenceHint] -> IO ()
storeLookup ref now (Ticket claimed key) lifetime hints = atomicModifyIORef' ref $ \c@(LookupCache gen m times) ->
    if gen /= claimed || null hints || lifetime == 0
        then (c, ())
        else (LookupCache gen (Map.adjust keep key m) times, ())
  where
    keep e = e { enHints = Just (now + min lifetime maxHintSeconds, hints) }

-- | The hints of @key@ did not connect: forget them.  The floor stays.
dropCached :: IORef LookupCache -> LookupKey -> IO ()
dropCached ref key = atomicModifyIORef' ref $ \(LookupCache gen m times) ->
    (LookupCache (gen + 1) (Map.adjust (\e -> e { enHints = Nothing }) key m) times, ())

-- | A contact was removed or blocked: everything about it goes.
forgetOwner :: IORef LookupCache -> ByteString -> IO ()
forgetOwner ref owner = atomicModifyIORef' ref $ \(LookupCache gen m times) ->
    (LookupCache (gen + 1) (Map.filter ((/= owner) . enOwner) m) times, ())

clearLookupCache :: IORef LookupCache -> IO ()
clearLookupCache ref = atomicModifyIORef' ref $ \(LookupCache gen _ times) ->
    (LookupCache (gen + 1) Map.empty times, ())

lookupCacheSize :: IORef LookupCache -> IO Int
lookupCacheSize ref = (\(LookupCache _ m _) -> Map.size m) <$> readIORef ref
