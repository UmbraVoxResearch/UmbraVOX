-- SPDX-License-Identifier: Apache-2.0
-- | The arrival check of a published record through a stem (owner decision
-- D22-07; doc/recovery/NODE-EXCHANGE.md section 4): the tables, limits and
-- the polling of one hop.  What a node does with them is in
-- "UmbraVox.Network.DHT", next to the store and the routing table.
--
-- The publisher asks the successor that did not carry the record, with a
-- 'StemCheck'.  Each node answers at once; the one that asked polls by
-- sending the same request again until the answer is no longer pending.
-- A node forwards a check or, with 'checkLookupProbability', at
-- 'maxCheckHops' or with no usable successor, looks the key up itself;
-- the record comes back along the path and only the publisher judges it.
-- All requests go forward, so a node behind a NAT takes part.
--
-- * An entry is kept per (sender, token) for 'checkEntrySeconds' from its
--   first request; polls do not extend it.
-- * A node holds at most 'maxCheckEntries', at most 'maxChecksPerSender'
--   unanswered of one sender, and admits 'checkBudget' new checks per
--   sender per 'checkWindowSeconds'.
-- * The publisher's own pending checks are a list of their own
--   ('maxOwnChecks'), so relayed records cannot take its places (D22-26).
module UmbraVox.Network.DHT.StemCheck
    ( -- * Parameters
      checkEntrySeconds
    , checkPollMicros
    , checkLookupProbability
    , maxCheckEntries
    , maxChecksPerSender
    , checkBudget
    , checkWindowSeconds
    , maxOwnChecks
    , ownCheckMinSeconds
    , ownCheckMaxSeconds
      -- * State
    , CheckState
    , newCheckState
    , setCheckCoin
    , setCheckPause
    , stopChecks
    , checksStopped
    , checkLooksUp
      -- * Entries of relayed checks
    , Opened(..)
    , openCheck
    , finishCheck
      -- * The publisher's own checks
    , OwnCheck(..)
    , addOwnCheck
    , ownChecksRoom
    , dueOwnChecks
      -- * Asking
    , Asking(..)
    , askThrough
      -- * A sender budget
    , admitWithin
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Word (Word64)

import UmbraVox.Network.Dandelion (coinFlip, uniformIndex)
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Types (CheckAnswer(..), DHTMessage(..), DHTNode, NodeId)

-- | How long a node keeps a check, and the publisher waits for one.
checkEntrySeconds :: Word64
checkEntrySeconds = 45

-- | The pause between two polls.
checkPollMicros :: Int
checkPollMicros = 1000000

-- | Probability that a node receiving a check looks the key up itself
-- (higher than the fluff of a record, so the answer is back in time).
checkLookupProbability :: Double
checkLookupProbability = 0.25

maxCheckEntries, maxChecksPerSender, checkBudget :: Int
maxCheckEntries = 256
maxChecksPerSender = 32
checkBudget = 120

checkWindowSeconds :: Word64
checkWindowSeconds = 60

-- | Own records waiting to be checked: one round of 120 records and room.
maxOwnChecks :: Int
maxOwnChecks = 128

-- | The publisher asks this long after its successor acknowledged the
-- record, drawn for each record: past the fail-safes of the stem.
ownCheckMinSeconds, ownCheckMaxSeconds :: Word64
ownCheckMinSeconds = 20
ownCheckMaxSeconds = 45

data Entry = Entry
    { enKey     :: !BS.ByteString
    , enExpires :: !Word64
    , enAnswer  :: !CheckAnswer
    }

data Table = Table
    { tbEntries  :: !(Map.Map (NodeId, BS.ByteString) Entry)
    , tbAdmitted :: !(Map.Map NodeId [Word64])
    }

-- | One own record waiting to be checked.
data OwnCheck = OwnCheck
    { ocDue    :: !Word64
    , ocKey    :: !BS.ByteString
    , ocValue  :: !BS.ByteString
    , ocStorer :: !DHTNode        -- ^ the successor that took the record
    , ocSecond :: !Bool           -- ^ already sent a second time
    }

data CheckState = CheckState
    { csTable :: !(IORef Table)
    , csOwn   :: !(IORef [OwnCheck])
    , csCoin  :: !(IORef (IO Bool))  -- ^ True: look up here
    , csPause :: !(IORef (IO ()))    -- ^ between two polls
    , csStopped :: !(IORef Bool)     -- ^ the service has stopped
    }

newCheckState :: IO CheckState
newCheckState = CheckState
    <$> newIORef (Table Map.empty Map.empty) <*> newIORef []
    <*> newIORef (coinFlip checkLookupProbability) <*> newIORef (threadDelay checkPollMicros)
    <*> newIORef False

-- | Replace the lookup coin (tests).
setCheckCoin :: CheckState -> IO Bool -> IO ()
setCheckCoin cs = writeIORef (csCoin cs)

-- | Replace the pause between polls (tests).
setCheckPause :: CheckState -> IO () -> IO ()
setCheckPause cs = writeIORef (csPause cs)

-- | The service stopped: waiting checks end at their next step.
stopChecks :: CheckState -> IO ()
stopChecks cs = writeIORef (csStopped cs) True

checksStopped :: CheckState -> IO Bool
checksStopped = readIORef . csStopped

checkLooksUp :: CheckState -> IO Bool
checkLooksUp cs = readIORef (csCoin cs) >>= id

-- | What a check request found here.
data Opened
    = OpenNew !Word64          -- ^ a new entry, expiring then
    | OpenKnown !CheckAnswer   -- ^ a poll
    | OpenRefused              -- ^ over a limit: not answered
    deriving stock (Eq, Show)

-- | A request of @sender@ with @token@: the entry's answer for a poll (a
-- poll with another key learns nothing), else a new entry within the
-- limits.
openCheck :: CheckState -> NodeId -> BS.ByteString -> BS.ByteString -> Word64 -> IO Opened
openCheck cs sender token key now = atomicModifyIORef' (csTable cs) $ \table ->
    let live = Map.filter ((now <) . enExpires) (tbEntries table)
        kept = table { tbEntries = live }
        waiting = length [() | ((s, _), e) <- Map.toList live, s == sender, enAnswer e == CheckPending]
        full = Map.size live >= maxCheckEntries || waiting >= maxChecksPerSender
        (admitted, ok) = admitWithin checkBudget checkWindowSeconds maxBound sender now (tbAdmitted table)
        expires = now + checkEntrySeconds
    in case Map.lookup (sender, token) live of
        Just e
            | enKey e == key -> (kept, OpenKnown (enAnswer e))
            | otherwise -> (kept, OpenKnown CheckMissing)
        Nothing
            | full || not ok -> (kept { tbAdmitted = admitted }, OpenRefused)
            | otherwise ->
                ( Table (Map.insert (sender, token) (Entry key expires CheckPending) live) admitted
                , OpenNew expires )

-- | Keep the answer of an entry that still is the one opened.
finishCheck :: CheckState -> NodeId -> BS.ByteString -> Word64 -> CheckAnswer -> IO ()
finishCheck cs sender token expires answer = atomicModifyIORef' (csTable cs) $ \table ->
    let set e = if enExpires e == expires then e { enAnswer = answer } else e
    in (table { tbEntries = Map.adjust set (sender, token) (tbEntries table) }, ())

-- | At most @budget@ uses per @window@ seconds for each sender, at most
-- @senders@ senders remembered (a new one past that is refused).
admitWithin :: Int -> Word64 -> Int -> NodeId -> Word64 -> Map.Map NodeId [Word64]
            -> (Map.Map NodeId [Word64], Bool)
admitWithin budget window senders sender now seen =
    let fresh = Map.filter (not . null) (Map.map (filter (\t -> now < t + window)) seen)
        stamps = fromMaybe [] (Map.lookup sender fresh)
        noRoom = Map.size fresh >= senders && not (Map.member sender fresh)
    in if length stamps >= budget || noRoom
        then (fresh, False)
        else (Map.insert sender (now : stamps) fresh, True)

-- | Keep an own record for its check, at a time drawn from @ackedAt@.
-- False when the list is full.
addOwnCheck :: CheckState -> Word64 -> BS.ByteString -> BS.ByteString -> DHTNode -> Bool -> IO Bool
addOwnCheck cs ackedAt key value storer second = do
    spread <- uniformIndex (fromIntegral (ownCheckMaxSeconds - ownCheckMinSeconds) + 1)
    let due = ackedAt + ownCheckMinSeconds + fromIntegral spread
    atomicModifyIORef' (csOwn cs) $ \xs ->
        if length xs >= maxOwnChecks
            then (xs, False)
            else (xs ++ [OwnCheck due key value storer second], True)

ownChecksRoom :: CheckState -> IO Bool
ownChecksRoom cs = (< maxOwnChecks) . length <$> readIORef (csOwn cs)

-- | Remove and return the own records whose check is due.
dueOwnChecks :: CheckState -> Word64 -> IO [OwnCheck]
dueOwnChecks cs now = atomicModifyIORef' (csOwn cs) $ \xs ->
    let (due, rest) = partition ((<= now) . ocDue) xs
    in (rest, due)

-- | One check to ask a node for.
data Asking = Asking
    { asSend     :: !SendRPC
    , asClock    :: !(IO Word64)
    , asDeadline :: !Word64
    , asSelf     :: !NodeId
    , asToken    :: !BS.ByteString
    , asKey      :: !BS.ByteString
    , asHops     :: !Int
    }

-- | Ask @next@ and poll until it has an answer: 'Nothing' when it does not
-- answer as a node that knows the request, 'CheckPending' when the
-- deadline or the last poll came first.
askThrough :: CheckState -> Asking -> DHTNode -> IO (Maybe CheckAnswer)
askThrough cs ask next = go checkEntrySeconds
  where
    request = StemCheck (asSelf ask) (asToken ask) (asKey ask) (asHops ask)
    go left = do
        stopped <- checksStopped cs
        r <- if stopped
            then pure (Right Nothing)
            else try (asSend ask next request)
        case r :: Either SomeException (Maybe DHTMessage) of
            Right (Just (StemCheckReply _ token answer))
                | token /= asToken ask -> pure Nothing
                | answer /= CheckPending -> pure (Just answer)
                | otherwise -> do
                    now <- asClock ask
                    if left == 0 || now >= asDeadline ask
                        then pure (Just CheckPending)
                        else do
                            readIORef (csPause cs) >>= id
                            go (left - 1)
            _ -> pure Nothing
