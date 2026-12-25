-- SPDX-License-Identifier: Apache-2.0
-- | Delivery states and acknowledgements of one session (L22-09).  Only an
-- authenticated acknowledgement of the recipient marks a message delivered.
module UmbraVox.App.Delivery
    ( messageId
    , maxWaiting
    , nextNumber
    , register
    , markSent
    , ended
    , acknowledged
    , setState
    , noteReceived
    , release
    , takeBatch
    , ackable
    , endDelivery
    , unconfirmed
    , sessionEndNote
    , noteSent
    , heard
    , unheard
    , unheardAfterNs
    ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import UmbraVox.App.Types
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Protocol.ControlPayload (deliveryIdSize, maxAckIds)
import UmbraVox.TUI.Text (displayWidth)

-- | Both sides compute it from the ratchet frame as sent and received.
-- Never logged: a relay can compute it too.
messageId :: BS.ByteString -> IO BS.ByteString
messageId frame = BS.take deliveryIdSize <$> SHA256FFI.sha256 (domain <> frame)
  where
    domain = BS.pack (map (fromIntegral . fromEnum) "UmbraVOX-delivery-v1")

maxWaiting :: Int
maxWaiting = 256

nextNumber :: Tracker -> IO Int
nextNumber tr = atomicModifyIORef' (trState tr) $ \d -> (d { dvNext = dvNext d + 1 }, dvNext d)

-- | Before the frame is written.  Gives the numbers dropped over the limit,
-- or 'Nothing' when the session is over: the frame must not be written.
register :: Tracker -> BS.ByteString -> Int -> IO (Maybe [Int])
register tr mid n = atomicModifyIORef' (trState tr) $ \d ->
    let (keep, dropped) = splitAt maxWaiting ((mid, n) : dvWaiting d)
    in if dvEnded d then (d, Nothing) else (d { dvWaiting = keep }, Just (map snd dropped))

ended :: Tracker -> IO Bool
ended tr = dvEnded <$> readIORef (trState tr)

-- | The frame was written.  If the session ended meanwhile, nobody can say
-- whether it arrived.  The history is written before the mark is read, and
-- 'endDelivery' sets the mark before it reads the history.
markSent :: Tracker -> IORef [HistoryEntry] -> Int -> IO ()
markSent tr hist n = do
    atomicModifyIORef' hist $ \es ->
        ( [ if heSeq e == Just n && heState e == Just Waiting then e { heState = Just Sent } else e | e <- es ], () )
    over <- ended tr
    when over $ setState hist [n] DeliveryUnknown

-- | The numbers these ids stand for; unknown and repeated ids change nothing.
acknowledged :: Tracker -> [BS.ByteString] -> IO [Int]
acknowledged tr ids = atomicModifyIORef' (trState tr) $ \d ->
    let (hit, rest) = foldr (\w (h, r) -> if fst w `elem` ids then (w : h, r) else (h, w : r)) ([], []) (dvWaiting d)
    in (d { dvWaiting = rest }, map snd hit)

-- | Change the state of the own messages with these numbers, only from
-- @Waiting@ or @Sent@: a final state never changes.
setState :: IORef [HistoryEntry] -> [Int] -> DeliveryState -> IO ()
setState _ [] _ = pure ()
setState hist ns to = atomicModifyIORef' hist $ \es -> (map change es, ())
  where
    change e
        | maybe False (`elem` ns) (heSeq e), heState e `elem` [Just Waiting, Just Sent] = e { heState = Just to }
        | otherwise = e

-- | A text put into the conversation (or held for a request).  @True@ when
-- a sender has to be started.
noteReceived :: Tracker -> BS.ByteString -> IO Bool
noteReceived tr mid = atomicModifyIORef' (trState tr) $ \d ->
    if dvHolding d
        then (d { dvHeld = dvHeld d ++ [mid] }, False)
        else start d { dvAcks = dvAcks d ++ [mid] }

-- | Accept: what was held is acknowledged now.
release :: Tracker -> IO Bool
release tr = atomicModifyIORef' (trState tr) $ \d ->
    start d { dvHolding = False, dvHeld = [], dvAcks = dvAcks d ++ dvHeld d }

start :: Delivery -> (Delivery, Bool)
start d
    | dvSending d || null (dvAcks d) = (d, False)
    | otherwise = (d { dvSending = True }, True)

-- | The next ids to acknowledge; an empty list ends the sender.
takeBatch :: Tracker -> IO [BS.ByteString]
takeBatch tr = atomicModifyIORef' (trState tr) $ \d ->
    let (now, later) = splitAt maxAckIds (dvAcks d)
    in (d { dvAcks = later, dvSending = not (null now) }, now)

-- | Whether a received text is one we show: not blank, not only invisible.
ackable :: String -> Bool
ackable = any (\c -> not (isSpace c) && c /= '\x3164' && displayWidth [c] > 0)

-- | The session is over, however it ended: what never left is @not sent@,
-- what left without an acknowledgement is unknown.
endDelivery :: SessionInfo -> IO ()
endDelivery si = do
    let tr = siDelivery si
    written <- atomicModifyIORef' (trState tr) $ \d ->
        ( d { dvWaiting = [], dvAcks = [], dvHeld = [], dvEnded = True }
        , Map.fromList [ (n, ()) | (_, n) <- dvWaiting d ] )
    changed <- atomicModifyIORef' (siHistory si) $ \es ->
        let new = map (final written) es
        in (new, new /= es)
    when changed $ atomicModifyIORef' (siHistory si) $ \es -> (noteEntry sessionEndNote : es, ())
  where
    final written e = case heState e of
        Just Sent -> e { heState = Just DeliveryUnknown }
        Just Waiting
            | maybe False (`Map.member` written) (heSeq e) -> e { heState = Just DeliveryUnknown }
            | otherwise -> e { heState = Just NotSent }
        _ -> e

sessionEndNote :: String
sessionEndNote = "[Some messages may not have arrived. UmbraVOX will not send them again.]"

-- | A text that their app should confirm goes out now (L22-23).  Before
-- the write, so that no answer can come first.
noteSent :: Tracker -> Word64 -> IO ()
noteSent tr now = atomicModifyIORef' (trState tr) $ \d ->
    (d { dvUnheard = maybe (Just now) Just (dvUnheard d) }, ())

-- | An authenticated frame of theirs arrived.
heard :: Tracker -> IO ()
heard tr = atomicModifyIORef' (trState tr) $ \d -> (d { dvUnheard = Nothing }, ())

unheardAfterNs :: Word64
unheardAfterNs = 30 * 1000000000

-- | Whether a text has had nothing back for 30 seconds at time @now@.
unheard :: Tracker -> Word64 -> IO Bool
unheard tr now = maybe False late . dvUnheard <$> readIORef (trState tr)
  where
    late since = now >= since && now - since >= unheardAfterNs

-- | Whether a message of this session is waiting or sent.
unconfirmed :: SessionInfo -> IO Bool
unconfirmed si = any ((`elem` [Just Waiting, Just Sent]) . heState) <$> readIORef (siHistory si)
