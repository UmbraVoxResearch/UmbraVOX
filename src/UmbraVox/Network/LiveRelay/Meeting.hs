-- SPDX-License-Identifier: Apache-2.0
-- | Where the two sides of a relayed circuit find each other: the tables
-- id -> parked connection and token -> waiting joiner.  STM only, no
-- sockets; @c@ is whatever the relay calls a connection.
--
-- Rules:
--
--   * An id names one parked connection; the newest PARK holding it wins.
--   * A new list replaces the old one of that connection.
--   * A connection that ends takes away only the ids that still name it.
--     Joins already waiting may still be accepted.
--   * A join is decided once: the acceptor takes the token, or the joiner
--     gives it up when its time is over.  Never both.
--   * After taking the token the acceptor must end with 'handOver' or
--     'abandonJoin', also on an exception: the joiner waits for one of them.
module UmbraVox.Network.LiveRelay.Meeting
    ( Meeting
    , Parker
    , Waiter
    , JoinRefusal(..)
    , Invitation(..)
    , maxWaitingPerParker
    , maxWaitingPerId
    , newMeeting
    , newParker
    , parkerConnection
    , parkIds
    , unpark
    , beginJoin
    , awaitAcceptor
    , claimJoin
    , waiterJoiner
    , handOver
    , abandonJoin
    , meetingCounts
    ) where

import Control.Concurrent.STM
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- | Most joins waiting for one parked connection and for one of its ids.
-- Each contact and each invitation has ids of its own, so whoever holds one
-- invitation can fill the places of that one only.
maxWaitingPerParker, maxWaitingPerId :: Int
maxWaitingPerParker = 16
maxWaitingPerId = 2

data Meeting c = Meeting
    { mtIds     :: !(TVar (Map.Map ByteString (Parker c)))
    , mtWaiting :: !(TVar (Map.Map ByteString (Waiter c)))  -- ^ by token
    }

-- | One parked connection.
data Parker c = Parker
    { pkConnection :: !c
    , pkIds        :: !(TVar (Set.Set ByteString))  -- ^ the ids that name it now
    , pkWaiting    :: !(TVar (Map.Map ByteString Int))  -- ^ joins waiting, by id
    }

data WaitState c = Unclaimed | Claimed | Accepted !c | Abandoned

-- | One joiner waiting for its acceptor.
data Waiter c = Waiter
    { wtToken  :: !ByteString
    , wtId     :: !ByteString
    , wtJoiner :: !c
    , wtParker :: !(Parker c)
    , wtState  :: !(TVar (WaitState c))
    }

-- | Why a join was not begun.
data JoinRefusal
    = NobodyParked
    | TooManyWaiting
    | TokenInUse
    deriving stock (Eq, Show)

-- | A begun join: send INCOMING with 'invId' and the token to the parked
-- connection, then 'awaitAcceptor'.
data Invitation c = Invitation
    { invParked :: !c
    , invId     :: !ByteString
    , invWaiter :: !(Waiter c)
    }

newMeeting :: STM (Meeting c)
newMeeting = Meeting <$> newTVar Map.empty <*> newTVar Map.empty

newParker :: c -> STM (Parker c)
newParker c = Parker c <$> newTVar Set.empty <*> newTVar Map.empty

parkerConnection :: Parker c -> c
parkerConnection = pkConnection

-- | (ids parked, joins waiting), for tests and status.
meetingCounts :: Meeting c -> STM (Int, Int)
meetingCounts mt = (,) <$> (Map.size <$> readTVar (mtIds mt))
                       <*> (Map.size <$> readTVar (mtWaiting mt))

-- | Replace the list of @p@.  Returns the connections that this left without
-- any id; the caller shuts them down.
parkIds :: Meeting c -> Parker c -> [ByteString] -> STM [c]
parkIds mt p ids = do
    unpark mt p
    concat <$> mapM (claimId mt p) ids

-- | Name @p@ by @rid@; the former holder is returned when nothing is left to it.
claimId :: Meeting c -> Parker c -> ByteString -> STM [c]
claimId mt p rid = do
    old <- Map.lookup rid <$> readTVar (mtIds mt)
    modifyTVar' (mtIds mt) (Map.insert rid p)
    modifyTVar' (pkIds p) (Set.insert rid)
    case old of
        Just o | pkIds o /= pkIds p -> loseId o rid
        _ -> pure []

loseId :: Parker c -> ByteString -> STM [c]
loseId o rid = do
    rest <- Set.delete rid <$> readTVar (pkIds o)
    writeTVar (pkIds o) rest
    pure [pkConnection o | Set.null rest]

-- | The connection ended: its ids go.
unpark :: Meeting c -> Parker c -> STM ()
unpark mt p = do
    mine <- readTVar (pkIds p)
    modifyTVar' (mtIds mt) (\m -> Map.withoutKeys m mine)
    writeTVar (pkIds p) Set.empty

-- | Join the first of @ids@ that is parked, under a fresh random @token@.
-- A parked connection with too many waiting refuses; later ids are not tried.
beginJoin :: Meeting c -> [ByteString] -> ByteString -> c -> STM (Either JoinRefusal (Invitation c))
beginJoin mt ids token joiner = do
    table <- readTVar (mtIds mt)
    case [(rid, p) | rid <- ids, Just p <- [Map.lookup rid table]] of
        [] -> pure (Left NobodyParked)
        ((rid, p) : _) -> invite mt rid p token joiner

invite :: Meeting c -> ByteString -> Parker c -> ByteString -> c
       -> STM (Either JoinRefusal (Invitation c))
invite mt rid p token joiner = do
    waiting <- readTVar (pkWaiting p)
    used <- Map.member token <$> readTVar (mtWaiting mt)
    let full = sum waiting >= maxWaitingPerParker || Map.findWithDefault 0 rid waiting >= maxWaitingPerId
    if full then pure (Left TooManyWaiting)
    else if used then pure (Left TokenInUse)
    else do
        w <- Waiter token rid joiner p <$> newTVar Unclaimed
        modifyTVar' (mtWaiting mt) (Map.insert token w)
        writeTVar (pkWaiting p) (Map.insertWith (+) rid 1 waiting)
        pure (Right (Invitation (pkConnection p) rid w))

-- | The joiner's wait: the acceptor's connection, or 'Nothing' when
-- @expired@ (from 'registerDelay') is set before anybody took the token, or
-- the join was abandoned.  Once taken, only the acceptor ends the wait.
awaitAcceptor :: Meeting c -> TVar Bool -> Waiter c -> STM (Maybe c)
awaitAcceptor mt expired w = readTVar (wtState w) >>= \case
    Accepted a -> pure (Just a)
    Abandoned -> pure Nothing
    Claimed -> retry
    Unclaimed -> do
        over <- readTVar expired
        unless over retry
        abandonJoin mt w
        pure Nothing

-- | ACCEPT: take the token out.  'Nothing' when it is not waiting.
claimJoin :: Meeting c -> ByteString -> STM (Maybe (Waiter c))
claimJoin mt token = do
    found <- Map.lookup token <$> readTVar (mtWaiting mt)
    mapM_ (\w -> removeWaiter mt w >> writeTVar (wtState w) Claimed) found
    pure found

waiterJoiner :: Waiter c -> c
waiterJoiner = wtJoiner

-- | Give the acceptor's connection to the joiner.  'False' when the join was
-- abandoned meanwhile: the acceptor then closes.
handOver :: Waiter c -> c -> STM Bool
handOver w acceptor = readTVar (wtState w) >>= \case
    Claimed -> writeTVar (wtState w) (Accepted acceptor) >> pure True
    _ -> pure False

-- | Give the join up, from either side; no effect once handed over.
abandonJoin :: Meeting c -> Waiter c -> STM ()
abandonJoin mt w = readTVar (wtState w) >>= \case
    Unclaimed -> removeWaiter mt w >> writeTVar (wtState w) Abandoned
    Claimed -> writeTVar (wtState w) Abandoned
    _ -> pure ()

-- | Take an unclaimed waiter out of the table and its parker's count.
removeWaiter :: Meeting c -> Waiter c -> STM ()
removeWaiter mt w = do
    there <- Map.member (wtToken w) <$> readTVar (mtWaiting mt)
    when there $ do
        modifyTVar' (mtWaiting mt) (Map.delete (wtToken w))
        modifyTVar' (pkWaiting (wtParker w)) (Map.update fewer (wtId w))
  where
    fewer n = if n > 1 then Just (n - 1) else Nothing
