-- SPDX-License-Identifier: Apache-2.0
-- | Reaching a contact, or the owner of a contact card, through a relay.
-- Each relay gets one connection, which names the slot's id of the current,
-- next and previous epoch; then the pinned handshake runs through the
-- circuit.  Registration is the caller's.
module UmbraVox.App.RelayJoin
    ( Joined
    , dialContact
    , dialCardOwner
    , relayHandshakeTimeoutUs
    , updateNeeded
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch, throwIO, try)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate)
import Data.Maybe (catMaybes)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)

import UmbraVox.Network.ProxyState (allowProxy)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.KnockKeys (knockTargetFor)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.Identity.Card (ContactCard(..))
import UmbraVox.Identity.Pin (Fingerprint)
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.TransportClass (AnyTransport, anyClose)
import UmbraVox.Protocol.Handshake
    ( KnockTarget(..), closedUnanswered, handshakeInitiatorPinned, handshakeInitiatorTo )

-- | The circuit, its session and the label of the relay used.
type Joined = (AnyTransport, ChatSession, String)

type Handshake = AnyTransport -> IO ChatSession

-- | Bound on the chat handshake through a circuit: a relay or peer that
-- stalls must not hold the client (or a place for accepting) forever.
relayHandshakeTimeoutUs :: Int
relayHandshakeTimeoutUs = 30 * 1000000

-- | What is said when a relay answers that it speaks another version.
updateNeeded :: String
updateNeeded = "Update needed: the relay speaks another version of the relay protocol"

-- | Bound on a whole dial, over every relay and retry.
dialTimeoutUs :: Int
dialTimeoutUs = 45 * 1000000

-- | When a dial must be over, on the monotonic clock in microseconds.
newtype Deadline = Deadline Int

monotonicUs :: IO Int
monotonicUs = fromIntegral . (`div` 1000) <$> getMonotonicTimeNSec

newDeadline :: IO Deadline
newDeadline = do
    limit <- allowProxy dialTimeoutUs
    Deadline . (+ limit) <$> monotonicUs

remainingUs :: Deadline -> IO Int
remainingUs (Deadline end) = (\now -> max 0 (end - now)) <$> monotonicUs

-- | Reach a contact: the contact's knock (version 3), or pinned with a random
-- knock when the fingerprint is not in the store (the responder then refuses
-- it).  @note@ is told of each handshake that failed.
dialContact :: (SomeException -> IO ()) -> AppConfig -> IdentityKey -> Fingerprint -> ByteString
            -> [RelayEntry] -> IO (Either String Joined)
dialContact note cfg ik fp cap relays = do
    mTarget <- knockTargetFor cfg fp
    let handshake t = maybe (handshakeInitiatorPinned t ik (Just fp)) (handshakeInitiatorTo t ik) mTarget
    deadline <- newDeadline
    joinSlot deadline cfg cap relays (noting note handshake)

-- | Join the card's slot and knock with the card, pinned to the card's keys.
-- For a requester who already waits (@again@): when the card's knock gets no
-- answer, the slot is joined once more with the pair knock.
dialCardOwner :: Bool -> AppConfig -> IdentityKey -> ContactCard -> Fingerprint -> [RelayEntry]
              -> (SomeException -> IO ()) -> IO (Either String Joined)
dialCardOwner again cfg ik card fp relays note = do
    let target = KnockTarget { ktFingerprint = fp, ktX25519 = ccX25519Public card
                             , ktSalt = BS.empty, ktCardToken = ccToken card }
    mCap <- cardReachCapability (ccToken card) (ccX25519Public card)
    case mCap of
        Nothing -> pure (Left "bad contact card")
        Just cap -> do
            deadline <- newDeadline
            let join tg seen = joinSlot deadline cfg cap relays (noting seen (\t -> handshakeInitiatorTo t ik tg))
            unanswered <- newIORef False
            first <- join target (\e -> when (closedUnanswered e) (writeIORef unanswered True) >> note e)
            silent <- readIORef unanswered
            if again && silent
                then joinOnceParked pairParkTries (join target { ktCardToken = BS.empty }) note
                else pure first

-- | A join that meets a slot just used may find it not parked again yet:
-- try again, a bounded number of times, while no handshake was reached.
joinOnceParked
    :: Int -> ((SomeException -> IO ()) -> IO (Either String a)) -> (SomeException -> IO ())
    -> IO (Either String a)
joinOnceParked tries join note = do
    reached <- newIORef False
    r <- join (\e -> writeIORef reached True >> note e)
    met <- readIORef reached
    case r of
        Left _ | not met && tries > 1 -> do
            threadDelay pairParkWaitUs
            joinOnceParked (tries - 1) join note
        _ -> pure r

pairParkTries, pairParkWaitUs :: Int
pairParkTries = 20
pairParkWaitUs = 500000

-- | A handshake whose failure is also told to @note@.
noting :: (SomeException -> IO ()) -> Handshake -> Handshake
noting note handshake t = handshake t `catch` \e -> note e >> throwIO e

-- | Join a slot at the relays that park it, one relay after the other.
-- 'Left' names every failure; a circuit whose handshake fails is closed.
joinSlot :: Deadline -> AppConfig -> ByteString -> [RelayEntry] -> Handshake -> IO (Either String Joined)
joinSlot _ _ _ [] _ = pure (Left "no relay")
joinSlot deadline cfg cap relays handshake = do
    offline <- readIORef (cfgOffline cfg)
    if offline then pure (Left "offline") else go relays []
  where
    go [] reasons = pure (Left (intercalate "; " (reverse reasons)))
    go (relay : rest) reasons = do
        r <- joinOne deadline cap relay handshake
        case r of
            Right x -> pure (Right x)
            Left why -> go rest ((renderRelayEntry relay ++ ": " ++ why) : reasons)

joinOne :: Deadline -> ByteString -> RelayEntry -> Handshake -> IO (Either String Joined)
joinOne deadline cap relay handshake = do
    now <- floor <$> getPOSIXTime
    let e = relayEpoch now
    rids <- catMaybes <$> mapM (deriveRid cap (reKey relay)) [e, e + 1, e - 1]
    left <- remainingUs deadline
    if null rids then pure (Left "bad slot") else
        timeout left (relayJoin relay rids) >>= \case
            Nothing -> pure (Left "timed out")
            Just (Left (RelayRefusedWith RefuseUnavailable)) -> pure (Left "not parked at the relay")
            Just (Left (RelayRefusedWith RefuseVersion)) -> pure (Left updateNeeded)
            Just (Left err) -> pure (Left (show err))
            Just (Right t) -> overCircuit deadline relay handshake t

overCircuit :: Deadline -> RelayEntry -> Handshake -> AnyTransport -> IO (Either String Joined)
overCircuit deadline relay handshake t = do
    left <- remainingUs deadline
    h <- timeout (min relayHandshakeTimeoutUs left) (try (handshake t))
    case h of
        Nothing -> closed "handshake timeout"
        Just (Left (ex :: SomeException)) -> closed (show ex)
        Just (Right session) -> pure (Right (t, session, "relay " ++ renderRelayEntry relay))
  where
    closed why = do
        void (try (anyClose t) :: IO (Either SomeException ()))
        pure (Left why)
