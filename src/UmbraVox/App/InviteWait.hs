-- SPDX-License-Identifier: Apache-2.0
-- | Trying until the other is online (STEP-1 section 4).  What is waited for
-- is kept in the encrypted identity store, so it goes on after an unlock or a
-- restart.  Attempts are spaced as "UmbraVox.App.KeepSession" spaces its
-- dials; that module's table belongs to session rows, which a contact that
-- never answered does not have.
module UmbraVox.App.InviteWait
    ( WaitTimes(..)
    , defaultWaitTimes
    , WaitActions(..)
      -- * Kept in the store
    , Wait(..)
    , waitsKey
    , encodeWait
    , decodeWait
    , registerWait
    , pendingWaits
      -- * Decisions
    , RowState(..)
    , WaitFacts(..)
    , Ending(..)
    , WaitCourse(..)
    , waitCourse
    , waitDelayUs
    , waitLine
    , maxDeliveries
      -- * The thread
    , startWaiter
    ) where

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Exception (SomeException, catch, finally)
import Control.Monad (forM_, forever, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.KeepSession (KeepTimes(..), retryDelayUs)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.SessionTrust (contactShownName)
import UmbraVox.App.SettingRows
import UmbraVox.App.Types (ContactStatus(..), SessionInfo(..))
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Card (cardClockToleranceMinutes, currentCardMinute)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Identity.Store
    ( IdentityStore, StoredContact(..), identityStoreChangeSetting, identityStoreContacts
    , identityStoreSetting, storedAccepted )

-- | All in microseconds.
data WaitTimes = WaitTimes
    { wtFirst    :: !Word64  -- ^ before the first repeat: the import dials itself
    , wtRetry    :: !Word64
    , wtRetryMax :: !Word64
    , wtAgain    :: !Word64  -- ^ after a request that reached them
    , wtHint     :: !Word64  -- ^ after this the line says it may be used
    , wtTick     :: !Word64
    }

defaultWaitTimes :: WaitTimes
defaultWaitTimes = WaitTimes (s 60) (s 10) (s 120) (s 1800) (s 180) (s 1)
  where
    s n = n * 1000000

data WaitActions = WaitActions
    { waDial :: Fingerprint -> IO ()  -- ^ returns when the dial is over
    , waSay  :: String -> IO ()
    }

------------------------------------------------------------------------
-- Kept in the store
------------------------------------------------------------------------

data Wait = Wait
    { wKey       :: !ByteString  -- ^ first eight bytes of the fingerprint
    , wUntil     :: !Word32      -- ^ the card's expiry, Unix minutes
    , wSince     :: !Word32      -- ^ when the card was imported
    , wDelivered :: !Word8       -- ^ repeats that reached the other side
    } deriving stock (Eq, Show)

waitsKey :: String
waitsKey = "card.waits"

waitLen :: Int
waitLen = rowKeyLen + 9

encodeWait :: Wait -> ByteString
encodeWait (Wait k till since n) = k <> be32 till <> be32 since <> BS.singleton n
  where
    be32 w = BS.pack [ fromIntegral (w `div` d) | d <- [16777216, 65536, 256, 1] ]

decodeWait :: ByteString -> Maybe Wait
decodeWait b
    | BS.length b /= waitLen = Nothing
    | otherwise = Just (Wait (BS.take rowKeyLen b) (at rowKeyLen) (at (rowKeyLen + 4)) (BS.last b))
  where
    at i = BS.foldl' (\acc x -> acc * 256 + fromIntegral x) 0 (BS.take 4 (BS.drop i b))

changeWaits :: IdentityStore -> ([ByteString] -> [ByteString]) -> IO ()
changeWaits store f = void (identityStoreChangeSetting store waitsKey (rowBytes . f . rowsOf waitLen))

storedWaits :: IdentityStore -> IO [Wait]
storedWaits store = do
    v <- identityStoreSetting store waitsKey
    pure [ w | Just w <- map decodeWait (rowsOf waitLen v) ]

-- | Keep trying @fp@ until the card expires at minute @till@.  A newer card
-- starts anew.
registerWait :: AppConfig -> Fingerprint -> Word32 -> IO ()
registerWait cfg (Fingerprint fp) till = readIORef (cfgIdentityStore cfg) >>= mapM_ (\store -> do
    now <- currentCardMinute
    changeWaits store (putRow (encodeWait (Wait (BS.take rowKeyLen fp) till now 0))))

-- | What is waited for, with each contact (for the screens).
pendingWaits :: AppConfig -> IO [(StoredContact, Wait)]
pendingWaits cfg = readIORef (cfgIdentityStore cfg) >>= \case
    Nothing -> pure []
    Just store -> do
        waits <- storedWaits store
        contacts <- identityStoreContacts store
        pure [ (c, w) | w <- waits, Just c <- [contactOf contacts w], not (storedAccepted c) ]

contactOf :: [StoredContact] -> Wait -> Maybe StoredContact
contactOf contacts w = find (matches . scFingerprint) contacts
  where
    matches (Fingerprint fp) = BS.take rowKeyLen fp == wKey w

------------------------------------------------------------------------
-- Decisions
------------------------------------------------------------------------

data RowState = RowGone | RowPending | RowAccepted
    deriving stock (Eq, Show)

data WaitFacts = WaitFacts
    { wfNow       :: !Word32  -- ^ Unix minutes
    , wfUntil     :: !Word32
    , wfRow       :: !RowState
    , wfLocked    :: !Bool
    , wfOffline   :: !Bool
    , wfSession   :: !Bool    -- ^ a session with them is open
    , wfDelivered :: !Word8
    } deriving stock (Eq, Show)

data Ending = Succeeded | Removed | Expired | GaveUp
    deriving stock (Eq, Show)

data WaitCourse = WaitEnd !Ending | WaitHold | WaitDial
    deriving stock (Eq, Show)

-- | A request that reached them is repeated this often, in case our copy of
-- their answer was lost; more would nag someone who said no.
maxDeliveries :: Word8
maxDeliveries = 3

waitCourse :: WaitFacts -> WaitCourse
waitCourse f = case [ c | (c, True) <- rules ] of
    (c : _) -> c
    [] -> WaitDial
  where
    rules =
        [ (WaitHold, wfLocked f)
        , (WaitEnd Removed, wfRow f == RowGone)
        , (WaitEnd Succeeded, wfRow f == RowAccepted)
        , (WaitEnd Expired, wfNow f > wfUntil f + cardClockToleranceMinutes)
        , (WaitHold, wfSession f || wfOffline f)
        , (WaitEnd GaveUp, wfDelivered f >= maxDeliveries)
        ]

-- | After repeat number @n@ (from 0).
waitDelayUs :: WaitTimes -> Int -> Word8 -> Word64
waitDelayUs t = retryDelayUs keep
  where
    keep = KeepTimes 0 0 0 (wtRetry t) (wtRetryMax t) 0 0

waitLine :: String -> Bool -> String
waitLine name late = "Waiting for " ++ name ++ " to be online"
    ++ (if late then "; the invitation may have been used already" else "")

------------------------------------------------------------------------
-- The thread
------------------------------------------------------------------------

data Attempt = Attempt
    { atNext  :: !Word64
    , atTries :: !Int
    , atBusy  :: !Bool
    , atStart :: !Word64
    , atSaid  :: !String
    }

data Waiter = Waiter
    { wrTimes   :: !WaitTimes
    , wrConfig  :: !AppConfig
    , wrActions :: !WaitActions
    , wrTable   :: !(IORef (Map.Map ByteString Attempt))
    }

-- | One thread for the run: without an open store it does nothing.
startWaiter :: WaitTimes -> AppConfig -> WaitActions -> IO ThreadId
startWaiter times cfg actions = do
    table <- newIORef Map.empty
    let w = Waiter times cfg actions table
    forkIO $ forever $ do
        tick w `catch` \(_ :: SomeException) -> logEvent cfg "card.wait.failed" []
        threadDelay (fromIntegral (wtTick times))

nowUs :: IO Word64
nowUs = (`div` 1000) <$> getMonotonicTimeNSec

tick :: Waiter -> IO ()
tick w = readIORef (cfgIdentityStore (wrConfig w)) >>= \case
    Nothing -> writeIORef (wrTable w) Map.empty
    Just store -> do
        waits <- storedWaits store
        contacts <- identityStoreContacts store
        forM_ waits $ \wait -> follow w store (contactOf contacts wait) wait

factsOf :: Waiter -> Maybe StoredContact -> Wait -> IO WaitFacts
factsOf w contact wait = do
    let cfg = wrConfig w
        row = maybe RowGone (\c -> if storedAccepted c then RowAccepted else RowPending) contact
    now <- currentCardMinute
    live <- maybe (pure False) (sessionOpen cfg . scFingerprint) contact
    WaitFacts now (wUntil wait) row
        <$> readIORef (cfgLocked cfg) <*> readIORef (cfgOffline cfg)
        <*> pure live <*> pure (wDelivered wait)

sessionOpen :: AppConfig -> Fingerprint -> IO Bool
sessionOpen cfg (Fingerprint fp) = do
    peers <- readIORef (cfgSessionPeers cfg)
    sessions <- readIORef (cfgSessions cfg)
    let theirs = Map.elems (Map.intersection sessions (Map.filter (== fp) peers))
    states <- mapM (readIORef . siStatus) theirs
    pure (Online `elem` states)

follow :: Waiter -> IdentityStore -> Maybe StoredContact -> Wait -> IO ()
follow w store contact wait = do
    facts <- factsOf w contact wait
    case waitCourse facts of
        WaitHold -> pure ()
        WaitEnd why -> finish w store contact wait why
        WaitDial -> mapM_ (dialWhenDue w store wait) contact

finish :: Waiter -> IdentityStore -> Maybe StoredContact -> Wait -> Ending -> IO ()
finish w store contact wait why = do
    changeWaits store (dropRow (wKey wait))
    changeTable w (Map.delete (wKey wait))
    name <- maybe (pure "them") (nameOf (wrConfig w)) contact
    case why of
        Expired -> waSay (wrActions w) ("The invitation from " ++ name ++ " has expired: ask for a new one")
        GaveUp -> waSay (wrActions w) (name ++ " has not accepted yet: connect again when you like")
        _ -> pure ()

nameOf :: AppConfig -> StoredContact -> IO String
nameOf cfg c = (`contactShownName` scFingerprint c) <$> readIORef (cfgContacts cfg)

dialWhenDue :: Waiter -> IdentityStore -> Wait -> StoredContact -> IO ()
dialWhenDue w store wait c = do
    now <- nowUs
    table <- readIORef (wrTable w)
    case Map.lookup (wKey wait) table of
        Nothing -> changeTable w
            (Map.insert (wKey wait) (Attempt (now + wtFirst (wrTimes w)) 0 False now ""))
        Just a -> do
            sayLine w wait c a now
            when (now >= atNext a && not (atBusy a)) $ do
                update w (wKey wait) (\x -> x { atBusy = True })
                logEvent (wrConfig w) "card.wait.dial" []
                void $ forkIO (waDial (wrActions w) (scFingerprint c) `finally` dialled w store wait c)

update :: Waiter -> ByteString -> (Attempt -> Attempt) -> IO ()
update w k f = changeTable w (Map.adjust f k)

-- | Atomic: the waiting thread and the dials change the table side by side, and
-- a lost change would leave an attempt busy for ever.
changeTable :: Waiter -> (Map.Map ByteString Attempt -> Map.Map ByteString Attempt) -> IO ()
changeTable w f = atomicModifyIORef' (wrTable w) (\m -> (f m, ()))

sayLine :: Waiter -> Wait -> StoredContact -> Attempt -> Word64 -> IO ()
sayLine w wait c a now = do
    name <- nameOf (wrConfig w) c
    let line = waitLine name (now >= atStart a + wtHint (wrTimes w) && wDelivered wait == 0)
    when (line /= atSaid a) $ do
        update w (wKey wait) (\x -> x { atSaid = line })
        waSay (wrActions w) line

dialled :: Waiter -> IdentityStore -> Wait -> StoredContact -> IO ()
dialled w store wait c = do
    reached <- sessionOpen (wrConfig w) (scFingerprint c)
    when reached $ changeWaits store (map (count (wKey wait)))
    now <- nowUs
    byte <- BS.head <$> randomBytes 1
    let pause a | reached || wDelivered wait > 0 = wtAgain (wrTimes w)
                | otherwise = waitDelayUs (wrTimes w) (atTries a) byte
    update w (wKey wait) $ \a -> a { atBusy = False, atTries = atTries a + 1, atNext = now + pause a }
  where
    count k row = case decodeWait row of
        Just r | wKey r == k -> encodeWait r { wDelivered = wDelivered r + 1 }
        _ -> row
