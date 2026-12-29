-- SPDX-License-Identifier: Apache-2.0
-- | Helping others connect, in the running app: every few seconds the facts
-- are read, "UmbraVox.App.HelpRules" decides and this acts.  One 'Helper' for
-- the app's life; a check uses a short-lived one of its own, so that no
-- stranger's bytes are read by the app.  Checks and listing run beside the
-- tick, one at a time.
module UmbraVox.App.Helping
    ( HelpingEnv(..)
    , HelpingHooks(..)
    , Helping
    , defaultHelpingEnv
    , newHelping
    , startHelping
    , helpingTick
    , helpingControl
    , helpingIdle
    , helpingChildState
    ) where

import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, tryReadMVar, withMVar)
import Control.Exception (SomeException, bracket, catch, finally, mask_)
import Control.Monad (forever, mfilter, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word16, Word64)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.HelpRules
    ( Action(..), Facts(..), HelpAnswer(..), HelpNet(..), HelpState(..), NetKey(..), Progress(..), checkingRelays
    , dayOf, decide, emptyHelpState, helpingWanted, listingRelays, netOf, noteAddress, noteAsked, noteTried
    , noteUse, noteWorks, portFor )
import UmbraVox.App.HelperProcess
    ( Helper, HelperEnv, HelperState(..), defaultHelperEnv, helperState, newHelper, noteHelperKey, startHelper
    , stopHelper )
import UmbraVox.App.NetworkId (readNetworkFacts)
import UmbraVox.App.OwnRelay (ownRelayKeys)
import UmbraVox.App.OwnRelayRules (addressText)
import UmbraVox.App.RelayPick (KnownRelay(..))
import UmbraVox.App.Relays (publicAddressOf, settingsRelayKeys, usableRelays)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Types (ContactStatus(..), SessionInfo(..))
import UmbraVox.Crypto.Random (randomBytes)
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Identity.Bootstrap (AddressClass(..), Entry(..), classifyHost)
import UmbraVox.Identity.Pin (InvRelay(..))
import UmbraVox.Identity.RelayCode (signedRelayCode)
import UmbraVox.Identity.Store
    ( IdentityStore, StoredContact(..), identityStoreChangeHelp, identityStoreContacts, identityStoreHelp
    , identityStoreRelays )
import UmbraVox.Network.BootstrapPeers (systemResolver)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Client (RelayError, relayReach)
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry, RelayEntry(..))
import UmbraVox.Network.LiveRelay.Server (homeRelayLimits)
import UmbraVox.Runtime.HelperFrames (HelperSettings(..))

-- | The computer, time and chance.
data HelpingEnv = HelpingEnv
    { enHelper  :: HelperEnv
    , enNow     :: IO Word64   -- ^ POSIX seconds
    , enClock   :: IO Double   -- ^ monotonic seconds
    , enRandom  :: IO Double   -- ^ 0 to 1
    , enNetwork :: IO (Maybe ByteString)
    , enProxy   :: IO Bool     -- ^ the app has no proxy setting yet
    , enRelays  :: AppConfig -> IO [RelayEntry]  -- ^ the relays in use
    , enReach   :: RelayEntry -> (ByteString, ByteString) -> Bool -> Word16
                -> IO (Either RelayError (Maybe ByteString))
    , enCheckUs :: Int         -- ^ most one check may take
    }

data HelpingHooks = HelpingHooks
    { hkActivity :: IO Int  -- ^ changes whenever the user types or chooses
    , hkAsk      :: (HelpAnswer -> IO ()) -> IO Bool
      -- ^ show the question; 'False' when the screen is not free
    }

data Running = Running !ByteString !Word16 deriving stock Eq

data Mem = Mem
    { mmState       :: !HelpState  -- ^ as last read, for while locked
    , mmRelays      :: ![KnownRelay]  -- ^ where to be listed, likewise
    , mmChecks      :: ![HelperEntry]  -- ^ given to the child at its next start
    , mmRunning     :: !(Maybe Running)
    , mmByHand      :: !Bool
    , mmActivity    :: !(Int, Double)  -- ^ the last value and when it changed
    , mmListed      :: !(Maybe Double)
    , mmUnreachable :: !Bool
    , mmNet         :: !(Maybe ByteString)
    , mmBegun       :: !Bool  -- ^ it has run: the wait after the app's start is over
    }

data Helping = Helping
    { hgConfig     :: !AppConfig
    , hgEnv        :: !HelpingEnv
    , hgHooks      :: !HelpingHooks
    , hgHelper     :: !Helper
    , hgMem        :: !(IORef Mem)
    , hgLock       :: !(MVar ())  -- ^ a tick, an answer and an end take turns
    , hgJob        :: !(IORef (Maybe (ThreadId, MVar ())))
    , hgBorn       :: !Double
    , hgStartAfter :: !Double
    }

defaultHelpingEnv :: HelpingEnv
defaultHelpingEnv = HelpingEnv defaultHelperEnv (floor <$> getPOSIXTime) getMonotonicTime chance
    readNetworkFacts (pure False) usableRelays relayReach (60 * 1000000)
  where
    chance = BS.foldl' (\a b -> (a + fromIntegral b) / 256) 0 <$> randomBytes 4

-- | Also puts 'helpingControl' into the configuration.
newHelping :: HelpingEnv -> HelpingHooks -> AppConfig -> IO Helping
newHelping env hooks cfg = do
    born <- enClock env
    r <- enRandom env
    helper <- newHelper (enHelper env)
    mem <- newIORef (Mem emptyHelpState [] [] Nothing False (-1, born) Nothing False Nothing False)
    h <- Helping cfg env hooks helper mem <$> newMVar () <*> newIORef Nothing
        <*> pure born <*> pure (600 + r * 3000)  -- 10 to 60 minutes
    writeIORef (cfgHelp cfg) (Just (helpingControl h))
    pure h

startHelping :: HelpingEnv -> HelpingHooks -> AppConfig -> IO ThreadId
startHelping env hooks cfg = do
    h <- newHelping env hooks cfg
    forkIO $ forever $ do
        helpingTick h `catch` \(_ :: SomeException) -> logEvent cfg "helper.tick.failed" []
        threadDelay 5000000

helpingControl :: Helping -> HelpControl
helpingControl h = HelpControl (endNow h) (view h) (answer h) (entryCode h)

-- | Whether no check or listing is under way (tests).
helpingIdle :: Helping -> IO Bool
helpingIdle h = readIORef (hgJob h) >>= maybe (pure True) (fmap isJust . tryReadMVar . snd)

helpingChildState :: Helping -> IO HelperState
helpingChildState = helperState . hgHelper

modifyMem :: Helping -> (Mem -> Mem) -> IO ()
modifyMem h f = atomicModifyIORef' (hgMem h) (\m -> (f m, ()))

------------------------------------------------------------------------
-- The store
------------------------------------------------------------------------

openStore :: Helping -> IO (Maybe IdentityStore)
openStore h = do
    locked <- readIORef (cfgLocked (hgConfig h))
    if locked then pure Nothing else readIORef (cfgIdentityStore (hgConfig h))

-- | Apply and save; 'False' without an open store or when the write fails.
change :: Helping -> (HelpState -> HelpState) -> IO Bool
change h f = openStore h >>= \case
    Nothing -> pure False
    Just store -> do
        old <- identityStoreHelp store
        if f old == old then pure True else
            identityStoreChangeHelp store f >>= \case
                Left e -> logEvent (hgConfig h) "helper.state.not_saved" [("reason", show e)] >> pure False
                Right () -> do
                    modifyMem h (\m -> m { mmState = f old })
                    pure True

-- | The state now: from the open store, the cache while locked, else empty.
-- Stored relay keys count as the app's own from here on.
refresh :: Helping -> IO HelpState
refresh h = do
    locked <- readIORef (cfgLocked (hgConfig h))
    if locked then mmState <$> readIORef (hgMem h) else openStore h >>= \case
        Nothing -> pure emptyHelpState
        Just store -> do
            now <- enNow (hgEnv h)
            chatted <- chatConnected (hgConfig h)
            salt <- randomBytes 32
            _ <- change h (salted salt . noteUse now chatted)
            state <- identityStoreHelp store
            mapM_ noteHelperKey [ nkSecret k | Just k <- map hnWorks (hpNets state) ]
            (relays, checks) <- relaysFor (hgConfig h) store
            modifyMem h (\m -> m { mmState = state, mmRelays = relays, mmChecks = checks })
            pure state
  where
    salted salt s = if BS.null (hpSalt s) then s { hpSalt = salt } else s

chatConnected :: AppConfig -> IO Bool
chatConnected cfg = readIORef (cfgSessions cfg) >>= fmap or . mapM online . Map.elems
  where
    online si = case siTransport si of
        Nothing -> pure False
        Just _ -> (== Online) <$> readIORef (siStatus si)

-- | The relays to be listed at, and those the helper may check.
relaysFor :: AppConfig -> IdentityStore -> IO ([KnownRelay], [HelperEntry])
relaysFor cfg store = do
    relays <- identityStoreRelays store
    contacts <- identityStoreContacts store
    present <- concat . Map.elems <$> readIORef (cfgContactRelays cfg)
    chosen <- settingsRelayKeys cfg
    own <- ownRelayKeys
    let never = own ++ chosen
        avoid = map irKey (concatMap scRelays contacts) ++ map reKey present
    pure (listingRelays never avoid relays, checkingRelays (never ++ avoid) relays)

-- | Ready to dial; a name is looked up only now.
dialable :: AppConfig -> KnownRelay -> IO [RelayEntry]
dialable cfg k = do
    let host = krHost k
    found <- if classifyHost host == Just NamedHost
        then publicAddressOf systemResolver cfg host
        else pure (Just host)
    pure [ RelayEntry a (fromIntegral (krPort k)) (krKey k) | Just a <- [found] ]

------------------------------------------------------------------------
-- The tick
------------------------------------------------------------------------

networkTag :: Helping -> ByteString -> IO (Maybe ByteString)
networkTag h salt = do
    found <- mfilter (const (not (BS.null salt))) <$> enNetwork (hgEnv h)
    mapM (\found' -> HKDFFFI.hkdfSHA256 salt found' info 32) found
  where
    info = BS.pack (map (fromIntegral . fromEnum) "UmbraVOX_HelpNetwork_v1")

facts :: Helping -> HelpState -> IO Facts
facts h state = do
    let env = hgEnv h
        cfg = hgConfig h
    now <- enNow env
    clock <- enClock env
    typed <- hkActivity (hgHooks h)
    modifyMem h (\m -> if fst (mmActivity m) == typed then m else m { mmActivity = (typed, clock) })
    tag <- networkTag h (hpSalt state)
    modifyMem h (\m -> m { mmNet = tag })
    mem <- readIORef (hgMem h)
    Facts now (clock - hgBorn h) (clock - snd (mmActivity mem))
        (if mmBegun mem then 0 else hgStartAfter h) (mmByHand mem)
        <$> readIORef (cfgLocked cfg) <*> readIORef (cfgOffline cfg) <*> enProxy env
        <*> readIORef (cfgRelayOnly cfg) <*> pure tag

helpingTick :: Helping -> IO ()
helpingTick h = withMVar (hgLock h) $ \_ -> do
    state <- refresh h
    seen <- facts h state
    act h seen (decide state seen)

act :: Helping -> Facts -> Action -> IO ()
act h seen = \case
    Stop -> stopChild h
    SwitchOff -> void (setTo h HelpOff)
    Check -> stopChild h >> mapM_ (startJob h . checkJob h) (faNet seen)
    Ask -> do
        stopChild h
        shown <- hkAsk (hgHooks h) (void . answer h)
        when shown $ void (change h (noteAsked (faNow seen)))
    Start key -> mapM_ (\tag -> keepRunning h tag key) (faNet seen)

stopChild :: Helping -> IO ()
stopChild h = do
    running <- mmRunning <$> readIORef (hgMem h)
    when (isJust running) $ do
        stopHelper (hgHelper h)
        modifyMem h (\m -> m { mmRunning = Nothing, mmListed = Nothing })

keepRunning :: Helping -> ByteString -> NetKey -> IO ()
keepRunning h tag key = do
    let wanted = Running (nkSecret key) (nkPort key)
    running <- mmRunning <$> readIORef (hgMem h)
    if running == Just wanted then maybeList h tag key else do
        noteHelperKey (nkSecret key)
        -- A changed list alone restarts nothing: it is taken at the next start.
        checks <- mmChecks <$> readIORef (hgMem h)
        startHelper (hgHelper h) (HelperSettings (nkSecret key) (nkPort key) homeRelayLimits checks)
        modifyMem h (\m -> m { mmRunning = Just wanted, mmByHand = False, mmBegun = True, mmListed = Nothing
                             , mmUnreachable = False })
        now <- enNow (hgEnv h)
        void (change h (noteAddress tag now (nkAddress key)))  -- marks the network used

-- | Every 30 minutes while the child listens.  Code mode asks only to learn
-- the address and is never listed.
maybeList :: Helping -> ByteString -> NetKey -> IO ()
maybeList h tag key = do
    state <- helperState (hgHelper h)
    clock <- enClock (hgEnv h)
    mem <- readIORef (hgMem h)
    idle <- helpingIdle h
    let listening = case state of
            HelperRunning _ -> True
            _ -> False
        fresh = maybe False (\at -> clock - at < 1800) (mmListed mem)
    when (listening && not fresh && idle && not (null (mmRelays mem))) $ do
        modifyMem h (\m -> m { mmListed = Just clock })
        let listMe = hpAnswer (mmState mem) == HelpEveryone
        startJob h (listJob h tag key listMe (mmRelays mem))

------------------------------------------------------------------------
-- Jobs
------------------------------------------------------------------------

startJob :: Helping -> IO () -> IO ()
startJob h job = helpingIdle h >>= \idle -> when idle $ do
    done <- newEmptyMVar
    thread <- mask_ $ forkIOWithUnmask $ \unmask ->
        unmask (job `catch` \(_ :: SomeException) -> logEvent (hgConfig h) "helper.job.failed" [])
            `finally` putMVar done ()
    writeIORef (hgJob h) (Just (thread, done))

killJob :: Helping -> IO ()
killJob h = do
    job <- readIORef (hgJob h)
    mapM_ (\(thread, done) -> killThread thread >> readMVar done) job
    writeIORef (hgJob h) Nothing

keysOf :: ByteString -> IO (Maybe (ByteString, ByteString))
keysOf secret = fmap (\i -> (niSecret i, niPublic i)) <$> mkNodeIdentity secret

-- | Whether this computer can be reached here: a throwaway key on a helper
-- of its own, not listed.  A failure is silent.
checkJob :: Helping -> ByteString -> IO ()
checkJob h tag = do
    relays <- enRelays (hgEnv h) (hgConfig h)
    mapM_ (checkThrough h tag) (listToMaybe relays)

checkThrough :: Helping -> ByteString -> RelayEntry -> IO ()
checkThrough h tag entry = do
    port <- portFor <$> enRandom (hgEnv h)
    found <- timeout (enCheckUs (hgEnv h)) (probe h entry port)
    now <- enNow (hgEnv h)
    salt <- hpSalt . mmState <$> readIORef (hgMem h)
    same <- (== Just tag) <$> networkTag h salt
    when same $ maybe (failed now) (worked now port) (maybe Nothing id found)
  where
    failed now = do
        _ <- change h (noteTried tag now)
        modifyMem h (\m -> m { mmByHand = False })
    worked now port address = do
        secret <- randomBytes 32
        saved <- change h (noteWorks tag now (NetKey secret port address))
        when saved $ noteHelperKey secret

probe :: Helping -> RelayEntry -> Word16 -> IO (Maybe ByteString)
probe h entry port = do
    secret <- randomBytes 32
    keysOf secret >>= \case
        Nothing -> pure Nothing
        Just keys -> bracket (newHelper (enHelper (hgEnv h))) stopHelper $ \temporary -> do
            startHelper temporary (HelperSettings secret port homeRelayLimits [])
            up <- listens temporary
            if not up then pure Nothing else
                either (const Nothing) id <$> enReach (hgEnv h) entry keys False port
  where
    listens temporary = helperState temporary >>= \case
        HelperRunning _ -> pure True
        HelperStarting -> threadDelay 100000 >> listens temporary
        _ -> pure False

listJob :: Helping -> ByteString -> NetKey -> Bool -> [KnownRelay] -> IO ()
listJob h tag key listMe known = keysOf (nkSecret key) >>= mapM_ (\keys -> do
    relays <- concat <$> mapM (dialable (hgConfig h)) known
    answers <- mapM (\entry -> enReach (hgEnv h) entry keys listMe (nkPort key)) relays
    let found = [ a | Right (Just a) <- answers ]
        refused = [ () | Right Nothing <- answers ]
    modifyMem h (\m -> m { mmUnreachable = null found && not (null refused) })
    now <- enNow (hgEnv h)
    mapM_ (\address -> unless (address == nkAddress key) (void (change h (noteAddress tag now address))))
        (listToMaybe found))

------------------------------------------------------------------------
-- What the user does
------------------------------------------------------------------------

-- | End the helper and any job, and forget what was read: the next tick
-- starts from the store again.
endNow :: Helping -> IO ()
endNow h = withMVar (hgLock h) $ \_ -> do
    killJob h
    stopHelper (hgHelper h)
    modifyMem h (\m -> m { mmState = emptyHelpState, mmRelays = [], mmChecks = [], mmRunning = Nothing, mmByHand = False
                         , mmListed = Nothing, mmUnreachable = False })

answer :: Helping -> HelpAnswer -> IO Bool
answer h new = withMVar (hgLock h) $ \_ -> setTo h new

-- | Under 'hgLock'.
setTo :: Helping -> HelpAnswer -> IO Bool
setTo h new = do
    saved <- change h (\s -> s { hpAnswer = new })
    when saved $ do
        killJob h
        stopChild h
        modifyMem h (\m -> m { mmByHand = new /= HelpOff, mmUnreachable = False })
    pure saved

stateNow :: Helping -> IO HelpState
stateNow h = openStore h >>= maybe (mmState <$> readIORef (hgMem h)) identityStoreHelp

view :: Helping -> IO (HelpAnswer, Progress)
view h = do
    state <- stateNow h
    child <- helperState (hgHelper h)
    mem <- readIORef (hgMem h)
    offline <- readIORef (cfgOffline (hgConfig h))
    now <- enNow (hgEnv h)
    let net = mmNet mem >>= (`netOf` state)
        unreachable = mmUnreachable mem || maybe False (triedToday now) net
        progress
            | not (helpingWanted state) || offline = ProgressOff
            | unreachable = Unreachable
            | otherwise = childProgress child
    pure (hpAnswer state, progress)
  where
    triedToday now n = hnWorks n == Nothing && hnTried n == dayOf now

childProgress :: HelperState -> Progress
childProgress = \case
    HelperRunning n -> On n
    HelperOff _ -> Stopped
    HelperPortBusy -> PortBusy
    _ -> Starting

entryCode :: Helping -> IO (Maybe String)
entryCode h = do
    state <- stateNow h
    mem <- readIORef (hgMem h)
    let key = mfilter (const (hpAnswer state == HelpCode)) (mmNet mem >>= (`netOf` state) >>= hnWorks)
    maybe (pure Nothing) codeFor key
  where
    codeFor k = keysOf (nkSecret k) >>= \case
        Nothing -> pure Nothing
        Just (secret, public) -> do
            now <- enNow (hgEnv h)
            signedRelayCode (Entry (addressText (nkAddress k)) (nkPort k) public "") secret now
