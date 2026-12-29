-- SPDX-License-Identifier: Apache-2.0
-- | The client's lookups for a connect (N3, D22-10, D22-37): a contact's
-- presence record or a card's reach record, with the cache of
-- "UmbraVox.Network.LookupCache" in front.  Nothing is looked up offline,
-- locked, in relay-only or without a leg (discovery off), and what a
-- lookup finds is kept or used only while no lock and no clear happened.
module UmbraVox.TUI.RuntimeLookup
    ( cachedLookup
    , dropLookup
    , cardLookupKey
    , lookupContactHints
    , LookupAnswer(..)
    , NotAsked(..)
    , answeredHints
    , notAskedText
    , lookupCardHints
    , startBackgroundDecoys
    , lookupAvailable
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, void, when)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.IORef (atomicModifyIORef', readIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)

import UmbraVox.Network.ProxyState (allowProxy)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (epochCurrent, networkEpoch)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (ContactCard(..))
import UmbraVox.Identity.Pin (Fingerprint(..), deriveInvitationCapability)
import UmbraVox.Identity.Store (StoredContact(..), identityStoreIdentity)
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.DHT (DHTState(..), PresenceError(..), resolvePresenceAll)
import UmbraVox.Network.DHT.Decoy
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Stem (StemState(..))
import UmbraVox.Network.DHT.StemCheck (checksStopped)
import UmbraVox.Network.DHT.Service (DHTService(..))
import UmbraVox.Network.DHT.Transport (dhtSendRPC)
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.Network.LookupCache
import UmbraVox.Network.PresenceHint (PresenceHint(..), decodeHints)
import UmbraVox.Network.PresenceSync (ContactSlot(..), resolveContactPresenceUntil)
import UmbraVox.TUI.Types

-- | Bound on one leg of a lookup: a stalled DHT must not hold the dial.
lookupBoundUs :: Int
lookupBoundUs = 10 * 1000000

monotonicSeconds :: IO Word64
monotonicSeconds = (`div` 1000000000) <$> getMonotonicTimeNSec

cachedLookup :: AppConfig -> LookupKey -> IO (Maybe [PresenceHint])
cachedLookup cfg key = do
    now <- monotonicSeconds
    cachedHints (cfgLookupCache cfg) now key

dropLookup :: AppConfig -> LookupKey -> IO ()
dropLookup cfg = dropCached (cfgLookupCache cfg)

cardLookupKey :: ContactCard -> LookupKey
cardLookupKey card = CardLookup (ccToken card) (ccEd25519Public card)

lookupAllowed :: AppConfig -> IO Bool
lookupAllowed cfg = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    mode <- currentReachMode cfg
    pure (not offline && not locked && mode /= Penumbra)

-- | Whether a contact could be looked up now.
lookupAvailable :: AppState -> IO Bool
lookupAvailable st = do
    let cfg = asConfig st
    allowed <- lookupAllowed cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    pure (allowed && not (null mSvc && null mTarget) && not (null mStore))

-- | Why nothing was asked of the DHT.
data NotAsked
    = AskedRecently    -- ^ the key was looked up less than a minute ago
    | TooManyLookups   -- ^ the bound on lookups is used up
    deriving stock (Eq, Show)

-- | What a lookup that may be made came to.
data LookupAnswer
    = Answered [PresenceHint]
    | NotLooked NotAsked
    deriving stock (Eq, Show)

answeredHints :: Maybe LookupAnswer -> [PresenceHint]
answeredHints (Just (Answered hs)) = hs
answeredHints _ = []

notAskedText :: NotAsked -> String
notAskedText AskedRecently = "looked up less than a minute ago, try again in a minute"
notAskedText TooManyLookups = "too many lookups just now, try again in a few minutes"

-- | What one lookup found.
data Run = Found [PresenceHint] Word64 | FoundNothing | Bounded

-- | One claimed lookup of @key@: what @run@ found, kept in the cache.
-- No hints when it found nothing or a lock came in between.
cachedRun :: AppConfig -> LookupKey -> ByteString -> IO Run -> IO LookupAnswer
cachedRun cfg key owner run = do
    g <- networkEpoch cfg
    now <- monotonicSeconds
    claimed <- claimLookup (cfgLookupCache cfg) now key owner
    case claimed of
        Nothing -> pure (NotLooked AskedRecently)
        Just ticket -> do
            r <- try run
            current <- epochCurrent cfg g
            case r of
                Left (_ :: SomeException) -> pure (Answered [])
                Right Bounded -> pure (NotLooked TooManyLookups)
                Right (Found hints expiry) | current -> do
                    posix <- floor <$> getPOSIXTime :: IO Word64
                    done <- monotonicSeconds
                    storeLookup (cfgLookupCache cfg) done ticket
                        (if expiry > posix then expiry - posix else 0) hints
                    pure (Answered hints)
                Right _ -> pure (Answered [])

-- | A contact's presence, on the enabled legs.  'Nothing' when no lookup
-- may be made (no DHT node and no rendezvous target, or a setting).
--
-- The slot is the capability WE granted this contact
-- ('deriveInvitationCapability' from our Ed25519 seed and their full
-- fingerprint), not the contact's stored capability: the stored one is the
-- slot they granted us, which is where we publish our own presence.
lookupContactHints :: AppState -> Fingerprint -> StoredContact -> IO (Maybe LookupAnswer)
lookupContactHints st fp@(Fingerprint fpBytes) c = do
    let cfg = asConfig st
    allowed <- lookupAllowed cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    mTarget <- readIORef (cfgRendezvousTarget cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Just store | allowed, not (null mSvc && null mTarget) -> do
            answer <- cachedRun cfg (ContactLookup fpBytes) fpBytes $ do
                secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
                cap <- deriveInvitationCapability secret fp
                let slot = ContactSlot { csOwner = scEd25519Public c, csCapability = cap }
                fromDHT <- maybe (pure FoundNothing) (\dsv -> decoyedResolve cfg dsv (csOwner slot) cap) mSvc
                case fromDHT of
                    Found hs expiry -> pure (Found hs expiry)
                    other -> do
                        limit <- allowProxy lookupBoundUs
                        fromService <- timeout limit $
                            resolveContactPresenceUntil Nothing Nothing mTarget slot
                        pure (maybe other (uncurry Found) (maybe Nothing id fromService))
            let hints = answeredHints (Just answer)
            let relays = [ e | ViaRelay e <- hints ]
            if null relays then pure ()
                else atomicModifyIORef' (cfgContactRelays cfg) (\m -> (Map.insert fpBytes relays m, ()))
            pure (Just answer)
        _ -> pure Nothing

-- | The owner's published address for a card, looked up under the card's
-- slot on the DHT node the user runs.  'Nothing' when no lookup may be
-- made (no DHT node: Internet discovery off, or a setting).
lookupCardHints :: AppState -> ContactCard -> Fingerprint -> IO (Maybe LookupAnswer)
lookupCardHints st card (Fingerprint fpBytes) = do
    let cfg = asConfig st
    allowed <- lookupAllowed cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    case mSvc of
        Just dsv | allowed -> do
            answer <- cachedRun cfg (cardLookupKey card) fpBytes $ do
                mCap <- cardReachCapability (ccToken card) (ccX25519Public card)
                case mCap of
                    Nothing -> pure FoundNothing
                    Just cap -> decoyedResolve cfg dsv (ccEd25519Public card) cap
            logEvent cfg "connect.card.reach" [("found", show (length (answeredHints (Just answer))))]
            pure (Just answer)
        _ -> pure Nothing

-- | The DHT lookup of one slot with its decoys (D22-09).  'Bounded' when the
-- bound on bundles ('takeBundle') is used up: then nothing at all is asked,
-- never the real key alone.
decoyedResolve :: AppConfig -> DHTService -> ByteString -> ByteString -> IO Run
decoyedResolve cfg dsv owner cap = do
    env <- decoyEnv cfg dsv
    now <- monotonicSeconds
    room <- takeBundle (cfgLookupCache cfg) now 0
    if not room then pure Bounded else do
        result <- newEmptyMVar
        posix <- floor <$> getPOSIXTime :: IO Word64
        let send = gatedSend env dsv
            real = resolvePresenceAll (dsvState dsv) owner cap posix send (void . tryPutMVar result)
                `finally` tryPutMVar result (Left PresenceNotFound)
        runBundle env (decoyLookup dsv send) (Just real)
        limit <- allowProxy (lookupBoundUs + 2 * maxStartGapUs)
        r <- timeout limit (takeMVar result)
        pure $ case r of
            Just (Right (payload, expiry)) -> maybe FoundNothing (`Found` expiry) (decodeHints payload)
            _ -> FoundNothing

-- | A lookup of a random key, its result dropped.
decoyLookup :: DHTService -> SendRPC -> ByteString -> ByteString -> IO ()
decoyLookup dsv send owner cap = do
    now <- floor <$> getPOSIXTime :: IO Word64
    resolvePresenceAll (dsvState dsv) owner cap now send (\_ -> pure ())

-- | Sends only while lookups may be made: the service that was running
-- still is, no lock since, and no setting forbids it.
gatedSend :: DecoyEnv -> DHTService -> SendRPC
gatedSend env dsv node msg = do
    running <- deRunning env
    if running then dhtSendRPC (dsvTransport dsv) node msg else pure Nothing

decoyEnv :: AppConfig -> DHTService -> IO DecoyEnv
decoyEnv cfg dsv = do
    g <- networkEpoch cfg
    pure DecoyEnv
        { deRandom = randomBytes
        , deSleep = threadDelay
        , deRunning = do
            stopped <- checksStopped (ssChecks (dhStem (dsvState dsv)))
            current <- epochCurrent cfg g
            allowed <- lookupAllowed cfg
            pure (not stopped && current && allowed)
        , deFork = void . forkIO }

-- | While this DHT service runs, bundles of random lookups at random times
-- ('backgroundDelayUs'), so a bundle does not by itself show that the user
-- is connecting.  They leave half the bound to the user's own lookups.
startBackgroundDecoys :: AppConfig -> IO ()
startBackgroundDecoys cfg = do
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    forM_ mSvc $ \dsv -> do
        env <- decoyEnv cfg dsv
        forkIO . backgroundLoop env $ do
            now <- monotonicSeconds
            room <- takeBundle (cfgLookupCache cfg) now (maxBundlesPerWindow `div` 2)
            when room $ runBundle env (decoyLookup dsv (gatedSend env dsv)) Nothing
