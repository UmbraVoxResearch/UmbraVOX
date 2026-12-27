-- SPDX-License-Identifier: Apache-2.0
-- | The lookup cache and the route order (N3, D22-10, D22-37): known
-- addresses (cached, then stored), a lookup only when none connected, then
-- relays.  The cache is tested on a clock the test gives; the order over
-- real connections, with a DHT node that knows no other, so that a lookup
-- shows as one cache entry and finds nothing.
module Test.Network.RouteOrder (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, catch, finally)
import Control.Monad (forever)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import GHC.Clock (getMonotonicTimeNSec)

import Test.TUI.Sim.Util (mkTestState, withPlaceholderRelay)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Shutdown (shutdownNetworking)
import UmbraVox.App.Startup (addPersistentContact, removePersistentContact)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..), createIdentityStore)
import UmbraVox.Network.DHT.Service (defaultDHTServiceConfig)
import UmbraVox.Network.Discovery (startDHTWith, stopDHT)
import UmbraVox.Network.LookupCache
import UmbraVox.Network.PresenceHint (PresenceHint(..))
import UmbraVox.Network.Transport (accept, closeListener, listenOn)
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.ContactCard (contactCardURIFor)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, startListenerIfNeeded)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    results <- sequence
        [ testFloorAndLifetime, testLateStore, testBound
        , testKnownFirst, testLookupAfterDead, testCachedHint, testNoLookup, testForgotten
        , testRetryText, testCardRetryText, testKnownPassBounded ]
    pure (and results)

hint :: Int -> PresenceHint
hint port = DirectHint (InvEndpoint "127.0.0.1" (fromIntegral port))

key :: LookupKey
key = ContactLookup "a"

testFloorAndLifetime :: IO Bool
testFloorAndLifetime = do
    ref <- newIORef emptyLookupCache
    Just t1 <- claimLookup ref 1000 key "a"
    early <- claimLookup ref 1059 key "a"
    a <- assertEq "a second lookup within 60 s is refused" True (null early)
    storeLookup ref 1000 t1 100 [hint 1]
    b <- assertEq "kept for the record's own lifetime" (Just [hint 1], Nothing)
        =<< ((,) <$> cachedHints ref 1099 key <*> cachedHints ref 1100 key)
    Just t2 <- claimLookup ref 2000 key "a"
    storeLookup ref 2000 t2 100000 [hint 2]
    c <- assertEq "and never longer than 3600 s" (Just [hint 2], Nothing)
        =<< ((,) <$> cachedHints ref 5599 key <*> cachedHints ref 5600 key)
    Just t3 <- claimLookup ref 9000 key "a"
    storeLookup ref 9000 t3 100 []
    none <- cachedHints ref 9001 key
    again <- claimLookup ref 9059 key "a"
    later <- claimLookup ref 9060 key "a"
    d <- assertEq "nothing found: nothing kept, asked again after 60 s" (True, True, False)
        (null none, null again, null later)
    pure (a && b && c && d)

testLateStore :: IO Bool
testLateStore = do
    let after :: (IORef LookupCache -> IO ()) -> IO (Maybe [PresenceHint])
        after change = do
            ref <- newIORef emptyLookupCache
            Just t <- claimLookup ref 10 key "owner"
            change ref
            storeLookup ref 11 t 100 [hint 1]
            cachedHints ref 12 key
    a <- assertEq "a late answer after a clear is not kept" Nothing =<< after clearLookupCache
    b <- assertEq "nor after the contact was forgotten" Nothing =<< after (`forgetOwner` "owner")
    c <- assertEq "nor after a failed dial" Nothing =<< after (`dropCached` key)
    ref <- newIORef emptyLookupCache
    Just t <- claimLookup ref 10 key "owner"
    storeLookup ref 10 t 100 [hint 1]
    dropCached ref key
    early <- claimLookup ref 20 key "owner"
    d <- assertEq "a drop forgets the hints and keeps the floor" (Nothing, True)
        =<< ((,) <$> cachedHints ref 20 key <*> pure (null early))
    pure (a && b && c && d)



testBound :: IO Bool
testBound = do
    ref <- newIORef emptyLookupCache
    mapM_ (\i -> claimLookup ref i (ContactLookup (BS.pack [fromIntegral (i `div` 256), fromIntegral i])) "o")
        [1 .. 600 :: Word64]
    assertEq "bounded" maxLookupEntries =<< lookupCacheSize ref

-- Peers --------------------------------------------------------------------

data Peer = Peer { pSt :: AppState, pIk :: IdentityKey, pFp :: Fingerprint }

mkPeer :: String -> IO Peer
mkPeer name = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "route-order"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("route order passphrase " ++ name))
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    mFp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    fp <- maybe (ioError (userError "no fingerprint")) pure mFp
    pure (Peer st ik fp)

contact :: Peer -> Peer -> [InvEndpoint] -> IO ()
contact me p eps = addPersistentContact (asConfig (pSt me)) StoredContact
    { scFingerprint = pFp p, scEd25519Public = ikEd25519Public (pIk p)
    , scX25519Public = ikX25519Public (pIk p), scName = Nothing, scVerified = False
    , scEndpoints = eps, scCapability = BS.empty, scRelays = [], scState = ContactAccepted
    , scCardToken = BS.empty } >>= either (ioError . userError . show) pure

contactKey :: Peer -> LookupKey
contactKey p = let Fingerprint b = pFp p in ContactLookup b

local :: Int -> InvEndpoint
local port = InvEndpoint "127.0.0.1" (fromIntegral port)

withDHT :: Peer -> Int -> IO a -> IO a
withDHT me port act = do
    let dm = cfgDiscoveryManager (asConfig (pSt me))
    startDHTWith dm (defaultDHTServiceConfig port) Nothing Nothing >>= either (ioError . userError) pure
    act `finally` stopDHT dm

withListener :: Peer -> Int -> IO a -> IO a
withListener p port act = do
    ok <- startListenerIfNeeded (pSt p) (pIk p) port "test"
    if ok then pure () else ioError (userError ("listener did not start on " ++ show port))
    threadDelay 100000
    act `finally` do
        readIORef (cfgListenerThread (asConfig (pSt p))) >>= mapM_ killThread
        writeIORef (cfgListenerThread (asConfig (pSt p))) Nothing
        sessions <- readIORef (cfgSessions (asConfig (pSt p)))
        mapM_ (mapM_ (\t -> anyClose t `catch` (\(_ :: SomeException) -> pure ())) . siTransport)
            (Map.elems sessions)

statusSoon :: Peer -> String -> IO Bool
statusSoon p needle = go (200 :: Int)
  where
    go n = do
        s <- readIORef (asStatusMsg (pSt p))
        if needle `isInfixOf` s then pure True
            else if n <= 0 then putStrLn ("  status was: " ++ s) >> pure False
            else threadDelay 100000 >> go (n - 1)

entries :: Peer -> IO Int
entries = lookupCacheSize . cfgLookupCache . asConfig . pSt

-- | Put hints for @p@ in @me@'s cache, as an earlier lookup would.
preload :: Peer -> Peer -> [PresenceHint] -> IO ()
preload me p hints = do
    now <- (`div` 1000000000) <$> getMonotonicTimeNSec
    let ref = cfgLookupCache (asConfig (pSt me))
        Fingerprint owner = pFp p
    -- Claimed as of long ago, so the floor does not stand in the way.
    t <- claimLookup ref (now - 120) (contactKey p) owner
    mapM_ (\ticket -> storeLookup ref now ticket 600 hints) t

testKnownFirst :: IO Bool
testKnownFirst = do
    me <- mkPeer "known-me"
    bob <- mkPeer "known-bob"
    contact bob me []
    contact me bob [local 19641]
    withDHT me 19640 . withListener bob 19641 $ do
        connectToContact (pSt me) (pFp bob)
        ok <- statusSoon me "Connected #"
        n <- entries me
        assertEq "a stored address that answers: no lookup" (True, 0) (ok, n)

testLookupAfterDead :: IO Bool
testLookupAfterDead = do
    me <- mkPeer "dead-me"
    bob <- mkPeer "dead-bob"
    contact me bob [local 19643]
    withDHT me 19642 $ do
        connectToContact (pSt me) (pFp bob)
        ok <- statusSoon me "did not connect"
        n <- entries me
        assertEq "a dead stored address: one lookup" (True, 1) (ok, n)

testCachedHint :: IO Bool
testCachedHint = do
    me <- mkPeer "cached-me"
    bob <- mkPeer "cached-bob"
    contact bob me []
    contact me bob []
    preload me bob [hint 19645]
    a <- withDHT me 19644 . withListener bob 19645 $ do
        connectToContact (pSt me) (pFp bob)
        ok <- statusSoon me "Connected #"
        kept <- cachedNow me bob
        assertEq "a cached address is dialled and kept" (True, Just [hint 19645]) (ok, kept)
    me2 <- mkPeer "cached-me2"
    contact me2 bob []
    preload me2 bob [hint 19646]
    b <- withDHT me2 19647 $ do
        connectToContact (pSt me2) (pFp bob)
        ok <- statusSoon me2 "did not connect"
        kept <- cachedNow me2 bob
        assertEq "a cached address that fails is dropped" (True, Nothing) (ok, kept)
    pure (a && b)

cachedNow :: Peer -> Peer -> IO (Maybe [PresenceHint])
cachedNow me p = do
    now <- (`div` 1000000000) <$> getMonotonicTimeNSec
    cachedHints (cfgLookupCache (asConfig (pSt me))) now (contactKey p)

testNoLookup :: IO Bool
testNoLookup = do
    me <- mkPeer "off-me"
    bob <- mkPeer "off-bob"
    contact me bob [local 19648]
    connectToContact (pSt me) (pFp bob)
    off <- statusSoon me "did not connect"
    a <- assertEq "discovery off: no lookup" (True, 0) . (,) off =<< entries me
    b <- withDHT me 19649 $ do
        writeIORef (cfgRelayOnly (asConfig (pSt me))) True
        connectToContact (pSt me) (pFp bob)
        only <- statusSoon me "Relay-only"
        assertEq "relay-only: no lookup" (True, 0) . (,) only =<< entries me
    pure (a && b)

testForgotten :: IO Bool
testForgotten = do
    me <- mkPeer "forget-me"
    bob <- mkPeer "forget-bob"
    contact me bob []
    preload me bob [hint 19650]
    removed <- removePersistentContact (asConfig (pSt me)) (pFp bob)
    a <- assertEq "removal forgets the contact" (True, 0) . (,) (either (const False) (const True) removed)
        =<< entries me
    contact me bob []
    preload me bob [hint 19650]
    _ <- shutdownNetworking (asConfig (pSt me)) "test lock"
    b <- assertEq "a lock clears the cache" 0 =<< entries me
    pure (a && b)

-- | A second connect within 60 s of a lookup that found nothing: nothing
-- was asked, and the status says that.
testRetryText :: IO Bool
testRetryText = do
    me <- mkPeer "retry-me"
    bob <- mkPeer "retry-bob"
    contact me bob [local 19660]
    withDHT me 19659 $ do
        connectToContact (pSt me) (pFp bob)
        first <- statusSoon me "did not connect"
        writeIORef (asStatusMsg (pSt me)) ""
        connectToContact (pSt me) (pFp bob)
        again <- statusSoon me "looked up less than a minute ago"
        assertEq "a retry within 60 s says why nothing was looked up" (True, True) (first, again)

testCardRetryText :: IO Bool
testCardRetryText = do
    me <- mkPeer "cretry-me"
    bob <- mkPeer "cretry-bob"
    Just store <- readIORef (cfgIdentityStore (asConfig (pSt bob)))
    writeIORef (cfgAdvertisedEndpoints (asConfig (pSt bob))) []
    uri <- either (const "") fst
        <$> withPlaceholderRelay (asConfig (pSt bob)) (contactCardURIFor (pSt bob) store False)
    withDHT me 19661 $ do
        runRuntimeCommand (pSt me) (CmdConnectCard uri)
        first <- statusSoon me "No current address was found"
        writeIORef (asStatusMsg (pSt me)) ""
        runRuntimeCommand (pSt me) (CmdConnectCard uri)
        again <- statusSoon me "looked up less than a minute ago"
        assertEq "a card retry within 60 s says why nothing was looked up" (True, True) (first, again)

-- | A listener that accepts and says nothing.
withSilent :: Int -> IO a -> IO a
withSilent port act = do
    l <- listenOn port
    held <- newIORef []
    t <- forkIO (forever (accept l >>= \c -> readIORef held >>= writeIORef held . (c :)))
    act `finally` (killThread t >> closeListener l)

-- | Silent known addresses stop holding the lookup after 20 s: the third
-- one, which answers, is dialled only after the lookup ran.
testKnownPassBounded :: IO Bool
testKnownPassBounded = do
    me <- mkPeer "bound-me"
    bob <- mkPeer "bound-bob"
    contact bob me []
    contact me bob [local 19662, local 19663, local 19664]
    withSilent 19662 . withSilent 19663 . withDHT me 19665 . withListener bob 19664 $ do
        connectToContact (pSt me) (pFp bob)
        threadDelay 25000000
        ok <- statusSoon me "Connected #"
        n <- entries me
        assertEq "the lookup runs before the waiting address" (True, 1) (ok, n)
