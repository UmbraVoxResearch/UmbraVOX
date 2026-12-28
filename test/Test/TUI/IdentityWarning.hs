-- SPDX-License-Identifier: Apache-2.0
-- | Contact Identity Changed on every dial path, blocked identities and the
-- safety number (A7 part 1).  Real loopback listeners and a loopback relay:
-- an "impostor" answers any knock with an identity that is not the one
-- the dial is pinned to.
module Test.TUI.IdentityWarning (runTests) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, catch, finally, try)
import Control.Monad (forever, void, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, isInfixOf, isPrefixOf)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import Test.Network.RelayParkUtil (acceptNext, padded, parkAs)
import Test.TUI.Sim.Util (addTestSession, mkTestState, withPlaceholderRelay)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.App.Shutdown (networkEpoch, releaseSecrets)
import UmbraVox.App.Startup (addPendingContact, addPersistentContact, syncContactsFromStore)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin
    (Fingerprint(..), InvEndpoint(..), deriveInvitationCapability, identityFingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    ( BlockedKey(..), ContactState(..), IdentityStore, StoredContact(..), createIdentityStore
    , identityStoreBlock, identityStoreContacts )
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..), deriveRid, relayEpoch)
import UmbraVox.Network.LiveRelay.Server
    (RelayPolicy(..), defaultRelayLimits, newRelayServer, startRelayService, stopRelayService)
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)
import UmbraVox.TUI.Actions.Session (sendCurrentMessage)
import UmbraVox.TUI.ContactCard (addContactFromCard, contactCardURIFor)
import UmbraVox.TUI.Dialog (overlayBounds, overlayButtonAtLine, verifyOverlayLines, wrapOverlayLines, wrapWidth)
import UmbraVox.TUI.Handshake (genIdentity, handshakeResponderOpen)
import UmbraVox.TUI.IdentityWarning (raiseIdentityWarning)
import UmbraVox.TUI.Input (closeDialog, handleDialog, handleNormal)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.RuntimeNetwork
    ( connectGroupPeers, connectToContact, connectToPeer, connectWithCard, redialContact
    , redialContactWaiting, startListenerIfNeeded )
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[identity-warning] pinned dial paths, blocked identities, safety number"
    and <$> sequence
        [ testTypedMismatch, testTypedUnknownStillLearns, testGoodRouteAfterBad, testOnlyBadRoute
        , testContactRelay, testCardDirect, testSilentRepeat, testCardRelay, testGroupPeer, testBlockedNeverDialled
        , testBlockDuringDial, testUnreachable, testUnreachableBesideChat, testClosedDialNoLookup, testWarningDialog
        , testWarningWaitsAndLock
        , testSafetyNumberAgrees ]

-- Peers -------------------------------------------------------------------

data Peer = Peer { pSt :: AppState, pIk :: IdentityKey, pFp :: Fingerprint, pPath :: FilePath }

mkPeer :: String -> IO Peer
mkPeer name = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "identity-warning"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("identity warning passphrase " ++ name))
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    mFp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    fp <- maybe (ioError (userError "no fingerprint")) pure mFp
    pure (Peer st ik fp path)

storeOf :: Peer -> IO IdentityStore
storeOf p = readIORef (cfgIdentityStore (asConfig (pSt p))) >>= maybe (ioError (userError "no store")) pure

row :: Peer -> ContactState -> [InvEndpoint] -> StoredContact
row p state eps = StoredContact
    { scFingerprint = pFp p, scEd25519Public = ikEd25519Public (pIk p)
    , scX25519Public = ikX25519Public (pIk p), scName = Nothing, scVerified = False
    , scEndpoints = eps, scCapability = BS.empty, scRelays = [], scState = state, scCardToken = BS.empty }

-- | Make @p@ a contact of @me@.
contact :: Peer -> Peer -> ContactState -> [InvEndpoint] -> IO ()
contact me p state eps = do
    let cfg = asConfig (pSt me)
    r <- if state == ContactAccepted
        then addPersistentContact cfg (row p state eps)
        else addPendingContact cfg (row p state eps)
    either (ioError . userError . show) pure r

contactsOf :: Peer -> IO [StoredContact]
contactsOf p = storeOf p >>= identityStoreContacts

block :: Peer -> Peer -> IO ()
block me p = do
    store <- storeOf me
    r <- identityStoreBlock store (BlockedKey (ikEd25519Public (pIk p)) (ikX25519Public (pIk p)))
    syncContactsFromStore (asConfig (pSt me)) store
    either (ioError . userError . show) pure r

-- Listeners ----------------------------------------------------------------

local :: Int -> InvEndpoint
local port = InvEndpoint "127.0.0.1" (fromIntegral port)

-- | A listener answering every connection as @ik@, whatever it knocks;
-- @hook@ runs before it replies.  Counts the connections.
withImpostor :: Int -> IdentityKey -> IO () -> (IORef Int -> IO a) -> IO a
withImpostor port ik hook act = bracket start stop (act . snd . fst)
  where
    start = do
        listener <- TCP.listenOn port
        count <- newIORef (0 :: Int)
        tid <- forkIO . forever $ do
            t <- TCP.accept listener
            atomicModifyIORef' count (\n -> (n + 1, ()))
            void . forkIO $ do
                hook
                void (try (void (handshakeResponderOpen (AnyTransport t) ik (\_ -> pure True)))
                    :: IO (Either SomeException ()))
        threadDelay 100000
        pure ((listener, count), tid)
    stop ((listener, _), tid) = do
        killThread tid
        TCP.closeListener listener

-- | @p@'s real listener.
withListener :: Int -> Peer -> IO a -> IO a
withListener port p act = do
    ok <- startListenerIfNeeded (pSt p) (pIk p) port "test"
    when (not ok) (ioError (userError ("listener did not start on " ++ show port)))
    threadDelay 100000
    act `finally` do
        mTid <- readIORef (cfgListenerThread (asConfig (pSt p)))
        mapM_ killThread (mTid :: Maybe ThreadId)
        writeIORef (cfgListenerThread (asConfig (pSt p))) Nothing
        closeSessions p
        threadDelay 100000

closeSessions :: Peer -> IO ()
closeSessions p = do
    sessions <- readIORef (cfgSessions (asConfig (pSt p)))
    mapM_ (\si -> mapM_ (\t -> anyClose t `catch` (\(_ :: SomeException) -> pure ())) (siTransport si))
        (Map.elems sessions)

-- Observations --------------------------------------------------------------

waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

sessionCount :: Peer -> IO Int
sessionCount p = Map.size <$> readIORef (cfgSessions (asConfig (pSt p)))

warnings :: Peer -> IO [IdentityWarning]
warnings p = readIORef (cfgIdentityWarnings (asConfig (pSt p)))

status :: Peer -> IO String
status p = readIORef (asStatusMsg (pSt p))

statusSoon :: Peer -> String -> IO Bool
statusSoon p needle = waitFor 15000 ((needle `isInfixOf`) <$> status p)

openModal :: Peer -> IO (Maybe Modal)
openModal p = do
    d <- readIORef (asDialogMode (pSt p))
    pure $ case d of
        Just (DlgModal m) -> Just m
        _ -> Nothing

warned :: Peer -> IO Bool
warned p = waitFor 15000 (not . null <$> warnings p)

-- | The warning names @pinned@ and claims @other@; no session, and the
-- contacts are as they were.
refusedCleanly :: Peer -> [Fingerprint] -> Fingerprint -> [StoredContact] -> IO Bool
refusedCleanly me pinned other before = do
    came <- warned me
    ws <- warnings me
    n <- sessionCount me
    after <- contactsOf me
    m <- openModal me
    assertEq "warning (pinned, claimed), dialog, no session, contacts unchanged"
        (True, [(pinned, Just other)], Just "Contact Identity Changed", 0, True)
        (came, [ (iwContacts w, iwClaimed w) | w <- ws ], mdTitle <$> m, n, after == before)

dismissWarning :: Peer -> IO ()
dismissWarning p = handleDialog (pSt p) KeyEscape

-- Dial paths ----------------------------------------------------------------

-- | A typed address of an accepted contact, of a pending one, and one two
-- contacts share: another identity there is refused, never learned.
testTypedMismatch :: IO Bool
testTypedMismatch = do
    me <- mkPeer "typed-me"
    bob <- mkPeer "typed-bob"
    dan <- mkPeer "typed-dan"
    eve <- mkPeer "typed-eve"
    carol <- mkPeer "typed-carol"
    contact me bob ContactAccepted [local 19601]
    contact me dan ContactPending [local 19602]
    contact me eve ContactAccepted [local 19601]
    withImpostor 19601 (pIk carol) (pure ()) $ \_ -> withImpostor 19602 (pIk carol) (pure ()) $ \_ -> do
        before <- contactsOf me
        connectToPeer (pSt me) "127.0.0.1" (Just 19602)
        pendingRow <- refusedCleanly me [pFp dan] (pFp carol) before
        dismissWarning me
        connectToPeer (pSt me) "127.0.0.1" (Just 19601)
        came <- warned me
        ws <- warnings me
        n <- sessionCount me
        after <- contactsOf me
        shared <- assertEq "a shared address learns no new key" (True, [2], 0, True)
            (came, map (length . iwContacts) ws, n, after == before)
        dismissWarning me
        m2 <- mkPeer "typed-me2"
        contact m2 bob ContactAccepted [local 19601]
        before2 <- contactsOf m2
        connectToPeer (pSt m2) "127.0.0.1" (Just 19601)
        accepted <- refusedCleanly m2 [pFp bob] (pFp carol) before2
        pure (pendingRow && shared && accepted)

-- | Positive control: an address no contact has still learns its identity
-- (trust on first use, unchanged).
testTypedUnknownStillLearns :: IO Bool
testTypedUnknownStillLearns = do
    me <- mkPeer "tofu-me"
    carol <- mkPeer "tofu-carol"
    withImpostor 19603 (pIk carol) (pure ()) $ \_ -> do
        connectToPeer (pSt me) "127.0.0.1" (Just 19603)
        up <- waitFor 15000 ((== 1) <$> sessionCount me)
        cs <- contactsOf me
        ws <- warnings me
        assertEq "unknown address: session, pending unverified contact, no warning"
            (True, [(pFp carol, ContactPending, False)], True)
            (up, [ (scFingerprint c, scState c, scVerified c) | c <- cs ], null ws)

-- | A contact's first endpoint answers as another identity, the second is
-- the contact: connected, with a notice and no dialog.
testGoodRouteAfterBad :: IO Bool
testGoodRouteAfterBad = do
    me <- mkPeer "good-me"
    bob <- mkPeer "good-bob"
    carol <- mkPeer "good-carol"
    contact me bob ContactAccepted [local 19604, local 19605]
    contact bob me ContactAccepted []
    withImpostor 19604 (pIk carol) (pure ()) $ \count -> withListener 19605 bob $ do
        before <- contactsOf me
        connectToContact (pSt me) (pFp bob)
        noticed <- statusSoon me "another identity answered at 127.0.0.1:19604 and was not used"
        n <- sessionCount me
        ws <- warnings me
        m <- openModal me
        dialled <- readIORef count
        after <- contactsOf me
        closeSessions me
        -- The pinned identity and the verified flag are as they were
        -- (the session may add the contact's relays).
        let pinned = map (\c -> (scFingerprint c, scX25519Public c, scVerified c, scState c))
        assertEq "the good route is used, with a notice" (True, 1, True, True, 1, True)
            (noticed, n, null ws, maybe True (const False) m, dialled, pinned after == pinned before)

-- | Only the bad route: the warning; no redial until it is dismissed, and
-- repeats leave the store byte for byte.
testOnlyBadRoute :: IO Bool
testOnlyBadRoute = do
    me <- mkPeer "bad-me"
    bob <- mkPeer "bad-bob"
    carol <- mkPeer "bad-carol"
    contact me bob ContactAccepted [local 19606]
    withImpostor 19606 (pIk carol) (pure ()) $ \count -> do
        before <- contactsOf me
        bytes <- BS.readFile (pPath me)
        connectToContact (pSt me) (pFp bob)
        first <- refusedCleanly me [pFp bob] (pFp carol) before
        -- The dialog is closed by something else: the warning stays
        -- outstanding, nothing is dialled, and it opens again.
        writeIORef (asDialogMode (pSt me)) Nothing
        connectToContact (pSt me) (pFp bob)
        connectToPeer (pSt me) "127.0.0.1" (Just 19606)
        threadDelay 300000
        held <- readIORef count
        reopened <- maybe False (const True) <$> openModal me
        dismissWarning me
        cleared <- null <$> warnings me
        connectToContact (pSt me) (pFp bob)
        again <- warned me
        dialled <- readIORef count
        dismissWarning me
        connectToPeer (pSt me) "127.0.0.1" (Just 19606)
        _ <- warned me
        same <- (== bytes) <$> BS.readFile (pPath me)
        rest <- assertEq "held while outstanding; dialled again after; store unchanged"
            (1, True, True, True, 2, True) (held, reopened, cleared, again, dialled, same)
        pure (first && rest)

-- | Park @ik@ (an impostor) at a relay on the slot of @cap@ and answer one
-- circuit.
parkImpostor :: RelayEntry -> BS.ByteString -> IdentityKey -> IO ()
parkImpostor entry cap ik = do
    now <- floor <$> getPOSIXTime
    rid <- deriveRid cap (reKey entry) (relayEpoch now) >>= maybe (ioError (userError "no rid")) pure
    node <- genNodeIdentity
    held <- padded [rid] >>= parkAs entry (niSecret node, niPublic node)
        >>= either (ioError . userError . show) pure
    void . forkIO $ acceptNext entry held >>= mapM_ (\t ->
        void (try (void (handshakeResponderOpen t ik (\_ -> pure True))) :: IO (Either SomeException ())))

withRelay :: Int -> (RelayEntry -> IO Bool) -> IO Bool
withRelay port act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs port
    case started of
        Left _ -> assertEq "relay service starts" True False
        Right svc -> act (RelayEntry "127.0.0.1" port (niPublic ident))
            `finally` stopRelayService svc

-- | A contact reached only through a relay, where another identity waits on
-- the contact's slot: fast and relay-only.
testContactRelay :: IO Bool
testContactRelay = withRelay 19607 $ \entry -> do
    carol <- mkPeer "relay-carol"
    let oneMode name relayOnly = do
            me <- mkPeer ("relay-me-" ++ name)
            bob <- mkPeer ("relay-bob-" ++ name)
            contact me bob ContactAccepted []
            let Fingerprint fpb = pFp bob
                cfg = asConfig (pSt me)
            writeIORef (cfgContactRelays cfg) (Map.singleton fpb [entry])
            when relayOnly $ do
                writeIORef (cfgRelayEntries cfg) [entry]
                writeIORef (cfgRelayOnly cfg) True
            seed <- toByteString (ikEd25519Secret (pIk me))
            cap <- deriveInvitationCapability seed (pFp bob)
            parkImpostor entry cap (pIk carol)
            before <- contactsOf me
            connectToContact (pSt me) (pFp bob)
            refusedCleanly me [pFp bob] (pFp carol) before
    fast <- oneMode "fast" False
    private <- oneMode "private" True
    pure (fast && private)

-- | @bob@'s card naming @endpoints@, requests set to card.
cardOf :: Peer -> [InvEndpoint] -> IO String
cardOf bob endpoints = do
    writeIORef (cfgAdvertisedEndpoints (asConfig (pSt bob))) endpoints
    writeIORef (cfgRequestPolicy (asConfig (pSt bob))) RequestsCard
    store <- storeOf bob
    withPlaceholderRelay (asConfig (pSt bob)) (contactCardURIFor (pSt bob) store False)
        >>= either (ioError . userError) (pure . fst)

-- | A card's address answering as another identity: the warning; with the
-- owner at a later address, the request goes there.
testCardDirect :: IO Bool
testCardDirect = do
    me <- mkPeer "card-me"
    bob <- mkPeer "card-bob"
    carol <- mkPeer "card-carol"
    withImpostor 19608 (pIk carol) (pure ()) $ \_ -> do
        onlyBad <- cardOf bob [local 19608]
        addContactFromCard (pSt me) [] onlyBad
        before <- contactsOf me
        connectWithCard (pSt me) [] onlyBad
        refused <- refusedCleanly me [pFp bob] (pFp carol) before
        dismissWarning me
        me2 <- mkPeer "card-me2"
        both <- cardOf bob [local 19608, local 19609]
        withListener 19609 bob $ do
            connectWithCard (pSt me2) [] both
            noticed <- statusSoon me2 "was not used"
            n <- sessionCount me2
            ws <- warnings me2
            closeSessions me2
            good <- assertEq "the card's good address is used" (True, 1, True) (noticed, n, null ws)
            pure (refused && good)

-- | A silent repeat says nothing of a failed try, and each warning once,
-- however often it is raised again.
testSilentRepeat :: IO Bool
testSilentRepeat = do
    me <- mkPeer "silent-me"
    bob <- mkPeer "silent-bob"
    carol <- mkPeer "silent-carol"
    uri <- cardOf bob [local 19616]
    addContactFromCard (pSt me) [] uri
    shown <- newIORef []
    let again = do
            writeIORef (cfgIdentityWarnings (asConfig (pSt me))) []
            writeIORef (asDialogMode (pSt me)) Nothing
            writeIORef (asStatusMsg (pSt me)) "Waiting"
            redialContactWaiting shown (pSt me) (pFp bob)
            status me
    unanswered <- again
    withImpostor 19616 (pIk carol) (pure ()) $ \_ -> do
        first <- again
        second <- again
        assertEq "no line for a failed try; the warning once, not at every try" ("Waiting", True, "Waiting")
            (unanswered, "WARNING" `isPrefixOf` first, second)

-- | A card request through a relay where another identity waits on the
-- card's slot.
testCardRelay :: IO Bool
testCardRelay = withRelay 19610 $ \entry -> do
    me <- mkPeer "cardrelay-me"
    bob <- mkPeer "cardrelay-bob"
    carol <- mkPeer "cardrelay-carol"
    -- A card without an address names a relay.
    writeIORef (cfgRelayEntries (asConfig (pSt bob))) [entry]
    uri <- cardOf bob []
    addContactFromCard (pSt me) [] uri
    before <- contactsOf me
    token <- case before of
        [c] -> pure (scCardToken c)
        _ -> ioError (userError "card not stored")
    cap <- cardReachCapability token (ikX25519Public (pIk bob))
        >>= maybe (ioError (userError "no card capability")) pure
    parkImpostor entry cap (pIk carol)
    writeIORef (cfgRelayEntries (asConfig (pSt me))) [entry]
    connectWithCard (pSt me) [] uri
    refusedCleanly me [pFp bob] (pFp carol) before

-- | R1: a dial that may not connect does not look the card's host up
-- either: the refusal is the guard's, not the lookup's.
testClosedDialNoLookup :: IO Bool
testClosedDialNoLookup = do
    me <- mkPeer "nolookup-me"
    bob <- mkPeer "nolookup-bob"
    uri <- cardOf bob [InvEndpoint "card-host.invalid" 7853]
    writeIORef (cfgOffline (asConfig (pSt me))) True
    connectWithCard (pSt me) [] uri
    failed <- statusSoon me "Failed:"
    said <- status me
    assertEq "offline: refused before any lookup" (True, False) (failed, "no public address" `isInfixOf` said)

-- | A group peer's address (post-MVP) is pinned the same way.
testGroupPeer :: IO Bool
testGroupPeer = do
    me <- mkPeer "group-me"
    bob <- mkPeer "group-bob"
    carol <- mkPeer "group-carol"
    contact me bob ContactAccepted [local 19611]
    withImpostor 19611 (pIk carol) (pure ()) $ \_ -> do
        before <- contactsOf me
        (ok, failed) <- connectGroupPeers (pSt me) (pIk me) ["127.0.0.1:19611"] 0 []
        a <- assertEq "no group peer connected" (0, 1) (ok, length failed)
        (a &&) <$> refusedCleanly me [pFp bob] (pFp carol) before

-- Blocked -------------------------------------------------------------------

testBlockedNeverDialled :: IO Bool
testBlockedNeverDialled = do
    me <- mkPeer "blk-me"
    bob <- mkPeer "blk-bob"
    withImpostor 19612 (pIk bob) (pure ()) $ \count -> do
        uri <- cardOf bob [local 19612]
        contact me bob ContactAccepted [local 19612]
        block me bob
        connectWithCard (pSt me) [] uri
        said <- statusSoon me "is blocked"
        addContactFromCard (pSt me) [] uri
        connectWithCard (pSt me) [] uri
        connectToContact (pSt me) (pFp bob)
        threadDelay 500000
        none <- (,,) <$> readIORef count <*> sessionCount me <*> contactsOf me
        a <- assertEq "blocked: card, re-import and redial make no connection, session or contact"
            (True, (0, 0, [])) (said, none)
        -- A typed address is dialled before anyone knows who is there: no
        -- session, nothing stored.
        connectToPeer (pSt me) "127.0.0.1" (Just 19612)
        failed <- statusSoon me "Failed"
        threadDelay 200000
        typed <- (,) <$> sessionCount me <*> contactsOf me
        b <- assertEq "blocked identity at a typed address: no session, not stored" (True, (0, []))
            (failed, typed)
        pure (a && b)

-- | The block arrives while a dial runs: from the far side of the first
-- route (before the second), and between the handshake and registration.
testBlockDuringDial :: IO Bool
testBlockDuringDial = do
    me <- mkPeer "race-me"
    bob <- mkPeer "race-bob"
    carol <- mkPeer "race-carol"
    contact me bob ContactAccepted [local 19613]
    mid <- withImpostor 19613 (pIk bob) (block me bob) $ \count -> do
        connectToContact (pSt me) (pFp bob)
        failed <- statusSoon me "did not connect"
        r <- (,,) <$> readIORef count <*> sessionCount me <*> contactsOf me
        assertEq "blocked before registration: no session" (True, (1, 0, [])) (failed, r)
    me2 <- mkPeer "race-me2"
    dan <- mkPeer "race-dan"
    contact me2 dan ContactAccepted [local 19614, local 19615]
    later <- withImpostor 19614 (pIk carol) (block me2 dan) $ \_ ->
        withImpostor 19615 (pIk dan) (pure ()) $ \count -> do
            connectToContact (pSt me2) (pFp dan)
            came <- warned me2
            threadDelay 300000
            r <- (,) <$> readIORef count <*> sessionCount me2
            assertEq "blocked during the first route: the next is not dialled" (True, (0, 0)) (came, r)
    pure (mid && later)

-- | The empty pane's "cannot be reached" (L22-24) only where nobody
-- answered; another identity has its warning instead.
testUnreachable :: IO Bool
testUnreachable = do
    me <- mkPeer "gone-me"
    bob <- mkPeer "gone-bob"
    contact me bob ContactAccepted [local 19697]
    connectToContact (pSt me) (pFp bob)
    a <- assertEq "nobody there: said of that contact" True
        =<< waitFor 15000 ((== Just (pFp bob)) <$> readIORef (cfgUnreachable (asConfig (pSt me))))
    me2 <- mkPeer "gone-me2"
    dan <- mkPeer "gone-dan"
    eve <- mkPeer "gone-eve"
    contact me2 dan ContactAccepted [local 19698]
    b <- withImpostor 19698 (pIk eve) (pure ()) $ \_ -> do
        connectToContact (pSt me2) (pFp dan)
        came <- warned me2
        threadDelay 500000
        said <- readIORef (cfgUnreachable (asConfig (pSt me2)))
        assertEq "another identity: the warning, not the pane text" (True, Nothing) (came, said)
    pure (a && b)

-- | Beside an open chat the pane cannot say it: a dialog does, after a
-- dial the user asked for, and never over a dialog or a menu.
testUnreachableBesideChat :: IO Bool
testUnreachableBesideChat = do
    me <- mkPeer "beside-me"
    bob <- mkPeer "beside-bob"
    let st = pSt me
        cfg = asConfig st
        short = shortFingerprint (pFp bob)
        failedStatus = "Addresses of Dana did not connect"
        dial how = writeIORef (asStatusMsg st) "" >> how st (pFp bob) >> statusSoon me "did not connect"
    addPersistentContact cfg (row bob ContactAccepted [local 19696]) { scName = Just "Dana" }
        >>= either (ioError . userError . show) pure
    _ <- addTestSession cfg "Private Notes"
    writeIORef (asLayout st) lay80
    said <- dial connectToContact
    status0 <- status me
    opened <- waitFor 5000 (viewIs me "unreachable-")
    a <- assertEq "status names the contact; the dialog opens" (True, True, True)
        (said, failedStatus `isInfixOf` status0, opened)
    b <- if not opened then pure False else do
        Just m <- openModal me
        whole <- fits m
        mapM_ (handleDialog st) [KeyChar 't', KeyChar ' ', KeyEnter]
        still <- viewIs me "unreachable-"
        text <- body me
        x <- assertEq "nothing selected; letters and Enter do nothing" (Nothing, ["Try again"], True)
            (mdSelected m, map fst (mdActions m), still)
        y <- assertEq "who and what to do" (True, True, True)
            ( ("Dana (" ++ short ++ ") cannot be reached.") `isInfixOf` text
            , "Update addresses" `isInfixOf` text, "in person" `isInfixOf` text )
        -- Try again: Close is the first Tab, "Try again" the second.
        writeIORef (asStatusMsg st) ""
        mapM_ (handleDialog st) [KeyTab, KeyTab, KeyEnter]
        again <- statusSoon me "did not connect"
        back <- waitFor 5000 (viewIs me "unreachable-")
        z <- assertEq "Try again dials the same contact again" (True, True) (again, back)
        pure (and [whole, x, y, z])
    closeDialog st
    redialled <- dial redialContact
    threadDelay 300000
    none <- openModal me
    c <- assertEq "an automatic redial opens nothing" (True, True) (redialled, isNothing none)
    writeIORef (asMenuOpen st) (Just MenuHelp)
    menuSaid <- dial connectToContact
    threadDelay 300000
    overMenu <- openModal me
    writeIORef (asMenuOpen st) Nothing
    writeIORef (asDialogMode st) (Just DlgHelp)
    dialogSaid <- dial connectToContact
    threadDelay 300000
    kept <- readIORef (asDialogMode st)
    d <- assertEq "never over a menu or a dialog: the status only" (True, True, True, True)
        (menuSaid, isNothing overMenu, dialogSaid, kept == Just DlgHelp)
    pure (and [a, b, c, d])

-- The dialog ------------------------------------------------------------------

lay80 :: Layout
lay80 = calcLayout 24 80

-- | The dialog fits 80x24 whole: no row below the box, no button row split.
fits :: Modal -> IO Bool
fits m = do
    let rows = modalLines m
        wrapped = wrapOverlayLines (wrapWidth lay80) rows
        (_, _, _, h) = overlayBounds lay80 (length wrapped)
        buttons = filter ("[ " `isInfixOf`) rows
    assertEq ("fits 80x24: " ++ mdId m) (True, True, True)
        ( length wrapped <= h - 2, all ((<= wrapWidth lay80) . displayWidth) buttons
        , all (all (\c -> c >= ' ')) wrapped )

-- | Click the button @label@ of the open dialog.
click :: Peer -> String -> IO ()
click p label = do
    m <- openModal p >>= maybe (ioError (userError "no dialog")) pure
    let rows = modalLines m
        wrapped = wrapOverlayLines (wrapWidth lay80) rows
        (r0, c0, w, _) = overlayBounds lay80 (length wrapped)
        hits = [ (r0 + 1 + i, c) | i <- [0 .. length wrapped - 1], c <- [c0 .. c0 + w]
               , overlayButtonAtLine lay80 rows i (r0 + 1 + i) c == Just label ]
    case hits of
        ((r, c) : _) -> handleNormal (pSt p) (KeyMouseLeft r c)
        [] -> ioError (userError ("no button " ++ label))

body :: Peer -> IO String
body p = maybe "" (unwords . mdBody) <$> openModal p

viewIs :: Peer -> String -> IO Bool
viewIs p prefix = maybe False ((prefix `isPrefixOf`) . mdId) <$> openModal p

testWarningDialog :: IO Bool
testWarningDialog = do
    me <- mkPeer "ui-me"
    bob <- mkPeer "ui-bob"
    carol <- mkPeer "ui-carol"
    let st = pSt me
    contact me bob ContactAccepted []
    writeIORef (asLayout st) lay80
    writeIORef (asInputBuf st) "half a message"
    g <- networkEpoch (asConfig st)
    raiseIdentityWarning st g [pFp bob] (replicate 80 'h' ++ "\ESC[2J:19455") (Just (pFp carol))
    Just summary <- openModal me
    a <- fits summary
    -- Typing and Enter with nothing selected do nothing.
    mapM_ (handleDialog st) [KeyChar 'r', KeyChar 'c', KeyChar ' ', KeyEnter, KeyBackspace]
    untouched <- (,,) <$> viewIs me "identity-Summary" <*> readIORef (asInputBuf st) <*> (length <$> warnings me)
    b <- assertEq "letters and Enter do nothing; the draft is as it was" (True, "half a message", 1) untouched
    -- Keyboard: Tab twice selects Details, marked without colour.
    mapM_ (handleDialog st) [KeyTab, KeyTab]
    marked <- maybe False (any ("*[ Details ]*" `isInfixOf`) . modalLines) <$> openModal me
    handleDialog st KeyEnter
    Just details <- openModal me
    c <- fits details
    text <- body me
    d <- assertEq "details: the claimed fingerprint, said to be unproven, no way to accept it"
        (True, True, True, ["Back"])
        (marked, "CLAIMED" `isInfixOf` text, "NOT proven" `isInfixOf` text, map fst (mdActions details))
    -- Mouse: Back, then Saved identity, then Remove asks first.
    click me "Back"
    click me "Saved identity"
    Just pinned <- openModal me
    e <- fits pinned
    click me "Back"
    click me "Remove"
    Just confirm <- openModal me
    f <- fits confirm
    kept <- length <$> contactsOf me
    click me "Back"
    offered <- maybe [] (map fst . mdActions) <$> openModal me
    h <- assertEq "remove asks first; the summary offers no accept, trust or copy"
        (1, ["Details", "Saved identity", "Remove"]) (kept, offered)
    click me "Close"
    closed <- (,) <$> (null <$> warnings me) <*> readIORef (asInputBuf st)
    i <- assertEq "Close dismisses; the draft stays" (True, "half a message") closed
    raiseIdentityWarning st g [pFp bob] "127.0.0.1:1" Nothing
    click me "Remove"
    click me "Remove now"
    gone <- (,,) <$> contactsOf me <*> (null <$> warnings me) <*> (maybe True (const False) <$> openModal me)
    j <- assertEq "Remove now forgets the pinned contact" ([], True, True) gone
    pure (and [a, b, c, d, e, f, h, i, j])

-- | The warning waits for an open dialog; a lock drops it.
testWarningWaitsAndLock :: IO Bool
testWarningWaitsAndLock = do
    me <- mkPeer "wait-me"
    bob <- mkPeer "wait-bob"
    let st = pSt me
        cfg = asConfig st
    contact me bob ContactAccepted []
    g <- networkEpoch cfg
    writeIORef (asDialogMode st) (Just DlgHelp)
    raiseIdentityWarning st g [pFp bob] "127.0.0.1:1" Nothing
    raiseIdentityWarning st g [pFp bob] "127.0.0.1:2" Nothing
    kept <- (,) <$> readIORef (asDialogMode st) <*> (length <$> warnings me)
    a <- assertEq "an open dialog is not replaced; repeats coalesce" (Just DlgHelp, 1) kept
    closeDialog st
    b <- viewIs me "identity-Summary" >>= assertEq "it opens when the dialog closes" True
    _ <- releaseSecrets cfg
    c <- null <$> warnings me >>= assertEq "a lock drops the warnings" True
    writeIORef (asDialogMode st) Nothing
    writeIORef (asStatusMsg st) ""
    modifyIORef' (cfgLockGeneration cfg) (+ 1)
    raiseIdentityWarning st g [pFp bob] "127.0.0.1:3" Nothing
    late <- (,,) <$> (null <$> warnings me) <*> readIORef (asDialogMode st) <*> status me
    d <- assertEq "a dial that spans a lock shows nothing" (True, Nothing, "") late
    pure (a && b && c && d)

-- Safety number --------------------------------------------------------------

safetyNumber :: Peer -> IO [String]
safetyNumber p = do
    ls <- verifyOverlayLines (pSt p)
    pure $ case break (== "Safety Number:") ls of
        (_, _ : rest) -> takeWhile (not . null) rest
        _ -> []

testSafetyNumberAgrees :: IO Bool
testSafetyNumberAgrees = do
    me <- mkPeer "sn-me"
    bob <- mkPeer "sn-bob"
    carol <- mkPeer "sn-carol"
    contact me bob ContactAccepted [local 19617]
    contact me carol ContactAccepted [local 19618]
    contact bob me ContactAccepted []
    contact carol me ContactAccepted []
    withListener 19617 bob $ withListener 19618 carol $ do
        connectToContact (pSt me) (pFp bob)
        up <- waitFor 15000 ((&&) <$> ((== 1) <$> sessionCount me) <*> ((== 1) <$> sessionCount bob))
        writeIORef (asSelected (pSt me)) 0
        writeIORef (asSelected (pSt bob)) 0
        mine <- safetyNumber me
        theirs <- safetyNumber bob
        a <- assertEq "both sides see the same number" (True, False, True) (up, null mine, mine == theirs)
        -- Messages both ways step the ratchet.
        say me "one"
        _ <- waitFor 10000 (received bob "one")
        say bob "two"
        _ <- waitFor 10000 (received me "two")
        say me "three"
        stepped <- waitFor 10000 (received bob "three")
        after <- (,) <$> safetyNumber me <*> safetyNumber bob
        b <- assertEq "unchanged after ratchet steps" (True, (mine, mine)) (stepped, after)
        connectToContact (pSt me) (pFp carol)
        _ <- waitFor 15000 ((== 2) <$> sessionCount me)
        writeIORef (asSelected (pSt me)) 1
        other <- safetyNumber me
        c <- assertEq "another peer, another number" (False, True) (null other, other /= mine)
        unpinned <- mkPeer "sn-unpinned"
        _ <- addTestSession (asConfig (pSt unpinned)) "stranger"
        ls <- verifyOverlayLines (pSt unpinned)
        d <- assertEq "no pinned identity, no number" (True, [])
            (any ("unavailable" `isInfixOf`) ls, filter (== "Safety Number:") ls)
        closeSessions me
        pure (a && b && c && d)
  where
    say p text = writeIORef (asInputBuf (pSt p)) text >> sendCurrentMessage (pSt p)
    received p text = do
        sessions <- readIORef (cfgSessions (asConfig (pSt p)))
        histories <- mapM (historyLines) (Map.elems sessions)
        pure (maybe False (const True) (find (text `isInfixOf`) (concat histories)))
