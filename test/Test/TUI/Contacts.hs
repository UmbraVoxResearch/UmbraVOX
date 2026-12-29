-- SPDX-License-Identifier: Apache-2.0
-- | The F4 Contacts menu and first contact (A7 part 2): card preview,
-- contact requests keyed by session id, New Conversation, and every screen
-- at 80x24.  Screens are driven as a user does it: commands, keys, clicks.
module Test.TUI.Contacts
    ( runTests
      -- * Shared with the management tests
    , Peer(..), mkIdentity, mkPeer, storeOf, contactsOf, row, addContactRow, cardOf, addRequest
    , addLink, datedCardOf, block, withCounter, modal, titleOf, bodyOf, labelsOf, press, status, click, fits
    , screenFits
    ) where

import UmbraVox.TUI.Actions.Session (addRequestSession)
import UmbraVox.Network.TransportClass (AnyTransport(..))
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.App.Defaults (maxPendingRequests)
import Control.Monad (replicateM)
import Control.Exception (try)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, catch)
import Control.Monad (forM, forever)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (findIndex, isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import Test.TUI.Sim.Util (addTestSession, mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.Startup
    (acceptPersistentContact, adoptContactName, addPendingContact, addPersistentContact, removePersistentContact
    , syncContactsFromStore)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card
    (CardDates(..), CardKind(..), CardOffer(..), CardRelay(..), contactCardURI, currentCardMinute, signCardFor)
import UmbraVox.Identity.Link (LinkKind(..), encodeLink)
import UmbraVox.Identity.Pin
    (Fingerprint(..), InvEndpoint(..), InvRelay(..), NameClash(..), identityFingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    ( BlockedKey(..), ContactState(..), IdentityStore, StoredContact(..), createIdentityStore
    , identityStoreBlock, identityStoreBlocked, identityStoreContacts, NameRefusal(..) )
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.TUI.ContactCard (addContactFromCard, updateContactAddresses)
import UmbraVox.TUI.Dialog (overlayBounds, promptOverlayLines, verifyOverlayLines, wrapOverlayLines, wrapWidth)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNewConnDlg, handleNormal)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Menu (handleMenu)
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[contacts] F4 menu, card preview, contact requests, new conversation"
    and <$> sequence
        [ testMenu, testMenuMouse, testImportStoresNothing, testClaimedName, testNoConnectionBeforeSend
        , testBlockedRefused, testBlockedAfterPreview, testDetailsSurviveReorder, testExpiredWhileOpen
        , testHeldNotShown, testClaimRows, testSimultaneousRequests, testRequestBound
        , testLettersDoNothing, testEmptyRequests, testMouseOnRequests, testOutgoingCancel
        , testCancelAfterAccept, testPendingNotOffered, testStaleChatRefused, testVerifyPending
        , testVerifyNothing, testLockAtAddContact, testScreensFit, testDatedCards, testLocalTicks, testOldInviteLink
        , testOldCardLink
        , testUpdateAddresses, testUpdateRefused, testUpdateTicks ]

-- Peers -------------------------------------------------------------------

newtype Peer = Peer { pSt :: AppState }

mkIdentity :: IO (IdentityKey, Fingerprint)
mkIdentity = do
    ik <- genIdentity
    mFp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    fp <- maybe (ioError (userError "no fingerprint")) pure mFp
    pure (ik, fp)

mkPeer :: String -> IO Peer
mkPeer name = do
    st <- mkTestState
    (ik, _) <- mkIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "contacts-screens"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("contacts screens passphrase " ++ name))
    store <- createIdentityStore path pw ik >>= either (ioError . userError . show) pure
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    pure (Peer st)

storeOf :: Peer -> IO IdentityStore
storeOf p = readIORef (cfgIdentityStore (asConfig (pSt p))) >>= maybe (ioError (userError "no store")) pure

contactsOf :: Peer -> IO [StoredContact]
contactsOf p = storeOf p >>= identityStoreContacts

row :: (IdentityKey, Fingerprint) -> Maybe String -> ContactState -> StoredContact
row (ik, fp) name state = StoredContact
    { scFingerprint = fp, scEd25519Public = ikEd25519Public ik, scX25519Public = ikX25519Public ik
    , scName = name, scVerified = False, scEndpoints = [], scCapability = BS.empty, scRelays = []
    , scState = state, scCardToken = if state == ContactPending then BS.replicate 16 7 else BS.empty }

addContactRow :: Peer -> StoredContact -> IO ()
addContactRow p c = do
    let add = if scState c == ContactAccepted then addPersistentContact else addPendingContact
    add (asConfig (pSt p)) c >>= either (ioError . userError . show) pure

block :: Peer -> IdentityKey -> IO ()
block p ik = do
    store <- storeOf p
    r <- identityStoreBlock store (BlockedKey (ikEd25519Public ik) (ikX25519Public ik))
    syncContactsFromStore (asConfig (pSt p)) store
    either (ioError . userError . show) pure r

cardOf :: IdentityKey -> Maybe String -> [InvEndpoint] -> IO String
cardOf ik name endpoints = do
    now <- currentCardMinute
    datedCardOf ik (CardDates now (now + 1440)) name endpoints

datedCardOf :: IdentityKey -> CardDates -> Maybe String -> [InvEndpoint] -> IO String
datedCardOf ik dates name endpoints = do
    sec <- toByteString (ikEd25519Secret ik)
    -- A card needs a way in: with no address it names a relay nobody runs.
    let relays = [ CardRelay "relay.invalid" 7855 (BS.replicate 32 7) (BS.replicate 32 0) | null endpoints ]
    mCard <- signCardFor sec (ikX25519Public ik) (BS.replicate 16 9) dates name
        (CardOffer CardReusable relays) endpoints
    maybe (ioError (userError "no card")) pure (mCard >>= contactCardURI)

-- | A pending incoming request from @ik@, as the listener leaves one.
addRequest :: Peer -> IdentityKey -> String -> IO SessionId
addRequest p ik address = do
    let cfg = asConfig (pSt p)
    sid <- addTestSession cfg address
    si <- maybe (ioError (userError "no session")) pure . Map.lookup sid =<< readIORef (cfgSessions cfg)
    modifyIORef' (cfgSessions cfg) (Map.delete sid)
    now <- round <$> getPOSIXTime
    modifyIORef' (cfgRequests cfg) $ Map.insert sid PendingRequest
        { prX25519 = ikX25519Public ik, prEd25519 = ikEd25519Public ik, prAddress = address
        , prSince = now, prByCard = True, prByNearby = False, prCard = Nothing, prClaimedName = Nothing
        , prSession = si }
    pure sid

-- | A listener that counts the connections made to it.
withCounter :: Int -> (IORef Int -> IO a) -> IO a
withCounter port act = bracket start stop (act . snd . fst)
  where
    start = do
        listener <- TCP.listenOn port
        count <- newIORef (0 :: Int)
        tid <- forkIO . forever $ do
            t <- TCP.accept listener
            atomicModifyIORef' count (\n -> (n + 1, ()))
            TCP.close t
        threadDelay 100000
        pure ((listener, count), tid)
    stop ((listener, _), tid) = killThread tid >> TCP.closeListener listener

waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

-- Driving the screens -------------------------------------------------------

modal :: AppState -> IO (Maybe Modal)
modal st = do
    d <- readIORef (asDialogMode st)
    pure $ case d of
        Just (DlgModal m) -> Just m
        _ -> Nothing

titleOf :: AppState -> IO String
titleOf st = maybe "" mdTitle <$> modal st

bodyOf :: AppState -> IO String
bodyOf st = maybe "" (unlines . mdBody) <$> modal st

labelsOf :: AppState -> IO [String]
labelsOf st = maybe [] (map fst . mdActions) <$> modal st

-- | Select a button with Tab and press Enter; 'False' when there is none.
press :: AppState -> String -> IO Bool
press st label = do
    labels <- labelsOf st
    case findIndex (== label) labels of
        Nothing -> pure False
        Just i -> do
            -- The rows come first, then Close, then the actions.
            rows <- maybe 0 (length . mdRows) <$> modal st
            mapM_ (handleDialog st) (replicate (rows + i + 2) KeyTab ++ [KeyEnter])
            pure True

status :: AppState -> IO String
status = readIORef . asStatusMsg

-- | Open Add Contact, type the link and press Enter.
addLink :: AppState -> String -> IO ()
addLink st link = do
    runRuntimeCommand st CmdAddContact
    writeIORef (asDialogBuf st) link
    handleDialog st KeyEnter

-- | The row of the request list that names @fp@, as its View button.
viewOf :: AppState -> Fingerprint -> IO String
viewOf st fp = do
    body <- bodyOf st
    pure $ case [ takeWhile (/= '.') l | l <- lines body, shortFingerprint fp `isInfixOf` l ] of
        (n : _) -> "View " ++ n
        [] -> "View ?"

-- Tests ---------------------------------------------------------------------

testMenu :: IO Bool
testMenu = do
    st <- mkTestState
    handleNormal st KeyF4
    opened <- show <$> readIORef (asMenuOpen st)
    mapM_ (handleMenu st) (replicate 5 KeyDown ++ [KeyEnter])
    d1 <- readIORef (asDialogMode st)
    handleDialog st KeyEscape
    handleNormal st KeyF4
    mapM_ (handleMenu st) (replicate 7 KeyDown ++ [KeyEnter])
    t2 <- titleOf st
    a <- assertEq "F4 opens Contacts" "Just MenuContacts" opened
    b <- assertEq "Add Contact asks for a link" True ("Add Contact" `isInfixOf` show d1)
    c <- assertEq "Contact Requests is reached" "Contact Requests" t2
    d <- assertEq "no contact item is left in Identity" []
        (filter ("Contact" `isInfixOf`) [ l | l <- menuTabItems MenuIdentity, l /= "Share My Card" ])
    pure (a && b && c && d)

testMenuMouse :: IO Bool
testMenuMouse = do
    results <- forM [(40, 120), (24, 80)] $ \(rows, cols) -> do
        st <- mkTestState
        writeIORef (asLayout st) (calcLayout rows cols)
        -- The tabs end one column from the right edge: Quit is 8 wide,
        -- F4 Contacts 13.
        handleNormal st (KeyMouseLeft 1 (cols - 20))
        opened <- show <$> readIORef (asMenuOpen st)
        handleNormal st (KeyMouseLeft 10 (cols - 20))
        t <- titleOf st
        assertEq ("click on F4 Contacts, then on Contact Requests, at " ++ show cols)
            ("Just MenuContacts", "Contact Requests") (opened, t)
    pure (and results)

testImportStoresNothing :: IO Bool
testImportStoresNothing = do
    me <- mkPeer "preview"
    (ik, fp) <- mkIdentity
    uri <- cardOf ik (Just "Carol") []
    addLink (pSt me) uri
    t <- titleOf (pSt me)
    body <- bodyOf (pSt me)
    stored <- contactsOf me
    labels <- labelsOf (pSt me)
    handleDialog (pSt me) KeyEnter
    handleDialog (pSt me) (KeyChar 'y')
    stillOpen <- titleOf (pSt me)
    handleDialog (pSt me) KeyEscape
    after <- contactsOf me
    a <- assertEq "a preview, nothing stored" ("Contact Card", 0) (t, length stored)
    b <- assertEq "it shows the fingerprint" True $
        (shortFingerprint fp `isInfixOf` filter (`notElem` (" :" :: String)) body)
    c <- assertEq "send and save are separate actions" ["Send Request", "Save only"] labels
    d <- assertEq "Enter and letters choose nothing; Esc stores nothing" ("Contact Card", 0)
        (stillOpen, length after)
    addLink (pSt me) uri
    _ <- press (pSt me) "Save only"
    saved <- contactsOf me
    e <- assertEq "Save only stores a pending, unverified contact" [(ContactPending, False)]
        [ (scState x, scVerified x) | x <- saved ]
    pure (a && b && c && d && e)

testClaimedName :: IO Bool
testClaimedName = do
    me <- mkPeer "claimed"
    (ik, _) <- mkIdentity
    uri <- cardOf ik (Just "[ Send Request ]") []
    addLink (pSt me) uri
    t <- titleOf (pSt me)
    body <- bodyOf (pSt me)
    a <- assertEq "the name is marked claimed and untrusted" True
        ("Claimed name (untrusted" `isInfixOf` body)
    b <- assertEq "a name draws no button and is not in the title" (False, False)
        ('[' `elem` body, "Send" `isInfixOf` t)
    pure (a && b)

testNoConnectionBeforeSend :: IO Bool
testNoConnectionBeforeSend = do
    me <- mkPeer "noconnect"
    (ik, _) <- mkIdentity
    withCounter 47811 $ \count -> do
        uri <- cardOf ik Nothing [InvEndpoint "127.0.0.1" 47811]
        addLink (pSt me) uri
        body <- bodyOf (pSt me)
        threadDelay 500000
        atPreview <- readIORef count
        a <- assertEq "the preview lists the route and connects nowhere" (True, 0)
            ("127.0.0.1:47811" `isInfixOf` body, atPreview)
        pressed <- press (pSt me) "Send Request"
        came <- waitFor 15000 ((> 0) <$> readIORef count)
        b <- assertEq "Send Request connects" (True, True) (pressed, came)
        pure (a && b)

testBlockedRefused :: IO Bool
testBlockedRefused = do
    me <- mkPeer "blocked"
    (ik, _) <- mkIdentity
    block me ik
    uri <- cardOf ik Nothing []
    addLink (pSt me) uri
    opened <- modal (pSt me)
    st <- status (pSt me)
    stored <- contactsOf me
    assertEq "a blocked identity gets no preview and is not stored" (True, True, 0)
        (maybe True (const False) opened, "is blocked" `isInfixOf` st, length stored)

testBlockedAfterPreview :: IO Bool
testBlockedAfterPreview = do
    me <- mkPeer "blocked-late"
    (ik, _) <- mkIdentity
    withCounter 47812 $ \count -> do
        uri <- cardOf ik Nothing [InvEndpoint "127.0.0.1" 47812]
        addLink (pSt me) uri
        block me ik
        pressed <- press (pSt me) "Send Request"
        threadDelay 1000000
        n <- readIORef count
        stored <- contactsOf me
        assertEq "blocked while the preview was open: nothing sent or stored" (True, 0, 0)
            (pressed, n, length stored)

testDetailsSurviveReorder :: IO Bool
testDetailsSurviveReorder = do
    results <- forM ["Accept", "Block"] $ \action -> do
        me <- mkPeer ("reorder-" ++ action)
        first <- mkIdentity
        second <- mkIdentity
        third <- mkIdentity
        sid1 <- addRequest me (fst first) "192.0.2.1"
        _ <- addRequest me (fst second) "192.0.2.2"
        runRuntimeCommand (pSt me) CmdOpenRequests
        v <- viewOf (pSt me) (snd second)
        _ <- press (pSt me) v
        -- While Details is open one request expires and another arrives.
        modifyIORef' (cfgRequests (asConfig (pSt me))) (Map.delete sid1)
        _ <- addRequest me (fst third) "192.0.2.3"
        pressed <- press (pSt me) action
        left <- map prAddress . Map.elems <$> readIORef (cfgRequests (asConfig (pSt me)))
        accepted <- map scFingerprint <$> contactsOf me
        blocked <- map bkX25519Public <$> (storeOf me >>= identityStoreBlocked)
        assertEq (action ++ " acts on the request shown, not on its position")
            ( True, ["192.0.2.3"]
            , if action == "Accept" then ([snd second], []) else ([], [ikX25519Public (fst second)]) )
            (pressed, left, (accepted, blocked))
    pure (and results)

testExpiredWhileOpen :: IO Bool
testExpiredWhileOpen = do
    results <- forM ["Accept", "Block", "Decline"] $ \action -> do
        me <- mkPeer ("expired-" ++ action)
        first <- mkIdentity
        second <- mkIdentity
        sid1 <- addRequest me (fst first) "192.0.2.1"
        _ <- addRequest me (fst second) "192.0.2.2"
        runRuntimeCommand (pSt me) CmdOpenRequests
        v <- viewOf (pSt me) (snd first)
        _ <- press (pSt me) v
        modifyIORef' (cfgRequests (asConfig (pSt me))) (Map.delete sid1)
        pressed <- press (pSt me) action
        left <- Map.size <$> readIORef (cfgRequests (asConfig (pSt me)))
        stored <- contactsOf me
        blocked <- storeOf me >>= identityStoreBlocked
        st <- status (pSt me)
        assertEq (action ++ " on an expired request does nothing to the others") (True, 1, 0, 0, True)
            (pressed, left, length stored, length blocked, "no such request" `isInfixOf` st)
    pure (and results)

-- | UAT-05: what a requester sent before an answer is counted, never shown.
testHeldNotShown :: IO Bool
testHeldNotShown = do
    me <- mkPeer "held-unseen"
    them <- mkIdentity
    sid <- addRequest me (fst them) "192.0.2.1"
    let cfg = asConfig (pSt me)
    held <- maybe (ioError (userError "no request")) (pure . prSession) . Map.lookup sid
        =<< readIORef (cfgRequests cfg)
    modifyIORef' (siHistory held) (peerEntry "12:00" "PAYLOAD-SENT-BEFORE-ACCEPT" :)
    runRuntimeCommand (pSt me) CmdOpenRequests
    listed <- bodyOf (pSt me)
    v <- viewOf (pSt me) (snd them)
    _ <- press (pSt me) v
    detail <- bodyOf (pSt me)
    sessions <- Map.size <$> readIORef (cfgSessions cfg)
    assertEq "a held message is in no list, detail or session" (True, False, 0)
        ("1 message(s) held, not shown." `isInfixOf` detail
        , any ("PAYLOAD-SENT" `isInfixOf`) [listed, detail], sessions)

-- | L22-22: the claimed name in the list and the details, quoted; the
-- warning for a name that is taken, checked again at Accept; two contacts
-- cannot take one name.
testClaimRows :: IO Bool
testClaimRows = do
    me <- mkPeer "claim-rows"
    let cfg = asConfig (pSt me)
        claim sid n = modifyIORef' (cfgRequests cfg) (Map.adjust (\r -> r { prClaimedName = Just n }) sid)
        open them = do
            runRuntimeCommand (pSt me) CmdOpenRequests
            v <- viewOf (pSt me) (snd them)
            _ <- press (pSt me) v
            bodyOf (pSt me)
        nameOf them = map scName . filter ((== snd them) . scFingerprint) <$> contactsOf me
    writeIORef (cfgDisplayName cfg) "Owner"
    dana <- mkIdentity
    addContactRow me (row dana (Just "Dana") ContactAccepted)
    first <- mkIdentity
    sid1 <- addRequest me (fst first) "192.0.2.1"
    bare <- open first
    listedBare <- runRuntimeCommand (pSt me) CmdOpenRequests >> bodyOf (pSt me)
    claim sid1 "dANA"
    listed <- runRuntimeCommand (pSt me) CmdOpenRequests >> bodyOf (pSt me)
    warned <- open first
    whole <- screenFits "details with a clash" (pSt me)
    _ <- press (pSt me) "Accept"
    refused <- nameOf first
    a <- assertEq "no name: said in the details, the list keeps the address" (True, True)
        ("No name sent." `isInfixOf` bare, "from 192.0.2.1" `isInfixOf` listedBare)
    b <- assertEq "quoted claim; warning; a clashing name is not stored" (True, True, True, [Nothing])
        ( "claims \"dANA\"" `isInfixOf` listed
        , "already have a contact named" `isInfixOf` warned && shortFingerprint (snd dana) `isInfixOf` warned
        , whole, refused )
    own <- mkIdentity
    sid2 <- addRequest me (fst own) "192.0.2.2"
    claim sid2 "owner"
    ownWarned <- open own
    _ <- press (pSt me) "Decline"
    declined <- status (pSt me)
    e <- assertEq "Decline says they can ask again" "Declined. They can ask again." declined
    second <- mkIdentity
    sid3 <- addRequest me (fst second) "192.0.2.3"
    claim sid3 (replicate 64 'W')
    _ <- open second
    long <- screenFits "details with a long name" (pSt me)
    taken <- mkIdentity
    addContactRow me (row taken (Just (replicate 64 'w')) ContactAccepted)
    _ <- press (pSt me) "Accept"
    late <- nameOf second
    c <- assertEq "our own name is warned about; a clash that arose after the view is refused"
        (True, True, [Nothing]) ("your own name" `isInfixOf` ownWarned, long, late)
    x <- adoptContactName cfg (snd first) "Sam"
    y <- adoptContactName cfg (snd second) "sam"
    z <- adoptContactName cfg (snd first) "Other"
    d <- assertEq "the second of one name is refused; a stored name is never replaced"
        (Right Nothing, Right (Just (NameTaken (ClashContact (snd first)))), Right (Just NameHeld)) (x, y, z)
    pure (a && b && c && d && e)

-- | Offer a request of the identity to @cfg@, as a finished handshake
-- does: 'True' when admitted.
offerRequest :: AppConfig -> IdentityKey -> IO Bool
offerRequest cfg ik = do
    (near, _) <- newLoopbackPair "offer"
    session <- maybe (ioError (userError "no session")) pure
        =<< initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 9)
    r <- try (addRequestSession cfg (AnyTransport near) session "peer" $ \si -> PendingRequest
        { prX25519 = ikX25519Public ik, prEd25519 = ikEd25519Public ik, prAddress = "192.0.2.1"
        , prSince = 0, prByCard = True, prByNearby = False, prCard = Nothing, prClaimedName = Nothing
        , prSession = si })
    pure (either (\(_ :: SomeException) -> False) (const True) r)

-- | UAT-05: two handshakes of one identity that finish at the same moment
-- give one request.  Control: two identities give two.
testSimultaneousRequests :: IO Bool
testSimultaneousRequests = do
    me <- mkPeer "simultaneous"
    let cfg = asConfig (pSt me)
        race a b = do
            writeIORef (cfgRequests cfg) Map.empty
            go <- newEmptyMVar
            results <- forM [a, b] $ \ik -> do
                done <- newEmptyMVar
                _ <- forkIO (readMVar go >> offerRequest cfg ik >>= putMVar done)
                pure done
            putMVar go ()
            admitted <- length . filter id <$> mapM takeMVar results
            waiting <- Map.size <$> readIORef (cfgRequests cfg)
            pure (admitted, waiting)
    one <- fst <$> mkIdentity
    other <- fst <$> mkIdentity
    same <- replicateM 50 (race one one)
    different <- race one other
    assertEq "one identity: one of the two, every time; two identities: both"
        (replicate 50 (1, 1), (2, 2)) (same, different)

-- | UAT-05: request spam is bounded in all.
testRequestBound :: IO Bool
testRequestBound = do
    me <- mkPeer "request-bound"
    let cfg = asConfig (pSt me)
    taken <- replicateM maxPendingRequests (mkIdentity >>= offerRequest cfg . fst)
    over <- replicateM 3 (mkIdentity >>= offerRequest cfg . fst)
    waiting <- Map.size <$> readIORef (cfgRequests cfg)
    assertEq "the bound is admitted, no more" (True, [False, False, False], maxPendingRequests)
        (and taken, over, waiting)

testLettersDoNothing :: IO Bool
testLettersDoNothing = do
    me <- mkPeer "letters"
    them <- mkIdentity
    _ <- addRequest me (fst them) "192.0.2.1"
    runRuntimeCommand (pSt me) CmdOpenRequests
    v <- viewOf (pSt me) (snd them)
    _ <- press (pSt me) v
    mapM_ (handleDialog (pSt me) . KeyChar) ("abiy1 q" :: String)
    handleDialog (pSt me) KeyEnter
    t <- titleOf (pSt me)
    left <- Map.size <$> readIORef (cfgRequests (asConfig (pSt me)))
    stored <- contactsOf me
    assertEq "typed letters and Enter answer nothing" ("Contact Request", 1, 0) (t, left, length stored)

testEmptyRequests :: IO Bool
testEmptyRequests = do
    st <- mkTestState
    runRuntimeCommand st CmdOpenRequests
    t <- titleOf st
    body <- bodyOf st
    labels <- labelsOf st
    handleDialog st KeyTab
    handleDialog st KeyEnter
    closed <- readIORef (asDialogMode st)
    a <- assertEq "an empty state with Close only, no input field" ("Contact Requests", [], True)
        (t, labels, "No contact requests" `isInfixOf` body)
    b <- assertEq "Close closes it" Nothing closed
    pure (a && b)

-- | Click the button @label@ of the open screen.
click :: AppState -> String -> IO Bool
click st label = do
    lay <- readIORef (asLayout st)
    lns <- maybe [] modalLines <$> modal st
    let wrapped = wrapOverlayLines (wrapWidth lay) lns
        (r0, c0, _, _) = overlayBounds lay (length wrapped)
        needle = "[ " ++ label ++ " ]"
        hits = [ (i, j) | (i, l) <- zip [0 ..] wrapped
                        , Just j <- [findIndex (needle `isPrefixOf`) (suffixes l)] ]
    case hits of
        ((i, j) : _) -> handleNormal st (KeyMouseLeft (r0 + 1 + i) (c0 + 3 + j)) >> pure True
        [] -> pure False
  where
    suffixes l = [ drop k l | k <- [0 .. length l] ]

testMouseOnRequests :: IO Bool
testMouseOnRequests = do
    me <- mkPeer "mouse"
    them <- mkIdentity
    _ <- addRequest me (fst them) "192.0.2.1"
    runRuntimeCommand (pSt me) CmdOpenRequests
    a <- click (pSt me) "View 1"
    t <- titleOf (pSt me)
    b <- click (pSt me) "Accept"
    stored <- map (\c -> (scFingerprint c, scState c)) <$> contactsOf me
    assertEq "View and Accept by mouse" (True, "Contact Request", True, [(snd them, ContactAccepted)])
        (a, t, b, stored)

testOutgoingCancel :: IO Bool
testOutgoingCancel = do
    me <- mkPeer "cancel"
    them <- mkIdentity
    addContactRow me (row them (Just "Dora") ContactPending)
    runRuntimeCommand (pSt me) CmdOpenRequests
    v <- viewOf (pSt me) (snd them)
    _ <- press (pSt me) v
    body <- bodyOf (pSt me)
    labels <- labelsOf (pSt me)
    _ <- press (pSt me) "Cancel request"
    early <- length <$> contactsOf me
    _ <- press (pSt me) "Cancel it now"
    after <- length <$> contactsOf me
    a <- assertEq "outgoing details" (True, ["Send again", "Cancel request", "Back"])
        ("untrusted" `isInfixOf` body, labels)
    b <- assertEq "cancel asks first, then forgets" (1, 0) (early, after)
    pure (a && b)

testCancelAfterAccept :: IO Bool
testCancelAfterAccept = do
    me <- mkPeer "cancel-late"
    them <- mkIdentity
    let c = row them Nothing ContactPending
    addContactRow me c
    runRuntimeCommand (pSt me) CmdOpenRequests
    v <- viewOf (pSt me) (snd them)
    _ <- press (pSt me) v
    _ <- press (pSt me) "Cancel request"
    _ <- acceptPersistentContact (asConfig (pSt me)) c
    pressed <- press (pSt me) "Cancel it now"
    stored <- map scState <$> contactsOf me
    assertEq "accepted while the screen was open: not removed" (True, [ContactAccepted]) (pressed, stored)

testPendingNotOffered :: IO Bool
testPendingNotOffered = do
    me <- mkPeer "offered"
    ok <- mkIdentity
    waiting <- mkIdentity
    addContactRow me (row ok (Just "Ann") ContactAccepted) { scCapability = BS.replicate 32 4 }
    addContactRow me (row waiting (Just "Pete") ContactPending)
    runRuntimeCommand (pSt me) CmdOpenNewConversation
    t <- titleOf (pSt me)
    body <- bodyOf (pSt me)
    labels <- labelsOf (pSt me)
    a <- assertEq "New Conversation offers accepted contacts only" ("New Conversation", True, False)
        (t, shortFingerprint (snd ok) `isInfixOf` body, shortFingerprint (snd waiting) `isInfixOf` body)
    b <- assertEq "one chat button, and Add Contact" (["Chat 1"], True)
        (filter ("Chat " `isPrefixOf`) labels, "Add Contact" `elem` labels)
    c <- assertEq "verification is shown as its own word" True ("unverified" `isInfixOf` body)
    pure (a && b && c)

testStaleChatRefused :: IO Bool
testStaleChatRefused = do
    me <- mkPeer "stale"
    them <- mkIdentity
    addContactRow me (row them Nothing ContactAccepted)
    runRuntimeCommand (pSt me) CmdOpenNewConversation
    _ <- removePersistentContact (asConfig (pSt me)) (snd them)
    pressed <- press (pSt me) "Chat 1"
    st <- status (pSt me)
    n <- Map.size <$> readIORef (cfgSessions (asConfig (pSt me)))
    assertEq "a contact removed while the list was open is not opened" (True, True, 0)
        (pressed, "Not an accepted contact" `isInfixOf` st, n)

testVerifyPending :: IO Bool
testVerifyPending = do
    me <- mkPeer "verify-pending"
    them <- mkIdentity
    addContactRow me (row them Nothing ContactPending)
    let cfg = asConfig (pSt me)
        Fingerprint b = snd them
    sid <- addTestSession cfg "waiting"
    modifyIORef' (cfgSessionPeers cfg) (Map.insert sid b)
    lns <- verifyOverlayLines (pSt me)
    assertEq "no safety number for a pending contact" (False, True)
        (any ("Safety Number" `isInfixOf`) lns, any ("has not accepted" `isInfixOf`) lns)

testVerifyNothing :: IO Bool
testVerifyNothing = do
    st <- mkTestState
    lns <- verifyOverlayLines st
    assertEq "Verify with nothing selected says what to select" True
        (any ("accepted contact" `isInfixOf`) lns)

testLockAtAddContact :: IO Bool
testLockAtAddContact = do
    me <- mkPeer "lock"
    tmp <- getProjectTmpDir
    saved <- currentOptions
    setOptions saved
        { optIdentityStore = Just (tmp </> "contacts-screens" </> "lock.store"), optPassphraseFile = Nothing }
    runRuntimeCommand (pSt me) CmdAddContact
    writeIORef (asDialogBuf (pSt me)) "umbravox://card#00"
    handleDialog (pSt me) KeyCtrlL
    setOptions saved
    covered <- screenCovered (pSt me)
    dlg <- readIORef (asDialogMode (pSt me))
    buf <- readIORef (asDialogBuf (pSt me))
    assertEq "Ctrl+L at Add Contact covers, closes it and drops the text" (True, Nothing, "") (covered, dlg, buf)

-- | Whether @lns@ show whole in a dialog at 80x24.
fits :: [String] -> Bool
fits lns = length wrapped <= h - 2 && all ((<= w - 3) . displayWidth) wrapped
  where
    lay = calcLayout 24 80
    wrapped = wrapOverlayLines (wrapWidth lay) lns
    (_, _, w, h) = overlayBounds lay (length wrapped)

screenFits :: String -> AppState -> IO Bool
screenFits what st = do
    m <- modal st
    assertEq (what ++ " is whole at 80x24") (Just True) (fits . modalLines <$> m)

-- | Every View button of every page.
allViews :: AppState -> IO [Int]
allViews st = do
    labels <- labelsOf st
    ok <- screenFits "a page of Contact Requests" st
    let here = mapMaybe number labels
    more <- if ok then press st "Next" else pure False
    (here ++) <$> if more then allViews st else pure []
  where
    number l = case words l of
        ["View", n] -> Just (read n)
        _ -> Nothing

testScreensFit :: IO Bool
testScreensFit = do
    me <- mkPeer "fit"
    (ik, _) <- mkIdentity
    let long = replicate 60 'W'
        -- The longest hosts a card of four addresses has room for.
        host k = replicate 70 'h' ++ show (k :: Int)
    uri <- cardOf ik (Just (replicate 32 'N')) [ InvEndpoint (host k) 65535 | k <- [1 .. 4] ]
    writeIORef (cfgOffline (asConfig (pSt me))) True
    addLink (pSt me) uri
    a <- screenFits "the longest card preview" (pSt me)
    handleDialog (pSt me) KeyEscape
    incoming <- forM [1 .. 16 :: Int] $ \_ -> do
        them <- mkIdentity
        _ <- addRequest me (fst them) long
        pure them
    outgoing <- forM [1 .. 9 :: Int] $ \_ -> do
        them <- mkIdentity
        addContactRow me (row them (Just (replicate 32 'N')) ContactPending)
        pure them
    accepted <- forM [1 .. 9 :: Int] $ \_ -> do
        them <- mkIdentity
        addContactRow me (row them (Just (replicate 32 'N')) ContactAccepted)
        pure them
    runRuntimeCommand (pSt me) CmdOpenRequests
    views <- allViews (pSt me)
    b <- assertEq "every request is reachable by paging" [1 .. length incoming + length outgoing]
        (sort views)
    runRuntimeCommand (pSt me) CmdOpenRequests
    _ <- press (pSt me) "View 1"
    c <- screenFits "Incoming Request Details" (pSt me)
    runRuntimeCommand (pSt me) CmdOpenRequests
    _ <- press (pSt me) "Next"
    _ <- press (pSt me) "Next"
    _ <- press (pSt me) "View 17"
    d <- screenFits "Outgoing Request" (pSt me)
    _ <- press (pSt me) "Cancel request"
    e <- screenFits "Cancel Request" (pSt me)
    runRuntimeCommand (pSt me) CmdOpenNewConversation
    f <- screenFits "New Conversation" (pSt me)
    _ <- press (pSt me) "Next"
    second <- labelsOf (pSt me)
    g <- assertEq "the other contacts are on the next page"
        ["Chat 7", "Chat 8", "Chat 9"] (filter ("Chat " `isPrefixOf`) second)
    h <- assertEq "a long pasted link keeps [ OK ] on screen" True
        (fits (promptOverlayLines "" (replicate 1100 'f')))
    pure (a && b && c && d && e && f && g && h && length accepted == 9)

-- | An expired or future-dated card names the date, offers nothing and
-- stores nothing, on every path (D22-14).
testDatedCards :: IO Bool
testDatedCards = do
    now <- currentCardMinute
    let day = 1440
    results <- forM [ ("expired", CardDates (now - 3 * day) (now - day), "Card expired on")
                    , ("future", CardDates (now + day) (now + 2 * day), "Card is dated") ] $
        \(kind, dates, says) -> do
            me <- mkPeer ("dated-" ++ kind)
            (ik, _) <- mkIdentity
            uri <- datedCardOf ik dates Nothing []
            addLink (pSt me) uri
            body <- bodyOf (pSt me)
            labels <- labelsOf (pSt me)
            fitted <- screenFits ("the " ++ kind ++ " card screen") (pSt me)
            a <- assertEq (kind ++ " card: the date is named, only Close")
                (True, True, []) (says `isInfixOf` body, "this device says" `isInfixOf` body, labels)
            runRuntimeCommand (pSt me) (CmdConnectCard uri)
            viaCommand <- status (pSt me)
            addContactFromCard (pSt me) [] uri
            stored <- contactsOf me
            b <- assertEq (kind ++ " card: the command and a save are refused too") (True, 0)
                (says `isInfixOf` viaCommand, length stored)
            pure (a && b && fitted)
    pure (and results)

-- | A local address is listed unticked and is stored only when ticked.
testLocalTicks :: IO Bool
testLocalTicks = do
    let near = InvEndpoint "10.77.0.2" 7853
        far = InvEndpoint "192.168.1.9" 7853
    (ik, _) <- mkIdentity
    uri <- cardOf ik Nothing [near, far]
    plain <- mkPeer "unticked"
    addLink (pSt plain) uri
    body <- bodyOf (pSt plain)
    a <- assertEq "local addresses are marked and unticked" (True, True)
        ("[ ] 1 10.77.0.2:7853 local network" `isInfixOf` body, "[ ] 2 192.168.1.9" `isInfixOf` body)
    _ <- press (pSt plain) "Save only"
    none <- map scEndpoints <$> contactsOf plain
    b <- assertEq "unticked: no address stored" [[]] none
    ticked <- mkPeer "ticked"
    addLink (pSt ticked) uri
    _ <- press (pSt ticked) "Tick 2"
    shown <- bodyOf (pSt ticked)
    fitted <- screenFits "a card with two local addresses" (pSt ticked)
    _ <- press (pSt ticked) "Save only"
    one <- map scEndpoints <$> contactsOf ticked
    c <- assertEq "only the ticked address is stored" (True, [[far]]) ("[x] 2 192.168.1.9" `isInfixOf` shown, one)
    pure (a && b && c && fitted)

-- | A link of the removed invitations is refused with advice to ask for a
-- contact card: nothing is stored or dialled, at Add Contact or at the
-- typed-address prompt (D22-27).
testOldInviteLink :: IO Bool
testOldInviteLink = do
    me <- mkPeer "old-invite"
    let link = "umbravox://invite#55564940563101"
    addLink (pSt me) (" " ++ link)
    body <- bodyOf (pSt me)
    labels <- labelsOf (pSt me)
    a <- assertEq "Add Contact: a refusal that asks for a card, only Close" (True, True, [])
        ("no longer used" `isInfixOf` body, "contact card" `isInfixOf` body, labels)
    fitted <- screenFits "the old invitation screen" (pSt me)
    handleDialog (pSt me) KeyEscape
    handleNewConnDlg (pSt me) (KeyChar '2')
    writeIORef (asDialogBuf (pSt me)) link
    handleDialog (pSt me) KeyEnter
    st <- status (pSt me)
    stored <- contactsOf me
    n <- Map.size <$> readIORef (cfgSessions (asConfig (pSt me)))
    b <- assertEq "typed-address prompt: refused, not dialled, nothing stored" (True, False, 0, 0)
        ("contact card" `isInfixOf` st, "Connecting" `isInfixOf` st, length stored, n)
    pure (a && b && fitted)

-- | A card link of an earlier version is refused with the advice to ask for
-- a new one, and nothing is stored.
testOldCardLink :: IO Bool
testOldCardLink = do
    me <- mkPeer "old-card"
    link <- maybe (ioError (userError "no link")) pure
        (encodeLink LinkCard (strToBS "UVCARD\x02" <> BS.replicate 180 1))
    addLink (pSt me) link
    st <- status (pSt me)
    stored <- contactsOf me
    assertEq "an old card: told to ask for a new one, nothing stored"
        ("This invitation was made by an older version: ask for a new one", 0) (st, length stored)

-- | A contact's row with everything a card must never change.
keptRow :: (IdentityKey, Fingerprint) -> ContactState -> StoredContact
keptRow them state = (row them (Just "Local Ann") state)
    { scEndpoints = [InvEndpoint "old.example" 7853]
    , scVerified = state == ContactAccepted
    , scCapability = if state == ContactAccepted then BS.replicate 32 3 else BS.empty
    , scRelays = [InvRelay "relay.example" 7854 (BS.replicate 32 5)] }

-- | A card with a stored contact's keys updates its addresses only when
-- "Update addresses" is pressed, and nothing else; no connection is made.
testUpdateAddresses :: IO Bool
testUpdateAddresses = do
    results <- forM [("accepted", ContactAccepted), ("pending", ContactPending)] $ \(kind, state) -> do
        me <- mkPeer ("update-" ++ kind)
        them <- mkIdentity
        addContactRow me (keptRow them state)
        was <- contactsOf me
        withCounter 47813 $ \count -> do
            let new = [InvEndpoint "127.0.0.1" 47813, InvEndpoint "new.example" 7853]
            uri <- cardOf (fst them) (Just "Claimed Other") new
            addLink (pSt me) uri
            body <- bodyOf (pSt me)
            labels <- labelsOf (pSt me)
            fitted <- screenFits ("the " ++ kind ++ " contact's card") (pSt me)
            a <- assertEq (kind ++ ": said to be stored, the update offered") (True, True)
                ( (if state == ContactAccepted then "Already your contact" else "Saved already") `isInfixOf` body
                , "Update addresses" `elem` labels )
            handleDialog (pSt me) KeyEscape
            untouched <- contactsOf me
            b <- assertEq (kind ++ ": closing changes nothing") was untouched
            addLink (pSt me) uri
            pressed <- press (pSt me) "Update addresses"
            threadDelay 500000
            now <- contactsOf me
            n <- readIORef count
            -- A pending row also takes the newer card's token.
            let token r = if state == ContactPending then BS.replicate 16 9 else scCardToken r
            c <- assertEq (kind ++ ": only the addresses change, nothing is connected")
                (True, map (\r -> r { scEndpoints = new, scCardToken = token r }) was, 0) (pressed, now, n)
            pure (a && b && c && fitted)
    pure (and results)

-- | Other keys, a blocked identity, an expired card and a card with no
-- address change nothing.
testUpdateRefused :: IO Bool
testUpdateRefused = do
    me <- mkPeer "update-refused"
    them <- mkIdentity
    (other, _) <- mkIdentity
    addContactRow me (keptRow them ContactAccepted)
    was <- contactsOf me
    now <- currentCardMinute
    let new = [InvEndpoint "new.example" 7853]
    stranger <- cardOf other (Just "Local Ann") new
    addLink (pSt me) stranger
    strangerLabels <- labelsOf (pSt me)
    a <- assertEq "other keys: no update offered" False ("Update addresses" `elem` strangerLabels)
    handleDialog (pSt me) KeyEscape
    old <- datedCardOf (fst them) (CardDates (now - 3000) (now - 1500)) Nothing new
    addLink (pSt me) old
    oldBody <- bodyOf (pSt me)
    oldLabels <- labelsOf (pSt me)
    handleDialog (pSt me) KeyEscape
    updateContactAddresses (pSt me) [] old
    b <- assertEq "expired: no update offered or made" (True, False, was)
        . (,,) ("Card valid until" `isInfixOf` oldBody) ("Update addresses" `elem` oldLabels)
        =<< contactsOf me
    bare <- cardOf (fst them) Nothing []
    addLink (pSt me) bare
    bareLabels <- labelsOf (pSt me)
    handleDialog (pSt me) KeyEscape
    updateContactAddresses (pSt me) [] bare
    let relayed = [InvRelay "relay.invalid" 7855 (BS.replicate 32 7)]
    c <- assertEq "relay only: the update is offered and changes the relays alone"
        (True, map (\r -> r { scRelays = relayed }) was)
        . (,) ("Update addresses" `elem` bareLabels) =<< contactsOf me
    good <- cardOf (fst them) Nothing new
    addLink (pSt me) good
    block me (fst them)
    pressed <- press (pSt me) "Update addresses"
    stored <- contactsOf me
    addLink (pSt me) good
    after <- modal (pSt me)
    d <- assertEq "blocked while open: stays blocked and removed, then no preview" (True, 0, True)
        (pressed, length stored, maybe True ((/= "Contact Card") . mdTitle) after)
    pure (a && b && c && d)

-- | A local address of the new card is stored only when ticked.
testUpdateTicks :: IO Bool
testUpdateTicks = do
    me <- mkPeer "update-ticks"
    them <- mkIdentity
    addContactRow me (keptRow them ContactAccepted)
    let near = InvEndpoint "10.77.0.2" 7853
        far = InvEndpoint "new.example" 7853
    uri <- cardOf (fst them) Nothing [near, far]
    addLink (pSt me) uri
    _ <- press (pSt me) "Update addresses"
    plain <- map scEndpoints <$> contactsOf me
    addLink (pSt me) uri
    _ <- press (pSt me) "Tick 1"
    _ <- press (pSt me) "Update addresses"
    ticked <- map scEndpoints <$> contactsOf me
    assertEq "unticked local address left out, ticked one stored" ([[far]], [[near, far]]) (plain, ticked)
