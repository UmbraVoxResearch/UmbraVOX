-- SPDX-License-Identifier: Apache-2.0
-- | Manage Contacts, Blocked Contacts and Share My Card (A7 part 3):
-- actions keyed by fingerprint and rechecked when run, confirmations,
-- Block and Unblock, the alias, the card pages and every screen at 80x24.
module Test.TUI.ContactsManage (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (elemIndex, isInfixOf, isPrefixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Text.Printf (printf)

import Test.TUI.Contacts hiding (runTests)
import Test.TUI.Screens (shot, textAt)
import Test.TUI.Sim.Util (addTestSession, mkTestState, usePlaceholderRelay)
import Test.Util (assertEq, getProjectTmpDir, withLoopback)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.Chat.Contacts (Contact(..), contactListFromList, contactListToList)
import UmbraVox.Network.Listener (closeListener)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.TUI.Dialog (verifyOverlayLines)
import UmbraVox.TUI.Input (handleNormal)
import UmbraVox.TUI.Render (render)
import UmbraVox.App.Startup (removePersistentContact)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (ContactCard(..), currentCardMinute, parseContactCardURI)
import UmbraVox.Identity.Pin
    (Fingerprint(..), InvEndpoint(..), identityFingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    ( ContactState(..), StoredContact(..), identityStoreBlocked, identityStoreCardToken
    , identityStoreUnblock, BlockedKey(..), identityStoreSetSetting, identityStoreSetting )
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.Network.TransportClass (AnyTransport(..))
import UmbraVox.Protocol.QRCode (generateSafetyNumber, renderSafetyNumber)
import UmbraVox.App.KnockKeys (knockPolicyForStop)
import UmbraVox.Identity.CardLease (identityStoreLiveCardToken)
import UmbraVox.Protocol.Handshake (KnockPolicy(..))
import UmbraVox.TUI.Actions.Session (SendResult, localSenderId, sendOrQueue)
import UmbraVox.TUI.ContactCard (contactCardLink, contactCardURIFor)
import UmbraVox.TUI.Input (handleDialog)
import UmbraVox.TUI.RuntimeCommand (commandForMenuItem, runRuntimeCommand)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, startListenerIfNeeded)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[contacts-manage] manage, verify, rename, remove, block, unblock, share"
    and <$> sequence
        [ testMenus, testPendingLimits, testTitles, testKeyedByFingerprint, testSameName, testStaleDetail
        , testVerify, testVerifyStale, testRename, testRemove, testBlock, testBlockInFlight, testUnblock
        , testShare, testShareNeedsStore, testNewCard, testCardLease, testLock, testMouse, testScreensFit
        , testChatNames, testSameShownNames, testLookalikeNames, testSideRename, testNamesNotLogged
        , testHostileName, testLongName, testStartupListenerQuiet ]

fpHex :: Fingerprint -> String
fpHex (Fingerprint b) = concatMap (printf "%02x") (BS.unpack b)

-- | Open Manage Contacts and the details of @fp@.
manage :: Peer -> Fingerprint -> IO Bool
manage p fp = do
    runRuntimeCommand (pSt p) CmdManageContacts
    body <- bodyOf (pSt p)
    case [ takeWhile (/= '.') l | l <- lines body, shortFingerprint fp `isInfixOf` l ] of
        (n : _) -> press (pSt p) ("View " ++ n)
        [] -> pure False

withContactOf :: String -> ContactState -> (Peer -> (IdentityKey, Fingerprint) -> IO a) -> IO a
withContactOf name state act = do
    me <- mkPeer name
    them <- mkIdentity
    addContactRow me (row them (Just "Ann") state)
    act me them

verifiedOf :: Peer -> IO [Bool]
verifiedOf p = map scVerified <$> contactsOf p

-- | Without an identity store there is no card to show.
testShareNeedsStore :: IO Bool
testShareNeedsStore = do
    st <- mkTestState
    runRuntimeCommand st CmdShowContactCard
    opened <- modal st
    said <- status st
    assertEq "no store: said so, no card screen" (True, True)
        (null opened, "needs the identity store" `isInfixOf` said)

testMenus :: IO Bool
testMenus = do
    let contacts = menuTabItems MenuContacts
        identity = menuTabItems MenuIdentity
    a <- assertEq "F4 holds management, not Verify"
        ["Invite Someone", "I Have an Invitation or Code", "Invitations", "Connection", "Compare Safety Number"
        , "Add Contact", "Find Nearby", "Contact Requests", "Manage Contacts", "Blocked Contacts"
        , "Remove Contact", "Reconnect Contacts", "Reconnect all"]
        contacts
    b <- assertEq "Identity shares the card instead of Create Invitation" (True, False)
        ("Share My Card" `elem` identity, "Create Invitation" `elem` identity)
    c <- assertEq "menu rows run Share My Card and Add Contact"
        (Just CmdShowContactCard, Just CmdAddContact)
        -- By its label: the strict profile leaves refused rows out.
        ( elemIndex "Share My Card" identity >>= commandForMenuItem MenuIdentity
        , elemIndex "Add Contact" contacts >>= commandForMenuItem MenuContacts )
    pure (a && b && c)

testPendingLimits :: IO Bool
testPendingLimits = do
    a <- withContactOf "m-accepted" ContactAccepted $ \me them -> do
        _ <- manage me (snd them)
        labels <- labelsOf (pSt me)
        assertEq "an accepted contact's actions"
            ["Open Chat", "Reconnect", "Rename", "Verify", "Remove", "Block", "Back"] labels
    b <- withContactOf "m-pending" ContactPending $ \me them -> do
        _ <- manage me (snd them)
        labels <- labelsOf (pSt me)
        assertEq "a pending contact has no Open Chat and no Verify"
            ["Rename", "Remove", "Block", "Back"] labels
    pure (a && b)

testTitles :: IO Bool
testTitles = do
    me <- mkPeer "m-titles"
    them <- mkIdentity
    addContactRow me (row them (Just "[ Block now ]") ContactAccepted)
    _ <- manage me (snd them)
    t <- titleOf (pSt me)
    body <- bodyOf (pSt me)
    assertEq "a stored name draws no button and is in no title" ("Manage Contact", False)
        (t, '[' `elem` body)

testKeyedByFingerprint :: IO Bool
testKeyedByFingerprint = withContactOf "m-keyed" ContactAccepted $ \me them -> do
    _ <- manage me (snd them)
    _ <- press (pSt me) "Remove"
    others <- forM [1 .. 3 :: Int] $ \_ -> do
        other <- mkIdentity
        addContactRow me (row other Nothing ContactAccepted)
        pure (snd other)
    _ <- press (pSt me) "Remove now"
    left <- map scFingerprint <$> contactsOf me
    assertEq "the contact shown is removed, whatever the list holds now" (True, False, 3)
        (all (`elem` left) others, snd them `elem` left, length left)

-- | UAT-01: two identities with one display name stay two contacts, each
-- listed and opened by its own fingerprint; removing one keeps the other.
testSameName :: IO Bool
testSameName = do
    me <- mkPeer "m-samename"
    one <- mkIdentity
    two <- mkIdentity
    mapM_ (\who -> addContactRow me (row who (Just "Alex") ContactAccepted)) [one, two]
    names <- map scName <$> contactsOf me
    runRuntimeCommand (pSt me) CmdManageContacts
    body <- bodyOf (pSt me)
    let listed = map (\who -> shortFingerprint (snd who) `isInfixOf` body) [one, two]
    opened <- manage me (snd two)
    detail <- bodyOf (pSt me)
    _ <- press (pSt me) "Remove"
    _ <- press (pSt me) "Remove now"
    left <- map scFingerprint <$> contactsOf me
    assertEq "one name, two contacts, each by its fingerprint"
        ([Just "Alex", Just "Alex"], [True, True], True, True, False, [snd one])
        ( names, listed, opened, take 4 (fpHex (snd two)) `isInfixOf` detail
        , take 4 (fpHex (snd one)) `isInfixOf` detail && fpHex (snd one) `isInfixOf` filter (/= ':') detail
        , left )

testStaleDetail :: IO Bool
testStaleDetail = do
    results <- forM ["Open Chat", "Rename", "Verify", "Remove", "Block"] $ \action ->
        withContactOf ("m-stale-" ++ take 3 action) ContactAccepted $ \me them -> do
            _ <- manage me (snd them)
            _ <- removePersistentContact (asConfig (pSt me)) (snd them)
            pressed <- press (pSt me) action
            st <- status (pSt me)
            blocked <- storeOf me >>= identityStoreBlocked
            sessions <- Map.size <$> readIORef (cfgSessions (asConfig (pSt me)))
            dlg <- readIORef (asDialogMode (pSt me))
            assertEq (action ++ " on a contact that is gone does nothing") (True, True, 0, 0, False)
                ( pressed, "gone" `isInfixOf` st || "Not an accepted" `isInfixOf` st
                , length blocked, sessions, "Prompt" `isInfixOf` show dlg )
    pure (and results)

testVerify :: IO Bool
testVerify = withContactOf "m-verify" ContactAccepted $ \me them -> do
    let cfg = asConfig (pSt me)
    _ <- manage me (snd them)
    _ <- press (pSt me) "Verify"
    body <- bodyOf (pSt me)
    mine <- readIORef (cfgIdentity cfg)
    own <- maybe (ioError (userError "no identity")) pure mine
    ownFp <- fingerprintOf own
    let Fingerprint a = ownFp
        Fingerprint b = snd them
        number = renderSafetyNumber (generateSafetyNumber a b)
    n <- assertEq "the safety number of both identities is shown" True
        (all (`isInfixOf` body) number)
    f <- assertEq "and the whole fingerprint" True
        (fpHex (snd them) `isInfixOf` filter (`notElem` (" :\n" :: String)) body)
    handleDialog (pSt me) KeyEnter
    handleDialog (pSt me) (KeyChar 'y')
    before <- verifiedOf me
    v0 <- assertEq "Enter and letters verify nothing" [False] before
    _ <- press (pSt me) "Mark Verified"
    after <- verifiedOf me
    v1 <- assertEq "Mark Verified marks" [True] after
    _ <- press (pSt me) "Verify"
    _ <- press (pSt me) "They differ"
    t <- titleOf (pSt me)
    differ <- verifiedOf me
    v2 <- assertEq "a mismatch removes the mark" ("Not Verified", [False]) (t, differ)
    said <- bodyOf (pSt me)
    v3 <- assertEq "and says what to do next" True
        (("Ask them again over another channel and compare once more; if it still differs, "
            ++ "someone may be in between.") `isInfixOf` unwords (lines said))
    v4 <- screenFits "Not Verified" (pSt me)
    pure (n && f && v0 && v1 && v2 && v3 && v4)
  where
    fingerprintOf ik = do
        m <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
        maybe (ioError (userError "no fingerprint")) pure m

testVerifyStale :: IO Bool
testVerifyStale = do
    a <- withContactOf "m-verify-pending" ContactAccepted $ \me them -> do
        _ <- manage me (snd them)
        _ <- press (pSt me) "Verify"
        _ <- removePersistentContact (asConfig (pSt me)) (snd them)
        addContactRow me (row them Nothing ContactPending)
        _ <- press (pSt me) "Mark Verified"
        marks <- verifiedOf me
        st <- status (pSt me)
        assertEq "pending since the screen opened: not marked" ([False], True)
            (marks, "Not accepted" `isInfixOf` st)
    b <- withContactOf "m-verify-own" ContactAccepted $ \me them -> do
        _ <- manage me (snd them)
        _ <- press (pSt me) "Verify"
        (other, _) <- mkIdentity
        writeIORef (cfgIdentity (asConfig (pSt me))) (Just other)
        _ <- press (pSt me) "Mark Verified"
        marks <- verifiedOf me
        assertEq "our identity changed since the number was shown: not marked" [False] marks
    pure (a && b)

testRename :: IO Bool
testRename = withContactOf "m-rename" ContactAccepted $ \me them -> do
    let st = pSt me
        typeName s = do
            _ <- manage me (snd them)
            _ <- press st "Rename"
            writeIORef (asDialogBuf st) s
            handleDialog st KeyEnter
    typeName "Zed-the-alias"
    back <- titleOf st
    r <- assertEq "Rename returns to the contact" "Manage Contact" back
    named <- contactsOf me
    a <- assertEq "the alias is stored and verifies nothing"
        [(Just "Zed-the-alias", False, ContactAccepted)]
        [ (scName c, scVerified c, scState c) | c <- named ]
    typeName "   "
    kept <- map scName <$> contactsOf me
    b <- assertEq "an empty name changes nothing" [Just "Zed-the-alias"] kept
    store <- storeOf me
    usePlaceholderRelay (asConfig st)
    uri <- contactCardURIFor st store False >>= either (ioError . userError) (pure . fst)
    card <- parseContactCardURI uri
    c <- assertEq "our card carries our name, never an alias" (Just (Just "testuser")) (ccName <$> card)
    pure (r && a && b && c)

-- | A live session with @fp@ whose far end can tell when it is closed.
liveSessionWith :: Peer -> Fingerprint -> Int -> (IO Bool -> IO a) -> IO a
liveSessionWith p (Fingerprint fp) port act =
    bracket (TCP.listenOn port) TCP.closeListener $ \listener -> do
        near <- TCP.connect "127.0.0.1" port
        far <- TCP.accept listener
        let cfg = asConfig (pSt p)
        sid <- addTestSession cfg "live"
        modifyIORef' (cfgSessions cfg) (Map.adjust (\si -> si { siTransport = Just (AnyTransport near) }) sid)
        modifyIORef' (cfgSessionPeers cfg) (Map.insert sid fp)
        r <- act $ do
            got <- timeout 3000000 (try (TCP.recv far 1))
            pure $ case got of
                Nothing -> False
                Just (Left (_ :: SomeException)) -> True
                Just (Right bytes) -> BS.null bytes
        TCP.close far
        pure r

testRemove :: IO Bool
testRemove = withContactOf "m-remove" ContactAccepted $ \me them ->
    liveSessionWith me (snd them) 47821 $ \closed -> do
        _ <- manage me (snd them)
        _ <- press (pSt me) "Remove"
        handleDialog (pSt me) KeyEnter
        early <- length <$> contactsOf me
        _ <- press (pSt me) "Remove now"
        after <- length <$> contactsOf me
        blocked <- storeOf me >>= identityStoreBlocked
        gone <- closed
        assertEq "Remove asks first, forgets, closes the session, blocks nothing"
            (1, 0, 0, True) (early, after, length blocked, gone)

testBlock :: IO Bool
testBlock = do
    me <- mkPeer "m-block"
    them <- mkIdentity
    other <- mkIdentity
    withCounter 47822 $ \count -> liveSessionWith me (snd them) 47823 $ \closed -> do
        let ep = [InvEndpoint "127.0.0.1" 47822]
        addContactRow me (row them (Just "Eve") ContactAccepted) { scEndpoints = ep }
        _ <- addRequest me (fst them) "192.0.2.9"
        _ <- addRequest me (fst other) "192.0.2.8"
        _ <- manage me (snd them)
        _ <- press (pSt me) "Block"
        early <- length <$> (storeOf me >>= identityStoreBlocked)
        _ <- press (pSt me) "Block now"
        blocked <- map bkX25519Public <$> (storeOf me >>= identityStoreBlocked)
        stored <- length <$> contactsOf me
        waiting <- map prAddress . Map.elems <$> readIORef (cfgRequests (asConfig (pSt me)))
        gone <- closed
        a <- assertEq "Block asks first, removes, closes the session and its request"
            (0, [ikX25519Public (fst them)], 0, ["192.0.2.8"], True)
            (early, blocked, stored, waiting, gone)
        connectToContact (pSt me) (snd them)
        uri <- cardOf (fst them) Nothing ep
        addLink (pSt me) uri
        opened <- modal (pSt me)
        threadDelay 1000000
        n <- readIORef count
        b <- assertEq "blocked: no preview, no dial, no connection" (True, 0, 0)
            (maybe True (const False) opened, n, stored)
        pure (a && b)

blockedView :: Peer -> IO Bool
blockedView p = do
    runRuntimeCommand (pSt p) CmdBlockedContacts
    press (pSt p) "View 1"

-- | UAT-11: a message that is being sent when the contact is blocked does
-- not reach them.  The send waits on the session's lock while Block runs;
-- the control is the same held send without a block, which arrives.
testBlockInFlight :: IO Bool
testBlockInFlight = do
    control <- held "m-flight-control" 47824 (\_ _ -> pure ())
    blockedRun <- held "m-flight" 47825 $ \me them -> do
        _ <- manage me them
        _ <- press (pSt me) "Block"
        _ <- press (pSt me) "Block now"
        pure ()
    a <- assertEq "control: a held send reaches the peer" False control
    b <- assertEq "a send held across Block never reaches the blocked peer" True blockedRun
    pure (a && b)
  where
    -- True when the far end saw only the close.
    held name port act = withContactOf name ContactAccepted $ \me (_, fp) ->
        liveSessionWith me fp port $ \closed -> do
            let cfg = asConfig (pSt me)
            (sid, si) <- maybe (ioError (userError "no session")) pure . listToMaybe . Map.toList
                =<< readIORef (cfgSessions cfg)
            sId <- localSenderId cfg
            takeMVar (siSessionLock si)
            done <- newEmptyMVar
            _ <- forkIO $ do
                _ <- try (sendOrQueue cfg sid sId si (BC.pack "in flight"))
                    :: IO (Either SomeException SendResult)
                putMVar done ()
            threadDelay 100000
            _ <- act me fp
            putMVar (siSessionLock si) ()
            finished <- timeout 3000000 (takeMVar done)
            unless (finished == Just ()) (ioError (userError "the send did not end"))
            closed

testUnblock :: IO Bool
testUnblock = do
    me <- mkPeer "m-unblock"
    them <- mkIdentity
    runRuntimeCommand (pSt me) CmdBlockedContacts
    empty <- bodyOf (pSt me)
    a <- assertEq "an empty list says so" True ("Nobody is blocked" `isInfixOf` empty)
    block me (fst them)
    _ <- blockedView me
    body <- bodyOf (pSt me)
    b <- assertEq "details show the whole fingerprint" True
        (fpHex (snd them) `isInfixOf` filter (`notElem` (" :\n" :: String)) body)
    _ <- press (pSt me) "Unblock"
    asks <- bodyOf (pSt me)
    u <- assertEq "what unblocking does" True
        ("Unblocking lets them ask again; it does not make them a contact." `isInfixOf` unwords (lines asks))
    early <- length <$> (storeOf me >>= identityStoreBlocked)
    _ <- press (pSt me) "Unblock now"
    blocked <- length <$> (storeOf me >>= identityStoreBlocked)
    stored <- length <$> contactsOf me
    sessions <- Map.size <$> readIORef (cfgSessions (asConfig (pSt me)))
    c <- assertEq "Unblock asks first and restores no contact or session" (1, 0, 0, 0)
        (early, blocked, stored, sessions)
    block me (fst them)
    _ <- blockedView me
    _ <- press (pSt me) "Unblock"
    store <- storeOf me
    _ <- identityStoreUnblock store (ikX25519Public (fst them))
    _ <- press (pSt me) "Unblock now"
    st <- status (pSt me)
    d <- assertEq "an entry gone meanwhile is reported" True ("not blocked" `isInfixOf` st)
    pure (a && b && u && c && d)

-- | The link as the pages of Share My Card show it.
shownLink :: AppState -> IO String
shownLink st = do
    body <- lines <$> bodyOf st
    let part = concat (drop 1 (dropWhile (not . ("Link, part " `isPrefixOf`)) body))
    more <- press st "Next"
    if more then (part ++) <$> shownLink st else pure part

longEndpoints :: [InvEndpoint]
longEndpoints = [ InvEndpoint (replicate 70 'h' ++ show k) 65535 | k <- [1 .. 4 :: Int] ]

testShare :: IO Bool
testShare = do
    me <- mkPeer "m-share"
    let st = pSt me
    writeIORef (cfgAdvertisedEndpoints (asConfig st)) longEndpoints
    runRuntimeCommand st CmdShowContactCard
    t <- titleOf st
    link <- shownLink st
    store <- storeOf me
    token <- identityStoreCardToken store
    card <- parseContactCardURI link
    a <- assertEq "the pages join to the card's link, which is in no title"
        ("Share My Card", Just (token, longEndpoints)) (t, (\c -> (ccToken c, ccEndpoints c)) <$> card)
    mik <- readIORef (cfgIdentity (asConfig st))
    ik <- maybe (ioError (userError "no identity")) pure mik
    secrets <- mapM toByteString [ikEd25519Secret ik, ikX25519Secret ik]
    b <- assertEq "no private key is in the link" [False, False]
        [ concatMap (printf "%02x") (BS.unpack s) `isInfixOf` link | s <- secrets ]
    -- UAT-15, D22-36: the screen says who can use the card and what it shows.
    body <- bodyOf st
    c <- assertEq "the screen says what the card shows and who can use it" [True, True, True]
        (map (`isInfixOf` body)
            [ "Public: your keys, "
            , ", " ++ show (length longEndpoints) ++ " address(es)."
            , "No private key. Whoever gets it can send\nyou a request. Valid until " ])
    pure (a && b && c)

testNewCard :: IO Bool
testNewCard = do
    me <- mkPeer "m-renew"
    let st = pSt me
    usePlaceholderRelay (asConfig st)
    runRuntimeCommand st CmdShowContactCard
    store <- storeOf me
    old <- identityStoreCardToken store
    _ <- press st "New card"
    handleDialog st KeyEnter
    early <- identityStoreCardToken store
    a <- assertEq "New card asks first" True (early == old)
    _ <- press st "Make it now"
    new <- identityStoreCardToken store
    link <- shownLink st
    card <- parseContactCardURI link
    b <- assertEq "the new card is shown" (True, Just True) (new /= old, (== new) . ccToken <$> card)
    pure (a && b)

testLock :: IO Bool
testLock = do
    results <- forM [CmdManageContacts, CmdBlockedContacts, CmdShowContactCard] $ \cmd -> do
        me <- mkPeer ("m-lock-" ++ show cmd)
        tmp <- getProjectTmpDir
        createDirectoryIfMissing True (tmp </> "contacts-screens")
        saved <- currentOptions
        setOptions saved
            { optIdentityStore = Just (tmp </> "contacts-screens" </> ("m-lock-" ++ show cmd ++ ".store"))
            , optPassphraseFile = Nothing }
        usePlaceholderRelay (asConfig (pSt me))
        runRuntimeCommand (pSt me) cmd
        handleDialog (pSt me) KeyCtrlL
        setOptions saved
        covered <- screenCovered (pSt me)
        dlg <- readIORef (asDialogMode (pSt me))
        assertEq (show cmd ++ ": Ctrl+L covers and closes the screen") (True, Nothing) (covered, dlg)
    pure (and results)

testMouse :: IO Bool
testMouse = withContactOf "m-mouse" ContactAccepted $ \me _ -> do
    runRuntimeCommand (pSt me) CmdManageContacts
    a <- click (pSt me) "View 1"
    b <- click (pSt me) "Verify"
    c <- click (pSt me) "Mark Verified"
    marks <- verifiedOf me
    assertEq "View, Verify and Mark Verified by mouse" (True, True, True, [True]) (a, b, c, marks)

-- | Every page of a paged screen is whole.
pagesFit :: String -> AppState -> IO Bool
pagesFit what st = do
    ok <- screenFits what st
    more <- press st "Next"
    if more then (ok &&) <$> pagesFit what st else pure ok

testScreensFit :: IO Bool
testScreensFit = do
    me <- mkPeer "m-fit"
    let st = pSt me
        fit = screenFits
    writeIORef (cfgDisplayName (asConfig st)) (replicate 32 'N')
    writeIORef (cfgAdvertisedEndpoints (asConfig st)) longEndpoints
    people <- forM [1 .. 9 :: Int] $ \_ -> do
        them <- mkIdentity
        addContactRow me (row them (Just (replicate 32 'W')) ContactAccepted)
        pure them
    forM_ [1 .. 9 :: Int] $ \_ -> mkIdentity >>= block me . fst
    runRuntimeCommand st CmdManageContacts
    a <- pagesFit "Manage Contacts" st
    target <- maybe (ioError (userError "no contact")) (pure . snd) (listToMaybe people)
    found <- manageAnyPage me target
    unless found (putStrLn "  FAIL: target not listed")
    b <- fit "Manage Contact" st
    _ <- press st "Verify"
    c <- fit "Verify Contact" st
    _ <- press st "They differ"
    d <- fit "Not Verified" st
    _ <- press st "Back"
    _ <- press st "Remove"
    e <- fit "Remove Contact" st
    _ <- press st "Back"
    _ <- press st "Block"
    f <- fit "Block Contact" st
    runRuntimeCommand st CmdBlockedContacts
    g <- pagesFit "Blocked Contacts" st
    _ <- blockedView me
    h <- fit "Blocked Identity" st
    _ <- press st "Unblock"
    i <- fit "Unblock" st
    usePlaceholderRelay (asConfig st)
    runRuntimeCommand st CmdShowContactCard
    j <- pagesFit "Share My Card" st
    _ <- press st "About it"
    k <- fit "About Your Card" st
    _ <- press st "Back"
    _ <- press st "New card"
    l <- fit "New Card" st
    pure (and [found, a, b, c, d, e, f, g, h, i, j, k, l])
  where
    manageAnyPage me fp = do
        runRuntimeCommand (pSt me) CmdManageContacts
        let go = do
                body <- bodyOf (pSt me)
                case [ takeWhile (/= '.') x | x <- lines body, shortFingerprint fp `isInfixOf` x ] of
                    (n : _) -> press (pSt me) ("View " ++ n)
                    [] -> press (pSt me) "Next" >>= \more -> if more then go else pure False
        go

-- | The owner's side: every issue is dated anew with the same token, the
-- accepted expiry only moves forward, and a passed or impossible one takes
-- the card's knock away.
testCardLease :: IO Bool
testCardLease = do
    me <- mkPeer "m-lease"
    store <- storeOf me
    let st = pSt me
        cfg = asConfig st
        issue renew days = contactCardLink st store renew days >>= either (ioError . userError) pure
        dates uri = parseContactCardURI uri >>= maybe (ioError (userError "no card")) pure
        stored = identityStoreSetting store "card.until"
        entries = do
            ik <- readIORef (cfgIdentity cfg) >>= maybe (ioError (userError "no identity")) pure
            policy <- knockPolicyForStop cfg ik Twilight
            length <$> kpEntries policy
        setUntil token m = identityStoreSetSetting store "card.until"
            (Just (token <> BS.pack [ fromIntegral (m `div` d) | d <- [16777216, 65536, 256, 1] ]))
    usePlaceholderRelay cfg
    (long, _, longEnd) <- issue False 30
    before <- stored
    (short, _, shortEnd) <- issue False 1
    after <- stored
    c1 <- dates long
    c2 <- dates short
    a <- assertEq "same token, own dates, the accepted expiry does not move back"
        (True, True, True) (ccToken c1 == ccToken c2, shortEnd < longEnd, before == after)
    live <- entries
    now <- currentCardMinute
    _ <- setUntil (ccToken c1) (now - 60)
    dead <- entries
    none <- identityStoreLiveCardToken store
    b <- assertEq "expired: no card knock is accepted" (1, 0, True) (live, dead, BS.null none)
    _ <- issue False 14
    revived <- entries
    c <- assertEq "showing the card again revives it" 1 revived
    let ahead = now + 200 * 1440
    _ <- setUntil (ccToken c1) ahead
    refused <- contactCardLink st store False 14
    kept <- stored
    farOff <- entries
    d <- assertEq "a date over 90 days ahead: refused, not honoured, not lost" (True, 0, True)
        (either (const True) (const False) refused, farOff
        , maybe False (BS.isPrefixOf (ccToken c1)) kept)
    (renewed, _, _) <- issue True 14
    c3 <- dates renewed
    e <- assertEq "a new card has a new token and works" (True, 1) . (,) (ccToken c3 /= ccToken c1) =<< entries
    f <- assertEq "a lifetime not offered is refused" True
        . either (const True) (const False) =<< contactCardLink st store False 365
    srcs <- sourcesUnder "src"
    users <- fmap concat . forM srcs $ \path -> do
        text <- readFile path
        pure [ path | "card.until" `isInfixOf` text
             , path /= "src/UmbraVox/Identity/CardLease.hs" ]
    raw <- fmap concat . forM srcs $ \path -> do
        text <- readFile path
        pure [ path | "identityStoreCardToken" `isInfixOf` text ]
    g <- assertEq "one place holds the setting key; the raw token is read only to issue" ([], allowed)
        (users, sort raw)
    pure (a && b && c && d && e && f && g)
  where
    allowed = [ "src/UmbraVox/Identity/CardLease.hs", "src/UmbraVox/Identity/Store.hs"
              , "src/UmbraVox/TUI/ContactCard.hs" ]

sourcesUnder :: FilePath -> IO [FilePath]
sourcesUnder dir = do
    names <- listDirectory dir
    fmap concat . forM names $ \n -> do
        let path = dir </> n
        isDir <- doesDirectoryExist path
        if isDir then sourcesUnder path else pure [ path | ".hs" `isSuffixOf` path ]

-- | A chat with the stored contact @fp@ over a transport, labelled as an
-- address, holding one message of the peer.
chatWith :: Peer -> Fingerprint -> String -> IO SessionId
chatWith p (Fingerprint fp) label = do
    let cfg = asConfig (pSt p)
    sid <- addTestSession cfg label
    (near, _) <- newLoopbackPair "names"
    modifyIORef' (cfgSessions cfg) $ Map.adjust
        (\si -> si { siTransport = Just (AnyTransport near) }) sid
    modifyIORef' (cfgSessionPeers cfg) (Map.insert sid fp)
    si <- maybe (ioError (userError "no session")) pure . Map.lookup sid =<< readIORef (cfgSessions cfg)
    modifyIORef' (siHistory si) (peerEntry "12:00" "hello there" :)
    pure sid

-- | A new client with one contact per name and a chat with each.
chats :: String -> [(Maybe String, ContactState)] -> IO (Peer, [Fingerprint])
chats name people = do
    me <- mkPeer name
    fps <- forM (zip [1 :: Int ..] people) $ \(n, (who, state)) -> do
        them <- mkIdentity
        addContactRow me (row them who state)
        _ <- chatWith me (snd them) ("relay 10.77.1.2" ++ show n)
        pure (snd them)
    pure (me, fps)

-- | The screen's rows: the contact list and the rest.
screenRows :: Peer -> (Int, Int) -> IO [String]
screenRows p size@(rows, cols) = do
    sc <- shot (pSt p) size
    pure [ textAt sc r 1 cols | r <- [1 .. rows] ]

onScreen :: String -> [String] -> Bool
onScreen what = any (what `isInfixOf`)

testChatNames :: IO Bool
testChatNames = do
    (me, fps) <- chats "n-chats"
        [ (Just "Dana", ContactAccepted), (Just "Dora", ContactPending), (Nothing, ContactAccepted) ]
    wide <- screenRows me (40, 132)
    narrow <- screenRows me (24, 80)
    a <- assertEq "the list names accepted, pending and unnamed contacts (132)" [True, True, True]
        [ onScreen ("[?] " ++ n) wide | n <- ["Dana", "Dora", shortFingerprint (fps !! 2)] ]
    b <- assertEq "no address stands for a stored contact" False (onScreen "10.77.1." wide)
    c <- assertEq "the message is from Dana, at 80 columns" (True, False)
        (onScreen "Dana: hello there" narrow, onScreen "Peer: " narrow)
    d <- assertEq "the chat's separator names Dana" True
        (onScreen " Dana [UNVERIFIED]" narrow)
    verify <- unlines <$> verifyOverlayLines (pSt me)
    e <- assertEq "Verify names Dana" True ("Peer: Dana\n" `isInfixOf` verify)
    sid <- maybe (ioError (userError "no chat")) (pure . fst) . listToMaybe . Map.toList
        =<< readIORef (cfgSessions (asConfig (pSt me)))
    writeIORef (asStatusMsg (pSt me)) ("Request sent #" ++ show sid ++ ": pending until accepted")
    _ <- screenRows me (40, 132)
    said <- status (pSt me)
    f <- assertEq "the accepted status names Dana" ("Dana (" ++ concatMap shortFingerprint (take 1 fps)
        ++ ") accepted your request") said
    writeIORef (asInputBuf (pSt me)) "unsent"
    runRuntimeCommand (pSt me) CmdQuit
    quit <- bodyOf (pSt me)
    g <- assertEq "the quit question names Dana" True ("Unsent text for Dana." `isInfixOf` quit)
    pure (and [a, b, c, d, e, f, g])

testSameShownNames :: IO Bool
testSameShownNames = do
    (me, fps) <- chats "n-same" [ (Just "Alex", ContactAccepted), (Just "Alex", ContactAccepted) ]
    wide <- screenRows me (40, 132)
    narrow <- screenRows me (24, 80)
    a <- assertEq "one name twice: each with its fingerprint" [True, True]
        [ onScreen ("Alex " ++ shortFingerprint fp) wide | fp <- fps ]
    b <- assertEq "still told apart at 80 columns" [True, True]
        [ onScreen ("[?] Ale " ++ take 3 (shortFingerprint fp)) narrow
            || onScreen ("[?] Alex " ++ take 2 (shortFingerprint fp)) narrow | fp <- fps ]
    pure (a && b)

-- | Names that differ only in case, and a name that reads as another
-- contact's fingerprint, are told apart by the contact's own.
testLookalikeNames :: IO Bool
testLookalikeNames = do
    (me, fps) <- chats "n-case" [ (Just "Dana", ContactAccepted), (Just "dana", ContactAccepted) ]
    wide <- screenRows me (40, 132)
    a <- assertEq "names differing in case carry their fingerprints" [True, True]
        [ onScreen (n ++ " " ++ shortFingerprint fp) wide | (n, fp) <- zip ["Dana", "dana"] fps ]
    (other, fps') <- chats "n-hex" [ (Just "c0FFee12", ContactAccepted) ]
    wide' <- screenRows other (40, 132)
    b <- assertEq "a name that looks like a fingerprint carries the real one" [True]
        [ onScreen ("c0FFee12 " ++ shortFingerprint fp) wide' | fp <- fps' ]
    pure (a && b)

testSideRename :: IO Bool
testSideRename = do
    (me, _) <- chats "n-rename" [ (Just "Dana", ContactAccepted) ]
    before <- screenRows me (40, 132)
    token <- readIORef (asLastRenderToken (pSt me))
    runRuntimeCommand (pSt me) CmdRenameContact
    writeIORef (asDialogBuf (pSt me)) "Zed"
    handleDialog (pSt me) KeyEnter
    stored <- map scName <$> contactsOf me
    a <- assertEq "the side panel's Rename stores the contact's name" [Just "Zed"] stored
    render (pSt me)
    token' <- readIORef (asLastRenderToken (pSt me))
    after <- screenRows me (40, 132)
    b <- assertEq "list, separator and the old message show it" (True, True, True, False)
        ( onScreen "[?] Zed" after, onScreen " Zed [UNVERIFIED]" after
        , onScreen "Zed: hello there" after, onScreen "Dana" after )
    c <- assertEq "the rename redraws" (True, True) (onScreen "Dana: hello" before, token /= token')
    pure (a && b && c)

testNamesNotLogged :: IO Bool
testNamesNotLogged = do
    (me, _) <- chats "n-log" [ (Just "Quillon", ContactAccepted) ]
    let cfg = asConfig (pSt me)
    tmp <- getProjectTmpDir
    let path = tmp </> "contacts-screens" </> "names.log"
    writeFile path ""
    writeIORef (cfgDebugLogPath cfg) path
    writeIORef (cfgDebugLogging cfg) True
    writeIORef (cfgEphemeral cfg) False
    _ <- screenRows me (40, 132)
    writeIORef (asInputBuf (pSt me)) "hi"
    writeIORef (asFocus (pSt me)) ChatPane
    handleNormal (pSt me) KeyEnter
    runRuntimeCommand (pSt me) CmdRenameContact
    writeIORef (asDialogBuf (pSt me)) "Quillonbis"
    handleDialog (pSt me) KeyEnter
    _ <- screenRows me (40, 132)
    text <- BC.unpack <$> BS.readFile path
    assertEq "the log is written and holds no name" (False, False)
        (null text, "Quillon" `isInfixOf` text)

-- | The store takes no such name; the screen does not rely on that.
testHostileName :: IO Bool
testHostileName = do
    (me, _) <- chats "n-hostile" [ (Just "Eve", ContactAccepted) ]
    let cfg = asConfig (pSt me)
    modifyIORef' (cfgContacts cfg) $ \cl -> contactListFromList
        [ c { contactDisplayName = Just "Ev\ESC[2J\r\n\x202E\&e" } | c <- contactListToList cl ]
    screen <- screenRows me (40, 132)
    assertEq "control characters of a name are dropped" True (onScreen "[?] Ev[2Je" screen)

testLongName :: IO Bool
testLongName = do
    (me, _) <- chats "n-long" [ (Just (replicate 32 'W'), ContactAccepted) ]
    narrow <- screenRows me (24, 80)
    assertEq "a long name keeps the mark and the state at 80 columns" True
        (any (\l -> "[?] WWW" `isInfixOf` l && '\x1F512' `elem` take 21 l) narrow)

testStartupListenerQuiet :: IO Bool
testStartupListenerQuiet = do
    st <- mkTestState
    (ik, _) <- mkIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    _ <- startListenerIfNeeded st ik 47831 "settings"
    writeIORef (asStatusMsg st) ""
    again <- startListenerIfNeeded st ik 47831 "startup"
    said <- status st
    closeListener (asConfig st)
    assertEq "a normal start does not report the listener it already has" (False, "") (again, said)
