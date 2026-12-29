-- SPDX-License-Identifier: Apache-2.0
-- | Remove Contact, selectable rows, plain words, what to do when a contact
-- cannot be reached, and Reconnect.
module Test.UIContacts (runTests) where

import Control.Concurrent (threadDelay)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.List (findIndex, isInfixOf)

import Test.TUI.Contacts hiding (runTests)
import Test.TUI.Sim.Util (addTestSession)
import Test.UIPicker (clickText)
import Test.Util (assertEq, withLoopback)
import UmbraVox.App.ContactMatch
import UmbraVox.Identity.Pin
    (Fingerprint(..), InvEndpoint(..), formatFingerprint, shortFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..))
import UmbraVox.TUI.Dialog (helpOverlayLines)
import UmbraVox.TUI.EmptyPane (unreachableLines)
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.Input (handleDialog, handleEvent)
import UmbraVox.TUI.Reconnect (offerReconnect, openReconnect, refreshReconnect)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeCommand (commandForMenuItem, runRuntimeCommand)
import UmbraVox.TUI.Types
import qualified Data.ByteString as BS
import UmbraVox.Chat.Contacts (contactListFromList, Contact(..))

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[ui-contacts] remove, rows, words, reconnect"
    and <$> sequence
        [ testMatch, testRows, testRemove, testAmbiguous, testWords, testPreview, testReconnect, testReconnectKept
        , testBack, testReconnectAll, testNotCovering, testContactPage, testMenuReconnectAll
        , testRelayExplained ]

fpA, fpB :: Fingerprint
fpA = Fingerprint (BS.pack ([0xab, 0xcd, 0x12, 0x34, 0x56, 0x78] ++ replicate 26 0))
fpB = Fingerprint (BS.pack ([0xff, 0xcd, 0x12, 0x34, 0x56, 0x78] ++ replicate 26 1))

testMatch :: IO Bool
testMatch = assertEq "spaces, colons and case do not count; eight at least"
    [ Right [fpA], Right [fpA], Right [fpA, fpB], Left TooShort, Left NotAFingerprint, Left NoMatch ]
    [ matchFingerprint q [fpA, fpB] | q <-
        [ "ABCD 1234", "ab:cd:12:34:56:78", "cd12:3456", "abcd123", "abcd123z", "9999999999" ] ]

-- | A client with two stored contacts.
two :: String -> (Peer -> (Fingerprint, Fingerprint) -> IO a) -> IO a
two name act = do
    me <- mkPeer name
    one <- mkIdentity
    other <- mkIdentity
    addContactRow me (row one (Just "Ann") ContactAccepted)
    addContactRow me (row other (Just "Bob") ContactAccepted)
    act me (snd one, snd other)

body, title :: Peer -> IO String
body = bodyOf . pSt
title = titleOf . pSt

testRows :: IO Bool
testRows = two "rows" $ \me _ -> do
    let st = pSt me
    runRuntimeCommand st CmdManageContacts
    first <- unlines . take 3 . lines <$> body me
    mapM_ (handleDialog st) [KeyDown, KeyDown, KeyEnter]
    a <- assertEq "arrows choose a row, Enter opens it" "Manage Contact" =<< title me
    second <- body me
    runRuntimeCommand st CmdManageContacts
    render st
    _ <- clickText st "1. " 1
    b <- assertEq "a click on a row opens it" ("Manage Contact", True)
        =<< ((,) <$> title me <*> ((/= second) <$> body me))
    pure (a && b && not (null first))

testRemove :: IO Bool
testRemove = two "remove" $ \me (one, _) -> do
    let st = pSt me
        entry = findIndex (== "Remove Contact") (menuTabItems MenuContacts)
    a <- assertEq "F4 offers Remove Contact" (Just CmdRemoveContact)
        (entry >>= commandForMenuItem MenuContacts)
    runRuntimeCommand st CmdRemoveContact
    _ <- press st "By fingerprint"
    mapM_ (handleEvent st . KeyChar) (take 4 (formatFingerprint one))
    handleEvent st KeyEnter
    b <- assertEq "too short is refused with the reason" True . ("8 characters" `isInfixOf`) =<< body me
    runRuntimeCommand st CmdRemoveContact
    _ <- press st "By fingerprint"
    handleEvent st (KeyPaste (formatFingerprint one))
    handleEvent st KeyEnter
    text <- body me
    c <- assertEq "the question shows name and full fingerprint" (True, True)
        ("Ann" `isInfixOf` text, all (`isInfixOf` text) (fingerprintRows one))
    _ <- press st "Remove now"
    d <- assertEq "removed" 1 . length =<< contactsOf me
    pure (a && b && c && d)

testAmbiguous :: IO Bool
testAmbiguous = do
    me <- mkPeer "ambiguous"
    let st = pSt me
    one <- mkIdentity
    addContactRow me (row one (Just "Ann") ContactAccepted)
    let stored f n = Contact { contactFingerprint = f, contactEd25519 = BS.empty, contactX25519 = BS.empty
                             , contactDisplayName = Just n, contactState = ContactAccepted
                             , contactVerified = False, contactEndpoints = [] }
    writeIORef (cfgContacts (asConfig st))
        (contactListFromList [stored fpA "Ann", stored fpB "Bob"])
    runRuntimeCommand st CmdRemoveContact
    _ <- press st "By fingerprint"
    handleEvent st (KeyPaste "cd12345678")
    handleEvent st KeyEnter
    text <- body me
    assertEq "all that match are listed to choose from" (True, True)
        (shortFingerprint fpA `isInfixOf` text, shortFingerprint fpB `isInfixOf` text)

testWords :: IO Bool
testWords = do
    let contacts = contactListFromList
            [ Contact { contactFingerprint = fpA, contactEd25519 = BS.empty, contactX25519 = BS.empty
                      , contactDisplayName = Just "Dana", contactState = ContactAccepted
                      , contactVerified = False, contactEndpoints = [] } ]
    assertEq "the next step stands first" (Just "Try again when they are online.")
        (unreachableLines contacts fpA >>= \ls -> case ls of
            l : _ -> Just l
            [] -> Nothing)

testPreview :: IO Bool
testPreview = do
    me <- mkPeer "preview"
    (ik, _) <- mkIdentity
    uri <- cardOf ik (Just "Carol") [InvEndpoint "192.168.1.20" 7853, InvEndpoint "8.8.8.8" 7853]
    addLink (pSt me) uri
    text <- body me
    assertEq "what a local address is for, and that no tick is fine" (True, True, True)
        ( "the same network" `isInfixOf` text, "Internet addresses are used anyway" `isInfixOf` text
        , "Nothing ticked is fine" `isInfixOf` text )

testReconnect :: IO Bool
testReconnect = two "reconnect" $ \me _ -> do
    let st = pSt me
    openReconnect st
    text <- body me
    labels <- labelsOf st
    a <- assertEq "each contact with its state and Reconnect" (True, True, True)
        ("Ann" `isInfixOf` text, "Reconnect" `isInfixOf` text, "Reconnect all" `elem` labels)
    b <- assertEq "nothing connects by itself" True . null =<< readIORef (cfgSessions (asConfig st))
    pure (a && b)

testReconnectKept :: IO Bool
testReconnectKept = two "reconnect-kept" $ \me (one, other) -> do
    let st = pSt me
        online name (Fingerprint fp) = do
            sid <- addTestSession (asConfig st) name
            sessions <- readIORef (cfgSessions (asConfig st))
            mapM_ (\si -> writeIORef (siStatus si) Online) (Map.lookup sid sessions)
            modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid fp)
        count = length . filter ("not connected" `isInfixOf`) . lines <$> body me
    openReconnect st
    a <- assertEq "both are missing" 2 =<< count
    online "Ann" one
    refreshReconnect st
    b <- assertEq "one came back" 1 =<< count
    online "Bob" other
    refreshReconnect st
    c <- assertEq "nobody is missing: the list is gone" Nothing =<< readIORef (asDialogMode st)
    openReconnect st
    refreshReconnect st
    d <- assertEq "opened by the user it stays" "Your Contacts" =<< title me
    pure (a && b && c && d)

testBack :: IO Bool
testBack = two "back" $ \me (one, _) -> do
    let st = pSt me
    runRuntimeCommand st CmdRemoveContact
    mapM_ (handleDialog st) [KeyDown, KeyEnter]
    _ <- press st "Back"
    a <- assertEq "Back from the question: the list again" "Remove Contact" =<< title me
    b <- assertEq "with its rows" True . ("Your contacts:" `isInfixOf`) =<< body me
    runRuntimeCommand st CmdRemoveContact
    _ <- press st "By fingerprint"
    handleEvent st (KeyPaste (formatFingerprint one))
    handleEvent st KeyEnter
    _ <- press st "Back"
    c <- assertEq "after By fingerprint too" "Remove Contact" =<< title me
    pure (a && b && c)

testReconnectAll :: IO Bool
testReconnectAll = withCounter 47841 $ \first -> withCounter 47842 $ \second -> withCounter 47843 $ \third -> do
    me <- mkPeer "all"
    let st = pSt me
        at port = [InvEndpoint "127.0.0.1" port]
    people <- mapM (const mkIdentity) [1 :: Int, 2, 3]
    mapM_ (\(p, port, n) -> addContactRow me (row p (Just n) ContactAccepted) { scEndpoints = at port })
        (zip3 people [47841, 47842, 47843] ["Ann", "Bob", "Cy"])
    -- Cy is connected already.
    sid <- addTestSession (asConfig st) "Cy"
    sessions <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> writeIORef (siStatus si) Online) (Map.lookup sid sessions)
    let Fingerprint cy = snd (people !! 2)
    modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid cy)
    openReconnect st
    _ <- press st "Reconnect all"
    let wait n = do
            done <- (\a b -> a > 0 && b > 0) <$> readIORef first <*> readIORef second
            if done || n == (0 :: Int) then pure done else threadDelay 50000 >> wait (n - 1)
    a <- assertEq "both unconnected are dialled, though each fails" True =<< wait 100
    threadDelay 300000
    b <- assertEq "the connected one is left alone" 0 =<< readIORef third
    pure (a && b)

testNotCovering :: IO Bool
testNotCovering = two "cover" $ \me (one, _) -> do
    let st = pSt me
    writeIORef (cfgIdentityWarnings (asConfig st)) [IdentityWarning [one] "127.0.0.1:1" Nothing]
    offerReconnect st
    a <- assertEq "a waiting identity warning goes first" True . (/= "Your Contacts") =<< title me
    writeIORef (cfgIdentityWarnings (asConfig st)) []
    writeIORef (asDialogMode st) (Just DlgHelp)
    offerReconnect st
    b <- assertEq "an open dialog is kept" (Just DlgHelp) =<< readIORef (asDialogMode st)
    pure (a && b)

-- | A contact's own page offers Reconnect, unless a chat is open.
testContactPage :: IO Bool
testContactPage = withCounter 47844 $ \dialled -> do
    me <- mkPeer "page"
    let st = pSt me
    one <- mkIdentity
    addContactRow me (row one (Just "Ann") ContactAccepted)
        { scEndpoints = [InvEndpoint "127.0.0.1" 47844] }
    runRuntimeCommand st CmdManageContacts
    mapM_ (handleDialog st) [KeyDown, KeyEnter]
    a <- assertEq "the contact's page offers Reconnect" True . ("Reconnect" `elem`) =<< labelsOf st
    render st
    _ <- press st "Reconnect"
    b <- assertEq "and it dials them" True =<< waitFor ((> 0) <$> readIORef dialled)
    sid <- addTestSession (asConfig st) "Ann"
    sessions <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> writeIORef (siStatus si) Online) (Map.lookup sid sessions)
    let Fingerprint ann = snd one
    modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid ann)
    runRuntimeCommand st CmdManageContacts
    mapM_ (handleDialog st) [KeyDown, KeyEnter]
    c <- assertEq "none while connected" False . ("Reconnect" `elem`) =<< labelsOf st
    pure (a && b && c)

testMenuReconnectAll :: IO Bool
testMenuReconnectAll = withCounter 47845 $ \dialled -> do
    me <- mkPeer "menu-all"
    let st = pSt me
    one <- mkIdentity
    addContactRow me (row one (Just "Ann") ContactAccepted)
        { scEndpoints = [InvEndpoint "127.0.0.1" 47845] }
    let entry = findIndex (== "Reconnect all") (menuTabItems MenuContacts)
    a <- assertEq "F4 offers Reconnect all" True (entry /= Nothing)
    mapM_ (runRuntimeCommand st) (entry >>= commandForMenuItem MenuContacts)
    b <- assertEq "and it dials without a box" True =<< waitFor ((> 0) <$> readIORef dialled)
    pure (a && b)

testRelayExplained :: IO Bool
testRelayExplained = assertEq "the help says what a relay is at its first use" True
    (any ("Relay: a computer" `isInfixOf`) helpOverlayLines)

waitFor :: IO Bool -> IO Bool
waitFor check = go (100 :: Int)
  where
    go n = do
        done <- check
        if done || n == 0 then pure done else threadDelay 50000 >> go (n - 1)
