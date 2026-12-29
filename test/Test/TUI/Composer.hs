-- SPDX-License-Identifier: Apache-2.0
-- | The composer without a live session, and Private Notes (review R19,
-- R21, REV-D3): text is neither taken nor sent, the typed draft stays and
-- the reason is shown; notes are one session-only row with one line a note.
module Test.TUI.Composer (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (finally)
import Control.Monad (filterM, foldM, forM)
import Data.Maybe (isJust, isNothing)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf)
import Data.Char (toLower)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict as Map

import Test.TUI.Sim.Util (addTestContact, addTestContactAt, addTestSession, mkTestState, coverTyped)
import Test.Util (assertEq)
import UmbraVox.App.KeepTable (KeepTable(..), Plan(..))
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.App.Startup (addPendingContact, removePersistentContact)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Identity.Card
    ( CardDates(..), contactCardURI, currentCardMinute, parseContactCardURI, signContactCard )
import UmbraVox.App.Shutdown (shutdownNetworking)
import UmbraVox.Chat.Contacts (lookupContact)
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..))
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Actions (addSecureNotes, quitApp, sendCurrentMessage)
import UmbraVox.TUI.Actions.Export (startExport, startImport)
import UmbraVox.TUI.Composer (composerBlock)
import UmbraVox.TUI.Draft (announceSession, askedNow, syncComposer)
import UmbraVox.TUI.RuntimeNetwork (acceptLoopTUI, connectToPeer, redialContact)
import UmbraVox.TUI.Input (handleChat, handleDialog, handleEvent, inputStep, readPasteWith)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeLock (lockApp)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Composer"
    putStrLn (replicate 40 '-')
    results <- sequence [ testNoSession, testOffline, testPending, testLive, testNotes
                        , testDraftStaysHome, testRowAboveGoes, testSelectedGoes, testReconnect
                        , testLockDrops, testRemovedContactDrops, testPromptsStayHome
                        , testQuitDrops, testBlockDrops, testExportPromptKeepsDraft
                        , testInboundStays, testDialAfterTypingStays, testDialUntouchedSelects, testPaste, testBoxFull
                        , testPasteNowhere, testPasteFields, testPasteLost
                        , testRedialStays, testDeadRowFollowsSamePeer
                        , testAskedOfTwo, testGoneStays, testOneWriter ]
    pure (and results)

-- | Type a key and press Enter on a draft; the draft, the histories and
-- the status afterwards.
attempt :: AppState -> IO (String, String, Int, String)
attempt st = do
    writeIORef (asFocus st) ChatPane
    writeIORef (asInputBuf st) "draft"
    writeIORef (asInputCursor st) 5
    handleChat st (KeyChar 'z')
    typed <- readIORef (asInputBuf st)
    handleChat st KeyEnter
    kept <- readIORef (asInputBuf st)
    sessions <- readIORef (cfgSessions (asConfig st))
    lineCounts <- mapM (fmap length . historyLines) (Map.elems sessions)
    status <- readIORef (asStatusMsg st)
    pure (typed, kept, sum lineCounts, map toLower status)

blocked :: String -> String -> AppState -> IO Bool
blocked name reason st = do
    (typed, kept, sent, status) <- attempt st
    assertEq (name ++ ": nothing typed or sent, the draft stays, the reason is said")
        ("draft", "draft", 0, True) (typed, kept, sent, reason `isInfixOf` status)

testNoSession :: IO Bool
testNoSession = mkTestState >>= blocked "no session" "no conversation"

testOffline :: IO Bool
testOffline = do
    st <- mkTestState
    sid <- addTestSession (asConfig st) "gone"
    withSession st sid (\si -> writeIORef (siStatus si) Offline)
    a <- blocked "offline session, no new dial" "not connected: f4" st
    let plan = Plan sid 0 maxBound 0 False ""
    atomicModifyIORef' (cfgKeep (asConfig st))
        (\t -> (t { kbPlans = Map.singleton (BS.pack [1]) plan }, ()))
    b <- blocked "offline session, being redialled" "reconnecting: you can send" st
    pure (a && b)

withSession :: AppState -> SessionId -> (SessionInfo -> IO ()) -> IO ()
withSession st sid act = readIORef (cfgSessions (asConfig st)) >>= mapM_ act . Map.lookup sid

testPending :: IO Bool
testPending = do
    st <- mkTestState
    own <- genIdentity
    other <- genIdentity
    peer <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just own)
    _ <- addTestContact st other
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    case mFp of
        Nothing -> assertEq "a fingerprint" True False
        Just fp@(Fingerprint fpb) -> do
            _ <- addPendingContact (asConfig st) StoredContact
                { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
                , scX25519Public = ikX25519Public peer, scName = Nothing, scVerified = False
                , scEndpoints = [], scCapability = BS.empty, scRelays = []
                , scState = ContactPending, scCardToken = BS.empty }
            sid <- addTestSession (asConfig st) "asked"
            withSession st sid (\si -> writeIORef (siStatus si) Online)
            modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid fpb)
            blocked "request pending" "pending" st

testLive :: IO Bool
testLive = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "live"
    (typed, kept, sent, _) <- attempt st
    assertEq "a live session takes and sends text" ("draftz", "", True) (typed, kept, sent > 0)

testNotes :: IO Bool
testNotes = do
    st <- mkTestState
    addSecureNotes st
    addSecureNotes st
    sessions <- readIORef (cfgSessions (asConfig st))
    a <- assertEq "Private Notes is one row, labelled as not saved" (1, True)
        (Map.size sessions, all (("not saved" `isInfixOf`) . siPeerName) (Map.elems sessions))
    writeIORef (asInputBuf st) "remember this"
    sendCurrentMessage st
    hist <- concat <$> mapM (historyLines) (Map.elems sessions)
    b <- assertEq "one line for one note, none saying saved" (1, False)
        (length (filter ("remember this" `isInfixOf`) hist), any ("[saved]" `isInfixOf`) hist)
    pure (a && b)

-- | A state with the composer focused and one peer row per name; the peers
-- have the fingerprints "a", "b" and so on.
drafting :: [String] -> IO (AppState, [SessionId])
drafting names = do
    st <- mkTestState
    sids <- mapM (addPeer st) names
    writeIORef (asFocus st) ChatPane
    pure (st, sids)

addPeer :: AppState -> String -> IO SessionId
addPeer st name = do
    sid <- addTestSession (asConfig st) name
    modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid (BC.pack name))
    pure sid

typeText :: AppState -> String -> IO ()
typeText st = mapM_ (handleChat st . KeyChar)

choose :: AppState -> Int -> IO ()
choose st i = writeIORef (asSelected st) i >> handleChat st KeyHome >> handleChat st KeyEnd

removeRow :: AppState -> SessionId -> IO ()
removeRow st sid = modifyIORef' (cfgSessions (asConfig st)) (Map.delete sid)

-- | The history of each row, without the time stamps.
sentLines :: AppState -> IO [(String, [String])]
sentLines st = do
    rows <- Map.elems <$> readIORef (cfgSessions (asConfig st))
    mapM (\si -> (,) (siPeerName si) . map (drop 1 . dropWhile (/= ']')) <$> historyLines si) rows

testDraftStaysHome :: IO Bool
testDraftStaysHome = do
    (st, _) <- drafting ["a", "b"]
    typeText st "for a"
    writeIORef (asSelected st) 1
    handleChat st KeyEnter
    nothing <- sentLines st
    x <- assertEq "a's draft is not sent to b" [("a", []), ("b", [])] nothing
    choose st 0
    back <- readIORef (asInputBuf st)
    y <- assertEq "back to a, the draft is there" "for a" back
    pure (x && y)

testRowAboveGoes :: IO Bool
testRowAboveGoes = do
    (st, sids) <- drafting ["a", "b", "c"]
    choose st 1
    typeText st "for b"
    mapM_ (removeRow st) (take 1 sids)
    handleChat st KeyEnter
    sent <- sentLines st
    assertEq "a row above disappears: Enter still goes to b" [("b", [" You: for b"]), ("c", [])] sent

testSelectedGoes :: IO Bool
testSelectedGoes = do
    (st, sids) <- drafting ["a", "b"]
    typeText st "for a"
    mapM_ (removeRow st) (take 1 sids)
    handleChat st KeyEnter
    handleChat st (KeyChar 'z')
    handleChat st KeyEnter
    sent <- sentLines st
    buf <- readIORef (asInputBuf st)
    why <- readIORef (asStatusMsg st)
    assertEq "the selected row disappears: nothing is sent or typed, and it says why"
        ([("b", [])], "", True) (sent, buf, "gone" `isInfixOf` why)

testReconnect :: IO Bool
testReconnect = do
    (st, sids) <- drafting ["a", "b"]
    typeText st "for a"
    handleChat st KeyHome
    again <- addPeer st "a"
    mapM_ (removeRow st) (take 1 sids)
    handleChat st KeyEnd
    buf <- readIORef (asInputBuf st)
    handleChat st KeyEnter
    rows <- readIORef (cfgSessions (asConfig st))
    hist <- maybe (pure []) (historyLines) (Map.lookup again rows)
    assertEq "a reconnect keeps the draft and sends it to the same peer" ("for a", 1) (buf, length hist)

testLockDrops :: IO Bool
testLockDrops = do
    (st, _) <- drafting ["a", "b"]
    typeText st "secret a"
    choose st 1
    typeText st "secret b"
    -- Lock only asks whether there is an identity store to unlock against.
    saved <- currentOptions
    setOptions saved { optIdentityStore = Just "build/test-tmp/composer-none.store" }
    lockApp st `finally` setOptions saved
    locked <- readIORef (cfgLocked (asConfig st))
    z <- assertEq "the client locked" True locked
    writeIORef (cfgLocked (asConfig st)) False
    _ <- addPeer st "a"
    writeIORef (asFocus st) ChatPane
    handleChat st KeyHome
    first <- readIORef (asInputBuf st)
    _ <- addPeer st "b"
    choose st 1
    second <- readIORef (asInputBuf st)
    (z &&) <$> assertEq "lock drops every draft" ("", "") (first, second)

testRemovedContactDrops :: IO Bool
testRemovedContactDrops = do
    st <- mkTestState
    own <- genIdentity
    peer <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just own)
    _ <- addTestContact st peer
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    case mFp of
        Nothing -> assertEq "a fingerprint" True False
        Just fp@(Fingerprint fpb) -> do
            sid <- addTestSession (asConfig st) "gone soon"
            modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid fpb)
            _ <- addTestSession (asConfig st) "other"
            writeIORef (asFocus st) ChatPane
            typeText st "for them"
            choose st 1
            _ <- removePersistentContact (asConfig st) fp
            handleChat st KeyHome
            _ <- addTestContact st other
            _ <- addTestContact st peer
            choose st 0
            buf <- readIORef (asInputBuf st)
            assertEq "a removed contact's draft is dropped" "" buf

-- | A prompt opened for a and confirmed after b was selected puts nothing
-- into either draft.
testPromptsStayHome :: IO Bool
testPromptsStayHome = do
    let prompt name open confirm = do
            (st, _) <- drafting ["a", "b"]
            typeText st "for a"
            _ <- open st
            writeIORef (asSelected st) 1
            _ <- confirm st
            b <- readIORef (asInputBuf st)
            writeIORef (asDialogMode st) Nothing
            choose st 0
            a <- readIORef (asInputBuf st)
            assertEq (name ++ " opened for a, confirmed on b: nothing inserted") ("", "for a")
                (b, reverse (dropWhile (== ' ') (reverse a)))
    x <- prompt "insert link" (\st -> runRuntimeCommand st CmdInsertLink) $ \st -> do
        writeIORef (asLinkUrl st) "https://example.org"
        writeIORef (asLinkFocus st) 2
        handleDialog st KeyEnter
    y <- prompt "emoji" (\st -> runRuntimeCommand st CmdInsertEmoji) $ \st -> handleDialog st (KeyChar 'a')
    -- After a space: no word to format, so the prompt opens.
    z <- prompt "format" (\st -> typeText st " " >> runRuntimeCommand st CmdInsertBold) $ \st -> do
        writeIORef (asDialogBuf st) "bold"
        handleDialog st KeyEnter
    pure (x && y && z)

testQuitDrops :: IO Bool
testQuitDrops = do
    (st, _) <- drafting ["a", "b"]
    typeText st "secret a"
    choose st 1
    typeText st "secret b"
    quitApp st
    _ <- addPeer st "a"
    writeIORef (asFocus st) ChatPane
    handleChat st KeyHome
    first <- readIORef (asInputBuf st)
    _ <- addPeer st "b"
    choose st 1
    second <- readIORef (asInputBuf st)
    assertEq "quit drops every draft" ("", "") (first, second)

press :: AppState -> String -> IO ()
press st label = do
    mode <- readIORef (asDialogMode st)
    case mode of
        Just (DlgModal m) | Just act <- lookup label (mdActions m) -> act
        _ -> putStrLn ("  (no button " ++ label ++ ")")

testBlockDrops :: IO Bool
testBlockDrops = do
    (st, peer, other) <- withPeerContact
    case peer of
        Nothing -> assertEq "a fingerprint" True False
        Just fp -> do
            typeText st "for them"
            choose st 1
            runRuntimeCommand st CmdManageContacts
            press st "View 1"
            press st "Block"
            press st "Block now"
            writeIORef (asDialogMode st) Nothing
            handleChat st KeyHome
            gone <- isNothing . lookupContact fp <$> readIORef (cfgContacts (asConfig st))
            drafts <- coDrafts <$> readIORef (asComposer st)
            x <- assertEq "the contact is blocked" True gone
            y <- assertEq "a blocked contact's draft is dropped" 0 (Map.size drafts)
            pure (x && y && other)

-- | A state with a row pinned to a contact and one other row.
withPeerContact :: IO (AppState, Maybe Fingerprint, Bool)
withPeerContact = do
    st <- mkTestState
    own <- genIdentity
    peer <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just own)
    ok <- addTestContact st peer
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    sid <- addTestSession (asConfig st) "contact"
    mapM_ (\(Fingerprint fpb) -> modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid fpb)) mFp
    _ <- addTestSession (asConfig st) "other"
    writeIORef (asFocus st) ChatPane
    pure (st, mFp, ok)

testExportPromptKeepsDraft :: IO Bool
testExportPromptKeepsDraft = do
    (st, _) <- drafting ["a"]
    typeText st "for a"
    startExport st
    afterExport <- readIORef (asInputBuf st)
    writeIORef (asDialogMode st) Nothing
    startImport st
    afterImport <- readIORef (asInputBuf st)
    assertEq "the export and import prompts keep the draft" ("for a", "for a") (afterExport, afterImport)

-- | A client with an identity, a row for peer "a" in front and the draft
-- "for a" in it, and a second client that is a contact of it, listening.
data Dial = Dial { dlMe :: AppState, dlPeer :: AppState, dlPort :: Int, dlMyPort :: Int }

withDial :: Int -> (Dial -> IO Bool) -> IO Bool
withDial port act = do
    (me, _) <- drafting ["a"]
    peer <- mkTestState
    meIk <- genIdentity
    peerIk <- genIdentity
    writeIORef (cfgIdentity (asConfig me)) (Just meIk)
    writeIORef (cfgIdentity (asConfig peer)) (Just peerIk)
    _ <- addTestContactAt me peerIk [InvEndpoint "127.0.0.1" (fromIntegral port)]
    _ <- addTestContactAt peer meIk [InvEndpoint "127.0.0.1" (fromIntegral (port + 1))]
    listeners <- mapM (\(s, ik, p) -> forkIO (acceptLoopTUI s ik p)) [(peer, peerIk, port), (me, meIk, port + 1)]
    threadDelay 100000
    let stop = do
            mapM_ (\s -> shutdownNetworking (asConfig s) "test over") [me, peer]
            mapM_ killThread listeners
            threadDelay 50000
    act (Dial me peer port (port + 1)) `finally` stop

-- | Wait until @me@ has two rows, then let the dial's thread finish.
arrived :: AppState -> IO ()
arrived me = go (200 :: Int)
  where
    go n = do
        rows <- Map.size <$> readIORef (cfgSessions (asConfig me))
        if rows >= 2 || n == 0 then threadDelay 300000 else threadDelay 50000 >> go (n - 1)

-- | What Enter does now: the rows that got a line of ours.
entered :: AppState -> IO (String, [String])
entered me = do
    handleChat me KeyEnd
    buf <- readIORef (asInputBuf me)
    handleChat me KeyEnter
    sent <- sentLines me
    pure (buf, [ name | (name, ls) <- sent, any ("You:" `isInfixOf`) ls ])

testInboundStays :: IO Bool
testInboundStays = withDial 19520 $ \d -> do
    let me = dlMe d
    typeText me "for a"
    connectToPeer (dlPeer d) "127.0.0.1" (Just (dlMyPort d))
    arrived me
    got <- entered me
    assertEq "an inbound session arrives while typing to a: Enter still goes to a" ("for a", ["a"]) got

testDialAfterTypingStays :: IO Bool
testDialAfterTypingStays = withDial 19522 $ \d -> do
    let me = dlMe d
    writeIORef (asFocus me) ContactPane
    connectToPeer me "127.0.0.1" (Just (dlPort d))
    writeIORef (asFocus me) ChatPane
    typeText me "for a"
    arrived me
    got <- entered me
    assertEq "my connect completes after I typed: selection, draft and recipient stay a" ("for a", ["a"]) got

testRedialStays :: IO Bool
testRedialStays = withDial 19526 $ \d -> do
    let me = dlMe d
    mIk <- readIORef (cfgIdentity (asConfig (dlPeer d)))
    mFp <- maybe (pure Nothing) (\ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)) mIk
    typeText me "for a"
    mapM_ (redialContact me) mFp
    arrived me
    got <- entered me
    assertEq "a redial of b completes while typing to a: Enter still goes to a" ("for a", ["a"]) got

testDialUntouchedSelects :: IO Bool
testDialUntouchedSelects = withDial 19524 $ \d -> do
    let me = dlMe d
    _ <- composerBlock me
    writeIORef (asFocus me) ContactPane
    connectToPeer me "127.0.0.1" (Just (dlPort d))
    arrived me
    _ <- composerBlock me
    sel <- readIORef (asSelected me)
    focus <- readIORef (asFocus me)
    assertEq "my connect, nothing typed since: it is selected" (1, ChatPane) (sel, focus)

-- | The name of the selected row after the composer was brought up to date.
selectedName :: AppState -> IO (Maybe String)
selectedName st = fmap (siPeerName . snd) <$> syncComposer st

testAskedOfTwo :: IO Bool
testAskedOfTwo = do
    let two order = do
            (st, _) <- drafting ["a"]
            _ <- selectedName st
            asked <- askedNow st
            b <- addPeer st "b"
            c <- addPeer st "c"
            mapM_ (\(t, sid) -> announceSession st t sid) (order [(asked, b), (Nothing, c)])
            selectedName st
    x <- two id
    y <- two reverse
    assertEq "two sessions arrive together: the asked-for one is selected" (Just "b", Just "b") (x, y)

testGoneStays :: IO Bool
testGoneStays = do
    (st, sids) <- drafting ["a", "b"]
    writeIORef (asFocus st) ContactPane
    _ <- selectedName st
    mapM_ (removeRow st) (take 1 sids)
    _ <- selectedName st
    c <- addPeer st "c"
    announceSession st Nothing c
    gone <- selectedName st
    focus <- readIORef (asFocus st)
    fresh <- mkTestState
    _ <- addPeer fresh "d"
    e <- addPeer fresh "e"
    announceSession fresh Nothing e
    first <- selectedName fresh
    assertEq "after a gone conversation nothing is selected for the user; with none ever shown it is"
        (Nothing, ContactPane, Just "e") (gone, focus, first)

testDeadRowFollowsSamePeer :: IO Bool
testDeadRowFollowsSamePeer = do
    let offline st sid = withSession st sid (\si -> writeIORef (siStatus si) Offline)
        after st = do
            handleChat st KeyEnd
            shown <- selectedName st
            (,) shown <$> readIORef (asInputBuf st)
    (st, sids) <- drafting ["a", "b"]
    typeText st "for a"
    mapM_ (offline st) (take 1 sids)
    -- Another fingerprint, and a row of the same name with none.
    _ <- addPeer st "c"
    _ <- addTestSession (asConfig st) "a"
    others <- after st
    stayed <- readIORef (asSelected st)
    writeIORef (asFocus st) ContactPane
    again <- addPeer st "a"
    _ <- selectedName st
    moved <- readIORef (asSelected st)
    focus <- readIORef (asFocus st)
    buf <- readIORef (asInputBuf st)
    rows <- Map.keys <$> readIORef (cfgSessions (asConfig st))
    x <- assertEq "another fingerprint or an unpinned row of the same name: the selection stays"
        ((Just "a", "for a"), 0) (others, stayed)
    y <- assertEq "the same fingerprint: the selection and the draft move, the focus does not"
        (Just again, "for a", ContactPane) (lookup moved (zip [0 :: Int ..] rows), buf, focus)
    pure (x && y)

-- | Only "UmbraVox.TUI.Draft" writes the selection.
testOneWriter :: IO Bool
testOneWriter = do
    files <- sources "src/UmbraVox"
    bad <- filterM (\f -> writes <$> readFile f) (filter (not . ("TUI/Draft.hs" `isSuffixOf`)) files)
    x <- assertEq "the sources were read" True (length files > 50)
    y <- assertEq "no other module writes asSelected" [] bad
    pure (x && y)
  where
    writes src = any (`isInfixOf` src) ["writeIORef (asSelected", "modifyIORef' (asSelected"]
    sources dir = do
        names <- listDirectory dir
        fmap concat . forM names $ \n -> do
            let path = dir </> n
            isDir <- doesDirectoryExist path
            if isDir then sources path else pure [ path | ".hs" `isSuffixOf` path ]

-- | A state with the message box of a session, ready for keys.
pasteState :: IO AppState
pasteState = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) 0
    writeIORef (asFocus st) ChatPane
    pure st

-- | A paste goes in whole or not at all, and never sends anything.
testPaste :: IO Bool
testPaste = do
    st <- pasteState
    let boxAfter before text = do
            writeIORef (asInputBuf st) before
            writeIORef (asInputCursor st) (length before)
            writeIORef (asStatusMsg st) ""
            handleEvent st (KeyPaste text)
            (,) . length <$> readIORef (asInputBuf st) <*> readIORef (asStatusMsg st)
        refused = "Not pasted: the text is longer than the message box takes."
    a <- assertEq "exactly to the limit" (4096, "") =<< boxAfter "x" (replicate 4095 'a')
    b <- assertEq "one over: nothing goes in" (1, refused) =<< boxAfter "x" (replicate 4096 'a')
    c <- assertEq "a whole box, one over" (0, refused) =<< boxAfter "" (replicate 4097 'a')
    _ <- boxAfter "" "one\r\ntwo\rthree\n"
    buf <- readIORef (asInputBuf st)
    sessions <- readIORef (cfgSessions (asConfig st))
    hist <- concat <$> mapM historyLines (Map.elems sessions)
    d <- assertEq "line breaks become spaces and nothing is sent" ("one two three", []) (buf, hist)
    keys <- newKeys "abc\ESC[20x\ESC[201~rest"
    pasted <- readPasteWith keys
    e <- assertEq "the paste ends at its end mark" (Just "abc\ESC[20x") pasted
    long <- newKeys (replicate 20000 'a' ++ "\ESC[201~")
    cut <- readPasteWith long
    f <- assertEq "a huge paste is kept only so far that it is still too long" (Just 16384) (length <$> cut)
    open <- newKeys "half a paste"
    g <- assertEq "a paste without its end mark gives nothing" Nothing =<< readPasteWith open
    pure (and [a, b, c, d, e, f, g])

-- | Characters one at a time, as a terminal gives them.
newKeys :: String -> IO (IO (Maybe Char))
newKeys text = do
    left <- newIORef text
    pure $ atomicModifyIORef' left $ \s -> case s of
        (c : more) -> (more, Just c)
        [] -> ([], Nothing)

testBoxFull :: IO Bool
testBoxFull = do
    st <- pasteState
    writeIORef (asInputBuf st) (replicate 4096 'a')
    writeIORef (asInputCursor st) 4096
    handleEvent st (KeyChar 'b')
    kept <- length <$> readIORef (asInputBuf st)
    said <- readIORef (asStatusMsg st)
    assertEq "typing at the limit says the box is full"
        (4096, "The message box is full (4096 characters).") (kept, said)

-- | Shortcuts, a tab and a line break, as one paste.
hostile :: InputEvent
hostile = KeyPaste "q\t\nq\r\n"

-- | Without a text field a paste does nothing but say so.
testPasteNowhere :: IO Bool
testPasteNowhere = do
    results <- forM cases $ \(name, prepare) -> do
        st <- pasteState
        writeIORef (asRunning st) True
        prepare st
        before <- seen st
        handleEvent st hostile
        after <- seen st
        note <- readIORef (asStatusMsg st)
        assertEq (name ++ ": nothing sent, opened or left")
            (before, "Not pasted: choose the message box or a text field first.") (after, note)
    pure (and results)
  where
    cases =
        [ ("contact list", \st -> writeIORef (asFocus st) ContactPane)
        , ("menu", \st -> writeIORef (asMenuOpen st) (Just MenuContacts))
        , ("confirmation", \st -> writeIORef (asDialogMode st) (Just DlgRegenKey))
        , ("locked screen", \st -> writeIORef (cfgLocked (asConfig st)) True) ]
    seen st = do
        sessions <- readIORef (cfgSessions (asConfig st))
        hist <- concat <$> mapM historyLines (Map.elems sessions)
        (,,,,,) hist <$> readIORef (asRunning st) <*> readIORef (asDialogMode st)
            <*> readIORef (asMenuOpen st) <*> readIORef (asFocus st) <*> readIORef (asInputBuf st)

-- | Fields take the text without its breaks and wait for Enter.
testPasteFields :: IO Bool
testPasteFields = do
    st <- pasteState
    called <- newIORef (0 :: Int)
    writeIORef (asDialogMode st) (Just (DlgPrompt "field" (\_ -> modifyIORef' called (+ 1))))
    writeIORef (asDialogBuf st) ""
    handleEvent st hostile
    a <- assertEq "a prompt takes the text, not submitted" ("qq", 0)
        =<< ((,) <$> readIORef (asDialogBuf st) <*> readIORef called)
    ik <- genIdentity
    edSec <- toByteString (ikEd25519Secret ik)
    now <- currentCardMinute
    mCard <- signContactCard edSec (ikX25519Public ik) (BS.replicate 16 5) (CardDates now (now + 1440))
        (Just "Alice") [InvEndpoint "card.example" 443]
    link <- maybe (ioError (userError "no card")) pure (mCard >>= contactCardURI)
    writeIORef (asDialogBuf st) ""
    handleEvent st (KeyPaste (wrapped link))
    field <- readIORef (asDialogBuf st)
    card <- parseContactCardURI field
    b <- assertEq "a card wrapped over several lines still imports" True (isJust card && card == mCard)
    writeIORef (asDialogBuf st) "kept"
    handleEvent st (KeyPaste (replicate 4093 'a'))
    c <- assertEq "too long for a field: nothing goes in"
        ("kept", "Not pasted: the text is longer than the field takes.")
        =<< ((,) <$> readIORef (asDialogBuf st) <*> readIORef (asStatusMsg st))
    writeIORef (cfgLocked (asConfig st)) True
    handleEvent st KeyEnter
    writeIORef (asDialogBuf st) ""
    handleEvent st (KeyPaste "correct horse\n")
    d <- assertEq "the locked screen's field takes it whole and waits" ("correct horse", 0)
        =<< ((,) <$> coverTyped st <*> readIORef called)
    pure (and [a, b, c, d])
  where
    wrapped s = case splitAt 40 s of
        (line, []) -> line
        (line, more) -> line ++ "\r\n  " ++ wrapped more

-- | What still arrives of a paste that did not end is not keys.
testPasteLost :: IO Bool
testPasteLost = do
    st <- pasteState
    writeIORef (asInputBuf st) ""
    lost <- inputStep st False KeyPasteLost
    note <- readIORef (asStatusMsg st)
    still <- foldM (inputStep st) lost [KeyChar 'x', KeyEnter, KeyTab, KeyCtrlQ]
    buf <- readIORef (asInputBuf st)
    after <- inputStep st still KeyEscape
    _ <- inputStep st after (KeyChar 'y')
    typed <- readIORef (asInputBuf st)
    assertEq "lost paste: said, the rest dropped until Esc"
        (True, "Not pasted: the paste did not end. Press Esc to type again.", True, "", False, "y")
        (lost, note, still, buf, after, typed)
