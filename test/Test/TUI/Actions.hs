-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.TUI.Actions
-- Most functions in Actions are IO-heavy (session management, terminal control).
-- The refusal of file lines and payloads, and other testable behaviors.
module Test.TUI.Actions (runTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, takeMVar)
import Control.Exception (SomeException, evaluate, finally, try)
import Control.Monad (foldM, forM, replicateM, unless)
import System.Timeout (timeout)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import Test.Harness (TestClient(..), clientSend, createClientPair, handshakeClients)
import Test.Util (assertEq, getProjectTmpDir, together)
import Test.TUI.Sim.Util
    (mkTestState, addTestContact, addTestSession, addTestSessionWithHistory, isDlgNothing, isDlgPrompt)
import UmbraVox.Chat.Session (ChatSession, initChatSession, initChatSessionBob, sendChatMessage)
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetState(..))
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Chat.Session (csRatchet)
import UmbraVox.Identity.Store (identityStoreContacts)
import UmbraVox.Network.Listener (closeListener)
import UmbraVox.Network.ProviderRuntime (activeRuntimeProvider, connectWithProvider)
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.TUI.RuntimeNetwork (startListenerIfNeeded)
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..))
import UmbraVox.TUI.Actions.Export (startExport, exportToPath, startImport)
import UmbraVox.BuildProfile (BuildPluginId(..), pluginEnabled, pluginUnavailableStatus)
import UmbraVox.TUI.Actions.Session
    ( addLoopbackSession, addRequestSession, addSecureNotes, addSession, addSessionFor, recvLoopTUI
    , sendCurrentMessage, sendToSession, SendResult(..) )
import UmbraVox.Network.Listener (ListenerCallbacks(..))
import UmbraVox.TUI.Draft (selectSession, syncComposer)
import UmbraVox.TUI.RuntimeLock (resetIdentityKey)
import UmbraVox.TUI.RuntimeRelay (tuiCallbacks)
import UmbraVox.TUI.Handshake (KnockTarget(..), genIdentity, handshakeInitiatorTo)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Actions"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testFileLineSendsNothing
        , testFileLineInNotes
        , testReceivedFilePayload
        , testStartExportRejectsNegativeSelection
        , testExportToPathRejectsNegativeSelectionCallback
        , testStartImportRejectsNegativeSelection
        , testExportImportUtf8RoundTrip
        , testNumberInUse
        , testNotesAfterLock
        , testConcurrentRegister
        , testDuplicateRequest
        , testHistoryUnderThreads
        , testResetRefusesEarlier
        , testResetClosesRequests
        , testResetRemovesConversations
        , testStaleListenerStart
        ]
    pure (and results)

-- Finding:       "/file PATH" was offered in every build, the strict one
--                included, although the first production profile excludes
--                attachments (doc/SECURE-MVP.md).
-- Vulnerability: the payload named the sender's full canonical path (home
--                folder, user name) to the peer; the receiver dropped the
--                contents and showed that path.
-- Fix:           no file is sent: the line stays in the box with a status.
--                A received "/file:" payload is one fixed history line.
-- Verified:      the three tests below.

noFilesStatus :: String
noFilesStatus = "UmbraVOX sends no files: nothing was sent"

-- | A transport that records what is sent; a read waits for ever.
data Recorder = Recorder (IORef [BS.ByteString]) (MVar ())

instance TransportHandle Recorder where
    thSend (Recorder sent _) bs = modifyIORef' sent (++ [bs])
    thRecv (Recorder _ never) _ = takeMVar never >> pure BS.empty
    thClose _ = pure ()
    thInfo _ = "recorder"

-- | A file line to a VERIFIED contact (the one case that used to send):
-- nothing reaches the transport, the draft stays, no path in log or history.
testFileLineSendsNothing :: IO Bool
testFileLineSendsNothing = do
    st <- mkTestState
    let cfg = asConfig st
    logPath <- (</> "tui-actions-file.log") <$> getProjectTmpDir
    writeFile logPath ""
    writeIORef (cfgDebugLogPath cfg) logPath
    writeIORef (cfgDebugLogging cfg) True
    writeIORef (cfgEphemeral cfg) False
    genIdentity >>= writeIORef (cfgIdentity cfg) . Just
    peer <- genIdentity
    contact <- addTestContact st peer
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    session <- initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (ikX25519Public peer)
    case (contact, mFp, session) of
        (True, Just (Fingerprint fp), Just cs) -> do
            sent <- newIORef []
            never <- newEmptyMVar
            sid <- addSessionFor cfg (AnyTransport (Recorder sent never)) cs "peer" (Just fp)
            _ <- syncComposer st
            selectSession st sid
            before <- length <$> readIORef sent
            path <- canonicalizePath "UmbraVox.cabal"
            let line = "/file " ++ path
            writeIORef (asInputBuf st) line
            sendCurrentMessage st
            after <- length <$> readIORef sent
            draft <- readIORef (asInputBuf st)
            status <- readIORef (asStatusMsg st)
            history <- maybe (pure []) (historyLines) . Map.lookup sid =<< readIORef (cfgSessions cfg)
            logged <- readFile logPath
            _ <- evaluate (length logged)
            a <- assertEq "file line: nothing reaches the transport" before after
            b <- assertEq "file line: the draft stays" line draft
            c <- assertEq "file line: status" noFilesStatus status
            d <- assertEq "file line: no path in the history or the log" (False, False)
                (any (path `isInfixOf`) history, path `isInfixOf` logged)
            pure (a && b && c && d)
        _ -> assertEq "file line: set up" True False

-- | A row with no transport (the notes): the same refusal.
testFileLineInNotes :: IO Bool
testFileLineInNotes = do
    st <- mkTestState
    addSecureNotes st
    writeIORef (asInputBuf st) "/file /nowhere/at/all"
    sendCurrentMessage st
    draft <- readIORef (asInputBuf st)
    status <- readIORef (asStatusMsg st)
    a <- assertEq "file line in the notes: kept, refused" ("/file /nowhere/at/all", noFilesStatus) (draft, status)
    writeIORef (asInputBuf st) "/file:/nowhere/at/all"
    writeIORef (asStatusMsg st) ""
    sendCurrentMessage st
    draft2 <- readIORef (asInputBuf st)
    status2 <- readIORef (asStatusMsg st)
    b <- assertEq "the colon form: the same refusal" ("/file:/nowhere/at/all", noFilesStatus) (draft2, status2)
    pure (a && b)

-- | A "/file:" payload of an older or hostile peer: one fixed line, no
-- path, no contents, and the next message still arrives.
testReceivedFilePayload :: IO Bool
testReceivedFilePayload = do
    st <- mkTestState
    let cfg = asConfig st
    traffic <- newIORef []
    (alice, bob) <- createClientPair traffic
    handshakeClients alice bob
    bobSession <- readIORef (tcSession bob)
    case bobSession of
        Nothing -> assertEq "file payload: handshake" True False
        Just cs -> do
            sid <- addSession cfg (tcTransport bob) cs "alice"
            histRef <- siHistory . (Map.! sid) <$> readIORef (cfgSessions cfg)
            clientSend alice (BC.pack "/file:/home/someone/secret.txt:TOPSECRET")
            clientSend alice (BC.pack "still here")
            history <- map historyEntryLine . reverse <$> waitLines histRef (200 :: Int)
            let body = drop 2 . dropWhile (/= ']')
            a <- assertEq "file payload: one fixed line, then the next message"
                [ "Peer: [a file was sent; this version takes no files]", "Peer: still here" ]
                (map body history)
            b <- assertEq "file payload: no path and no contents" False
                (any (\l -> "secret" `isInfixOf` l || "TOPSECRET" `isInfixOf` l) history)
            pure (a && b)
  where
    waitLines ref n = do
        ls <- readIORef ref
        if length ls >= 2 || n <= 0 then pure ls else threadDelay 10000 >> waitLines ref (n - 1)

-- | Whether this build has chat export and import.
transfers :: Bool
transfers = pluginEnabled PluginChatTransfer

-- | The status expected here; a build without the transfer says so instead.
inBuild :: String -> String
inBuild offered
    | transfers = offered
    | otherwise = pluginUnavailableStatus PluginChatTransfer

testStartExportRejectsNegativeSelection :: IO Bool
testStartExportRejectsNegativeSelection = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) (-1)
    startExport st
    status <- readIORef (asStatusMsg st)
    dlg <- readIORef (asDialogMode st)
    a <- assertEq "startExport negative selection status" (inBuild "No contact selected") status
    b <- assertEq "startExport negative selection leaves no prompt" True (isDlgNothing dlg)
    pure (a && b)

testExportToPathRejectsNegativeSelectionCallback :: IO Bool
testExportToPathRejectsNegativeSelectionCallback = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) (-1)
    exportToPath st "build/test-export-negative-selection.enc"
    dlg <- readIORef (asDialogMode st)
    okPrompt <- assertEq "exportToPath opens password prompt" transfers (isDlgPrompt dlg)
    case dlg of
        Just (DlgPrompt _ onSubmit) -> do
            onSubmit "pw"
            status <- readIORef (asStatusMsg st)
            okStatus <- assertEq "exportToPath negative selection status" "No contact selected" status
            pure (okPrompt && okStatus)
        _ | transfers -> pure False
        _ -> do
            status <- readIORef (asStatusMsg st)
            okStatus <- assertEq "exportToPath refused status" (inBuild "") status
            pure (okPrompt && okStatus)

testStartImportRejectsNegativeSelection :: IO Bool
testStartImportRejectsNegativeSelection = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) (-1)
    startImport st
    status <- readIORef (asStatusMsg st)
    dlg <- readIORef (asDialogMode st)
    a <- assertEq "startImport negative selection status" (inBuild "No contact selected") status
    b <- assertEq "startImport negative selection leaves no prompt" True (isDlgNothing dlg)
    pure (a && b)

testExportImportUtf8RoundTrip :: IO Bool
testExportImportUtf8RoundTrip = do
    createDirectoryIfMissing True "build"
    let path = "build/test-export-utf8.enc"
        msgs =
            [ "[09:00] Peer: \x4F60\x597D"
            , "[09:01] You: \x1F44B cafe\x0301"
            ]
        password = "\x5BC6\x7801"
    exists <- doesFileExist path
    if exists then removeFile path else pure ()
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "peer" msgs
    writeIORef (asSelected st) 0
    exportToPath st path
    exportDlg <- readIORef (asDialogMode st)
    exportOk <- case exportDlg of
        Just (DlgPrompt _ onSubmit) -> onSubmit password >> pure True
        _ -> pure False
    sessions <- readIORef (cfgSessions (asConfig st))
    let si = case Map.toList sessions of
            (entry : _) -> snd entry
            [] -> error "test: expected a session in the map, found none"
    writeIORef (siHistory si) []
    startImport st
    importDlg1 <- readIORef (asDialogMode st)
    case importDlg1 of
        Just (DlgPrompt _ onPath) -> onPath path
        _ -> pure ()
    importDlg2 <- readIORef (asDialogMode st)
    importOk <- case importDlg2 of
        Just (DlgPrompt _ onPassword) -> onPassword password >> pure True
        _ -> pure False
    hist <- historyLines si
    status <- readIORef (asStatusMsg st)
    -- Since M40.2 the import status names the canonical path the file was
    -- read from (the containment check of resolveContainedPath), not the
    -- path as typed.  The file still exists here, so it resolves the same way.
    canon <- canonicalizePath path
    finalExists <- doesFileExist path
    if finalExists then removeFile path else pure ()
    -- A build without chat transfer offers no prompt, writes no file and
    -- leaves the emptied history empty.
    a <- assertEq "export/import utf8 prompt flow" (transfers, transfers) (exportOk, importOk)
    b <- assertEq "export/import utf8 history restored"
        (if transfers then map ("(imported) " ++) msgs else []) hist
    c <- assertEq "export/import utf8 status"
        (inBuild ("Imported " ++ show (length msgs) ++ " msgs from " ++ canon)) status
    d <- assertEq "export/import utf8 file written" transfers finalExists
    pure (a && b && c && d)

------------------------------------------------------------------------
-- Sessions and histories under several threads
------------------------------------------------------------------------

chatSession :: IO ChatSession
chatSession = initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 3)
    >>= maybe (ioError (userError "no chat session")) pure

recorder :: IORef [BS.ByteString] -> IO AnyTransport
recorder sent = AnyTransport . Recorder sent <$> newEmptyMVar

-- | A session number already in use is never taken over (a note would go to
-- that conversation).
testNumberInUse :: IO Bool
testNumberInUse = do
    st <- mkTestState
    let cfg = asConfig st
    victim <- addTestSession cfg "peer"
    writeIORef (cfgNextId cfg) victim
    sid <- addLoopbackSession cfg "notes"
    rows <- readIORef (cfgSessions cfg)
    assertEq "number in use: the notes take another, the session stays" (False, Just "peer", Just "notes")
        (sid == victim, siPeerName <$> Map.lookup victim rows, siPeerName <$> Map.lookup sid rows)

testNotesAfterLock :: IO Bool
testNotesAfterLock = do
    st <- mkTestState
    let cfg = asConfig st
    writeIORef (cfgLocked cfg) True
    _ <- addLoopbackSession cfg "notes"
    assertEq "locked: no session is registered" 0 . Map.size =<< readIORef (cfgSessions cfg)

-- | Private Notes opened while inbound sessions register: distinct numbers,
-- and a note is on no transport.
testConcurrentRegister :: IO Bool
testConcurrentRegister = do
    st <- mkTestState
    let cfg = asConfig st
    sent <- newIORef []
    cs <- chatSession
    let notes = replicateM 150 (addLoopbackSession cfg "notes")
        inbound = replicateM 150 (recorder sent >>= \t -> addSession cfg t cs "peer")
    ids <- together [notes, inbound, notes, inbound]
    rows <- readIORef (cfgSessions cfg)
    let all' = concat ids
        noteRows = [ Map.lookup i rows | i <- concat [ x | (n, x) <- zip [0 :: Int ..] ids, even n ] ]
    a <- assertEq "race: distinct numbers, every session kept" (600, 600) (length (nub all'), Map.size rows)
    before <- length <$> readIORef sent
    sentNotes <- forM noteRows $ \row -> case row of
        Just si | siPeerName si == "notes" -> True <$ sendToSession (BS.replicate 32 0) si (BC.pack "secret note")
        _ -> pure False
    after <- length <$> readIORef sent
    b <- assertEq "race: every note row is the notes" True (and sentNotes)
    c <- assertEq "race: a note appears on no transport" before after
    pure (a && b && c)

-- | Two handshakes of one identity finishing together: one request waits.
testDuplicateRequest :: IO Bool
testDuplicateRequest = do
    st <- mkTestState
    let cfg = asConfig st
    cs <- chatSession
    sent <- newIORef []
    let ask = do
            t <- recorder sent
            try (addRequestSession cfg t cs "peer"
                    (\si -> PendingRequest (BS.replicate 32 7) (BS.replicate 32 8)
                        "peer" 0 False False Nothing Nothing si))
    results <- together [ask, ask]
    waiting <- Map.size <$> readIORef (cfgRequests cfg)
    assertEq "race: one request of one identity, the other refused" (1, 1)
        (waiting, length [ () | Left (_ :: SomeException) <- results ])

-- | Sends a given byte stream, then ends.
newtype Feeder = Feeder (IORef BS.ByteString)

instance TransportHandle Feeder where
    thSend _ _ = pure ()
    thRecv (Feeder ref) n = atomicModifyIORef' ref (\b -> (BS.drop n b, BS.take n b))
    thClose _ = pure ()
    thInfo _ = "feeder"

-- | A receiver and @n@ frames for it, as they stand on the wire.
framesFor :: Int -> IO (ChatSession, BS.ByteString)
framesFor n = do
    let secret = BS.replicate 32 1
        spkSecret = BS.replicate 32 4
    spk <- maybe (ioError (userError "no key")) pure =<< X25519FFI.x25519 spkSecret X25519FFI.x25519Basepoint
    sender <- maybe (ioError (userError "no chat session")) pure
        =<< initChatSession secret BS.empty (BS.replicate 32 2) spk
    receiver <- initChatSessionBob secret BS.empty spkSecret
    let next (s, out) _ = sendChatMessage s (BS.replicate 32 0) (BC.pack "x") 0
            >>= either (ioError . userError . show) (\(s', w) -> pure (s', encodeMessage w : out))
    (_, frames) <- foldM next (sender, []) [1 .. n]
    pure (receiver, BS.concat (reverse frames))

-- | The receive loop's lines and another thread's entries: none is lost.
testHistoryUnderThreads :: IO Bool
testHistoryUnderThreads = do
    st <- mkTestState
    (cs, frames) <- framesFor 300
    ref <- newIORef cs
    lock <- newMVar ()
    hist <- newIORef []
    tracker <- newTracker False
    stream <- newIORef frames
    done <- newIORef False
    written <- newIORef (0 :: Int)
    -- The other writer goes on for as long as the loop receives (bounded).
    let receive = recvLoopTUI (asConfig st) 1 "peer" (AnyTransport (Feeder stream)) ref lock hist tracker
            >> writeIORef done True
        other = do
            stop <- readIORef done
            n <- readIORef written
            unless (stop || n >= 1000000) $ do
                atomicModifyIORef' hist (\es -> (noteEntry "other" : es, ()))
                writeIORef written (n + 1)
                other
    _ <- together [receive, other]
    -- 300 messages, the disconnect banner and the other thread's lines.
    others <- readIORef written
    assertEq "race: history entries" (301 + others) . length =<< readIORef hist

------------------------------------------------------------------------
-- Identity reset
------------------------------------------------------------------------

-- | A reset keeps no conversation: no entry, no ratchet key, no draft; the
-- contacts stay.
testResetRemovesConversations :: IO Bool
testResetRemovesConversations = do
    st <- mkTestState
    let cfg = asConfig st
    genIdentity >>= writeIORef (cfgIdentity cfg) . Just
    peer <- genIdentity
    contact <- addTestContact st peer
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    cs <- chatSession
    sent <- newIORef []
    never <- newEmptyMVar
    case (contact, mFp) of
        (True, Just (Fingerprint fp)) -> do
            sid <- addSessionFor cfg (AnyTransport (Recorder sent never)) cs "peer" (Just fp)
            addSecureNotes st
            selectSession st sid
            writeIORef (asInputBuf st) "half written"
            rows <- Map.elems <$> readIORef (cfgSessions cfg)
            contactsBefore <- storedContacts
            zeroBefore <- mapM keysZero rows
            resetIdentityKey st
            left <- Map.size <$> readIORef (cfgSessions cfg)
            peers <- Map.size <$> readIORef (cfgSessionPeers cfg)
            queues <- Map.size <$> readIORef (cfgPendingPlain cfg)
            zeroAfter <- mapM keysZero rows
            contactsAfter <- storedContacts
            shown <- syncComposer st
            draft <- readIORef (asInputBuf st)
            status <- readIORef (asStatusMsg st)
            -- A send that still holds an old row uses no key.
            before <- length <$> readIORef sent
            results <- mapM (\si -> sendToSession (BS.replicate 32 0) si (BC.pack "late")) rows
            after <- length <$> readIORef sent
            a <- assertEq "reset: no entry of the old identity stays" (2, 0, 0, 0) (length rows, left, peers, queues)
            b <- assertEq "reset: the ratchet keys are zero" ([False, False], [True, True]) (zeroBefore, zeroAfter)
            c <- assertEq "reset: the contacts stay" (1, 1) (contactsBefore, contactsAfter)
            d <- assertEq "reset: nothing is selected, the draft is gone" (True, "") (null shown, draft)
            e <- assertEq "reset: the status says what happened"
                "Identity reset: all conversations removed (notes too); contacts kept." status
            f <- assertEq "reset: a later send on an old row writes nothing"
                ([SendUnavailable, SendUnavailable], before) (results, after)
            pure (a && b && c && d && e && f)
          where
            storedContacts = readIORef (cfgIdentityStore (asConfig st))
                >>= maybe (pure 0) (fmap length . identityStoreContacts)
        _ -> assertEq "reset: set up" True False

keysZero :: SessionInfo -> IO Bool
keysZero si = case siCrypto si of
    BridgeCrypto _ -> pure True
    RatchetCrypto ref -> do
        rs <- csRatchet <$> readIORef ref
        keys <- mapM toByteString [fst (rsDHSend rs), rsRootKey rs, rsSendChain rs, rsRecvChain rs]
        pure (all (BS.all (== 0)) keys)

-- | A listener started with an identity replaced since answers as the
-- identity held now.
testStaleListenerStart :: IO Bool
testStaleListenerStart = do
    bob <- mkTestState
    let cfg = asConfig bob
    old <- genIdentity
    new <- genIdentity
    alice <- genIdentity
    writeIORef (cfgIdentity cfg) (Just new)
    contact <- addTestContact bob alice
    modifyIORef' (cfgLockGeneration cfg) (+ 1)
    listening <- startListenerIfNeeded bob old 19496 "test"
    mFp <- identityFingerprint (ikEd25519Public new) (ikX25519Public new)
    case mFp of
        Just fp -> (`finally` closeListener cfg) $ do
            at <- connectWithProvider activeRuntimeProvider "127.0.0.1" 19496
            let target = KnockTarget { ktFingerprint = fp, ktX25519 = ikX25519Public new
                                     , ktSalt = BS.empty, ktCardToken = BS.empty }
            r <- try (timeout 5000000 (handshakeInitiatorTo at alice target))
            anyClose at
            assertEq "stale listener start: it is the identity held now" (True, True, True)
                (contact, listening, either (\(_ :: SomeException) -> False) (maybe False (const True)) r)
        Nothing -> assertEq "stale listener: fingerprint" True False

-- | Notes that it was closed.  Its peer sends nothing and stays.
data Closer = Closer (IORef Bool) (MVar ())

instance TransportHandle Closer where
    thSend _ _ = pure ()
    thRecv (Closer _ quiet) _ = BS.empty <$ takeMVar quiet
    thClose (Closer ref _) = writeIORef ref True
    thInfo _ = "closer"

-- | A connection the listener began before the reset registers nothing.
testResetRefusesEarlier :: IO Bool
testResetRefusesEarlier = do
    st <- mkTestState
    let cfg = asConfig st
    cs <- chatSession
    cbs <- tuiCallbacks st
    resetIdentityKey st
    closed <- newIORef False
    quiet <- newEmptyMVar
    r <- try (lcAddSession cbs cfg (AnyTransport (Closer closed quiet)) cs "peer" Nothing)
    n <- Map.size <$> readIORef (cfgSessions cfg)
    wasClosed <- readIORef closed
    assertEq "reset: a handshake begun before registers nothing, its transport closed" (True, 0, True)
        (either (\(_ :: SomeException) -> True) (const False) r, n, wasClosed)

testResetClosesRequests :: IO Bool
testResetClosesRequests = do
    st <- mkTestState
    let cfg = asConfig st
    cs <- chatSession
    closed <- newIORef False
    quiet <- newEmptyMVar
    _ <- addRequestSession cfg (AnyTransport (Closer closed quiet)) cs "peer"
            (\si -> PendingRequest (BS.replicate 32 7) (BS.replicate 32 8) "peer" 0 False False Nothing Nothing si)
    resetIdentityKey st
    n <- Map.size <$> readIORef (cfgRequests cfg)
    wasClosed <- readIORef closed
    assertEq "reset: a pending request does not survive" (0, True) (n, wasClosed)
