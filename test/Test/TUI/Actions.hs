-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.TUI.Actions
-- Most functions in Actions are IO-heavy (session management, terminal control).
-- The refusal of file lines and payloads, and other testable behaviors.
module Test.TUI.Actions (runTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar)
import Control.Exception (evaluate)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import Test.Harness (TestClient(..), clientSend, createClientPair, handshakeClients)
import Test.Util (assertEq, getProjectTmpDir)
import Test.TUI.Sim.Util
    (mkTestState, addTestContact, addTestSession, addTestSessionWithHistory, isDlgNothing, isDlgPrompt)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..))
import UmbraVox.TUI.Actions.Export (startExport, exportToPath, startImport)
import UmbraVox.TUI.Actions.Session (addSecureNotes, addSession, addSessionFor, sendCurrentMessage)
import UmbraVox.TUI.Draft (selectSession, syncComposer)
import UmbraVox.TUI.Handshake (genIdentity)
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
    session <- initChatSession (BS.replicate 32 1) (BS.replicate 32 2) (ikX25519Public peer)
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

testStartExportRejectsNegativeSelection :: IO Bool
testStartExportRejectsNegativeSelection = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) (-1)
    startExport st
    status <- readIORef (asStatusMsg st)
    dlg <- readIORef (asDialogMode st)
    a <- assertEq "startExport negative selection status" "No contact selected" status
    b <- assertEq "startExport negative selection leaves no prompt" True (isDlgNothing dlg)
    pure (a && b)

testExportToPathRejectsNegativeSelectionCallback :: IO Bool
testExportToPathRejectsNegativeSelectionCallback = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) (-1)
    exportToPath st "build/test-export-negative-selection.enc"
    dlg <- readIORef (asDialogMode st)
    okPrompt <- assertEq "exportToPath opens password prompt" True (isDlgPrompt dlg)
    case dlg of
        Just (DlgPrompt _ onSubmit) -> do
            onSubmit "pw"
            status <- readIORef (asStatusMsg st)
            okStatus <- assertEq "exportToPath negative selection status" "No contact selected" status
            pure (okPrompt && okStatus)
        _ -> pure False

testStartImportRejectsNegativeSelection :: IO Bool
testStartImportRejectsNegativeSelection = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    writeIORef (asSelected st) (-1)
    startImport st
    status <- readIORef (asStatusMsg st)
    dlg <- readIORef (asDialogMode st)
    a <- assertEq "startImport negative selection status" "No contact selected" status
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
    a <- assertEq "export/import utf8 prompt flow" True (exportOk && importOk)
    b <- assertEq "export/import utf8 history restored" (map ("(imported) " ++) msgs) hist
    c <- assertEq "export/import utf8 status" ("Imported " ++ show (length msgs) ++ " msgs from " ++ canon) status
    pure (a && b && c)
