-- SPDX-License-Identifier: Apache-2.0
-- | Real TCP end-to-end hardening scenarios.
module Test.Hardening.TCP (runTests) where

import UmbraVox.App.Startup (syncContactsFromStore)
import UmbraVox.Protocol.Handshake (handshakeInitiator)
import UmbraVox.TUI.Actions.Session (addSessionFor, sendRelayNotice)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import Control.Monad (unless, when)
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Monad (forM, forM_, replicateM_, void)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, withMVar)
import Control.Exception (IOException, SomeException, catch, finally, try)
import Data.Either (isLeft, isRight)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import System.Timeout (timeout)
import Data.Char (toUpper)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Numeric (showHex)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import qualified Network.Socket as NS
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Posix.Files
    ( fileMode
    , getFileStatus
    , groupModes
    , otherModes
    , ownerReadMode
    , ownerWriteMode
    )

import Test.Harness
    ( TransportBackend(..), TestClient(..), closeClient
    , createClientPairWith, createNamedClientPairWith
    , handshakeClients, clientSend, clientRecv
    )
import Test.TUI.Sim.Util (addTestContact, addTestContactAt, mkTestState, withPlaceholderRelay)
import UmbraVox.Network.LookupCache (clearLookupCache)
import UmbraVox.App.Startup
    ( acceptPersistentContact, addPendingContact, addPersistentContact, markPersistentContactVerified )
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin
    ( Fingerprint(..), deriveInvitationCapability, InvEndpoint(..), InvRelay(..), formatFingerprint, identityFingerprint
    , shortFingerprint )
import UmbraVox.Identity.Store
    ( BlockedKey(..), ContactState(..), IdentityStore, StoreError(..), StoredContact(..), createIdentityStore
    , identityStoreBlock, identityStoreBlocked, identityStoreCardToken, identityStoreContacts
    , identityStoreRemoveContact, identityStoreSetContactCapability )
import System.FilePath ((</>))
import Test.Network.StemNet (withStemNet)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.TUI.Actions.Session (localSenderId, sendAcceptNotice, sendCurrentMessage, sendOrQueue)
import UmbraVox.App.Defaults (inboundHandshakeTimeoutUs, maxHeldPerRequest)
import UmbraVox.TUI.ContactCard (addContactFromCard, contactCardURIFor)
import UmbraVox.TUI.Requests (acceptRequest, acceptRequestShown, blockRequest, closeAllRequests, ignoreRequest)
import UmbraVox.Protocol.ControlPayload (encodeNameNotice)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.App.SessionTrust (markUnverified)
import UmbraVox.App.RuntimeLog (runtimeLoggingEnabled)
import UmbraVox.Chat.Contacts (lookupContact)
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNewConnDlg)
import UmbraVox.Network.AddressLearn (LearnInputs(..), learnAddress, observersOf)
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.Service
    ( DHTService(..), DHTServiceConfig(..), defaultDHTServiceConfig, serviceNodeSpec
    , startDHTService, stopDHTService )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), dhtSendRPC, genNodeIdentity)
import UmbraVox.Network.Discovery (dmDHTService, startDHTWith, stopDHT)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)
import UmbraVox.Protocol.Handshake (KnockTarget(..), handshakeProbe, handshakeResponderOpen)
import UmbraVox.TUI.RuntimeNetwork
    ( CardReachInputs(..), PresenceInputs(..), acceptLoopTUI, cardReachInputs, connectToContact
    , learnCardReachAddress, presenceInputs, probeOwnListener, publishCardReachRound
    , startListenerIfNeeded )
import UmbraVox.TUI.Types
    ( AppState(..), AppConfig(..), RequestPolicy(..), ReachMode(..), DialogMode(..), InputEvent(..)
    , SessionInfo(..), ContactStatus(..), PendingRequest(..), SessionId, historyLines, asConfig, currentReachMode
    )
import UmbraVox.TUI.RuntimeReach (setRequestPolicy)

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[Hardening/TCP] Running real TCP hardening tests..."
    results <- sequence
        [ testTCPHandshakeRoundTrip
        , testTCPBidirectional
        , testTUIBidirectionalRuntime
        , testTUIUtf8Runtime
        , testTUIRuntimeLogging
        , testTUIRuntimeLoggingFallbackProgress
        , testTUIListenerSingleOwner
        , testTUIDisconnectMarksOffline
        , testTUIContactStoredEndpoints
        , testTCPReconnectWithStableIdentities
        , testTCPLargePayload
        , testSilentPeersReleased
        , testRefusalDoesNotDelayAccept
        , testUnknownPeerRefusedByDefault
        , testPendingRowNotAContact
        , testAcceptNoticeOnRequestIgnored
        , testPendingRowPublishesNothing
        , testCardRequestAccepted
        , testCardRequestName
        , testCardRequestLateName
        , testSendAgainName
        , testRequestBlocked
        , testDuplicateRequests
        , testCrossedRequests
        , testRequesterLeaves
        , testUnreachedRequestNotSentLater
        , testAcceptanceSharesRelays
        , testCardRequestInTwilight
        , testCardRequestViaReachRecord
        , testLearnedAddressPublished
        , testTrustOnFirstUse
        , testKeyChangeRefused
        , testBlockedPublishesNothing
        , testNewCardKeepsContacts
        , testAcceptanceReconciled
        , testAcceptanceOutOfOrder
        ]
    let passed = length (filter id results)
        total = length results
    putStrLn $ "[Hardening/TCP] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

testTCPHandshakeRoundTrip :: IO Bool
testTCPHandshakeRoundTrip = do
    logRef <- newIORef []
    (alice, bob) <- createClientPairWith logRef (TCPBackend 19401)
    handshakeClients alice bob
    clientSend alice (BC.pack "tcp-hello")
    result <- newEmptyMVar
    _ <- forkIO $ putMVar result =<< clientRecv bob
    got <- clientRecvResult "tcp round-trip" result
    closeClient alice
    closeClient bob
    assertEq "tcp round-trip plaintext" (Just (BC.pack "tcp-hello")) got

testTCPBidirectional :: IO Bool
testTCPBidirectional = do
    logRef <- newIORef []
    (alice, bob) <- createClientPairWith logRef (TCPBackend 19402)
    handshakeClients alice bob
    -- The responder has no sending chain before the initiator's first
    -- message; it used to encrypt anyway, under keys derived from zeros
    -- (finding 2026-12-17), which is why this test once let Bob send first.
    early <- try (clientSend bob (BC.pack "too early")) :: IO (Either SomeException ())
    ok0 <- assertEq "tcp bidir: the responder cannot send first" True (isLeft early)
    clientSend alice (BC.pack "from-alice")
    bResult <- newEmptyMVar
    _ <- forkIO $ putMVar bResult =<< clientRecv bob
    bMsg <- clientRecvResult "tcp bidir bob" bResult
    clientSend bob (BC.pack "from-bob")
    aResult <- newEmptyMVar
    _ <- forkIO $ putMVar aResult =<< clientRecv alice
    aMsg <- clientRecvResult "tcp bidir alice" aResult
    closeClient alice
    closeClient bob
    ok1 <- assertEq "tcp bidir alice recv" (Just (BC.pack "from-bob")) aMsg
    ok2 <- assertEq "tcp bidir bob recv" (Just (BC.pack "from-alice")) bMsg
    pure (ok0 && ok1 && ok2)

testTUIBidirectionalRuntime :: IO Bool
testTUIBidirectionalRuntime = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgListenPort (asConfig alice)) 19406
    writeIORef (cfgListenPort (asConfig bob)) 19407
    requireContact alice bobIk
    requireContactAt bob aliceIk 19406
    listenerTid <- forkIO (acceptLoopTUI alice aliceIk 19406)
    let cleanup = do
            cleanupSessions alice
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
    (`finally` cleanup) $ do
        waitListening 19406 5000
        writeIORef (asDialogMode bob) (Just DlgNewConn)
        handleNewConnDlg bob (KeyChar '2')
        feedPrompt bob "127.0.0.1:19406"
        connectedAlice <- waitForSessionCount alice 1 5000
        connectedBob <- waitForSessionCount bob 1 5000
        okConnectedAlice <- assertEq "tui runtime alice connected" True connectedAlice
        okConnectedBob <- assertEq "tui runtime bob connected" True connectedBob

        -- Connected first: a made-up capability would not knock.
        confirmPair alice bobIk
        confirmPair bob aliceIk
        writeIORef (asInputBuf bob) "from-bob"
        sendCurrentMessage bob
        bobLoggedSend <- waitForHistoryLine bob "You: from-bob" 5000
        aliceSawBob <- waitForHistoryLine alice "Peer: from-bob" 5000
        okBobLoggedSend <- assertEq "tui runtime bob local echo" True bobLoggedSend
        okAliceSawBob <- assertEq "tui runtime alice recv" True aliceSawBob

        writeIORef (asInputBuf alice) "from-alice"
        sendCurrentMessage alice
        aliceLoggedSend <- waitForHistoryLine alice "You: from-alice" 5000
        bobSawAlice <- waitForHistoryLine bob "Peer: from-alice" 5000
        okAliceLoggedSend <- assertEq "tui runtime alice local echo" True aliceLoggedSend
        okBobSawAlice <- assertEq "tui runtime bob recv" True bobSawAlice

        pure
            ( okConnectedAlice && okConnectedBob
           && okBobLoggedSend && okAliceSawBob
           && okAliceLoggedSend && okBobSawAlice
            )

testTUIUtf8Runtime :: IO Bool
testTUIUtf8Runtime = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgListenPort (asConfig alice)) 19416
    requireContact alice bobIk
    requireContactAt bob aliceIk 19416
    listenerTid <- forkIO (acceptLoopTUI alice aliceIk 19416)
    let cleanup = do
            cleanupSessions alice
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
        msg = "\x4F60\x597D \x1F44B cafe\x0301"
    (`finally` cleanup) $ do
        waitListening 19416 5000
        writeIORef (asDialogMode bob) (Just DlgNewConn)
        handleNewConnDlg bob (KeyChar '2')
        feedPrompt bob "127.0.0.1:19416"
        connectedAlice <- waitForSessionCount alice 1 5000
        connectedBob <- waitForSessionCount bob 1 5000
        -- Connected first: a made-up capability would not knock.
        confirmPair alice bobIk
        confirmPair bob aliceIk
        writeIORef (asInputBuf bob) msg
        sendCurrentMessage bob
        bobLoggedSend <- waitForHistoryLine bob ("You: " ++ msg) 5000
        aliceSawBob <- waitForHistoryLine alice ("Peer: " ++ msg) 5000
        okConnectedAlice <- assertEq "tui utf8 alice connected" True connectedAlice
        okConnectedBob <- assertEq "tui utf8 bob connected" True connectedBob
        okBobLoggedSend <- assertEq "tui utf8 bob local echo" True bobLoggedSend
        okAliceSawBob <- assertEq "tui utf8 alice recv" True aliceSawBob
        pure (okConnectedAlice && okConnectedBob && okBobLoggedSend && okAliceSawBob)

testTUIRuntimeLogging :: IO Bool
testTUIRuntimeLogging = do
    let logPath = "build/test-runtime-events.log"
    -- One file for each of the two apps: each has its own log lock.
    let bobLog = logPath ++ ".bob"
    createDirectoryIfMissing True "build"
    forM_ [logPath, bobLog] $ \path -> doesFileExist path >>= \e -> whenExists e (removeFile path)
    alice <- mkTestState
    bob <- mkTestState
    -- Disable ephemeral mode so runtime logging can write to disk
    writeIORef (cfgEphemeral (asConfig alice)) False
    writeIORef (cfgEphemeral (asConfig bob)) False
    writeIORef (cfgDebugLogging (asConfig alice)) True
    writeIORef (cfgDebugLogging (asConfig bob)) True
    writeIORef (cfgDebugLogPath (asConfig alice)) logPath
    writeIORef (cfgDebugLogPath (asConfig bob)) bobLog
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgListenPort (asConfig alice)) 19408
    requireContact alice bobIk
    requireContactAt bob aliceIk 19408
    listenerTid <- forkIO (acceptLoopTUI alice aliceIk 19408)
    let cleanup = do
            cleanupSessions alice
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
    (`finally` cleanup) $ do
        waitListening 19408 5000
        writeIORef (asDialogMode bob) (Just DlgNewConn)
        handleNewConnDlg bob (KeyChar '2')
        feedPrompt bob "127.0.0.1:19408"
        connectedAlice <- waitForSessionCount alice 1 5000
        connectedBob <- waitForSessionCount bob 1 5000
        writeIORef (asInputBuf bob) "log-from-bob"
        sendCurrentMessage bob
        _ <- waitForHistoryLine alice "Peer: log-from-bob" 5000
        writeIORef (asInputBuf alice) "log-from-alice"
        sendCurrentMessage alice
        _ <- waitForHistoryLine bob "Peer: log-from-alice" 5000
        logExists <- waitForFile logPath 5000
        logReady <- waitForLogEvents [(alice, logPath), (bob, bobLog)]
            [ "session.established.remote"
            , "message.send"
            , "message.recv"
            ]
            5000
        permsOk <- logFilePrivate logPath
        redactionOk <- runtimeLogRedactionOk [(alice, logPath), (bob, bobLog)]
        okConnectedAlice <- assertEq "tui runtime log alice connected" True connectedAlice
        okConnectedBob <- assertEq "tui runtime log bob connected" True connectedBob
        okLogExists <- assertEq "tui runtime log file exists" True logExists
        okPerms <- assertEq "tui runtime log file perms" True permsOk
        okRedaction <- assertEq "tui runtime log metadata redacted" True redactionOk
        okLogReady <- assertEq "tui runtime log events" True logReady
        pure
            ( okConnectedAlice && okConnectedBob
           && okLogExists && okPerms && okRedaction && okLogReady
            )

testTUIRuntimeLoggingFallbackProgress :: IO Bool
testTUIRuntimeLoggingFallbackProgress = do
    let logPath = "build/test-runtime-fallback-events.log"
    -- One file for each of the two apps: each has its own log lock.
    let bobLog = logPath ++ ".bob"
    createDirectoryIfMissing True "build"
    forM_ [logPath, bobLog] $ \path -> doesFileExist path >>= \e -> whenExists e (removeFile path)
    -- Find a suitable port for alice: the first bindable port in the default
    -- fallback list, plus acquire blocker sockets on all preceding default
    -- ports so the fallback scan reaches alice's port.
    mPortSetup <- acquireFallbackPortSetup defaultFallbackPorts
    case mPortSetup of
        Nothing -> do
            -- A check that cannot run is a failure (audit M8).
            putStrLn "  FAIL: [Hardening/TCP] tui runtime fallback: no free port window"
            pure False
        Just (blockers, alicePort) -> do
            alice <- mkTestState
            bob <- mkTestState
            -- Disable ephemeral mode so runtime logging can write to disk
            writeIORef (cfgEphemeral (asConfig alice)) False
            writeIORef (cfgEphemeral (asConfig bob)) False
            writeIORef (cfgDebugLogging (asConfig alice)) True
            writeIORef (cfgDebugLogging (asConfig bob)) True
            writeIORef (cfgDebugLogPath (asConfig alice)) logPath
            writeIORef (cfgDebugLogPath (asConfig bob)) bobLog
            aliceIk <- genIdentity
            bobIk <- genIdentity
            writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
            writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
            writeIORef (cfgListenPort (asConfig alice)) alicePort
            requireContact alice bobIk
            requireContactAt bob aliceIk alicePort
            listenerTid <- forkIO (acceptLoopTUI alice aliceIk alicePort)
            let cleanup = do
                    cleanupSessions alice
                    cleanupSessions bob
                    killThread listenerTid `catch` ignoreError
                    mapM_ (\s -> NS.close s `catch` ignoreError) blockers
                    threadDelay 50000
            (`finally` cleanup) $ do
                waitListening alicePort 5000
                writeIORef (asDialogMode bob) (Just DlgNewConn)
                handleNewConnDlg bob (KeyChar '2')
                feedPrompt bob "127.0.0.1"
                connectedAlice <- waitForSessionCount alice 1 5000
                connectedBob <- waitForSessionCount bob 1 5000
                finalStatus <- waitForStatusLine bob "Connected #" 5000
                logReady <- waitForLogEvents [(alice, logPath), (bob, bobLog)]
                    [ "transport.connect.attempt_defaults"
                    , "transport.connect.try_port"
                    , "session.established.remote"
                    ]
                    5000
                redactionOk <- runtimeLogRedactionOk [(alice, logPath), (bob, bobLog)]
                let expectedEndpoint = "127.0.0.1:" ++ show alicePort
                unless (connectedAlice && connectedBob) $ do
                    now <- readIORef (asStatusMsg bob)
                    putStrLn ("  ...: port " ++ show alicePort ++ ", bob's last status: " ++ now)
                okConnectedAlice <- assertEq "tui runtime fallback alice connected" True connectedAlice
                okConnectedBob <- assertEq "tui runtime fallback bob connected" True connectedBob
                okFinalStatus <- assertEq "tui runtime fallback final status shows resolved endpoint" True
                    (expectedEndpoint `isInfixOf` finalStatus)
                okLogReady <- assertEq "tui runtime fallback log events" True logReady
                okRedaction <- assertEq "tui runtime fallback metadata redacted" True redactionOk
                pure (okConnectedAlice && okConnectedBob && okFinalStatus && okLogReady && okRedaction)

testTUIListenerSingleOwner :: IO Bool
testTUIListenerSingleOwner = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    let port = 19410
    started <- startListenerIfNeeded st ik port "test"
    mTid1 <- waitForListenerThread st 5000
    startedAgain <- startListenerIfNeeded st ik port "duplicate"
    mTid2 <- readIORef (cfgListenerThread (asConfig st))
    status <- readIORef (asStatusMsg st)
    cleanupListener st
    okStarted <- assertEq "tui listener first start" True started
    okTracked <- assertEq "tui listener tracked" True (isJust mTid1)
    okSkipped <- assertEq "tui listener duplicate skipped" False startedAgain
    okPreserved <- assertEq "tui listener tid preserved" True (sameThread mTid1 mTid2)
    okStatus <- assertEq "tui listener duplicate status"
        ("Listener already running on " ++ show port)
        status
    pure (okStarted && okTracked && okSkipped && okPreserved && okStatus)

testTUIDisconnectMarksOffline :: IO Bool
testTUIDisconnectMarksOffline = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    writeIORef (cfgListenPort (asConfig alice)) 19409
    requireContact alice bobIk
    requireContactAt bob aliceIk 19409
    listenerTid <- forkIO (acceptLoopTUI alice aliceIk 19409)
    let cleanup = do
            cleanupSessions alice
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
    (`finally` cleanup) $ do
        waitListening 19409 5000
        writeIORef (asDialogMode bob) (Just DlgNewConn)
        handleNewConnDlg bob (KeyChar '2')
        feedPrompt bob "127.0.0.1:19409"
        connectedAlice <- waitForSessionCount alice 1 5000
        connectedBob <- waitForSessionCount bob 1 5000
        closeOnlyTransport bob
        aliceOffline <- waitForSessionOffline alice 5000
        aliceLostHistory <- waitForAnyHistoryLine alice
            ["[Connection lost]", "[Peer disconnected]"]
            5000
        okConnectedAlice <- assertEq "tui disconnect alice connected" True connectedAlice
        okConnectedBob <- assertEq "tui disconnect bob connected" True connectedBob
        okAliceOffline <- assertEq "tui disconnect alice offline" True aliceOffline
        okAliceLostHistory <- assertEq "tui disconnect alice history" True aliceLostHistory
        pure
            ( okConnectedAlice && okConnectedBob
           && okAliceOffline && okAliceLostHistory
            )

testTCPReconnectWithStableIdentities :: IO Bool
testTCPReconnectWithStableIdentities = do
    logRef1 <- newIORef []
    (alice1, bob1) <- createClientPairWith logRef1 (TCPBackend 19403)
    handshakeClients alice1 bob1
    aliceId <- pure (tcIdentity alice1)
    bobId <- pure (tcIdentity bob1)
    closeClient alice1
    closeClient bob1

    logRef2 <- newIORef []
    (alice2, bob2) <-
        createNamedClientPairWith logRef2 (TCPBackend 19404)
            "alice" (Just aliceId) "bob" (Just bobId)
    handshakeClients alice2 bob2
    clientSend alice2 (BC.pack "reconnected")
    result <- newEmptyMVar
    _ <- forkIO $ putMVar result =<< clientRecv bob2
    got <- clientRecvResult "tcp reconnect" result
    closeClient alice2
    closeClient bob2
    assertEq "tcp reconnect payload" (Just (BC.pack "reconnected")) got

testTCPLargePayload :: IO Bool
testTCPLargePayload = do
    logRef <- newIORef []
    (alice, bob) <- createClientPairWith logRef (TCPBackend 19405)
    handshakeClients alice bob
    let payload = BS.replicate 32768 0x5a
    clientSend alice payload
    result <- newEmptyMVar
    _ <- forkIO $ putMVar result =<< clientRecv bob
    got <- clientRecvResult "tcp large payload" result
    closeClient alice
    closeClient bob
    assertEq "tcp large payload preserved" (Just payload) got

clientRecvResult :: String -> MVar (Maybe BS.ByteString) -> IO (Maybe BS.ByteString)
clientRecvResult _label = takeMVar

feedPrompt :: AppState -> String -> IO ()
feedPrompt st chars = do
    mapM_ (\c -> handleDialog st (KeyChar c)) chars
    handleDialog st KeyEnter

-- | Wait until something listens on the TCP port, read from the system's own
-- table: a probe connection would count as a caller, and a dial made before
-- the listener is up is refused at once.
waitListening :: Int -> Int -> IO ()
waitListening port ms = do
    rows <- concat <$> mapM (fmap (map words . lines . BC.unpack) . BS.readFile) ["/proc/net/tcp", "/proc/net/tcp6"]
    let hex = map toUpper (showHex port "")
        ending = ':' : replicate (4 - length hex) '0' ++ hex
        up = or [ ending `isSuffixOf` local | (_ : local : _ : "0A" : _) <- rows ]
    if up then pure ()
        else if ms <= 0 then putStrLn ("  FAIL: nothing listens on port " ++ show port)
        else threadDelay 10000 >> waitListening port (ms - 10)

waitForSessionCount :: AppState -> Int -> Int -> IO Bool
waitForSessionCount st expected timeoutMs
    | timeoutMs <= 0 = do
        sessions <- readIORef (cfgSessions (asConfig st))
        pure (Map.size sessions >= expected)
    | otherwise = do
        sessions <- readIORef (cfgSessions (asConfig st))
        if Map.size sessions >= expected
            then pure True
            else threadDelay 10000 >> waitForSessionCount st expected (timeoutMs - 10)

waitForStatusLine :: AppState -> String -> Int -> IO String
waitForStatusLine st needle timeoutMs
    | timeoutMs <= 0 = readIORef (asStatusMsg st)
    | otherwise = do
        status <- readIORef (asStatusMsg st)
        if needle `isInfixOf` status
            then pure status
            else threadDelay 10000 >> waitForStatusLine st needle (timeoutMs - 10)

waitForHistoryLine :: AppState -> String -> Int -> IO Bool
waitForHistoryLine st needle timeoutMs
    | timeoutMs <= 0 = maybe (pure False) hasLine =<< getOnlySession st
    | otherwise = do
        found <- maybe (pure False) hasLine =<< getOnlySession st
        if found
            then pure True
            else threadDelay 10000 >> waitForHistoryLine st needle (timeoutMs - 10)
  where
    hasLine si = any (isInfixOf needle) <$> historyLines si

waitForAnyHistoryLine :: AppState -> [String] -> Int -> IO Bool
waitForAnyHistoryLine st needles timeoutMs
    | timeoutMs <= 0 = maybe (pure False) hasAnyLine =<< getOnlySession st
    | otherwise = do
        found <- maybe (pure False) hasAnyLine =<< getOnlySession st
        if found
            then pure True
            else threadDelay 10000 >> waitForAnyHistoryLine st needles (timeoutMs - 10)
  where
    hasAnyLine si = do
        history <- historyLines si
        pure (any (\needle -> any (isInfixOf needle) history) needles)

waitForFile :: FilePath -> Int -> IO Bool
waitForFile path timeoutMs
    | timeoutMs <= 0 = doesFileExist path
    | otherwise = do
        exists <- doesFileExist path
        if exists
            then pure True
            else threadDelay 10000 >> waitForFile path (timeoutMs - 10)

waitForSessionOffline :: AppState -> Int -> IO Bool
waitForSessionOffline st timeoutMs
    | timeoutMs <= 0 = maybe (pure False) isOffline =<< getOnlySession st
    | otherwise = do
        offline <- maybe (pure False) isOffline =<< getOnlySession st
        if offline
            then pure True
            else threadDelay 10000 >> waitForSessionOffline st (timeoutMs - 10)
  where
    isOffline si = do
        status <- readIORef (siStatus si)
        let noTransport = case siTransport si of
                Nothing -> True
                Just _ -> False
            noRecvThread = case siRecvTid si of
                Nothing -> True
                Just _ -> False
        pure (status == Offline && noTransport && noRecvThread)

logFilePrivate :: FilePath -> IO Bool
logFilePrivate path = do
    exists <- doesFileExist path
    if not exists
        then pure False
        else do
            status <- getFileStatus path
            let mode = fileMode status
                ownerOk = mode .&. ownerReadMode /= 0 && mode .&. ownerWriteMode /= 0
                groupClear = mode .&. groupModes == 0
                otherClear = mode .&. otherModes == 0
            pure (ownerOk && groupClear && otherClear)

runtimeLogRedactionOk :: [(AppState, FilePath)] -> IO Bool
runtimeLogRedactionOk logs = do
    contents <- readLogs logs
    let hasRedactedPeer = "peer=\"[redacted]\"" `isInfixOf` contents
        hasRedactedPort = "port=\"[redacted]\"" `isInfixOf` contents
        leaksHost = "127.0.0.1" `isInfixOf` contents
        leaksPort = "19408" `isInfixOf` contents
        leaksPeerPayload = "log-from-bob" `isInfixOf` contents || "log-from-alice" `isInfixOf` contents
    pure (hasRedactedPeer && hasRedactedPort && not leaksHost && not leaksPort && not leaksPeerPayload)

getOnlySession :: AppState -> IO (Maybe SessionInfo)
getOnlySession st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    pure $ snd <$> Map.lookupMin sessions

cleanupSessions :: AppState -> IO ()
cleanupSessions st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    mapM_ cleanupSession (Map.elems sessions)

cleanupSession :: SessionInfo -> IO ()
cleanupSession si = do
    case siTransport si of
        Just t -> anyClose t `catch` ignoreError
        Nothing -> pure ()
    case siRecvTid si of
        Just tid -> killThread tid `catch` ignoreError
        Nothing -> pure ()

cleanupListener :: AppState -> IO ()
cleanupListener st = do
    mTid <- readIORef (cfgListenerThread (asConfig st))
    case mTid of
        Just tid -> killThread tid `catch` ignoreError
        Nothing -> pure ()
    writeIORef (cfgListenerThread (asConfig st)) Nothing

waitForListenerThread :: AppState -> Int -> IO (Maybe ThreadId)
waitForListenerThread st timeoutMs
    | timeoutMs <= 0 = readIORef (cfgListenerThread (asConfig st))
    | otherwise = do
        mTid <- readIORef (cfgListenerThread (asConfig st))
        case mTid of
            Just _ -> pure mTid
            Nothing -> threadDelay 10000 >> waitForListenerThread st (timeoutMs - 10)

sameThread :: Maybe ThreadId -> Maybe ThreadId -> Bool
sameThread (Just tid1) (Just tid2) = tid1 == tid2
sameThread _ _ = False

closeOnlyTransport :: AppState -> IO ()
closeOnlyTransport st = do
    mSession <- getOnlySession st
    case mSession >>= siTransport of
        Just t -> do
            _ <- forkIO (anyClose t `catch` ignoreError)
            pure ()
        Nothing -> pure ()

ignoreError :: SomeException -> IO ()
ignoreError _ = pure ()

whenExists :: Bool -> IO () -> IO ()
whenExists True action = action
whenExists False _ = pure ()

waitForLogEvents :: [(AppState, FilePath)] -> [String] -> Int -> IO Bool
waitForLogEvents logs needles timeoutMs = do
    contents <- readLogs logs
    let found = all (`isInfixOf` contents) needles
    if found || timeoutMs <= 0
        then pure found
        else threadDelay 10000 >> waitForLogEvents logs needles (timeoutMs - 10)

-- | The logs as they stand.  GHC refuses a file that is open for reading
-- and writing at once, so each is read under its writer's lock and in full
-- (a lazy read kept the handle open and the next line or read failed with
-- "resource busy").
readLogs :: [(AppState, FilePath)] -> IO String
readLogs logs = fmap concat . forM logs $ \(st, path) ->
    withMVar (cfgLogLock (asConfig st)) $ \_ -> do
        exists <- doesFileExist path
        if exists then BC.unpack <$> BS.readFile path else pure ""

-- | Default ports used by the UmbraVOX port-fallback scan.
-- Must match Protocol.Encoding.defaultPorts.
defaultFallbackPorts :: [Int]
defaultFallbackPorts = [7853, 7854, 7855, 9999, 7856, 7857, 7858, 7859, 7860]

-- | Try to acquire a set of TCP listener sockets to block the ports preceding
-- alice's chosen port in 'defaultFallbackPorts', and find the first port that
-- alice can bind.
--
-- Strategy:
--   * Walk 'defaultFallbackPorts' from the front.
--   * For each port, attempt to bind a TCP listener.
--   * If we can bind: keep it as a non-handshaking blocker (the UmbraVOX
--     fallback scan will fail the handshake and advance to the next port).
--     This is alice's candidate port — close the blocker and let alice bind it.
--   * If we CANNOT bind (externally occupied): check whether the external
--     service will accept a TCP connection.  If it does, the fallback scan
--     would establish a real session there and never reach alice — skip the
--     test by returning Nothing.  If TCP refuses, that's safe (scan will
--     advance naturally).
--
-- Returns Nothing if no suitable window is found; otherwise (blockers, alicePort).
acquireFallbackPortSetup :: [Int] -> IO (Maybe ([NS.Socket], Int))
acquireFallbackPortSetup ports = go [] ports
  where
    go _blockers [] = pure Nothing
    go blockers (p:ps) = do
        mSock <- tryBindPort p
        case mSock of
            Just sock -> do
                -- We can bind this port.  Close our probe socket and hand the
                -- port to alice (alice's acceptLoopTUI will bind it).
                NS.close sock `catch` ignoreError
                pure (Just (blockers, p))
            Nothing -> do
                -- Port externally occupied.  Check if TCP connects there.
                tcpAccepts <- portAcceptsTCP p
                if tcpAccepts
                    then do
                        -- External service accepts connections: the fallback
                        -- scan would succeed here before reaching alice's port.
                        -- Release all blockers we've accumulated and skip.
                        mapM_ (\s -> NS.close s `catch` ignoreError) blockers
                        pure Nothing
                    else
                        -- Port refuses TCP (closed/filtered): the fallback scan
                        -- will skip it.  Continue looking for alice's port.
                        go blockers ps

    tryBindPort port = do
        let hints = NS.defaultHints
                { NS.addrSocketType = NS.Stream
                , NS.addrFlags = [NS.AI_PASSIVE]
                }
        addrs <- NS.getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
                    `catch` \(_ :: SomeException) -> pure []
        case addrs of
            [] -> pure Nothing
            (addr:_) -> do
                sock <- NS.openSocket addr
                let acquire = do
                        NS.setSocketOption sock NS.ReuseAddr 1
                        NS.bind sock (NS.addrAddress addr)
                        NS.listen sock 1
                        pure (Just sock)
                    onErr (_ :: SomeException) = do
                        NS.close sock `catch` \(_ :: SomeException) -> pure ()
                        pure Nothing
                acquire `catch` onErr

    portAcceptsTCP port = do
        let hints = NS.defaultHints { NS.addrSocketType = NS.Stream }
        addrs <- NS.getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
                    `catch` \(_ :: SomeException) -> pure []
        case addrs of
            [] -> pure False
            (addr:_) -> do
                sock <- NS.openSocket addr
                let connect = do
                        NS.connect sock (NS.addrAddress addr)
                        NS.close sock `catch` \(_ :: SomeException) -> pure ()
                        pure True
                    onErr (_ :: SomeException) = do
                        NS.close sock `catch` \(_ :: SomeException) -> pure ()
                        pure False
                connect `catch` onErr

-- | A verified contact is reached through its stored endpoint
-- with discovery and services off ("Manual" row of
-- doc/recovery/USABLE-MVP.md; AT-06), typed as its full fingerprint into
-- the connect prompt.  Finding (2026-12-16): the stored
-- endpoints were never used, so this reported "No presence transport
-- enabled".  Negative: a contact pinned to another identity, whose
-- endpoint leads to the same listener, is refused by the pin and no
-- session is added.
testTUIContactStoredEndpoints :: IO Bool
testTUIContactStoredEndpoints = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    carolIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    tmp <- getProjectTmpDir
    let dir = tmp </> "tcp-contact-endpoints"
        storePath = dir </> "bob.store"
        port = 19412
    createDirectoryIfMissing True dir
    removeFile storePath `catch` ignoreError
    pw <- fromByteString (strToBS "tcp contact endpoint test passphrase")
    eStore <- createIdentityStore storePath pw bobIk
    mAliceFp <- fingerprintOf aliceIk
    mCarolFp <- fingerprintOf carolIk
    case (eStore, mAliceFp, mCarolFp) of
        (Right store, Just aliceFp, Just carolFp) -> do
            writeIORef (cfgIdentityStore (asConfig bob)) (Just store)
            let endpoint = InvEndpoint "127.0.0.1" (fromIntegral port)
            okA <- addVerified bob aliceIk aliceFp endpoint
            -- Carol's pin, with an endpoint where Alice answers.
            okC <- addVerified bob carolIk carolFp endpoint
            writeIORef (cfgListenPort (asConfig alice)) port
            requireContact alice bobIk
            listenerTid <- forkIO (acceptLoopTUI alice aliceIk port)
            let cleanup = do
                    cleanupSessions alice
                    cleanupSessions bob
                    killThread listenerTid `catch` ignoreError
                    threadDelay 50000
            (`finally` cleanup) $ do
                waitListening port 5000
                -- Negative first: the pin refuses Alice at Carol's endpoint.
                connectPrompt bob (formatFingerprint carolFp)
                refused <- waitForStatusLine bob
                    ("Addresses of " ++ shortFingerprint carolFp ++ " did not connect") 10000
                noSession <- (== 0) . Map.size <$> readIORef (cfgSessions (asConfig bob))
                connectPrompt bob (formatFingerprint aliceFp)
                connected <- waitForSessionCount bob 1 10000
                status <- waitForStatusLine bob "Connected #" 5000
                a <- assertEq "contacts added and verified" True (okA && okC)
                b <- assertEq "wrong identity at the endpoint refused by the pin" True
                    (("Addresses of " ++ shortFingerprint carolFp ++ " did not connect") `isInfixOf` refused)
                c <- assertEq "no session for the refused contact" True noSession
                d <- assertEq "verified contact reached through its stored endpoint" True connected
                e <- assertEq "connected status names the contact" True
                    (("to " ++ shortFingerprint aliceFp) `isInfixOf` status)
                pure (a && b && c && d && e)
        _ -> do
            putStrLn "  FAIL: contact endpoint test: identity store or fingerprints unavailable"
            pure False
  where
    fingerprintOf ik = identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    connectPrompt st fpText = do
        writeIORef (asDialogMode st) (Just DlgNewConn)
        handleNewConnDlg st (KeyChar '2')
        feedPrompt st fpText

-- | Contact requests (owner decision 2026-12-18, CONTACT-CARD.md section 4;
-- MVP-S08: with requests set to card, a holder of the card becomes a
-- request): an unknown peer with the card is a request, out of the session
-- list, its messages held (at most 'maxHeldPerRequest'); accepting makes it
-- an UNVERIFIED contact and shows them.  The dialer's side: its row is
-- pending with the card's token, the session is marked "[?]" and gets no
-- file until the peer accepts; then the row is accepted and can be verified.
testCardRequestAccepted :: IO Bool
testCardRequestAccepted = do
    (alice, bob, _, port, listenerTid) <- requestPair 19425 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        uri <- bobCard bob port
        dialWithCard alice uri
        st <- waitForStatusLine bob "New request:" 5000
        _ <- waitForSessionCount alice 1 5000
        bobIk <- maybe (ioError (userError "bob has no identity")) pure =<< readIORef (cfgIdentity (asConfig bob))
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure =<< readIORef (cfgIdentity (asConfig alice))
        contact <- storedContactFor alice bobIk
        marked <- markedNames alice
        writeIORef (asSelected alice) 0
        writeIORef (asInputBuf alice) "/file UmbraVox.cabal"
        sendCurrentMessage alice
        fileStatus <- readIORef (asStatusMsg alice)
        early <- maybe (pure (Right ()))
            (\c -> markPersistentContactVerified (asConfig alice) (scFingerprint c) True) contact
        -- The composer refuses a pending contact (R21); the cap is the
        -- receiver's, so the dialer sends past its composer here.
        sendHeld alice 10
        waitHeld bob
        threadDelay 500000
        listed <- Map.size <$> readIORef (cfgSessions (asConfig bob))
        held <- requestHistory bob
        answer <- answerFirst 0 acceptRequest (asConfig bob)
        afterSessions <- Map.size <$> readIORef (cfgSessions (asConfig bob))
        pending <- Map.size <$> readIORef (cfgRequests (asConfig bob))
        bobContact <- storedContactFor bob aliceIk
        a <- assertEq "requests card: a holder of the card is a request, not in the session list" (True, 0)
            ("New request:" `isInfixOf` st, listed)
        b <- assertEq "the dialer's row is PENDING with the card's token; the session is marked [?]; \
\                       \no file goes to it; a pending contact cannot be verified"
            (Just (ContactPending, False, 16), True, True, Left StoreNotAccepted)
            ( (\c -> (scState c, scVerified c, BS.length (scCardToken c))) <$> contact
            , any ("[?] " `isPrefixOf`) marked
            , "UmbraVOX sends no files" `isInfixOf` fileStatus
            , early )
        c <- assertEq "a request holds at most 8 messages" (maxHeldPerRequest, True)
            (length held, any ("held-1" `isInfixOf`) held)
        inMemory <- maybe (pure False)
            (\x -> isJust . lookupContact (scFingerprint x) <$> readIORef (cfgContacts (asConfig bob))) bobContact
        -- The UNVERIFIED warning is in the confirmation note (L22-21), which
        -- comes with the other side's notice; Accept itself says to wait.
        warned <- waitForHistoryLine alice "UNVERIFIED until you compare fingerprints" 5000
        d <- assertEq "accepting: a session in the list, an UNVERIFIED contact (stored and in memory), nothing pending"
            (True, True, 1, 0, Just False, True)
            (" to confirm" `isInfixOf` answer, warned, afterSessions, pending, scVerified <$> bobContact, inMemory)
        -- MVP-S04/S05 (UAT-05, UAT-08): Bob's acceptance notice makes Alice's
        -- pending row accepted, and the two sides exchange the capabilities
        -- each issues the other.
        aliceSide <- waitForStored alice bobIk
            (\x -> scState x == ContactAccepted && BS.length (scCapability x) == 32) 5000
        bobSide <- waitForStored bob aliceIk (\x -> BS.length (scCapability x) == 32) 5000
        e <- assertEq "both sides accepted, each holding the other's capability, neither verified"
            (Just (ContactAccepted, False), Just (ContactAccepted, False))
            ((\x -> (scState x, scVerified x)) <$> aliceSide, (\x -> (scState x, scVerified x)) <$> bobSide)
        late <- maybe (pure (Left StoreNotAccepted))
            (\x -> markPersistentContactVerified (asConfig alice) (scFingerprint x) True) aliceSide
        afterVerify <- markedNames alice
        f <- assertEq "after the peer accepts, Verify works and the [?] mark is gone" (Right (), False)
            (late, any ("[?] " `isPrefixOf`) afterVerify)
        pure (a && b && c && d && e && f)

-- | Two people who met by a card must be able to reconnect later: once the
-- request is accepted each side holds the relays the other waits at, with no
-- further step.  A declined or blocked request gets none (lane B,
-- 2026-12-22: neither side sent its relay notice on acceptance).
testAcceptanceSharesRelays :: IO Bool
testAcceptanceSharesRelays = do
    accepted <- relaysAfter 19431 (Just acceptRequest)
    ignored <- relaysAfter 19432 (Just ignoreRequest)
    blocked <- relaysAfter 19433 (Just blockRequest)
    -- The acceptance that the requester never heard of: the card's owner
    -- already holds it as a contact, so the next session reconciles both.
    reconciled <- relaysAfter 19434 Nothing
    d <- assertEq "a later session with an accepted contact gives both the relays"
            ([InvRelay "192.0.2.2" 7002 (key 2)], [InvRelay "192.0.2.1" 7001 (key 1)]) reconciled
    a <- assertEq "after acceptance each side holds the other's relays"
            ([InvRelay "192.0.2.2" 7002 (key 2)], [InvRelay "192.0.2.1" 7001 (key 1)]) accepted
    b <- assertEq "an ignored request gets no relays, either way" ([], []) ignored
    c <- assertEq "a blocked request gets no relays, either way" ([], []) blocked
    pure (a && b && c && d)
  where
    key n = BS.replicate 32 n
    -- What (the requester, the owner of the card) holds of the other's relays.
    relaysAfter port answerWith = do
        (alice, bob, _, _, listenerTid) <- requestPair port RequestsCard
        (`finally` requestCleanup alice bob listenerTid) $ do
            aliceIk <- maybe (ioError (userError "alice has no identity")) pure
                =<< readIORef (cfgIdentity (asConfig alice))
            bobIk <- maybe (ioError (userError "bob has no identity")) pure
                =<< readIORef (cfgIdentity (asConfig bob))
            uri <- bobCard bob port
            writeIORef (cfgRelayEntries (asConfig alice)) [RelayEntry "192.0.2.1" 7001 (key 1)]
            writeIORef (cfgRelayEntries (asConfig bob)) [RelayEntry "192.0.2.2" 7002 (key 2)]
            case answerWith of
                Nothing -> do
                    requireContact bob aliceIk
                    dialWithCard alice uri
                Just answer -> do
                    dialWithCard alice uri
                    _ <- waitForStatusLine bob "New request:" 5000
                    _ <- waitForSessionCount alice 1 5000
                    threadDelay 500000
                    void (answerFirst 0 answer (asConfig bob))
            onAlice <- waitForStored alice bobIk (not . null . scRelays) 3000
            onBob <- waitForStored bob aliceIk (not . null . scRelays) 3000
            pure (maybe [] scRelays onAlice, maybe [] scRelays onBob)

-- | L22-22: a card request carries the requester's name.  It is a claim
-- on the request, outside the held messages; the first one wins; only the
-- name shown at Accept is stored; repeats afterwards write nothing and log
-- at most once; the name is in no log.
testCardRequestName :: IO Bool
testCardRequestName = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19443 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        tmp <- getProjectTmpDir
        let logPath = tmp </> "card-name.log"
        removeFile logPath `catch` ignoreError
        writeIORef (cfgDisplayName (asConfig alice)) "Robin Unlogged"
        writeIORef (cfgEphemeral (asConfig bob)) False
        writeIORef (cfgDebugLogging (asConfig bob)) True
        writeIORef (cfgDebugLogPath (asConfig bob)) logPath
        uri <- bobCard bob port
        dialWithCard alice uri
        _ <- waitForStatusLine bob "New request:" 5000
        claimed <- waitForClaim bob 5000
        sendHeld alice 10
        sendName alice "Somebody Else"
        waitHeld bob
        threadDelay 500000
        later <- claimedNow bob
        held <- requestHistory bob
        _ <- answerFirst 0 (\cfg -> acceptRequestShown cfg claimed) (asConfig bob)
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure
            =<< readIORef (cfgIdentity (asConfig alice))
        stored <- storedContactFor bob aliceIk
        _ <- waitForStored alice bobIk (not . BS.null . scCapability) 5000
        mapM_ (sendName alice) (replicate 20 "Third Name")
        threadDelay 500000
        after <- storedContactFor bob aliceIk
        said <- readIORef (cfgNameNotice (asConfig bob))
        logging <- runtimeLoggingEnabled (asConfig bob)
        logged <- doesFileExist logPath >>= \there -> if there then readFile logPath else pure ""
        a <- assertEq "the first name is the claim; it takes none of the 8 held places"
            (Just "Robin Unlogged", Just "Robin Unlogged", maxHeldPerRequest) (claimed, later, length held)
        b <- assertEq "the shown name is stored; repeats change nothing and say nothing"
            (Just (Just "Robin Unlogged"), Just (Just "Robin Unlogged"), Nothing)
            (scName <$> stored, scName <$> after, said)
        c <- assertEq "no name in the log; the repeats decide the row at most once" (False, True)
            ( any (`isInfixOf` logged) ["Unlogged", "Somebody Else", "Third Name"]
            , length (filter ("contact.name " `isInfixOf`) (lines logged)) <= 1 )
        d <- assertEq "the log was written where the build has one (the control for the above)" logging
            ("request.name.received" `isInfixOf` logged)
        pure (a && b && c && d)

-- | L22-22: a name that was not on the screen at Accept is not taken by
-- Accept; their app sends it again once accepted, it is stored where there
-- is none, and the status line says so.
testCardRequestLateName :: IO Bool
testCardRequestLateName = do
    (alice, bob, _, port, listenerTid) <- requestPair 19444 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        writeIORef (cfgDisplayName (asConfig alice)) "Robin"
        uri <- bobCard bob port
        dialWithCard alice uri
        _ <- waitForStatusLine bob "New request:" 5000
        _ <- waitForClaim bob 5000
        _ <- answerFirst 0 (\cfg -> acceptRequestShown cfg Nothing) (asConfig bob)
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure
            =<< readIORef (cfgIdentity (asConfig alice))
        stored <- waitForStored bob aliceIk (isJust . scName) 5000
        said <- waitForNotice bob 5000
        a <- assertEq "stored afterwards" (Just (Just "Robin")) (scName <$> stored)
        b <- assertEq "and said, quoted, as not checked" True
            (maybe False ("gave the name \"Robin\" (not checked)" `isInfixOf`) said)
        pure (a && b)

-- | L22-22: Send again carries the name too.
testSendAgainName :: IO Bool
testSendAgainName = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19445 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        writeIORef (cfgDisplayName (asConfig alice)) "Robin"
        uri <- bobCard bob port
        dialWithCard alice uri
        _ <- waitForClaim bob 5000
        _ <- waitForSessionCount alice 1 5000
        _ <- answerFirst 0 ignoreRequest (asConfig bob)
        cleanupSessions alice
        writeIORef (cfgDisplayName (asConfig alice)) "Robin Again"
        contact <- storedContactFor alice bobIk
        mapM_ (connectToContact alice . scFingerprint) contact
        again <- waitForClaim bob 5000
        assertEq "the request sent again names us" (Just "Robin Again") again

waitForNotice :: AppState -> Int -> IO (Maybe String)
waitForNotice st ms = readIORef (cfgNameNotice (asConfig st)) >>= \n -> case n of
    Nothing | ms > 0 -> threadDelay 50000 >> waitForNotice st (ms - 50)
    _ -> pure n

claimedNow :: AppState -> IO (Maybe String)
claimedNow st = do
    rs <- Map.elems <$> readIORef (cfgRequests (asConfig st))
    pure (case rs of
        [r] -> prClaimedName r
        _ -> Nothing)

waitForClaim :: AppState -> Int -> IO (Maybe String)
waitForClaim st ms = claimedNow st >>= \c -> case c of
    Nothing | ms > 0 -> threadDelay 50000 >> waitForClaim st (ms - 50)
    _ -> pure c

-- | A name notice in the first session.
sendName :: AppState -> String -> IO ()
sendName st name = do
    sessions <- Map.toList <$> readIORef (cfgSessions (asConfig st))
    sId <- localSenderId (asConfig st)
    forM_ (take 1 sessions) $ \(sid, si) ->
        mapM_ (sendOrQueue (asConfig st) sid sId si) (encodeNameNotice name)

-- | Blocking closes the request and refuses the key from then on, also
-- when it comes again with the card.
testRequestBlocked :: IO Bool
testRequestBlocked = do
    (alice, bob, _, port, listenerTid) <- requestPair 19426 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        uri <- bobCard bob port
        dialWithCard alice uri
        _ <- waitForStatusLine bob "New request:" 5000
        _ <- waitForSessionCount alice 1 5000
        answer <- answerFirst 0 blockRequest (asConfig bob)
        cleanupSessions alice
        writeIORef (asStatusMsg bob) ""
        dialWithCard alice uri
        refused <- waitForStatusLine bob "Refused a blocked key" 5000
        pending <- Map.size <$> readIORef (cfgRequests (asConfig bob))
        assertEq "blocking closes the request and refuses the key when it comes again with the card"
            (True, True, 0)
            ("Blocked" `isInfixOf` answer, "Refused a blocked key" `isInfixOf` refused, pending)

-- | UAT-05: the same requester asks again before an answer (a second run
-- of the client).  The second is refused and said so; the first stays the
-- only request, and accepting it gives one accepted, unverified row.
testDuplicateRequests :: IO Bool
testDuplicateRequests = do
    (alice, bob, _, port, listenerTid) <- requestPair 19487 RequestsCard
    again <- mkTestState
    (`finally` (cleanupSessions again >> requestCleanup alice bob listenerTid)) $ do
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure
            =<< readIORef (cfgIdentity (asConfig alice))
        writeIORef (cfgIdentity (asConfig again)) (Just aliceIk)
        _ <- genIdentity >>= addTestContact again
        uri <- bobCard bob port
        dialWithCard alice uri
        _ <- waitForRequests bob 1 5000
        dialWithCard again uri
        said <- waitForStatusLine bob "one already waits" 5000
        waiting <- Map.size <$> readIORef (cfgRequests (asConfig bob))
        a <- assertEq "a second request of the same identity is refused, one waits"
            (True, 1) ("one already waits" `isInfixOf` said, waiting)
        _ <- answerFirst 0 acceptRequest (asConfig bob)
        row <- storedContactFor bob aliceIk
        sessions <- Map.size <$> readIORef (cfgSessions (asConfig bob))
        b <- assertEq "accepting it: one session, one accepted row, still unverified"
            (1, Just (ContactAccepted, False)) (sessions, (\c -> (scState c, scVerified c)) <$> row)
        pure (a && b)

-- | UAT-05: both send each other a request at once.  Accepting both sides
-- leaves each with exactly one accepted, unverified row of the other.
testCrossedRequests :: IO Bool
testCrossedRequests = do
    (alice, bob, _, port, listenerTid) <- requestPair 19489 RequestsCard
    aliceIk <- maybe (ioError (userError "alice has no identity")) pure =<< readIORef (cfgIdentity (asConfig alice))
    bobIk <- maybe (ioError (userError "bob has no identity")) pure =<< readIORef (cfgIdentity (asConfig bob))
    writeIORef (cfgRequestPolicy (asConfig alice)) RequestsCard
    aliceTid <- forkIO (acceptLoopTUI alice aliceIk 19490)
    waitListening 19490 5000
    (`finally` (killThread aliceTid >> requestCleanup alice bob listenerTid)) $ do
        forBob <- bobCard bob port
        forAlice <- bobCard alice 19490
        done <- newEmptyMVar
        _ <- forkIO (dialWithCard bob forAlice `finally` putMVar done ())
        dialWithCard alice forBob
        takeMVar done
        onAlice <- waitForRequests alice 1 5000
        onBob <- waitForRequests bob 1 5000
        _ <- answerFirst 0 acceptRequest (asConfig alice)
        _ <- answerFirst 0 acceptRequest (asConfig bob)
        a <- waitForStored alice bobIk ((== ContactAccepted) . scState) 5000
        b <- waitForStored bob aliceIk ((== ContactAccepted) . scState) 5000
        assertEq "crossed requests: one request each, then one accepted unverified row each"
            (1, 1, Just (ContactAccepted, False), Just (ContactAccepted, False))
            (onAlice, onBob, (\c -> (scState c, scVerified c)) <$> a, (\c -> (scState c, scVerified c)) <$> b)

-- | UAT-05: the requester's session closes before an answer (control
-- loss): the request is gone and accepting it gives no contact.
testRequesterLeaves :: IO Bool
testRequesterLeaves = do
    (alice, bob, _, port, listenerTid) <- requestPair 19531 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure
            =<< readIORef (cfgIdentity (asConfig alice))
        uri <- bobCard bob port
        dialWithCard alice uri
        waiting <- waitForRequests bob 1 5000
        -- Alice records her side in a thread of its own, maybe after Bob has
        -- the request: closing before that would close nothing.
        dialled <- waitForSessionCount alice 1 5000
        cleanupSessions alice
        left <- waitForNoRequests bob 5000
        answer <- answerFirst 0 acceptRequest (asConfig bob)
        row <- storedContactFor bob aliceIk
        assertEq "the request waits while the requester is there and goes when it leaves"
            (1, True, 0, "no such request", False) (waiting, dialled, left, answer, isJust row)

waitForNoRequests :: AppState -> Int -> IO Int
waitForNoRequests st ms = do
    have <- Map.size <$> readIORef (cfgRequests (asConfig st))
    if have == 0 || ms <= 0 then pure have else threadDelay 50000 >> waitForNoRequests st (ms - 50)

-- | UAT-05, D04-A: a request to an owner who is not listening is not kept
-- and sent later.  Control: the user sends it again and it arrives.
testUnreachedRequestNotSentLater :: IO Bool
testUnreachedRequestNotSentLater = do
    (alice, bob, bobIk, _, listenerTid) <- requestPair 19532 RequestsCard
    let late = 19533
    uri <- bobCard bob late
    dialWithCard alice uri
    threadDelay 1000000
    lateTid <- forkIO (acceptLoopTUI bob bobIk late)
    (`finally` (killThread lateTid >> requestCleanup alice bob listenerTid)) $ do
        queued <- waitForRequests bob 1 5000
        dialWithCard alice uri
        sent <- waitForRequests bob 1 5000
        assertEq "nothing arrives by itself; sent again by the user it arrives" (0, 1) (queued, sent)

-- | The number of pending requests once it reaches @n@, or after @ms@.
waitForRequests :: AppState -> Int -> Int -> IO Int
waitForRequests st n ms = do
    have <- Map.size <$> readIORef (cfgRequests (asConfig st))
    if have >= n || ms <= 0 then pure have else threadDelay 50000 >> waitForRequests st n (ms - 50)

-- | Requests set to card (Twilight): a stranger is refused, a holder of the
-- card becomes a request (stored on its side as an UNVERIFIED contact pinned
-- to the card); turning requests off (none) closes the request.
testCardRequestInTwilight :: IO Bool
testCardRequestInTwilight = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19427 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        uri <- bobCard bob port
        -- The card carries the address now; the listener of this test was
        -- started by hand, so nothing else needs an advertised endpoint (a
        -- setting change below would otherwise open a listener of its own).
        writeIORef (cfgAdvertisedEndpoints (asConfig bob)) []
        dial alice port
        stranger <- waitForStatusLine bob "without a contact's knock" 5000
        writeIORef (asDialogMode alice) (Just DlgNewConn)
        handleNewConnDlg alice (KeyChar '2')
        feedPrompt alice uri
        st <- waitForStatusLine bob "New request:" 5000
        _ <- waitForSessionCount alice 1 5000
        threadDelay 200000
        byCard <- map prByCard . Map.elems <$> readIORef (cfgRequests (asConfig bob))
        bobOnAlice <- storedContactFor alice bobIk
        r <- setRequestPolicy bob RequestsNone
        left <- Map.size <$> readIORef (cfgRequests (asConfig bob))
        a <- assertEq "requests card refuses a stranger; a card holder is a request (by card)"
            (True, True, [True])
            ("without a contact's knock" `isInfixOf` stranger, "New request:" `isInfixOf` st, byCard)
        b <- assertEq "the card holder stores the card's identity PENDING with the card's token, UNVERIFIED"
            (Just (ContactPending, False, 16))
            ((\x -> (scState x, scVerified x, BS.length (scCardToken x))) <$> bobOnAlice)
        c <- assertEq "turning requests off closes the card request" (Right (1, ""), 0) (r, left)
        -- Add contact with the card: stored pending (UNVERIFIED).
        carol <- mkTestState
        carolIk <- genIdentity
        writeIORef (cfgIdentity (asConfig carol)) (Just carolIk)
        someone <- genIdentity
        requireContact carol someone
        writeIORef (asStatusMsg bob) ""
        addContactFromCard carol [] uri
        threadDelay 300000
        silent <- readIORef (asStatusMsg bob)
        imported <- storedContactFor carol bobIk
        d <- assertEq "Add contact with a card stores it pending with its token; importing sends nothing (UAT-04)"
            (Just (ContactPending, False, 16), False)
            ( (\x -> (scState x, scVerified x, BS.length (scCardToken x))) <$> imported
            , "New request:" `isInfixOf` silent )
        -- Finding WF-01 (UAT-06): connecting to the pending contact sends the
        -- card request (it used to take the contact path, which refused it).
        writeIORef (cfgRequestPolicy (asConfig bob)) RequestsCard
        mapM_ (connectToContact carol . scFingerprint) imported
        viaPending <- waitForStatusLine bob "New request:" 5000
        e <- assertEq "a pending card contact connects by sending its card request" True
            ("New request:" `isInfixOf` viaPending)
        cleanupSessions carol
        pure (a && b && c && d && e)

-- | Card-scoped first contact (WF-06, review R03; A5, 2026-12-19): a card
-- that carries no address reaches its owner through the address the owner
-- publishes under the card's slot on the DHT.  Bob has requests set to
-- card, a card without an address, his listener's address advertised and
-- (once published) a record under the card's slot from his DHT node; Alice
-- runs a DHT node that knows the same service node.  Negative first: with
-- nothing published, Alice's dial says that no current address was found
-- and Bob sees no request; Carol, with Internet discovery off, is told
-- that the card has no address and discovery is off, and sends nothing.
-- Then the request goes through: a request on Bob's side, a pending
-- session on Alice's.
testCardRequestViaReachRecord :: IO Bool
testCardRequestViaReachRecord = do
    let chatPort = 19235
        servicePort = 19236
        bobDhtPort = 19237
        aliceDhtPort = 19238
    (alice, bob, _, _, listenerTid) <- requestPair chatPort RequestsCard
    carol <- mkTestState
    carolIk <- genIdentity
    someone <- genIdentity
    writeIORef (cfgIdentity (asConfig carol)) (Just carolIk)
    requireContact carol someone
    let svcCfg = defaultDHTServiceConfig servicePort
    rSvc <- startDHTService svcCfg Nothing
    case rSvc of
        Left e -> do
            putStrLn ("  FAIL: DHT service did not start: " ++ e)
            requestCleanup alice bob listenerTid
            pure False
        Right dsv -> do
            ran <- withStemNet dsv (19241, 19242) svcCfg $ \services -> do
                let bobDm = cfgDiscoveryManager (asConfig bob)
                    aliceDm = cfgDiscoveryManager (asConfig alice)
                    bobCfg = asConfig bob
                    bootstrap = [ serviceNodeSpec s ("127.0." ++ show i ++ ".1")
                            | (i, s) <- zip [1 :: Int ..] services ]
                (`finally` (do
                    stopDHT bobDm
                    stopDHT aliceDm
                    cleanupSessions carol
                    requestCleanup alice bob listenerTid)) $ do
                    -- The card is made without an address; the listener's
                    -- address is what Bob publishes under the card's slot.
                    Just store <- readIORef (cfgIdentityStore bobCfg)
                    writeIORef (cfgAdvertisedEndpoints bobCfg) []
                    uri <- either (const "") fst
                        <$> withPlaceholderRelay bobCfg (contactCardURIFor bob store False)
                    writeIORef (cfgAdvertisedEndpoints bobCfg) [InvEndpoint "127.0.0.1" (fromIntegral chatPort)]
                    rBob <- startDHTWith bobDm (defaultDHTServiceConfig bobDhtPort)
                            { dscBootstrapNodes = bootstrap } Nothing Nothing
                    rAlice <- startDHTWith aliceDm (defaultDHTServiceConfig aliceDhtPort)
                            { dscBootstrapNodes = bootstrap } Nothing Nothing
                    mBobNode <- readIORef (dmDHTService bobDm)
                    let publish = case mBobNode of
                            Just node -> publishCardReachRound bobCfg (dsvState node) (dsvTransport node)
                            Nothing -> pure False
                    -- Negative: a card with no address and nothing published.
                    writeIORef (asStatusMsg bob) ""
                    dialWithCard alice uri
                    nothing <- waitForStatusLine alice "No current address was found" 15000
                    bobQuiet <- (== 0) . Map.size <$> readIORef (cfgRequests (asConfig bob))
                    dialWithCard carol uri
                    offline <- waitForStatusLine carol "Internet discovery is off" 5000
                    carolSessions <- Map.size <$> readIORef (cfgSessions (asConfig carol))
                    -- Bob publishes; the same dial now reaches him.
                    pub <- publish
                    threadDelay 300000
                    -- The dial above looked the card up: the next lookup is
                    -- refused for 60 s (D22-10, suite lookup-cache), so as
                    -- if that time had passed.
                    clearLookupCache (cfgLookupCache (asConfig alice))
                    dialWithCard alice uri
                    arrived <- waitForStatusLine bob "New request:" 15000
                    connected <- waitForSessionCount alice 1 5000
                    sent <- waitForStatusLine alice "Request sent #" 5000
                    a <- assertEq "nothing published: the dial says so, and no request reaches Bob" (True, True)
                        ("No current address was found" `isInfixOf` nothing, bobQuiet)
                    b <- assertEq "Internet discovery off: the card has no address and discovery is off; nothing sent"
                        (True, 0) ("Internet discovery is off" `isInfixOf` offline, carolSessions)
                    c <- assertEq "both DHT nodes up; published under the card's slot; the request arrives"
                        (True, True, True, True, True)
                        (isRight rBob, isRight rAlice, pub, "New request:" `isInfixOf` arrived, connected)
                    d <- assertEq "the dialer's status says the request was sent" True
                        ("Request sent #" `isInfixOf` sent)
                    pure (a && b && c && d)
            stopDHTService dsv
            pure (ran == Just True)

-- | WF-08 (2026-12-19; CONTACT-CARD.md section 3): a learned address.
-- Bob's card carries no address and nothing is advertised, so the record
-- could name none; his DHT node asks the service node what address it sees
-- him at, and the probe verifies that the address is his own listener
-- (his own identity pinned through the responder's key confirmation; his
-- listener registers nothing for it).  With loopback allowed (tests) the
-- learned address is the loopback address of his listener, the record
-- names it and Alice's request, whose card has no address, arrives through
-- it.  In the application's settings no loopback address is published: the
-- same round learns nothing.  The probe fails for a closed port and for a
-- listener that does not know the knock, and pins the identity: another
-- identity answering there fails it.
testLearnedAddressPublished :: IO Bool
testLearnedAddressPublished = do
    let chatPort = 19255
        servicePort = 19256
        bobDhtPort = 19257
        aliceDhtPort = 19258
    (alice, bob, bobIk, _, listenerTid) <- requestPair chatPort RequestsCard
    let svcCfg = defaultDHTServiceConfig servicePort
    rSvc <- startDHTService svcCfg Nothing
    case rSvc of
        Left e -> do
            putStrLn ("  FAIL: DHT service did not start: " ++ e)
            requestCleanup alice bob listenerTid
            pure False
        Right dsv -> do
            ran <- withStemNet dsv (19243, 19244) svcCfg $ \services -> do
                let bobDm = cfgDiscoveryManager (asConfig bob)
                    aliceDm = cfgDiscoveryManager (asConfig alice)
                    bobCfg = asConfig bob
                    bootstrap = [ serviceNodeSpec s ("127.0." ++ show i ++ ".1")
                            | (i, s) <- zip [1 :: Int ..] services ]
                (`finally` (do
                    stopDHT bobDm
                    stopDHT aliceDm
                    requestCleanup alice bob listenerTid)) $ do
                    Just store <- readIORef (cfgIdentityStore bobCfg)
                    -- Nothing advertised: the card carries no address, and
                    -- the learning round has its consents.
                    writeIORef (cfgAdvertisedEndpoints bobCfg) []
                    uri <- either (const "") fst
                        <$> withPlaceholderRelay bobCfg (contactCardURIFor bob store False)
                    rBob <- startDHTWith bobDm (defaultDHTServiceConfig bobDhtPort)
                            { dscBootstrapNodes = bootstrap } Nothing Nothing
                    rAlice <- startDHTWith aliceDm (defaultDHTServiceConfig aliceDhtPort)
                            { dscBootstrapNodes = bootstrap } Nothing Nothing
                    mBobNode <- readIORef (dmDHTService bobDm)
                    case mBobNode of
                        Nothing -> putStrLn "  FAIL: Bob's DHT node did not start" >> pure False
                        Just node -> do
                            let st = dsvState node
                                tp = dsvTransport node
                                learnedEp = InvEndpoint "127.0.0.1" (fromIntegral chatPort)
                            token <- identityStoreCardToken store
                            -- The application's round: a loopback observation is
                            -- not published, nothing is learned.
                            r0 <- learnCardReachAddress bobCfg st tp
                            a <- assertEq "no loopback allowed: the observation is refused and nothing learned"
                                (Right Nothing, isRight rBob) (r0, isRight rBob)
                            -- The round with loopback allowed (tests), and the
                            -- real probe.
                            observers <- observersOf st
                            r1 <- learnAddress (LearnInputs (dhSelfId st) chatPort True) observers (dhtSendRPC tp)
                                (probeOwnListener bobCfg bobIk token)
                            b <- assertEq "learned: the loopback address of Bob's listener" (Right learnedEp) r1
                            reqs <- Map.size <$> readIORef (cfgRequests bobCfg)
                            sess <- Map.size <$> readIORef (cfgSessions bobCfg)
                            b2 <- assertEq "the probe registered nothing on Bob's side (no request, no session)"
                                (0, 0) (reqs, sess)
                            -- Negative probes.
                            rClosed <- probeOwnListener bobCfg bobIk token (InvEndpoint "127.0.0.1" 1)
                            -- The listener reads the request setting at each
                            -- connection: with requests none it takes no card knock.
                            writeIORef (cfgRequestPolicy bobCfg) RequestsNone
                            rNoKnock <- probeOwnListener bobCfg bobIk token learnedEp
                            writeIORef (cfgRequestPolicy bobCfg) RequestsCard
                            c <- assertEq "the probe fails for a closed port and for a listener that does not take \
    \the knock"
                                (True, True) (isLeft rClosed, isLeft rNoKnock)
                            -- The pin: another identity answering at the address
                            -- fails the probe, whoever it knocks as (open test
                            -- responders, which take any knock).
                            carolIk <- genIdentity
                            let carolPort = 19259
                            listener <- TCP.listenOn carolPort
                            -- Two connections: the pinned probe, and the one
                            -- pinned to the identity that is there.
                            _ <- forkIO (replicateM_ 2 (TCP.accept listener >>= \t ->
                                void (try (void (handshakeResponderOpen (AnyTransport t) carolIk (\_ -> pure True)))
                                    :: IO (Either SomeException ()))))
                            threadDelay 100000
                            bobFp <- probeFingerprint bobIk
                            carolFp <- probeFingerprint carolIk
                            atCarol <- TCP.connect "127.0.0.1" carolPort
                            rPin <- handshakeProbe (AnyTransport atCarol) bobIk (probeTarget bobFp bobIk token)
                            anyClose (AnyTransport atCarol)
                            atCarol2 <- TCP.connect "127.0.0.1" carolPort
                            rCarol <- handshakeProbe (AnyTransport atCarol2) bobIk (probeTarget carolFp bobIk token)
                            anyClose (AnyTransport atCarol2)
                            TCP.closeListener listener
                            c2 <- assertEq "another identity at the address fails the pin; the same probe passes \
    \for the identity that is there"
                                (Left "PQXDH: responder identity does not match the pinned contact", Right ())
                                (rPin, rCarol)
                            -- The record names the learned address, and Alice's
                            -- request (a card without an address) arrives through it.
                            writeIORef (cfgLearnedEndpoint bobCfg) (either (const Nothing) Just r1)
                            inputs <- cardReachInputs bobCfg
                            let named = case inputs of
                                    Right i -> criEndpoints i == [learnedEp]
                                    Left _ -> False
                            pub <- publishCardReachRound bobCfg st tp
                            threadDelay 300000
                            writeIORef (asStatusMsg bob) ""
                            dialWithCard alice uri
                            arrived <- waitForStatusLine bob "New request:" 15000
                            sent <- waitForStatusLine alice "Request sent #" 5000
                            d <- assertEq "the record names the learned address; published; both DHT nodes up; \
    \the request arrives through it"
                                (True, True, True, True, True)
                                (named, pub, isRight rAlice, "New request:" `isInfixOf` arrived
                                , "Request sent #" `isInfixOf` sent)
                            pure (a && b && b2 && c && c2 && d)
            stopDHTService dsv
            pure (ran == Just True)

-- | The fingerprint of an identity (fails the test when it has none).
probeFingerprint :: IdentityKey -> IO Fingerprint
probeFingerprint ik = do
    mFp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    maybe (ioError (userError "probeFingerprint: no fingerprint")) pure mFp

-- | The probe's knock target: pinned to @fp@, knocking with the card
-- @token@ at the identity whose X25519 key is @xIk@'s.
probeTarget :: Fingerprint -> IdentityKey -> BS.ByteString -> KnockTarget
probeTarget fp xIk token = KnockTarget
    { ktFingerprint = fp, ktX25519 = ikX25519Public xIk, ktSalt = BS.empty, ktCardToken = token }

-- | Trust on first use (CONTACT-CARD.md W3, W6, W7; MVP-S04/S06) pinned the
-- identity that answered a typed address.  Owner decision MVP-S08
-- (2026-12-18): handshake version 3 requires a knock in every setting, so a
-- typed address that is no contact's endpoint is refused before a byte of
-- our identity is sent, with requests none and with requests card: no
-- request, no session on the listener, nothing connected or pinned on the
-- dialer's side.  The "[?]" mark, the file refusal and verification are
-- asserted on the card path (testCardRequestAccepted); the check of an
-- explicit pin against a wrong key at the library level is tui-handshake-edge.
testTrustOnFirstUse :: IO Bool
testTrustOnFirstUse = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19428 RequestsNone
    (`finally` requestCleanup alice bob listenerTid) $ do
        none <- typedAddressRefused alice bob port
        _ <- setRequestPolicy bob RequestsCard
        card <- typedAddressRefused alice bob port
        contact <- storedContactFor alice bobIk
        a <- assertEq "requests none: a typed address that is no contact's endpoint is refused; no request, no session"
            (True, 0, 0, True) none
        b <- assertEq "requests card: the same refusal (a card is knocked with, never an address)"
            (True, 0, 0, True) card
        c <- assertEq "nothing is pinned on the dialer's side" False (isJust contact)
        pure (a && b && c)

-- | Alice dials Bob's typed address once: whether Bob's listener said the
-- knock was refused, and what it holds afterwards (sessions, requests);
-- whether Alice holds no session.
typedAddressRefused :: AppState -> AppState -> Int -> IO (Bool, Int, Int, Bool)
typedAddressRefused alice bob port = do
    writeIORef (asStatusMsg bob) ""
    dial alice port
    st <- waitForStatusLine bob "without a contact's knock" 5000
    threadDelay 300000
    n <- Map.size <$> readIORef (cfgSessions (asConfig bob))
    req <- Map.size <$> readIORef (cfgRequests (asConfig bob))
    dialer <- Map.size <$> readIORef (cfgSessions (asConfig alice))
    pure ("without a contact's knock" `isInfixOf` st, n, req, dialer == 0)

-- | A typed address that is a contact's endpoint is knocked as that contact
-- (handshake version 3): another identity answering there cannot open the
-- knock, so it never answers; the dial fails and nothing is connected or
-- stored (CONTACT-CARD.md W8).  The check of an explicit pin against a
-- wrong key that answers is tui-handshake-edge.
testKeyChangeRefused :: IO Bool
testKeyChangeRefused = do
    (alice, carol, _, port, listenerTid) <- requestPair 19429 RequestsNone
    (`finally` requestCleanup alice carol listenerTid) $ do
        pinned <- genIdentity
        requireContactAt alice pinned port
        writeIORef (asStatusMsg alice) ""
        writeIORef (asStatusMsg carol) ""
        dial alice port
        st <- waitForStatusLine alice "Failed" 5000
        carolRefused <- waitForStatusLine carol "without a contact's knock" 5000
        n <- Map.size <$> readIORef (cfgSessions (asConfig alice))
        carolIk <- maybe (ioError (userError "carol has no identity")) pure =<< readIORef (cfgIdentity (asConfig carol))
        carolStored <- storedContactFor alice carolIk
        assertEq "a different key at a pinned address never answers: the dial fails, no session, not stored"
            (True, True, 0, False)
            ("Failed" `isInfixOf` st, "without a contact's knock" `isInfixOf` carolRefused, n, isJust carolStored)

-- | Finding WF-04 (UVS-04): a stored but PENDING identity (here an
-- imported card) is not a contact.  Its pair knock is not
-- among Bob's knock entries and the listener does not accept it, with
-- requests none (the default);
-- once Bob accepts the relationship the same peer connects (positive
-- control).
testPendingRowNotAContact :: IO Bool
testPendingRowNotAContact = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19449 RequestsNone
    (`finally` requestCleanup alice bob listenerTid) $ do
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure =<< readIORef (cfgIdentity (asConfig alice))
        requireContactAt alice bobIk port
        mFp <- identityFingerprint (ikEd25519Public aliceIk) (ikX25519Public aliceIk)
        fp <- maybe (ioError (userError "alice fingerprint")) pure mFp
        let row = StoredContact
                { scFingerprint = fp, scEd25519Public = ikEd25519Public aliceIk
                , scX25519Public = ikX25519Public aliceIk, scName = Nothing, scVerified = False
                , scEndpoints = [], scCapability = BS.replicate 32 4, scRelays = []
                , scState = ContactPending, scCardToken = BS.empty }
        pend <- addPendingContact (asConfig bob) row
        dial alice port
        refused <- waitForStatusLine bob "without a contact's knock" 5000
        n0 <- Map.size <$> readIORef (cfgSessions (asConfig bob))
        cleanupSessions alice
        acc <- acceptPersistentContact (asConfig bob) row
        dial alice port
        accepted <- waitForSessionCount bob 1 10000
        assertEq "a pending row is refused like a stranger; accepted, the same peer connects"
            (Right (), True, 0, Right (), True)
            (pend, "without a contact's knock" `isInfixOf` refused, n0, acc, accepted)

-- | Threat A60: an acceptance notice arriving on a session that is only a
-- request on our side never accepts the sender, even when we hold the
-- sender's identity pending (an imported card): consent is ours to give.
-- MVP-S08: the request comes with Bob's card (the only request path), and
-- the sender, whose own row for us is accepted, sends the notice on that
-- session (what its session start does for an accepted contact); Bob keeps
-- her a request until he answers it.
testAcceptNoticeOnRequestIgnored :: IO Bool
testAcceptNoticeOnRequestIgnored = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19448 RequestsCard
    (`finally` requestCleanup alice bob listenerTid) $ do
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure =<< readIORef (cfgIdentity (asConfig alice))
        mFp <- identityFingerprint (ikEd25519Public aliceIk) (ikX25519Public aliceIk)
        fp <- maybe (ioError (userError "alice fingerprint")) pure mFp
        pend <- addPendingContact (asConfig bob) StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public aliceIk
            , scX25519Public = ikX25519Public aliceIk, scName = Nothing, scVerified = False
            , scEndpoints = [], scCapability = BS.empty, scRelays = []
            , scState = ContactPending, scCardToken = BS.empty }
        uri <- bobCard bob port
        dialWithCard alice uri
        st <- waitForStatusLine bob "New request:" 5000
        up <- waitForSessionCount alice 1 5000
        aliceRow <- storedContactFor alice bobIk
        accepted <- maybe (pure (Left StoreNotAccepted)) (acceptPersistentContact (asConfig alice)) aliceRow
        sids <- Map.keys <$> readIORef (cfgSessions (asConfig alice))
        mapM_ (sendAcceptNotice (asConfig alice)) sids
        threadDelay 700000
        row <- storedContactFor bob aliceIk
        pending <- Map.size <$> readIORef (cfgRequests (asConfig bob))
        a <- assertEq "a notice on a request session: Bob's row stays pending, the request stays open"
            (Right (), True, True, Right (), 1, Just (ContactPending, BS.empty), 1)
            ( pend, "New request:" `isInfixOf` st, up, accepted, length sids
            , (\x -> (scState x, scCapability x)) <$> row, pending )
        _ <- answerFirst 0 acceptRequest (asConfig bob)
        row2 <- waitForStored bob aliceIk ((== ContactAccepted) . scState) 5000
        b <- assertEq "Bob's own answer accepts her" True (isJust row2)
        pure (a && b)

-- | Finding WF-03 (UVS-04/05): a pending row holding a capability (a legacy
-- one) publishes no presence; once accepted it does, under
-- that capability.
testPendingRowPublishesNothing :: IO Bool
testPendingRowPublishesNothing = do
    st <- mkTestState
    own <- genIdentity
    peer <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just own)
    requireContact st other
    writeIORef (cfgAdvertisedEndpoints (asConfig st)) [InvEndpoint "198.51.100.20" 7000]
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    fp <- maybe (ioError (userError "peer fingerprint")) pure mFp
    let cap = BS.replicate 32 9
        row = StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
            , scX25519Public = ikX25519Public peer, scName = Nothing, scVerified = False
            , scEndpoints = [], scCapability = cap, scRelays = []
            , scState = ContactPending, scCardToken = BS.empty }
    added <- addPendingContact (asConfig st) row
    before <- fmap piCaps <$> presenceInputs (asConfig st)
    acc <- acceptPersistentContact (asConfig st) row
    after <- fmap piCaps <$> presenceInputs (asConfig st)
    assertEq "a pending row with a capability publishes nothing; accepted, it publishes under it"
        (Right (), Nothing, Right (), Just [cap]) (added, before, acc, after)

-- | UAT-09: a blocked and a removed contact publish nothing.  Control:
-- before that each publishes under its capability.
testBlockedPublishesNothing :: IO Bool
testBlockedPublishesNothing = do
    results <- forM ["block", "remove"] $ \how -> do
        a <- party
        b <- party
        fpb <- fingerprintOrFail (pIdent b)
        writeIORef (cfgAdvertisedEndpoints (asConfig (pApp a))) [InvEndpoint "198.51.100.20" 7000]
        setRow a b ContactAccepted False (BS.replicate 32 9)
        before <- fmap piCaps <$> presenceInputs (asConfig (pApp a))
        store <- storeOfParty a
        if how == "block"
            then identityStoreBlock store (blockKey (pIdent b)) >>= either (ioError . userError . show) pure
            else identityStoreRemoveContact store fpb >>= either (ioError . userError . show) pure
        syncContactsFromStore (asConfig (pApp a)) store
        after <- fmap piCaps <$> presenceInputs (asConfig (pApp a))
        assertEq (how ++ ": published before, nothing after") (Just [BS.replicate 32 9], Nothing) (before, after)
    pure (and results)

-- | UAT-15: after New card an accepted contact still connects and the
-- credential published for it is unchanged, while a holder of the old card
-- (with its cached address) gets nothing, also from the stored row.
-- Control: the new card gives a request.
testNewCardKeepsContacts :: IO Bool
testNewCardKeepsContacts = do
    (alice, bob, bobIk, port, listenerTid) <- requestPair 19537 RequestsCard
    carol <- party
    dave <- party
    (`finally` (cleanupSessions (pApp carol) >> cleanupSessions (pApp dave)
                >> requestCleanup alice bob listenerTid)) $ do
        aliceIk <- maybe (ioError (userError "alice has no identity")) pure
            =<< readIORef (cfgIdentity (asConfig alice))
        requireContact bob aliceIk
        requireContactAt alice bobIk port
        aliceFp <- fingerprintOrFail aliceIk
        Just store <- readIORef (cfgIdentityStore (asConfig bob))
        identityStoreSetContactCapability store aliceFp (BS.replicate 32 9)
            >>= either (ioError . userError . show) pure
        old <- bobCard bob port
        before <- fmap piCaps <$> presenceInputs (asConfig bob)
        new <- either (const "") fst <$> withPlaceholderRelay (asConfig bob) (contactCardURIFor bob store True)
        after <- fmap piCaps <$> presenceInputs (asConfig bob)
        dial alice port
        still <- waitForSessionCount bob 1 10000
        dialWithCard (pApp carol) old
        refused <- waitForStatusLine bob "without a contact's knock" 5000
        bobFp <- fingerprintOrFail bobIk
        connectToContact (pApp carol) bobFp
        threadDelay 1500000
        none <- Map.size <$> readIORef (cfgRequests (asConfig bob))
        dialWithCard (pApp dave) new
        one <- waitForRequests bob 1 5000
        assertEq "new card: contact connects, same credential; old card and its address give nothing"
            (True, (True, before), True, 0, 1)
            (new /= old, (before /= Nothing, after), still && "without a contact's knock" `isInfixOf` refused
            , none, one)

-- | One side of an acceptance: an app state with an identity and a store.
data Party = Party { pApp :: AppState, pIdent :: IdentityKey }

party :: IO Party
party = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    other <- genIdentity
    requireContact st other
    pure (Party st ik)

storeOfParty :: Party -> IO IdentityStore
storeOfParty p = maybe (ioError (userError "no store")) pure =<< readIORef (cfgIdentityStore (asConfig (pApp p)))

fingerprintOrFail :: IdentityKey -> IO Fingerprint
fingerprintOrFail ik = identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    >>= maybe (ioError (userError "no fingerprint")) pure

blockKey :: IdentityKey -> BlockedKey
blockKey ik = BlockedKey (ikEd25519Public ik) (ikX25519Public ik)

-- | Make @peer@ a row of @me@ in the given state.
setRow :: Party -> Party -> ContactState -> Bool -> BS.ByteString -> IO ()
setRow me peer state verified cap = do
    fp <- fingerprintOrFail (pIdent peer)
    let cfg = asConfig (pApp me)
        row = StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public (pIdent peer)
            , scX25519Public = ikX25519Public (pIdent peer), scName = Nothing, scVerified = False
            , scEndpoints = [], scCapability = BS.empty, scRelays = []
            , scState = state, scCardToken = BS.empty }
        must what = either (ioError . userError . ((what ++ ": ") ++) . show) pure
    if state == ContactPending
        then addPendingContact cfg row >>= must "add pending"
        else addPersistentContact cfg row >>= must "add"
    store <- storeOfParty me
    unless (BS.null cap) $ identityStoreSetContactCapability store fp cap >>= must "capability"
    when verified $ markPersistentContactVerified cfg fp True >>= must "verify"

-- | (state, verified, capability) of @peer@'s row at @me@.
rowOf :: Party -> Party -> IO (Maybe (ContactState, Bool, BS.ByteString))
rowOf me peer = fmap (\c -> (scState c, scVerified c, scCapability c))
    <$> storedContactFor (pApp me) (pIdent peer)

-- | The capability @from@ issues to @to@.
issuedBy :: Party -> Party -> IO BS.ByteString
issuedBy from to = do
    secret <- toByteString (ikEd25519Secret (pIdent from))
    fingerprintOrFail (pIdent to) >>= deriveInvitationCapability secret

-- | A fresh session between two parties, @a@ dialling, each side pinned to
-- the other.
linkParties :: Party -> Party -> IO ()
linkParties a b = do
    (ta, tb) <- newLoopbackPair "acceptance"
    done <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen (AnyTransport tb) (pIdent b) (const (pure True)) >>= putMVar done)
    mA <- timeout 20000000 (handshakeInitiator (AnyTransport ta) (pIdent a))
    mB <- timeout 20000000 (takeMVar done)
    case (mA, mB) of
        (Just sa, Just sb) -> do
            Fingerprint fa <- fingerprintOrFail (pIdent a)
            Fingerprint fb <- fingerprintOrFail (pIdent b)
            _ <- addSessionFor (asConfig (pApp b)) (AnyTransport tb) sb "a" (Just fa)
            _ <- addSessionFor (asConfig (pApp a)) (AnyTransport ta) sa "b" (Just fb)
            threadDelay 1500000
        _ -> ioError (userError "linkParties: no handshake")

-- | UAT-08: an acceptance interrupted at each stage is completed by the next
-- session with the exact peer; a stale credential is replaced, verification
-- kept; repeated notices change nothing; another peer's notice, a block or
-- no acceptance at all give nothing.
testAcceptanceReconciled :: IO Bool
testAcceptanceReconciled = do
    let accepted cap = Just (ContactAccepted, False, cap)
        stage label aState aCap bState bCap = do
            a <- party
            b <- party
            setRow a b aState False aCap
            setRow b a bState False bCap
            linkParties a b
            toA <- issuedBy b a
            toB <- issuedBy a b
            let rows = (,) <$> rowOf a b <*> rowOf b a
            _ <- waitUntil 20000 ((== (accepted toA, accepted toB)) <$> rows)
            rows >>= assertEq label (accepted toA, accepted toB)
    s1 <- stage "notice lost: the requester still pending" ContactPending BS.empty ContactAccepted BS.empty
    s2 <- stage "lost half way: one side has no credential" ContactAccepted BS.empty
        ContactAccepted (BS.replicate 32 5)
    s3 <- stage "an older credential is replaced by the current one" ContactAccepted (BS.replicate 32 7)
        ContactAccepted (BS.replicate 32 7)
    none <- party
    nobody <- party
    setRow none nobody ContactPending False BS.empty
    setRow nobody none ContactPending False BS.empty
    linkParties none nobody
    control <- (,) <$> rowOf none nobody <*> rowOf nobody none
    s4 <- assertEq "neither accepted: nothing changes"
        (Just (ContactPending, False, BS.empty), Just (ContactPending, False, BS.empty)) control
    a <- party
    b <- party
    c <- party
    setRow a b ContactPending False BS.empty
    setRow a c ContactAccepted True BS.empty
    setRow c a ContactAccepted False BS.empty
    linkParties a c
    capC <- issuedBy c a
    _ <- waitUntil 20000 ((== Just (ContactAccepted, True, capC)) <$> rowOf a c)
    wrong <- (,) <$> rowOf a b <*> rowOf a c
    s5 <- assertEq "another peer's notice changes only its own row; verification kept"
        (Just (ContactPending, False, BS.empty), Just (ContactAccepted, True, capC)) wrong
    Just sessions <- Just . Map.keys <$> readIORef (cfgSessions (asConfig (pApp c)))
    mapM_ (sendAcceptNotice (asConfig (pApp c))) (sessions ++ sessions)
    threadDelay 1000000
    again <- (,) <$> rowOf a b <*> rowOf a c
    s6 <- assertEq "replayed notices change nothing" wrong again
    d <- party
    e <- party
    setRow d e ContactPending False BS.empty
    setRow e d ContactAccepted False BS.empty
    stale <- storedContactFor (pApp d) (pIdent e)
    store <- storeOfParty d
    identityStoreBlock store (blockKey (pIdent e)) >>= either (ioError . userError . show) pure
    -- The notice was already being handled: it holds the row from before.
    late <- maybe (ioError (userError "no row")) (acceptPersistentContact (asConfig (pApp d))) stale
    gone <- rowOf d e
    blocked <- length <$> identityStoreBlocked store
    s7 <- assertEq "a block that races the accept wins: no row, still blocked"
        (Left StoreBlockedContact, Nothing, 1) (late, gone, blocked)
    pure (and [s1, s2, s3, s4, s5, s6, s7])

-- | UAT-08: a relay notice that arrives before the acceptance is refused and
-- does not accept; after the acceptance the same notice is taken.
testAcceptanceOutOfOrder :: IO Bool
testAcceptanceOutOfOrder = do
    a <- party
    b <- party
    setRow a b ContactPending False BS.empty
    -- B holds A pending too while the session starts, so nothing is sent.
    setRow b a ContactPending False BS.empty
    linkParties a b
    key <- niPublic <$> genNodeIdentity
    writeIORef (cfgRelayEntries (asConfig (pApp b))) [RelayEntry "relay.example" 7855 key]
    row <- storedContactFor (pApp b) (pIdent a)
    maybe (ioError (userError "no row")) (acceptPersistentContact (asConfig (pApp b))) row
        >>= either (ioError . userError . show) pure
    sids <- Map.keys <$> readIORef (cfgSessions (asConfig (pApp b)))
    let settle = threadDelay 1000000
        relaysAtA = fmap (map irHost . scRelays) <$> storedContactFor (pApp a) (pIdent b)
    mapM_ (sendRelayNotice (asConfig (pApp b))) sids
    settle
    early <- (,) <$> rowOf a b <*> relaysAtA
    mapM_ (sendAcceptNotice (asConfig (pApp b))) sids
    settle
    _ <- waitUntil 20000 (maybe False (\(s, _, _) -> s == ContactAccepted) <$> rowOf a b)
    mapM_ (sendRelayNotice (asConfig (pApp b))) sids
    _ <- waitUntil 20000 (maybe False (not . null) <$> relaysAtA)
    late <- (,) <$> (fmap (\(s, _, _) -> s) <$> rowOf a b) <*> relaysAtA
    assertEq "relays before the acceptance: refused; after it: taken"
        ((Just (ContactPending, False, BS.empty), Just []), (Just ContactAccepted, Just ["relay.example"]))
        (early, late)

-- | Alice (no contacts) and Bob listening on @port@ with the request policy
-- @policy@ (relay-only off), with an identity store (made by adding a third,
-- unrelated contact).
requestPair :: Int -> RequestPolicy -> IO (AppState, AppState, IdentityKey, Int, ThreadId)
requestPair port policy = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    _ <- addTestContact alice other
    requireContact bob other
    writeIORef (cfgRequestPolicy (asConfig bob)) policy
    tid <- forkIO (acceptLoopTUI bob bobIk port)
    waitListening port 5000
    pure (alice, bob, bobIk, port, tid)

-- | Bob's current contact card, carrying his listener's address on it.
bobCard :: AppState -> Int -> IO String
bobCard bob port = do
    Just store <- readIORef (cfgIdentityStore (asConfig bob))
    writeIORef (cfgAdvertisedEndpoints (asConfig bob)) [InvEndpoint "127.0.0.1" (fromIntegral port)]
    either (const "") fst <$> contactCardURIFor bob store False

-- | New connection 2 with a contact card: the dial sends our request with
-- the card's knock.
dialWithCard :: AppState -> String -> IO ()
dialWithCard st uri = do
    writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '2')
    feedPrompt st uri

requestCleanup :: AppState -> AppState -> ThreadId -> IO ()
requestCleanup alice bob tid = do
    cleanupSessions alice
    cleanupSessions bob
    _ <- closeAllRequests (asConfig bob)
    killThread tid `catch` ignoreError
    threadDelay 50000

dial :: AppState -> Int -> IO ()
dial st port = do
    writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '2')
    feedPrompt st ("127.0.0.1:" ++ show port)

-- | The names of the sessions after 'markUnverified': a session whose peer
-- is not verified carries the "[?]" mark.
markedNames :: AppState -> IO [String]
markedNames st =
    map siPeerName . Map.elems <$> (markUnverified (asConfig st) =<< readIORef (cfgSessions (asConfig st)))

-- | The held messages of the only pending request.
requestHistory :: AppState -> IO [String]
requestHistory st = do
    rs <- Map.elems <$> readIORef (cfgRequests (asConfig st))
    case rs of
        [r] -> historyLines (prSession r)
        _ -> pure []

-- | The stored contact of @ik@ once it satisfies @ok@, waiting up to
-- @ms@ milliseconds.
waitForStored :: AppState -> IdentityKey -> (StoredContact -> Bool) -> Int -> IO (Maybe StoredContact)
waitForStored st ik ok ms = do
    c <- storedContactFor st ik
    case c of
        Just x | ok x -> pure (Just x)
        _ | ms <= 0 -> pure Nothing
        _ -> threadDelay 50000 >> waitForStored st ik ok (ms - 50)

storedContactFor :: AppState -> IdentityKey -> IO (Maybe StoredContact)
storedContactFor st ik = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    cs <- maybe (pure []) identityStoreContacts mStore
    pure (case [ c | c <- cs, scX25519Public c == ikX25519Public ik ] of
        (c : _) -> Just c
        [] -> Nothing)

-- | Make the connecting peer a contact of the listener: the inbound policy
-- (requests none, the default) accepts only identity-store contacts.  Fails the
-- test by an exception if the contact cannot be added.
-- | The dialer's side (handshake version 3): the listener is a contact at
-- 127.0.0.1 and this port, so a typed address knocks as that contact.
requireContactAt :: AppState -> IdentityKey -> Int -> IO ()
requireContactAt dialer peer port = do
    ok <- addTestContactAt dialer peer [InvEndpoint "127.0.0.1" (fromIntegral port)]
    if ok then pure () else ioError (userError "requireContactAt: contact not added")

requireContact :: AppState -> IdentityKey -> IO ()
requireContact listener peer = do
    ok <- addTestContact listener peer
    if ok then pure () else ioError (userError "requireContact: contact not added")

-- | Their acceptance notice has arrived (L22-21): the contact holds the
-- capability they issued, so the composer sends.
confirmPair :: AppState -> IdentityKey -> IO ()
confirmPair st peer = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    mContact <- storedContactFor st peer
    saved <- case (mStore, mContact) of
        (Just store, Just c) -> identityStoreSetContactCapability store (scFingerprint c) (BS.replicate 32 4)
        _ -> ioError (userError "confirmPair: no stored contact")
    either (ioError . userError . ("confirmPair: " ++) . show) pure saved

addVerified :: AppState -> IdentityKey -> Fingerprint -> InvEndpoint -> IO Bool
addVerified st ik fp endpoint = do
    let contact = StoredContact
            { scFingerprint = fp
            , scEd25519Public = ikEd25519Public ik
            , scX25519Public = ikX25519Public ik
            , scName = Nothing
            , scVerified = False
            , scEndpoints = [endpoint]
            , scCapability = BS.empty
            , scRelays = []
            , scState = ContactAccepted, scCardToken = BS.empty
            }
    eAdd <- addPersistentContact (asConfig st) contact
    eVer <- markPersistentContactVerified (asConfig st) fp True
    case (eAdd, eVer) of
        (Right (), Right ()) -> pure True
        _ -> do
            putStrLn ("  FAIL: add/verify contact: " ++ show (eAdd, eVer))
            pure False

-- | Finding T1/P3 (2026-12-17): a peer that connects and never speaks must
-- not hold its slot for ever.  Five silent connections fill the per-address
-- limit, so a real peer from the same address is refused; once the
-- handshake bound has passed, the slots are free and it connects.
testSilentPeersReleased :: IO Bool
testSilentPeersReleased = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    let port = 19418
    requireContact bob aliceIk
    requireContactAt alice bobIk port
    listenerTid <- forkIO (acceptLoopTUI bob bobIk port)
    silentRef <- newIORef []
    let cleanup = do
            readIORef silentRef >>= mapM_ (\t -> TCP.close t `catch` ignoreError)
            cleanupSessions alice
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
        connectAlice = do
            writeIORef (asDialogMode alice) (Just DlgNewConn)
            handleNewConnDlg alice (KeyChar '2')
            feedPrompt alice ("127.0.0.1:" ++ show port)
    (`finally` cleanup) $ do
        waitListening port 5000
        silent <- mapM (const (TCP.connect "127.0.0.1" port)) [1 .. 5 :: Int]
        writeIORef silentRef silent
        threadDelay 500000
        connectAlice
        early <- waitForSessionCount bob 1 3000
        threadDelay (inboundHandshakeTimeoutUs + 2000000)
        connectAlice
        late <- waitForSessionCount bob 1 10000
        assertEq "silent peers hold their slots only for the handshake bound"
            (False, True) (early, late)

-- | A refused connection whose peer never closes must not delay the next
-- accept (lane B, 2026-12-22: the refusal waited up to 5 s inside the accept
-- loop).  Five silent connections fill the per-address limit; the sixth is
-- refused and stays open at our end; the seventh is refused promptly too.
testRefusalDoesNotDelayAccept :: IO Bool
testRefusalDoesNotDelayAccept = do
    bob <- mkTestState
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    let port = 19430
    listenerTid <- forkIO (acceptLoopTUI bob bobIk port)
    held <- newIORef []
    let cleanup = do
            readIORef held >>= mapM_ (\t -> TCP.close t `catch` ignoreError)
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
        open = do
            t <- TCP.connect "127.0.0.1" port
            modifyIORef' held (t :)
            pure t
        -- End of stream or a reset, within the time.
        closedWithin us t = timeout us (try (TCP.recv t 1)) >>= \r -> pure $ case r of
            Nothing -> False
            Just (Left (_ :: IOException)) -> True
            Just (Right bytes) -> BS.null bytes
    (`finally` cleanup) $ do
        waitListening port 5000
        mapM_ (const open) [1 .. 5 :: Int]
        threadDelay 500000
        sixth <- open >>= closedWithin 2000000
        seventh <- open >>= closedWithin 2000000
        assertEq "a refused peer that never closes delays no other accept"
            (True, True) (sixth, seventh)

-- | Finding T3 (2026-12-17) and the owner's decisions: the default inbound
-- policy is requests none (Dusk), contacts only.  An unknown key is refused
-- with requests none and with requests card unless it knocks with our card
-- (fail closed, never accepted automatically); the same peer connects once
-- it is a contact.  Since
-- handshake version 3 the refusal comes at the first message: a knock
-- that is not a contact's, before any key is sent.
testUnknownPeerRefusedByDefault :: IO Bool
testUnknownPeerRefusedByDefault = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    let port = 19419
    -- Alice knows Bob (her knock is his contact's knock only once he adds
    -- her); handshake version 3 refuses her before her key is seen.
    requireContactAt alice bobIk port
    defaultMode <- currentReachMode (asConfig bob)
    listenerTid <- forkIO (acceptLoopTUI bob bobIk port)
    let cleanup = do
            cleanupSessions alice
            cleanupSessions bob
            killThread listenerTid `catch` ignoreError
            threadDelay 50000
        attempt = do
            writeIORef (asStatusMsg bob) ""
            writeIORef (asDialogMode alice) (Just DlgNewConn)
            handleNewConnDlg alice (KeyChar '2')
            feedPrompt alice ("127.0.0.1:" ++ show port)
        refusedOnce = do
            attempt
            st <- waitForStatusLine bob "without a contact's knock" 5000
            n <- Map.size <$> readIORef (cfgSessions (asConfig bob))
            pure ("without a contact's knock" `isInfixOf` st, n)
    (`finally` cleanup) $ do
        waitListening port 5000
        chaste <- refusedOnce
        writeIORef (cfgRequestPolicy (asConfig bob)) RequestsCard
        selective <- refusedOnce
        writeIORef (cfgRequestPolicy (asConfig bob)) RequestsNone
        requireContact bob aliceIk
        attempt
        accepted <- waitForSessionCount bob 1 10000
        a <- assertEq "the default inbound policy is requests none (Dusk)" Dusk defaultMode
        b <- assertEq "requests none refuses an unknown key, no session" (True, 0) chaste
        c <- assertEq "requests card refuses an unknown key without the contact card" (True, 0) selective
        d <- assertEq "the same peer connects once it is a contact" True accepted
        pure (a && b && c && d)

-- | Answer the pending request at position @ix@ (session id order).
answerFirst :: Int -> (AppConfig -> SessionId -> IO (Either String String)) -> AppConfig -> IO String
answerFirst ix act cfg = do
    sids <- Map.keys <$> readIORef (cfgRequests cfg)
    case drop ix sids of
        (sid : _) -> either ("Request: " ++) id <$> act cfg sid
        [] -> pure "no such request"

-- | Wait until the only pending request holds as many messages as it may.
waitHeld :: AppState -> IO ()
waitHeld st = void (waitUntil 10000 ((>= maxHeldPerRequest) . length <$> requestHistory st))

-- | Ask every 50 ms until the answer is yes or the time (ms) is over.  What
-- comes late passes and what never comes still fails: the caller checks.
waitUntil :: Int -> IO Bool -> IO Bool
waitUntil ms ask = ask >>= \yes ->
    if yes || ms <= 0 then pure yes else threadDelay 50000 >> waitUntil (ms - 50) ask

-- | Send @n@ messages in the first session, not through the composer.
sendHeld :: AppState -> Int -> IO ()
sendHeld st n = do
    let cfg = asConfig st
    sId <- localSenderId cfg
    rows <- Map.toList <$> readIORef (cfgSessions cfg)
    mapM_ (\(sid, si) -> mapM_ (\i -> sendOrQueue cfg sid sId si (BC.pack ("held-" ++ show i))) [1 .. n])
        (take 1 rows)
