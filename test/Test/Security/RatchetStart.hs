-- SPDX-License-Identifier: Apache-2.0
-- | Regression for the 2026-12-17 finding: the responder's sending chain
-- is a zero placeholder until the first received message, and
-- 'ratchetEncrypt' used it, so anyone could read what the responder sent
-- first.  Fix (owner decision 2026-12-17, the WireGuard keepalive rule):
-- encryption is refused without a receiving chain, the initiator sends a
-- session-start message right after the handshake, and the responder
-- queues until it arrives.
module Test.Security.RatchetStart (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Timeout (timeout)

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq)
import UmbraVox.Chat.Session (recvChatMessage, sendChatMessage)
import UmbraVox.Crypto.Signal.Compat (signalRatchetEncrypt, signalRatchetInitBob)
import UmbraVox.Crypto.Signal.DoubleRatchet
    ( RatchetError(..), RatchetState(..), ratchetDecrypt, ratchetEncrypt, ratchetInitAlice
    , ratchetInitBob )
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyRecv, anySend)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.Handshake (genIdentity, handshakeInitiator, handshakeResponderOpen)
import UmbraVox.TUI.Actions.Session
    ( SendResult(..), addSessionFor, localSenderId, sendOrQueue )
import UmbraVox.TUI.Handshake (getW32BE)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Security.RatchetStart"
    putStrLn (replicate 40 '-')
    a <- testRatchetRefuses
    b <- testCompatRefuses
    c <- testResponderSendsAtOnce
    d <- testResponderQueues
    e <- testFirstKeyFresh
    pure (a && b && c && d && e)

shared, spkSecret, aliceDH :: BS.ByteString
shared = BS.pack [1 .. 32]
spkSecret = BS.pack [33 .. 64]
aliceDH = BS.pack [65 .. 96]

-- | The core: no encryption before a receiving chain; after the first
-- received message the responder encrypts and the initiator decrypts.
testRatchetRefuses :: IO Bool
testRatchetRefuses = do
    bob0 <- ratchetInitBob shared spkSecret
    early <- ratchetEncrypt bob0 "too early"
    a <- assertEq "the responder cannot encrypt before its first received message"
        (Just NoSendingChain) (either Just (const Nothing) early)
    mBobPub <- bobSpkPublic
    mAlice <- maybe (pure Nothing) (\pub -> ratchetInitAlice shared pub aliceDH) mBobPub
    case mAlice of
        Nothing -> assertEq "Alice's ratchet initialised" True False
        Just alice0 -> do
            r1 <- ratchetEncrypt alice0 "hello"
            case r1 of
                Left _ -> assertEq "the initiator encrypts first" True False
                Right (alice1, hdr, ct, tag) -> do
                    d1 <- ratchetDecrypt bob0 hdr ct tag
                    case d1 of
                        Right (Just (bob1, pt)) -> do
                            r2 <- ratchetEncrypt bob1 "reply"
                            back <- case r2 of
                                Right (_, hdr2, ct2, tag2) -> do
                                    d2 <- ratchetDecrypt alice1 hdr2 ct2 tag2
                                    pure (fmap (fmap snd) d2)
                                Left e -> pure (Left e)
                            b <- assertEq "after it the responder encrypts and the initiator decrypts"
                                ("hello", Right (Just "reply")) (pt, back)
                            pure (a && b)
                        _ -> assertEq "the responder decrypts the first message" True False
  where
    -- Bob's ratchet key is the signed pre-key pair made from spkSecret.
    bobSpkPublic = Just . snd . rsDHSend <$> ratchetInitBob shared spkSecret

-- | The Signal-compatible ratchet (bridge) refuses the same way.
testCompatRefuses :: IO Bool
testCompatRefuses = do
    bob0 <- signalRatchetInitBob shared spkSecret
    r <- signalRatchetEncrypt bob0 "too early"
    assertEq "the Signal-compatible responder cannot encrypt first" True
        (either (const True) (const False) r)

-- | With the session start, the responder's first message goes out at once
-- and reaches the initiator.
testResponderSendsAtOnce :: IO Bool
testResponderSendsAtOnce = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    (la, lb) <- newLoopbackPair "ratchet-start-1"
    let ta = AnyTransport la
        tb = AnyTransport lb
    bobDone <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen tb bobIk (const (pure True)) >>= putMVar bobDone)
    mA <- timeout 20000000 (handshakeInitiator ta aliceIk)
    mB <- timeout 20000000 (takeMVar bobDone)
    case (mA, mB) of
        (Just aSession, Just bSession) -> do
            bobSid <- addSessionFor (asConfig bob) tb bSession "alice" Nothing
            aliceSid <- addSessionFor (asConfig alice) ta aSession "bob" Nothing
            -- Bob writes the moment his session exists.
            sId <- localSenderId (asConfig bob)
            mSi <- Map.lookup bobSid <$> readIORef (cfgSessions (asConfig bob))
            r <- maybe (pure SendUnavailable) (\si -> sendOrQueue (asConfig bob) bobSid sId si "hi from bob") mSi
            got <- waitFor 10000 (historyHas alice aliceSid "hi from bob")
            failed <- historyHas alice aliceSid "Decryption failed"
            assertEq "the responder's first message is sent (at once or after the start) and read"
                (True, True, False) (r /= SendUnavailable, got, failed)
        _ -> assertEq "handshake over the loopback pair" True False

-- | Without the start message (the initiator's session is driven by hand),
-- the responder's message is queued, and goes out when the initiator's
-- first message arrives.
testResponderQueues :: IO Bool
testResponderQueues = do
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    (la, lb) <- newLoopbackPair "ratchet-start-2"
    let ta = AnyTransport la
        tb = AnyTransport lb
    bobDone <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen tb bobIk (const (pure True)) >>= putMVar bobDone)
    mA <- timeout 20000000 (handshakeInitiator ta aliceIk)
    mB <- timeout 20000000 (takeMVar bobDone)
    case (mA, mB) of
        (Just aSession, Just bSession) -> do
            bobSid <- addSessionFor (asConfig bob) tb bSession "alice" Nothing
            sId <- localSenderId (asConfig bob)
            mSi <- Map.lookup bobSid <$> readIORef (cfgSessions (asConfig bob))
            let send m = maybe (pure SendUnavailable) (\si -> sendOrQueue (asConfig bob) bobSid sId si m) mSi
            r1 <- send "queued"
            r2 <- send "queued-2"
            a <- assertEq "the responder's two messages wait in the queue" (SendQueued, SendQueued) (r1, r2)
            -- Alice's first message, by hand.
            sent <- sendChatMessage aSession (BS.replicate 32 1) "first" 0
            case sent of
                Left _ -> assertEq "Alice encrypts" True False
                Right (aSession1, wire) -> do
                    anySend ta (encodeMessage wire)
                    out <- readTwo ta aSession1
                    mq <- Map.lookup bobSid <$> readIORef (cfgPendingPlain (asConfig bob))
                    pending <- maybe (pure []) readMVar mq
                    b <- assertEq "they go out in order when the initiator's first message arrives"
                        (["queued", "queued-2"], []) (out, pending)
                    pure (a && b)
        _ -> assertEq "handshake over the loopback pair" True False
  where
    readTwo t s0 = do
        m1 <- timeout 10000000 (readFrame' t s0)
        case m1 of
            Just (Just (s1, p1)) -> do
                m2 <- timeout 10000000 (readFrame' t s1)
                pure (p1 : maybe [] (maybe [] (\(_, p2) -> [p2])) m2)
            _ -> pure []
    readFrame' t s = do
        frame <- readFrame t
        d <- recvChatMessage s Nothing frame
        pure (either (const Nothing) (fmap (\(s', _, pt) -> (s', pt))) d)
    readFrame t = do
        lenBs <- anyRecv t 4
        anyRecv t (fromIntegral (getW32BE lenBs))

-- | Regression for the 2026-12-28 finding: the initiator's first ratchet
-- key was its X25519 identity key, and a frame's header is not encrypted,
-- so a relay or an observer could read who had started the chat.  Two chats
-- between the same two identities: neither identity key is in the first
-- frame, and the two header keys differ.
testFirstKeyFresh :: IO Bool
testFirstKeyFresh = do
    aliceIk <- genIdentity
    bobIk <- genIdentity
    w1 <- firstFrame "ratchet-start-3" aliceIk bobIk
    w2 <- firstFrame "ratchet-start-4" aliceIk bobIk
    case (w1, w2) of
        (Just f1, Just f2) -> do
            let identities = concatMap (\ik -> [ikX25519Public ik, ikEd25519Public ik]) [aliceIk, bobIk]
            a <- assertEq "no identity key stands in the clear in a chat's first frame"
                [] (filter (\k -> any (k `BS.isInfixOf`) [f1, f2]) identities)
            b <- assertEq "two chats of the same two people start with different keys"
                True (BS.take 32 f1 /= BS.take 32 f2)
            pure (a && b)
        _ -> assertEq "both handshakes and first frames succeed" True False
  where
    firstFrame name aliceIk bobIk = do
        (la, lb) <- newLoopbackPair name
        bobDone <- newEmptyMVar
        _ <- forkIO (handshakeResponderOpen (AnyTransport lb) bobIk (const (pure True)) >>= putMVar bobDone)
        mA <- timeout 20000000 (handshakeInitiator (AnyTransport la) aliceIk)
        mB <- timeout 20000000 (takeMVar bobDone)
        case (mA, mB) of
            (Just aSession, Just _) ->
                either (const Nothing) (Just . snd) <$> sendChatMessage aSession (BS.replicate 32 1) "first" 0
            _ -> pure Nothing

historyHas :: AppState -> SessionId -> String -> IO Bool
historyHas st sid needle = do
    sessions <- readIORef (cfgSessions (asConfig st))
    case Map.lookup sid sessions of
        Nothing -> pure False
        Just si -> any (needle `isInfixOf`) <$> historyLines si

waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond
