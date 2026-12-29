-- SPDX-License-Identifier: Apache-2.0
-- | Delivery states and acknowledgements (L22-09) and the size classes of
-- frames (L22-10).
module Test.TUI.Delivery (runTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (throwIO)
import UmbraVox.Chat.Session (initChatSession)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.List (isInfixOf)
import System.Timeout (timeout)
import GHC.Clock (getMonotonicTimeNSec)
import Test.TUI.Screens (screenLines, shot)
import Test.TUI.Sim.Util (addTestSession, mkTestState)
import Test.Util (assertEq, strToBS)
import UmbraVox.App.Delivery
import UmbraVox.TUI.Composer (composerBlock, notConfirmed)
import UmbraVox.Chat.Wire (encodeInnerPayload)
import UmbraVox.Crypto.Signal.PQRatchet (emptyField)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..))
import UmbraVox.Protocol.ControlPayload
import UmbraVox.Protocol.Handshake (genIdentity, handshakeInitiator, handshakeResponderOpen)
import UmbraVox.TUI.Actions.Session (addSessionFor, sendCurrentMessage)
import UmbraVox.TUI.RuntimeCommand (wrapSelectionMarkersLink)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Delivery"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testAckCodec, testTable, testRequestHold, testEnd, testText, testFrameSize, testLive, testRefused
        , testEndBeforeRegister, testEndBeforeWrite, testThrowing
        , testRefusedLengths, testLargestLength, testCutFrame
        , testSlowPeer, testTooLong, testInsertBound, testNotConfirmed ]
    pure (and results)

idOf :: Int -> BS.ByteString
idOf n = BS.pack (fromIntegral (n `div` 256) : fromIntegral n : replicate 14 0)

testAckCodec :: IO Bool
testAckCodec = do
    let one = encodeDeliveryAck [idOf 1]
        full = encodeDeliveryAck (map idOf [1 .. 16])
    a <- assertEq "round trip" (Just (map idOf [1 .. 16])) (full >>= decodeDeliveryAck)
    b <- assertEq "none, too many and a short id refused" (Nothing, Nothing, Nothing)
        (encodeDeliveryAck [], encodeDeliveryAck (map idOf [1 .. 17]), encodeDeliveryAck [BS.pack [1]])
    let bad = maybe [] (\x -> [ BS.take 22 x, x <> BS.pack [0], BS.take 6 x <> BS.pack [0]
                              , BS.take 6 x <> BS.pack [2] <> BS.drop 7 x ]) one
    c <- assertEq "wrong length or count refused" [Nothing, Nothing, Nothing, Nothing]
        (map decodeDeliveryAck bad)
    d <- assertEq "an acknowledgement is a control payload, never shown or acknowledged"
        (Just True) (isControlPayload <$> one)
    pure (and [a, b, c, d])

testTable :: IO Bool
testTable = do
    tr <- newTracker False
    dropped <- mapM (\n -> register tr (idOf n) n) [1 .. maxWaiting + 1]
    a <- assertEq "the oldest is dropped over the limit" [1] (concatMap concat dropped)
    hit <- acknowledged tr [idOf 2, idOf 2, idOf 9999]
    again <- acknowledged tr [idOf 2]
    b <- assertEq "unknown and repeated ids change nothing" ([2], []) (hit, again)
    other <- newTracker False
    foreign' <- acknowledged other [idOf 3]
    c <- assertEq "an id of another session matches nothing" [] foreign'
    starts <- mapM (noteReceived other . idOf) [1 .. 20]
    batches <- mapM (const (length <$> takeBatch other)) [1 .. 3 :: Int]
    d <- assertEq "one sender, at most 16 ids at a time" ([True], [16, 4, 0]) (filter id starts, batches)
    pure (and [a, b, c, d])

testRequestHold :: IO Bool
testRequestHold = do
    tr <- newTracker True
    s <- noteReceived tr (idOf 1)
    none <- takeBatch tr
    go <- release tr
    ids <- takeBatch tr
    assertEq "nothing is acknowledged before Accept, the held ids after it"
        (False, [], True, [idOf 1]) (s, none, go, ids)

testEnd :: IO Bool
testEnd = do
    st <- mkTestState
    sid <- addTestSession (asConfig st) "peer"
    sessions <- readIORef (cfgSessions (asConfig st))
    case Map.lookup sid sessions of
        Nothing -> assertEq "session" True False
        Just si -> do
            let e n s = (ownEntry "1" "m") { heState = Just s, heSeq = Just n }
            writeIORef (siHistory si) [e 4 Delivered, e 3 Sent, e 2 Waiting, e 1 Waiting]
            _ <- register (siDelivery si) (idOf 2) 2
            unconfirmedBefore <- unconfirmed si
            endDelivery si
            endDelivery si
            h <- readIORef (siHistory si)
            a <- assertEq "after the end" (map Just [Delivered, DeliveryUnknown, DeliveryUnknown, NotSent])
                (map heState (drop 1 h))
            b <- assertEq "one note, once" [sessionEndNote] (map heText (take 1 h))
            late <- acknowledged (siDelivery si) [idOf 2]
            setState (siHistory si) [3] Delivered
            h' <- readIORef (siHistory si)
            c <- assertEq "a final state never changes" ([], h) (late, h')
            d <- assertEq "quit asks while something waits" (True, False) . (,) unconfirmedBefore
                =<< unconfirmed si
            pure (and [a, b, c, d])

testText :: IO Bool
testText = do
    a <- assertEq "the state stands outside the text" "[1] You (delivery unknown): **x**"
        (historyEntryLine ((ownEntry "1" "**x**") { heState = Just DeliveryUnknown }))
    b <- assertEq "blank or invisible is not acknowledged" [False, False, False, True]
        (map ackable ["", "  ", "\x200B\x3164", "ok"])
    pure (a && b)

testFrameSize :: IO Bool
testFrameSize = do
    let size = BS.length . encodeInnerPayload (BS.replicate 32 1) emptyField
    a <- assertEq "an acknowledgement and a short text have the same size" True
        (fmap size (encodeDeliveryAck [idOf 1]) == Just (size (strToBS "ok")))
    b <- assertEq "so has the longest name notice" True
        (fmap size (encodeNameNotice (replicate 64 'n')) == Just (size (strToBS "ok")))
    pure (a && b)

waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

-- | Alice and Bob over a loopback pair: sent, then delivered, both ways.
testLive :: IO Bool
testLive = do
    alice <- mkTestState
    bob <- mkTestState
    aliceIk <- genIdentity
    bobIk <- genIdentity
    writeIORef (cfgIdentity (asConfig alice)) (Just aliceIk)
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    (la, lb) <- newLoopbackPair "delivery-1"
    bobDone <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen (AnyTransport lb) bobIk (const (pure True)) >>= putMVar bobDone)
    mA <- timeout 20000000 (handshakeInitiator (AnyTransport la) aliceIk)
    mB <- timeout 20000000 (takeMVar bobDone)
    case (mA, mB) of
        (Just aSession, Just bSession) -> do
            _ <- addSessionFor (asConfig bob) (AnyTransport lb) bSession "alice" Nothing
            _ <- addSessionFor (asConfig alice) (AnyTransport la) aSession "bob" Nothing
            let say st text = do
                    writeIORef (asSelected st) 0
                    writeIORef (asInputBuf st) text
                    sendCurrentMessage st
                states st = do
                    m <- readIORef (cfgSessions (asConfig st))
                    concat <$> mapM (fmap (map heState . filter ((== ByOwn) . heAuthor)) . readIORef . siHistory)
                        (Map.elems m)
                delivered st = (\s -> not (null s) && all (== Just Delivered) s) <$> states st
            say alice "hello bob"
            a <- waitFor 10000 (delivered alice)
            say bob "hello alice"
            b <- waitFor 10000 (delivered bob)
            -- The most the composer takes: 4096 characters of 4 bytes.
            say alice (replicate 4096 '\x1D11E')
            c <- waitFor 20000 (delivered alice)
            now <- getMonotonicTimeNSec
            left <- mapM (\si -> unheard (siDelivery si) (now + 2 * unheardAfterNs)) . Map.elems
                =<< readIORef (cfgSessions (asConfig alice))
            assertEq "short and longest messages are delivered; nothing stays unheard" (True, True, True, [False])
                (a, b, c, left)
        _ -> assertEq "handshake over the loopback pair" True False

testRefused :: IO Bool
testRefused = do
    st <- mkTestState
    sid <- addTestSession (asConfig st) "peer"
    sessions <- readIORef (cfgSessions (asConfig st))
    ref <- newIORef Offline
    writeIORef (cfgSessions (asConfig st)) (Map.adjust (\si -> si { siStatus = ref }) sid sessions)
    writeIORef (asSelected st) 0
    writeIORef (asInputBuf st) "kept text"
    sendCurrentMessage st
    status <- readIORef (asStatusMsg st)
    buf <- readIORef (asInputBuf st)
    hist <- concat <$> mapM historyLines (Map.elems sessions)
    assertEq "refused: the text stays in the box, nothing in the history"
        (True, "kept text", []) (not (null status), buf, hist)

-- | A transport whose write runs what the test put there; nothing arrives.
newtype Hooked = Hooked (IORef (IO ()))

instance TransportHandle Hooked where
    thSend (Hooked hook) _ = readIORef hook >>= id
    thRecv _ _ = threadDelay maxBound >> pure BS.empty
    thClose _ = pure ()
    thInfo _ = "hooked"

-- | A state with one remote session over a 'Hooked' transport, selected,
-- with a text in the box.
hooked :: IO (AppState, SessionInfo, IORef (IO ()))
hooked = do
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) . Just =<< genIdentity
    hook <- newIORef (pure ())
    mSession <- initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 9)
    session <- maybe (ioError (userError "no session")) pure mSession
    sid <- addSessionFor (asConfig st) (AnyTransport (Hooked hook)) session "peer" Nothing
    sessions <- readIORef (cfgSessions (asConfig st))
    si <- maybe (ioError (userError "no session row")) pure (Map.lookup sid sessions)
    writeIORef (asSelected st) 0
    writeIORef (asInputBuf st) "late text"
    pure (st, si, hook)

ownStates :: SessionInfo -> IO [Maybe DeliveryState]
ownStates si = map heState . filter ((== ByOwn) . heAuthor) <$> readIORef (siHistory si)

testEndBeforeRegister :: IO Bool
testEndBeforeRegister = do
    (st, si, hook) <- hooked
    writes <- newIORef (0 :: Int)
    writeIORef hook (readIORef writes >>= writeIORef writes . (+ 1))
    endDelivery si
    sendCurrentMessage st
    n <- readIORef writes
    states <- ownStates si
    buf <- readIORef (asInputBuf st)
    assertEq "ended first: nothing written, nothing waiting, the text stays" (0, [], "late text") (n, states, buf)

testEndBeforeWrite :: IO Bool
testEndBeforeWrite = do
    (st, si, hook) <- hooked
    writeIORef hook (endDelivery si)
    sendCurrentMessage st
    states <- ownStates si
    waiting <- unconfirmed si
    assertEq "ended during the write: delivery unknown" ([Just DeliveryUnknown], False) (states, waiting)

testThrowing :: IO Bool
testThrowing = do
    (st, si, hook) <- hooked
    writeIORef hook (throwIO (userError "broken pipe"))
    sendCurrentMessage st
    states <- ownStates si
    waiting <- unconfirmed si
    assertEq "a failed write ends in a final state" ([Just DeliveryUnknown], False) (states, waiting)

-- | A peer that sends the given bytes and then nothing; what was asked of
-- it and whether it was closed are recorded.  Nothing large is allocated
-- here, whatever length it declares.
-- | After its bytes it is silent, or ends ('True').  Like a real transport it
-- gives less than asked for only at the end.
data Script = Script Bool (IORef BS.ByteString) (IORef [Int]) (IORef Bool)

instance TransportHandle Script where
    thSend _ _ = pure ()
    thRecv (Script ends left asked _) n = do
        modifyIORef' asked (n :)
        (now, later) <- BS.splitAt n <$> readIORef left
        writeIORef left later
        if BS.length now < n && not ends then threadDelay maxBound >> pure BS.empty else pure now
    thClose (Script _ _ _ closed) = writeIORef closed True
    thInfo _ = "script"

-- | A session with a scripted peer in @st@.
scripted :: AppState -> BS.ByteString -> IO (SessionInfo, IORef [Int], IORef Bool)
scripted = scriptedTo False

scriptedTo :: Bool -> AppState -> BS.ByteString -> IO (SessionInfo, IORef [Int], IORef Bool)
scriptedTo ends st bytes = do
    left <- newIORef bytes
    asked <- newIORef []
    closed <- newIORef False
    session <- maybe (ioError (userError "no session")) pure
        =<< initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 9)
    sid <- addSessionFor (asConfig st) (AnyTransport (Script ends left asked closed)) session "peer" Nothing
    sessions <- readIORef (cfgSessions (asConfig st))
    si <- maybe (ioError (userError "no session row")) pure (Map.lookup sid sessions)
    pure (si, asked, closed)

be32 :: Word -> BS.ByteString
be32 w = BS.pack [ fromIntegral (w `div` d) | d <- [16777216, 65536, 256, 1] ]

notes :: SessionInfo -> IO [String]
notes si = map heText . filter ((== ByNote) . heAuthor) <$> readIORef (siHistory si)

testRefusedLengths :: IO Bool
testRefusedLengths = do
    results <- mapM refused [65537, 4294967295, 0]
    pure (and results)
  where
    refused n = do
        st <- mkTestState
        (si, asked, closed) <- scripted st (be32 n)
        done <- waitFor 3000 (readIORef closed)
        status <- readIORef (siStatus si)
        reads' <- readIORef asked
        note <- notes si
        assertEq ("length " ++ show n ++ ": closed at once, nothing more read")
            ( True, True, [4]
            , ["[Connection closed: the other side sent something this version does not accept]"] )
            (done, status == Offline, reverse reads', note)

testLargestLength :: IO Bool
testLargestLength = do
    st <- mkTestState
    (si, asked, closed) <- scripted st (be32 65536 <> BS.replicate 65536 0)
    _ <- waitFor 3000 (readIORef closed)
    reads' <- readIORef asked
    shut <- readIORef closed
    note <- notes si
    assertEq "a frame of exactly the limit is read; it does not decrypt, so the session ends"
        ([4, 65536], True, True) (reverse reads', shut, "[Decryption failed]" `elem` note)

-- | A connection that breaks inside a frame is a lost one, not a bad frame.
testCutFrame :: IO Bool
testCutFrame = do
    st <- mkTestState
    (si, _, closed) <- scriptedTo True st (be32 65536 <> BS.replicate 10 0)
    done <- waitFor 3000 (readIORef closed)
    note <- notes si
    assertEq "a frame cut off is a lost connection" (True, ["[Peer disconnected]"]) (done, note)

testSlowPeer :: IO Bool
testSlowPeer = do
    (st, si, _) <- hooked
    (slow, _, closed) <- scripted st (be32 65536 <> BS.replicate 10 0)
    threadDelay 200000
    writeIORef (asSelected st) 0
    writeIORef (asInputBuf st) "meanwhile"
    sent <- timeout 3000000 (sendCurrentMessage st)
    states <- ownStates si
    other <- readIORef (siStatus slow)
    shut <- readIORef closed
    assertEq "a slow frame holds up no other session"
        (Just (), [Just Sent], True, False) (sent, states, other /= Offline, shut)

testTooLong :: IO Bool
testTooLong = do
    (st, si, hook) <- hooked
    writes <- newIORef (0 :: Int)
    writeIORef hook (modifyIORef' writes (+ 1))
    writeIORef (asInputBuf st) (replicate 64477 'a')
    sendCurrentMessage st
    refusedStates <- ownStates si
    kept <- length <$> readIORef (asInputBuf st)
    status <- readIORef (asStatusMsg st)
    writeIORef (asInputBuf st) (replicate 64476 'a')
    sendCurrentMessage st
    states <- ownStates si
    n <- readIORef writes
    assertEq "too long for a frame: refused before the history; one byte less is sent"
        ([], 64477, "Not sent: the message is too long. Your text is still in the box.", [Just Sent], 1)
        (refusedStates, kept, status, states, n)

testInsertBound :: IO Bool
testInsertBound = do
    (st, _, _) <- hooked
    writeIORef (asInputBuf st) (replicate 4090 'a')
    writeIORef (asInputCursor st) 4090
    wrapSelectionMarkersLink st "text" "https://example.org"
    full <- length <$> readIORef (asInputBuf st)
    writeIORef (asInputBuf st) "a"
    writeIORef (asInputCursor st) 1
    wrapSelectionMarkersLink st "text" "https://example.org"
    short <- length <$> readIORef (asInputBuf st)
    assertEq "inserted markup never passes the composer's limit" (4090, True) (full, short > 1)

-- | L22-23: a text without a confirmation for 30 seconds is said above the
-- box and in the list; nothing is blocked.
testNotConfirmed :: IO Bool
testNotConfirmed = do
    (st, si, hook) <- hooked
    writeIORef hook (pure ())
    let cfg = asConfig st
        tr = siDelivery si
        late = (+ 2 * unheardAfterNs) <$> getMonotonicTimeNSec
    row <- maybe (ioError (userError "no row")) pure . Map.lookupMin =<< readIORef (cfgSessions cfg)
    sendCurrentMessage st
    soon <- getMonotonicTimeNSec >>= \now -> notConfirmed cfg now row
    after <- late >>= \now -> notConfirmed cfg now row
    free <- composerBlock st
    a <- assertEq "not before 30 seconds, then said; the box stays open" (False, True, Nothing)
        (soon, after, free)
    writeIORef (siStatus si) Offline
    off <- late >>= \now -> notConfirmed cfg now row
    b <- assertEq "not for an ended session" False off
    writeIORef (siStatus si) Online
    modifyIORef' (trState tr) (\d -> d { dvUnheard = Just 0 })
    drawn <- unwords . screenLines (24, 80) <$> shot st (24, 80)
    c <- assertEq "the line above the box and the half dot" (True, True)
        ( "Not confirmed yet by their app. They may be offline." `isInfixOf` drawn, '\x25D0' `elem` drawn )
    heard tr
    d <- assertEq "gone when anything arrives" False =<< (late >>= unheard tr)
    writeIORef (asInputBuf st) "/file:x"
    sendCurrentMessage st
    e <- assertEq "a /file: text never starts it" False =<< (late >>= unheard tr)
    pure (and [a, b, c, d, e])
