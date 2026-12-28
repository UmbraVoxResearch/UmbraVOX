-- SPDX-License-Identifier: Apache-2.0
-- | Opening an invitation connects the two at once; everything else is still
-- asked or refused (STEP-1 section 4).
module Test.App.InviteConnect (runTests) where

import Control.Concurrent (ThreadId, forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, catch, finally)
import Control.Monad (forM, void)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.IORef
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.App.CardImport (cardContact)
import UmbraVox.App.CardUse (scanEntriesWith, somebodyElseTriedLine)
import UmbraVox.App.DurableFile (Steps(..), realSteps)
import UmbraVox.App.InviteWait
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card
import UmbraVox.Identity.Cards
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNewConnDlg)
import UmbraVox.TUI.Requests (closeAllRequests)
import UmbraVox.TUI.RuntimeNetwork (acceptLoopTUI, redialContactWaiting)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "App.InviteConnect"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testCourse
        , testScanCount
        , testAtOnce 19721
        , testAsked 19722
        , testTwoAtOnce 19723
        , testRefusedWrite 19724
        , testLocked 19725
        , testChangedKey 19726
        , testBlocked 19727
        , testUsedNoted 19728
        , testRoutes
        , testKeepsWaiting
        , testAgainAfterDelivery 19729
        ]
    pure (and results)

testCourse :: IO Bool
testCourse = do
    let f = WaitFacts 100 1000 RowPending False False False 0
    a <- assertEq "dial, hold and every end"
        [ WaitDial, WaitHold, WaitHold, WaitHold, WaitEnd Removed, WaitEnd Succeeded, WaitEnd Expired
        , WaitEnd GaveUp ]
        (map waitCourse
            [ f, f { wfLocked = True }, f { wfOffline = True }, f { wfSession = True }
            , f { wfRow = RowGone }, f { wfRow = RowAccepted }, f { wfNow = 2000 }
            , f { wfDelivered = maxDeliveries } ])
    let w = Wait (BS.replicate 8 4) 70000 5 2
    b <- assertEq "a row reads back" (Just w) (decodeWait (encodeWait w))
    c <- assertEq "pauses grow and stay bounded" (True, True)
        ( waitDelayUs defaultWaitTimes 0 128 < waitDelayUs defaultWaitTimes 3 128
        , waitDelayUs defaultWaitTimes 1000 255 <= 2 * wtRetryMax defaultWaitTimes )
    pure (a && b && c)

testScanCount :: IO Bool
testScanCount = do
    xk <- ikX25519Public <$> genIdentity
    let ts n = [ BS.replicate 16 (fromIntegral i) | i <- [1 .. n :: Int] ]
    counts <- forM [(0, 0), (1, 0), (1, 20), (8, 3)] $ \(l, s) ->
        length <$> scanEntriesWith xk (ts l) (ts s)
    assertEq "never more than eight card entries" [0, 1, 8, 8] counts

data Party = Party
    { pState :: !AppState
    , pKey   :: !IdentityKey
    , pFp    :: !Fingerprint
    }

passphraseOf :: String -> ByteString
passphraseOf name = strToBS ("invite test passphrase " ++ name)

party :: String -> IO Party
party name = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "invite-connect"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (passphraseOf name)
    store <- createIdentityStore path pw ik >>= orDie
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    Just fp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    pure (Party st ik fp)

orDie :: Show e => Either e a -> IO a
orDie = either (ioError . userError . show) pure

storeOf :: Party -> IO IdentityStore
storeOf p = readIORef (cfgIdentityStore (asConfig (pState p)))
    >>= maybe (ioError (userError "no store")) pure

-- | An owner listening with requests set to card.
withOwner :: Int -> (Party -> IO Bool) -> IO Bool
withOwner port act = do
    bob <- party ("owner-" ++ show port)
    let cfg = asConfig (pState bob)
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    tid <- forkIO (acceptLoopTUI (pState bob) (pKey bob) port)
    waitListening port patience
    act bob `finally` stopOwner bob tid

stopOwner :: Party -> ThreadId -> IO ()
stopOwner bob tid = do
    let cfg = asConfig (pState bob)
    _ <- closeAllRequests cfg
    dropSessions bob
    killThread tid `catch` (\(_ :: SomeException) -> pure ())

-- | A card record; @ask@ is "Ask me first".
newCard :: Party -> CardKind -> Bool -> IO OwnCard
newCard p kind ask = do
    store <- storeOf p
    now <- currentCardMinute
    identityStoreNewCardWith store now (NewCard "label" kind 14) (CardTerms ask []) >>= orDie

cardLink :: Party -> ByteString -> Int -> IO String
cardLink bob token port = do
    sec <- toByteString (ikEd25519Secret (pKey bob))
    now <- currentCardMinute
    mCard <- signContactCard sec (ikX25519Public (pKey bob)) token (CardDates now (now + 1440)) Nothing
        [InvEndpoint "127.0.0.1" (fromIntegral port)]
    maybe (ioError (userError "no card link")) pure (mCard >>= contactCardURI)

-- | Dial with a card and wait for what the owner says.
dial :: Party -> Party -> ByteString -> Int -> String -> IO Bool
dial who bob token port needle = do
    uri <- cardLink bob token port
    let st = pState who
    writeIORef (asStatusMsg (pState bob)) ""
    writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '2')
    mapM_ (\c -> handleDialog st (KeyChar c)) uri
    handleDialog st KeyEnter
    waitUntil patience ((needle `isInfixOf`) <$> readIORef (asStatusMsg (pState bob)))

requestCount :: Party -> IO Int
requestCount p = Map.size <$> readIORef (cfgRequests (asConfig (pState p)))

rowOf :: Party -> Party -> IO (Maybe StoredContact)
rowOf p who = lookupContact (pFp who) <$> (identityStoreContacts =<< storeOf p)

stateOf :: Party -> ByteString -> IO (Maybe CardState)
stateOf p token = do
    cards <- identityStoreCards =<< storeOf p
    pure (lookup token [ (ocToken c, ocState c) | c <- cards ])

-- | Stop reading and forget every session: what was not read is lost.
dropSessions :: Party -> IO ()
dropSessions p = do
    let cfg = asConfig (pState p)
    infos <- Map.elems <$> readIORef (cfgSessions cfg)
    mapM_ (mapM_ killThread . siRecvTid) infos
    mapM_ (mapM_ closeQuietly . siTransport) infos
    writeIORef (cfgSessions cfg) Map.empty
  where
    closeQuietly t = anyClose t `catch` (\(_ :: SomeException) -> pure ())

dialFailedFor :: Party -> IO Bool
dialFailedFor p = waitUntil patience (("Failed:" `isInfixOf`) <$> readIORef (asStatusMsg (pState p)))

-- | A generous limit for an event: the computer may be loaded.
patience :: Int
patience = 60000

-- | The owner ends with exactly this contact state and card state.
settled :: Party -> Party -> ByteString -> IO (Maybe ContactState, Bool)
settled bob who token = do
    row <- fmap scState <$> rowOf bob who
    state <- stateOf bob token
    pure (row, case state of Just CardUsed{} -> True; _ -> False)

waitAccepted :: Party -> Party -> IO Bool
waitAccepted p who = waitUntil patience ((== Just ContactAccepted) . fmap scState <$> rowOf p who)

two :: String -> Int -> IO (Party, Party)
two name port = (,) <$> party (name ++ "-a-" ++ show port) <*> party (name ++ "-c-" ++ show port)

testAtOnce :: Int -> IO Bool
testAtOnce port = withOwner port $ \bob -> do
    (alice, _) <- two "once" port
    card <- newCard bob CardOneUse False
    said <- dial alice bob (ocToken card) port "invitation was used"
    both <- (&&) <$> waitAccepted bob alice <*> waitAccepted alice bob
    now <- settled bob alice (ocToken card)
    left <- requestCount bob
    a <- assertEq "connected without a question; contact and card in one write"
        (True, True, (Just ContactAccepted, True), 0) (said, both, now, left)
    dropSessions alice
    pure a

testAsked :: Int -> IO Bool
testAsked port = withOwner port $ \bob -> do
    (alice, carol) <- two "asked" port
    ticked <- newCard bob CardOneUse True
    club <- newCard bob CardReusable False
    x <- dial alice bob (ocToken ticked) port "New request:"
    y <- dial carol bob (ocToken club) port "New request:"
    rows <- mapM (fmap (fmap scState) . rowOf bob) [alice, carol]
    left <- requestCount bob
    assertEq "a ticked card and a several-person card ask" (True, True, [Nothing, Nothing], 2)
        (x, y, rows, left)

testTwoAtOnce :: Int -> IO Bool
testTwoAtOnce port = withOwner port $ \bob -> do
    (alice, carol) <- two "race" port
    card <- newCard bob CardOneUse False
    done <- forM [alice, carol] $ \who -> do
        v <- newEmptyMVar
        _ <- forkIO (void (dial who bob (ocToken card) port "") `finally` putMVar v ())
        pure v
    mapM_ takeMVar done
    some <- waitUntil patience (isJust <$> firstAccepted bob [alice, carol])
    calm <- waitUntil patience ((== 0) <$> requestCount bob)
    rows <- mapM (fmap (fmap scState) . rowOf bob) [alice, carol]
    mapM_ dropSessions [alice, carol]
    assertEq "two knocks on one card: exactly one contact, nothing left waiting" (True, True, 1)
        (some, calm, length (filter (== Just ContactAccepted) rows))
  where
    firstAccepted bob whos = do
        rows <- mapM (rowOf bob) whos
        pure (if any isJust rows then Just () else Nothing)

testRefusedWrite :: Int -> IO Bool
testRefusedWrite port = withOwner port $ \bob -> do
    (alice, _) <- two "write" port
    card <- newCard bob CardOneUse False
    good <- storeOf bob
    let failing = identityStoreWithSteps realSteps { stepRename = \_ _ -> ioError (userError "no rename") } good
    writeIORef (cfgIdentityStore (asConfig (pState bob))) (Just failing)
    said <- dial alice bob (ocToken card) port "not accepted"
    writeIORef (cfgIdentityStore (asConfig (pState bob))) (Just good)
    now <- settled bob alice (ocToken card)
    theirs <- fmap scState <$> rowOf alice bob
    dropSessions alice
    assertEq "a refused write: no contact, card live, the other still pending"
        (True, (Nothing, False), Just ContactPending) (said, now, theirs)

testLocked :: Int -> IO Bool
testLocked port = withOwner port $ \bob -> do
    (alice, _) <- two "locked" port
    card <- newCard bob CardOneUse False
    writeIORef (cfgLocked (asConfig (pState bob))) True
    _ <- dial alice bob (ocToken card) port ""
    refused <- dialFailedFor alice
    now <- settled bob alice (ocToken card)
    assertEq "locked: nothing accepted" (True, (Nothing, False)) (refused, now)

testChangedKey :: Int -> IO Bool
testChangedKey port = withOwner port $ \bob -> do
    (alice, carol) <- two "changed" port
    card <- newCard bob CardOneUse False
    -- A contact with Alice's signing key and another session key.
    let ed = ikEd25519Public (pKey alice)
        x = ikX25519Public (pKey carol)
    Just fp <- identityFingerprint ed x
    store <- storeOf bob
    identityStoreAddContact store (StoredContact fp ed x (Just "Ann") False [] BS.empty [] ContactAccepted BS.empty)
        >>= orDie
    said <- dial alice bob (ocToken card) port "New request:"
    state <- stateOf bob (ocToken card)
    assertEq "a changed key is asked, the card stays" (True, Just CardLive) (said, state)

testBlocked :: Int -> IO Bool
testBlocked port = withOwner port $ \bob -> do
    (alice, _) <- two "blocked" port
    card <- newCard bob CardOneUse False
    store <- storeOf bob
    identityStoreBlock store (BlockedKey (ikEd25519Public (pKey alice)) (ikX25519Public (pKey alice)))
        >>= orDie
    _ <- dial alice bob (ocToken card) port ""
    refused <- dialFailedFor alice
    now <- settled bob alice (ocToken card)
    assertEq "a blocked person is not connected and uses nothing up" (True, (Nothing, False)) (refused, now)

-- | The accepted person's repeat says nothing; another person's knock is
-- told once.
testUsedNoted :: Int -> IO Bool
testUsedNoted port = withOwner port $ \bob -> do
    (alice, carol) <- two "used" port
    card <- newCard bob CardOneUse False
    _ <- dial alice bob (ocToken card) port "invitation was used"
    _ <- waitAccepted alice bob
    -- Until then a knock may be the accepted person's own repeat.
    _ <- waitUntil patience (maybe False (not . unconfirmedContact) <$> rowOf bob alice)
    dropSessions alice
    dropSessions bob
    let notice = cfgNameNotice (asConfig (pState bob))
        tried = fmap triedIn (stateOf bob (ocToken card))
        triedIn (Just (CardUsed _ _ t)) = t
        triedIn _ = False
    writeIORef notice Nothing
    other <- dial carol bob (ocToken card) port "without a contact's knock"
    noted <- waitUntil patience tried
    first <- waitUntil patience ((== Just somebodyElseTriedLine) <$> readIORef notice)
    writeIORef notice Nothing
    again <- dial carol bob (ocToken card) port "without a contact's knock"
    second <- readIORef notice
    rows <- fmap scState <$> rowOf bob carol
    assertEq "no answer, noted, told once" (True, True, True, True, Nothing, Nothing)
        (other, noted, first, again, second, rows)

-- | An older card does not replace newer routes; name, verification and a
-- block stay.
testRoutes :: IO Bool
testRoutes = do
    (me, them) <- two "routes" 0
    let ed = ikEd25519Public (pKey them)
        x = ikX25519Public (pKey them)
        card at host = ContactCard ed x (BS.replicate 16 3) (CardDates at (at + 1440)) CardOneUse
            Nothing [] [InvEndpoint host 7853] BS.empty
    store <- storeOf me
    let kept = (cardContact (card 100 "old.example") (pFp them))
            { scState = ContactAccepted, scVerified = True, scName = Just "Ann", scCardToken = BS.empty }
    identityStoreAddContact store kept >>= orDie
    let update at host = identityStoreUpdateRoutes store (pFp them)
            (ContactRoutes at (BS.replicate 16 3) [InvEndpoint host 7853] [])
    newer <- update 200 "new.example" >>= orDie
    older <- update 150 "older.example" >>= orDie
    row <- rowOf me them
    assertEq "newer taken, older not; name and verification stay"
        (True, False, Just kept { scEndpoints = [InvEndpoint "new.example" 7853] }) (newer, older, row)

-- | A card nobody can be reached with: the dials go on, spaced, and the
-- line says whom is waited for.
testKeepsWaiting :: IO Bool
testKeepsWaiting = do
    (me, them) <- two "waiting" 0
    let ed = ikEd25519Public (pKey them)
        card = ContactCard ed (ikX25519Public (pKey them)) (BS.replicate 16 3) (CardDates 1 2) CardOneUse (Just "Ann")
            [CardRelay "relay.invalid" 1 (BS.replicate 32 7) (BS.replicate 32 0)] [] BS.empty
    store <- storeOf me
    identityStoreAddContact store (cardContact card (pFp them)) >>= orDie
    now <- currentCardMinute
    registerWait (asConfig (pState me)) (pFp them) (now + 1440)
    dials <- newIORef (0 :: Int)
    lines' <- newIORef []
    let times = WaitTimes 1000 1000 4000 4000 1000 1000
        actions = WaitActions (\_ -> modifyIORef' dials (+ 1)) (\m -> modifyIORef' lines' (m :))
    tid <- startWaiter times (asConfig (pState me)) actions
    many <- waitUntil patience ((>= 3) <$> readIORef dials)
    late <- waitUntil patience (any ("may have been used" `isInfixOf`) <$> readIORef lines')
    identityStoreRemoveContact store (pFp them) >>= orDie
    gone <- waitUntil patience (null <$> pendingWaits (asConfig (pState me)))
    killThread tid
    assertEq "dialled again and again, said, ended on removal" (True, True, True) (many, late, gone)

-- | A request that reached them is repeated no sooner than 'wtAgain'.
testAgainAfterDelivery :: Int -> IO Bool
testAgainAfterDelivery port = withOwner port $ \bob -> do
    (alice, _) <- two "again" port
    card <- newCard bob CardOneUse True
    said <- dial alice bob (ocToken card) port "New request:"
    -- The import's own dial must be over before its session is dropped.
    _ <- waitUntil patience (not . Map.null <$> readIORef (cfgSessions (asConfig (pState alice))))
    dropSessions alice
    starts <- newIORef []
    ends <- newIORef []
    warned <- newIORef []
    let again = 3000000
        times = WaitTimes 1000 1000 4000 again 600000000 1000
        note ref = getMonotonicTimeNSec >>= \t -> modifyIORef' ref (++ [t `div` 1000])
        actions = WaitActions (\fp -> do
            note starts
            redialContactWaiting warned (pState alice) fp
            note ends) (\_ -> pure ())
    tid <- startWaiter times (asConfig (pState alice)) actions
    -- Counted while the session is open; then it drops.
    let counted = any ((>= 1) . wDelivered . snd) <$> pendingWaits (asConfig (pState alice))
    reached <- waitUntil patience counted
    dropSessions alice
    twice <- waitUntil patience ((>= 2) . length <$> readIORef starts)
    killThread tid
    firstEnd <- take 1 <$> readIORef ends
    second <- take 1 . drop 1 <$> readIORef starts
    assertEq "after a request that reached them the next waits wtAgain" (True, True, True, True)
        (said, twice, and (zipWith (\e s -> s >= e + again) firstEnd second), reached)

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil ms ask = ask >>= \yes ->
    if yes || ms <= 0 then pure yes else threadDelay 20000 >> waitUntil (ms - 20) ask

-- | Wait until something listens on the TCP port, read from the system's own
-- table: a probe connection would count as a caller.
waitListening :: Int -> Int -> IO ()
waitListening tcpPort ms = do
    rows <- concat <$> mapM (fmap (map words . lines . BC.unpack) . BS.readFile) ["/proc/net/tcp", "/proc/net/tcp6"]
    let hex = map toUpper (showHex tcpPort "")
        ending = ':' : replicate (4 - length hex) '0' ++ hex
        up = or [ ending `isSuffixOf` local | (_ : local : _ : "0A" : _) <- rows ]
    if up then pure ()
        else if ms <= 0 then putStrLn ("  FAIL: nothing listens on port " ++ show tcpPort)
        else threadDelay 10000 >> waitListening tcpPort (ms - 10)
