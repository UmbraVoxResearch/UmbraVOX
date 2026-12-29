-- SPDX-License-Identifier: Apache-2.0
-- | One-use cards: an acceptance uses the card up in the write that adds the
-- contact, and the requester whose notice of it was lost still gets through.
module Test.App.CardOneUse (runTests) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Exception (SomeException, catch, finally)
import Control.Monad (replicateM_, unless, void)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.App.CardUse (cardParks, closeSpentRequests)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.App.DurableFile (Steps(..), realSteps)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Card (CardDates(..), contactCardURI, currentCardMinute, signContactCard)
import UmbraVox.Identity.CardLease (issueCardDates)
import UmbraVox.Identity.Cards
import UmbraVox.Identity.LiveCards
import UmbraVox.Identity.Pin (Fingerprint(..), InvEndpoint(..), fingerprintFromBytes, identityFingerprint)
import UmbraVox.Identity.Store
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)
import UmbraVox.TUI.Actions.Session (addRequestSession)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNewConnDlg)
import UmbraVox.TUI.Requests (acceptRequest, blockRequest, closeAllRequests, ignoreRequest)
import UmbraVox.TUI.RuntimeNetwork (acceptLoopTUI, connectToContact)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "App.CardOneUse"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testServedList
        , testOrder 19701 "first" True
        , testOrder 19702 "second" False
        , testLostNotice 19703
        , testFailedWrite 19704
        , testDeadAtAccept 19705
        , testNothingElseUses 19706
        , testReset 19707
        , testRecordLimit 19708
        , testLateRegistration 19709
        ]
    pure (and results)

-- | Who keeps a slot: waiting used cards in the places the live ones leave.
testServedList :: IO Bool
testServedList = do
    let now = 1000000
        general = BS.replicate 16 1
    Just alice <- pure (fingerprintFromBytes (BS.replicate 32 7))
    Just other <- pure (fingerprintFromBytes (BS.replicate 32 8))
    let used n by st =
            OwnCard (tok n) ("u" ++ show n) CardOneUse (now - 100) (now + 100) (st by now False) (CardTerms True [])
        live n = OwnCard (tok n) ("l" ++ show n) CardReusable now (now + 100) CardLive (CardTerms True [])
        served = map lcToken . servedCardsAt now general [alice]
    a <- assertEq "a used card is served only for the contact still to confirm"
        [general, tok 1] (served [used 1 alice CardUsed, used 2 other CardUsed])
    b <- assertEq "never one used before a reset" [general] (served [used 3 alice CardUsedBefore])
    let spent = CardUsed alice (now - 2000) False
        old = OwnCard (tok 4) "old" CardOneUse (now - 3000) (now - 1000) spent (CardTerms True [])
    c <- assertEq "nor an expired one" [general] (served [old])
    let seven = map live [10 .. 16]
        six = take 6 seven
        two = [used 1 alice CardUsed, used 2 alice CardUsed]
    d <- assertEq "never more than eight: live first, then the newest used"
        (general : map tok [10 .. 16], general : map tok ([10 .. 15] ++ [2]))
        (served (two ++ seven), served (two ++ six))
    pure (and [a, b, c, d])

tok :: Int -> ByteString
tok n = BS.pack (fromIntegral n : replicate 15 0x33)

------------------------------------------------------------------------
-- A real owner and requesters over TCP

data Party = Party
    { pState :: !AppState
    , pKey   :: !IdentityKey
    , pFp    :: !Fingerprint
    , pPath  :: !FilePath
    }

passphraseOf :: String -> ByteString
passphraseOf name = strToBS ("card once test passphrase " ++ name)

party :: String -> IO Party
party name = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "card-once"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (passphraseOf name)
    store <- createIdentityStore path pw ik >>= orDie
    writeIORef (cfgIdentityStore (asConfig st)) (Just store)
    Just fp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    pure (Party st ik fp path)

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

newCard :: Party -> CardKind -> IO OwnCard
newCard p kind = do
    store <- storeOf p
    now <- currentCardMinute
    -- Ticked "Ask me first": these cases are about the question.
    identityStoreNewCardWith store now (NewCard "label" kind 14) (CardTerms True []) >>= orDie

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

-- | The session id of the request @who@ made.
requestOf :: Party -> Party -> IO SessionId
requestOf bob who = do
    reqs <- Map.toList <$> readIORef (cfgRequests (asConfig (pState bob)))
    case [ sid | (sid, r) <- reqs, prX25519 r == ikX25519Public (pKey who) ] of
        (sid : _) -> pure sid
        [] -> ioError (userError "no request of that requester")

requestCount :: Party -> IO Int
requestCount p = Map.size <$> readIORef (cfgRequests (asConfig (pState p)))

rowOf :: Party -> Party -> IO (Maybe StoredContact)
rowOf p who = lookupContact (pFp who) <$> (identityStoreContacts =<< storeOf p)

stateOf :: Party -> ByteString -> IO (Maybe CardState)
stateOf p token = do
    cards <- identityStoreCards =<< storeOf p
    pure (lookup token [ (ocToken c, ocState c) | c <- cards ])

usedBy :: Maybe CardState -> Maybe (Fingerprint, Bool)
usedBy (Just (CardUsed by _ again)) = Just (by, again)
usedBy _ = Nothing

sessionsOffline :: Party -> IO Bool
sessionsOffline p = do
    infos <- Map.elems <$> readIORef (cfgSessions (asConfig (pState p)))
    offline <- mapM (fmap (== Offline) . readIORef . siStatus) infos
    pure (not (null offline) && and offline)

-- | Lose what the owner sends from now on: stop reading, but stay connected
-- (a request whose peer left is gone).  The session is waited for first, one
-- registered later would read the notice after all.
stopReading :: Party -> IO ()
stopReading p = do
    reading <- waitUntil patience (any (isJust . siRecvTid) . Map.elems
        <$> readIORef (cfgSessions (asConfig (pState p))))
    unless reading $ ioError (userError "the requester has no session")
    infos <- Map.elems <$> readIORef (cfgSessions (asConfig (pState p)))
    mapM_ (mapM_ killThread . siRecvTid) infos

-- | A generous limit for an event: the computer may be loaded.
patience :: Int
patience = 60000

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

-- | Two wait on one card; accepting either one, in one write, ends the card.
testOrder :: Int -> String -> Bool -> IO Bool
testOrder port which firstWins = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    carol <- party ("carol-" ++ show port)
    once <- newCard bob CardOneUse
    both <- (&&) <$> dial alice bob (ocToken once) port "New request:"
                 <*> dial carol bob (ocToken once) port "New request:"
    let (winner, loser) = if firstWins then (alice, carol) else (carol, alice)
    sid <- requestOf bob winner
    answer <- acceptRequest (asConfig (pState bob)) sid
    closed <- waitUntil patience (sessionsOffline loser)
    left <- requestCount bob
    state <- usedBy <$> stateOf bob (ocToken once)
    rows <- (,) <$> (fmap scState <$> rowOf bob winner) <*> (fmap scState <$> rowOf bob loser)
    a <- assertEq (which ++ " of two accepted: contact and card in one; the other closed and noted")
        (True, True, True, 0, Just (pFp winner, True), (Just ContactAccepted, Nothing))
        (both, either (const False) (const True) answer, closed, left, state, rows)
    dave <- party ("dave-" ++ show port)
    erin <- party ("erin-" ++ show port)
    again <- dial dave bob (ocToken once) port "without a contact's knock"
    unknown <- dial erin bob (BS.replicate 16 77) port "without a contact's knock"
    none <- requestCount bob
    b <- assertEq "a used card is refused exactly like an unknown token" (True, True, 0)
        (again, unknown, none)
    pure (a && b)

-- | The notice is lost and the owner restarts; the requester sends again,
-- gets no answer to the card knock and gets through with the pair knock.
testLostNotice :: Int -> IO Bool
testLostNotice port = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    carol <- party ("carol-" ++ show port)
    once <- newCard bob CardOneUse
    asked <- dial alice bob (ocToken once) port "New request:"
    stopReading alice
    _ <- acceptRequest (asConfig (pState bob)) =<< requestOf bob alice
    dropSessions alice
    dropSessions bob
    restarted <- reopen bob port
    served <- map lcToken <$> (identityStoreServedCards =<< storeOf bob)
    before <- (,) <$> (fmap scState <$> rowOf alice bob) <*> (fmap scCapability <$> rowOf bob alice)
    a <- assertEq "accepted, the notice lost: theirs pending, ours unconfirmed, the card still served"
        (True, (Just ContactPending, Just BS.empty), [ocToken once]) (asked && restarted, before, served)
    stranger <- dial carol bob (ocToken once) port "without a contact's knock"
    writeIORef (asStatusMsg (pState bob)) ""
    connectToContact (pState alice) (pFp bob)
    promoted <- waitUntil patience ((== Just ContactAccepted) . fmap scState <$> rowOf alice bob)
    confirmed <- waitUntil patience (maybe False (not . BS.null . scCapability) <$> rowOf bob alice)
    after <- map lcToken <$> (identityStoreServedCards =<< storeOf bob)
    b <- assertEq "sent again: the pair knock gets through; a stranger's card knock does not"
        (True, True, True) (stranger, promoted, confirmed)
    c <- assertEq "confirmed: the card is served no more" [] after
    dropSessions alice
    pure (and [a, b, c])

-- | The owner's store as a new run reads it from disk.
reopen :: Party -> Int -> IO Bool
reopen bob port = do
    old <- storeOf bob
    identityStoreRelease old
    pw <- fromByteString (passphraseOf ("owner-" ++ show port))
    new <- unlockIdentityStore (pPath bob) pw >>= orDie
    writeIORef (cfgIdentityStore (asConfig (pState bob))) (Just new)
    pure True

testFailedWrite :: Int -> IO Bool
testFailedWrite port = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    once <- newCard bob CardOneUse
    asked <- dial alice bob (ocToken once) port "New request:"
    good <- storeOf bob
    onDisk <- BS.readFile (pPath bob)
    let failing = identityStoreWithSteps realSteps { stepRename = \_ _ -> ioError (userError "no rename") } good
        ref = cfgIdentityStore (asConfig (pState bob))
    writeIORef ref (Just failing)
    answer <- acceptRequest (asConfig (pState bob)) =<< requestOf bob alice
    state <- stateOf bob (ocToken once)
    row <- fmap scState <$> rowOf bob alice
    file <- BS.readFile (pPath bob)
    writeIORef ref (Just good)
    assertEq "a failed write: no contact, the card live, the file as it was"
        (True, True, Just CardLive, Nothing, True)
        (asked, either (const True) (const False) answer, state, row, file == onDisk)

-- | A card cancelled or deleted while the request waited: not accepted.
testDeadAtAccept :: Int -> IO Bool
testDeadAtAccept port = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    carol <- party ("carol-" ++ show port)
    cancelled <- newCard bob CardOneUse
    deleted <- newCard bob CardOneUse
    asked <- (&&) <$> dial alice bob (ocToken cancelled) port "New request:"
                  <*> dial carol bob (ocToken deleted) port "New request:"
    store <- storeOf bob
    identityStoreCancelCard store (ocToken cancelled) >>= orDie
    identityStoreDeleteCard store (ocToken deleted) >>= orDie
    let answer who = do
            r <- acceptRequest (asConfig (pState bob)) =<< requestOf bob who
            row <- rowOf bob who
            pure (either ("not accepted" `isInfixOf`) (const False) r, row == Nothing)
    a <- answer alice
    c <- answer carol
    left <- requestCount bob
    state <- stateOf bob (ocToken cancelled)
    assertEq "cancelled or deleted since: refused, no contact, the request closed"
        (True, (True, True), (True, True), 0, Just CardCancelled) (asked, a, c, left, state)

-- | Reusable and general cards are never used up; declining and blocking
-- use nothing.
testNothingElseUses :: Int -> IO Bool
testNothingElseUses port = withOwner port $ \bob -> do
    [alice, carol, dave, erin] <- mapM (\n -> party (n ++ "-" ++ show port)) ["alice", "carol", "dave", "erin"]
    club <- newCard bob CardReusable
    once <- newCard bob CardOneUse
    store <- storeOf bob
    let general = BS.replicate 16 9
    identityStoreSetCardToken store general >>= orDie
    _ <- issueCardDates store general 14 >>= either (ioError . userError) pure
    let cfg = asConfig (pState bob)
        ask who token = dial who bob token port "New request:"
        answer how who = (how cfg =<< requestOf bob who) >>= either (ioError . userError) (const (pure ()))
    a1 <- ask alice (ocToken once)
    answer ignoreRequest alice
    a2 <- ask carol (ocToken once)
    answer blockRequest carol
    a3 <- ask alice (ocToken club)
    a4 <- ask dave general
    a5 <- ask erin (ocToken club)
    answer acceptRequest alice
    answer acceptRequest dave
    waiting <- requestCount bob
    states <- mapM (stateOf bob . ocToken) [once, club]
    token <- identityStoreCardToken =<< storeOf bob
    assertEq "declined, blocked, reusable, general: no card used; the reusable's other request stays"
        (True, [Just CardLive, Just CardLive], general, 1)
        (and [a1, a2, a3, a4, a5], states, token, waiting)

-- | After a reset the used card answers for nobody, although the contact
-- that used it is still unconfirmed.
testReset :: Int -> IO Bool
testReset port = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    once <- newCard bob CardOneUse
    asked <- dial alice bob (ocToken once) port "New request:"
    stopReading alice
    _ <- acceptRequest (asConfig (pState bob)) =<< requestOf bob alice
    dropSessions alice
    let cfg = asConfig (pState bob)
    parksBefore <- map fst <$> cardParks cfg (ikX25519Public (pKey bob))
    fresh <- generateIdentityKey (BS.pack [3 .. 34]) (BS.pack [35 .. 66])
    store <- storeOf bob
    store' <- identityStoreReplaceIdentity store fresh >>= orDie
    writeIORef (cfgIdentityStore cfg) (Just store')
    parks <- map fst <$> cardParks cfg (ikX25519Public fresh)
    served <- identityStoreServedCards store'
    awaited <- identityStoreAwaitedContact store' (ocToken once)
    row <- fmap scCapability <$> rowOf bob alice
    assertEq "before the reset a slot; after it none, the contact still unconfirmed"
        (True, [ocToken once], [], [], True, Just BS.empty)
        (asked, parksBefore, parks, map lcToken served, awaited == Nothing, row)

-- | A full list drops its oldest ended record, but not a used card that
-- still awaits its contact.
testRecordLimit :: Int -> IO Bool
testRecordLimit port = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    once <- newCard bob CardOneUse
    asked <- dial alice bob (ocToken once) port "New request:"
    stopReading alice
    _ <- acceptRequest (asConfig (pState bob)) =<< requestOf bob alice
    dropSessions alice
    store <- storeOf bob
    let endedOne = do
            c <- newCard bob CardReusable
            identityStoreCancelCard store (ocToken c) >>= orDie
            pure (ocToken c)
    oldestEnded <- endedOne
    replicateM_ (maxCardRecords - 2) (void endedOne)
    full <- length <$> identityStoreCards store
    _ <- newCard bob CardReusable
    kept <- map ocToken <$> identityStoreCards store
    assertEq "the waiting used card stays; the oldest ended one goes"
        (True, maxCardRecords, True, False, maxCardRecords)
        (asked, full, ocToken once `elem` kept, oldestEnded `elem` kept, length kept)

-- | A request registered just after its card was used: the step the listener
-- takes then closes and notes it.  (A handshake that races the acceptance
-- cannot be timed from outside, so the request is put in by hand.)
testLateRegistration :: Int -> IO Bool
testLateRegistration port = withOwner port $ \bob -> do
    alice <- party ("alice-" ++ show port)
    once <- newCard bob CardOneUse
    let cfg = asConfig (pState bob)
    asked <- dial alice bob (ocToken once) port "New request:"
    _ <- acceptRequest cfg =<< requestOf bob alice
    before <- usedBy <$> stateOf bob (ocToken once)
    offer cfg (Just (LiveCard (ocToken once) (Just CardOneUse)))
    spent <- closeSpentRequests cfg (Just (LiveCard (ocToken once) (Just CardOneUse)))
    left <- requestCount bob
    after <- usedBy <$> stateOf bob (ocToken once)
    assertEq "closed, nothing waits, and the card notes that somebody else tried"
        (True, Just (pFp alice, False), True, 0, Just (pFp alice, True))
        (asked, before, spent, left, after)

-- | A request that came with @card@, as a finished handshake registers it.
offer :: AppConfig -> Maybe LiveCard -> IO ()
offer cfg card = do
    ik <- genIdentity
    (near, _) <- newLoopbackPair "offer-late"
    session <- maybe (ioError (userError "no session")) pure
        =<< initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 9)
    void $ addRequestSession cfg (AnyTransport near) session "peer" $ \si -> PendingRequest
        { prX25519 = ikX25519Public ik, prEd25519 = ikEd25519Public ik, prAddress = "192.0.2.1"
        , prSince = 0, prByCard = True, prByNearby = False, prCard = card, prClaimedName = Nothing
        , prSession = si }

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
