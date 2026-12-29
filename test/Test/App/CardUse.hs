-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the readers of the live cards: the list itself, the knock
-- scan, the replay cache, the limits on waiting requests and the listener.
module Test.App.CardUse (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, catch, finally, try)
import Control.Monad (replicateM)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import Numeric (showHex)

import Test.TUI.Sim.Util (addTestContact, mkTestState)
import Test.Util (assertEq, withLoopback)
import UmbraVox.App.CardUse
import UmbraVox.App.KnockKeys (knockPolicyForStop)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (CardDates(..), contactCardURI, currentCardMinute, signContactCard)
import UmbraVox.Identity.CardLease (issueCardDates)
import UmbraVox.Identity.Cards
import UmbraVox.Identity.LiveCards
import UmbraVox.Identity.Pin (InvEndpoint(..), fingerprintFromBytes)
import UmbraVox.Identity.Store
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..))
import UmbraVox.Protocol.Handshake (KnockPolicy(..))
import UmbraVox.Protocol.Knock
import UmbraVox.TUI.Actions.Session (addRequestSession)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNewConnDlg)
import UmbraVox.TUI.RuntimeNetwork (acceptLoopTUI)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "App.CardUse"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testLiveList
        , testScanCount
        , testReplayBuckets
        , testLimits
        , testStoreCards
        , withLoopback testListener
        ]
    pure (and results)

day :: Word32
day = 24 * 60

tok :: Int -> ByteString
tok n = BS.pack (fromIntegral n : replicate 15 0x22)

card :: Int -> Word32 -> Word32 -> CardState -> OwnCard
card n made expires state =
    OwnCard (tok n) ("c" ++ show n) CardReusable made expires state (CardTerms True [])

live :: Int -> Word32 -> OwnCard
live n made = card n made (made + 14 * day) CardLive

-- | The list: who is live, which stay under the cap, a clock set back.
testLiveList :: IO Bool
testLiveList = do
    let now = 1000000
        general = BS.replicate 16 1
        tokens = map lcToken . liveCardsAt now general
        ended =
            [ card 1 (now - day) (now + day) CardCancelled
            , card 2 (now - 3 * day) (now - day) CardLive        -- expired
            , card 3 (now + 100 * day) (now + 101 * day) CardLive -- too far ahead
            ] ++ [ card 5 (now - day) (now + day) (state who 1 False)
                 | Just who <- [fingerprintFromBytes (BS.replicate 32 7)]
                 , state <- [CardUsed, CardUsedBefore] ]
        many = [ live n (now - 100 + fromIntegral n) | n <- [10 .. 23] ]
        -- Made while the clock was a month ahead of now.
        ahead = live 30 (now + 30 * day)
    a <- assertEq "cancelled, used, expired and far-future cards are not live; the general card is first"
        ([general, tok 4], [general]) (tokens (live 4 now : ended), tokens ended)
    b <- assertEq "more than seven unexpired: the general card and the seven made last"
        (general : map tok [17 .. 23]) (tokens many)
    c <- assertEq "without a general card still seven personal ones"
        (map tok [17 .. 23]) (map lcToken (liveCardsAt now BS.empty many))
    d <- assertEq "a card a little ahead of the clock is live (set back within a card's lifetime)"
        [general, tok 30] (tokens [ahead])
    e <- assertEq "a live card is shown without its token" "LiveCard Nothing"
        (show (LiveCard general Nothing))
    pure (a && b && c && d && e)

-- | Eight card keys are derived and eight card comparisons made, whatever
-- the number of cards; a match names its card.
testScanCount :: IO Bool
testScanCount = do
    ik <- genIdentity
    let x = ikX25519Public ik
        cards n = [ LiveCard (tok i) (Just CardReusable) | i <- [1 .. n] ]
    lengths <- mapM (fmap length . cardScanTokens . cards) [0, 1, 8]
    a <- assertEq "always eight tokens to derive" [8, 8, 8] lengths
    minute <- currentMinute
    let e = BS.replicate 32 5
        knockOf t = do
            Just k <- cardKnockKey t x
            KnockMsg minute e <$> knockMac k BS.empty x minute e
    counts <- mapM (\n -> do
        entries <- cardScanEntries x (cards n)
        m <- knockOf (tok (max 1 n))
        (hit, made) <- scanKnockCounted entries x m
        pure (length entries, made, hit >>= entryCard)) [0, 1, 8]
    b <- assertEq "0, 1 and 8 cards: eight comparisons; the hit (the last card too) names its card"
        [ (0, 8, Nothing), (1, 8, Just (CardName (tok 1))), (8, 8, Just (CardName (tok 8))) ] counts
    c <- assertEq "a card's name is not shown" "CardName" (show (CardName (tok 1)))
    pure (a && b && c)

testReplayBuckets :: IO Bool
testReplayBuckets = do
    cache <- newReplayCache
    let e i = BS.pack [fromIntegral (i `div` 256), fromIntegral (i `mod` 256 :: Int)]
    filled <- mapM (replayFreshFor cache (tok 1) 100 100 . e) [1 .. replayCacheMax]
    full <- replayFreshFor cache (tok 1) 100 100 (BS.pack [200, 200, 200])
    other <- replayFreshFor cache (tok 2) 100 100 (BS.pack [200, 200, 200])
    plain <- replayFresh cache 100 100 (BS.pack [200, 200, 200])
    again <- replayFreshFor cache (tok 2) 100 100 (BS.pack [200, 200, 200])
    assertEq "a full card bucket refuses its own card only; a replay is still refused"
        (True, False, True, True, False) (and filled, full, other, plain, again)

-- | Offer a request that came with @c@, as a finished handshake does.
offer :: AppConfig -> Maybe LiveCard -> IO Bool
offer cfg c = do
    ik <- genIdentity
    (near, _) <- newLoopbackPair "offer-card"
    session <- maybe (ioError (userError "no session")) pure
        =<< initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 9)
    r <- try (addRequestSession cfg (AnyTransport near) session "peer" $ \si -> PendingRequest
        { prX25519 = ikX25519Public ik, prEd25519 = ikEd25519Public ik, prAddress = "192.0.2.1"
        , prSince = 0, prByCard = True, prByNearby = False, prCard = c, prClaimedName = Nothing
        , prSession = si })
    pure (either (\(_ :: SomeException) -> False) (const True) r)

testLimits :: IO Bool
testLimits = do
    st <- mkTestState
    let cfg = asConfig st
        general = Just (LiveCard (tok 1) Nothing)
        oneUse = Just (LiveCard (tok 2) (Just CardOneUse))
        club = Just (LiveCard (tok 3) (Just CardReusable))
        other = Just (LiveCard (tok 4) (Just CardReusable))
        taken n c = length . filter id <$> replicateM n (offer cfg c)
    g <- taken 10 general
    o <- taken 4 oneUse
    k <- taken 4 club
    rest <- taken 6 other
    waiting <- Map.size <$> readIORef (cfgRequests cfg)
    assertEq "8 per card, 2 for a one-use card, 16 in all" (8, 2, 4, 2, 16) (g, o, k, rest, waiting)

-- | The unlocked store's cards: cancel, delete, expiry and the clock.
testStoreCards :: IO Bool
testStoreCards = do
    st <- mkTestState
    ik <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    _ <- addTestContact st other
    let cfg = asConfig st
    Just store <- readIORef (cfgIdentityStore cfg)
    now <- currentCardMinute
    keep <- newCard store now CardReusable
    gone <- newCard store now CardOneUse
    dropped <- newCard store now CardReusable
    _ <- newCard store (now - 40 * day) CardReusable
    _ <- newCard store (now + 200 * day) CardReusable
    let names = map lcToken <$> liveCardsNow cfg
    all3 <- names
    _ <- identityStoreCancelCard store (ocToken gone) >>= either (ioError . userError . show) pure
    _ <- identityStoreDeleteCard store (ocToken dropped) >>= either (ioError . userError . show) pure
    one <- names
    a <- assertEq "expired and future-dated cards are not live; cancel and delete take effect at once"
        (map ocToken [keep, gone, dropped], [ocToken keep]) (all3, one)
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    entries <- knockPolicyForStop cfg ik Twilight >>= kpEntries
    b <- assertEq "the knock entries of the policy are the live cards'"
        [Just (CardName (ocToken keep))] [ entryCard e | e <- entries, isCardEntry e ]
    parks <- map fst <$> cardParks cfg (ikX25519Public ik)
    writeIORef (cfgRequestPolicy cfg) RequestsNone
    none <- cardParks cfg (ikX25519Public ik)
    c <- assertEq "one relay slot per live card; none unless requests are set to card"
        ([ocToken keep], 0) (parks, length none)
    pure (a && b && c)

newCard :: IdentityStore -> Word32 -> CardKind -> IO OwnCard
newCard store now kind =
    -- Ticked "Ask me first": its knock is a request.
    identityStoreNewCardWith store now (NewCard "label" kind 14) (CardTerms True [])
        >>= either (ioError . userError . show) pure

port :: Int
port = 19478

-- | Over the real listener: a personal card's knock is a request that names
-- the card; a one-use card takes two; a cancelled and an unknown token are
-- refused alike.
testListener :: IO Bool
testListener = do
    bob <- mkTestState
    bobIk <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig bob)) (Just bobIk)
    _ <- addTestContact bob other
    let cfg = asConfig bob
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    Just store <- readIORef (cfgIdentityStore cfg)
    now <- currentCardMinute
    once <- newCard store now CardOneUse
    dead <- newCard store now CardReusable
    _ <- identityStoreCancelCard store (ocToken dead) >>= either (ioError . userError . show) pure
    _ <- issueCardDates store (BS.replicate 16 3) 14 >>= either (ioError . userError) pure
    tid <- forkIO (acceptLoopTUI bob bobIk port)
    let stop = do
            modifyIORef' (cfgRequests cfg) (const Map.empty)
            killThread tid `catch` (\(_ :: SomeException) -> pure ())
    (`finally` stop) $ do
        waitListening port 5000
        let dial token needle = do
                alice <- mkTestState
                ik <- genIdentity
                someone <- genIdentity
                writeIORef (cfgIdentity (asConfig alice)) (Just ik)
                _ <- addTestContact alice someone
                uri <- cardLink bobIk token
                writeIORef (asStatusMsg bob) ""
                writeIORef (asDialogMode alice) (Just DlgNewConn)
                handleNewConnDlg alice (KeyChar '2')
                feedPrompt alice uri
                waitStatus bob needle 5000
        first <- dial (ocToken once) "New request:"
        reqs <- Map.elems <$> readIORef (cfgRequests cfg)
        a <- assertEq "a personal card's knock is a request that names the card"
            (True, [Just (ocToken once, Just CardOneUse)])
            (first, map (fmap (\c -> (lcToken c, lcKind c)) . prCard) reqs)
        second <- dial (ocToken once) "New request:"
        third <- dial (ocToken once) "(too many pending)"
        b <- assertEq "a one-use card takes two waiting requests, not a third" (True, True, 2)
            . (,,) second third . Map.size =<< readIORef (cfgRequests cfg)
        cancelled <- dial (ocToken dead) "without a contact's knock"
        unknown <- dial (BS.replicate 16 77) "without a contact's knock"
        c <- assertEq "a cancelled card is refused exactly like an unknown token" (True, True)
            (cancelled, unknown)
        pure (a && b && c)

cardLink :: IdentityKey -> ByteString -> IO String
cardLink ik token = do
    sec <- toByteString (ikEd25519Secret ik)
    now <- currentCardMinute
    mCard <- signContactCard sec (ikX25519Public ik) token (CardDates now (now + 1440)) Nothing
        [InvEndpoint "127.0.0.1" (fromIntegral port)]
    maybe (ioError (userError "no card link")) pure (mCard >>= contactCardURI)

waitStatus :: AppState -> String -> Int -> IO Bool
waitStatus st needle ms = do
    s <- readIORef (asStatusMsg st)
    if needle `isInfixOf` s then pure True
        else if ms <= 0 then putStrLn ("  status: " ++ s) >> pure False
        else threadDelay 20000 >> waitStatus st needle (ms - 20)

feedPrompt :: AppState -> String -> IO ()
feedPrompt st chars = do
    mapM_ (\c -> handleDialog st (KeyChar c)) chars
    handleDialog st KeyEnter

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
