-- SPDX-License-Identifier: Apache-2.0
-- | Find Nearby and requests from nearby users (A8, D22-23/39/40).  The
-- announcements are put into the found list by hand (no multicast here);
-- requests cross a real loopback listener (allow_loopback).
module Test.TUI.Nearby (runTests) where

import Control.Concurrent (killThread, threadDelay)
import Control.Concurrent.MVar (newMVar, readMVar)
import Control.Exception (SomeException, displayException, finally, try)
import Control.Monad (forM, forM_, replicateM, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)

import Test.TUI.Contacts hiding (runTests)
import Test.Util (assertEq, withLoopback)
import UmbraVox.App.Nearby
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.App.Startup (acceptPersistentContact)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..))
import UmbraVox.Network.Listener (closeListener)
import UmbraVox.Network.MDNS (MDNSPeer(..), buildAnnouncement, newNearbyIdent, updatePeerList)
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Identity.CardLease (identityStoreLiveCardToken)
import UmbraVox.Identity.Pin (Fingerprint, identityFingerprint)
import UmbraVox.Protocol.Handshake
    (KnockTarget(..), NearbyGate(..), handshakeInitiatorNearby, handshakeInitiatorTo)
import UmbraVox.Protocol.Knock (KnockState(..), currentMinute, replayFresh, replaySize)
import UmbraVox.TUI.ContactCard (contactCardURIFor)
import UmbraVox.TUI.Requests (acceptRequest, closeAllRequests)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeNetwork (cardReachInputs, startListenerIfNeeded)
import UmbraVox.TUI.RuntimeRelay (cardParkInputs)
import UmbraVox.TUI.RuntimeReach (setRequestPolicy)
import UmbraVox.TUI.RuntimeSettings (restartMDNS, stopMDNSManager, toggleMDNSSetting)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[nearby] Find Nearby and requests from nearby users"
    and <$> sequence
        [ testAnnouncement, testSources, testRefusedWhenOff, testRequestAndAccept, testBlocked
        , testRate, testOffEnds, testSettingRules, testGivenReported, testScreen, testForeignSource
        , testRoomForContacts, testConcurrentRoom, testTwoAddresses, testRequestsOnly ]

-- Peers -------------------------------------------------------------------

identityOf :: Peer -> IO IdentityKey
identityOf p = readIORef (cfgIdentity (asConfig (pSt p))) >>= maybe (ioError (userError "no identity")) pure

lanOn :: Peer -> IO ()
lanOn p = do
    writeIORef (cfgWantLAN (asConfig (pSt p))) True
    writeIORef (cfgMDNSEnabled (asConfig (pSt p))) True

-- | Bob listening on @port@ with requests from nearby users on; runs @act@
-- with the announced ID.
withBob :: String -> Int -> (Peer -> BS.ByteString -> IO Bool) -> IO Bool
withBob name port act = do
    bob <- mkPeer name
    let cfg = asConfig (pSt bob)
    lanOn bob
    Right () <- startNearbyRequests cfg
    writeIORef (cfgListenPort cfg) port
    ident <- newNearbyIdent
    writeIORef (ksNearbyId (cfgKnock cfg)) (Just ident)
    ik <- identityOf bob
    _ <- startListenerIfNeeded (pSt bob) ik port "test"
    threadDelay 100000
    act bob ident `finally` do
        _ <- closeAllRequests cfg
        cleanup bob
        closeListener cfg

cleanup :: Peer -> IO ()
cleanup p = do
    sessions <- readIORef (cfgSessions (asConfig (pSt p)))
    mapM_ (\si -> do
        maybe (pure ()) killThread (siRecvTid si)
        maybe (pure ()) anyClose (siTransport si)) (Map.elems sessions)

-- | Alice with @ident@ at loopback @port@ in her found list.
finder :: String -> Int -> BS.ByteString -> IO Peer
finder name port ident = do
    alice <- mkPeer name
    lanOn alice
    now <- floor <$> getPOSIXTime
    writeIORef (cfgMDNSPeers (asConfig (pSt alice)))
        [MDNSPeer ident (Just "EVIL-LABEL [ Accept ]") "127.0.0.1" port now]
    pure alice

-- | One raw nearby request; the failure text, or "answered".
knockAt :: Int -> BS.ByteString -> IO String
knockAt port ident = do
    (ik, _) <- mkIdentity
    t <- TCP.connect "127.0.0.1" port
    r <- try (handshakeInitiatorNearby (AnyTransport t) ik ident (\_ -> pure True))
    TCP.close t
    pure (either (\(e :: SomeException) -> displayException e) (const "answered") r)

silent :: String -> Bool
silent = isInfixOf "closed before the responder's reply"

waitUntil :: IO Bool -> IO Bool
waitUntil = go (500 :: Int)
  where
    go n c = do
        ok <- c
        if ok || n <= 0 then pure ok else threadDelay 10000 >> go (n - 1) c

requestsAt :: Peer -> IO [PendingRequest]
requestsAt p = Map.elems <$> readIORef (cfgRequests (asConfig (pSt p)))

sendFrom :: Peer -> IO ()
sendFrom alice = do
    runRuntimeCommand (pSt alice) CmdFindNearby
    _ <- press (pSt alice) "View 1"
    _ <- press (pSt alice) "Send Request"
    pure ()

fingerprintOf :: IdentityKey -> IO Fingerprint
fingerprintOf ik = identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    >>= maybe (ioError (userError "no fingerprint")) pure

-- Tests ---------------------------------------------------------------------

-- | D22-39: a new random ID at each start, and nothing of the identity in
-- the announcement.
testAnnouncement :: IO Bool
testAnnouncement = do
    me <- mkPeer "nearby-announce"
    let cfg = asConfig (pSt me)
    ik <- identityOf me
    ids <- forM [1 :: Int, 2] $ \_ -> do
        restartMDNS (pSt me)
        ident <- readIORef (ksNearbyId (cfgKnock cfg))
        stopMDNSManager (pSt me)
        pure ident
    gone <- readIORef (ksNearbyId (cfgKnock cfg))
    let packets = [ buildAnnouncement 7853 i | Just i <- ids ]
        keys = [ikX25519Public ik, ikEd25519Public ik]
        hexOf = C8.pack . concatMap hex . BS.unpack
        hex w = [digit (fromIntegral w `div` 16), digit (fromIntegral w `mod` 16)]
        digit n = "0123456789abcdef" !! n
    a <- assertEq "two starts, two different IDs, none once stopped" (2, True, True)
        (length packets, take 1 ids /= drop 1 ids, gone == Nothing)
    b <- assertEq "no identity key in the announcement, raw or as hex" False
        (or [ n `BS.isInfixOf` p | p <- packets, k <- keys, n <- [k, hexOf (BS.take 8 k)] ])
    pure (a && b)

testSources :: IO Bool
testSources = do
    let v4 h = "tcp:" ++ h ++ ":7853"
        v6 gs = "tcp:[" ++ gs ++ "]:7853"
        yes = map v4 ["10.1.2.3", "172.16.0.1", "172.31.255.254", "192.168.0.9", "169.254.4.4"]
            ++ map v6 [ "0000:0000:0000:0000:0000:ffff:c0a8:0101", "fe80:0000:0000:0000:0000:0000:0000:0001"
                      , "fd12:0000:0000:0000:0000:0000:0000:0001" ]
        no = map v4 ["8.8.8.8", "172.32.0.1", "172.15.0.1", "100.64.0.1", "192.169.1.1", "127.0.0.1"
                    , "10.evil.example", "0.0.0.0"]
            ++ map v6 [ "0000:0000:0000:0000:0000:0000:0000:0001", "2001:0db8:0000:0000:0000:0000:0000:0001"
                      , "0000:0000:0000:0000:0000:ffff:0808:0808" ] ++ ["", "fd.example"]
    a <- assertEq "local network sources" [] (filter (not . localNetworkSource False) yes)
    b <- assertEq "no other source" [] (filter (localNetworkSource False) no)
    pure (a && b)

-- | Without the user's switch a nearby knock gets not one byte, with
-- requests set to card too; the switch leaves the setting alone and ends
-- after ten minutes.
testRefusedWhenOff :: IO Bool
testRefusedWhenOff = withBob "nearby-off" 19611 $ \bob ident -> do
    let cfg = asConfig (pSt bob)
    wrong <- newNearbyIdent
    old <- knockAt 19611 wrong
    stopNearbyRequests cfg
    offs <- forM [RequestsNone, RequestsCard] $ \p -> do
        writeIORef (cfgRequestPolicy cfg) p
        knockAt 19611 ident
    Right () <- startNearbyRequests cfg
    writeIORef (cfgMDNSEnabled cfg) False
    noLan <- knockAt 19611 ident
    writeIORef (cfgMDNSEnabled cfg) True
    writeIORef (cfgOffline cfg) True
    offline <- knockAt 19611 ident
    writeIORef (cfgOffline cfg) False
    public <- nearbyGate cfg "tcp:8.8.8.8:1"
    a <- assertEq "another ID, the switch off, Find Nearby off, offline, a public source: silence"
        (True, True) (all silent (old : noLan : offline : offs), maybe True (const False) public)
    left <- nearbyRemaining cfg
    writeIORef (ksNearbyUntil (cfgKnock cfg)) 1
    expired <- knockAt 19611 ident
    kept <- readIORef (cfgRequestPolicy cfg)
    b <- assertEq "ten minutes, then silence; the request setting untouched" (True, True, RequestsCard)
        (left > nearbyWindowSeconds - 30 && left <= nearbyWindowSeconds, silent expired, kept)
    pure (a && b)

testRequestAndAccept :: IO Bool
testRequestAndAccept = withBob "nearby-bob" 19612 $ \bob ident -> do
    alice <- finder "nearby-alice" 19612 ident
    (`finally` cleanup alice) $ do
        sendFrom alice
        arrived <- waitUntil ((== 1) . length <$> requestsAt bob)
        reqs <- requestsAt bob
        before <- contactsOf bob
        a <- assertEq "a request, marked nearby, not a contact" (True, [(True, False)], 0)
            (arrived, map (\r -> (prByNearby r, prByCard r)) reqs, length before)
        sent <- waitUntil (any ((== ContactPending) . scState) <$> contactsOf alice)
        sids <- Map.keys <$> readIORef (cfgRequests (asConfig (pSt bob)))
        mapM_ (acceptRequest (asConfig (pSt bob))) sids
        both <- waitUntil $ do
            x <- contactsOf alice
            y <- contactsOf bob
            pure (map scState x == [ContactAccepted] && map scState y == [ContactAccepted])
        verified <- map scVerified <$> contactsOf bob
        b <- assertEq "pending until accepted; then contacts on both sides, unverified" (True, True, [False])
            (sent, both, verified)
        pure (a && b)

-- | A blocked identity: refused by the receiver; a blocked receiver is not
-- told who we are.
testBlocked :: IO Bool
testBlocked = withBob "nearby-blk-bob" 19613 $ \bob ident -> do
    alice <- finder "nearby-blk-alice" 19613 ident
    block bob =<< identityOf alice
    sendFrom alice
    refused <- waitUntil (("Request failed" `isInfixOf`) <$> status (pSt alice))
    n1 <- length <$> requestsAt bob
    carol <- finder "nearby-blk-carol" 19613 ident
    block carol =<< identityOf bob
    sendFrom carol
    refused2 <- waitUntil (("Request failed" `isInfixOf`) <$> status (pSt carol))
    n2 <- length <$> requestsAt bob
    stored <- length <$> contactsOf carol
    assertEq "no request either way, nothing stored for a blocked one" (True, 0, True, 0, 0)
        (refused, n1, refused2, n2, stored)

testRate :: IO Bool
testRate = withBob "nearby-rate" 19614 $ \bob _ -> do
    let cfg = asConfig (pSt bob)
        -- Each handshake ends before the next: its place is given back.
        admit host = nearbyGate cfg host >>= maybe (pure False) ngAdmit
            >>= \ok -> ok <$ when ok (releaseNearby cfg)
    one <- replicateM (nearbyPerSource + 1) (admit "tcp:192.168.1.2:1")
    others <- forM [1 .. nearbyPerWindow] $ \i -> admit ("tcp:10.0.0." ++ show i ++ ":1")
    a <- assertEq "per source" (replicate nearbyPerSource True ++ [False]) one
    b <- assertEq "in all" (nearbyPerWindow - nearbyPerSource) (length (filter id others))
    pure (a && b)

-- | Turning Find Nearby off closes waiting nearby requests at once and
-- ends the switch; on again does not bring it back.
testOffEnds :: IO Bool
testOffEnds = withBob "nearby-end-bob" 19615 $ \bob ident -> do
    alice <- finder "nearby-end-alice" 19615 ident
    (`finally` cleanup alice) $ do
        sendFrom alice
        came <- waitUntil ((== 1) . length <$> requestsAt bob)
        let cfg = asConfig (pSt bob)
        _ <- setRequestPolicy (pSt bob) RequestsCard
        _ <- setRequestPolicy (pSt bob) RequestsNone
        stayed <- length <$> requestsAt bob
        toggleMDNSSetting (pSt bob)
        left <- length <$> requestsAt bob
        off <- nearbyRemaining cfg
        said <- status (pSt bob)
        toggleMDNSSetting (pSt bob)
        again <- nearbyRemaining cfg
        stopMDNSManager (pSt bob)
        assertEq "a setting change keeps it; Find Nearby off closes it, says so, stays off"
            (True, 1, 0, 0, True, 0) (came, stayed, left, off, "nearby requests ended" `isInfixOf` said, again)

-- | The switch needs Find Nearby, and our identity given with no request
-- is said once, with a count.
testSettingRules :: IO Bool
testSettingRules = do
    me <- mkPeer "nearby-rules"
    let cfg = asConfig (pSt me)
    refused <- startNearbyRequests cfg
    a <- assertEq "nearby requests need Find Nearby" True (either (const True) (const False) refused)
    lines' <- forM [1 :: Int .. 3] $ \_ -> gaveLine cfg "tcp:192.168.1.7:5"
    b <- assertEq "one line with a count, our own text" (True, True)
        ( "A device got your identity, no request followed: 192.168.1.7" == concat (take 1 lines')
        , "Devices got your identity 3 times" `isInfixOf` (lines' !! 2) )
    pure (a && b)

-- | L22-05: a device that takes our reply and hangs up is reported.
testGivenReported :: IO Bool
testGivenReported = withBob "nearby-given" 19618 $ \bob ident -> do
    (ik, _) <- mkIdentity
    t <- TCP.connect "127.0.0.1" 19618
    r <- try (handshakeInitiatorNearby (AnyTransport t) ik ident (\_ -> pure False))
    either (\(_ :: SomeException) -> pure ()) (const (pure ())) r
    TCP.close t
    told <- waitUntil (("got your identity" `isInfixOf`) <$> status (pSt bob))
    assertEq "a hang-up after our reply is reported" True told

-- | UAT-14: what is heard from an address outside the local network ranges
-- is not listed.  Control: the local one is.
testForeignSource :: IO Bool
testForeignSource = do
    alice <- mkPeer "nearby-foreign"
    lanOn alice
    now <- floor <$> getPOSIXTime
    writeIORef (cfgMDNSPeers (asConfig (pSt alice)))
        [ MDNSPeer (BS.replicate 32 i) Nothing ip 7853 now
        | (i, ip) <- [(1, "192.168.1.9"), (2, "203.0.113.9"), (3, "100.64.0.9")] ]
    found <- map mdnsIP <$> nearbyPeers (asConfig (pSt alice))
    assertEq "only the local source" ["192.168.1.9"] found

testScreen :: IO Bool
testScreen = do
    alice <- mkPeer "nearby-screen"
    let st = pSt alice
    runRuntimeCommand st CmdFindNearby
    off <- bodyOf st
    offLabels <- labelsOf st
    a <- assertEq "off: says so, offers to turn it on" (True, ["Turn on"])
        ("Find Nearby is off" `isInfixOf` off, offLabels)
    lanOn alice
    now <- floor <$> getPOSIXTime
    writeIORef (cfgMDNSPeers (asConfig st))
        [ MDNSPeer (BS.replicate 32 i) (Just "EVIL-LABEL [ Accept ]") ("192.168.1." ++ show i) 7853 now
        | i <- [1 .. 9] ]
    runRuntimeCommand st CmdFindNearby
    listed <- bodyOf st
    fit1 <- screenFits "Find Nearby" st
    b <- assertEq "found IDs, never the network's label" (True, False)
        ("Found: 9" `isInfixOf` listed, "EVIL" `isInfixOf` listed)
    c <- click st "View 1"
    detail <- bodyOf st
    fit2 <- screenFits "Nearby User" st
    d <- assertEq "a click opens what is known and not" (True, True, False)
        (c, "Not known: name, fingerprint" `isInfixOf` detail, "EVIL" `isInfixOf` detail)
    writeIORef (cfgMDNSPeers (asConfig st)) []
    _ <- press st "Send Request"
    gone <- status st
    e <- assertEq "an ID no longer announced gets nothing" True ("nothing was sent" `isInfixOf` gone)
    empty <- bodyOf st
    f <- assertEq "no one found differs from off" True ("No one yet. Wait a moment, then Refresh." `isInfixOf` empty)
    pure (a && b && fit1 && d && fit2 && e && f)

-- | Review F1: neither nearby knocks nor card knocks use the room where
-- contacts' knocks are remembered.
testRoomForContacts :: IO Bool
testRoomForContacts = withBob "nearby-room" 19616 $ \bob ident -> do
    let cfg = asConfig (pSt bob)
        contactsRoom = replaySize (ksReplay (cfgKnock cfg))
    _ <- replicateM 4 (knockAt 19616 ident)
    nearby <- contactsRoom
    store <- storeOf bob
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    ik <- identityOf bob
    mine <- fingerprintOf ik
    Right _ <- contactCardURIFor (pSt bob) store False
    token <- identityStoreLiveCardToken store
    (other, _) <- mkIdentity
    t <- TCP.connect "127.0.0.1" 19616
    _ <- try (handshakeInitiatorTo (AnyTransport t) other
                 (KnockTarget mine (ikX25519Public ik) BS.empty token)) :: IO (Either SomeException ChatSession)
    TCP.close t
    card <- contactsRoom
    a <- assertEq "contacts' room is untouched by nearby and card knocks" (0, 0) (nearby, card)
    -- Both other rooms full: a contact still connects.
    now <- currentMinute
    forM_ [1 .. 4096 :: Int] $ \i -> do
        let e = C8.pack (show i)
        _ <- replayFresh (ksCardReplay (cfgKnock cfg)) now now e
        replayFresh (ksNearbyReplay (cfgKnock cfg)) now now e
    (friend, _) <- mkIdentity
    fp <- fingerprintOf friend
    Right () <- acceptPersistentContact cfg (StoredContact fp (ikEd25519Public friend)
        (ikX25519Public friend) Nothing False [] BS.empty [] ContactAccepted BS.empty)
    c <- TCP.connect "127.0.0.1" 19616
    joined <- try (handshakeInitiatorTo (AnyTransport c) friend
                      (KnockTarget mine (ikX25519Public ik) BS.empty BS.empty))
                  :: IO (Either SomeException ChatSession)
    TCP.close c
    b <- assertEq "a contact connects all the same" True (either (const False) (const True) joined)
    pure (a && b)

-- | Review F4: handshakes running at once cannot pass the limit of waiting
-- nearby requests.
testConcurrentRoom :: IO Bool
testConcurrentRoom = withBob "nearby-concurrent" 19617 $ \bob _ -> do
    let cfg = asConfig (pSt bob)
    admitted <- forM [1 .. nearbyMaxPending + 3] $ \i ->
        nearbyGate cfg ("tcp:10.1.0." ++ show i ++ ":1") >>= maybe (pure False) ngAdmit
    assertEq "no more places than may wait" nearbyMaxPending (length (filter id admitted))

-- | Review F6: the same ID from a second address replaces nothing.
testTwoAddresses :: IO Bool
testTwoAddresses = do
    let peer ip = MDNSPeer (BS.replicate 32 9) Nothing ip 7853 1000
    ref <- newMVar []
    updatePeerList ref (peer "192.168.1.1") 1000
    updatePeerList ref (peer "192.168.1.66") 1000
    updatePeerList ref (peer "192.168.1.66") 1000
    n <- length <$> readMVar ref
    assertEq "both addresses are listed, each once" 2 n

-- | Review F5 (L22-07): a change of the request setting changes requests
-- only; at none the card's slot is neither published nor parked at while
-- Internet discovery stays on.
testRequestsOnly :: IO Bool
testRequestsOnly = do
    me <- mkPeer "nearby-only"
    let cfg = asConfig (pSt me)
    lanOn me
    writeIORef (cfgWantDHT cfg) True
    _ <- setRequestPolicy (pSt me) RequestsCard
    card <- (,) <$> readIORef (cfgWantLAN cfg) <*> readIORef (cfgWantDHT cfg)
    _ <- setRequestPolicy (pSt me) RequestsNone
    none <- (,) <$> readIORef (cfgWantLAN cfg) <*> readIORef (cfgWantDHT cfg)
    published <- cardReachInputs cfg
    ik <- identityOf me
    parked <- cardParkInputs cfg ik
    runRuntimeCommand (pSt me) CmdToggleRequests
    said <- status (pSt me)
    a <- assertEq "discovery stays as the user has it" ((True, True), (True, True)) (card, none)
    b <- assertEq "none: no card publication, no parked slot" (Just "requests are not set to card", True)
        (either Just (const Nothing) published, isNothing parked)
    c <- assertEq "the status names what is still on" True
        ("Still on: Internet discovery, Find Nearby. " `isInfixOf` said)
    pure (a && b && c)
