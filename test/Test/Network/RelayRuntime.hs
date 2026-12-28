-- SPDX-License-Identifier: Apache-2.0
-- | Relays in the client (T04 package 1, item 3): parking per contact slot,
-- joining through a relay with the pinned handshake, the inbound contact
-- binding, relaying for contacts, and the card's slot (A5, 2026-12-19: a
-- card request through a relay, relay-only first contact).  Real localhost
-- TCP, real identity stores, no DHT (presence hints travel in
-- presence-sync).
module Test.Network.RelayRuntime (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch, finally, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))

import qualified Test.Network.RelayParking as Parking
import Test.Network.RelayParkUtil (meet, padded, parkAs, parkAt, unparkAt)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq, getProjectTmpDir, strToBS, withLoopback)
import UmbraVox.App.Shutdown (isStaleWork)
import UmbraVox.Identity.Card
    ( CardDates(..), CardOffer(..), CardRelay(..), ContactCard(..), contactCardURI, currentCardMinute
    , parseContactCardURI, signCardFor )
import UmbraVox.App.Startup (addPersistentContact, markPersistentContactVerified)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint, InvEndpoint(..), deriveInvitationCapability, identityFingerprint)
import UmbraVox.Identity.Store
    ( ContactState(..), StoredContact(..), createIdentityStore, identityStoreCancelCard
    , identityStoreCardToken, identityStoreContacts, identityStoreNewCard, identityStoreNewCardWith
    , unconfirmedContact )
import UmbraVox.App.CardUse (cardParks)
import UmbraVox.Identity.Cards (CardKind(..), CardTerms(..), NewCard(..), OwnCard(..))
import UmbraVox.Identity.LiveCards (LiveCard(..))
import UmbraVox.Network.CardReach (cardReachCapability)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.PresenceHint (PresenceHint(..))
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.Runtime.RelayNode
import UmbraVox.TUI.ContactCard (contactCardURIFor)
import UmbraVox.TUI.Requests (acceptRequest, blockRequest, closeAllRequests)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, connectWithCard)
import UmbraVox.TUI.RuntimeRelay
import Control.Concurrent (killThread)
import Data.Bits ((.&.))
import Data.Maybe (catMaybes, isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Input (handleSettingsDlg)

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "Network.RelayRuntime"
    putStrLn (replicate 40 '-')
    a <- testParkAndJoin
    b <- testRelayForContacts
    c <- testRelayNode
    i <- testRelayKeyRotation
    d <- testRelaySettings
    e <- testNudge
    f <- assertEq "ids padded to 16 (F9), then steps of 16, at most 240; 16 decoys without a slot"
        [16, 16, 16, 32, 32, 240, 240] (map paddedSlotCount [0, 1, 16, 17, 32, 240, 241])
    -- WF-05: a refused park waits longer each time, to 60 s, spread.
    f2 <- assertEq "park retry: 2 s doubling to 60 s, from half to one and a half times"
        ([1000000, 2000000, 30000000, 30000000], [3000000, 90000000])
        ( map (`parkRetryDelayUs` 0) [0, 1, 5, 100]
        , map (`parkRetryDelayUs` 255) [0, 100] )
    g <- testCardSlot
    h <- testStaleRelayWork
    j <- testPersonalSlot
    k <- testUsedCardSlot
    l <- Parking.runTests
    pure (a && b && c && d && e && f && f2 && g && h && i && j && k && l)

-- | A contact verified while the relay runtime runs is parked for at once,
-- not at the loop's next 60 s round (the reconcile nudge).
testNudge :: IO Bool
testNudge = do
    alice <- genIdentity
    bob <- genIdentity
    mBob <- withStore "nudge-bob" bob
    mAliceFp <- fingerprintOf alice
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs 19447
    case (mBob, mAliceFp, started) of
        (Just bobSt, Just aliceFp, Right svc) -> do
            writeIORef (cfgRelayEntries (asConfig bobSt)) [RelayEntry "127.0.0.1" 19447 (niPublic ident)]
            ensureRelayRuntime bobSt bob
            (do
                -- The loop's first round has found no contact: decoys only.
                let entry = RelayEntry "127.0.0.1" 19447 (niPublic ident)
                    cap = BS.replicate 32 5
                decoys <- idsParked rs 16
                before <- idParked entry (Just cap)
                ok <- addContact bobSt alice aliceFp cap
                -- Within 10 s: the nudge, not the next 60 s round.
                parked <- waitFor 10000 (idParked entry (Just cap))
                still <- idsParked rs (paddedSlotCount 1)
                assertEq "16 decoys without a contact; a contact is parked for at once, inside the 16"
                    (True, False, True, True, True) (decoys, before, ok, parked, still))
                `finally` (stopRelayRuntime (asConfig bobSt) >> stopRelayService svc >> threadDelay 100000)
        _ -> assertEq "setup (store, fingerprint, relay on 19447)" True False

-- | An app state with an unlocked identity store of its own.
withStore :: String -> IdentityKey -> IO (Maybe AppState)
withStore name ik = do
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    tmp <- getProjectTmpDir
    let dir = tmp </> "relay-runtime"
        path = dir </> (name ++ ".store")
    createDirectoryIfMissing True dir
    removeFile path `catch` (\(_ :: SomeException) -> pure ())
    pw <- fromByteString (strToBS ("relay runtime test passphrase " ++ name))
    e <- createIdentityStore path pw ik
    case e of
        Left err -> do
            putStrLn ("  FAIL: identity store " ++ name ++ ": " ++ show err)
            pure Nothing
        Right store -> do
            writeIORef (cfgIdentityStore (asConfig st)) (Just store)
            pure (Just st)

-- | Add a verified contact with the given slot capability.
addContact :: AppState -> IdentityKey -> Fingerprint -> BS.ByteString -> IO Bool
addContact st ik fp cap = do
    let c = StoredContact
            { scFingerprint = fp, scEd25519Public = ikEd25519Public ik
            , scX25519Public = ikX25519Public ik, scName = Nothing, scVerified = False
            , scEndpoints = [], scCapability = cap, scRelays = [], scState = ContactAccepted, scCardToken = BS.empty }
    a <- addPersistentContact (asConfig st) c
    v <- markPersistentContactVerified (asConfig st) fp True
    pure (either (const False) (const True) a && either (const False) (const True) v)

fingerprintOf :: IdentityKey -> IO (Maybe Fingerprint)
fingerprintOf ik = identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)

sessionCount :: AppState -> IO Int
sessionCount st = Map.size <$> readIORef (cfgSessions (asConfig st))

-- | Poll a condition for up to @ms@ milliseconds.
waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

idsParked :: RelayServer -> Int -> IO Bool
idsParked rs n = waitFor 10000 ((== n) <$> relayParkedIds rs)

-- | Whether somebody is parked under the slot's id at the relay, found by
-- joining it; the circuit, if any, is closed at once.
idParked :: RelayEntry -> Maybe BS.ByteString -> IO Bool
idParked _ Nothing = pure False
idParked entry (Just cap) = do
    now <- floor <$> getPOSIXTime
    let e = relayEpoch now
    rids <- catMaybes <$> mapM (deriveRid cap (reKey entry)) [e, e + 1, e - 1]
    relayJoin entry rids >>= either (const (pure False)) (\t -> anyClose t >> pure True)

closeSessions :: AppState -> IO ()
closeSessions st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> maybe (pure ()) (\t -> anyClose t `catch` (\(_ :: SomeException) -> pure ()))
            (siTransport si)) (Map.elems sessions)

-- | Bob parks at a relay for his slot with Alice; Alice reaches him only
-- through it.  Carol, even holding the slot's capability, is refused by
-- Bob; a pin to another identity fails; Bob parks again after a join.
testParkAndJoin :: IO Bool
testParkAndJoin = do
    alice <- genIdentity
    bob <- genIdentity
    carol <- genIdentity
    mBob <- withStore "bob" bob
    mAlice <- withStore "alice" alice
    fps <- mapM fingerprintOf [alice, bob, carol]
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs 19441
    case (mBob, mAlice, fps, started) of
        (Just bobSt, Just aliceSt, [Just aliceFp, Just bobFp, Just carolFp], Right svc) -> do
            let entry = RelayEntry "127.0.0.1" 19441 (niPublic ident)
            aliceSeed <- toByteString (ikEd25519Secret alice)
            cap <- deriveInvitationCapability aliceSeed bobFp
            okB <- addContact bobSt alice aliceFp cap
            okA <- addContact aliceSt bob bobFp BS.empty
            writeIORef (cfgRelayEntries (asConfig bobSt)) [entry]
            ensureRelayRuntime bobSt bob
            (`finally` cleanup bobSt aliceSt svc) $ do
                putStrLn "  ...: parking"
                parked <- idsParked rs (paddedSlotCount 1)
                hints <- relayHints (asConfig bobSt)
                putStrLn "  ...: joined"
                joined <- joinViaRelays aliceSt alice bobFp cap [entry]
                case joined of
                    Left why -> do
                        bobStatus <- readIORef (asStatusMsg bobSt)
                        putStrLn ("  join failed: " ++ why ++ "; Bob's status: " ++ bobStatus)
                    Right _ -> pure ()
                bothSessions <- waitFor 10000 ((&&) <$> ((== 1) <$> sessionCount aliceSt)
                                                    <*> ((== 1) <$> sessionCount bobSt))
                reparked <- idsParked rs (paddedSlotCount 1)
                carolSt' <- mkTestState
                putStrLn "  ...: carolJoin"
                carolJoin <- joinViaRelays carolSt' carol bobFp cap [entry]
                bobStill <- sessionCount bobSt
                reparked2 <- idsParked rs (paddedSlotCount 1)
                putStrLn "  ...: wrongPin"
                wrongPin <- joinViaRelays aliceSt alice carolFp cap [entry]
                a <- assertEq "contacts set up" True (okA && okB)
                b <- assertEq "Bob parks his slot, padded with decoys to 16" True parked
                c <- assertEq "Bob's presence names the relay" [ViaRelay entry] hints
                d <- assertEq "Alice reaches Bob through the relay" True (isRight joined)
                e <- assertEq "a session on each side" True bothSessions
                f <- assertEq "Bob parks again after the join" True reparked
                g <- assertEq "another identity with the slot's capability is refused" True
                    (not (isRight carolJoin) && bobStill == 1)
                h0 <- assertEq "Bob parks again after Carol's refused join" True reparked2
                h1 <- assertEq "a pin to another identity fails through the relay" (Left True)
                    (either (const (Left True)) Right wrongPin)
                let h = h0 && h1
                pure (a && b && c && d && e && f && g && h)
        _ -> do
            putStrLn "  FAIL: setup (stores, fingerprints or relay service)"
            pure False
  where
    cleanup bobSt aliceSt svc = do
        _ <- stopRelayRuntime (asConfig bobSt)
        closeSessions bobSt
        closeSessions aliceSt
        stopRelayService svc
        threadDelay 100000

-- | Carol relays for her contacts: her presence offers the relay; Bob, her
-- verified contact, may park there with his identity key; a stranger may
-- not.
testRelayForContacts :: IO Bool
testRelayForContacts = do
    bob <- genIdentity
    carol <- genIdentity
    mCarol <- withStore "carol" carol
    mBobFp <- fingerprintOf bob
    case (mCarol, mBobFp) of
        (Just carolSt, Just bobFp) -> do
            ok <- addContact carolSt bob bobFp BS.empty
            writeIORef (cfgAdvertisedEndpoints (asConfig carolSt)) [InvEndpoint "127.0.0.1" 7853]
            writeIORef (cfgContactRelayPort (asConfig carolSt)) (Just 19442)
            ensureRelayRuntime carolSt carol
            (`finally` stopRelayRuntime (asConfig carolSt)) $ do
                threadDelay 100000
                hints <- relayHints (asConfig carolSt)
                case [ e | RelayOffer e <- hints ] of
                    [offer] -> do
                        a <- assertEq "contacts set up" True ok
                        b <- assertEq "the offer names Carol's relay port" 19442 (rePort offer)
                        stranger <- genNodeIdentity
                        rStranger <- padded [BS.replicate 32 1]
                            >>= parkAs offer (niSecret stranger, niPublic stranger)
                        c <- assertEq "a stranger may not park at a contacts relay" True
                            (refusedNotAllowed rStranger)
                        bobSecret <- toByteString (ikX25519Secret bob)
                        rBob <- padded [BS.replicate 32 2] >>= parkAs offer (bobSecret, ikX25519Public bob)
                        d <- assertEq "a verified contact parks with its identity key" True
                            (either (const False) (const True) rBob)
                        either (const (pure ())) unparkAt rBob
                        pure (a && b && c && d)
                    other -> do
                        putStrLn ("  FAIL: expected one relay offer, got " ++ show other)
                        pure False
        _ -> do
            putStrLn "  FAIL: setup (store or fingerprint)"
            pure False
  where
    refusedNotAllowed (Left (RelayRefusedWith RefuseNotAllowed)) = True
    refusedNotAllowed _ = False

-- | UAT-26: the relay's key is rotated by naming a new key file: the old
-- file is left as it was, the old entry is refused by the new relay and the
-- new entry works.
testRelayKeyRotation :: IO Bool
testRelayKeyRotation = do
    tmp <- getProjectTmpDir
    let dir = tmp </> "relay-runtime"
        oldPath = dir </> "rotate-old.key"
        newPath = dir </> "rotate-new.key"
    createDirectoryIfMissing True dir
    mapM_ (\p -> removeFile p `catch` (\(_ :: SomeException) -> pure ())) [oldPath, newPath]
    old <- loadOrCreateRelayKey oldPath >>= either (ioError . userError) pure
    oldBytes <- BS.readFile oldPath
    started <- startRelayNode defaultRelayNodeConfig { rnPort = 19540, rnKeyFile = newPath }
    case started of
        Left e -> assertEq ("relay start: " ++ e) True False
        Right (service, new) -> (`finally` stopRelayService service) $ do
            threadDelay 100000
            client <- genNodeIdentity
            let keys = (niSecret client, niPublic client)
                entry k = RelayEntry "127.0.0.1" 19540 (niPublic k)
                rid = BS.replicate 32 0x52
            ids <- padded [rid]
            stale <- parkAs (entry old) keys ids
            fresh <- parkAs (entry new) keys ids
            kept <- BS.readFile oldPath
            assertEq "new key differs, old file kept; old entry refused, new entry taken"
                (True, True, True, True)
                ( niPublic old /= niPublic new, kept == oldBytes
                , either (const True) (const False) stale, either (const False) (const True) fresh )

-- | Public relay mode: arguments, the key file rules, and a relay node that
-- parks and joins for strangers.
testRelayNode :: IO Bool
testRelayNode = do
    tmp <- getProjectTmpDir
    let dir = tmp </> "relay-runtime"
        keyPath = dir </> "relay.key"
    createDirectoryIfMissing True dir
    removeFile keyPath `catch` (\(_ :: SomeException) -> pure ())
    a <- assertEq "arguments parsed with defaults (no announcement: N1 is off by default)"
        (Right defaultRelayNodeConfig { rnKeyFile = keyPath })
        (parseRelayArgs ["--key-file", keyPath])
    b <- assertEq "key file required, bad port and unknown flags refused" True
        (all (either (const True) (const False))
            [ parseRelayArgs [], parseRelayArgs ["--key-file", keyPath, "--port", "0"]
            , parseRelayArgs ["--key-file", keyPath, "--bogus"]
            , parseRelayArgs ["--key-file"] ])
    first <- loadOrCreateRelayKey keyPath
    mode <- (\st -> fileMode st .&. 0o777) <$> getFileStatus keyPath
    second <- loadOrCreateRelayKey keyPath
    c <- assertEq "key file created with mode 0600" 0o600 mode
    d <- assertEq "the same key on reload" True
        (either (const False) (\i1 -> either (const False) ((== niPublic i1) . niPublic) second) first)
    setFileMode keyPath 0o644
    loose <- loadOrCreateRelayKey keyPath
    e <- assertEq "a key file readable by others refused" True (either (const True) (const False) loose)
    setFileMode keyPath 0o600
    writeFile keyPath "not-a-key\n"
    bad <- loadOrCreateRelayKey keyPath
    f <- assertEq "a malformed key file refused, not overwritten" True
        (either (const True) (const False) bad)
    removeFile keyPath
    -- N1: the announcement refuses the start without a host to announce
    -- or without a bootstrap node (fail closed; nothing starts, nothing
    -- is printed: the warning comes only when the node does).
    ident0 <- genNodeIdentity
    noHost <- startRelayAnnounceNode defaultRelayNodeConfig { rnAnnounce = True } ident0
    noBoot <- startRelayAnnounceNode
        defaultRelayNodeConfig { rnAnnounce = True, rnHost = "relay.example.org" } ident0
    f2 <- assertEq "relay announcement: needs a host, then a bootstrap node (nothing starts)"
        ( Just "relay: relay_announce needs relay_host: a public host name or address"
        , Just "relay: relay_announce needs dht_bootstrap nodes (host:port#key)" )
        ( either Just (const Nothing) noHost, either Just (const Nothing) noBoot )
    started <- startRelayNode defaultRelayNodeConfig { rnPort = 19443, rnKeyFile = keyPath, rnHost = "127.0.0.1" }
    case started of
        Left err -> do
            putStrLn ("  FAIL: relay node: " ++ err)
            pure False
        Right (svc, ident) -> (`finally` stopRelayService svc) $ do
            let entry = relayEntry defaultRelayNodeConfig { rnPort = 19443, rnHost = "127.0.0.1" } ident
            threadDelay 50000
            let rid = BS.replicate 32 7
            parkAt entry [rid] >>= \case
                Left err -> do
                    putStrLn ("  FAIL: park at relay node: " ++ show err)
                    pure False
                Right held -> do
                    both <- meet entry held [rid]
                    g <- assertEq "a stranger parks and another joins at the public relay" True (isRight both)
                    either (const (pure ())) (\(joined, taken) -> anyClose joined >> anyClose taken) both
                    unparkAt held
                    pure (a && b && c && d && e && f && f2 && g)

isRight :: Either a b -> Bool
isRight = either (const False) (const True)

-- | Settings controls (item 3b): relay entries are all or nothing; the
-- relay for contacts starts on a valid port, stops on empty, and an invalid
-- port changes nothing.
testRelaySettings :: IO Bool
testRelaySettings = do
    ik <- genIdentity
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    relayKey <- niPublic <$> genNodeIdentity
    let good = "relay.example:7855#" ++ hexOf relayKey
        cfg = asConfig st
    (do
        applyRelaySetting st ik (good ++ ", " ++ good)
        two <- length <$> readIORef (cfgRelayEntries cfg)
        r1 <- assertEq "two valid relay entries applied" 2 two
        applyRelaySetting st ik (good ++ ",relay.example:7855#zz")
        kept <- length <$> readIORef (cfgRelayEntries cfg)
        msg <- readIORef (asStatusMsg st)
        r2 <- assertEq "one malformed entry changes nothing" (2, True)
                (kept, take 21 msg == "Invalid relay entry (")
        applyRelaySetting st ik "  "
        none <- length <$> readIORef (cfgRelayEntries cfg)
        r3 <- assertEq "empty clears the relays" 0 none
        applyContactRelayPort st ik "19444"
        notAdvertised <- readIORef (cfgContactRelayPort cfg)
        r4a <- assertEq "without an advertised endpoint the relay stays off" Nothing notAdvertised
        writeIORef (cfgAdvertisedEndpoints cfg) [InvEndpoint "127.0.0.1" 19400]
        applyContactRelayPort st ik "19444"
        on <- readIORef (cfgContactRelayPort cfg)
        running <- maybe False (const True) <$> readIORef (cfgContactRelay cfg)
        r4 <- assertEq "relay for contacts started on the port" (Just 19444, True) (on, running)
        applyContactRelayPort st ik "70000"
        still <- readIORef (cfgContactRelayPort cfg)
        r5 <- assertEq "an invalid port changes nothing" (Just 19444) still
        applyContactRelayPort st ik ""
        off <- readIORef (cfgContactRelayPort cfg)
        stopped <- maybe True (const False) <$> readIORef (cfgContactRelay cfg)
        r6 <- assertEq "empty turns the relay for contacts off" (Nothing, True) (off, stopped)
        -- The Discovery tab routes 7 and 8 to these prompts.
        writeIORef (asDialogTab st) 1
        writeIORef (asDialogMode st) (Just DlgSettings)
        handleSettingsDlg st (KeyChar '8')
        dlg <- readIORef (asDialogMode st)
        prompted <- case dlg of
            Just (DlgPrompt title callback) -> do
                callback "19445"
                pure (title == "Relay for contacts")
            _ -> pure False
        viaKey <- readIORef (cfgContactRelayPort cfg)
        r7 <- assertEq "Discovery tab key 8 sets the relay port" (True, Just 19445) (prompted, viaKey)
        writeIORef (asDialogMode st) (Just DlgSettings)
        handleSettingsDlg st (KeyChar '7')
        dlg7 <- readIORef (asDialogMode st)
        r8 <- case dlg7 of
            Just (DlgPrompt title _) -> assertEq "Discovery tab key 7 asks for relays" "Relays" (take 6 title)
            _ -> assertEq "Discovery tab key 7 asks for relays" True False
        pure (and [r1, r2, r3, r4a, r4, r5, r6, r7, r8]))
      `finally` stopRelayRuntime cfg
  where
    hexOf = concatMap (\w -> [digit (w `div` 16), digit (w `mod` 16)]) . BS.unpack
    digit n = "0123456789abcdef" !! fromIntegral n
-- | The card's slot (A5, 2026-12-19; review R03, CONTACT-CARD.md section
-- 3): with requests set to card and a card made, Bob parks one more slot
-- at his configured relay (still the padded 16, with no contact); with
-- requests none nothing is parked for it.  Alice, who holds the card and
-- configured the same relay, sends her request through it: a request on
-- Bob's side (by card, out of the session list) and a pending session on
-- Alice's; accepting it makes Alice's row accepted through the circuit.
-- A relay-only holder without a relay is refused with a status; in
-- relay-only on both sides the request still comes.  A stranger holding
-- the slot's capability but no card knock is refused, and a blocked key
-- does not get a request again.
testCardSlot :: IO Bool
testCardSlot = do
    alice <- genIdentity
    bob <- genIdentity
    carol <- genIdentity
    mBob <- withStore "card-bob" bob
    mAlice <- withStore "card-alice" alice
    mCarol <- withStore "card-carol" carol
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs 19451
    case (mBob, mAlice, mCarol, started) of
        (Just bobSt, Just aliceSt, Just carolSt, Right svc) -> do
            let entry = RelayEntry "127.0.0.1" 19451 (niPublic ident)
                bobCfg = asConfig bobSt
                aliceCfg = asConfig aliceSt
                carolCfg = asConfig carolSt
            Just store <- readIORef (cfgIdentityStore bobCfg)
            writeIORef (cfgAdvertisedEndpoints bobCfg) []
            -- A card without an address names a relay.
            writeIORef (cfgRelayEntries bobCfg) [entry]
            uriOrErr <- contactCardURIFor bobSt store False
            case uriOrErr of
                Left e -> do
                    putStrLn ("  FAIL: card: " ++ e)
                    cleanup bobSt aliceSt carolSt svc
                    pure False
                Right (uri, nAddresses) -> do
                    writeIORef (cfgRelayEntries aliceCfg) [entry]
                    writeIORef (cfgRelayEntries carolCfg) [entry]
                    ensureRelayRuntime bobSt bob
                    (`finally` cleanup bobSt aliceSt carolSt svc) $ do
                        token <- identityStoreCardToken store
                        mCap <- cardReachCapability token (ikX25519Public bob)
                        -- Requests none (the default): decoys only, not the card's slot.
                        decoysOnly <- idsParked rs 16
                        cardBefore <- idParked entry mCap
                        -- Requests card: the card's slot, inside the 16.
                        writeIORef (cfgRequestPolicy bobCfg) RequestsCard
                        nudgeRelayRuntime bobCfg
                        cardParked <- waitFor 10000 (idParked entry mCap)
                        parked <- (cardParked &&) <$> idsParked rs (paddedSlotCount 1)
                        hints <- relayHints bobCfg
                        -- A stranger with the slot's capability and no card knock.
                        mBobFp <- fingerprintOf bob
                        carolJoin <- case (mCap, mBobFp) of
                            (Just cap, Just fp) -> joinViaRelays carolSt carol fp cap [entry]
                            _ -> pure (Left "setup: no capability or fingerprint")
                        noRequests <- (== 0) . Map.size <$> readIORef (cfgRequests bobCfg)
                        -- Relay-only on both sides: the first contact still comes.
                        writeIORef (cfgRelayOnly aliceCfg) True
                        writeIORef (cfgRelayEntries aliceCfg) []
                        writeIORef (asStatusMsg aliceSt) ""
                        connectWithCard aliceSt [] uri
                        refused <- waitForStatus aliceSt
                            "Relay-only sends a card request only through a relay you configured" 5000
                        writeIORef (cfgRelayEntries aliceCfg) [entry]
                        writeIORef (cfgRelayOnly bobCfg) True
                        writeIORef (asStatusMsg bobSt) ""
                        connectWithCard aliceSt [] uri
                        arrived <- waitForStatus bobSt "New request:" 15000
                        sent <- waitForStatus aliceSt "Request sent #" 5000
                        reqs <- Map.elems <$> readIORef (cfgRequests bobCfg)
                        bobSessions <- sessionCount bobSt
                        aliceSessions <- waitFor 10000 ((== 1) <$> sessionCount aliceSt)
                        aliceRow <- storedContactOf aliceSt bob
                        -- Block: Carol's card request is blocked, and she does not get in again.
                        writeIORef (asStatusMsg bobSt) ""
                        connectWithCard carolSt [] uri
                        _ <- waitForStatus bobSt "New request:" 15000
                        answer <- answerFirst 1 blockRequest bobCfg
                        writeIORef (asStatusMsg bobSt) ""
                        connectWithCard carolSt [] uri
                        _ <- waitForStatus carolSt "No relay connected for a request to" 15000
                        stillOne <- Map.size <$> readIORef (cfgRequests bobCfg)
                        -- Accept Alice: her pending row becomes accepted through the circuit.
                        writeIORef (cfgRelayOnly bobCfg) False
                        writeIORef (cfgRelayOnly aliceCfg) False
                        named <- waitFor 10000
                            (any (isJust . prClaimedName) . Map.elems <$> readIORef (cfgRequests bobCfg))
                        accepted <- answerFirst 0 acceptRequest bobCfg
                        aliceAccepted <- waitForStoredContact aliceSt bob ((== ContactAccepted) . scState) 10000
                        warned <- waitFor 10000 (saidUnverified aliceSt)
                        -- The importers park too; only the owner is counted.
                        mapM_ (stopRelayRuntime . asConfig) [aliceSt, carolSt]
                        reparked <- idsParked rs (paddedSlotCount 1)
                        checks <- sequence
                            [ assertEq "a card without an address; requests none: decoys only, not its slot"
                                (0, True, False) (nAddresses, decoysOnly, cardBefore)
                            , assertEq "a card request through a relay carries the name" True named
                            , assertEq "requests card: the card's slot parked, padded to 16, with no contact" (True, 16)
                                (parked, paddedSlotCount 1)
                            , assertEq "the card's slot is parked at the configured relay (named in the relay hints)"
                                [ViaRelay entry] hints
                            , assertEq "a stranger with the slot's capability and no card knock: refused, no request"
                                (True, True) (not (isRight' carolJoin), noRequests)
                            , assertEq "relay-only holder without a relay: refused with a status" True
                                ("Relay-only sends a card request only through a relay you configured"
                                    `isInfixOf` refused)
                            , assertEq "relay-only on both sides: a request by card, out of the session list"
                                (True, True, 1, 0, [True])
                                ( "New request:" `isInfixOf` arrived, "Request sent #" `isInfixOf` sent
                                , length reqs, bobSessions, map prByCard reqs )
                            , assertEq "the holder's row is PENDING with the card's token, UNVERIFIED"
                                (Just (ContactPending, False, 16))
                                (fmap (\x -> (scState x, scVerified x, BS.length (scCardToken x))) aliceRow)
                            , assertEq ("blocking closes Carol's request; a blocked key gets none again "
                                        ++ "(Alice's stays)") (True, 1)
                                ("Blocked" `isInfixOf` answer, stillOne)
                            , assertEq "accepting: the holder's row becomes accepted through the circuit" True
                                (isJust' aliceAccepted && " to confirm" `isInfixOf` accepted && warned)
                            , assertEq "the card's slot is parked again after the joins" True reparked ]
                        pure (aliceSessions && and checks)
        _ -> do
            putStrLn "  FAIL: setup (stores or relay service on 19451)"
            pure False
  where
    isRight' = either (const False) (const True)
    isJust' = maybe False (const True)
    cleanup bobSt aliceSt carolSt svc = do
        _ <- stopRelayRuntime (asConfig bobSt)
        closeSessions bobSt
        closeSessions aliceSt
        closeSessions carolSt
        _ <- closeAllRequests (asConfig bobSt)
        stopRelayService svc
        threadDelay 100000

-- | A personal card parks a slot of its own inside the padded count; a
-- circuit that knocks with it is a request naming it; once cancelled a decoy
-- takes its place and nobody reaches it.
testPersonalSlot :: IO Bool
testPersonalSlot = do
    bob <- genIdentity
    carol <- genIdentity
    mBob <- withStore "slot-bob" bob
    mCarol <- withStore "slot-carol" carol
    mBobFp <- fingerprintOf bob
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs 19479
    case (mBob, mCarol, mBobFp, started) of
        (Just bobSt, Just carolSt, Just bobFp, Right svc) -> do
            let entry = RelayEntry "127.0.0.1" 19479 (niPublic ident)
                bobCfg = asConfig bobSt
                carolCfg = asConfig carolSt
                parkedFull = idsParked rs 16
            Just store <- readIORef (cfgIdentityStore bobCfg)
            writeIORef (cfgRelayEntries bobCfg) [entry]
            uriOrErr <- contactCardURIFor bobSt store False
            mGeneral <- either (const (pure Nothing)) (parseContactCardURI . fst) uriOrErr
            now <- currentCardMinute
            own <- identityStoreNewCard store now (NewCard "label" CardReusable 7)
                >>= either (ioError . userError . show) pure
            writeIORef (cfgRequestPolicy bobCfg) RequestsCard
            mapM_ (\c -> writeIORef (cfgRelayEntries c) [entry]) [bobCfg, carolCfg]
            ensureRelayRuntime bobSt bob
            let stop = do
                    _ <- stopRelayRuntime bobCfg
                    mapM_ closeSessions [bobSt, carolSt]
                    _ <- closeAllRequests bobCfg
                    stopRelayService svc
                    threadDelay 100000
            (`finally` stop) $ case mGeneral of
                Just general -> do
                    let personal = general { ccToken = ocToken own }
                        join = do
                            g <- readIORef (cfgLockGeneration carolCfg)
                            joinCardViaRelays carolSt g carol personal bobFp [entry] (\_ -> pure ())
                    slots <- length <$> cardParks bobCfg (ikX25519Public bob)
                    parked <- parkedFull
                    first <- join
                    arrived <- waitFor 10000 ((== 1) . Map.size <$> readIORef (cfgRequests bobCfg))
                    named <- map (fmap lcToken . prCard) . Map.elems <$> readIORef (cfgRequests bobCfg)
                    _ <- closeAllRequests bobCfg
                    closeSessions carolSt
                    _ <- identityStoreCancelCard store (ocToken own) >>= either (ioError . userError . show) pure
                    cardSlot <- cardReachCapability (ocToken own) (ikX25519Public bob)
                    before <- idParked entry cardSlot
                    nudgeRelayRuntime bobCfg
                    -- The new list is in once the card's id is gone.
                    replaced <- waitFor 10000 (not <$> idParked entry cardSlot)
                    stillFull <- parkedFull
                    second <- join
                    assertEq "one slot per live card inside 16; its knock names it; cancelled: still 16, unreachable"
                        (2, True, True, True, [Just (ocToken own)], (True, True), True, True)
                        (slots, parked, isRight first, arrived, named, (before, replaced), stillFull, isLeft second)
                Nothing -> assertEq "setup (card)" True False
        _ -> assertEq "setup (stores, fingerprint, relay on 19479)" True False
  where
    isLeft = either (const True) (const False)

-- | An identity reset moves the lock generation after it replaced the
-- identity.  Work that holds the identity from before registers nothing:
-- the parked slots (a contact's and the card's) and both ways of joining.
testStaleRelayWork :: IO Bool
testStaleRelayWork = do
    alice <- genIdentity
    bob <- genIdentity
    carol <- genIdentity
    mBob <- withStore "stale-bob" bob
    mAlice <- withStore "stale-alice" alice
    mCarol <- withStore "stale-carol" carol
    mAliceFp <- fingerprintOf alice
    mBobFp <- fingerprintOf bob
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs 19495
    case (mBob, mAlice, mCarol, mAliceFp, mBobFp, started) of
        (Just bobSt, Just aliceSt, Just carolSt, Just aliceFp, Just bobFp, Right svc) -> do
            let entry = RelayEntry "127.0.0.1" 19495 (niPublic ident)
                bobCfg = asConfig bobSt
                aliceCfg = asConfig aliceSt
                carolCfg = asConfig carolSt
                bump cfg = modifyIORef' (cfgLockGeneration cfg) (+ 1)
                parkedAgain = idsParked rs (paddedSlotCount 2)
            aliceSeed <- toByteString (ikEd25519Secret alice)
            cap <- deriveInvitationCapability aliceSeed bobFp
            okB <- addContact bobSt alice aliceFp cap
            okA <- addContact aliceSt bob bobFp BS.empty
            writeIORef (cfgRequestPolicy bobCfg) RequestsCard
            writeIORef (cfgAdvertisedEndpoints bobCfg) []
            mapM_ (\c -> writeIORef (cfgRelayEntries c) [entry]) [bobCfg, aliceCfg, carolCfg]
            Just bobStore <- readIORef (cfgIdentityStore bobCfg)
            uriOrErr <- contactCardURIFor bobSt bobStore False
            mCard <- either (const (pure Nothing)) (parseContactCardURI . fst) uriOrErr
            ensureRelayRuntime bobSt bob
            let stop = do
                    _ <- stopRelayRuntime bobCfg
                    mapM_ closeSessions [bobSt, aliceSt, carolSt]
                    _ <- closeAllRequests bobCfg
                    stopRelayService svc
                    threadDelay 100000
            (`finally` stop) $ case (uriOrErr, mCard) of
                (Right (uri, _), Just card) -> do
                    parked <- parkedAgain
                    -- Joining: the generation was read before the identity.
                    gA <- readIORef (cfgLockGeneration aliceCfg)
                    bump aliceCfg
                    byContact <- try (joinViaRelaysNoting (\_ -> pure ()) aliceSt gA alice bobFp cap [entry])
                    reparked <- parkedAgain
                    gC <- readIORef (cfgLockGeneration carolCfg)
                    bump carolCfg
                    byCard <- try (joinCardViaRelays carolSt gC carol card bobFp [entry] (\_ -> pure ()))
                    threadDelay 1500000
                    joinedSessions <- (,) <$> sessionCount aliceSt <*> sessionCount carolSt
                    closeSessions bobSt
                    writeIORef (cfgSessions bobCfg) Map.empty
                    _ <- closeAllRequests bobCfg
                    reparked2 <- parkedAgain
                    -- Parked: the workers started before the change.
                    bump bobCfg
                    _ <- try (joinViaRelays aliceSt alice bobFp cap [entry])
                        :: IO (Either SomeException (Either String String))
                    threadDelay 1500000
                    nSessions <- sessionCount bobSt
                    connectWithCard carolSt [] uri
                    threadDelay 4000000
                    nRequests <- Map.size <$> readIORef (cfgRequests bobCfg)
                    checks <- sequence
                        [ assertEq "stale: set up and parked" (True, True, True, True, True)
                            (okB, okA, parked, reparked, reparked2)
                        , assertEq "stale: joining with an identity from before registers nothing"
                            (True, True, (0, 0)) (stale byContact, stale byCard, joinedSessions)
                        , assertEq "stale: a slot parked before accepts no contact and no card request"
                            (0, 0) (nSessions, nRequests) ]
                    pure (and checks)
                _ -> assertEq "stale: card" True False
        _ -> assertEq "stale: setup (stores or relay on 19495)" True False
  where
    stale :: Either SomeException (Either String (String, SessionId)) -> Bool
    stale = either isStaleWork (const False)

-- | Poll the status line for a text, up to @ms@ milliseconds.
waitForStatus :: AppState -> String -> Int -> IO String
waitForStatus st needle ms
    | ms <= 0 = readIORef (asStatusMsg st)
    | otherwise = do
        status <- readIORef (asStatusMsg st)
        if needle `isInfixOf` status
            then pure status
            else threadDelay 20000 >> waitForStatus st needle (ms - 20)

-- | Some conversation's history says the contact is UNVERIFIED.
saidUnverified :: AppState -> IO Bool
saidUnverified st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    histories <- mapM (readIORef . siHistory) (Map.elems sessions)
    pure (any (("UNVERIFIED until you compare fingerprints" `isInfixOf`) . heText) (concat histories))

-- | The stored contact of @ik@.
storedContactOf :: AppState -> IdentityKey -> IO (Maybe StoredContact)
storedContactOf st ik = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    cs <- maybe (pure []) identityStoreContacts mStore
    pure (case [ c | c <- cs, scX25519Public c == ikX25519Public ik ] of
        (c : _) -> Just c
        [] -> Nothing)

-- | The stored contact of @ik@ once it satisfies @ok@, waiting up to @ms@.
waitForStoredContact :: AppState -> IdentityKey -> (StoredContact -> Bool) -> Int -> IO (Maybe StoredContact)
waitForStoredContact st ik ok ms = do
    c <- storedContactOf st ik
    case c of
        Just x | ok x -> pure (Just x)
        _ | ms <= 0 -> pure Nothing
        _ -> threadDelay 50000 >> waitForStoredContact st ik ok (ms - 50)

-- | Answer the pending request at position @ix@ (session id order).
answerFirst :: Int -> (AppConfig -> SessionId -> IO (Either String String)) -> AppConfig -> IO String
answerFirst ix act cfg = do
    sids <- Map.keys <$> readIORef (cfgRequests cfg)
    case drop ix sids of
        (sid : _) -> either ("Request: " ++) id <$> act cfg sid
        [] -> pure "no such request"

-- | A used card keeps its slot, inside the 16, until the contact confirms.
-- The slot takes that contact's pair knock only: the notice of the
-- acceptance is lost here, and the requester gets through by sending again.
testUsedCardSlot :: IO Bool
testUsedCardSlot = do
    alice <- genIdentity
    bob <- genIdentity
    carol <- genIdentity
    mBob <- withStore "used-bob" bob
    mAlice <- withStore "used-alice" alice
    mCarol <- withStore "used-carol" carol
    mBobFp <- fingerprintOf bob
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    started <- startRelayService rs 19712
    case (mBob, mAlice, mCarol, mBobFp, started) of
        (Just bobSt, Just aliceSt, Just carolSt, Just bobFp, Right svc) -> do
            let entry = RelayEntry "127.0.0.1" 19712 (niPublic ident)
                bobCfg = asConfig bobSt
                parkedFull = waitFor 60000 ((== 16) <$> relayParkedIds rs)
            Just store <- readIORef (cfgIdentityStore bobCfg)
            now <- currentCardMinute
            own <- identityStoreNewCardWith store now (NewCard "label" CardOneUse 7) (CardTerms True [])
                >>= either (ioError . userError . show) pure
            sec <- toByteString (ikEd25519Secret bob)
            let relay = CardRelay (reHost entry) (fromIntegral (rePort entry)) (reKey entry) (BS.replicate 32 0)
            mCard <- signCardFor sec (ikX25519Public bob) (ocToken own) (CardDates now (now + 1440))
                Nothing (CardOffer CardOneUse [relay]) []
            writeIORef (cfgRequestPolicy bobCfg) RequestsCard
            mapM_ (\st -> writeIORef (cfgRelayEntries (asConfig st)) [entry]) [bobSt, aliceSt, carolSt]
            ensureRelayRuntime bobSt bob
            let stop = do
                    _ <- stopRelayRuntime bobCfg
                    mapM_ closeSessions [bobSt, aliceSt, carolSt]
                    _ <- closeAllRequests bobCfg
                    stopRelayService svc
                    threadDelay 100000
            (`finally` stop) $ case (mCard, mCard >>= contactCardURI) of
                (Just card, Just uri) -> do
                    slot <- cardReachCapability (ocToken own) (ikX25519Public bob)
                    let stranger = do
                            g <- readIORef (cfgLockGeneration (asConfig carolSt))
                            joinCardViaRelaysAs True carolSt g carol card bobFp [entry] (\_ -> pure ())
                    parked <- parkedFull
                    connectWithCard aliceSt [] uri
                    arrived <- waitFor 60000 ((== 1) . Map.size <$> readIORef (cfgRequests bobCfg))
                    -- What is sent to Alice from here on is never read.
                    sent <- waitFor 60000 (any (isJust . siRecvTid) . Map.elems
                        <$> readIORef (cfgSessions (asConfig aliceSt)))
                    -- Importing started the importer's runtime; it parks
                    -- too, and only the owner is counted.
                    importerParked <- stopRelayRuntime (asConfig aliceSt)
                    infos <- Map.elems <$> readIORef (cfgSessions (asConfig aliceSt))
                    mapM_ (mapM_ killThread . siRecvTid) infos
                    _ <- answerFirst 0 acceptRequest bobCfg
                    closeSessions aliceSt
                    writeIORef (cfgSessions (asConfig aliceSt)) Map.empty
                    closeSessions bobSt
                    -- Asked of the store, not of the workers: those still
                    -- hold the slot until their next round either way.
                    kept <- map fst <$> cardParks bobCfg (ikX25519Public bob)
                    refused <- stranger
                    -- The stranger used the reservation up.
                    reparked <- parkedFull
                    connectToContact aliceSt bobFp
                    accepted <- waitForStoredContact aliceSt bob ((== ContactAccepted) . scState) 60000
                    said <- readIORef (asStatusMsg aliceSt)
                    unless (isJust accepted) $ putStrLn ("  requester's status: " ++ said)
                    -- A used card keeps its slot until it expires, so
                    -- that a later try is seen.  Once confirmed the card is
                    -- served no longer; only its use keeps the slot.  The slot
                    -- may be there only until the next round, so the store is
                    -- asked too.
                    _ <- waitForStoredContact bobSt alice (not . unconfirmedContact) 60000
                    keptUsed <- map fst <$> cardParks bobCfg (ikX25519Public bob)
                    stillParked <- waitFor 90000 (idParked entry slot)
                    stillFull <- parkedFull
                    assertEq "used card: slot kept in 16; stranger refused; resent gets in; slot kept once confirmed"
                        (True, True, True, True, True, True, True)
                        ( parked, importerParked && arrived && sent, kept == [ocToken own] && reparked
                        , either (const True) (const False) refused
                        , isJust accepted, keptUsed == [ocToken own] && stillParked, stillFull )
                _ -> assertEq "setup (card)" True False
        _ -> assertEq "setup (stores, fingerprint, relay on 19712)" True False
