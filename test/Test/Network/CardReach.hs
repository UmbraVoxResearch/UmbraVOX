-- SPDX-License-Identifier: Apache-2.0
-- | Card-scoped first contact (WF-06, review R03; CONTACT-CARD.md section
-- 3): the card reach slot and its separation from the knock key, the
-- publication and the lookup over a real DHT service node (Noise IK over
-- TCP), a forged record and a wrong pin refused, the owner's consents
-- ('cardReachInputs') and one publication round.  The request itself, sent
-- to an address that is in no card, is hardening-tcp
-- (testCardRequestViaReachRecord).
--
-- WF-08 (2026-12-19): a learned address.  The @ObservedAddr@ request and
-- its reply (codec, malformed input, the reply over a real service node),
-- which observed addresses may be published, and one learning round with a
-- fake peer and a fake probe.  The probe itself, against a real listener,
-- and the record carrying the learned address are hardening-tcp
-- (testLearnedAddressPublished).
module Test.Network.CardReach (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Network.Socket as NS
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Word (Word64, Word8)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.Timeout (timeout)

import Test.TUI.Sim.Util (addTestContact, mkTestState)
import Test.Network.StemNet (stemNetNodes, withStemNet)
import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.App.CardUse (ReachTokens(..))
import UmbraVox.App.Defaults (connectTimeoutUs)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Identity.Cards (CardKind(..), NewCard(..), OwnCard(..))
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (CardDates(..), ContactCard(..), currentCardMinute, signContactCard)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Identity.CardLease (issueCardDates)
import UmbraVox.Identity.Store
    (identityStoreCancelCard, identityStoreNewCard, identityStoreSetCardToken)
import UmbraVox.Network.AddressLearn
    ( LearnInputs(..), askObservedAddress, learnAddress, publicObservedHost )
import UmbraVox.Network.CardReach
import UmbraVox.Network.DHT
    ( DHTState(..), PresenceError, handleMessage, handleMessageObserved, newDHTState
    , publishPresence, resolvePresence )
import UmbraVox.Network.DHT.Record (RecordError(..))
import UmbraVox.Network.DHT.RPC
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types (DHTMessage(..), DHTNode(..), NodeId(..), defaultDHTConfig, deriveNodeId)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.PresenceHint (PresenceHint(..), decodeHints, encodeHints)
import UmbraVox.Protocol.Knock (cardKnockKey)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.RuntimeNetwork (CardReachInputs(..), cardReachInputs, publishCardReachRound)
import UmbraVox.TUI.Types

dhtPort :: Int
dhtPort = 19231

-- | The service of the second leg (its own port, so a closed connection
-- of the first never holds it).
dhtPort2 :: Int
dhtPort2 = 19232

-- | The owner's Ed25519 seed and X25519 public key (as a card carries them).
ownerSecret :: BS.ByteString
ownerSecret = BS.pack [41 .. 72]

ownerX :: BS.ByteString
ownerX = BS.pack [101 .. 132]

-- | Another identity (a wrong pin, a forger).
otherSecret :: BS.ByteString
otherSecret = BS.pack [81 .. 112]

token :: BS.ByteString
token = BS.pack [7 .. 22]

ourEndpoints :: [InvEndpoint]
ourEndpoints = [InvEndpoint "203.0.113.7" 8443, InvEndpoint "198.51.100.4" 7854]

-- | A pairwise capability, as an acceptance notice carries it (32 bytes).
pairCapability :: BS.ByteString
pairCapability = BS.pack [51 .. 82]

-- | Bound for one leg of the test: a hang is reported, not waited out.
legLimitUs :: Int
legLimitUs = 60 * 1000000

bounded :: String -> IO a -> IO (Maybe a)
bounded label act = do
    putStrLn ("  ...: " ++ label)
    r <- timeout legLimitUs act
    case r of
        Nothing -> do
            putStrLn ("  FAIL: " ++ label ++ " did not finish within the bound")
            exitWith (ExitFailure 1)
        Just _ -> putStrLn ("  ...: " ++ label ++ " done")
    pure r

-- | Look again until the answer is @wanted@, for at most ten seconds: stores
-- are sent without an answer, so a record arrives a while after it was
-- handed over.  The last answer is returned.
lookUntil :: Eq a => a -> IO a -> IO a
lookUntil wanted look = go (100 :: Int)
  where
    go n = look >>= \got ->
        if got == wanted || n <= 0 then pure got else threadDelay 100000 >> go (n - 1)

runTests :: IO Bool
runTests = do
    hSetBuffering stdout LineBuffering
    putStrLn "Network.CardReach"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testCapability
        , testObservedCodec
        , testDHTLeg
        , testLearnPolicy
        , testInputs
        , testPersonalRecords
        ]
    pure (and results)

-- | One record while only the general card is live, else always eight made
-- alike, the fillers the same from round to round; every one is a record a
-- holder of its token reads, with the same hints.
testPersonalRecords :: IO Bool
testPersonalRecords = do
    st <- mkTestState
    ik <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    _ <- addTestContact st other
    let cfg = asConfig st
        hints = InvEndpoint "198.51.100.9" 7854
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    writeIORef (cfgAdvertisedEndpoints cfg) [hints]
    Just store <- readIORef (cfgIdentityStore cfg)
    _ <- identityStoreSetCardToken store token
    _ <- issueCardDates store token 14 >>= either (ioError . userError) pure
    let records = either (const []) (reachTokenList . criRecords) <$> cardReachInputs cfg
    alone <- records
    a <- assertEq "only the general card: one record, its own" [token] alone
    now <- currentCardMinute
    let new = identityStoreNewCard store now (NewCard "label" CardReusable 7)
            >>= either (ioError . userError . show) pure
    one <- new
    two <- new
    eight <- records
    again <- records
    b <- assertEq "with personal cards: eight records, the same next round, the live cards among them"
        (8, True, True, 8)
        (length eight, eight == again, all (`elem` eight) [token, ocToken one, ocToken two], length (nub eight))
    _ <- identityStoreCancelCard store (ocToken one) >>= either (ioError . userError . show) pure
    after <- records
    c <- assertEq "a cancelled card is left out; still eight" (8, False)
        (length after, ocToken one `elem` after)
    d <- publishedAlike cfg (ikX25519Public ik) after ik hints
    pure (a && b && c && d)

-- | One round over a real service: every token's record is stored and reads
-- the same.
publishedAlike :: AppConfig -> BS.ByteString -> [BS.ByteString] -> IdentityKey -> InvEndpoint -> IO Bool
publishedAlike cfg x tokens ik ep = do
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        svcCfg = (defaultDHTServiceConfig dhtPort3) { dscTransport = dtc }
    seed <- toByteString (ikEd25519Secret ik)
    ed <- Ed25519FFI.ed25519PublicKey seed
    r <- startDHTService svcCfg Nothing
    case r of
        Left why -> putStrLn ("  FAIL: DHT service did not start: " ++ why) >> pure False
        Right dsv -> do
            ran <- withStemNet dsv (19476, 19477) svcCfg $ \services -> do
                (stPub, tpPub) <- newClient services
                (stRes, tpRes) <- newClient services
                (`finally` (closeDHTTransport tpPub >> closeDHTTransport tpRes)) $ do
                    stored <- bounded "publish eight records" (publishCardReachRound cfg stPub tpPub)
                    now <- floor <$> getPOSIXTime :: IO Word64
                    let readBack t = do
                            card <- cardOf seed x t
                            fmap (either (const Nothing) Just) (resolveCardReach stRes card now (dhtSendRPC tpRes))
                        -- Stores are sent without an answer: ask until all
                        -- are there, up to a limit.
                        readAll :: Int -> IO [Maybe [PresenceHint]]
                        readAll tries = do
                            found8 <- mapM readBack tokens
                            if all isJust found8 || tries <= 0 then pure found8
                                else threadDelay 100000 >> readAll (tries - 1)
                    got <- readAll 100
                    assertEq "all eight are stored and read back alike"
                        (Just True, replicate 8 (Just [DirectHint ep]), BS.length ed)
                        (stored, got, 32)
            stopDHTService dsv
            pure (ran == Just True)

dhtPort3 :: Int
dhtPort3 = 19475

-- | A card of @seed@ (whose X25519 key is @xPub@) with no address (the
-- case of review R03).
cardOf :: BS.ByteString -> BS.ByteString -> BS.ByteString -> IO ContactCard
cardOf seed xPub tok = do
    mCard <- signContactCard seed xPub tok (CardDates 1 1441) Nothing [InvEndpoint "card.example" 443]
    maybe (ioError (userError "cardOf: not signed")) pure mCard

-- | The slot capability: 32 bytes, the same for the same card, another one
-- for another token or owner, never the knock key, nothing for bad input.
testCapability :: IO Bool
testCapability = do
    cap <- cardReachCapability token ownerX
    again <- cardReachCapability token ownerX
    otherToken <- cardReachCapability (BS.pack [8 .. 23]) ownerX
    otherOwner <- cardReachCapability token (BS.pack [102 .. 133])
    knock <- cardKnockKey token ownerX
    badToken <- cardReachCapability (BS.take 8 token) ownerX
    badOwner <- cardReachCapability token (BS.take 8 ownerX)
    a <- assertEq "capability is 32 bytes and deterministic" (Just (True, True))
        ((\c -> (BS.length c == 32, Just c == again)) <$> cap)
    b <- assertEq "another token or owner gives another capability; it is never the knock key"
        (Just True)
        ((\c t o k -> c /= t && c /= o && c /= k) <$> cap <*> otherToken <*> otherOwner <*> knock)
    c <- assertEq "a short token or key gives nothing" (Nothing, Nothing) (badToken, badOwner)
    pure (a && b && c)

serviceNode :: DHTService -> DHTNode
serviceNode dsv = DHTNode
    { dhtNodeId = dhSelfId (dsvState dsv)
    , dhtPublicKey = niPublic (dsvIdentity dsv)
    , dhtAddress = "127.0.0.1:" ++ show (dscPort (dsvConfig dsv))
    , dhtLastSeen = 0
    , dhtRTT = Nothing
    }

-- | A client node state and transport that know only the service nodes.
newClient :: [DHTService] -> IO (DHTState, DHTTransport)
newClient services = do
    ident <- genNodeIdentity
    transport <- newDHTTransport ident (tcpConnector connectTimeoutUs)
        defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
    st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
    mapM_ (insertNode (dhRoutingTable st)) (stemNetNodes services)
    pure (st, transport)

-- | One lookup under the bound: 'Just' whether it returned hints ('False'
-- is a refusal, which is what the negative cases want); 'Nothing' when it
-- did not finish, which fails every assertion it is compared in.
found :: String -> IO (Either PresenceError [PresenceHint]) -> IO (Maybe Bool)
found label act = fmap (either (const False) (const True)) <$> bounded label act

-- | Over a real DHT service: the owner publishes under the card's slot and
-- a holder finds the addresses with the card; a wrong pin (another
-- identity's key), another token (the slot of another card) and a forged
-- record (another identity's signature in the same slot) give nothing;
-- a private pairwise slot is another slot.
testDHTLeg :: IO Bool
testDHTLeg = do
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        cfg = (defaultDHTServiceConfig dhtPort) { dscTransport = dtc }
    r <- startDHTService cfg Nothing
    case r of
        Left e -> do
            putStrLn ("  FAIL: DHT service did not start: " ++ e)
            pure False
        Right dsv -> do
            -- Three nodes of three networks: a record is published only
            -- through such a set (N2).
            ran <- withStemNet dsv (19233, 19234) cfg $ \services -> do
              (stPub, tpPub) <- newClient services
              (stRes, tpRes) <- newClient services
              (stBad, tpBad) <- newClient services
              let cleanup = do
                      closeDHTTransport tpPub
                      closeDHTTransport tpRes
                      closeDHTTransport tpBad
              (`finally` cleanup) $ do
                  ownerEd <- Ed25519FFI.ed25519PublicKey ownerSecret
                  card <- cardOf ownerSecret ownerX token
                  now <- floor <$> getPOSIXTime :: IO Word64
                  mPub <- bounded "publish under the card's slot"
                      (publishCardReach stPub ownerSecret token ownerX (map DirectHint ourEndpoints) now
                          (dhtSendRPC tpPub))
                  a <- assertEq "published under the card's slot (at least one peer asked)"
                      "stored" (handed mPub)
                  b <- assertEq "the holder finds the owner's addresses" (Just (Right (map DirectHint ourEndpoints)))
                      =<< bounded "resolve with the card"
                          (lookUntil (Right (map DirectHint ourEndpoints))
                              (resolveCardReach stRes card now (dhtSendRPC tpRes)))
                  -- WF-08: over the real service, the node answers with the
                  -- address it saw the client come from (loopback here).
                  mObs <- bounded "ask the observed address"
                      (askObservedAddress (dhSelfId stRes) (dhtSendRPC tpRes) (serviceNode dsv))
                  b2 <- assertEq "the service answers with the loopback address it saw the client at"
                      (Just "127.0.0.1") (mObs >>= maybe Nothing observedAddrHost)
                  wrongPin <- cardOf otherSecret ownerX token
                  c <- assertEq "a card naming another identity opens nothing (pin refused)" (Just False)
                      =<< found "resolve with another identity's key"
                          (resolveCardReach stRes wrongPin now (dhtSendRPC tpRes))
                  otherCard <- cardOf ownerSecret ownerX (BS.pack [8 .. 23])
                  d <- assertEq "the slot of another card holds nothing" (Just False)
                      =<< found "resolve with another token"
                          (resolveCardReach stRes otherCard now (dhtSendRPC tpRes))
                  -- A private pairwise slot is another derivation: the record
                  -- stored under it is found by its capability, not by the card.
                  let pairHints = [DirectHint (InvEndpoint "192.0.2.1" 1)]
                      pairPayload = encodeHints pairHints
                  mPair <- bounded "publish under a pairwise capability" $ case pairPayload of
                      Nothing -> pure (Left (RecordMalformed "hints"))
                      Just p -> publishPresence stPub ownerSecret pairCapability p now (dhtSendRPC tpPub)
                  e1 <- assertEq "the pairwise record is stored" (Just (Right ()))
                      (Just (maybe (Left (RecordMalformed "not finished")) (fmap (const ())) mPair))
                  e2 <- assertEq "and the card still opens its own record, not the pairwise one"
                      (Just (Right (map DirectHint ourEndpoints)))
                      =<< bounded "resolve with the card again"
                          (resolveCardReach stRes card now (dhtSendRPC tpRes))
                  e3 <- assertEq "the pairwise record opens under its own capability"
                      (Just (Right (Just pairHints)))
                      =<< bounded "resolve the pairwise capability"
                          (lookUntil (Right (Just pairHints)) (either Left (Right . decodeHints)
                              <$> resolvePresence stRes ownerEd pairCapability now (dhtSendRPC tpRes)))
                  -- A forger who holds the card can write its slot (same
                  -- capability, a later timestamp); the reader refuses that
                  -- record at the pin.  A node the forgery has not reached
                  -- still gives the owner's record (A111), so the lookup
                  -- finds that or nothing, never the forged address.
                  mForged <- bounded "a forged record in the same slot" $
                      publishCardReach stBad otherSecret token ownerX
                          [DirectHint (InvEndpoint "203.0.113.99" 9)] (now + 5) (dhtSendRPC tpBad)
                          <* threadDelay 300000
                  f0 <- assertEq "the forged record was handed to a successor" "stored" (handed mForged)
                  after <- bounded "resolve with the card after the forgery"
                      (resolveCardReach stRes card now (dhtSendRPC tpRes))
                  putStrLn ("  ...: found after the forgery: " ++ show after)
                  f1 <- assertEq "a forged record is never used (nothing, or the owner's own addresses)" True
                      (case after of
                          Just (Right hints) -> hints == map DirectHint ourEndpoints
                          Just (Left _) -> True
                          Nothing -> False)
                  let f = f0 && f1
                  -- A5 (2026-12-19): the record also names the relays the
                  -- card's slot is parked at; a holder finds them with the
                  -- addresses, and a record of relays alone is a record.
                  let relay = RelayEntry "192.0.2.9" 19451 (BS.pack [50 .. 81])
                      withRelays = map DirectHint ourEndpoints ++ [ViaRelay relay]
                  mRelays <- bounded "publish addresses and a relay" (threadDelay 300000
                      >> publishCardReach stPub ownerSecret token ownerX withRelays (now + 10) (dhtSendRPC tpPub))
                  g0 <- assertEq "the record with the relay was handed to a successor" "stored" (handed mRelays)
                  g <- assertEq "the holder finds the addresses and the relay" (Just (Right withRelays))
                      =<< bounded "resolve with the card (relays)"
                          (lookUntil (Right withRelays) (resolveCardReach stRes card now (dhtSendRPC tpRes)))
                  mAlone <- bounded "publish relays alone" (threadDelay 300000
                      >> publishCardReach stPub ownerSecret token ownerX [ViaRelay relay] (now + 20)
                          (dhtSendRPC tpPub))
                  h0 <- assertEq "the record of relays alone was handed to a successor" "stored" (handed mAlone)
                  h <- assertEq "a record of relays alone is found" (Just (Right [ViaRelay relay]))
                      =<< bounded "resolve with the card (relay alone)"
                          (lookUntil (Right [ViaRelay relay])
                              (resolveCardReach stRes card now (dhtSendRPC tpRes)))
                  i0 <- bounded "publish an empty record"
                      (publishCardReach stPub ownerSecret token ownerX [] now (dhtSendRPC tpPub))
                  i <- assertEq "an empty record is refused"
                      (Just (Left (RecordMalformed "card reach: bad token, key or hints"))) i0
                  pure (a && b && b2 && c && d && e1 && e2 && e3 && f && g0 && g && h0 && h && i)
            stopDHTService dsv
            pure (ran == Just True)

-- | What a publication came to: "stored" once a successor took it.
handed :: Maybe (Either RecordError Int) -> String
handed (Just (Right n)) | n > 0 = "stored"
handed other = "not stored: " ++ show other

-- | A peer of a fake routing table: its id is the hash of its key, so it is
-- dialable, and the round may ask it.
peerOf :: Word8 -> IO DHTNode
peerOf n = do
    let key = BS.replicate 32 n
    nid <- deriveNodeId key
    pure DHTNode
        { dhtNodeId = nid, dhtPublicKey = key, dhtAddress = "192.0.2." ++ show n ++ ":1"
        , dhtLastSeen = 0, dhtRTT = Nothing }

-- | A fake sender: answers 'ObservedAddr' from @answers@ (anything else,
-- and a peer with no answer, gets nothing) and records who was asked.
fakeSend :: Map.Map NodeId BS.ByteString -> IORef [NodeId] -> DHTNode -> DHTMessage -> IO (Maybe DHTMessage)
fakeSend answers asked peer msg = do
    modifyIORef' asked (++ [dhtNodeId peer])
    pure $ case msg of
        ObservedAddr _ -> ObservedAddrReply (dhtNodeId peer) <$> Map.lookup (dhtNodeId peer) answers
        _ -> Nothing

-- | The learning policy with a fake peer and a fake probe: what is asked,
-- what is refused before any dial, what is probed and in which order.
testLearnPolicy :: IO Bool
testLearnPolicy = do
    p1 <- peerOf 1
    p2 <- peerOf 2
    p3 <- peerOf 3
    let self = NodeId (BS.replicate 32 9)
        inputs = LearnInputs { liSelfId = self, liPort = 7777, liAllowLoopback = False }
        v4 a b c d = encodeObservedAddr observedAddrV4 (BS.pack [a, b, c, d])
        v6 = encodeObservedAddr observedAddrV6
        pub = v4 8 8 8 8
        answersFor = Map.fromList . zip (map dhtNodeId [p1, p2, p3])
    -- Which observed addresses may be published.
    let host = publicObservedHost False
        hostL = publicObservedHost True
        v6bytes = BS.pack
    a <- assertEq "a public IPv4 address is a candidate" (Just "8.8.8.8") (host pub)
    a2 <- assertEq "an IPv6 address is rendered in eight groups" (Just "2001:4860:4860:0:0:0:0:8888")
        (host (v6 (v6bytes [0x20, 0x01, 0x48, 0x60, 0x48, 0x60, 0, 0, 0, 0, 0, 0, 0, 0, 0x88, 0x88])))
    b <- assertEq "private, CGNAT, link-local, documentation and multicast addresses are refused"
        (replicate 7 Nothing)
        (map host [ v4 10 1 2 3, v4 192 168 1 5, v4 100 64 1 1, v4 169 254 1 1, v4 192 0 2 1
                  , v4 203 0 113 7, v4 224 0 0 1 ])
    c <- assertEq "loopback, unique-local, link-local, documentation and multicast IPv6 are refused; :: and ::1 too"
        (replicate 6 Nothing)
        (map host [ v6 (v6bytes ([0xfe, 0x80] ++ replicate 14 1)), v6 (v6bytes ([0xfc, 0x00] ++ replicate 14 1))
                  , v6 (v6bytes ([0x20, 0x01, 0x0d, 0xb8] ++ replicate 12 0)), v6 (v6bytes (0xff : replicate 15 1))
                  , v6 (BS.replicate 16 0), v6 (v6bytes (replicate 15 0 ++ [1])) ])
    d <- assertEq "loopback only where allowed (tests)" (Nothing, Just "127.0.0.1", Nothing)
        (host (v4 127 0 0 1), hostL (v4 127 0 0 1), hostL (v4 10 0 0 1))
    e <- assertEq "a malformed observed address is no candidate" (Nothing, Nothing)
        (host (BS.pack [0x04, 1, 2, 3]), host (BS.pack [0x07, 1, 2, 3, 4]))
    -- The request and its parsing.
    let askWith reply = askObservedAddress self (\_ _ -> pure (Just reply)) p1
    f1 <- askWith (ObservedAddrReply (dhtNodeId p1) pub)
    f2 <- askWith (ObservedAddrReply self pub)
    f3 <- askWith (ObservedAddrReply (dhtNodeId p1) (BS.pack [0x04, 1]))
    f <- assertEq "a reply from the peer itself with a well-formed address is taken; another sender or a bad one is not"
        (Just pub, Nothing, Nothing) (f1, f2, f3)
    -- One round.
    probed <- newIORef []
    asked <- newIORef []
    let probe ep = modifyIORef' probed (++ [invHost ep]) >> pure (Right ())
        probeFail ep = modifyIORef' probed (++ [invHost ep]) >> pure (Left "connection refused")
        run as = learnAddress inputs [p1, p2, p3] (fakeSend as asked)
    g0 <- run (answersFor [v4 10 1 2 3, v4 203 0 113 7, pub]) probe
    g0p <- readIORef probed
    g <- assertEq "two refused answers, then the public one probed and learned on our port"
        (Right (InvEndpoint "8.8.8.8" 7777), ["8.8.8.8"]) (g0, g0p)
    writeIORef probed []
    h0 <- run (answersFor [pub, v4 1 1 1 1, v4 9 9 9 9]) probeFail
    h0p <- readIORef probed
    h <- assertEq "a probe failure tries the next observer; all failed says why, nothing learned"
        (Left "the address did not verify: connection refused", ["8.8.8.8", "1.1.1.1", "9.9.9.9"]) (h0, h0p)
    writeIORef probed []
    i0 <- run (answersFor [pub `BS.append` BS.singleton 0]) probe
    i0p <- readIORef probed
    i <- assertEq "an address with trailing bytes is refused by the codec before any probe"
        (Left "no publishable address was observed", []) (i0, i0p)
    j0 <- learnAddress inputs [] (fakeSend Map.empty asked) probe
    j <- assertEq "no peer to ask" (Left "no DHT peer to ask") j0
    k0 <- learnAddress inputs { liAllowLoopback = True } [p1] (fakeSend (answersFor [v4 127 0 0 1]) asked) probe
    k <- assertEq "with loopback allowed (tests) the loopback observation is a candidate"
        (Right (InvEndpoint "127.0.0.1" 7777)) k0
    askedAll <- readIORef asked
    l <- assertEq "every round asked its observers in turn, stopping at the address learned"
        (concatMap (map dhtNodeId) [[p1, p2, p3], [p1, p2, p3], [p1, p2, p3], [p1]]) askedAll
    pure (a && a2 && b && c && d && e && f && g && h && i && j && k && l)

-- | WF-08: the @ObservedAddr@ request and its reply: round trips, malformed
-- and oversize input, the reply a transport without an address gives, and
-- the address of a TCP peer rendered and refused by shape.
testObservedCodec :: IO Bool
testObservedCodec = do
    let nid = NodeId (BS.replicate 32 5)
        v4 = encodeObservedAddr observedAddrV4 (BS.pack [198, 51, 100, 4])
        v6 = encodeObservedAddr observedAddrV6 (BS.pack ([0x20, 0x01, 0x48, 0x60] ++ replicate 12 0xab))
        roundTrip m = decodeDHTMessage (encodeDHTMessage m)
    a <- assertEq "ObservedAddr and its reply (v4, v6) round trip"
        [ Just (ObservedAddr nid), Just (ObservedAddrReply nid v4), Just (ObservedAddrReply nid v6) ]
        (map roundTrip [ObservedAddr nid, ObservedAddrReply nid v4, ObservedAddrReply nid v6])
    b <- assertEq "a bad family, a wrong length, trailing bytes, a short message and an oversize one do not decode"
        (replicate 5 Nothing)
        ( [ decodeDHTMessage (BS.pack (0x0B : replicate 32 5 ++ [5, 0x07, 1, 2, 3, 4]))
          , decodeDHTMessage (BS.pack (0x0B : replicate 32 5 ++ [3, 0x04, 1, 2, 3]))
          , decodeDHTMessage (BS.pack (0x0B : replicate 32 5 ++ [5, 0x04, 1, 2, 3, 4, 0]))
          , decodeDHTMessage (BS.pack (0x0A : replicate 31 5))
          , decodeDHTMessage (BS.concat [encodeDHTMessage (ObservedAddr nid), BS.replicate 4096 0]) ] )
    st <- newDHTState defaultDHTConfig (BS.replicate 32 1) Nothing
    c0 <- handleMessageObserved st (ObservedAddr (dhSelfId st)) Nothing (Just v4) 1000
    c1 <- handleMessageObserved st (ObservedAddr (dhSelfId st)) Nothing Nothing 1000
    c2 <- handleMessage st (ObservedAddr (dhSelfId st)) 1000
    c <- assertEq "a transport that knows the address answers it; one that does not, and handleMessage, answer nothing"
        (Just (ObservedAddrReply (dhSelfId st) v4), Nothing, Nothing) (c0, c1, c2)
    d0 <- handleMessageObserved st (ObservedAddrReply (dhSelfId st) v4) Nothing (Just v4) 1000
    d <- assertEq "a reply needs no reply" Nothing d0
    let sockV4 = NS.SockAddrInet 5000 (NS.tupleToHostAddress (203, 0, 113, 9))
        sockV6 = NS.SockAddrInet6 5000 0 (NS.tupleToHostAddress6 (0x2001, 0x4860, 0, 0, 0, 0, 0, 0x8888)) 0
        sockUnix = NS.SockAddrUnix "/tmp/x"
    e <- assertEq "a peer's address: its raw bytes; rendered as an IP literal; other families are nothing"
        ( Just (ObservedAddrReply nid (encodeObservedAddr observedAddrV4 (BS.pack [203, 0, 113, 9])))
        , Just "203.0.113.9", Just "2001:4860:0:0:0:0:0:8888", Nothing )
        ( (\raw -> ObservedAddrReply nid raw) <$> observedAddrOf sockV4
        , observedAddrOf sockV4 >>= observedAddrHost
        , observedAddrOf sockV6 >>= observedAddrHost
        , observedAddrOf sockUnix )
    let v6host = maybe "?" id (observedAddrOf sockV6 >>= observedAddrHost)
    f <- assertEq "a rendered IPv6 host parses back as a bracketed address" (Just ("2001:4860:0:0:0:0:0:8888", 7777))
        (parseHostPort ("[" ++ v6host ++ "]:7777"))
    pure (a && b && c && d && e && f)

-- | The owner's consents: nothing is published by default (requests none),
-- nor without an advertised address or a relay, nor without a card, nor
-- with relay-only, offline or a lock; with all of them the inputs name the
-- advertised addresses and the relays the card's slot is parked at (none
-- in direct only).  One round over a real service stores a record only
-- then.
testInputs :: IO Bool
testInputs = do
    st <- mkTestState
    ik <- genIdentity
    other <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    _ <- addTestContact st other
    let cfg = asConfig st
        endpoints = [InvEndpoint "198.51.100.9" 7854]
        relay = RelayEntry "192.0.2.9" 19451 (BS.pack [1 .. 32])
        inputs = cardReachInputs cfg
        shown = fmap (fmap (\i -> (criEndpoints i, criRelays i, criToken i, criX25519 i)))
    a <- assertEq "requests none (the default): nothing is published for card holders"
        (Left "requests are not set to card") =<< inputs
    writeIORef (cfgRequestPolicy cfg) RequestsCard
    b <- assertEq "requests card without an advertised or learned address or a relay: nothing"
        (Left "no address to publish and no relay") =<< inputs
    writeIORef (cfgRelayEntries cfg) [relay]
    c <- assertEq "requests card with a relay but no card made: nothing" (Left "no contact card made yet") =<< inputs
    Just store <- readIORef (cfgIdentityStore cfg)
    _ <- identityStoreSetCardToken store token
    _ <- issueCardDates store token 14 >>= either (ioError . userError) pure
    c2 <- assertEq "a relay and no address: the record names the relay" (Right ([], [relay], token, ikX25519Public ik))
        =<< shown inputs
    -- WF-08: an address learned from the DHT is published when none is
    -- advertised; an advertised one wins over it.
    let learned = InvEndpoint "198.51.100.10" 7855
    writeIORef (cfgLearnedEndpoint cfg) (Just learned)
    c3 <- assertEq "a learned address and no advertised one: the record names it"
        (Right ([learned], [relay], token, ikX25519Public ik)) =<< shown inputs
    writeIORef (cfgAdvertisedEndpoints cfg) endpoints
    d <- assertEq "all consents given: the advertised addresses (over a learned one), the relay, the token and \
\the owner's key"
        (Right (endpoints, [relay], token, ikX25519Public ik)) =<< shown inputs
    writeIORef (cfgLearnedEndpoint cfg) Nothing
    writeIORef (cfgPathMode cfg) DirectOnly
    writeIORef (cfgAdvertisedEndpoints cfg) []
    let learnedOnly = InvEndpoint "198.51.100.10" 7855
    writeIORef (cfgLearnedEndpoint cfg) (Just learnedOnly)
    d1 <- assertEq "direct only with a learned address: it is named, no relay"
        (Right ([learnedOnly], [], token, ikX25519Public ik)) =<< shown inputs
    writeIORef (cfgLearnedEndpoint cfg) Nothing
    d2 <- assertEq "direct only: no relay is named (nothing is parked); with no address, nothing"
        (Left "no address to publish and no relay") =<< inputs
    writeIORef (cfgPathMode cfg) DirectFirst
    writeIORef (cfgAdvertisedEndpoints cfg) endpoints
    writeIORef (cfgRelayOnly cfg) True
    e <- assertEq "relay-only: nothing goes to the DHT" (Left "relay-only") =<< inputs
    writeIORef (cfgRelayOnly cfg) False
    writeIORef (cfgOffline cfg) True
    f <- assertEq "offline: nothing" (Left "offline") =<< inputs
    writeIORef (cfgOffline cfg) False
    writeIORef (cfgLocked cfg) True
    g <- assertEq "locked: nothing" (Left "locked") =<< inputs
    writeIORef (cfgLocked cfg) False
    -- A round over a real service (its own port): stored with the
    -- consents, not without.
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
    r <- startDHTService (defaultDHTServiceConfig dhtPort2) { dscTransport = dtc } Nothing
    case r of
        Left why -> putStrLn ("  FAIL: DHT service did not start: " ++ why) >> pure False
        Right dsv -> do
            ran <- withStemNet dsv (19239, 19240)
                    (defaultDHTServiceConfig dhtPort2) { dscTransport = dtc } $ \services -> do
              (stNode, tpNode) <- newClient services
              (`finally` closeDHTTransport tpNode) $ do
                h <- bounded "publish round (all consents)" (publishCardReachRound cfg stNode tpNode)
                writeIORef (cfgRequestPolicy cfg) RequestsNone
                i <- bounded "publish round (requests none)" (publishCardReachRound cfg stNode tpNode)
                j <- assertEq "a round stores a record with the consents and nothing without"
                    (Just True, Just False) (h, i)
                pure (a && b && c && c2 && c3 && d && d1 && d2 && e && f && g && j)
            stopDHTService dsv
            pure (ran == Just True)
