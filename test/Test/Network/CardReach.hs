-- SPDX-License-Identifier: Apache-2.0
-- | Card-scoped first contact (WF-06, review R03; CONTACT-CARD.md section
-- 3): the card reach slot and its separation from the knock key, the
-- publication and the lookup over a real DHT service node (Noise IK over
-- TCP), a forged record and a wrong pin refused, the owner's consents
-- ('cardReachInputs') and one publication round.  The request itself, sent
-- to an address that is in no card, is hardening-tcp
-- (testCardRequestViaReachRecord).
module Test.Network.CardReach (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.Timeout (timeout)

import Test.TUI.Sim.Util (addTestContact, mkTestState)
import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.App.Defaults (connectTimeoutUs)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card (ContactCard(..), signContactCard)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Identity.Store (identityStoreSetCardToken)
import UmbraVox.Network.CardReach
import UmbraVox.Network.DHT
    ( DHTState(..), PresenceError, newDHTState, publishPresence, resolvePresence )
import UmbraVox.Network.DHT.Record (RecordError(..))
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types (DHTNode(..), defaultDHTConfig)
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

-- | A pairwise capability, as an invitation carries it (32 bytes).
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

runTests :: IO Bool
runTests = do
    hSetBuffering stdout LineBuffering
    putStrLn "Network.CardReach"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testCapability
        , testDHTLeg
        , testInputs
        ]
    pure (and results)

-- | A card of @seed@ (whose X25519 key is @xPub@) with no address (the
-- case of review R03).
cardOf :: BS.ByteString -> BS.ByteString -> BS.ByteString -> IO ContactCard
cardOf seed xPub tok = do
    mCard <- signContactCard seed xPub tok Nothing []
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

-- | A client node state and transport that know only the service node.
newClient :: DHTService -> IO (DHTState, DHTTransport)
newClient dsv = do
    ident <- genNodeIdentity
    transport <- newDHTTransport ident (tcpConnector connectTimeoutUs)
        defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
    st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
    _ <- insertNode (dhRoutingTable st) (serviceNode dsv)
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
            (stPub, tpPub) <- newClient dsv
            (stRes, tpRes) <- newClient dsv
            (stBad, tpBad) <- newClient dsv
            let cleanup = do
                    closeDHTTransport tpPub
                    closeDHTTransport tpRes
                    closeDHTTransport tpBad
                    stopDHTService dsv
            (`finally` cleanup) $ do
                ownerEd <- Ed25519FFI.ed25519PublicKey ownerSecret
                card <- cardOf ownerSecret ownerX token
                now <- floor <$> getPOSIXTime :: IO Word64
                mPub <- bounded "publish under the card's slot"
                    (publishCardReach stPub ownerSecret token ownerX (map DirectHint ourEndpoints) now
                        (dhtSendRPC tpPub))
                a <- assertEq "published under the card's slot (at least one peer asked)"
                    "stored" (case mPub of
                        Just (Right n) | n > 0 -> "stored"
                        other -> "not stored: " ++ show other)
                b <- assertEq "the holder finds the owner's addresses" (Just (Right (map DirectHint ourEndpoints)))
                    =<< bounded "resolve with the card" (resolveCardReach stRes card now (dhtSendRPC tpRes))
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
                        (either Left (Right . decodeHints)
                            <$> resolvePresence stRes ownerEd pairCapability now (dhtSendRPC tpRes))
                -- A forger who holds the card can write its slot (same
                -- capability, a later timestamp); the reader refuses the
                -- record at the pin, so nothing is dialled.
                _ <- bounded "a forged record in the same slot" $ do
                    _ <- publishCardReach stBad otherSecret token ownerX
                        [DirectHint (InvEndpoint "203.0.113.99" 9)] (now + 5) (dhtSendRPC tpBad)
                    threadDelay 300000
                f <- assertEq "a forged record gives nothing (the address is not dialled)" (Just False)
                    =<< found "resolve with the card after the forgery"
                        (resolveCardReach stRes card now (dhtSendRPC tpRes))
                -- A5 (2026-12-19): the record also names the relays the
                -- card's slot is parked at; a holder finds them with the
                -- addresses, and a record of relays alone is a record.
                let relay = RelayEntry "192.0.2.9" 19451 (BS.pack [50 .. 81])
                    withRelays = map DirectHint ourEndpoints ++ [ViaRelay relay]
                _ <- bounded "publish addresses and a relay" (threadDelay 300000
                    >> publishCardReach stPub ownerSecret token ownerX withRelays (now + 10) (dhtSendRPC tpPub))
                g <- assertEq "the holder finds the addresses and the relay" (Just (Right withRelays))
                    =<< bounded "resolve with the card (relays)" (resolveCardReach stRes card now (dhtSendRPC tpRes))
                _ <- bounded "publish relays alone" (threadDelay 300000
                    >> publishCardReach stPub ownerSecret token ownerX [ViaRelay relay] (now + 20)
                        (dhtSendRPC tpPub))
                h <- assertEq "a record of relays alone is found" (Just (Right [ViaRelay relay]))
                    =<< bounded "resolve with the card (relay alone)"
                        (resolveCardReach stRes card now (dhtSendRPC tpRes))
                i0 <- bounded "publish an empty record"
                    (publishCardReach stPub ownerSecret token ownerX [] now (dhtSendRPC tpPub))
                i <- assertEq "an empty record is refused"
                    (Just (Left (RecordMalformed "card reach: bad token, key or hints"))) i0
                pure (a && b && c && d && e1 && e2 && e3 && f && g && h && i)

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
    b <- assertEq "requests card without an advertised address or a relay: nothing"
        (Left "no advertised endpoint and no relay") =<< inputs
    writeIORef (cfgRelayEntries cfg) [relay]
    c <- assertEq "requests card with a relay but no card made: nothing" (Left "no contact card made yet") =<< inputs
    Just store <- readIORef (cfgIdentityStore cfg)
    _ <- identityStoreSetCardToken store token
    c2 <- assertEq "a relay and no address: the record names the relay" (Right ([], [relay], token, ikX25519Public ik))
        =<< shown inputs
    writeIORef (cfgAdvertisedEndpoints cfg) endpoints
    d <- assertEq "all consents given: the advertised addresses, the relay, the token and the owner's key"
        (Right (endpoints, [relay], token, ikX25519Public ik)) =<< shown inputs
    writeIORef (cfgPathMode cfg) DirectOnly
    writeIORef (cfgAdvertisedEndpoints cfg) []
    d2 <- assertEq "direct only: no relay is named (nothing is parked); with no address, nothing"
        (Left "no advertised endpoint and no relay") =<< inputs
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
            (stNode, tpNode) <- newClient dsv
            let cleanup = closeDHTTransport tpNode >> stopDHTService dsv
            (`finally` cleanup) $ do
                h <- bounded "publish round (all consents)" (publishCardReachRound cfg stNode tpNode)
                writeIORef (cfgRequestPolicy cfg) RequestsNone
                i <- bounded "publish round (requests none)" (publishCardReachRound cfg stNode tpNode)
                j <- assertEq "a round stores a record with the consents and nothing without"
                    (Just True, Just False) (h, i)
                pure (a && b && c && c2 && d && d2 && e && f && g && j)
