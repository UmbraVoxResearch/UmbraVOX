-- SPDX-License-Identifier: Apache-2.0
-- | Contact cards (owner decision 2026-12-18; doc/recovery/CONTACT-CARD.md):
-- signed, strict, bounded, and a card signature is never valid without its
-- domain label.
module Test.Identity.Card (runTests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import Control.Exception (IOException, try)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)

import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Card
import UmbraVox.Identity.CardAddress (HostClass(..), classifyHost, guardedCardHost, privateTargets, recordRelayRoutes)
import UmbraVox.Identity.Link (LinkError(..), LinkKind(..), decodeLinkAs, encodeLink, linkMaxPayload)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Identity.Pin (InvEndpoint(..), identityFingerprint, toHex)

runTests :: IO Bool
runTests = do
    putStrLn "Identity.Card"
    putStrLn (replicate 40 '-')
    ik <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    edSec <- toByteString (ikEd25519Secret ik)
    let token = BS.replicate 16 5
        eps = [InvEndpoint "198.51.100.7" 7853, InvEndpoint "card.example" 443]
    mCard <- signContactCard edSec (ikX25519Public ik) token dates (Just "Alice") eps
    case mCard of
        Nothing -> putStrLn "  FAIL: signContactCard" >> pure False
        Just card -> and <$> sequence
            [ testRoundTrip ik card
            , testTamper card
            , testLabelRequired edSec card
            , testBounds edSec ik token
            , testDates edSec ik token
            , testHostile edSec card
            , testHosts
            , testGuardedLookup
            , testRecordRelays, testPrivateTargets
            , testRelays edSec ik token
            , testOldAndKind edSec card
            ]

dates :: CardDates
dates = CardDates 29000000 29020000

-- | Encode, decode and the URI give back the card; its fingerprint is the
-- identity's.
testRoundTrip :: IdentityKey -> ContactCard -> IO Bool
testRoundTrip ik card = do
    Just bs <- pure (encodeContactCard card)
    Just uri <- pure (contactCardURI card)
    decoded <- decodeContactCard bs
    parsed <- parseContactCardURI ("  " ++ take 20 uri ++ "\r\n " ++ drop 20 uri ++ " ")
    fp <- cardFingerprint card
    want <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    assertEq "card round trip (bytes, URI with spaces), fingerprint of the identity"
        (Just card, Just card, True, True)
        (decoded, parsed, fp == want && fp /= Nothing, BS.length bs <= cardMaxSize)

-- | Any changed byte, a cut, a trailing byte or another prefix is refused.
testTamper :: ContactCard -> IO Bool
testTamper card = do
    Just bs <- pure (encodeContactCard card)
    let flipAt i = BS.take i bs <> BS.singleton (BS.index bs i + 1) <> BS.drop (i + 1) bs
        positions = [0, 6, 7, 40, 80, 88, 92, 100, BS.length bs - 1]
    flipped <- mapM (decodeContactCard . flipAt) positions
    cut <- decodeContactCard (BS.take (BS.length bs - 1) bs)
    trailing <- decodeContactCard (bs <> BS.singleton 0)
    invite <- parseContactCardURI ("umbravox://invite#" ++ toHex bs)
    hex <- parseContactCardURI ("umbravox://card#" ++ toHex bs)
    assertEq "a flipped byte, a cut, a trailing byte or an invitation prefix is refused"
        (replicate (length positions) Nothing, Nothing, Nothing, Nothing, Nothing)
        (flipped, cut, trailing, invite, hex)

-- | A signature over the body without the domain label does not verify.
testLabelRequired :: BS.ByteString -> ContactCard -> IO Bool
testLabelRequired edSec card = do
    Just bs <- pure (encodeContactCard card)
    let body = BS.take (BS.length bs - 64) bs
    unlabelled <- Ed25519FFI.ed25519Sign edSec body
    r <- decodeContactCard (body <> unlabelled)
    assertEq "a card signed without the label is refused"
        (Nothing, C8.pack "UmbraVOX-card-v3") (r, cardSignatureLabel)

-- | More than four endpoints, a short token or an unprintable name give
-- no card.
testBounds :: BS.ByteString -> IdentityKey -> BS.ByteString -> IO Bool
testBounds edSec ik token = do
    let five = [ InvEndpoint ("h" ++ show i) 1 | i <- [1 .. 5 :: Int] ]
    tooMany <- signContactCard edSec (ikX25519Public ik) token dates Nothing five
    shortToken <- signContactCard edSec (ikX25519Public ik) (BS.take 8 token) dates Nothing []
    badName <- signContactCard edSec (ikX25519Public ik) token dates (Just "a\nb") []
    nothing <- signContactCard edSec (ikX25519Public ik) token dates Nothing []
    noName <- signContactCard edSec (ikX25519Public ik) token dates Nothing [InvEndpoint "h" 1]
    assertEq "five endpoints, a short token, a bad name or no way in refused; no name is fine"
        (Nothing, Nothing, Nothing, Nothing, True)
        (tooMany, shortToken, badName, nothing, maybe False (const True) noName)

-- | At most 90 days, expiry after issue; the clock window is 10 minutes.
testDates :: BS.ByteString -> IdentityKey -> BS.ByteString -> IO Bool
testDates edSec ik token = do
    let sign d = signContactCard edSec (ikX25519Public ik) token d Nothing [InvEndpoint "h" 1]
        day = 1440
    long <- sign (CardDates 1000 (1000 + 90 * day + 1))
    most <- sign (CardDates 1000 (1000 + 90 * day))
    backwards <- sign (CardDates 1000 1000)
    a <- assertEq "over 90 days or no time at all gives no card" (Nothing, True, Nothing)
        (long, maybe False (const True) most, backwards)
    let d = CardDates 5000 6000
    b <- assertEq "expired and future-dated, past the ten minutes"
        [Nothing, Just CardExpired, Nothing, Just CardFromFuture]
        (map (`cardDateProblem` d) [6010, 6011, 4990, 4989])
    pure (a && b)

-- | Validly signed cards a hostile signer could make: another network or
-- version, a terminal escape in the name or a host, an over-long lifetime,
-- and a link over the limit.
testHostile :: BS.ByteString -> ContactCard -> IO Bool
testHostile edSec card = do
    Just bs <- pure (encodeContactCard card)
    let body = BS.take (BS.length bs - 64) bs
        resign b = do
            sig <- Ed25519FFI.ed25519Sign edSec (cardSignatureLabel <> b)
            decodeContactCard (b <> sig)
        setByte i v = BS.take i body <> BS.singleton v <> BS.drop (i + 1) body
        swap from to = let (l, r) = BS.breakSubstring (C8.pack from) body
                       in l <> C8.pack to <> BS.drop (length from) r
    same <- resign body
    a <- assertEq "the re-signed original decodes" (Just (ccName card)) (ccName <$> same)
    bad <- mapM resign
        [ setByte 6 1, setByte 7 2, setByte 92 0xff, swap "Alice" "Al\ESCce"
        , swap "card.example" "card\ESCexample", swap "198.51.100.7" "224.51.100.7"
        , swap "198.51.100.7" "127.51.100.7" ]
    b <- assertEq "network, version, lifetime, escapes, multicast and loopback refused"
        (replicate 7 Nothing) bad
    let long = "umbravox://card#" ++ replicate 100000 'A'
    r <- parseContactCardURI long
    c <- assertEq "an over-long link is refused before decoding" (Nothing, Left LinkTooLong)
        (r, decodeLinkAs LinkCard long)
    pure (a && b && c)

testHosts :: IO Bool
testHosts = assertEq "what each host is"
    (map snd table) (map (classifyHost . fst) table)
  where
    table =
        [ ("198.51.100.7", HostPublic), ("10.1.2.3", HostLocal), ("172.31.0.1", HostLocal)
        , ("192.168.0.1", HostLocal), ("169.254.1.1", HostLocal), ("100.64.0.1", HostLocal)
        , ("100.128.0.1", HostPublic), ("127.0.0.1", HostLoopback), ("0.0.0.0", HostRefused)
        , ("239.0.0.1", HostRefused), ("255.255.255.255", HostRefused), ("127.1", HostRefused)
        , ("2130706433", HostRefused), ("0x7f.1", HostRefused), ("010.0.0.1", HostRefused)
        , ("::1", HostLoopback), ("::", HostRefused), ("ff02::1", HostRefused), ("fd00::1", HostLocal)
        , ("fe80::1", HostLocal), ("2001:db8::1", HostPublic), ("::ffff:10.0.0.1", HostLocal)
        , ("0:0:0:0:0:ffff:7f00:1", HostLoopback), ("1::2::3", HostRefused)
        , ("card.example", HostName), ("nas.local", HostLocal), ("LocalHost.", HostLoopback)
        -- R2: addresses that carry an IPv4 one are judged by it.
        , ("2002:0a00:0001::1", HostLocal), ("2002:7f00:0001::", HostLoopback), ("2002:e000:0001::", HostRefused)
        , ("2002:c633:6407::1", HostPublic), ("64:ff9b::10.0.0.1", HostLocal), ("64:ff9b::7f00:1", HostLoopback)
        , ("64:ff9b::198.51.100.7", HostPublic), ("64:ff9b:1::198.51.100.7", HostLocal)
        , ("::10.0.0.1", HostRefused), ("::198.51.100.7", HostRefused), ("2001:0:4136:e378::1", HostRefused)
        , ("fec0::1", HostLocal) ]

-- | R1: with the guard closed the card's host is not looked up.
testGuardedLookup :: IO Bool
testGuardedLookup = do
    looked <- newIORef (0 :: Int)
    let resolve _ = modifyIORef' looked (+ 1) >> pure (Just "198.51.100.7")
        closed = ioError (userError "closed")
    r <- try (guardedCardHost closed resolve "card.example") :: IO (Either IOException String)
    n <- readIORef looked
    a <- assertEq "guard closed: no lookup, nothing to dial" (True, 0) (either (const True) (const False) r, n)
    h <- guardedCardHost (pure ()) resolve "card.example"
    lit <- try (guardedCardHost (pure ()) resolve "0.0.0.0") :: IO (Either IOException String)
    b <- assertEq "guard open: the name's address; a refused literal is not dialled"
        ("198.51.100.7", True) (h, either (const True) (const False) lit)
    pure (a && b)

-- | R3: a relay named by the card owner's record is not dialled at a local
-- or refused host unless the user configured that same relay.
testRecordRelays :: IO Bool
testRecordRelays = do
    looked <- newIORef (0 :: Int)
    let key n = BS.replicate 32 n
        at h = RelayEntry h 7000 (key 1)
        mine = at "10.77.0.9"
        public name = if name == "far.example" then Just "198.51.100.8" else Nothing
        resolve name = modifyIORef' looked (+ 1) >> pure (public name)
        record = [ mine, RelayEntry "10.77.0.9" 7000 (key 2), at "192.168.1.1", at "127.0.0.1", at "0.0.0.0"
                 , at "224.0.0.1", at "127.1", at "198.51.100.7", at "far.example", at "near.example" ]
    used <- recordRelayRoutes (pure True) resolve [mine] record
    a <- assertEq "only the configured, the public and the publicly resolving relays"
        [mine, at "198.51.100.7", at "198.51.100.8"] used
    writeIORef looked 0
    shut <- recordRelayRoutes (pure False) resolve [mine] record
    n <- readIORef looked
    b <- assertEq "guard closed: the user's own relay only, and no lookup" ([mine], 0) (shut, n)
    pure (a && b)

testPrivateTargets :: IO Bool
testPrivateTargets = do
    let at h n = RelayEntry h 7000 (BS.replicate 32 n)
        own = at "198.51.100.1" 1
        theirs = [ at "10.0.0.9" 1, at "198.51.100.7" 2, at "far.example" 3, at "127.0.0.1" 4
                 , at "192.168.1.1" 5 ]
    a <- assertEq "our entry for our key, a public number, no name, nothing local"
        [own, at "198.51.100.7" 2] (privateTargets False [own] theirs)
    b <- assertEq "a name stays behind a proxy"
        [own, at "198.51.100.7" 2, at "far.example" 3] (privateTargets True [own] theirs)
    pure (a && b)

relayAt :: String -> CardRelay
relayAt host = CardRelay host 443 (BS.replicate 32 1) (BS.replicate 32 0)

-- | Relays: one or two, no key twice, within bounds; the longest card is
-- exactly the limit and the link's limit.
testRelays :: BS.ByteString -> IdentityKey -> BS.ByteString -> IO Bool
testRelays edSec ik token = do
    let sign relays = signCardFor edSec (ikX25519Public ik) token dates Nothing (CardOffer CardOneUse relays) []
        one = relayAt "relay.example"
        two = one { crKey = BS.replicate 32 2 }
    good <- sign [one, two]
    decoded <- maybe (pure Nothing) decodeContactCard (good >>= encodeContactCard)
    a <- assertEq "two relays and no address round trip" (True, good) (good /= Nothing, decoded)
    bad <- mapM sign
        [ [], [one, one], [one, two, two { crKey = BS.replicate 32 3 }], [relayAt (replicate 81 'h')]
        , [one { crPort = 0 }], [one { crKey = BS.empty }], [one { crAnnounce = BS.replicate 31 0 }] ]
    b <- assertEq "no way in, a key twice and every bad field refused" (replicate 7 Nothing) bad
    let long = relayAt (replicate cardMaxHost 'h')
        eps = replicate cardMaxEndpoints (InvEndpoint (replicate cardMaxHost 'e') 1)
    full <- signCardFor edSec (ikX25519Public ik) token dates (Just (replicate 64 'n'))
                (CardOffer CardReusable [long, long { crKey = BS.replicate 32 2 }]) eps
    c <- assertEq "the longest card is the limit" (Just cardMaxSize)
            (BS.length <$> (full >>= encodeContactCard))
    d <- assertEq "which is the link's limit" cardMaxSize (linkMaxPayload LinkCard)
    pure (and [a, b, c, d])

-- | A version 2 card has an error of its own; a kind byte other than 0 or 1
-- is refused; every cut is refused.
testOldAndKind :: BS.ByteString -> ContactCard -> IO Bool
testOldAndKind edSec card = do
    Just bs <- pure (encodeContactCard card)
    let body = BS.take (BS.length bs - 64) bs
        setByte i v = BS.take i body <> BS.singleton v <> BS.drop (i + 1) body
        resign b = (b <>) <$> Ed25519FFI.ed25519Sign edSec (cardSignatureLabel <> b)
        readIt b = maybe (pure (Left CardUnreadable)) readContactCard (encodeLink LinkCard b)
    old <- resign (setByte 6 2) >>= readIt
    a <- assertEq "version 2 is an older version" (Left CardOldVersion) old
    kind <- resign (setByte 96 2) >>= readIt
    b <- assertEq "a kind of 2 is refused" (Left CardUnreadable) kind
    cuts <- mapM (\n -> decodeContactCard (BS.take n bs)) [0 .. BS.length bs - 1]
    c <- assertEq "every cut is refused" True (all (== Nothing) cuts)
    pure (and [a, b, c])
