-- SPDX-License-Identifier: Apache-2.0
-- | The entry code, with hostile inputs.
module Test.Identity.EntryCode (runTests) where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Word (Word64)

import Test.Util (assertEq)
import UmbraVox.App.RelayPick
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.EntryCode
import UmbraVox.Identity.Link (LinkError(..), LinkKind(..), encodeLink)
import UmbraVox.Network.DHT.RelayAnnounce (relayAnnounceOwner, relayAnnounceSeed)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), mkNodeIdentity)
import UmbraVox.Runtime.RelayNode

runTests :: IO Bool
runTests = do
    putStrLn "[EntryCode] Running entry code tests..."
    results <- sequence
        [ testRoundTrip, testDamaged, testVersionsApart, testLimits, testJudge, testTake
        , testNoneTaken, testLocal, testPasted, testRelayProgram
        ]
    let passed = length (filter id results)
    putStrLn $ "[EntryCode] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

secret :: ByteString
secret = BS.pack [1 .. 32]

t0, day :: Word64
t0 = 1800000000
day = 86400

entryRelay :: Int -> EntryRelay
entryRelay n = EntryRelay (Entry ("11." ++ show n ++ ".0.1") 7855 (BS.replicate 32 (fromIntegral n)) "")
    (BS.replicate 32 9)

sample :: EntryCode
sample = EntryCode BS.empty 5 t0 (t0 + 90 * day)
    [ entryRelay 1, EntryRelay (Entry "relay.example.org" 443 (BS.replicate 32 2) "Op") (BS.replicate 32 0) ]

signed :: EntryCode -> IO ByteString
signed c = signEntryCode secret c >>= maybe (ioError (userError "refused")) pure

withSigner :: EntryCode -> IO EntryCode
withSigner c = (\public -> c { ecSigner = public }) <$> Ed25519FFI.ed25519PublicKey secret

testRoundTrip :: IO Bool
testRoundTrip = do
    bytes <- signed sample
    expected <- withSigner sample
    a <- decodeEntryCode bytes >>= assertEq "round trip" (Right expected)
    link <- maybe (ioError (userError "no link")) pure (entryCodeLink bytes)
    let (l, rest) = splitAt 30 link
    b <- entryCodeFromText (" " ++ l ++ "\r\n" ++ rest ++ "\n") >>= assertEq "wrapped link" (Right expected)
    c <- entryCodeFromText (maybe "" id (encodeLink LinkCard bytes))
            >>= assertEq "a card link is not a code" (Left EntryBadLink)
    pure (and [a, b, c])

testDamaged :: IO Bool
testDamaged = do
    bytes <- signed sample
    let flipped i = BS.take i bytes <> BS.singleton (BS.index bytes i `xor` 1) <> BS.drop (i + 1) bytes
    flips <- mapM (decodeEntryCode . flipped) [0 .. BS.length bytes - 1]
    cuts <- mapM (\n -> decodeEntryCode (BS.take n bytes)) [0 .. BS.length bytes - 1]
    longer <- decodeEntryCode (bytes <> BS.singleton 0)
    a <- assertEq "every changed byte is refused" True (all isLeft flips)
    b <- assertEq "every cut is refused" True (all isLeft cuts)
    c <- assertEq "a longer one is refused" True (isLeft longer)
    pure (and [a, b, c])

testVersionsApart :: IO Bool
testVersionsApart = do
    code <- signed sample
    list <- signManifest secret (Manifest BS.empty 1 t0 (t0 + day) "" [] [erEntry (entryRelay 1)] Nothing)
        >>= maybe (ioError (userError "list")) pure
    a <- decodeManifest code >>= assertEq "a code is no list" (Left ManifestMalformed)
    b <- decodeEntryCode list >>= assertEq "a list is no code" (Left EntryMalformed)
    pure (a && b)

testLimits :: IO Bool
testLimits = do
    let refused c = (== Nothing) <$> signEntryCode secret c
        relays rs = sample { ecRelays = rs }
        one = entryRelay 1
    bad <- mapM refused
        [ relays [], relays (map entryRelay [1 .. 5]), relays [one, one]
        , relays [one, (entryRelay 2) { erEntry = (erEntry one) { enPort = 1 } }]
        , relays [one { erAnnounce = BS.empty }]
        , relays [one { erEntry = (erEntry one) { enHost = "127.0.0.1" } }]
        , sample { ecExpires = t0 }, sample { ecExpires = t0 + 401 * day } ]
    a <- assertEq "out of bounds is not signed" (replicate 8 True) bad
    four <- signEntryCode secret (relays (map entryRelay [1 .. 4]))
    b <- assertEq "four relays make a link" True (maybe False ((/= Nothing) . entryCodeLink) four)
    pure (a && b)

testJudge :: IO Bool
testJudge = do
    c <- withSigner sample
    let held n = [HeldCode (ecSigner c) n 0]
        standing h = eiStanding (judgeEntryCode t0 h c)
    a <- assertEq "older, same, newer, new" [CodeNew, CodeNewer, CodeSame, CodeOlder]
            (map standing [[], held 4, held 5, held 6])
    b <- assertEq "expired" (False, True)
            (eiExpired (judgeEntryCode (ecExpires c - 1) [] c), eiExpired (judgeEntryCode (ecExpires c) [] c))
    d <- assertEq "from the future" (False, True)
            (eiNotYetValid (judgeEntryCode (t0 - 600) [] c), eiNotYetValid (judgeEntryCode (t0 - 601) [] c))
    pure (and [a, b, d])

testTake :: IO Bool
testTake = do
    c <- withSigner sample
    let taken = takeEntryCode t0 c emptyRelayState
        st = maybe emptyRelayState snd taken
    a <- assertEq "relays noted from the code" (Just 2, [[FromEntryCode], [FromEntryCode]])
            (fst <$> taken, map krSources (rsKnown st))
    b <- assertEq "the code is held" [HeldCode (ecSigner c) 5 (ecExpires c)] (rsCodes st)
    d <- assertEq "expired or older: nothing" (True, True)
            ( takeEntryCode (ecExpires c) c emptyRelayState == Nothing
            , takeEntryCode t0 c { ecSequence = 4 } st == Nothing )
    pure (and [a, b, d])

testNoneTaken :: IO Bool
testNoneTaken = do
    c <- withSigner sample { ecRelays = [entryRelay 1] }
    let other n = Heard ("11.1.0." ++ show n) 7855 (BS.replicate 32 n) (BS.replicate 32 0)
        full = foldr (hearRelay t0 FromEntryCode . other) emptyRelayState [101, 102]
    assertEq "no relay fits: none counted, the code is not held" (Just (0, full)) (takeEntryCode t0 c full)

testLocal :: IO Bool
testLocal = do
    let local host = (entryRelay 1) { erEntry = (erEntry (entryRelay 1)) { enHost = host } }
        far = local "192.168.1.9"
        only rs = eiOnlyLocal (judgeEntryCode t0 [] sample { ecRelays = rs })
    assertEq "only private addresses" [True, False, False]
        (map only [[far], [far, entryRelay 2], [local "relay.example.org"]])

testPasted :: IO Bool
testPasted = do
    let link k = maybe "" id (encodeLink k (BS.pack [1, 2, 3]))
        broken s = "  " ++ take 12 s ++ "\n " ++ drop 12 s ++ "\r\n"
    a <- assertEq "invitation and entry code are told apart"
            [ Right (PastedInvitation (link LinkCard)), Right (PastedEntryCode (link LinkEntry))
            , Left LinkWrongKind, Left LinkNotALink ]
            (map (readPasted . broken) [link LinkCard, link LinkEntry, link LinkBootstrap, "hello"])
    pure a

testRelayProgram :: IO Bool
testRelayProgram = do
    ident <- mkNodeIdentity (BS.pack [7 .. 38]) >>= maybe (ioError (userError "identity")) pure
    let cfg = defaultRelayNodeConfig { rnKeyFile = "unused", rnHost = "relay.example.org" }
    link <- relayEntryCode cfg ident t0 >>= either (ioError . userError) pure
    code <- entryCodeFromText link
    announce <- relayAnnounceSeed (niSecret ident) >>= maybe (pure Nothing) relayAnnounceOwner
    a <- assertEq "it names this relay"
            (Right [(Just (niPublic ident), "relay.example.org", True)])
            (map (\r -> (Just (enKey (erEntry r)), enHost (erEntry r), Just (erAnnounce r) == announce))
                . ecRelays <$> code)
    b <- assertEq "for 90 days" (Right (t0, t0 + 90 * day)) ((\c -> (ecIssued c, ecExpires c)) <$> code)
    noHost <- relayEntryCode cfg { rnHost = "<host>" } ident t0
    c <- assertEq "without a host there is none" True (isLeft noHost)
    d <- assertEq "the switch is read" (Right True)
            (rnEntryCode <$> parseRelayArgs ["--key-file", "k", "--entry-code"])
    e <- assertEq "printing it takes no lock, running the relay does" (Right [], Right 1)
            ( (`relayLocks` "d") <$> parseRelayArgs ["--key-file", "k", "--entry-code"]
            , length . (`relayLocks` "d") <$> parseRelayArgs ["--key-file", "k"] )
    pure (and [a, b, c, d, e])
