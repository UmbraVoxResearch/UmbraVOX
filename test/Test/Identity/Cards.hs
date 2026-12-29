-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the personal cards in the identity store (payload versions 10 on).
module Test.Identity.Cards (runTests) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import Data.List (nub)
import Data.Word (Word32, Word8)
import System.Directory (createDirectoryIfMissing, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.DurableFile (Steps(..), realSteps)
import qualified UmbraVox.Crypto.Generated.FFI.GCM as GCMFFI
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.BootstrapStore (emptyBootstrap)
import UmbraVox.Identity.Card (CardRelay(..), currentCardMinute)
import UmbraVox.Identity.CardLease (identityStoreLiveCardToken, issueCardDates)
import UmbraVox.Identity.Cards
import UmbraVox.Identity.Pin (Fingerprint(..), fingerprintFromBytes)
import UmbraVox.Identity.Store

runTests :: IO Bool
runTests = do
    putStrLn "Identity.Cards"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "cards-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    results <- sequence
        [ testVersion9Loads (dir </> "v9.store") identity
        , testRoundTrip (dir </> "full.store") identity
        , testAddRules
        , testRecordLimit
        , testTokens (dir </> "tokens.store") identity
        , testStoreChanges (dir </> "changes.store") identity
        , testRefusedLists
        , testRefusedFile (dir </> "bad.store") identity
        , testFailedSave (dir </> "fail.store") identity
        , testReset (dir </> "reset.store") identity
        , testResetWithoutCards (dir </> "plain.store") identity
        , testNewerVersion (dir </> "newer") identity
        , testTerms (dir </> "terms.store") identity
        ]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    pure (and results)

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

passphrase :: ByteString
passphrase = strToBS "cards store passphrase"

general :: ByteString
general = BS.replicate 16 0xAA

tok :: Int -> ByteString
tok n = BS.pack (fromIntegral n : replicate 15 0x11)

someone :: IO Fingerprint
someone = maybe (ioError (userError "no fingerprint")) pure (fingerprintFromBytes (BS.replicate 32 7))

day :: Word32
day = 24 * 60

-- | A live reusable card made at minute @made@ for 14 days.
cardAt :: Int -> Word32 -> OwnCard
cardAt n made =
    OwnCard (tok n) ("card " ++ show n) CardReusable made (made + 14 * day) CardLive (CardTerms True [])

cancelled :: OwnCard -> OwnCard
cancelled c = c { ocState = CardCancelled }

-- | 32 records: 7 live, the rest used or cancelled, the longest label.
fullList :: Fingerprint -> [OwnCard]
fullList who =
    [ cardAt n 1000 | n <- [1 .. 7] ]
        ++ [ (cardAt n 1000) { ocKind = CardOneUse, ocState = CardUsed who 1200 (even n) } | n <- [8 .. 15] ]
        ++ [ (cardAt n 1000) { ocKind = CardOneUse, ocState = CardUsedBefore who 1200 (even n) } | n <- [16 .. 19] ]
        ++ [ cancelled (cardAt n 1000) { ocLabel = replicate cardLabelMax 'x' } | n <- [20 .. 32] ]

-- | An envelope around @payload@, as the store writes it.
storeFile :: ByteString -> IO ByteString
storeFile payload = do
    let salt = BS.replicate 32 3
        nonce = BS.replicate 12 4
        magic = strToBS "UVSTORE1"
    key <- deriveStoreKey salt passphrase
    (ct, tag) <- GCMFFI.gcmEncrypt key nonce (magic <> BS.singleton 1) payload
    pure (magic <> BS.singleton 1 <> salt <> nonce <> ct <> tag)

-- | The payload version byte of a store file.
versionOnDisk :: FilePath -> IO (Maybe Word8)
versionOnDisk path = do
    raw <- BS.readFile path
    let salt = BS.take 32 (BS.drop 9 raw)
        nonce = BS.take 12 (BS.drop 41 raw)
        body = BS.drop 53 raw
        (ct, tag) = BS.splitAt (BS.length body - 16) body
    key <- deriveStoreKey salt passphrase
    fmap BS.head <$> GCMFFI.gcmDecrypt key nonce (strToBS "UVSTORE1" <> BS.singleton 1) ct tag

open :: FilePath -> IO (Either StoreError IdentityStore)
open path = fromByteString passphrase >>= unlockIdentityStore path

opened :: FilePath -> IO IdentityStore
opened path = open path >>= either (ioError . userError . show) pure

fresh :: FilePath -> IdentityKey -> IO IdentityStore
fresh path identity = do
    pw <- fromByteString passphrase
    createIdentityStore path pw identity >>= either (ioError . userError . show) pure

v10 :: IdentityKey -> ByteString -> [OwnCard] -> IO ByteString
v10 identity token cards =
    encodeStorePayloadV10 identity [] Nothing Map.empty [] token cards emptyBootstrap
        >>= maybe (ioError (userError "v10 encode")) pure

writeV10 :: FilePath -> IdentityKey -> ByteString -> [OwnCard] -> IO ()
writeV10 path identity token cards = v10 identity token cards >>= storeFile >>= BS.writeFile path

-- | A version 10 payload whose card section is @section@, well padded.  The
-- encoder refuses a bad list, so it is put in by hand.
withSection :: IdentityKey -> ByteString -> IO ByteString
withSection identity section = do
    p <- v10 identity general []
    let n = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.take 4 (BS.drop 1 p)) :: Int
        -- an empty list and an empty bootstrap section end the body
        body = BS.take (n - 3) (BS.drop 5 p) <> section <> BS.pack [0, 0]
        len = BS.length body
        be = BS.pack [ fromIntegral (len `div` d) | d <- [16777216, 65536, 256, 1] ]
        total = ((5 + len + storePadBlock - 1) `div` storePadBlock) * storePadBlock
    pure (BS.singleton 10 <> be <> body <> BS.replicate (total - 5 - len) 0)

decodes :: ByteString -> IO (Maybe [OwnCard])
decodes payload = fmap snd <$> decodeStorePayloadV10 payload

------------------------------------------------------------------------
-- Tests
------------------------------------------------------------------------

testVersion9Loads :: FilePath -> IdentityKey -> IO Bool
testVersion9Loads path identity = do
    payload <- encodeStorePayloadV9 identity [] Nothing Map.empty [] general emptyBootstrap
        >>= maybe (ioError (userError "v9 encode")) pure
    storeFile payload >>= BS.writeFile path
    store <- opened path
    token <- identityStoreCardToken store
    cards <- identityStoreCards store
    a <- assertEq "version 9: the same general token, no personal cards" (general, []) (token, cards)
    saved <- identityStoreSetSetting store "name" (Just (strToBS "n"))
    version <- versionOnDisk path
    again <- opened path >>= identityStoreCardToken
    b <- assertEq "the next save writes version 12 with the token" (Right (), Just 12, general)
        (saved, version, again)
    pure (a && b)

testRoundTrip :: FilePath -> IdentityKey -> IO Bool
testRoundTrip path identity = do
    who <- someone
    let cards = fullList who
    payload <- v10 identity general cards
    got <- decodes payload
    a <- assertEq "a full list round trips through the payload" (Just cards) got
    writeV10 path identity general cards
    store <- opened path
    _ <- identityStoreSetSetting store "name" (Just (strToBS "n"))
    again <- opened path >>= identityStoreCards
    b <- assertEq "and through a saved file" cards again
    pure (a && b)

testAddRules :: IO Bool
testAddRules = do
    let new = NewCard "Anna" CardOneUse 7
        add now token n = addCard now general token n
        live = [ cardAt n 1000 | n <- [1 .. 7] ]
    a <- assertEq "a new card is live, its expiry fixed from its making"
        (Right [OwnCard (tok 1) "Anna" CardOneUse 1000 (1000 + 7 * day) CardLive (CardTerms False [])])
        (add 1000 (tok 1) new [])
    b <- assertEq "an eighth live card is refused" (Left CardTooManyLive) (add 1000 (tok 8) new live)
    let oneCancelled = cancelled (cardAt 1 1000) : drop 1 live
    c <- assertEq "a cancelled card does not count" (Right 8) (length <$> add 1000 (tok 8) new oneCancelled)
    d <- assertEq "an expired card does not count" (Right 8)
        (length <$> add (1000 + 15 * day) (tok 8) new live)
    e <- assertEq "labels: empty, too long, outer space, control character"
        (replicate 4 (Left CardBadLabel))
        [ add 1000 (tok 1) new { ncLabel = l } [] | l <- ["", replicate 33 'x', " x", "a\ESC"] ]
    f <- assertEq "a label of 32 characters is taken" (Right 1)
        (length <$> add 1000 (tok 1) new { ncLabel = replicate 32 'x' } [])
    g <- assertEq "a lifetime not offered" (Left CardBadLifetime) (add 1000 (tok 1) new { ncDays = 2 } [])
    who <- someone
    let used = (cardAt 2 1000) { ocKind = CardOneUse, ocState = CardUsed who 1100 False }
        list = [cardAt 1 1000, used]
    h <- assertEq "cancel: a live card only"
        (Right [cancelled (cardAt 1 1000), used], Left CardNotLive, Left CardUnknown)
        (cancelCard (tok 1) list, cancelCard (tok 2) list, cancelCard (tok 3) list)
    i <- assertEq "delete forgets the card; reset ends every card, a used one stays named"
        (Right [used], Left CardUnknown, [CardCancelled, CardUsedBefore who 1100 False])
        (deleteCard (tok 1) list, deleteCard (tok 3) list, map ocState (cancelAllCards list))
    pure (and [a, b, c, d, e, f, g, h, i])

testRecordLimit :: IO Bool
testRecordLimit = do
    let new = NewCard "Anna" CardReusable 14
        -- the oldest is live, the second the oldest ended one
        list = cardAt 1 1000 : [ cancelled (cardAt n 1000) | n <- [2 .. 32] ]
        got = addCard 1000 general (tok 40) new list
    a <- assertEq "full: the oldest ended record goes, never a live one"
        (Right (map tok (1 : [3 .. 32] ++ [40]))) (map ocToken <$> got)
    let expiredSecond = [ cardAt 1 90000, cardAt 2 1000 ] ++ [ cancelled (cardAt n 90000) | n <- [3 .. 32] ]
    b <- assertEq "an expired card is an ended one" (Right (map tok (1 : [3 .. 32] ++ [40])))
        (map ocToken <$> addCard 90000 general (tok 40) new expiredSecond)
    pure (a && b)

testTokens :: FilePath -> IdentityKey -> IO Bool
testTokens path identity = do
    given <- newIORef [BS.replicate 3 1, tok 1, tok 2]
    let source = atomicModifyIORef' given (\l -> case l of
            x : r -> (r, x)
            [] -> ([], tok 1))
    got <- freshCardToken source [tok 1]
    a <- assertEq "a short or taken token is drawn again" (Just (tok 2)) got
    none <- freshCardToken (pure (tok 1)) [tok 1]
    b <- assertEq "a source that only repeats gives nothing" Nothing none
    let new = NewCard "Anna" CardOneUse 7
    c <- assertEq "the general token and a card's token are refused"
        (Left CardBadToken, Left CardBadToken)
        (addCard 1000 general general new [], addCard 1000 general (tok 1) new [cardAt 1 1000])
    store <- fresh path identity
    _ <- identityStoreSetCardToken store general
    now <- currentCardMinute
    made <- mapM (\n -> identityStoreNewCard store now new { ncLabel = show n }) [1 .. 7 :: Int]
    let tokens = [ ocToken x | Right x <- made ]
    d <- assertEq "seven cards, each with its own random token" (7, True)
        (length (nub (general : tokens)) - 1, all ((== cardTokenLen) . BS.length) tokens)
    clash <- case tokens of
        t : _ -> identityStoreSetCardToken store t
        [] -> pure (Right ())
    kept <- identityStoreCardToken store
    e <- assertEq "the general card cannot take a personal card's token" (True, general)
        (either (const True) (const False) clash, kept)
    pure (and [a, b, c, d, e])

testStoreChanges :: FilePath -> IdentityKey -> IO Bool
testStoreChanges path identity = do
    store <- fresh path identity
    now <- currentCardMinute
    let new = NewCard "Anna" CardOneUse 30
    r <- identityStoreNewCard store now new
    cards <- identityStoreCards store
    a <- assertEq "a new card is stored" (Right cards, 1, [(now, now + 30 * day)])
        (fmap (: []) r, length cards, [ (ocMade c, ocUntil c) | c <- cards ])
    reopened <- opened path >>= identityStoreCards
    b <- assertEq "and survives a restart" cards reopened
    let t = maybe BS.empty ocToken (either (const Nothing) Just r)
    refused <- identityStoreNewCard store now new { ncLabel = "" }
    c <- assertEq "a bad label is refused" (Left (StoreCardRefused CardBadLabel)) (fmap ocLabel refused)
    cancelR <- identityStoreCancelCard store t
    states <- map ocState <$> (opened path >>= identityStoreCards)
    d <- assertEq "cancel is saved" (Right (), [CardCancelled]) (cancelR, states)
    deleteR <- identityStoreDeleteCard store t
    left <- opened path >>= identityStoreCards
    e <- assertEq "delete is saved" (Right (), []) (deleteR, left)
    identityStoreRelease store
    after <- identityStoreNewCard store now new
    none <- identityStoreCards store
    f <- assertEq "a released store takes no card" (Left StoreReleased, []) (fmap ocLabel after, none)
    pure (and [a, b, c, d, e, f])

testRefusedLists :: IO Bool
testRefusedLists = do
    who <- someone
    let ok = cardAt 1 1000
        refused cards = decodeCards general (encodeCards cards) == Nothing
        live = [ cardAt n 1000 | n <- [1 .. 8] ]
    a <- assertEq "33 records" True (refused [ cancelled (cardAt n 1000) | n <- [1 .. 33] ])
    b <- assertEq "8 live personal cards" True (refused live)
    -- the first one had expired when the last was made
    let turnedOver = take 7 live ++ [cardAt 8 (1000 + 20 * day)]
    c <- assertEq "8 stored live ones that never were live together are taken" False (refused turnedOver)
    d <- assertEq "labels: empty, 33, control character, outer space" [True, True, True, True]
        [ refused [ok { ocLabel = l }] | l <- ["", replicate 33 'x', "a\n", "x "] ]
    e <- assertEq "a repeated token, and the general card's" (True, True)
        (refused [ok, ok { ocLabel = "b" }], refused [ok { ocToken = general }])
    f <- assertEq "a used reusable card (twice), expiry not after making, over 90 days" [True, True, True, True]
        [ refused [ok { ocState = CardUsed who 1100 False }]
        , refused [ok { ocState = CardUsedBefore who 1100 False }]
        , refused [ok { ocUntil = 1000 }], refused [ok { ocUntil = 1001 + 90 * day }] ]
    let whole = encodeCards [ok { ocKind = CardOneUse, ocState = CardUsed who 1100 True }, cardAt 2 1000]
        prefixes = [ BS.take n whole | n <- [0 .. BS.length whole - 1] ]
    g <- assertEq "every truncation" True (all ((== Nothing) . decodeCards general) prefixes)
    -- count, token(16), labelLen, "card 1", kind, made, until, state
    let one = encodeCards [ok]
        put i v s = BS.take i s <> BS.singleton v <> BS.drop (i + 1) s
        usedOne = encodeCards [ok { ocKind = CardOneUse, ocState = CardUsed who 1100 True }]
    h <- assertEq "unknown kind, unknown state, tried again neither yes nor no" [True, True, True]
        [ decodeCards general s == Nothing
        | s <- [put 24 2 one, put 33 4 one, put (BS.length usedOne - 1) 2 usedOne] ]
    pure (and [a, b, c, d, e, f, g, h])

testRefusedFile :: FilePath -> IdentityKey -> IO Bool
testRefusedFile path identity = do
    good <- withSection identity (encodeCards [cardAt 1 1000])
    a <- decodes good >>= assertEq "the hand-built payload decodes" (Just [cardAt 1 1000])
    bad <- mapM (withSection identity)
        [ encodeCards [cardAt 1 1000, cardAt 1 1000]
        , encodeCards [cardAt n 1000 | n <- [1 .. 8]]
        , BS.singleton 1 <> BS.replicate 10 0
        ]
    results <- mapM (\payload -> do
        blob <- storeFile payload
        BS.writeFile path blob
        r <- open path
        after <- BS.readFile path
        pure (either Just (const Nothing) r, after == blob)) bad
    b <- assertEq "a store with a bad list is refused and left as it is"
        (replicate 3 (Just (StoreCorrupted "malformed payload"), True)) results
    pure (a && b)

testFailedSave :: FilePath -> IdentityKey -> IO Bool
testFailedSave path identity = do
    store <- fresh path identity
    now <- currentCardMinute
    let new = NewCard "Anna" CardOneUse 7
    r <- identityStoreNewCard store now new
    let t = either (const BS.empty) ocToken r
    before <- identityStoreCards store
    onDisk <- BS.readFile path
    let failing = identityStoreWithSteps realSteps { stepRename = \_ _ -> ioError (userError "no rename") } store
    n <- identityStoreNewCard failing now new
    c <- identityStoreCancelCard failing t
    d <- identityStoreDeleteCard failing t
    after <- identityStoreCards store
    file <- BS.readFile path
    a <- assertEq "three failed writes" [True, True, True]
        [writeFailed (() <$ n), writeFailed c, writeFailed d]
    b <- assertEq "memory and file are as before" (before, True, 1) (after, file == onDisk, length before)
    pure (a && b)
  where
    writeFailed (Left (StoreWriteFailed _)) = True
    writeFailed _ = False

testReset :: FilePath -> IdentityKey -> IO Bool
testReset path identity = do
    who <- someone
    now <- currentCardMinute
    other <- generateIdentityKey (BS.pack [3 .. 34]) (BS.pack [35 .. 66])
    let used = (cardAt 2 now) { ocKind = CardOneUse, ocState = CardUsed who now False }
    writeV10 path identity general [cardAt 1 now, used]
    store <- opened path
    _ <- issueCardDates store general 14
    liveBefore <- identityStoreLiveCardToken store
    let failing = identityStoreWithSteps realSteps { stepRename = \_ _ -> ioError (userError "no rename") } store
    failed <- identityStoreReplaceIdentity failing other
    keptCards <- identityStoreCards store
    keptToken <- identityStoreCardToken store
    a <- assertEq "a failed reset keeps the cards and the token"
        (True, [cardAt 1 now, used], general, general)
        (either (const True) (const False) failed, keptCards, keptToken, liveBefore)
    store' <- identityStoreReplaceIdentity store other >>= either (ioError . userError . show) pure
    again <- opened path
    token <- identityStoreCardToken again
    states <- map ocState <$> identityStoreCards again
    memory <- map ocState <$> identityStoreCards store'
    liveAfter <- identityStoreLiveCardToken again
    b <- assertEq "reset ends every card; the used one still says who and when"
        ([CardCancelled, CardUsedBefore who now False], [CardCancelled, CardUsedBefore who now False])
        (states, memory)
    c <- assertEq "and makes the general token new, not yet accepted" (True, cardTokenLen, BS.empty)
        (token /= general, BS.length token, liveAfter)
    pure (and [a, b, c])

testResetWithoutCards :: FilePath -> IdentityKey -> IO Bool
testResetWithoutCards path identity = do
    store <- fresh path identity
    other <- generateIdentityKey (BS.pack [3 .. 34]) (BS.pack [35 .. 66])
    r <- identityStoreReplaceIdentity store other
    again <- opened path
    token <- identityStoreCardToken again
    cards <- identityStoreCards again
    assertEq "reset with no card makes none" (True, BS.empty, []) (either (const False) (const True) r, token, cards)

-- | A payload of a later version: refused, nothing written.  A program that
-- knows version 11 does the same with version 12.
testNewerVersion :: FilePath -> IdentityKey -> IO Bool
testNewerVersion dir identity = do
    createDirectoryIfMissing True dir
    let path = dir </> "identity.store"
    payload <- v10 identity general [cardAt 1 1000]
    blob <- storeFile (BS.cons 13 (BS.drop 1 payload))
    BS.writeFile path blob
    r <- open path
    after <- BS.readFile path
    left <- listDirectory dir
    assertEq "a newer version is refused and left byte for byte"
        (Just (StoreUnsupportedVersion 13), True, ["identity.store"])
        (either Just (const Nothing) r, after == blob, left)

-- | The tick and the relays of a card: the defaults, the round trip of
-- version 11, what version 10 cards open with, and bad ones refused.
testTerms :: FilePath -> IdentityKey -> IO Bool
testTerms path identity = do
    let relay n = CardRelay "relay.example" 443 (BS.replicate 32 n) (BS.replicate 32 0)
        terms = CardTerms True [relay 1, relay 2]
        card = (cardAt 1 1000) { ocKind = CardOneUse, ocTerms = terms }
        section = encodeCardsV11 [card]
    a <- assertEq "one person is not asked, several are" (False, True)
            (askByDefault CardOneUse, askByDefault CardReusable)
    b <- assertEq "version 11 round trip" (Just ([card], BS.empty)) (decodeCardsV11 general section)
    c <- assertEq "every truncation is refused" True
            (all (\n -> decodeCardsV11 general (BS.take n section) == Nothing) [0 .. BS.length section - 1])
    let bad ts = decodeCardsV11 general (encodeCardsV11 [card { ocTerms = CardTerms True ts }])
    d <- assertEq "three relays, one key twice, a bad host, a short key, port 0" (replicate 5 Nothing)
            (map bad [ map relay [1, 2, 3], [relay 1, relay 1], [(relay 1) { crHost = "a b" }]
                     , [(relay 1) { crKey = BS.empty }], [(relay 1) { crPort = 0 }] ])
    store <- fresh path identity
    now <- currentCardMinute
    made <- identityStoreNewCardWith store now (NewCard "Anna" CardOneUse 7) terms
    kept <- opened path >>= identityStoreCards
    e <- assertEq "kept across an unlock" (True, [terms]) (either (const False) (const True) made, map ocTerms kept)
    old <- decodeStorePayloadV10 =<< v10 identity general [card]
    f <- assertEq "a version 10 card opens ticked, with no relays" (Just [CardTerms True []])
            (map ocTerms . snd <$> old)
    pure (and [a, b, c, d, e, f])
