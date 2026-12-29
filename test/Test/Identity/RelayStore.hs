-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the relays in the identity store (payload version 12, and reading 11).
module Test.Identity.RelayStore (runTests) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.RelayPick
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey, generateIdentityKey)
import UmbraVox.Identity.BootstrapStore (emptyBootstrap)
import UmbraVox.Identity.RelayStore
import UmbraVox.Identity.Store

runTests :: IO Bool
runTests = do
    putStrLn "[RelayStore] Running relay store tests..."
    tmp <- getProjectTmpDir
    let dir = tmp </> "relay-store-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    results <- sequence
        [ testSection, testPayload identity, testStore (dir </> "relays.store") identity ]
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    let passed = length (filter id results)
    putStrLn $ "[RelayStore] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

passphrase :: ByteString
passphrase = strToBS "relay store passphrase"

key :: Int -> ByteString
key n = BS.replicate 32 (fromIntegral n)

sample :: RelayState
sample = RelayState
    [ KnownRelay "11.1.0.1" 7855 (key 1) (key 2) [FromEntryCode, FromContact] 10 20 (key 5) True
        [("11.2.0.1", 7855)]
    , KnownRelay "relay.example.org" 443 (key 3) (key 0) [FromUser] 11 21 (key 0) False [] ]
    (Just (DrawnRelay (key 1) 30 40 (Just (Failing 35 2 1)))) [30, 20, 10] [key 9] [FromEntryCode] [key 4] True
    [HeldCode (key 4) 5 6] (Just (key 3)) (Watch (Just (Run 1 2 0)) (Just (Run 3 4 2)) True (Just 5))

-- | 'sample' as version 12 holds it.
withoutDays :: RelayState
withoutDays = sample { rsWatch = (rsWatch sample) { waSpare = Just (Run 3 4 0) } }

-- | 'sample' as version 11 holds it.
former :: RelayState
former = sample
    { rsKnown = [ k { krTeller = key 0, krProved = False, krClaims = [] } | k <- rsKnown sample ]
    , rsStandby = Nothing, rsWatch = noWatch }

testSection :: IO Bool
testSection = do
    let bytes = encodeRelayState sample
        empty = encodeRelayState emptyRelayState
    a <- assertEq "round trip, the rest untouched" (Just (sample, strToBS "x"))
            (decodeRelayState (bytes <> strToBS "x"))
    b <- assertEq "every cut is refused" True
            (all (\n -> decodeRelayState (BS.take n bytes) == Nothing) [0 .. BS.length bytes - 1])
    c <- assertEq "out of bounds is refused" [Nothing, Nothing, Nothing, Nothing, Nothing]
            [ decodeRelayState (encodeRelayState s)
            | s <- [ sample { rsDraws = [1, 2, 3, 4] }
                   , sample { rsDrawn = Just (DrawnRelay (key 8) 1 2 Nothing) }
                   , sample { rsKnown = rsKnown sample ++ rsKnown sample }
                   , sample { rsDrawn = Just (DrawnRelay (key 1) 1 2 (Just (Failing 35 0 1))) }
                   , sample { rsFirstSigners = [key 4, key 4] } ] ]
    -- the second byte of an empty section is the drawn flag
    d <- assertEq "a flag of 2 is refused" Nothing
            (decodeRelayState (BS.take 1 empty <> BS.singleton 2 <> BS.drop 2 empty))
    e <- assertEq "the layout of version 11 is read" (Just (former, BS.empty))
            (decodeRelayStateV11 (encodeRelayStateV11 sample))
    f <- assertEq "a standby that is not known is refused" Nothing
            (decodeRelayState (encodeRelayState sample { rsStandby = Just (key 8) }))
    pure (and [a, b, c, d, e, f])

testPayload :: IdentityKey -> IO Bool
testPayload identity = do
    v12 <- encodeStorePayloadV12 identity [] Nothing Map.empty [] BS.empty [] sample emptyBootstrap
        >>= maybe (ioError (userError "v12")) pure
    new <- decodeStorePayloadV11 v12
    c <- assertEq "version 12 is still read" (12, Just withoutDays) (BS.head v12, fmap (\(_, _, r) -> r) new)
    v11 <- encodeStorePayloadV11 identity [] Nothing Map.empty [] BS.empty [] sample emptyBootstrap
        >>= maybe (ioError (userError "v11")) pure
    got <- decodeStorePayloadV11 v11
    a <- assertEq "version 11 is still read" (11, Just former) (BS.head v11, fmap (\(_, _, r) -> r) got)
    v10 <- encodeStorePayloadV10 identity [] Nothing Map.empty [] BS.empty [] emptyBootstrap
        >>= maybe (ioError (userError "v10")) pure
    old <- decodeStorePayloadV11 v10
    b <- assertEq "version 10 opens with no relays" (Just emptyRelayState) (fmap (\(_, _, r) -> r) old)
    pure (a && b && c)

testStore :: FilePath -> IdentityKey -> IO Bool
testStore path identity = do
    pw <- fromByteString passphrase
    store <- createIdentityStore path pw identity >>= either (ioError . userError . show) pure
    saved <- identityStoreChangeRelays store (const sample)
    again <- opened >>= identityStoreRelays
    a <- assertEq "kept across an unlock" (Right (), sample) (saved, again)
    bad <- identityStoreChangeRelays store (\s -> s { rsDraws = [1, 2, 3, 4] })
    now <- identityStoreRelays store
    b <- assertEq "a change out of bounds is refused" (True, sample)
            (either (const True) (const False) bad, now)
    fresh <- identityStoreReplaceIdentity store identity >>= either (ioError . userError . show) pure
    inMemory <- identityStoreRelays fresh
    onDisk <- opened >>= identityStoreRelays
    c <- assertEq "reset removes them" (emptyRelayState, emptyRelayState) (inMemory, onDisk)
    pure (and [a, b, c])
  where
    opened = fromByteString passphrase >>= unlockIdentityStore path
        >>= either (ioError . userError . show) pure
