-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Chat.Contacts (MVP-ID-01 contact repository).
--
-- Contacts are keyed by the full identity fingerprint, remain pending until
-- explicitly verified, and can never be silently replaced by a duplicate
-- pin.  These tests exercise the pure repository; the encrypted at-rest
-- counterpart is covered by "Test.Identity.Store".
module Test.Chat.Contacts (runTests) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS

import Test.Util (assertEq)
import UmbraVox.Chat.Contacts
import UmbraVox.Identity.Pin (Fingerprint(..), fingerprintFromBytes)
import UmbraVox.Identity.Relationship (ContactState(..))

-- | Deterministic distinct fingerprints for tests.
fp :: Int -> Fingerprint
fp n = case fingerprintFromBytes (BS.replicate 31 0 <> BS.singleton (fromIntegral n)) of
    Just f -> f
    Nothing -> error "test fingerprint construction failed"

contact1, contact2 :: Contact
contact1 = Contact (fp 1) (Just "alice") False [] (BS.replicate 32 0xA1) (BS.replicate 32 0xB1) ContactAccepted
contact2 = Contact (fp 2) Nothing False [] (BS.replicate 32 0xA2) (BS.replicate 32 0xB2) ContactAccepted

runTests :: IO Bool
runTests = do
    putStrLn "Chat.Contacts"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testEmptyContacts
        , testAddAndLookup
        , testDuplicateRejected
        , testRemove
        , testRemoveMissing
        , testVerifyIsExplicit
        , testVerifiedQuery
        , testIdentityChangeRejected
        , testContactBound
        , testFromListToList
        ]
    pure (and results)

-- | emptyContacts evaluates without error and is empty.
testEmptyContacts :: IO Bool
testEmptyContacts = do
    result <- try (evaluate (contactCount emptyContacts)) :: IO (Either SomeException Int)
    case result of
        Left e -> do
            putStrLn ("  FAIL: emptyContacts threw: " ++ show e)
            pure False
        Right n -> do
            a <- assertEq "empty contact count" 0 n
            b <- assertEq "empty verified contacts" True (null (verifiedContacts emptyContacts))
            pure (a && b)

-- | A contact can be added, looked up and keeps its pending state.
testAddAndLookup :: IO Bool
testAddAndLookup =
    case addContact contact1 emptyContacts of
        Left e -> do
            putStrLn ("  FAIL: addContact: " ++ show e)
            pure False
        Right cl -> do
            a <- assertEq "contact count after add" 1 (contactCount cl)
            b <- assertEq "lookup finds contact" (Just contact1) (lookupContact (fp 1) cl)
            c <- assertEq "new contact is pending" False (isVerifiedContact (fp 1) cl)
            d <- assertEq "lookup by other fingerprint" Nothing (lookupContact (fp 2) cl)
            pure (a && b && c && d)

-- | Re-adding the same fingerprint is rejected: identity pins never get
-- silently replaced.
testDuplicateRejected :: IO Bool
testDuplicateRejected =
    case addContact contact1 emptyContacts >>= addContact contact1 of
        Left DuplicateContact -> do
            putStrLn "  PASS: duplicate contact rejected"
            pure True
        other -> do
            putStrLn ("  FAIL: duplicate contact result: " ++ show other)
            pure False

-- | Removing a known contact succeeds.
testRemove :: IO Bool
testRemove =
    case addContact contact1 emptyContacts >>= removeContact (fp 1) of
        Right cl -> do
            a <- assertEq "count after remove" 0 (contactCount cl)
            b <- assertEq "removed contact gone" Nothing (lookupContact (fp 1) cl)
            pure (a && b)
        Left e -> do
            putStrLn ("  FAIL: removeContact: " ++ show e)
            pure False

-- | Removing an unknown fingerprint fails with ContactNotFound.
testRemoveMissing :: IO Bool
testRemoveMissing =
    case removeContact (fp 99) emptyContacts of
        Left ContactNotFound -> do
            putStrLn "  PASS: removing missing contact rejected"
            pure True
        other -> do
            putStrLn ("  FAIL: remove missing result: " ++ show other)
            pure False

-- | Verification is explicit; it never happens implicitly on add.
testVerifyIsExplicit :: IO Bool
testVerifyIsExplicit =
    case addContact contact2 emptyContacts of
        Left e -> do
            putStrLn ("  FAIL: add for verify test: " ++ show e)
            pure False
        Right cl0 -> do
            let before = isVerifiedContact (fp 2) cl0
            case markContactVerified (fp 2) cl0 of
                Left e -> do
                    putStrLn ("  FAIL: markContactVerified: " ++ show e)
                    pure False
                Right cl1 -> do
                    a <- assertEq "pending before verify" False before
                    b <- assertEq "verified after verify" True (isVerifiedContact (fp 2) cl1)
                    c <- assertEq "verifiedContacts contains one" 1 (length (verifiedContacts cl1))
                    pure (a && b && c)

-- | Marking an unknown fingerprint verified fails.
testVerifiedQuery :: IO Bool
testVerifiedQuery =
    case markContactVerified (fp 42) emptyContacts of
        Left ContactNotFound -> do
            putStrLn "  PASS: verify unknown contact rejected"
            pure True
        other -> do
            putStrLn ("  FAIL: verify unknown result: " ++ show other)
            pure False

-- | A contact entry whose fingerprint is reused with different key material
-- cannot overwrite the existing pin: addContact keys on the fingerprint
-- only, so the second add is a duplicate.
testIdentityChangeRejected :: IO Bool
testIdentityChangeRejected =
    case addContact contact1 emptyContacts of
        Left e -> do
            putStrLn ("  FAIL: add for identity test: " ++ show e)
            pure False
        Right cl ->
            case addContact contact1 { contactDisplayName = Just "mallory" } cl of
                Left DuplicateContact -> do
                    putStrLn "  PASS: identity change cannot replace pin"
                    pure True
                other -> do
                    putStrLn ("  FAIL: identity change result: " ++ show other)
                    pure False

-- | The repository enforces the 256-contact bound.
testContactBound :: IO Bool
testContactBound = do
    let entries = [ Contact (fp n) Nothing False [] (BS.replicate 32 0xA1) (BS.replicate 32 0xB1) ContactAccepted
                  | n <- [1 .. maxContacts] ]
        cl = contactListFromList entries
    -- M40.48: the overflow fingerprint must not collide with an existing
    -- entry.  'fp' truncates to one byte and [1 .. maxContacts] covers every
    -- byte value, so the previous 'fp 999' (= 0xE7) hit entry 231 and was
    -- reported as a duplicate instead of reaching the bound.  Use a distinct
    -- prefix so the only possible rejection is the limit.
    let overflow = case fingerprintFromBytes (BS.replicate 31 1 <> BS.singleton 0) of
            Just f -> f
            Nothing -> error "test fingerprint construction failed"
    case addContact (Contact overflow Nothing False [] (BS.replicate 32 0xA1)
                            (BS.replicate 32 0xB1) ContactAccepted) cl of
        Left ContactLimitReached -> do
            putStrLn "  PASS: contact limit enforced"
            pure True
        other -> do
            putStrLn ("  FAIL: contact bound result: " ++ show other)
            pure False

-- | contactListFromList / contactListToList round-trip in sorted order.
testFromListToList :: IO Bool
testFromListToList = do
    let cl = contactListFromList [contact2, contact1]
        out = contactListToList cl
    a <- assertEq "fromList count" 2 (contactCount cl)
    b <- assertEq "toList sorted by fingerprint" [fp 1, fp 2] (map contactFingerprint out)
    pure (a && b)
