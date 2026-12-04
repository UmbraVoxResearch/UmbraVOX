-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Protocol.Group (MVP-GRP-01).
module Test.Protocol.Group (runTests) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sortOn)

import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Protocol.Group

-- | Unwrap an Either, failing loudly (suite catches the exception).
unwrap :: Show e => String -> Either e a -> IO a
unwrap label (Left e) = error (label ++ ": " ++ show e)
unwrap _ (Right a) = pure a

-- | Deterministic member keys.
mkMember :: Role -> ByteString -> ByteString -> IO Member
mkMember role edSecret xPub = do
    edPub <- Ed25519FFI.ed25519PublicKey edSecret
    mfp <- identityFingerprint edPub xPub
    case mfp of
        Nothing -> error "mkMember: bad keys"
        Just fp -> pure Member
            { memberId = fp
            , memberRole = role
            , memberEd25519 = edPub
            , memberX25519 = xPub
            }

aliceSecret, bobSecret, carolSecret, daveSecret :: ByteString
aliceSecret = BS.pack [1 .. 32]
bobSecret = BS.pack [33 .. 64]
carolSecret = BS.pack [65 .. 96]
daveSecret = BS.pack [97 .. 128]

runTests :: IO Bool
runTests = do
    putStrLn "Protocol.Group"
    putStrLn (replicate 40 '-')
    alice <- mkMember RoleOwner aliceSecret (BS.pack [201 .. 232])
    bob <- mkMember RoleMember bobSecret (BS.pack [150 .. 181])
    carol <- mkMember RoleMember carolSecret (BS.pack [101 .. 132])
    _dave <- mkMember RoleMember daveSecret (BS.pack [50 .. 81])
    gid <- newGroupId
    results <- sequence
        [ testInitialState gid alice
        , testRosterCodec [alice, bob]
        , testUpdateFlow gid alice bob
        , testReplay gid alice bob
        , testFork gid alice bob carol
        , testBadSignature gid alice bob
        , testCrossGroup gid alice bob
        , testRoles gid alice bob carol
        , testRemoveLastOwner gid alice bob
        , testKeySubstitution gid alice bob
        , testDuplicateMember gid alice
        ]
    pure (and results)

testInitialState :: GroupId -> Member -> IO Bool
testInitialState gid alice = do
    est <- initialGroupState gid [alice]
    case est of
        Left e -> do
            putStrLn ("  FAIL: initialGroupState: " ++ show e)
            pure False
        Right st -> do
            a <- assertEq "initial epoch" 0 (groupStateEpoch st)
            b <- assertEq "initial roster size" 1 (rosterSize (groupStateRoster st))
            c <- assertEq "roster hash length" 32 (BS.length (groupStateRosterHash st))
            d <- assertEq "owner authorized" True (isAuthorizedSender st (memberId alice))
            pure (a && b && c && d)

testRosterCodec :: [Member] -> IO Bool
testRosterCodec members = do
    let roster = Roster (sortOn memberId members)
        encoded = encodeRoster roster
    case decodeRoster encoded of
        Left e -> do
            putStrLn ("  FAIL: decodeRoster: " ++ show e)
            pure False
        Right decoded -> do
            a <- assertEq "roster roundtrip"
                    (Right roster :: Either GroupError Roster) (Right decoded)
            let pos = 2 + 32  -- count + fingerprint
                b = BS.index encoded pos
                tampered = BS.take pos encoded
                    <> BS.singleton (if b == 2 then 1 else 2)
                    <> BS.drop (pos + 1) encoded
            c <- case decodeRoster tampered of
                Left _ -> do
                    putStrLn "  PASS: tampered role rejected"
                    pure True
                Right _ -> do
                    putStrLn "  FAIL: tampered role accepted"
                    pure False
            pure (a && c)

testUpdateFlow :: GroupId -> Member -> Member -> IO Bool
testUpdateFlow gid alice bob = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice]
    eUpd <- signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, bob])
    case eUpd of
        Left e -> do
            putStrLn ("  FAIL: signRosterUpdate: " ++ show e)
            pure False
        Right upd -> do
            eApplied <- applyRosterUpdate st0 upd
            case eApplied of
                Left e -> do
                    putStrLn ("  FAIL: applyRosterUpdate: " ++ show e)
                    pure False
                Right st1 -> do
                    a <- assertEq "epoch advanced" 1 (groupStateEpoch st1)
                    b <- assertEq "roster grew" 2 (rosterSize (groupStateRoster st1))
                    c <- assertEq "new member authorized" True
                        (isAuthorizedSender st1 (memberId bob))
                    pure (a && b && c)

testReplay :: GroupId -> Member -> Member -> IO Bool
testReplay gid alice bob = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice]
    upd <- unwrap "sign" =<< signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, bob])
    e1 <- applyRosterUpdate st0 upd
    case e1 of
        Left _ -> do
            putStrLn "  FAIL: first apply"
            pure False
        Right st1 -> do
            e2 <- applyRosterUpdate st1 upd
            assertEq "replayed update rejected" (Left EpochNotMonotonic) e2

testFork :: GroupId -> Member -> Member -> Member -> IO Bool
testFork gid alice bob carol = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice]
    updA <- unwrap "signA" =<< signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, bob])
    updB <- unwrap "signB" =<< signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, carol])
    st1 <- unwrap "applyA" =<< applyRosterUpdate st0 updA
    eFork <- applyRosterUpdate st1 updB
    assertEq "fork rejected" (Left ForkDetected) eFork

testBadSignature :: GroupId -> Member -> Member -> IO Bool
testBadSignature gid alice bob = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice]
    upd <- unwrap "sign" =<< signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, bob])
    let pos = 10
        sig = ruSignature upd
        b = BS.index sig pos
        forged = upd { ruSignature = BS.take pos sig
            <> BS.singleton (b `xor` 1) <> BS.drop (pos + 1) sig }
    e <- applyRosterUpdate st0 forged
    assertEq "forged signature rejected" (Left BadSignature) e

testCrossGroup :: GroupId -> Member -> Member -> IO Bool
testCrossGroup gid alice bob = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice]
    upd <- unwrap "sign" =<< signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, bob])
    let other = upd { ruGroupId = GroupId (BS.replicate 32 0x99) }
    e <- applyRosterUpdate st0 other
    assertEq "cross-group update rejected" (Left GroupIdMismatch) e

testRoles :: GroupId -> Member -> Member -> Member -> IO Bool
testRoles gid alice bob carol = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice, bob { memberRole = RoleAdmin }]
    -- Admin can add a member.
    eAdd <- signRosterUpdate st0 (memberId bob) bobSecret (Roster [alice, bob, carol])
    a <- case eAdd of
        Right _ -> do
            putStrLn "  PASS: admin may add a member"
            pure True
        Left e -> do
            putStrLn ("  FAIL: admin add: " ++ show e)
            pure False
    -- Admin cannot promote to admin.
    ePromote <- signRosterUpdate st0 (memberId bob) bobSecret
        (Roster [alice, bob, carol { memberRole = RoleAdmin }])
    b <- assertEq "admin cannot promote to admin" (Left UnauthorizedChange) ePromote
    -- Member cannot add.
    st1 <- unwrap "initial2" =<< initialGroupState gid [alice, bob]
    eMember <- signRosterUpdate st1 (memberId bob) bobSecret (Roster [alice, bob, carol])
    c <- assertEq "member cannot add" (Left UnauthorizedChange) eMember
    pure (a && b && c)

testRemoveLastOwner :: GroupId -> Member -> Member -> IO Bool
testRemoveLastOwner gid alice bob = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice, bob]
    -- Signing a roster with no owner is rejected before the update exists.
    eRemove <- signRosterUpdate st0 (memberId alice) aliceSecret (Roster [bob])
    assertEq "removing last owner rejected" (Left NoOwner) eRemove

testKeySubstitution :: GroupId -> Member -> Member -> IO Bool
testKeySubstitution gid alice bob = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice]
    fakeEd <- Ed25519FFI.ed25519PublicKey carolSecret
    let substituted = bob { memberEd25519 = fakeEd }
    e <- signRosterUpdate st0 (memberId alice) aliceSecret (Roster [alice, substituted])
    case e of
        Left _ -> do
            putStrLn "  PASS: key substitution rejected at sign"
            pure True
        Right upd -> do
            eApplied <- applyRosterUpdate st0 upd
            case eApplied of
                Left _ -> do
                    putStrLn "  PASS: key substitution rejected at apply"
                    pure True
                Right _ -> do
                    putStrLn "  FAIL: key substitution accepted"
                    pure False

testDuplicateMember :: GroupId -> Member -> IO Bool
testDuplicateMember _gid alice = do
    let roster = Roster [alice, alice]
        encoded = encodeRoster roster
    case decodeRoster encoded of
        Left DuplicateMember -> do
            putStrLn "  PASS: duplicate member rejected"
            pure True
        other -> do
            putStrLn ("  FAIL: duplicate member: " ++ show other)
            pure False
