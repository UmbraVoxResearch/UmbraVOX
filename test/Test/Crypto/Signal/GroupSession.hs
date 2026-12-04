-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Crypto.Signal.GroupSession (MVP-GRP-02).
module Test.Crypto.Signal.GroupSession (runTests) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word64)

import Test.Util (assertEq, strToBS)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Signal.SenderKeys as SK
import UmbraVox.Crypto.Signal.GroupSession
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Protocol.Group

unwrap :: Show e => String -> Either e a -> IO a
unwrap label (Left e) = error (label ++ ": " ++ show e)
unwrap _ (Right a) = pure a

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

aliceSecret, bobSecret, carolSecret :: ByteString
aliceSecret = BS.pack [1 .. 32]
bobSecret = BS.pack [33 .. 64]
carolSecret = BS.pack [65 .. 96]

testNow :: Word64
testNow = 1000000

runTests :: IO Bool
runTests = do
    putStrLn "Crypto.Signal.GroupSession"
    putStrLn (replicate 40 '-')
    alice <- mkMember RoleOwner aliceSecret (BS.pack [201 .. 232])
    bob <- mkMember RoleMember bobSecret (BS.pack [150 .. 181])
    carol <- mkMember RoleMember carolSecret (BS.pack [101 .. 132])
    gid <- newGroupId
    st <- unwrap "initial" =<< initialGroupState gid [alice, bob, carol]
    let hash = groupStateRosterHash st
        ctxA = GroupContext gid 0 hash (memberId alice)
    results <- sequence
        [ testContextCodec gid hash (memberId alice)
        , testRoundTrip gid st ctxA
        , testTamperedWire gid st ctxA
        , testWrongEpoch gid st ctxA
        , testRemovedMember gid alice bob carol
        , testCrossContextDistribution gid hash (memberId alice) (memberId bob)
        , testDecodeRejects
        ]
    pure (and results)

testContextCodec :: GroupId -> ByteString -> MemberId -> IO Bool
testContextCodec gid hash mid = do
    let ctx = GroupContext gid 7 hash mid
        encoded = contextSenderId ctx
        decoded = parseContextSenderId encoded
    a <- assertEq "context encode/parse" (Just ctx) decoded
    b <- assertEq "context length" (5 + 32 + 8 + 32 + 32) (BS.length encoded)
    pure (a && b)

testRoundTrip :: GroupId -> GroupState -> GroupContext -> IO Bool
testRoundTrip _gid st ctxA = do
    (sessA, dist) <- unwrap "newGroupSender" =<< newGroupSender ctxA
    sessB <- unwrap "receiveDistribution" =<< receiveGroupDistribution ctxA dist
    eEnc <- encryptGroupMessage st (gcMemberId ctxA) sessA (strToBS "hello group")
    case eEnc of
        Left e -> do
            putStrLn ("  FAIL: encrypt: " ++ show e)
            pure False
        Right (sessA2, wire) -> do
            eDec <- decryptGroupMessage st sessB wire testNow
            case eDec of
                Left e -> do
                    putStrLn ("  FAIL: decrypt: " ++ show e)
                    pure False
                Right (_, pt) -> do
                    a <- assertEq "group message roundtrip" (strToBS "hello group") pt
                    b <- assertEq "sender session context" ctxA (groupSessionContext sessA2)
                    pure (a && b)

testTamperedWire :: GroupId -> GroupState -> GroupContext -> IO Bool
testTamperedWire _gid st ctxA = do
    (sessA, dist) <- unwrap "newGroupSender" =<< newGroupSender ctxA
    sessB <- unwrap "receiveDistribution" =<< receiveGroupDistribution ctxA dist
    (_, wire) <- unwrap "encrypt" =<< encryptGroupMessage st (gcMemberId ctxA) sessA (strToBS "secret")
    let pos = BS.length wire - 2
        lastByte = BS.index wire pos
        tampered = BS.take pos wire <> BS.singleton (lastByte `xor` 1) <> BS.drop (pos + 1) wire
    eDec <- decryptGroupMessage st sessB tampered testNow
    a <- case eDec of
        Left _ -> do
            putStrLn "  PASS: tampered group message rejected"
            pure True
        Right _ -> do
            putStrLn "  FAIL: tampered group message accepted"
            pure False
    eDec2 <- decryptGroupMessage st sessB wire testNow
    b <- case eDec2 of
        Right (_, pt) -> assertEq "original still decrypts" (strToBS "secret") pt
        Left e -> do
            putStrLn ("  FAIL: original decrypt: " ++ show e)
            pure False
    pure (a && b)

testWrongEpoch :: GroupId -> GroupState -> GroupContext -> IO Bool
testWrongEpoch _gid st ctxA = do
    let ctxA1 = ctxA { gcEpoch = 1 }
    (sessA1, _) <- unwrap "sender1" =<< newGroupSender ctxA1
    e <- encryptGroupMessage st (gcMemberId ctxA1) sessA1 (strToBS "x")
    case e of
        Left err -> assertEq "wrong epoch rejected" EpochMismatch err
        Right _ -> do
            putStrLn "  FAIL: wrong epoch accepted"
            pure False

testRemovedMember :: GroupId -> Member -> Member -> Member -> IO Bool
testRemovedMember gid alice bob carol = do
    st0 <- unwrap "initial" =<< initialGroupState gid [alice, bob, carol]
    let hash = groupStateRosterHash st0
        ctxA0 = GroupContext gid 0 hash (memberId alice)
    (sessA0, distA) <- unwrap "sender0" =<< newGroupSender ctxA0
    sessB0 <- unwrap "receiver0" =<< receiveGroupDistribution ctxA0 distA
    upd <- unwrap "remove" =<< signRosterUpdate st0 (memberId alice) aliceSecret
        (Roster [alice, carol])
    st1 <- unwrap "apply" =<< applyRosterUpdate st0 upd
    (_, wire) <- unwrap "encrypt" =<< encryptGroupMessage st0 (memberId alice) sessA0 (strToBS "old")
    eBob <- decryptGroupMessage st1 sessB0 wire testNow
    a <- case eBob of
        Left err -> assertEq "removed member old session rejected" EpochMismatch err
        Right _ -> do
            putStrLn "  FAIL: removed member old session accepted"
            pure False
    let ctxA1 = GroupContext gid (groupStateEpoch st1) (groupStateRosterHash st1) (memberId alice)
    (sessA1, _) <- unwrap "sender1" =<< newGroupSender ctxA1
    eNew <- encryptGroupMessage st1 (memberId alice) sessA1 (strToBS "new")
    b <- case eNew of
        Right _ -> do
            putStrLn "  PASS: new-epoch sender authorized"
            pure True
        Left e -> do
            putStrLn ("  FAIL: new epoch encrypt: " ++ show e)
            pure False
    pure (a && b)

testCrossContextDistribution :: GroupId -> ByteString -> MemberId -> MemberId -> IO Bool
testCrossContextDistribution gid hash aliceId bobId = do
    let ctxA = GroupContext gid 0 hash aliceId
        ctxB = GroupContext gid 0 hash bobId
    (_, dist) <- unwrap "sender" =<< newGroupSender ctxA
    e <- receiveGroupDistribution ctxB dist
    case e of
        Left err -> assertEq "cross-context distribution rejected" ContextMismatch err
        Right _ -> do
            putStrLn "  FAIL: cross-context distribution accepted"
            pure False

testDecodeRejects :: IO Bool
testDecodeRejects = do
    a <- assertEq "empty wire rejected" Nothing (decodeGroupMessage BS.empty)
    b <- assertEq "bad magic rejected" Nothing (decodeGroupMessage (strToBS "XXXXX"))
    c <- assertEq "oversized wire rejected" Nothing
        (decodeGroupMessage (BS.replicate (groupMessageMaxSize + 1) 0))
    let msg = SK.SenderKeyMessage
            { SK.skmSenderId = strToBS "sender"
            , SK.skmIteration = 0
            , SK.skmCiphertext = strToBS "ct"
            , SK.skmTag = BS.replicate 16 0
            , SK.skmSignature = BS.replicate 64 0
            }
        good = encodeGroupMessage msg
    d <- assertEq "encode/decode roundtrip" (Just msg) (decodeGroupMessage good)
    e <- assertEq "truncated wire rejected" Nothing (decodeGroupMessage (BS.take 20 good))
    pure (a && b && c && d && e)
