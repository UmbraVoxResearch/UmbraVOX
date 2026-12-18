-- SPDX-License-Identifier: Apache-2.0
-- | Tests for UmbraVox.Chat.Groups (MVP-GRP-01/02, MVP-07).
--
-- Exercises the application-facing group journeys: create from verified
-- contacts, invite, remove, rekey, and the fail-closed rejections that keep
-- an unverified or unknown identity out of a roster.
module Test.Chat.Groups (runTests) where

import Data.IORef (readIORef, writeIORef)
import qualified Data.ByteString as BS

import Test.Util (assertEq)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.Chat.Contacts
import UmbraVox.Chat.Groups
import UmbraVox.Identity.Relationship (ContactState(..))
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Pin (Fingerprint, identityFingerprint)
import UmbraVox.Protocol.Group

-- | A syntactically valid contact with a matching fingerprint.
mkContact :: Int -> Bool -> IO Contact
mkContact n verified = do
    ik <- generateIdentityKey
        (BS.pack (replicate 32 (fromIntegral n)))
        (BS.pack (replicate 32 (fromIntegral (n + 1))))
    mfp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    case mfp of
        Nothing -> error "mkContact: fingerprint derivation failed"
        Just fp -> pure Contact
            { contactFingerprint = fp
            , contactDisplayName = Nothing
            , contactVerified = verified
            , contactEndpoints = []
            , contactEd25519 = ikEd25519Public ik
            , contactX25519 = ikX25519Public ik
            , contactState = ContactAccepted
            }

-- | A config with a local identity and the given in-memory contacts.
mkCfg :: [Contact] -> IO AppConfig
mkCfg contacts = do
    cfg <- newDefaultAppConfig
    ik <- generateIdentityKey (BS.pack [201 .. 232]) (BS.pack [101 .. 132])
    writeIORef (cfgIdentity cfg) (Just ik)
    let cl = foldr (\c acc -> either (const acc) id (addContact c acc))
                   emptyContacts contacts
    writeIORef (cfgContacts cfg) cl
    pure cfg

localFingerprint :: AppConfig -> IO Fingerprint
localFingerprint cfg = do
    mIk <- readIORef (cfgIdentity cfg)
    case mIk of
        Nothing -> error "localFingerprint: no identity"
        Just ik -> do
            mfp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
            case mfp of
                Nothing -> error "localFingerprint: derivation failed"
                Just fp -> pure fp

unwrap :: Show e => String -> Either e a -> IO a
unwrap label (Left e) = error (label ++ ": " ++ show e)
unwrap _ (Right a) = pure a

runTests :: IO Bool
runTests = do
    putStrLn "Chat.Groups"
    putStrLn (replicate 40 '-')
    alice <- mkContact 1 True
    bob <- mkContact 2 True
    carol <- mkContact 3 True
    dave <- mkContact 4 False
    results <- sequence
        [ testCreate [alice]
        , testUnverifiedRejected dave
        , testInviteRemove alice bob carol
        , testRekey alice bob
        , testDuplicateInvite alice
        , testUnknownGroup alice
        ]
    pure (and results)

-- | A group is created at epoch 0 with the local identity as Owner and the
-- verified contact as a Member.
testCreate :: [Contact] -> IO Bool
testCreate contacts = do
    cfg <- mkCfg contacts
    let fps = map contactFingerprint contacts
    gs <- unwrap "create" =<< createGroupWithContacts cfg fps
    a <- assertEq "initial epoch" 0 (groupStateEpoch gs)
    b <- assertEq "member count" (1 + length contacts)
        (rosterSize (groupStateRoster gs))
    me <- localFingerprint cfg
    c <- assertEq "local identity is owner" (Just RoleOwner)
        (groupMemberRole gs me)
    d <- case contacts of
        (c1:_) -> assertEq "contact is member" (Just RoleMember)
            (groupMemberRole gs (contactFingerprint c1))
        [] -> pure True
    e <- assertEq "local identity authorized" True (isAuthorizedSender gs me)
    groups <- listGroups cfg
    f <- assertEq "one live group" 1 (length groups)
    pure (a && b && c && d && e && f)

-- | An unverified contact can never be added to a roster.
testUnverifiedRejected :: Contact -> IO Bool
testUnverifiedRejected dave = do
    cfg <- mkCfg [dave]
    r <- createGroupWithContacts cfg [contactFingerprint dave]
    a <- assertEq "unverified contact rejected" (Left ContactNotVerified) r
    groups <- listGroups cfg
    b <- assertEq "no group created" 0 (length groups)
    pure (a && b)

-- | Invites and removals advance the epoch and change the roster.
testInviteRemove :: Contact -> Contact -> Contact -> IO Bool
testInviteRemove alice bob carol = do
    cfg <- mkCfg [alice, bob, carol]
    gs0 <- unwrap "create" =<< createGroupWithContacts cfg [contactFingerprint alice]
    let gid = groupStateGroupId gs0
    gs1 <- unwrap "invite" =<< inviteMember cfg gid (contactFingerprint bob)
    a <- assertEq "invite advances epoch" 1 (groupStateEpoch gs1)
    b <- assertEq "invite adds member" 3 (rosterSize (groupStateRoster gs1))
    gs2 <- unwrap "remove" =<< removeMember cfg gid (contactFingerprint alice)
    c <- assertEq "remove advances epoch" 2 (groupStateEpoch gs2)
    d <- assertEq "remove drops member" 2 (rosterSize (groupStateRoster gs2))
    e <- assertEq "removed member no longer authorized" False
        (isAuthorizedSender gs2 (contactFingerprint alice))
    pure (a && b && c && d && e)

-- | Rekey advances the epoch with unchanged membership but a new roster
-- hash, so pre-rekey sender-key sessions cannot be reused.
testRekey :: Contact -> Contact -> IO Bool
testRekey alice bob = do
    cfg <- mkCfg [alice, bob]
    gs0 <- unwrap "create" =<< createGroupWithContacts cfg [contactFingerprint alice]
    let gid = groupStateGroupId gs0
        hash0 = groupStateRosterHash gs0
    gs1 <- unwrap "rekey" =<< rekeyGroup cfg gid
    a <- assertEq "rekey advances epoch" 1 (groupStateEpoch gs1)
    b <- assertEq "rekey keeps membership" (rosterSize (groupStateRoster gs0))
        (rosterSize (groupStateRoster gs1))
    c <- assertEq "rekey changes roster hash" True
        (groupStateRosterHash gs1 /= hash0)
    stored <- groupState cfg gid
    d <- assertEq "rekeyed state stored" (Just gs1) stored
    pure (a && b && c && d)

-- | Inviting an existing member is rejected and leaves state unchanged.
testDuplicateInvite :: Contact -> IO Bool
testDuplicateInvite alice = do
    cfg <- mkCfg [alice]
    gs0 <- unwrap "create" =<< createGroupWithContacts cfg [contactFingerprint alice]
    let gid = groupStateGroupId gs0
    r <- inviteMember cfg gid (contactFingerprint alice)
    a <- assertEq "duplicate invite rejected" (Left MemberAlreadyInGroup) r
    gs1 <- groupState cfg gid
    b <- assertEq "state unchanged after rejected invite" (Just gs0) gs1
    pure (a && b)

-- | An unknown group id fails closed.
testUnknownGroup :: Contact -> IO Bool
testUnknownGroup alice = do
    cfg <- mkCfg [alice]
    gid <- newGroupId
    r <- inviteMember cfg gid (contactFingerprint alice)
    assertEq "unknown group rejected" (Left GroupNotFound) r
