-- SPDX-License-Identifier: Apache-2.0
-- | Live group management for the application (MVP-GRP-01/02, MVP-07).
--
-- This is the application-facing layer over "UmbraVox.Protocol.Group":
--
--   * The local identity is always the group creator and first Owner.
--   * Only /verified/ contacts can be invited: group membership is bound to
--     the pinned fingerprint and its public keys, and an unverified contact
--     can never enter a roster.
--   * Every membership change (invite, remove, rekey) is a signed
--     'RosterUpdate' applied through the fail-closed state machine, so a
--     fork, replay or unauthorized change is rejected before any state is
--     stored.
--   * A rekey advances the epoch with the same membership: the roster hash
--     changes (it binds the epoch), so all pre-rekey sender-key sessions
--     become unusable.
--
-- Group state is memory-only in the MVP profile (D04-A/D10-B).  Nothing in
-- this module writes a roster, sender key or message to disk.
module UmbraVox.Chat.Groups
    ( -- * Errors
      GroupOpError(..)
      -- * Local identity
    , localMember
      -- * Membership helpers
    , memberFromContact
    , memberForFingerprint
      -- * Operations
    , createGroup
    , createGroupWithContacts
    , inviteMember
    , removeMember
    , rekeyGroup
      -- * Queries
    , groupState
    , listGroups
    ) where

import Data.ByteString (ByteString)
import Data.IORef (readIORef, modifyIORef')
import qualified Data.Map.Strict as Map

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.Chat.Contacts (Contact(..), ContactList, lookupContact)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin
    ( Fingerprint, fingerprintsEqual, identityFingerprint )
import UmbraVox.Protocol.Group

-- | Fail-closed group operation errors.
data GroupOpError
    = GroupStateError !GroupError
      -- ^ The underlying state machine rejected the transition.
    | GroupNotFound
    | LocalIdentityMissing
    | ContactNotFound
    | ContactNotVerified
    | MemberAlreadyInGroup
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Local identity and contacts
------------------------------------------------------------------------

-- | The local identity as a group 'Member' (Owner role).
--
-- The fingerprint is recomputed from the public keys; a mismatch is a hard
-- error rather than a silently accepted identity.
localMember :: AppConfig -> IO (Either GroupOpError Member)
localMember cfg = do
    mIk <- readIORef (cfgIdentity cfg)
    case mIk of
        Nothing -> pure (Left LocalIdentityMissing)
        Just ik -> do
            mfp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
            case mfp of
                Nothing -> pure (Left LocalIdentityMissing)
                Just fp -> pure (Right Member
                    { memberId = fp
                    , memberRole = RoleOwner
                    , memberEd25519 = ikEd25519Public ik
                    , memberX25519 = ikX25519Public ik
                    })

-- | The local signer fingerprint and Ed25519 secret key.
localSigner :: AppConfig -> IO (Maybe (Fingerprint, ByteString))
localSigner cfg = do
    mIk <- readIORef (cfgIdentity cfg)
    case mIk of
        Nothing -> pure Nothing
        Just ik -> do
            mfp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
            case mfp of
                Nothing -> pure Nothing
                Just fp -> do
                    secret <- toByteString (ikEd25519Secret ik)
                    pure (Just (fp, secret))

-- | Build a 'Member' from a contact.
--
-- Only a verified contact may become a member, and the stored public keys
-- must hash to the pinned fingerprint.  This prevents a contact record from
-- smuggling substituted key material into a roster.
memberFromContact :: Contact -> IO (Either GroupOpError Member)
memberFromContact c
    | not (contactVerified c) = pure (Left ContactNotVerified)
    | otherwise = do
        mfp <- identityFingerprint (contactEd25519 c) (contactX25519 c)
        case mfp of
            Nothing -> pure (Left (GroupStateError
                (InvalidRoster "contact keys do not match a fingerprint")))
            Just fp
                | not (fingerprintsEqual fp (contactFingerprint c)) ->
                    pure (Left (GroupStateError
                        (InvalidRoster "contact keys do not match the pinned fingerprint")))
                | otherwise -> pure (Right Member
                    { memberId = fp
                    , memberRole = RoleMember
                    , memberEd25519 = contactEd25519 c
                    , memberX25519 = contactX25519 c
                    })

-- | Look up a contact by fingerprint and convert it to a 'Member'.
memberForFingerprint
    :: ContactList -> Fingerprint -> IO (Either GroupOpError Member)
memberForFingerprint cl fp = case lookupContact fp cl of
    Nothing -> pure (Left ContactNotFound)
    Just c -> memberFromContact c

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

-- | Create a new group with the local identity as Owner.
createGroup :: AppConfig -> [Member] -> IO (Either GroupOpError GroupState)
createGroup cfg others = do
    eSelf <- localMember cfg
    case eSelf of
        Left e -> pure (Left e)
        Right me -> do
            gid <- newGroupId
            est <- initialGroupState gid (me : others)
            case est of
                Left e -> pure (Left (GroupStateError e))
                Right st -> do
                    modifyIORef' (cfgGroups cfg) (Map.insert gid st)
                    pure (Right st)

-- | Create a group from verified contacts identified by fingerprint.
createGroupWithContacts
    :: AppConfig -> [Fingerprint] -> IO (Either GroupOpError GroupState)
createGroupWithContacts cfg fps = do
    cl <- readIORef (cfgContacts cfg)
    emembers <- traverse (memberForFingerprint cl) fps
    case sequence emembers of
        Left e -> pure (Left e)
        Right others -> createGroup cfg others

-- | Invite a verified contact into an existing group.
--
-- The membership change is signed by the local identity and applied
-- atomically: on any rejection the stored group state is unchanged.
inviteMember
    :: AppConfig -> GroupId -> Fingerprint -> IO (Either GroupOpError GroupState)
inviteMember cfg gid fp = withGroup cfg gid $ \st -> do
    cl <- readIORef (cfgContacts cfg)
    em <- memberForFingerprint cl fp
    case em of
        Left e -> pure (Left e)
        Right m
            | any ((== fp) . memberId) (rosterMembers (groupStateRoster st)) ->
                pure (Left MemberAlreadyInGroup)
            | otherwise -> withRoster
                    (rosterMembers (groupStateRoster st) ++ [m])
                    (applySigned cfg gid st)

-- | Remove a member (or leave, when the fingerprint is the local identity).
removeMember
    :: AppConfig -> GroupId -> Fingerprint -> IO (Either GroupOpError GroupState)
removeMember cfg gid fp = withGroup cfg gid $ \st -> do
    let members = rosterMembers (groupStateRoster st)
    if not (any ((== fp) . memberId) members)
        then pure (Left ContactNotFound)
        else withRoster (filter ((/= fp) . memberId) members)
            (applySigned cfg gid st)

-- | Advance the group epoch without changing membership.
--
-- The roster hash binds the epoch, so every pre-rekey sender-key session
-- becomes invalid; members must distribute new sender keys for the new
-- epoch before sending.
rekeyGroup :: AppConfig -> GroupId -> IO (Either GroupOpError GroupState)
rekeyGroup cfg gid = withGroup cfg gid $ \st ->
    withRoster (rosterMembers (groupStateRoster st)) (applySigned cfg gid st)

-- | Look up a group and continue with its current state.
withGroup
    :: AppConfig
    -> GroupId
    -> (GroupState -> IO (Either GroupOpError GroupState))
    -> IO (Either GroupOpError GroupState)
withGroup cfg gid action = do
    groups <- readIORef (cfgGroups cfg)
    case Map.lookup gid groups of
        Nothing -> pure (Left GroupNotFound)
        Just st -> action st

-- | Build a validated roster from a member list and continue with it.
--
-- Local roster edits go through 'rosterFromMembers' so an invalid edit
-- (duplicate member, owner removal, member-limit breach) fails the whole
-- operation before anything is signed or stored.
withRoster
    :: [Member]
    -> (Roster -> IO (Either GroupOpError GroupState))
    -> IO (Either GroupOpError GroupState)
withRoster ms action = case rosterFromMembers ms of
    Left e -> pure (Left (GroupStateError e))
    Right r -> action r

-- | Sign a roster transition with the local identity, apply it, and store
-- the new state only on success.
applySigned
    :: AppConfig
    -> GroupId
    -> GroupState
    -> Roster
    -> IO (Either GroupOpError GroupState)
applySigned cfg gid st newRoster = do
    mSigner <- localSigner cfg
    case mSigner of
        Nothing -> pure (Left LocalIdentityMissing)
        Just (signer, secret) -> do
            eSigned <- signRosterUpdate st signer secret newRoster
            case eSigned of
                Left e -> pure (Left (GroupStateError e))
                Right upd -> do
                    eApplied <- applyRosterUpdate st upd
                    case eApplied of
                        Left e -> pure (Left (GroupStateError e))
                        Right st' -> do
                            modifyIORef' (cfgGroups cfg) (Map.insert gid st')
                            pure (Right st')

------------------------------------------------------------------------
-- Queries
------------------------------------------------------------------------

-- | Current state of one group.
groupState :: AppConfig -> GroupId -> IO (Maybe GroupState)
groupState cfg gid = Map.lookup gid <$> readIORef (cfgGroups cfg)

-- | All live groups, ordered by group id.
listGroups :: AppConfig -> IO [(GroupId, GroupState)]
listGroups cfg = Map.toList <$> readIORef (cfgGroups cfg)
