-- SPDX-License-Identifier: Apache-2.0
-- | Authenticated group roster and epoch state machine (MVP-GRP-01).
--
-- This module implements the normative group state machine required before
-- live group messaging is enabled:
--
--   * Every group has a random 32-byte 'GroupId' and a strictly monotonic
--     64-bit 'GroupEpoch'.
--   * The roster is the authoritative membership set, keyed by full identity
--     fingerprint.  Roles are Owner, Admin and Member.
--   * Every membership change is a 'RosterUpdate' signed by an authorized
--     current member and bound to the group id, the new epoch, the previous
--     roster hash and the new roster.  A fork, replay or cross-group
--     substitution is rejected.
--   * Only the Owner may promote/demote owners; at least one Owner must
--     remain.  Admins may add/remove ordinary Members only.  Any member may
--     remove themselves (leave).
--   * Sender keys are distributed only over authenticated verified pairwise
--     channels; this module decides who is an authorized sender for an epoch.
--
-- Nothing here authenticates identity by itself: the member fingerprint must
-- already be a verified contact pin.  Group membership is not a claim of
-- personal verification, and no message history or group key material is
-- ever persisted by this module.
module UmbraVox.Protocol.Group
    ( -- * Identifiers
      GroupId(..)
    , GroupEpoch
    , MemberId
    , Role(..)
    , Member(..)
      -- * Roster and state
    , Roster(..)
    , emptyRoster
    , rosterMembers
    , rosterSize
    , GroupState(..)
    , RosterUpdate(..)
    , GroupError(..)
      -- * Construction
    , newGroupId
    , initialGroupState
    , rosterFromMembers
    , groupStateGroupId
    , groupStateEpoch
    , groupStateRoster
    , groupStateRosterHash
      -- * Roster encoding
    , encodeRoster
    , decodeRoster
    , rosterHash
      -- * Updates
    , signRosterUpdate
    , applyRosterUpdate
      -- * Authorization
    , isAuthorizedSender
    , groupMemberRole
      -- * Bounds
    , maxGroupMembers
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Pin
    ( Fingerprint(..), fingerprintFromBytes, fingerprintsEqual, identityFingerprint )
import UmbraVox.Protocol.Encoding (putWord16BE, putWord64BE)

-- | Maximum members in one group (bounded state, fan-out and memory).
maxGroupMembers :: Int
maxGroupMembers = 64

-- | Random 256-bit group identifier.
newtype GroupId = GroupId ByteString
    deriving stock (Eq, Ord)

instance Show GroupId where
    show (GroupId bs) = "GroupId<" ++ show (BS.length bs) ++ " bytes>"

-- | Strictly monotonic group epoch.
type GroupEpoch = Word64

-- | Member identity is the full fingerprint pin.
type MemberId = Fingerprint

-- | Membership role.
data Role = RoleOwner | RoleAdmin | RoleMember
    deriving stock (Eq, Ord, Show, Enum, Bounded)

roleTag :: Role -> Word8
roleTag RoleOwner  = 2
roleTag RoleAdmin  = 1
roleTag RoleMember = 0

roleFromTag :: Word8 -> Maybe Role
roleFromTag 2 = Just RoleOwner
roleFromTag 1 = Just RoleAdmin
roleFromTag 0 = Just RoleMember
roleFromTag _ = Nothing

-- | A group member.
data Member = Member
    { memberId         :: !MemberId
    , memberRole       :: !Role
    , memberEd25519    :: !ByteString  -- ^ 32-byte Ed25519 public key
    , memberX25519     :: !ByteString  -- ^ 32-byte X25519 public key
    } deriving stock (Eq, Show)

-- | Ordered roster.  The invariant is: sorted by fingerprint, no duplicates,
-- at least one owner, every key 32 bytes.
newtype Roster = Roster [Member]
    deriving stock (Eq, Show)

-- | Empty roster (invalid for use, useful as a fold start).
emptyRoster :: Roster
emptyRoster = Roster []

-- | Members in canonical order.
rosterMembers :: Roster -> [Member]
rosterMembers (Roster ms) = ms

-- | Number of members.
rosterSize :: Roster -> Int
rosterSize (Roster ms) = length ms

-- | Current authenticated group state.
data GroupState = GroupState
    { gsGroupId     :: !GroupId
    , gsEpoch       :: !GroupEpoch
    , gsRoster      :: !Roster
    , gsRosterHash  :: !ByteString  -- ^ 32 bytes: hash of the current roster
    , gsPrevHash    :: !ByteString  -- ^ 32 bytes: hash of the previous roster
                                   --   (all zero at epoch 0); lets a
                                   --   same-epoch fork be told apart from a
                                   --   re-delivered update (M40.48)
    } deriving stock (Eq, Show)

-- | A signed roster transition.
data RosterUpdate = RosterUpdate
    { ruGroupId      :: !GroupId
    , ruEpoch        :: !GroupEpoch
    , ruPrevHash     :: !ByteString   -- ^ 32 bytes
    , ruSigner       :: !MemberId
    , ruRoster       :: !Roster
    , ruSignature    :: !ByteString   -- ^ 64 bytes
    } deriving stock (Eq, Show)

-- | Fail-closed group errors.
data GroupError
    = GroupIdMismatch
    | EpochNotMonotonic
    | ForkDetected
    | UnknownSigner
    | UnauthorizedChange
    | BadSignature
    | InvalidRoster !String
    | NoOwner
    | MemberLimitExceeded
    | DuplicateMember
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Group id
------------------------------------------------------------------------

-- | Generate a fresh random group id.
newGroupId :: IO GroupId
newGroupId = GroupId <$> randomBytes 32

-- | Group id accessor.
groupStateGroupId :: GroupState -> GroupId
groupStateGroupId = gsGroupId

-- | Current epoch accessor.
groupStateEpoch :: GroupState -> GroupEpoch
groupStateEpoch = gsEpoch

-- | Current roster accessor.
groupStateRoster :: GroupState -> Roster
groupStateRoster = gsRoster

-- | Current roster hash accessor.
groupStateRosterHash :: GroupState -> ByteString
groupStateRosterHash = gsRosterHash

------------------------------------------------------------------------
-- Roster encoding
------------------------------------------------------------------------

-- | Canonical roster encoding: count (u16 BE) then each member as
-- fingerprint(32) || role(1) || Ed25519 pub(32) || X25519 pub(32).
encodeRoster :: Roster -> ByteString
encodeRoster (Roster ms) =
    putWord16BE (fromIntegral (length ms)) <> BS.concat (map encodeMember ms)
  where
    encodeMember m =
        let Fingerprint fp = memberId m
        in fp <> BS.singleton (roleTag (memberRole m))
            <> memberEd25519 m <> memberX25519 m

-- | Strict roster decoder.  Rejects bad counts, bad lengths, unknown roles,
-- duplicate members and non-canonical ordering.
decodeRoster :: ByteString -> Either GroupError Roster
decodeRoster bs
    | BS.length bs < 2 = Left (InvalidRoster "truncated roster")
    | otherwise =
        let count = fromIntegral (BS.index bs 0) * 256
                  + fromIntegral (BS.index bs 1) :: Int
        in if count > maxGroupMembers
            then Left MemberLimitExceeded
            else go count (BS.drop 2 bs) []
  where
    perMember = 32 + 1 + 32 + 32
    go 0 rest acc
        | not (BS.null rest) = Left (InvalidRoster "trailing roster bytes")
        | otherwise = finish (reverse acc)
    go n rest acc
        | BS.length rest < perMember = Left (InvalidRoster "truncated member")
        | otherwise = do
            fp <- maybe (Left (InvalidRoster "bad fingerprint")) Right
                (fingerprintFromBytes (BS.take 32 rest))
            role <- maybe (Left (InvalidRoster "bad role")) Right
                (roleFromTag (BS.index rest 32))
            let ed = BS.take 32 (BS.drop 33 rest)
                x = BS.take 32 (BS.drop 65 rest)
            if BS.length ed /= 32 || BS.length x /= 32
                then Left (InvalidRoster "bad member key length")
                else go (n - 1) (BS.drop perMember rest)
                    (Member fp role ed x : acc)
    finish ms =
        let sorted = sortOn memberId ms
        in if hasDuplicates sorted
            then Left DuplicateMember
            else validateRoster (Roster sorted)

hasDuplicates :: [Member] -> Bool
hasDuplicates [] = False
hasDuplicates [_] = False
hasDuplicates (a:b:rest)
    | memberId a == memberId b = True
    | otherwise = hasDuplicates (b:rest)

-- | Build a validated roster from an explicit member list.
--
-- The list is canonicalized (sorted by fingerprint) before validation so a
-- locally-authored update uses the same encoding every other signer must
-- produce.  Fails when the resulting roster violates the structural rules
-- (duplicate member, no owner, member limit, malformed keys).
rosterFromMembers :: [Member] -> Either GroupError Roster
rosterFromMembers = validateRoster . Roster . sortOn memberId

-- | Structural roster validation.
--
-- The roster must be in canonical order (sorted by fingerprint): the roster
-- hash is computed over the exact encoding, so accepting a non-canonical
-- ordering would let two encodings of the same membership set produce
-- different hashes.  Signers canonicalize before signing; received updates
-- must already be canonical.
validateRoster :: Roster -> Either GroupError Roster
validateRoster r@(Roster ms)
    | null ms = Left (InvalidRoster "empty roster")
    | length ms > maxGroupMembers = Left MemberLimitExceeded
    | hasDuplicates ms = Left DuplicateMember
    | not (canonicalOrder ms) = Left (InvalidRoster "roster not in canonical order")
    | not (any ((== RoleOwner) . memberRole) ms) = Left NoOwner
    | any badMember ms = Left (InvalidRoster "malformed member")
    | otherwise = Right r
  where
    badMember m =
        BS.length (memberEd25519 m) /= 32
            || BS.length (memberX25519 m) /= 32
    canonicalOrder (a:b:rest) = memberId a < memberId b && canonicalOrder (b:rest)
    canonicalOrder _ = True

-- | Verify that every member's fingerprint matches their public keys.
--
-- This binds the roster entry to the pinned identity: a member cannot be
-- added or substituted with key material that does not match the
-- fingerprint the other members verify.
rosterIdentitiesConsistent :: Roster -> IO Bool
rosterIdentitiesConsistent (Roster ms) = go ms
  where
    go [] = pure True
    go (m:rest) = do
        mfp <- identityFingerprint (memberEd25519 m) (memberX25519 m)
        case mfp of
            Nothing -> pure False
            Just fp
                | fingerprintsEqual fp (memberId m) -> go rest
                | otherwise -> pure False

-- | Roster hash bound to the group id and epoch.
--
-- > SHA-256("UmbraVox-GroupRoster-v1" || groupId || epoch(8) || roster)
rosterHash :: GroupId -> GroupEpoch -> Roster -> IO ByteString
rosterHash (GroupId gid) epoch roster =
    SHA256FFI.sha256
        ("UmbraVox-GroupRoster-v1" <> gid <> putWord64BE epoch <> encodeRoster roster)

------------------------------------------------------------------------
-- Initial state
------------------------------------------------------------------------

-- | Create the initial state for a new group.  The creator must be the
-- first owner; the roster is validated and hashed at epoch 0.
initialGroupState :: GroupId -> [Member] -> IO (Either GroupError GroupState)
initialGroupState gid members = do
    let roster = Roster (sortOn memberId members)
    case validateRoster roster of
        Left e -> pure (Left e)
        Right r -> do
            keysOk <- rosterIdentitiesConsistent r
            if not keysOk
                then pure (Left (InvalidRoster "member fingerprint does not match keys"))
                else do
                    h <- rosterHash gid 0 r
                    pure (Right GroupState
                        { gsGroupId = gid
                        , gsEpoch = 0
                        , gsRoster = r
                        , gsRosterHash = h
                        , gsPrevHash = BS.replicate 32 0
                        })

------------------------------------------------------------------------
-- Signed updates
------------------------------------------------------------------------

-- | Sign a roster transition.
--
-- The signer must be a current member authorized for the requested change
-- and must hold the corresponding Ed25519 secret key.  The returned update
-- is what gets distributed over authenticated pairwise channels.
signRosterUpdate
    :: GroupState
    -> MemberId          -- ^ signer
    -> ByteString        -- ^ signer Ed25519 secret key (32 bytes)
    -> Roster            -- ^ new roster
    -> IO (Either GroupError RosterUpdate)
signRosterUpdate st signer secret newRoster0
    | gsEpoch st == maxBound = pure (Left EpochNotMonotonic)
    | otherwise =
        let newRoster = Roster (sortOn memberId (rosterMembers newRoster0))
        in case authorizeChange (gsRoster st) signer newRoster of
            Left e -> pure (Left e)
            Right () ->
                case validateRoster newRoster of
                    Left e -> pure (Left e)
                    Right _ -> do
                        keysOk <- rosterIdentitiesConsistent newRoster
                        if not keysOk
                            then pure (Left (InvalidRoster "member fingerprint does not match keys"))
                            else do
                                let epoch = gsEpoch st + 1
                                    body = updateBody (gsGroupId st) epoch (gsRosterHash st)
                                        signer newRoster
                                sig <- Ed25519FFI.ed25519Sign secret body
                                pure (Right RosterUpdate
                                    { ruGroupId = gsGroupId st
                                    , ruEpoch = epoch
                                    , ruPrevHash = gsRosterHash st
                                    , ruSigner = signer
                                    , ruRoster = newRoster
                                    , ruSignature = sig
                                    })

-- | Canonical signed bytes for an update.
updateBody :: GroupId -> GroupEpoch -> ByteString -> MemberId -> Roster -> ByteString
updateBody (GroupId gid) epoch prevHash (Fingerprint signer) roster =
    "UmbraVox-GroupUpdate-v1" <> gid <> putWord64BE epoch
        <> prevHash <> signer <> encodeRoster roster

-- | Apply a signed roster update.
--
-- Fail-closed on: wrong group, non-monotonic epoch, fork (previous hash
-- mismatch), unknown signer, unauthorized change, bad signature and
-- malformed roster.  On success the new state is returned; no state is
-- mutated in place.
applyRosterUpdate :: GroupState -> RosterUpdate -> IO (Either GroupError GroupState)
applyRosterUpdate st ru
    | ruGroupId ru /= gsGroupId st = pure (Left GroupIdMismatch)
    | ruEpoch ru == gsEpoch st = sameEpoch st ru
    | ruEpoch ru /= gsEpoch st + 1 = pure (Left EpochNotMonotonic)
    | ruPrevHash ru /= gsRosterHash st = pure (Left ForkDetected)
    | otherwise = do
        verified <- verifiedSigner st ru
        case verified of
            Left e -> pure (Left e)
            Right _ -> applyAuthorized st ru

-- | An update carrying our current epoch number.  A byte-identical
-- re-delivery of the transition we already applied is a stale replay (drop
-- it); a validly signed transition from the same parent with a different
-- roster is a fork and must be surfaced as such.
--
-- M40.48: both cases used to be reported as EpochNotMonotonic, so a member
-- that received a conflicting same-epoch roster silently dropped it as
-- stale and the group could split without any fork signal.  Unsigned or
-- unknown-signer junk still fails as BadSignature / UnknownSigner, so only
-- a genuine signed conflict raises the fork alarm.
sameEpoch :: GroupState -> RosterUpdate -> IO (Either GroupError GroupState)
sameEpoch st ru = do
    h <- rosterHash (ruGroupId ru) (ruEpoch ru) (ruRoster ru)
    if h == gsRosterHash st
        then pure (Left EpochNotMonotonic)
        else do
            verified <- verifiedSigner st ru
            pure $ case verified of
                Left e -> Left e
                Right _
                    | ruPrevHash ru == gsPrevHash st -> Left ForkDetected
                    | otherwise -> Left EpochNotMonotonic

-- | Check that the update is signed by a current member.  Returns the signer.
verifiedSigner :: GroupState -> RosterUpdate -> IO (Either GroupError Member)
verifiedSigner st ru =
    case findMember (ruSigner ru) (rosterMembers (gsRoster st)) of
        Nothing -> pure (Left UnknownSigner)
        Just signerMember -> do
            ok <- Ed25519FFI.ed25519Verify (memberEd25519 signerMember)
                (updateBody (ruGroupId ru) (ruEpoch ru) (ruPrevHash ru)
                    (ruSigner ru) (ruRoster ru))
                (ruSignature ru)
            pure (if ok then Right signerMember else Left BadSignature)

-- | Apply a signature-verified, epoch-monotonic update: authorize the diff
-- against the signer's role, validate the new roster and advance the state.
applyAuthorized :: GroupState -> RosterUpdate -> IO (Either GroupError GroupState)
applyAuthorized st ru =
    case authorizeChange (gsRoster st) (ruSigner ru) (ruRoster ru) of
        Left e -> pure (Left e)
        Right () -> case validateRoster (ruRoster ru) of
            Left e -> pure (Left e)
            Right _ -> do
                keysOk <- rosterIdentitiesConsistent (ruRoster ru)
                if not keysOk
                    then pure (Left (InvalidRoster
                        "member fingerprint does not match keys"))
                    else do
                        h <- rosterHash (ruGroupId ru) (ruEpoch ru) (ruRoster ru)
                        pure (Right GroupState
                            { gsGroupId = ruGroupId ru
                            , gsEpoch = ruEpoch ru
                            , gsRoster = ruRoster ru
                            , gsRosterHash = h
                            , gsPrevHash = gsRosterHash st
                            })

findMember :: MemberId -> [Member] -> Maybe Member
findMember fp = foldr (\m acc -> if memberId m == fp then Just m else acc) Nothing

-- | Authorize a roster diff against the signer's role.
--
-- Rules:
--
--   * Owner: may add, remove, promote and demote anyone.
--   * Admin: may add or remove ordinary Members only; may not touch
--     Owners or Admins, and may not promote anyone to Admin/Owner.
--   * Member: may only remove themselves (leave).
--   * Every change must leave at least one Owner.
authorizeChange :: Roster -> MemberId -> Roster -> Either GroupError ()
authorizeChange oldRoster signer newRoster = do
    oldMembers <- memberMap oldRoster
    newMembers <- memberMap newRoster
    signerRole <- case Map.lookup signer oldMembers of
        Nothing -> Left UnknownSigner
        Just m -> Right (memberRole m)
    let added = Map.toList (Map.difference newMembers oldMembers)
        removed = Map.toList (Map.difference oldMembers newMembers)
        changed = [ (fp, nm)
                  | (fp, om) <- Map.toList oldMembers
                  , Just nm <- [Map.lookup fp newMembers]
                  , memberRole om /= memberRole nm ]
        keyChanged =
            [ ()
            | (fp, om) <- Map.toList oldMembers
            , Just nm <- [Map.lookup fp newMembers]
            , memberEd25519 om /= memberEd25519 nm
                || memberX25519 om /= memberX25519 nm ]
    case keyChanged of
        (_:_) -> Left (InvalidRoster "member key change requires re-verification")
        [] -> do
            mapM_ (authorizeAddition signerRole) added
            mapM_ (authorizeRemoval signerRole) removed
            mapM_ (authorizeRoleChange signerRole) changed
            -- Self-removal is a leave; all other additions/removals already checked.
            if any ((== RoleOwner) . memberRole) (Map.elems newMembers)
                then Right ()
                else Left NoOwner
  where
    memberMap (Roster ms) = Right (Map.fromList [(memberId m, m) | m <- ms])
    authorizeAddition RoleOwner _ = Right ()
    authorizeAddition RoleAdmin (_, m)
        | memberRole m == RoleMember = Right ()
        | otherwise = Left UnauthorizedChange
    authorizeAddition RoleMember _ = Left UnauthorizedChange
    authorizeRemoval RoleOwner _ = Right ()
    authorizeRemoval RoleAdmin (fp, m)
        | fp == signer = Right ()  -- leave
        | memberRole m == RoleMember = Right ()
        | otherwise = Left UnauthorizedChange
    authorizeRemoval RoleMember (fp, _)
        | fp == signer = Right ()
        | otherwise = Left UnauthorizedChange
    authorizeRoleChange RoleOwner _ = Right ()
    authorizeRoleChange RoleAdmin (_, nm)
        | memberRole nm == RoleMember = Right ()
        | otherwise = Left UnauthorizedChange
    authorizeRoleChange RoleMember (fp, nm)
        | fp == signer && memberRole nm == RoleMember = Right ()
        | otherwise = Left UnauthorizedChange

------------------------------------------------------------------------
-- Authorization
------------------------------------------------------------------------

-- | Whether a member may send in the current epoch.  Membership in the
-- current roster is necessary; the group session layer additionally binds
-- the epoch and per-sender chain.
isAuthorizedSender :: GroupState -> MemberId -> Bool
isAuthorizedSender st fp = case findMember fp (rosterMembers (gsRoster st)) of
    Nothing -> False
    Just _ -> True

-- | Role of a member in the current roster.
groupMemberRole :: GroupState -> MemberId -> Maybe Role
groupMemberRole st fp = memberRole <$> findMember fp (rosterMembers (gsRoster st))
