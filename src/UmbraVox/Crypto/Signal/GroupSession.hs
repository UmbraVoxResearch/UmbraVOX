-- SPDX-License-Identifier: Apache-2.0
-- | Group session binding for Sender Keys (MVP-GRP-02).
--
-- "UmbraVox.Crypto.Signal.SenderKeys" provides per-sender symmetric chains,
-- but it is not a group membership protocol.  This module supplies the
-- binding layer required for live verified groups:
--
--   * Every sender-key distribution is scoped to a 'GroupContext': group id,
--     epoch, roster hash and member id.  A distribution message from one
--     group, epoch, roster or member cannot be installed in another.
--   * Every group message carries the same context, is encrypted with the
--     per-sender chain, and has the context verified before the plaintext is
--     returned.  Cross-group, cross-epoch and replayed messages fail.
--   * Encryption requires the sender to be an authorized member of the
--     current roster and the session context to match the current group
--     state.  A removed member is therefore unable to send, and old-epoch
--     sessions cannot be used after a rekey.
--
-- Distribution messages must be sent only over authenticated verified
-- pairwise channels.  This module performs the cryptographic binding; it
-- does not itself authenticate the transport.
module UmbraVox.Crypto.Signal.GroupSession
    ( -- * Context
      GroupContext(..)
    , contextSenderId
    , parseContextSenderId
      -- * Sessions
    , GroupSession
    , GroupSessionError(..)
    , groupSessionContext
      -- * Distribution
    , newGroupSender
    , receiveGroupDistribution
      -- * Messaging
    , encodeGroupMessage
    , decodeGroupMessage
    , encryptGroupMessage
    , decryptGroupMessage
      -- * Bounds
    , groupMessageMaxSize
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word32, Word64)

import qualified UmbraVox.Crypto.Signal.SenderKeys as SK
import UmbraVox.Identity.Pin (Fingerprint(..), fingerprintFromBytes)
import UmbraVox.Protocol.Encoding (putWord16BE, putWord32BE)
import UmbraVox.Protocol.Group
    ( GroupId(..), GroupEpoch, GroupState(..), MemberId
    , groupStateEpoch, groupStateRosterHash, isAuthorizedSender )

-- | Hard bound for a serialized group message.
groupMessageMaxSize :: Int
groupMessageMaxSize = 65536

-- | Binding context for one member in one group epoch.
data GroupContext = GroupContext
    { gcGroupId    :: !GroupId
    , gcEpoch      :: !GroupEpoch
    , gcRosterHash :: !ByteString   -- ^ 32 bytes
    , gcMemberId   :: !MemberId
    } deriving stock (Eq, Show)

contextMagic :: ByteString
contextMagic = "UVGS1"

-- | Canonical context identifier used as the SenderKeys sender id.
--
-- > "UVGS1" || groupId(32) || epoch(8) || rosterHash(32) || memberId(32)
contextSenderId :: GroupContext -> ByteString
contextSenderId ctx =
    let GroupId gid = gcGroupId ctx
        Fingerprint mid = gcMemberId ctx
    in contextMagic <> gid <> putWord64 (gcEpoch ctx)
        <> gcRosterHash ctx <> mid
  where
    putWord64 w = BS.pack
        [ fromIntegral (w `div` 0x100000000000000 `mod` 0x100)
        , fromIntegral (w `div` 0x1000000000000 `mod` 0x100)
        , fromIntegral (w `div` 0x10000000000 `mod` 0x100)
        , fromIntegral (w `div` 0x100000000 `mod` 0x100)
        , fromIntegral (w `div` 0x1000000 `mod` 0x100)
        , fromIntegral (w `div` 0x10000 `mod` 0x100)
        , fromIntegral (w `div` 0x100 `mod` 0x100)
        , fromIntegral (w `mod` 0x100)
        ]

-- | Parse a context sender id.  Strict on magic, length and fingerprint.
parseContextSenderId :: ByteString -> Maybe GroupContext
parseContextSenderId bs
    | BS.length bs /= 5 + 32 + 8 + 32 + 32 = Nothing
    | BS.take 5 bs /= contextMagic = Nothing
    | otherwise = do
        let gid = GroupId (BS.take 32 (BS.drop 5 bs))
            epochBytes = BS.take 8 (BS.drop 37 bs)
            epoch = foldl (\acc w -> acc * 256 + fromIntegral w) 0
                (BS.unpack epochBytes) :: Word64
            rosterHash = BS.take 32 (BS.drop 45 bs)
        mid <- fingerprintFromBytes (BS.take 32 (BS.drop 77 bs))
        Just GroupContext
            { gcGroupId = gid
            , gcEpoch = epoch
            , gcRosterHash = rosterHash
            , gcMemberId = mid
            }

-- | One member's group sending or receiving chain.
data GroupSession = GroupSession
    { gsContext :: !GroupContext
    , gsState   :: !SK.SenderKeyState
    }

-- | Context accessor.
groupSessionContext :: GroupSession -> GroupContext
groupSessionContext = gsContext

-- | Fail-closed group session errors.
data GroupSessionError
    = GroupCryptoError !SK.SenderKeyError
    | ContextMismatch
    | EpochMismatch
    | RosterMismatch
    | SenderNotAuthorized
    | SenderNotInRoster
    | MalformedMessage
    | MessageTooLarge
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Distribution
------------------------------------------------------------------------

-- | Create a fresh sending chain bound to @ctx@.
newGroupSender
    :: GroupContext
    -> IO (Either GroupSessionError (GroupSession, SK.SenderKeyDistributionMessage))
newGroupSender ctx = do
    (st, dist) <- SK.createSenderKeyDistribution (contextSenderId ctx)
    pure (Right (GroupSession ctx st, dist))

-- | Install a received distribution into a receiving chain.
--
-- The distribution's sender id must exactly equal the expected context.
-- This rejects distributions from another group, epoch, roster or member.
receiveGroupDistribution
    :: GroupContext
    -> SK.SenderKeyDistributionMessage
    -> IO (Either GroupSessionError GroupSession)
receiveGroupDistribution ctx dist
    | SK.skdSenderId dist /= contextSenderId ctx = pure (Left ContextMismatch)
    | otherwise = do
        er <- SK.processSenderKeyDistribution dist
        pure $ case er of
            Left e -> Left (GroupCryptoError e)
            Right st -> Right (GroupSession ctx st)

------------------------------------------------------------------------
-- Message encoding
------------------------------------------------------------------------

-- | Encode a signed SenderKeys message with strict length prefixes.
encodeGroupMessage :: SK.SenderKeyMessage -> ByteString
encodeGroupMessage msg =
    let sid = SK.skmSenderId msg
        ct = SK.skmCiphertext msg
    in "UVGM1"
        <> putWord16BE (fromIntegral (BS.length sid)) <> sid
        <> putWord32BE (SK.skmIteration msg)
        <> putWord32BE (fromIntegral (BS.length ct)) <> ct
        <> SK.skmTag msg
        <> SK.skmSignature msg

-- | Decode a group message.  Rejects wrong magic, truncated fields,
-- inconsistent lengths, oversized payloads and trailing bytes.
decodeGroupMessage :: ByteString -> Maybe SK.SenderKeyMessage
decodeGroupMessage bs
    | BS.length bs > groupMessageMaxSize = Nothing
    | BS.length bs < 5 + 2 + 4 + 4 + 16 + 64 = Nothing
    | BS.take 5 bs /= "UVGM1" = Nothing
    | otherwise =
        let afterMagic = BS.drop 5 bs
            sidLen = fromIntegral (BS.index afterMagic 0) * 256
                   + fromIntegral (BS.index afterMagic 1) :: Int
        in if sidLen == 0 || sidLen > 512
            then Nothing
            else
                let sid = BS.take sidLen (BS.drop 2 afterMagic)
                    afterSid = BS.drop (2 + sidLen) afterMagic
                in if BS.length sid /= sidLen || BS.length afterSid < 4 + 4 + 16 + 64
                    then Nothing
                    else
                        let iter = word32 (BS.take 4 afterSid)
                            ctLen = fromIntegral (word32 (BS.take 4 (BS.drop 4 afterSid))) :: Int
                            rest = BS.drop 8 afterSid
                        in if ctLen > groupMessageMaxSize || BS.length rest /= ctLen + 16 + 64
                            then Nothing
                            else
                                let ct = BS.take ctLen rest
                                    tag = BS.take 16 (BS.drop ctLen rest)
                                    sig = BS.take 64 (BS.drop (ctLen + 16) rest)
                                in Just SK.SenderKeyMessage
                                    { SK.skmSenderId = sid
                                    , SK.skmIteration = iter
                                    , SK.skmCiphertext = ct
                                    , SK.skmTag = tag
                                    , SK.skmSignature = sig
                                    }
  where
    word32 b = foldl (\acc w -> acc * 256 + fromIntegral w) 0 (BS.unpack b) :: Word32

------------------------------------------------------------------------
-- Messaging
------------------------------------------------------------------------

-- | Prefix bound into every group plaintext.
plaintextContext :: GroupContext -> ByteString
plaintextContext ctx = contextSenderId ctx <> "|"

-- | Encrypt a group message as @member@ in the current group state.
--
-- Fails closed when the session epoch or roster hash does not match the
-- current state, when the sender is not an authorized member, or when the
-- SenderKeys chain rejects the operation.
encryptGroupMessage
    :: GroupState
    -> MemberId
    -> GroupSession
    -> ByteString            -- ^ application plaintext
    -> IO (Either GroupSessionError (GroupSession, ByteString))
encryptGroupMessage st sender session plaintext
    | gcMemberId (gsContext session) /= sender = pure (Left ContextMismatch)
    | gcEpoch (gsContext session) /= groupStateEpoch st = pure (Left EpochMismatch)
    | gcRosterHash (gsContext session) /= groupStateRosterHash st = pure (Left RosterMismatch)
    | not (isAuthorizedSender st sender) = pure (Left SenderNotAuthorized)
    | otherwise = do
        er <- SK.encryptSenderKey (gsState session)
            (plaintextContext (gsContext session) <> plaintext)
        pure $ case er of
            Left e -> Left (GroupCryptoError e)
            Right (st', msg) -> Right (session { gsState = st' }, encodeGroupMessage msg)

-- | Decrypt a group message in the current group state.
--
-- The session context must match the current epoch and roster hash, the
-- message sender must be an authorized member, and the embedded context
-- must be verified before any plaintext is returned.
decryptGroupMessage
    :: GroupState
    -> GroupSession
    -> ByteString            -- ^ wire bytes
    -> Word64                -- ^ current POSIX seconds
    -> IO (Either GroupSessionError (GroupSession, ByteString))
decryptGroupMessage st session wire nowSecs
    | gcEpoch (gsContext session) /= groupStateEpoch st = pure (Left EpochMismatch)
    | gcRosterHash (gsContext session) /= groupStateRosterHash st = pure (Left RosterMismatch)
    | otherwise = case decodeGroupMessage wire of
        Nothing -> pure (Left MalformedMessage)
        Just msg -> do
            let ctx = gsContext session
            if SK.skmSenderId msg /= contextSenderId ctx
                then pure (Left ContextMismatch)
                else if not (isAuthorizedSender st (gcMemberId ctx))
                    then pure (Left SenderNotInRoster)
                    else do
                        er <- SK.decryptSenderKey (gsState session) msg nowSecs
                        pure $ case er of
                            Left e -> Left (GroupCryptoError e)
                            Right (st', pt) ->
                                let prefix = plaintextContext ctx
                                in if BS.take (BS.length prefix) pt /= prefix
                                    then Left ContextMismatch
                                    else Right (session { gsState = st' }
                                        , BS.drop (BS.length prefix) pt)
