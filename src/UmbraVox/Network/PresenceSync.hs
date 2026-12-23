-- SPDX-License-Identifier: Apache-2.0
-- | Contact presence publication and resolution (MVP-NET-DHT, MVP-NET-03).
--
-- Presence records are the only thing the application writes to or reads
-- from the peer-operated DHT or an opt-in private rendezvous service.  The
-- application side of the contract is:
--
--   * Every slot is per contact: the capability arrives in the acceptance
--     notice ('UmbraVox.Identity.Pin.deriveInvitationCapability')
--     and is persisted with the contact ('scCapability').  Nothing derived
--     from a stable fingerprint, display name or address is ever used as a
--     lookup key.
--   * A slot is one direction of one contact and has one writer.  We
--     publish under the capability each contact granted us (received in
--     their acceptance notice, 'scCapability'), and resolve a contact under the
--     capability we granted them (re-derived from our seed and their
--     fingerprint), pinning the inner signature to the contact's Ed25519
--     key.  Presence v2 ('UmbraVox.Network.DHT.Presence'): the DHT record
--     is encrypted, signed by a per-epoch slot key and stored under a key
--     that rotates every epoch.
--   * A record is only as trustworthy as its signature and freshness: the
--     endpoints inside are untrusted hints that still have to pass the
--     authenticated Noise handshake before anything is trusted.  Nothing
--     here authenticates an identity.
--   * Nothing runs unless the user enabled the relevant scope: the DHT
--     announce hook is only installed while DHT participation is running
--     and the rendezvous path only when a target is configured.
--
-- Announcements are spaced at least one second apart so receiving replay
-- windows accept the strictly increasing record timestamps.
module UmbraVox.Network.PresenceSync
    ( -- * Publication
      publishPresenceRound
      -- * Resolution
    , ContactSlot(..)
    , resolveContactPresence
    , resolveContactPresenceUntil
    , PresenceResolution(..)
    ) where

import Control.Concurrent (threadDelay)
import Control.Monad (foldM, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.PresenceHint (PresenceHint(..), decodeHints, directEndpoints, encodeHints)
import UmbraVox.Network.DHT
    ( DHTState, defaultPresenceTTL, publishPresence, resolvePresenceExpiry )
import UmbraVox.Network.DHT.NodeExchange (randomSample)
import UmbraVox.Network.DHT.Record (SignedRecord(..), signRecord)
import UmbraVox.Network.DHT.Transport (DHTTransport, dhtSendRPC)
import UmbraVox.Network.Rendezvous (rendezvousLookupKey)
import UmbraVox.Network.Rendezvous.Client
    ( RendezvousTarget(..), decodeEndpointPayloads, encodeEndpointPayload
    , lookupVerifiedRecords, publishRecord )

-- | Pause between two announcements (microseconds); see the module note.
announceSpacingUs :: Int
announceSpacingUs = 1000000

-- | Encode direct endpoints as a rendezvous record payload (the rendezvous
-- leg carries addresses only; relay hints travel only in encrypted DHT
-- presence).
presencePayload :: [InvEndpoint] -> ByteString
presencePayload = BS.concat . map encodeEndpointPayload

-- | Decode the endpoint hints carried by a verified record.
endpointsOf :: SignedRecord -> Maybe [InvEndpoint]
endpointsOf record = decodeEndpointPayloads (srPayload record)

-- | Publish one round of presence: for every contact capability, sign a
-- fresh record (new nonce, current timestamp, 'defaultPresenceTTL') carrying
-- our hints and store it under the contact's slot.  The DHT record (presence
-- v2, encrypted) carries every hint; the rendezvous record carries only the
-- direct endpoints and is skipped when there are none.
--
-- The DHT leg (@Just state@ and @Just transport@) publishes the record through a
-- Dandelion++ stem when a node is dialable, else with 'Store' RPCs to the @k@ closest
-- known peers ('UmbraVox.Network.DHT' 'publishPresence'; NODE-EXCHANGE.md section 4);
-- a record the node's own replay window refuses as a replay (a newer one of its
-- owner is kept here) is 'Left' there, so the leg counts as failed (fourth review
-- of A5 part 4, N1: it used to count as announced with nothing kept or sent); the
-- rendezvous leg (@Just target@)
-- registers the same record under the rendezvous key for the target's
-- namespace.  Either leg may be absent.  Returns the number of slots that
-- were announced on at least one leg; failures of individual legs are
-- counted, not thrown, so one unreachable service never stops the others.
publishPresenceRound
    :: Maybe DHTState            -- ^ DHT node state (Nothing: no DHT leg)
    -> Maybe DHTTransport        -- ^ DHT node transport (Nothing: no DHT leg)
    -> Maybe RendezvousTarget    -- ^ opt-in private rendezvous service
    -> ByteString                -- ^ our Ed25519 secret seed (record owner)
    -> [PresenceHint]            -- ^ what our contacts may use to reach us
    -> [ByteString]              -- ^ contact capabilities (32 bytes each)
    -> IO Int                    -- ^ slots announced on at least one leg
publishPresenceRound mSt mTransport mTarget secret hints capabilities
    | null hints || BS.length secret /= 32 = pure 0
    | otherwise = case encodeHints hints of
        Nothing -> pure 0
        -- A new order each round: a limit that is reached (a relay's) does
        -- not refuse the same contacts every time.
        Just dhtPayload -> do
            let caps = dedup (filter validCap capabilities)
            order <- randomSample (length caps) caps
            foldM (announceSlot dhtPayload) (0 :: Int) (zip [0 :: Int ..] order)
  where
    validCap cap = BS.length cap == 32
    dedup = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
    direct = directEndpoints hints
    announceSlot payload n (!ix, !cap) = do
        when (ix > 0) (threadDelay announceSpacingUs)
        now <- floor <$> getPOSIXTime :: IO Word64
        dhtOk <- case (mSt, mTransport) of
            (Just st, Just transport) -> do
                r <- publishPresence st secret cap payload now (dhtSendRPC transport)
                pure (either (const False) (> 0) r)
            _ -> pure False
        renOk <- case mTarget of
            Just target | not (null direct) -> do
                er <- signRecord (rtNamespace target) secret now (now + defaultPresenceTTL)
                    (presencePayload direct)
                case er of
                    Left _ -> pure False
                    Right record -> do
                        key <- rendezvousLookupKey (rtNamespace target) cap
                        r <- publishRecord target key record
                        pure (either (const False) (const True) r)
            _ -> pure False
        pure (if dhtOk || renOk then n + 1 else n)

-- | A contact's presence slot: the pinned owner key and the capability
-- granted by us, or received from the contact.
data ContactSlot = ContactSlot
    { csOwner      :: !ByteString   -- ^ contact Ed25519 public key (32 bytes)
    , csCapability :: !ByteString   -- ^ 32-byte capability
    } deriving stock (Eq, Show)

-- | Outcome of resolving a contact's presence.
data PresenceResolution
    = PresenceUnresolved                -- ^ no fresh, owner-signed record found
    | PresenceHints ![PresenceHint]     -- ^ hints from the contact's record
    deriving stock (Eq, Show)

-- | Resolve a contact's presence on every configured leg and return the
-- endpoint hints from the first leg that yields a fresh record signed by
-- the pinned owner.
--
-- The DHT leg uses 'resolvePresence' (presence v2: iterative FIND_VALUE
-- under the slot key of the current, previous and next epoch, then slot
-- owner, freshness, decryption and the pinned identity's signature); the
-- rendezvous leg uses 'lookupVerifiedRecords' and additionally pins the
-- record owner, because the service verifies signatures but cannot know
-- which owner we expect.  Endpoint hints are never trusted for identity.
resolveContactPresence
    :: Maybe DHTState
    -> Maybe DHTTransport
    -> Maybe RendezvousTarget
    -> ContactSlot
    -> IO PresenceResolution
resolveContactPresence mSt mTransport mTarget slot =
    maybe PresenceUnresolved (PresenceHints . fst)
        <$> resolveContactPresenceUntil mSt mTransport mTarget slot

-- | 'resolveContactPresence', with the expiry of the record the hints came
-- from.
resolveContactPresenceUntil
    :: Maybe DHTState -> Maybe DHTTransport -> Maybe RendezvousTarget -> ContactSlot
    -> IO (Maybe ([PresenceHint], Word64))
resolveContactPresenceUntil mSt mTransport mTarget slot
    | BS.length (csOwner slot) /= 32 || BS.length (csCapability slot) /= 32 =
        pure Nothing
    | otherwise = do
        now <- floor <$> getPOSIXTime :: IO Word64
        fromDHT <- case (mSt, mTransport) of
            (Just st, Just transport) -> do
                er <- resolvePresenceExpiry st (csOwner slot) (csCapability slot) now
                        (dhtSendRPC transport)

                pure $ case er of
                    Right (payload, expiry) -> (\hs -> (hs, expiry)) <$> decodeHints payload
                    Left _ -> Nothing
            _ -> pure Nothing
        case fromDHT of
            Just found -> pure (Just found)
            Nothing -> case mTarget of
                Nothing -> pure Nothing
                Just target -> do
                    key <- rendezvousLookupKey (rtNamespace target) (csCapability slot)
                    er <- lookupVerifiedRecords target key now
                    pure $ case er of
                        Left _ -> Nothing
                        Right records -> case [ (map DirectHint eps, srExpiry r)
                            | r <- records
                            , constantEq (srOwner r) (csOwner slot)
                            , Just eps <- [endpointsOf r]
                            ] of
                                [] -> Nothing
                                (found : _) -> Just found
