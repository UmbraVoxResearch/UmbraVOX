-- SPDX-License-Identifier: Apache-2.0
-- | Where the holder of a contact card finds its owner's current address
-- (owner amendment MVP-S03/S07, work order WF-06, review finding R03;
-- doc/recovery/CONTACT-CARD.md section 3).
--
-- A card carries up to four addresses, fixed when it was made.  An owner
-- whose address changes, or who made the card before advertising one, could
-- not be found by it: the request stopped at "no address to connect to".
-- The card reach record closes that: the owner stores their current
-- address under a slot that every holder of the card can compute, on the
-- DHT the user opted into, and a holder looks it up before dialling the
-- card's own addresses.
--
-- > capability = HKDF-SHA256(salt = X_owner, IKM = token, info = cardReachLabel, 32)
--
-- The capability takes the place of the private pairwise capability of
-- presence v2 ('UmbraVox.Network.DHT.Presence'): the same encrypted record
-- under an epoch-rotating opaque slot key, with the owner's identity
-- signature inside, checked by the reader against the card's Ed25519 key.
-- So a storer sees what it sees for any presence slot, and a holder who
-- opens the record knows the address was published by the card's issuer.
-- The label differs from the card knock's ('UmbraVox.Protocol.Knock.cardKnockKey'):
-- a knock key is never a lookup key, and the other way round.
--
-- What the capability does not give: the private presence of the owner's
-- contacts (pairwise capabilities, exchanged on acceptance, under another
-- derivation) or a trusted address.  A holder shares the slot's signing
-- key with the owner, so a holder can overwrite the slot; a forged or
-- replayed record then fails the identity signature or the freshness check
-- at every reader, and only availability is lost (the threat model's row
-- for the DHT).  Nothing here authenticates an identity: the dial is pinned
-- to the card's keys by the handshake.
--
-- Publication is the owner's choice ('UmbraVox.TUI.RuntimeNetwork.cardReachInputs'):
-- nothing is stored unless the user runs the DHT, accepts card requests,
-- has made a card and advertises an address.
module UmbraVox.Network.CardReach
    ( cardReachLabel
    , cardReachCapability
    , publishCardReach
    , resolveCardReach
    ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Identity.Card (ContactCard(..))
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.DHT (DHTState, PresenceError(..), publishPresence, resolvePresence)
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Record (RecordError(..))
import UmbraVox.Network.PresenceHint (PresenceHint(..), decodeHints, encodeHints)

-- | The domain label of the card reach capability.
cardReachLabel :: BS.ByteString
cardReachLabel = C8.pack "UmbraVOX-card-reach-v1"

-- | The slot capability of a card: 'Nothing' unless the token is the 16
-- bytes a card carries and the owner's X25519 key is 32 bytes.  Whoever
-- holds the card derives it; nothing else does.
cardReachCapability :: BS.ByteString -> BS.ByteString -> IO (Maybe BS.ByteString)
cardReachCapability token xOwner
    | BS.length token /= 16 || BS.length xOwner /= 32 = pure Nothing
    | otherwise = Just <$> HKDFFFI.hkdfSHA256 xOwner token cardReachLabel 32

-- | Store the owner's current direct addresses under the card's slot (one
-- presence v2 record, 'UmbraVox.Network.DHT.publishPresence'); returns the
-- number of peers asked to store it.  Refuses an empty address list (a
-- record must carry one) and a malformed token or key.
publishCardReach
    :: DHTState
    -> BS.ByteString      -- ^ owner identity Ed25519 secret seed (32 bytes)
    -> BS.ByteString      -- ^ the card's 16-byte token
    -> BS.ByteString      -- ^ the owner's X25519 identity public key (32 bytes)
    -> [InvEndpoint]      -- ^ the addresses to publish
    -> Word64             -- ^ now (POSIX seconds)
    -> SendRPC
    -> IO (Either RecordError Int)
publishCardReach st secret token xOwner endpoints now sendRPC = do
    mCap <- cardReachCapability token xOwner
    case (mCap, encodeHints (map DirectHint endpoints)) of
        (Just cap, Just payload)
            | not (null endpoints) -> publishPresence st secret cap payload now sendRPC
        _ -> pure (Left (RecordMalformed "card reach: bad token, key or addresses"))

-- | Look up a card's reach record: the slot of the card's token, opened
-- with the card's Ed25519 key as the pinned owner ('UmbraVox.Network.DHT.resolvePresence'
-- checks the slot, the freshness, the decryption and that signature).
-- Fails closed; the hints are untrusted addresses until the handshake.
resolveCardReach
    :: DHTState
    -> ContactCard
    -> Word64             -- ^ now (POSIX seconds)
    -> SendRPC
    -> IO (Either PresenceError [PresenceHint])
resolveCardReach st card now sendRPC = do
    mCap <- cardReachCapability (ccToken card) (ccX25519Public card)
    case mCap of
        Nothing -> pure (Left (PresenceRecordError (RecordMalformed "card reach: bad card")))
        Just cap -> do
            er <- resolvePresence st (ccEd25519Public card) cap now sendRPC
            pure $ case er of
                Left e -> Left e
                Right payload -> maybe
                    (Left (PresenceRecordError (RecordMalformed "card reach: bad hints")))
                    Right (decodeHints payload)
