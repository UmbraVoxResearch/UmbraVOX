-- SPDX-License-Identifier: Apache-2.0
-- | The entry code of a relay, for the headless relay
-- ("UmbraVox.Runtime.RelayNode") and the app's helper
-- ("UmbraVox.App.Helping").
module UmbraVox.Identity.RelayCode
    ( signedRelayCode
    ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Identity.Bootstrap (Entry)
import UmbraVox.Identity.EntryCode (EntryCode(..), EntryRelay(..), entryCodeLink, signEntryCode)
import UmbraVox.Network.DHT.RelayAnnounce (relayAnnounceOwner, relayAnnounceSeed)

-- | Issued at @now@ for 90 days and signed with a key derived from the relay
-- secret under a label of its own, so the relay needs no second key; the
-- sequence is the time of issue.  'Nothing' when it does not encode.
signedRelayCode :: Entry -> ByteString -> Word64 -> IO (Maybe String)
signedRelayCode entry secret now = do
    seed <- HKDFFFI.hkdfSHA256 (C8.pack "UmbraVOX_RelayEntryCodeKey_v1") secret (C8.pack "ed25519") 32
    announce <- relayAnnounceSeed secret >>= maybe (pure Nothing) relayAnnounceOwner
    signed <- maybe (pure Nothing) (signEntryCode seed . code) announce
    pure (signed >>= entryCodeLink)
  where
    code announce = EntryCode BS.empty now now (now + 90 * 86400) [EntryRelay entry announce]
