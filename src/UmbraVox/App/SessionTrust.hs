-- SPDX-License-Identifier: Apache-2.0
-- | Whether a session's peer is verified (owner decision 2026-12-18;
-- doc/recovery/CONTACT-CARD.md, W6 and W7): a session is verified when it
-- is pinned to a contact ('cfgSessionPeers') whose fingerprint the user
-- compared and marked verified.  Every other remote session (an accepted
-- request, a card, trust on first use, Glare) is UNVERIFIED: marked in the
-- session list and on the separator, and it gets no file.
module UmbraVox.App.SessionTrust
    ( sessionPeerVerified
    , markUnverified
    , unverifiedMark
    , isMarkedUnverified
    ) where

import Data.IORef (readIORef)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import UmbraVox.App.Config (AppConfig(..), SessionId)
import UmbraVox.App.Types (SessionInfo(..))
import UmbraVox.Chat.Contacts (isVerifiedContact)
import UmbraVox.Identity.Pin (Fingerprint(..))

-- | The session's pinned peer is a verified contact.
sessionPeerVerified :: AppConfig -> SessionId -> IO Bool
sessionPeerVerified cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    cl <- readIORef (cfgContacts cfg)
    pure (maybe False (\fpb -> isVerifiedContact (Fingerprint fpb) cl) (Map.lookup sid peers))

-- | The sessions for display: a remote session whose peer is not verified
-- gets 'unverifiedMark' before its name.  Computed each frame, so a
-- verification shows at once; local sessions (notes) are not marked.
markUnverified :: AppConfig -> Map SessionId SessionInfo -> IO (Map SessionId SessionInfo)
markUnverified cfg sessions = do
    peers <- readIORef (cfgSessionPeers cfg)
    cl <- readIORef (cfgContacts cfg)
    let verified sid = maybe False (\fpb -> isVerifiedContact (Fingerprint fpb) cl) (Map.lookup sid peers)
        mark sid si = case siTransport si of
            Just _ | not (verified sid) -> si { siPeerName = unverifiedMark ++ siPeerName si }
            _ -> si
    pure (Map.mapWithKey mark sessions)

-- | The mark before an unverified peer's name in the session list.
unverifiedMark :: String
unverifiedMark = "[?] "

-- | A session marked by 'markUnverified'.
isMarkedUnverified :: SessionInfo -> Bool
isMarkedUnverified si = unverifiedMark `isPrefixOf` siPeerName si
