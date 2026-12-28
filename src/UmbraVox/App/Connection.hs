-- SPDX-License-Identifier: Apache-2.0
-- | What the Connection page says (D25-84): the helper in use, what it can
-- see and how the chosen chat runs.
module UmbraVox.App.Connection
    ( helperMark
    , HelperNow(..)
    , ChatNow(..)
    , connectionLines
    , helperNow
    ) where

import Data.IORef (readIORef)
import Data.List (find)
import Data.Maybe (listToMaybe)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.RelayHealth (isFailing)
import UmbraVox.App.RelayPick (KnownRelay(..), RelaySource(..), RelayState(..))
import UmbraVox.App.Relays (namedRelays)
import UmbraVox.Identity.Store (identityStoreRelays)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))

helperMark :: String
helperMark = "[1 helper]"

data HelperNow = HelperNow
    { hnName        :: !String
    , hnProvisional :: !Bool  -- ^ named by a contact or a link only
    , hnFailing     :: !Bool  -- ^ every try since the last success failed
    }

data ChatNow = NoChat | ChatHelped | ChatDirect | ChatDown

-- | The first helper in use that does not fail; failing only when all do.
helperNow :: AppConfig -> IO (Maybe HelperNow)
helperNow cfg = do
    health <- readIORef (cfgRelayHealth cfg)
    entries <- map fst <$> namedRelays cfg
    let working = filter (not . isFailing health . reKey) entries
    state <- readIORef (cfgIdentityStore cfg) >>= mapM identityStoreRelays
    pure (describe health state <$> listToMaybe (working ++ entries))
  where
    describe health state e = HelperNow (reHost e ++ ":" ++ show (rePort e))
        (maybe False (provisional e) state) (isFailing health (reKey e))
    provisional e s = maybe False ((== [FromContact]) . krSources) (find ((== reKey e) . krKey) (rsKnown s))

-- | The helper's name is shown as given: the screen cleans it.
connectionLines :: Bool -> Maybe HelperNow -> ChatNow -> [String]
connectionLines offline helper chat = own offline helper ++ [""] ++ chatLines chat ++ [""] ++ sees

own :: Bool -> Maybe HelperNow -> [String]
own True _ = ["You are offline."]
own _ Nothing = ["Waiting for a helper: none is known.", "Enter an entry code or open an invitation."]
own _ (Just h) =
    [ "Your helper:", "  " ++ hnName h ]
    ++ [ "For now: it was named by an invitation. Another is used once known." | hnProvisional h ]
    ++ [ "Waiting for a helper: it does not answer. UmbraVOX keeps trying." | hnFailing h ]

chatLines :: ChatNow -> [String]
chatLines chat = case chat of
    NoChat -> []
    ChatHelped -> ["This chat: connected through one helper."]
    ChatDirect -> ["This chat: direct. You see each other's internet address."]
    ChatDown -> ["This chat: not connected.", "Unless you ended it, UmbraVOX reconnects by itself."]

sees :: [String]
sees = ["One helper can see who is talking (internet addresses), not what."]
