-- SPDX-License-Identifier: Apache-2.0
-- | The sign of a new message in the terminal window title: a fixed sign,
-- never a name, a text or a count.  Pure; memory only.
module UmbraVox.App.TitleSign
    ( ChatKey
    , TitleState(..)
    , initialTitle
    , arrivedIn
    , readChat
    , onlyChats
    , titleStep
    , signOn
    , signOff
    ) where

import Data.ByteString (ByteString)
import qualified Data.Set as Set

-- | A conversation: its pinned contact, or else its session number.
type ChatKey = Either Int ByteString

data TitleState = TitleState
    { tsWanted :: !Bool  -- ^ the setting
    , tsUnread :: !(Set.Set ChatKey)
    , tsShown  :: !Bool  -- ^ the sign is in the title now
    } deriving stock (Eq, Show)

initialTitle :: TitleState
initialTitle = TitleState True Set.empty False

arrivedIn, readChat :: ChatKey -> TitleState -> TitleState
arrivedIn key t = t { tsUnread = Set.insert key (tsUnread t) }
readChat key t = t { tsUnread = Set.delete key (tsUnread t) }

-- | Forget what belongs to conversations that are gone.
onlyChats :: [ChatKey] -> TitleState -> TitleState
onlyChats live t = t { tsUnread = Set.intersection (tsUnread t) (Set.fromList live) }

-- | What to write to the terminal now, @hidden@ being covered or locked.
titleStep :: Bool -> TitleState -> (TitleState, String)
titleStep hidden t
    | want == tsShown t = (t, "")
    | otherwise = (t { tsShown = want }, if want then signOn else signOff)
  where
    want = not hidden && tsWanted t && not (Set.null (tsUnread t))

-- | Keep the old title on the terminal's stack, then set the sign.  The
-- title ends with ST, not BEL: no bell anywhere.
signOn :: String
signOn = "\ESC[22;2t\ESC]2;*\ESC\\"

-- | An empty title for terminals without the stack, then the old one back.
signOff :: String
signOff = "\ESC]2;\ESC\\\ESC[23;2t"
