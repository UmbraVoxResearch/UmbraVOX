-- SPDX-License-Identifier: Apache-2.0
-- | What the app remembers to keep chats up ("UmbraVox.App.KeepSession").
module UmbraVox.App.KeepTable
    ( KeepTable(..)
    , SessionKeep(..)
    , Plan(..)
    , emptyKeepTable
    ) where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)

-- | A registered session.  Times are monotonic microseconds.
data SessionKeep = SessionKeep
    { skStartedByUs :: !Bool
    , skSince       :: !Word64
    , skHeard       :: !Word64
    , skPinged      :: !(Maybe Word64)  -- ^ a keepalive without an answer
    , skSpread      :: !Word8
    }

-- | A lost chat that is being brought back.
data Plan = Plan
    { plRow   :: !Int           -- ^ the session whose history has the line
    , plSince :: !Word64
    , plNext  :: !Word64        -- ^ when to dial
    , plTries :: !Int
    , plBusy  :: !Bool          -- ^ a dial is running
    , plLine  :: !String        -- ^ the line in the history now
    }

data KeepTable = KeepTable
    { kbRunning  :: !Bool
    , kbSessions :: !(Map Int SessionKeep)
    , kbGone     :: !(Map Int ByteString)  -- ^ ended rows to move into the next session
    , kbDropped  :: !(Set Int)             -- ^ ended by us: the second of two
    , kbPlans    :: !(Map ByteString Plan) -- ^ by the contact's fingerprint
    , kbRecent   :: !(Map ByteString (Word64, Int))
      -- ^ when a chat was last brought back, and after how many tries
    }

emptyKeepTable :: KeepTable
emptyKeepTable = KeepTable False Map.empty Map.empty Set.empty Map.empty Map.empty
