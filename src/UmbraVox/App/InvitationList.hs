-- SPDX-License-Identifier: Apache-2.0
-- | How an invitation made before is described.  Pure.
module UmbraVox.App.InvitationList
    ( InvitationState(..)
    , invitationState
    , invitationLine
    , stateWord
    ) where

import Data.Word (Word32)

import UmbraVox.Identity.Card (cardClockToleranceMinutes)
import UmbraVox.Identity.Cards (CardState(..), OwnCard(..))

data InvitationState = InvOpen | InvUsed | InvTried | InvExpired | InvCancelled
    deriving stock (Eq, Show)

invitationState :: Word32 -> OwnCard -> InvitationState
invitationState now card = case ocState card of
    CardLive
        | now > ocUntil card + cardClockToleranceMinutes -> InvExpired
        | otherwise -> InvOpen
    CardUsed _ _ again -> used again
    CardUsedBefore _ _ again -> used again
    CardCancelled -> InvCancelled
  where
    used again = if again then InvTried else InvUsed

stateWord :: InvitationState -> String
stateWord s = case s of
    InvOpen -> "open"
    InvUsed -> "used"
    InvTried -> "used; somebody else tried"
    InvExpired -> "expired"
    InvCancelled -> "cancelled"

invitationLine :: Word32 -> OwnCard -> String
invitationLine now card = ocLabel card ++ ": " ++ stateWord (invitationState now card)
