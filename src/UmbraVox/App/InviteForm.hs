-- SPDX-License-Identifier: Apache-2.0
-- | What the Invite dialog holds and says, without its drawing.  Pure.
module UmbraVox.App.InviteForm
    ( InviteForm(..)
    , newInviteForm
    , typeLabel
    , eraseLabel
    , chooseKind
    , toggleAsk
    , formRows
    , formNotes
    , specOf
    , madeLines
    ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)

import UmbraVox.App.Invite (InviteSpec(..))
import UmbraVox.Identity.Card (CardKind(..))
import UmbraVox.Identity.Cards (askByDefault, cardDefaultDays, cardLabelMax)

data InviteForm = InviteForm
    { ifLabel :: !String
    , ifKind  :: !CardKind
    , ifAsk   :: !Bool
    , ifNote  :: !String
    }

newInviteForm :: InviteForm
newInviteForm = InviteForm "" CardOneUse (askByDefault CardOneUse) ""

-- | A character a label cannot hold is named at once (D25-56).
typeLabel :: String -> InviteForm -> InviteForm
typeLabel typed f
    | any refused text = f { ifNote = "A name here takes plain letters, digits and signs only." }
    | otherwise = f { ifLabel = take cardLabelMax (ifLabel f ++ text), ifNote = "" }
  where
    text = filter (`notElem` ("\r\n\t" :: String)) typed
    refused c = c < ' ' || c > '~' || c == '[' || c == ']'

eraseLabel :: InviteForm -> InviteForm
eraseLabel f = f { ifLabel = take (length (ifLabel f) - 1) (ifLabel f), ifNote = "" }

chooseKind :: CardKind -> InviteForm -> InviteForm
chooseKind kind f = f { ifKind = kind, ifAsk = askByDefault kind, ifNote = "" }

-- | With several people every one is asked about: accepting many without the
-- user needs a limit that no card holds yet.
toggleAsk :: InviteForm -> InviteForm
toggleAsk f
    | ifKind f == CardOneUse = f { ifAsk = not (ifAsk f), ifNote = "" }
    | otherwise = f { ifNote = "With several people you are asked about each one." }

-- | The four rows that can be chosen.
formRows :: InviteForm -> [String]
formRows f =
    [ "For: " ++ ifLabel f ++ "_   (only you see this)"
    , radio CardOneUse ++ " One person"
    , radio CardReusable ++ " Several people"
    , (if ifAsk f then "(x)" else "( )") ++ " Ask me first" ]
  where
    radio k = if ifKind f == k then "(o)" else "( )"

formNotes :: InviteForm -> [String]
formNotes f =
    [ "Valid for " ++ show (cardDefaultDays (ifKind f)) ++ " days." ]
    ++ [ "Whoever opens it first is connected at once." | ifKind f == CardOneUse, not (ifAsk f) ]
    ++ [ ifNote f | not (null (ifNote f)) ]

specOf :: Bool -> InviteForm -> InviteSpec
specOf direct f = InviteSpec label (ifKind f) (ifAsk f) direct
  where
    trimmed = dropWhileEnd isSpace (dropWhile isSpace (ifLabel f))
    label = if null trimmed then "Someone" else trimmed

-- | @silent@: every helper in use fails to answer.
madeLines :: Bool -> Bool -> Bool -> [String]
madeLines direct switched silent =
    [ "Send the link to your friend. Keep UmbraVOX running." ]
    ++ [ "People with your invitations can now ask to connect." | switched ]
    ++ [ "It shows your internet address to whoever gets it." | direct ]
    ++ [ "Your helper does not answer yet: the link works once it does." | silent ]
