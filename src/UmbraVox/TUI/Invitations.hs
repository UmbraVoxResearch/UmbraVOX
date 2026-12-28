-- SPDX-License-Identifier: Apache-2.0
-- | The invitations made, their state and Cancel.
module UmbraVox.TUI.Invitations
    ( openInvitations
    ) where

import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.App.Invite
import UmbraVox.App.InvitationList
import UmbraVox.Identity.Card (currentCardMinute)
import UmbraVox.Identity.Cards (OwnCard(..))
import UmbraVox.Identity.LiveCards (LiveCard(..))
import UmbraVox.Identity.Store (identityStoreCards)
import UmbraVox.TUI.ContactCard (cardDay)
import UmbraVox.TUI.Contacts.ShareViews (CardText(..))
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.Invite (showInvitationActions)
import UmbraVox.TUI.Types

pageSize :: Int
pageSize = 6

openInvitations :: AppState -> IO ()
openInvitations st = listed st 0

cardsNow :: AppState -> IO [OwnCard]
cardsNow st = readIORef (cfgIdentityStore (asConfig st))
    >>= maybe (pure []) identityStoreCards

listed :: AppState -> Int -> IO ()
listed st page = do
    cards <- cardsNow st
    now <- currentCardMinute
    let (page', shown) = paged pageSize page cards
        body
            | null cards = ["No invitations yet."]
            | otherwise = [ show n ++ ". " ++ safeText 56 (invitationLine now c) | (n, c) <- shown ]
        choose = zip [0 ..] [ detail st c | (_, c) <- shown ]
    showModal st (plainModal ("invitations-" ++ show page') "Invitations" body
        (pageButtons pageSize page' (length cards) (listed st))) { mdRows = choose }

detail :: AppState -> OwnCard -> IO ()
detail st card = do
    now <- currentCardMinute
    let state = invitationState now card
        body = [ safeText 40 (ocLabel card) ++ ": " ++ stateWord state
               , "Valid until " ++ cardDay (ocUntil card) ++ " (UTC)." ]
        back = ("Back", listed st 0)
    actions <- if state == InvOpen then openActions st card else pure
        [ ("Delete", leaveModal st >> ended st (deleteInvitation (asConfig st) (ocToken card))) ]
    showModal st (plainModal "invitation" "Invitation" body (actions ++ [back]))

openActions :: AppState -> OwnCard -> IO [(String, IO ())]
openActions st card = do
    link <- invitationLink (asConfig st) card False
    let day = cardDay (ocUntil card)
        use l = showInvitationActions st (CardText l day ("invitation-" ++ day) Nothing)
    pure (maybe [] use link ++ [("Cancel invitation", confirm st card)])

confirm :: AppState -> OwnCard -> IO ()
confirm st card = do
    requests <- readIORef (cfgRequests (asConfig st))
    let waiting = length [ () | r <- Map.elems requests, Just l <- [prCard r], lcToken l == ocToken card ]
        body = [ "Cancel this invitation?" ]
            ++ [ show waiting ++ " waiting request(s) on it will be closed." | waiting > 0 ]
        yes = leaveModal st >> ended st (cancelInvitation (asConfig st) (ocToken card))
    showModal st (plainModal "invitation-cancel" "Cancel Invitation" body
        [ ("Yes, cancel it", yes), ("No", detail st card) ])

ended :: AppState -> IO (Either InviteError ()) -> IO ()
ended st act = act >>= \case
    Left e -> setStatus st ("Not changed: " ++ show e)
    Right () -> listed st 0
