-- SPDX-License-Identifier: Apache-2.0
-- | The Invite dialog ("UmbraVox.App.InviteForm").  The invitation is made
-- off the interface thread, since naming a relay may look names up.
module UmbraVox.TUI.Invite
    ( openInvite
    , showInvitationActions
    ) where

import Control.Concurrent (forkIO)
import Control.Monad (void, when)
import Data.IORef

import UmbraVox.App.Proxy (advertisedNow)
import UmbraVox.App.Connection (HelperNow(..), helperNow)
import UmbraVox.App.Invite
import UmbraVox.App.InviteForm
import UmbraVox.Identity.Card (CardKind(..))
import UmbraVox.Identity.Cards (OwnCard(..))
import UmbraVox.TUI.ContactCard (cardDay)
import UmbraVox.TUI.Contacts.Nearby (openNearby)
import UmbraVox.TUI.Contacts.ShareViews
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.RuntimeReach (toggleRequestPolicy)
import UmbraVox.TUI.Types

-- | What the user can do with an invitation.
type Use = AppState -> CardText -> IO ()

uses :: [(String, Use)]
uses =
    [ ("Copy link", copyLink)
    , ("Show QR", \st card -> openQrView st card False)
    , ("Save", \st card -> saveCard st card False) ]

-- | The dialog's state: the form, the invitation made of it (dropped when the
-- form changes), and what leads elsewhere.
data Dialog = Dialog
    { dgState :: !AppState
    , dgForm  :: !(IORef InviteForm)
    , dgMade  :: !(IORef (Maybe (Invitation, Bool)))
    , dgPaste :: IO ()
    }

openInvite :: AppState -> IO () -> IO ()
openInvite st paste = do
    d <- Dialog st <$> newIORef newInviteForm <*> newIORef Nothing <*> pure paste
    showForm d [] Nothing

showForm :: Dialog -> [String] -> Maybe Int -> IO ()
showForm d extra chosen = do
    f <- readIORef (dgForm d)
    let rows = formRows f
        actions = [ (label, make d False use) | (label, use) <- uses ]
        m = (plainModal "invite" "Invite Someone" (rows ++ formNotes f ++ extra) actions)
            { mdRows = zip [0 ..] (rowActions d), mdEdit = Just (typing d)
            , mdSelected = Just (maybe (length rows + 1) id chosen) }
    showModal (dgState d) m

change :: Dialog -> Maybe Int -> (InviteForm -> InviteForm) -> IO ()
change d row f = do
    modifyIORef' (dgForm d) f
    writeIORef (dgMade d) Nothing
    showForm d [] row

rowActions :: Dialog -> [IO ()]
rowActions d =
    [ pure ()
    , change d (Just 1) (chooseKind CardOneUse)
    , change d (Just 2) (chooseKind CardReusable)
    , change d (Just 3) toggleAsk ]

typing :: Dialog -> Typed -> IO ()
typing d t = change d Nothing $ case t of
    Typed s -> typeLabel s
    Pasted s -> typeLabel s
    Erased -> eraseLabel

-- | Whether the open dialog is the one with id @view@.
showing :: AppState -> String -> IO Bool
showing st view = readIORef (asDialogMode st) >>= \case
    Just (DlgModal m) -> pure (mdId m == view)
    _ -> pure False

make :: Dialog -> Bool -> Use -> IO ()
make d direct use = readIORef (dgMade d) >>= \case
    Just (inv, switched) -> done d direct use inv switched
    Nothing -> do
        f <- readIORef (dgForm d)
        -- A second Enter lands on a button that does nothing.
        showModal (dgState d) (plainModal "invite-making" "Invite Someone" ["Making the invitation..."]
            [("Please wait", pure ())]) { mdSelected = Just 1 }
        void (forkIO (createInvitation (asConfig (dgState d)) (specOf direct f) >>= made d direct use))

made :: Dialog -> Bool -> Use -> Either InviteError Invitation -> IO ()
made d direct use result = do
    open <- showing (dgState d) "invite-making"
    case result of
        Right inv -> do
            let st = dgState d
            when (ivRequestsOff inv) (toggleRequestPolicy st)
            writeIORef (dgMade d) (Just (inv, ivRequestsOff inv))
            if open then done d direct use inv (ivRequestsOff inv)
            else setStatus st "Invitation made: see Invitations (F4)"
        Left InviteNeedsRelay -> when open (noHelper d)
        Left e -> when open (showForm d ["It could not be made: " ++ show e] Nothing)

cardText :: Invitation -> CardText
cardText inv = CardText (ivLink inv) day ("invitation-" ++ day) Nothing
  where
    day = cardDay (ocUntil (ivCard inv))

done :: Dialog -> Bool -> Use -> Invitation -> Bool -> IO ()
done d direct use inv switched = do
    let st = dgState d
    writeIORef (asFocus st) ChatPane
    silent <- maybe False hnFailing <$> helperNow (asConfig st)
    showForm d ("" : madeLines direct switched (silent && not direct)) Nothing
    use st (cardText inv)

-- | No relay: not a failure but the next steps.
noHelper :: Dialog -> IO ()
noHelper d = do
    let st = dgState d
        cfg = asConfig st
    reachable <- (not . null) <$> advertisedNow cfg
    relayOnly <- readIORef (cfgRelayOnly cfg)
    let direct = reachable && not relayOnly
        lead = [ "No helper is known yet.", "UmbraVOX needs one to connect you over the internet."
               , "For an invitation or an entry code, ask the project page,"
               , "a friend or a local group." ]
        more = [ "Invite directly shows your internet address to that person." | direct ]
        actions = [ ("Enter an entry code", dgPaste d) ]
            ++ [ ("Invite directly", make d True copyLink) | direct ]
            ++ [ ("Find people nearby", leaveModal st >> openNearby st) ]
    showModal st (plainModal "invite-no-helper" "Invite Someone" (lead ++ more) actions)

-- | The same three uses for an invitation listed later.
showInvitationActions :: AppState -> CardText -> [(String, IO ())]
showInvitationActions st card = [ (label, use st card) | (label, use) <- uses ]
