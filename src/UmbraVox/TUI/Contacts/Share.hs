-- SPDX-License-Identifier: Apache-2.0
-- | Share My Card (UX contract, review of v0.7.0 section 3; A7 parts 3
-- and 4a): the signed card as its text link, in pages that fit 80x24, its
-- lifetime, and a new card.  The link holds public keys, a name, addresses
-- and the card's token; no private key.  One opening is one card: every
-- page shows the same bytes, and so do the QR view, saving and copying
-- ("UmbraVox.TUI.Contacts.ShareViews", D22-02).
module UmbraVox.TUI.Contacts.Share
    ( openShareContact
    , openMyIdentity
    ) where

import Data.IORef (readIORef)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Identity.CardLease (cardDefaultLifetimeDays, cardLifetimeChoices)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (formatFingerprint, identityFingerprint, shortFingerprint)
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.RuntimeReach (toggleRequestPolicy)
import UmbraVox.Identity.Store (IdentityStore, identityStoreFingerprint)
import UmbraVox.TUI.ContactCard (cardDay, contactCardLink)
import UmbraVox.TUI.Contacts.ShareViews
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.Types

-- | Link characters in one row, and rows on one page.
rowChars, pageRows :: Int
rowChars = 46
pageRows = 5

-- | The card as shown: its link, how many addresses it carries, the day it
-- expires and its lifetime in days.
data Shared = Shared IdentityStore String Int String Int

openShareContact :: AppState -> IO ()
openShareContact st = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    case mStore of
        Nothing -> setStatus st "A contact card needs the identity store (start without --ephemeral)"
        Just store -> withCard st store False cardDefaultLifetimeDays (\shared -> linkView st shared 0)

-- | My Identity (F3): the display name and the full fingerprint, both
-- public.  @editName@ opens the name prompt.
openMyIdentity :: AppState -> IO () -> IO ()
openMyIdentity st editName = do
    name <- readIORef (cfgDisplayName (asConfig st))
    mine <- readIORef (cfgIdentity (asConfig st))
    fp <- maybe (pure Nothing)
        (\ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)) mine
    showModal st (maybe id (joinValue " " . fingerprintRows) fp $ plainModal "my-identity" "My Identity"
        ([ "Name your contacts see:", "  " ++ claimedName 32 (Just name), "Your fingerprint:" ]
            ++ map ("  " ++) (maybe ["(no identity yet)"] fingerprintRows fp)
            ++ [ "It is public. A contact compares it with what", "they see, to verify you." ])
        [ ("Edit Name", leaveModal st >> editName), ("Share My Card", openShareContact st) ])

-- | Issue the card (with a new token when @renew@) and go on with it.  When
-- it cannot be issued, say why and still offer a new one.
withCard :: AppState -> IdentityStore -> Bool -> Int -> (Shared -> IO ()) -> IO ()
withCard st store renew days act = contactCardLink st store renew days >>= either refused shown
  where
    shown (uri, n, expires) = act (Shared store uri n (cardDay expires) days)
    refused why = do
        setStatus st why
        showModal st (plainModal "share-failed" "Share My Card"
            ["No card can be shown:", take 46 why, drop 46 why]
            [("New card", confirmRenew st store days (openShareContact st))])

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks n xs = take n xs : chunks n (drop n xs)

linkView :: AppState -> Shared -> Int -> IO ()
linkView st shared page = linkViewSaying st shared page ["This is your own contact card."]

-- | 'linkView' with @heading@ as its first rows.
linkViewSaying :: AppState -> Shared -> Int -> [String] -> IO ()
linkViewSaying st shared@(Shared store uri addresses expires days) page heading = do
    fingerprint <- identityStoreFingerprint store
    policy <- readIORef (cfgRequestPolicy (asConfig st))
    name <- readIORef (cfgDisplayName (asConfig st))
    let pages = chunks pageRows (chunks rowChars uri)
        page' = max 0 (min page (length pages - 1))
        body =
            heading ++
            [ "Public: your keys, " ++ (if null name then "no name" else "your name") ++ ", "
                ++ show addresses ++ " address(es)."
            , "No private key. Whoever gets it can send"
            , "you a request. Valid until " ++ expires ++ "."
            , case policy of
                RequestsCard -> "Requests are CARD: its holders can ask."
                RequestsNone -> "Requests are NONE: press Take requests."
            , "Link, part " ++ show (page' + 1) ++ " of " ++ show (length pages)
                ++ " (join all parts):" ]
            ++ concat (take 1 (drop page' pages))
        card = CardText uri expires ("card-" ++ maybe "own" shortFingerprint fingerprint ++ "-" ++ expires)
            (formatFingerprint <$> fingerprint)
        takes = if policy == RequestsCard then "Stop requests" else "Take requests"
        actions = pageButtons 1 page' (length pages) (linkView st shared)
            ++ [ (takes, toggleRequestPolicy st >> linkView st shared page')
               , ("Show QR", openQrView st card False), ("Text", openTextView st card)
               , ("Save", saveCard st card False)
               , ("Copy Link", copyLink st card >> linkViewSaying st shared page' copyRows)
               , ("About it", aboutView st shared), ("Lifetime", lifetimeView st shared)
               , ("New card", confirmRenew st store days (linkView st shared 0)) ]
    showModal st (joinValue "" (concat (take 1 (drop page' pages)))
        (plainModal ("share-" ++ show page') "Share My Card" body actions))

-- | What the dialog says after Copy Link: the status line is cut at 80
-- columns.
copyRows :: [String]
copyRows = [ "Copy requested (your terminal may ignore it).", "Other programs may read it." ]

aboutView :: AppState -> Shared -> IO ()
aboutView st shared = showModal st (plainModal "share-about" "About Your Card"
    [ "While requests are CARD:"
    , "- whoever holds it can send you a request;"
    , "- with Internet discovery on, your advertised"
    , "  address and forwarding servers are listed under"
    , "  it, so holders find you after you move;"
    , "- with a forwarding server (F2: Discovery, 7),"
    , "  requests reach you through it, behind NAT too;"
    , "  in relay-only only one you both set does."
    , "With requests NONE only contacts connect."
    , "A new card ends all this for the old one." ]
    [ ("Back", linkView st shared 0) ])

lifetimeView :: AppState -> Shared -> IO ()
lifetimeView st shared@(Shared store _ _ _ days) = showModal st (plainModal "share-life" "Card Lifetime"
    [ "This card: " ++ show days ++ " day(s). Choose another:"
    , "A shorter time does not end copies you gave"
    , "out before; New card does." ]
    ([ (show d ++ "d", withCard st store False d (\made -> linkView st made 0))
     | d <- cardLifetimeChoices ] ++ [("Back", linkView st shared 0)]))

confirmRenew :: AppState -> IdentityStore -> Int -> IO () -> IO ()
confirmRenew st store days back = showModal st (plainModal "share-renew" "New Card"
    [ "Make a new card?"
    , "Every earlier copy stops working at once:"
    , "whoever holds only an old one cannot send a"
    , "request." ]
    [ ("Make it now", renew), ("Back", back) ])
  where
    renew = withCard st store True days $ \made -> do
        logEvent (asConfig st) "card.renewed" []
        linkView st made 0
        setStatus st "New contact card made; the old ones no longer work"
