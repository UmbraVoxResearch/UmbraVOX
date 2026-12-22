-- SPDX-License-Identifier: Apache-2.0
-- | Share My Contact (UX contract, review of v0.7.0 section 3; A7 part 3):
-- the signed card as its text link, in pages that fit 80x24, and a new
-- card.  The link holds public keys, a name, addresses and the card's
-- token; no private key.  The link is made once for the screens of one
-- opening, so its pages always belong together.  A7 part 4 adds the QR view,
-- saving and copying, the new link form and expiry here (D22-02, D22-03,
-- D22-14); the existing QR encoder takes 25x25 digits only and cannot hold
-- a card.
module UmbraVox.TUI.Contacts.Share
    ( openShareContact
    ) where

import Data.IORef (readIORef)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Identity.Store (IdentityStore)
import UmbraVox.TUI.ContactCard (contactCardURIFor)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.Types

-- | Link characters in one row, and rows on one page.
rowChars, pageRows :: Int
rowChars = 46
pageRows = 9

-- | The card as shown: its link and how many addresses it carries.
data Shared = Shared IdentityStore String Int

openShareContact :: AppState -> IO ()
openShareContact st = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    case mStore of
        Nothing -> setStatus st "A contact card needs the identity store (start without --ephemeral)"
        Just store -> withCard st store False (\shared -> linkView st shared 0)

-- | Make the link (a new card when @renew@) and go on with it.
withCard :: AppState -> IdentityStore -> Bool -> (Shared -> IO ()) -> IO ()
withCard st store renew act = do
    r <- contactCardURIFor st store renew
    either (setStatus st) (\(uri, n) -> act (Shared store uri n)) r

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks n xs = take n xs : chunks n (drop n xs)

linkView :: AppState -> Shared -> Int -> IO ()
linkView st shared@(Shared _ uri addresses) page = do
    policy <- readIORef (cfgRequestPolicy (asConfig st))
    name <- readIORef (cfgDisplayName (asConfig st))
    let pages = chunks pageRows (chunks rowChars uri)
        page' = max 0 (min page (length pages - 1))
        body =
            [ "Public card: your keys, " ++ (if null name then "no name" else "your name") ++ ", "
                ++ show addresses ++ " address(es)."
            , "No private key. Give it only to people you"
            , "want requests from."
            , case policy of
                RequestsCard -> "Requests are CARD: its holders can ask."
                RequestsNone -> "Requests are NONE: set CARD (F5) to use it."
            , "Link, part " ++ show (page' + 1) ++ " of " ++ show (length pages)
                ++ " (join all parts):" ]
            ++ concat (take 1 (drop page' pages))
        actions = pageButtons 1 page' (length pages) (linkView st shared)
            ++ [ ("About it", aboutView st shared), ("New card", confirmRenew st shared) ]
    showModal st (plainModal ("share-" ++ show page') "Share My Contact" body actions)

aboutView :: AppState -> Shared -> IO ()
aboutView st shared = showModal st (plainModal "share-about" "About Your Card"
    [ "While requests are CARD:"
    , "- whoever holds it can send you a request;"
    , "- with Internet discovery on, your advertised"
    , "  address and your relays are published under"
    , "  it, so holders find you after you move;"
    , "- with a relay set (F2: Discovery, 7), requests"
    , "  reach you through it, behind NAT too; in"
    , "  relay-only only a relay you both set does."
    , "With requests NONE only contacts connect."
    , "A new card ends all this for the old one." ]
    [ ("Back", linkView st shared 0) ])

confirmRenew :: AppState -> Shared -> IO ()
confirmRenew st shared@(Shared store _ _) = showModal st (plainModal "share-renew" "New Card"
    [ "Make a new card?"
    , "The old one stops working at once: whoever"
    , "holds only the old one cannot send a request." ]
    [ ("Make it now", renew), ("Back", linkView st shared 0) ])
  where
    renew = withCard st store True $ \made -> do
        logEvent (asConfig st) "card.renewed" []
        linkView st made 0
        setStatus st "New contact card made; the old one no longer works"
