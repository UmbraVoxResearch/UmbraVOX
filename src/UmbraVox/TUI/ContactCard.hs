-- SPDX-License-Identifier: Apache-2.0
-- | The user's contact card in the TUI (owner decision 2026-12-18;
-- doc/recovery/CONTACT-CARD.md section 3): shown from the Privacy panel
-- (F5, k), made on first use, and replaced on request ("new"), which
-- revokes the old card at once.
module UmbraVox.TUI.ContactCard
    ( showContactCard
    , contactCardText
    , contactCardURIFor
    , cardStoredContact
    , addContactFromCard
    ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Char (isSpace, toLower)
import Data.IORef (readIORef, writeIORef)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.App.Startup (addPendingContact)
import UmbraVox.Identity.Card
    ( ContactCard(..), cardFingerprint, cardMaxEndpoints, contactCardURI, parseContactCardURI
    , signContactCard )
import UmbraVox.Identity.Pin (Fingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    ( ContactState(..), IdentityStore, StoredContact(..), cardTokenLen, identityStoreCardToken, identityStoreIdentity
    , identityStoreSetCardToken )
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeRelay (nudgeRelayRuntime)
import UmbraVox.TUI.Types

-- | Open the card prompt: the card, what it carries, and "new" to replace
-- it.  Without an identity store there is no card.
showContactCard :: AppState -> IO ()
showContactCard st = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    case mStore of
        Nothing -> status st "A contact card needs the identity store (start without --ephemeral)"
        Just store -> do
            r <- contactCardText st store False
            either (status st) (openCardPrompt st store) r

openCardPrompt :: AppState -> IdentityStore -> String -> IO ()
openCardPrompt st store text = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt text (cardAnswer st store)))

-- | "new" makes a new card (the old stops working); anything else closes.
cardAnswer :: AppState -> IdentityStore -> String -> IO ()
cardAnswer st store answer
    | map toLower (filter (not . isSpace) answer) == "new" = do
        r <- contactCardText st store True
        case r of
            Left e -> status st e
            Right text -> do
                logEvent (asConfig st) "card.renewed" []
                status st "New contact card made; the old one no longer works"
                openCardPrompt st store text
    | otherwise = pure ()

-- | The card prompt's text, making a token first when there is none (or
-- a new one when @renew@).
contactCardText :: AppState -> IdentityStore -> Bool -> IO (Either String String)
contactCardText st store renew = do
    r <- contactCardURIFor st store renew
    name <- readIORef (cfgDisplayName (asConfig st))
    pure $ fmap (\(uri, n) ->
        "Your contact card. Whoever holds it can send you a contact request while requests are CARD"
        ++ " (with requests NONE only your contacts connect); share it only with people you want"
        ++ " requests from. It carries " ++ (if null name then "no name" else "your name")
        ++ ", your public keys and " ++ show n ++ " address(es): " ++ uri
        ++ "   While requests are CARD and Internet discovery is on, your advertised address and your"
        ++ " configured relays are also published under this card on the discovery network, so a holder"
        ++ " finds you after your address changes; with a relay configured (Settings, F2: Discovery, 7)"
        ++ " a holder's request also reaches you through it, behind NAT and in relay-only, where only"
        ++ " a relay you both configured does; a new card ends all that for the old one."
        ++ "   Type new and Enter for a new card (the old one stops working at once); Enter closes.") r

-- | The card's URI and how many addresses it carries.
contactCardURIFor :: AppState -> IdentityStore -> Bool -> IO (Either String (String, Int))
contactCardURIFor st store renew = do
    let cfg = asConfig st
    old <- identityStoreCardToken store
    token <- if renew || BS.null old then randomBytes cardTokenLen else pure old
    saved <- if token == old then pure (Right ()) else identityStoreSetCardToken store token
    -- A new card is a new slot at the relays (A5, 2026-12-19): park it now,
    -- not at the parking loop's next round.
    when (token /= old) (either (const (pure ())) (const (nudgeRelayRuntime cfg)) saved)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    advertised <- readIORef (cfgAdvertisedEndpoints cfg)
    name <- readIORef (cfgDisplayName cfg)
    -- Relay-only gives no address to anyone.
    let endpoints = if relayOnly then [] else take cardMaxEndpoints advertised
        ik = identityStoreIdentity store
    edSec <- toByteString (ikEd25519Secret ik)
    mCard <- signContactCard edSec (ikX25519Public ik) token (if null name then Nothing else Just name) endpoints
    pure $ case (saved, mCard >>= contactCardURI) of
        (Left e, _) -> Left ("The contact card could not be saved: " ++ show e)
        (_, Nothing) -> Left "The contact card could not be made"
        (_, Just uri) -> Right (uri, length endpoints)

-- | The pending contact a card gives: its keys, name, addresses and the
-- card's token (so the request can be sent again, finding WF-01).  Pending
-- until the peer accepts our request: no chat, knock, presence or relay.
cardStoredContact :: ContactCard -> Fingerprint -> StoredContact
cardStoredContact card fp = StoredContact
    { scFingerprint = fp, scEd25519Public = ccEd25519Public card, scX25519Public = ccX25519Public card
    , scName = ccName card, scVerified = False, scEndpoints = ccEndpoints card
    , scCapability = BS.empty, scRelays = [], scState = ContactPending, scCardToken = ccToken card }

-- | Add contact with a card: the card's identity is stored pending, pinned
-- from now on, with the card's token.  Importing never connects (no
-- automatic network request on import, UAT-04); connecting to the pending
-- contact sends the request with the card's knock.
addContactFromCard :: AppState -> String -> IO ()
addContactFromCard st raw = do
    mCard <- parseContactCardURI raw
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    case (mCard, mfp) of
        (Just card, Just fp) -> do
            r <- addPendingContact (asConfig st) (cardStoredContact card fp)
            status st $ either (\e -> "Add contact failed: " ++ show e)
                (const ("Contact added from a card (pending until accepted): " ++ shortFingerprint fp
                        ++ "; connect to it to send your request")) r
        _ -> status st "Not a valid contact card (umbravox://card#...)"

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]
