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

import qualified Data.ByteString as BS
import Data.Char (isSpace, toLower)
import Data.IORef (readIORef, writeIORef)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.App.Startup (addPersistentContact)
import UmbraVox.Identity.Card
    ( ContactCard(..), cardFingerprint, cardMaxEndpoints, contactCardURI, parseContactCardURI
    , signContactCard )
import UmbraVox.Identity.Pin (Fingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    ( IdentityStore, StoredContact(..), cardTokenLen, identityStoreCardToken, identityStoreIdentity
    , identityStoreSetCardToken )
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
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
        "Your contact card. Whoever holds it can send you a contact request while your stop is Twilight"
        ++ " or Daylight (Dusk and Penumbra answer contacts only); share it only with people you want"
        ++ " requests from. It carries " ++ (if null name then "no name" else "your name")
        ++ ", your public keys and " ++ show n ++ " address(es): " ++ uri
        ++ "   Type new and Enter for a new card (the old one stops working at once); Enter closes.") r

-- | The card's URI and how many addresses it carries.
contactCardURIFor :: AppState -> IdentityStore -> Bool -> IO (Either String (String, Int))
contactCardURIFor st store renew = do
    let cfg = asConfig st
    old <- identityStoreCardToken store
    token <- if renew || BS.null old then randomBytes cardTokenLen else pure old
    saved <- if token == old then pure (Right ()) else identityStoreSetCardToken store token
    stop <- readIORef (cfgReachMode cfg)
    advertised <- readIORef (cfgAdvertisedEndpoints cfg)
    name <- readIORef (cfgDisplayName cfg)
    -- Penumbra gives no address to anyone.
    let endpoints = if stop == Penumbra then [] else take cardMaxEndpoints advertised
        ik = identityStoreIdentity store
    edSec <- toByteString (ikEd25519Secret ik)
    mCard <- signContactCard edSec (ikX25519Public ik) token (if null name then Nothing else Just name) endpoints
    pure $ case (saved, mCard >>= contactCardURI) of
        (Left e, _) -> Left ("The contact card could not be saved: " ++ show e)
        (_, Nothing) -> Left "The contact card could not be made"
        (_, Just uri) -> Right (uri, length endpoints)

-- | The UNVERIFIED contact a card gives: its keys, name and addresses.
cardStoredContact :: ContactCard -> Fingerprint -> StoredContact
cardStoredContact card fp = StoredContact
    { scFingerprint = fp, scEd25519Public = ccEd25519Public card, scX25519Public = ccX25519Public card
    , scName = ccName card, scVerified = False, scEndpoints = ccEndpoints card
    , scCapability = BS.empty, scRelays = [] }

-- | Add contact with a card (CONTACT-CARD.md step 2): the card's identity
-- is stored pending (UNVERIFIED), pinned from now on.  A stored contact
-- keeps no card token, so a request is sent by connecting with the card
-- itself (New connection, 2).
addContactFromCard :: AppState -> String -> IO ()
addContactFromCard st raw = do
    mCard <- parseContactCardURI raw
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    case (mCard, mfp) of
        (Just card, Just fp) -> do
            r <- addPersistentContact (asConfig st) (cardStoredContact card fp)
            status st $ either (\e -> "Add contact failed: " ++ show e)
                (const ("Contact added from a card (pending, UNVERIFIED): " ++ shortFingerprint fp
                        ++ "; to send a request, connect with the card (New connection, 2)")) r
        _ -> status st "Not a valid contact card (umbravox://card#...)"

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]
