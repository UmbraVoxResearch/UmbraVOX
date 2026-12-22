-- SPDX-License-Identifier: Apache-2.0
-- | The user's contact card in the TUI (owner decision 2026-12-18;
-- doc/recovery/CONTACT-CARD.md section 3): made on first use, and replaced
-- on request, which revokes the old card at once.  The screen is
-- "UmbraVox.TUI.Contacts.Share".
module UmbraVox.TUI.ContactCard
    ( contactCardURIFor
    , cardStoredContact
    , addContactFromCard
    ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.IORef (readIORef)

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
