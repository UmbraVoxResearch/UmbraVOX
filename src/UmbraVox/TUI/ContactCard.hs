-- SPDX-License-Identifier: Apache-2.0
-- | The user's contact card in the TUI (owner decision 2026-12-18;
-- doc/recovery/CONTACT-CARD.md section 3): issued with a fresh date each
-- time it is shown, its token made on first use and replaced on request,
-- which revokes every earlier card at once.  The screen is
-- "UmbraVox.TUI.Contacts.Share".
module UmbraVox.TUI.ContactCard
    ( contactCardURIFor
    , contactCardLink
    , usableCard
    , cardDay
    , cardDateRefusal
    , cardStoredContact
    , addContactFromCard
    , updateContactAddresses
    ) where

import Control.Monad (filterM, when)
import qualified Data.ByteString as BS
import Data.Maybe (isJust)
import Data.IORef (readIORef)
import Data.List (nubBy)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word32)

import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.OwnRelay (noteCardRelays, refreshOwnRelay)
import UmbraVox.App.Relays (namedRelays)
import UmbraVox.App.Shutdown (lockedRefused)
import UmbraVox.App.Startup (addPendingContact, syncContactsFromStore)
import UmbraVox.Identity.Card
    ( CardDateProblem(..), CardDates(..), CardKind(..), CardOffer(..), CardRelay(..), ContactCard(..)
    , cardDateProblem, cardFingerprint, cardMaxEndpoints, cardMaxRelays, cardRelaysValid, contactCardURI
    , currentCardMinute, parseContactCardURI, signCardFor )
import UmbraVox.Identity.CardAddress (HostClass(..), classifyHost, refusedCardHost)
import UmbraVox.Identity.CardLease (cardDefaultLifetimeDays, identityStoreLiveCardToken, issueCardDates)
import UmbraVox.Identity.Pin (Fingerprint, InvEndpoint(..), shortFingerprint)
import UmbraVox.Identity.Store
    ( ContactState(..), IdentityStore, StoredContact(..), cardTokenLen, identityStoreCardToken, identityStoreIdentity
    , identityStoreSetCardToken
    , identityStoreSetContactEndpoints )
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeRelay (nudgeRelayRuntime)
import UmbraVox.TUI.Types

-- | The card's link and how many addresses it carries, with the default
-- lifetime.
contactCardURIFor :: AppState -> IdentityStore -> Bool -> IO (Either String (String, Int))
contactCardURIFor st store renew =
    fmap (\(uri, n, _) -> (uri, n)) <$> contactCardLink st store renew cardDefaultLifetimeDays

-- | Issue the card now, valid for @days@: its link, how many addresses it
-- carries and the minute it expires.  @renew@ makes a new token first.
contactCardLink :: AppState -> IdentityStore -> Bool -> Int -> IO (Either String (String, Int, Word32))
contactCardLink st store renew days = do
    old <- identityStoreCardToken store
    live <- identityStoreLiveCardToken store
    token <- if renew || BS.null old then randomBytes cardTokenLen else pure old
    saved <- if token == old then pure (Right ()) else identityStoreSetCardToken store token
    case saved of
        Left e -> pure (Left ("The contact card could not be saved: " ++ show e))
        Right () -> issueCardDates store token days >>= either (pure . Left) (\dates -> do
            -- A new or revived card has its slot at the relays again (A5):
            -- park it now, not at the parking loop's next round.
            when (token /= live) (nudgeRelayRuntime (asConfig st))
            signCardLink st store token dates)

signCardLink :: AppState -> IdentityStore -> BS.ByteString -> CardDates
             -> IO (Either String (String, Int, Word32))
signCardLink st store token dates = do
    let cfg = asConfig st
    relayOnly <- readIORef (cfgRelayOnly cfg)
    advertised <- readIORef (cfgAdvertisedEndpoints cfg)
    name <- readIORef (cfgDisplayName cfg)
    refused <- mapM (refusedCardHost . invHost) advertised
    -- Relay-only gives no address to anyone.
    let usable = [ e | (e, False) <- zip advertised refused ]
        endpoints = if relayOnly then [] else take cardMaxEndpoints usable
        ik = identityStoreIdentity store
    relays <- cardRelays cfg
    edSec <- toByteString (ikEd25519Secret ik)
    mCard <- signCardFor edSec (ikX25519Public ik) token dates
        (if null name then Nothing else Just name) (CardOffer CardReusable relays) endpoints
    let problem
            | null relays && null endpoints = "A contact card needs a relay: set one up in Settings first"
            | otherwise = "The contact card could not be made"
    pure $ maybe (Left problem)
        (\uri -> Right (uri, length endpoints, cdExpires dates)) (mCard >>= contactCardURI)

-- | The relays a card names: those in use (the user's or the own one), a name
-- as a name, with the announce key when known; those a card cannot carry are
-- left out.
cardRelays :: AppConfig -> IO [CardRelay]
cardRelays cfg = do
    refreshOwnRelay cfg
    entries <- namedRelays cfg
    fit <- filterM usableHost (map relay entries)
    pure (take cardMaxRelays (nubBy (\a b -> crKey a == crKey b) fit))
  where
    relay (e, announce) = CardRelay (reHost e) (fromIntegral (rePort e)) (reKey e) announce
    usableHost r = (cardRelaysValid [r] &&) . not <$> refusedCardHost (crHost r)

-- | The UTC day of a card's minute.
cardDay :: Word32 -> String
cardDay m = formatTime defaultTimeLocale "%Y-%m-%d" (posixSecondsToUTCTime (fromIntegral m * 60))

-- | Why the card's dates rule it out now, naming this device's date so a
-- wrong clock shows.
cardDateRefusal :: ContactCard -> IO (Maybe String)
cardDateRefusal card = do
    now <- currentCardMinute
    let dates = ccDates card
        here = " (this device says " ++ cardDay now ++ "): "
    pure $ case cardDateProblem now dates of
        Nothing -> Nothing
        Just CardExpired -> Just ("Card expired on " ++ cardDay (cdExpires dates) ++ here
                                  ++ "ask for a new one, or check your clock")
        Just CardFromFuture -> Just ("Card is dated " ++ cardDay (cdIssued dates) ++ here
                                     ++ "check your clock and theirs")

-- | The card with the addresses that may be used: a local one only when the
-- user ticked it.
usableCard :: [InvEndpoint] -> ContactCard -> ContactCard
usableCard ticked card = card { ccEndpoints = filter fine (ccEndpoints card) }
  where
    fine e = classifyHost (invHost e) /= HostLocal || e `elem` ticked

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
addContactFromCard :: AppState -> [InvEndpoint] -> String -> IO ()
addContactFromCard st ticked raw = do
    -- Without an open store the row would only be in memory, also after a
    -- lock from a preview made before it.
    hidden <- behindCover st
    stored <- isJust <$> readIORef (cfgIdentityStore (asConfig st))
    if hidden then status st lockedRefused
    else if not stored then status st "No identity store is open: nothing was saved"
    else addCard
  where
    addCard = do
        mCard <- parseContactCardURI raw
        mfp <- maybe (pure Nothing) cardFingerprint mCard
        case (mCard, mfp) of
            (Just card, Just fp) -> cardDateRefusal card >>= maybe (do
                r <- addPendingContact (asConfig st) (cardStoredContact (usableCard ticked card) fp)
                noteCardRelays (asConfig st) (ccRelays card)
                status st $ either (\e -> "Add contact failed: " ++ show e)
                    (const ("Contact added from a card (pending until accepted): " ++ shortFingerprint fp
                            ++ "; connect to it to send your request")) r) (status st)
            _ -> status st "Not a valid contact card (umbravox://card#...)"

-- | Take the addresses of a card for the stored contact with the same keys
-- (the user pressed "Update addresses"): only the addresses change, a local
-- one only when ticked.  Checked again here, as the preview may be old:
-- not locked, not blocked, the card in date.  A card with no usable address
-- changes nothing.  Nothing is connected.
updateContactAddresses :: AppState -> [InvEndpoint] -> String -> IO ()
updateContactAddresses st ticked raw = do
    let cfg = asConfig st
    hidden <- behindCover st
    mStore <- readIORef (cfgIdentityStore cfg)
    mCard <- parseContactCardURI raw
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    blocked <- maybe (pure False) (isBlockedFingerprint cfg) mfp
    case (mStore, mCard, mfp) of
        _ | hidden -> status st lockedRefused
        (Just store, Just card, Just fp)
            | blocked -> status st (shortFingerprint fp ++ " is blocked: nothing was stored or sent")
            | otherwise -> cardDateRefusal card >>= maybe (replace store fp (ccEndpoints (usableCard ticked card)))
                                                          (status st)
        _ -> status st "Not a valid contact card (umbravox://card#...)"
  where
    replace _ _ [] = status st "The card has no address to use: nothing changed"
    replace store fp endpoints = do
        r <- identityStoreSetContactEndpoints store fp endpoints
        syncContactsFromStore (asConfig st) store
        status st $ either (\e -> "Update failed: " ++ show e)
            (const ("Addresses updated: " ++ shortFingerprint fp)) r

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]
