-- SPDX-License-Identifier: Apache-2.0
-- | Making and ending invitations: personal cards with the user's tick, the
-- relays in use and the default lifetime (STEP-1 section 4).  The screens
-- call these.
module UmbraVox.App.Invite
    ( InviteSpec(..)
    , Invitation(..)
    , InviteError(..)
    , createInvitation
    , invitationLink
    , cancelInvitation
    , deleteInvitation
    , cardRelays
    ) where

import Control.Monad (filterM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (readIORef)
import Data.List (nubBy)

import UmbraVox.App.Proxy (advertisedNow)
import UmbraVox.App.Config (AppConfig(..), PendingRequest(..), RequestPolicy(..))
import UmbraVox.App.OwnRelay (refreshOwnRelay)
import UmbraVox.App.Relays (namedRelays)
import UmbraVox.App.RequestClose (closeRequestsWhere)
import UmbraVox.App.Startup (nudgeRelayRuntime)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Card
    ( CardDates(..), CardKind, CardOffer(..), CardRelay(..), cardMaxEndpoints, cardMaxRelays
    , cardRelaysValid, contactCardURI, currentCardMinute, signCardFor )
import UmbraVox.Identity.CardAddress (refusedCardHost)
import UmbraVox.Identity.Cards (CardTerms(..), NewCard(..), OwnCard(..), cardDefaultDays)
import UmbraVox.Identity.LiveCards (LiveCard(..))
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Identity.Store
    ( IdentityStore, StoreError, identityStoreCancelCard, identityStoreDeleteCard, identityStoreIdentity
    , identityStoreNewCardWith )
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))

data InviteSpec = InviteSpec
    { isLabel    :: !String    -- ^ only this user sees it
    , isKind     :: !CardKind
    , isAskFirst :: !Bool
    , isDirect   :: !Bool      -- ^ "Invite directly": carries addresses
    }

data Invitation = Invitation
    { ivLink        :: !String
    , ivCard        :: !OwnCard
    , ivRequestsOff :: !Bool
      -- ^ requests are not set to card: nobody can use the invitation yet
    }

data InviteError
    = InviteNoStore
    | InviteNeedsRelay              -- ^ no relay, and no address to give
    | InviteNotSaved !StoreError
    | InviteNotSigned
    deriving stock (Eq, Show)

-- | The relays a card names: those in use (the user's or the own one), a name
-- as a name, with the announce key when known; those a card cannot carry are
-- left out.
cardRelays :: AppConfig -> IO [CardRelay]
cardRelays cfg = refreshOwnRelay cfg >> currentRelays cfg

-- | 'cardRelays' as they are known now: nothing is drawn or looked up.
currentRelays :: AppConfig -> IO [CardRelay]
currentRelays cfg = do
    entries <- namedRelays cfg
    fit <- filterM usableHost (map relay entries)
    pure (take cardMaxRelays (nubBy (\a b -> crKey a == crKey b) fit))
  where
    relay (e, announce) = CardRelay (reHost e) (fromIntegral (rePort e)) (reKey e) announce
    usableHost r = (cardRelaysValid [r] &&) . not <$> refusedCardHost (crHost r)

-- | The addresses an invitation gives: none in relay-only.
directAddresses :: AppConfig -> Bool -> IO [InvEndpoint]
directAddresses cfg wanted = do
    relayOnly <- readIORef (cfgRelayOnly cfg)
    advertised <- advertisedNow cfg
    usable <- filterM (fmap not . refusedCardHost . invHost) advertised
    pure (if wanted && not relayOnly then take cardMaxEndpoints usable else [])

createInvitation :: AppConfig -> InviteSpec -> IO (Either InviteError Invitation)
createInvitation cfg spec = readIORef (cfgIdentityStore cfg) >>= \case
    Nothing -> pure (Left InviteNoStore)
    Just store -> do
        relays <- cardRelays cfg
        endpoints <- directAddresses cfg (isDirect spec)
        if null relays && null endpoints then pure (Left InviteNeedsRelay) else do
            now <- currentCardMinute
            let new = NewCard (isLabel spec) (isKind spec) (cardDefaultDays (isKind spec))
            made <- identityStoreNewCardWith store now new (CardTerms (isAskFirst spec) relays)
            case made of
                Left e -> pure (Left (InviteNotSaved e))
                Right card -> do
                    nudgeRelayRuntime cfg
                    signed cfg store card endpoints

signed :: AppConfig -> IdentityStore -> OwnCard -> [InvEndpoint] -> IO (Either InviteError Invitation)
signed cfg store card endpoints = do
    link <- signLink cfg store card (ctRelays (ocTerms card)) endpoints
    off <- (/= RequestsCard) <$> readIORef (cfgRequestPolicy cfg)
    pure (maybe (Left InviteNotSigned) (\l -> Right (Invitation l card off)) link)

-- | The link of a card, signed with the record's own dates and kind.
signLink :: AppConfig -> IdentityStore -> OwnCard -> [CardRelay] -> [InvEndpoint] -> IO (Maybe String)
signLink cfg store card relays endpoints = do
    name <- readIORef (cfgDisplayName cfg)
    let ik = identityStoreIdentity store
    secret <- toByteString (ikEd25519Secret ik)
    made <- signCardFor secret (ikX25519Public ik) (ocToken card) (CardDates (ocMade card) (ocUntil card))
        (if null name then Nothing else Just name) (CardOffer (ocKind card) relays)
        endpoints
    pure (made >>= contactCardURI)

-- | The link of a card made before, with the relays as they are now; with
-- those it was made with when there is none.
invitationLink :: AppConfig -> OwnCard -> Bool -> IO (Maybe String)
invitationLink cfg card direct = readIORef (cfgIdentityStore cfg) >>= \case
    Nothing -> pure Nothing
    Just store -> do
        now <- currentRelays cfg
        let relays = if null now then ctRelays (ocTerms card) else now
        directAddresses cfg direct >>= signLink cfg store card relays

-- | End a card: the requests waiting on it close and its slot goes.
cancelInvitation :: AppConfig -> ByteString -> IO (Either InviteError ())
cancelInvitation = endCard identityStoreCancelCard

deleteInvitation :: AppConfig -> ByteString -> IO (Either InviteError ())
deleteInvitation = endCard identityStoreDeleteCard

endCard
    :: (IdentityStore -> ByteString -> IO (Either StoreError ()))
    -> AppConfig -> ByteString -> IO (Either InviteError ())
endCard end cfg token
    | BS.null token = pure (Right ())
    | otherwise = readIORef (cfgIdentityStore cfg) >>= \case
        Nothing -> pure (Left InviteNoStore)
        Just store -> end store token >>= \case
            Left e -> pure (Left (InviteNotSaved e))
            Right () -> do
                _ <- closeRequestsWhere cfg ((== Just token) . fmap lcToken . prCard)
                nudgeRelayRuntime cfg
                pure (Right ())
