-- SPDX-License-Identifier: Apache-2.0
-- | What may be done with a decoded bootstrap manifest (owner decision
-- D22-21): pure rules, nothing is stored or dialled here.
--
-- A signer is trusted only by the user's explicit answer at the first
-- import; a new key is a new signer.  A newer manifest of a trusted signer is
-- imported by hand, an older one or another one with the same sequence is
-- refused.  A list warns 'expiryWarning' before it expires and its nodes are
-- not used from then on.  Removing a signer removes its list.
module UmbraVox.Identity.BootstrapTrust
    ( Trusted
    , ListStatus(..)
    , ImportKind(..)
    , ImportRefusal(..)
    , expiryWarning
    , listStatus
    , checkImport
    , importManifest
    , removeSigner
    , usablePeers
    , usableRelays
    ) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

import UmbraVox.Identity.Bootstrap (Entry, Manifest(..), manifestClockSkew)

-- | The accepted manifest of each trusted signer key.
type Trusted = Map.Map ByteString Manifest

data ListStatus = ListValid | ListExpiresSoon | ListExpired
    deriving stock (Eq, Show)

-- | 14 days, in seconds.
expiryWarning :: Word64
expiryWarning = 14 * 86400

listStatus :: Word64 -> Manifest -> ListStatus
listStatus now m
    | now >= mfExpires m = ListExpired
    | mfExpires m - now <= expiryWarning = ListExpiresSoon
    | otherwise = ListValid

-- | What an import would do, for the preview.
data ImportKind
    = NewSigner   -- ^ needs the user's explicit trust in the signer
    | NewerList
    | SameList    -- ^ already imported
    deriving stock (Eq, Show)

data ImportRefusal
    = ListIsExpired
    | IssuedInFuture
    | OlderSequence
    | ConflictingContent  -- ^ the same sequence with other content
    | SignerNotTrusted
    | TooManySigners      -- ^ the store keeps lists of four signers
    deriving stock (Eq, Show)

checkImport :: Word64 -> Trusted -> Manifest -> Either ImportRefusal ImportKind
checkImport now trusted m
    | mfIssued m > now && mfIssued m - now > manifestClockSkew = Left IssuedInFuture
    | listStatus now m == ListExpired = Left ListIsExpired
    | otherwise = case Map.lookup (mfSigner m) trusted of
        Nothing -> Right NewSigner
        Just old
            | mfSequence m < mfSequence old -> Left OlderSequence
            | mfSequence m > mfSequence old -> Right NewerList
            | m == old -> Right SameList
            | otherwise -> Left ConflictingContent

-- | Import after the preview.  @trustSigner@ is the user's explicit answer;
-- it matters only for a signer not yet trusted.
importManifest :: Word64 -> Bool -> Trusted -> Manifest -> Either ImportRefusal Trusted
importManifest now trustSigner trusted m = do
    kind <- checkImport now trusted m
    if kind == NewSigner && not trustSigner
        then Left SignerNotTrusted
        else Right (Map.insert (mfSigner m) m trusted)

removeSigner :: ByteString -> Trusted -> Trusted
removeSigner = Map.delete

-- | The entries of every list that has not expired.
usablePeers, usableRelays :: Word64 -> Trusted -> [Entry]
usablePeers now = concatMap mfPeers . unexpired now
usableRelays now = concatMap mfRelays . unexpired now

unexpired :: Word64 -> Trusted -> [Manifest]
unexpired now = filter ((/= ListExpired) . listStatus now) . Map.elems
