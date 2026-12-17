-- SPDX-License-Identifier: Apache-2.0
-- | The first-run DHT question (owner decisions 2026-12-17: the slider's
-- "one question at first run", S1 "all settings in the encrypted store").
--
-- "Let your contacts find you when your address changes? (your IP is
-- visible to DHT nodes)".  The answer is kept in the encrypted identity
-- store under 'dhtConsentKey', shown in the status bar and changed in
-- Settings (the DHT entry of the Discovery tab).
--
-- Rules:
--
-- * Asked only when an identity store is unlocked and holds no answer;
--   without a store nothing is asked and the DHT stays off (presence needs
--   the stored contacts anyway).
-- * Asked before anything goes onto the network (the caller asks before the
--   listener, mDNS and the DHT start).
-- * No terminal, end of input, or any answer but yes means no.  An answer
--   that was typed is remembered; no terminal or end of input is not, so
--   the question comes again at the next start with a terminal.
module UmbraVox.App.Consent
    ( dhtConsentKey
    , dhtQuestion
    , readDHTConsent
    , writeDHTConsent
    , resolveDHTConsent
    ) where

import Data.Char (isSpace, toLower)
import Data.IORef (readIORef)
import qualified Data.ByteString.Char8 as C8

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.Identity.Store (identityStoreSetSetting, identityStoreSetting)

-- | The identity-store setting that holds the answer: @yes@ or @no@.
dhtConsentKey :: String
dhtConsentKey = "dht.consent"

-- | The question, as asked at first run.
dhtQuestion :: String
dhtQuestion =
    "Let your contacts find you when your address changes? (your IP is visible to DHT nodes) [y/N] "

-- | The stored answer; 'Nothing' without a store, without an answer, or
-- with a value this version did not write (asked again then).
readDHTConsent :: AppConfig -> IO (Maybe Bool)
readDHTConsent cfg = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure Nothing
        Just store -> do
            v <- identityStoreSetting store dhtConsentKey
            pure $ case fmap C8.unpack v of
                Just "yes" -> Just True
                Just "no" -> Just False
                _ -> Nothing

-- | Keep the answer in the identity store.
writeDHTConsent :: AppConfig -> Bool -> IO (Either String ())
writeDHTConsent cfg yes = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure (Left "no identity store: the answer cannot be kept")
        Just store -> do
            r <- identityStoreSetSetting store dhtConsentKey
                (Just (C8.pack (if yes then "yes" else "no")))
            pure (either (Left . show) Right r)

-- | The answer for this run: the stored one, or else the one read with
-- @readAnswer@ ('Nothing' for no terminal or end of input).  A typed
-- answer is stored; yes is only @y@ or @yes@ (any case).
resolveDHTConsent :: AppConfig -> IO (Maybe String) -> IO Bool
resolveDHTConsent cfg readAnswer = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure False
        Just _ -> do
            stored <- readDHTConsent cfg
            case stored of
                Just b -> pure b
                Nothing -> do
                    mAnswer <- readAnswer
                    case mAnswer of
                        Nothing -> pure False
                        Just answer -> do
                            let yes = map toLower (trim answer) `elem` ["y", "yes"]
                            _ <- writeDHTConsent cfg yes
                            pure yes
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
