-- SPDX-License-Identifier: Apache-2.0
-- | The user's display name (D22-41): optional at the first start (an
-- empty one gets a random word of the app's own generator), kept in the
-- encrypted identity store and read again at every start and unlock.  It
-- is what contact cards and LAN announcements carry, so it is printable
-- ASCII and no longer than a card holds.
module UmbraVox.App.DisplayName
    ( NamePrompt
    , checkDisplayName
    , chooseDisplayName
    , displayNameIntro
    , askDisplayName
    , loadDisplayName
    , keepDisplayName
    ) where

import qualified Data.ByteString.Char8 as C8
import Data.Char (isControl, ord)
import Data.IORef (readIORef, writeIORef)
import Data.List (dropWhileEnd)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.Identity.Pin (invitationMaxNameLength, sanitizeDisplayName)
import UmbraVox.Identity.Store (identityStoreSetSetting, identityStoreSetting)

-- | One line typed at the name prompt; 'Nothing' when the terminal gives
-- nothing.
type NamePrompt = IO (Maybe String)

nameKey :: String
nameKey = "display_name"

-- | A typed name: trimmed, 'Right Nothing' when empty, or why it is
-- refused.
checkDisplayName :: String -> Either String (Maybe String)
checkDisplayName raw
    | any isControl raw = Left "a name cannot hold control characters"
    | any (\c -> ord c > 0x7E) name = Left "a name holds plain ASCII characters only"
    | length name > invitationMaxNameLength =
        Left ("a name has at most " ++ show invitationMaxNameLength ++ " characters")
    | otherwise = Right (if null name then Nothing else Just name)
  where
    name = dropWhile (== ' ') (dropWhileEnd (== ' ') raw)

-- | What the first start says before it asks for the name.
displayNameIntro :: [String]
displayNameIntro =
    [ "  No account or registration is needed."
    , "  Your identity and contacts are kept encrypted on this device."
    , "  Messages are not kept.  A lost passphrase cannot be recovered."
    , "  People you send a request to, and your contacts, see your"
    , "  display name; leave it empty for a random one."
    ]

-- | How many entries the name prompt takes.
nameAttempts :: Int
nameAttempts = 3

-- | The first start's question (D22-41): an accepted name becomes the
-- configuration's; otherwise its random name stays.
askDisplayName :: NamePrompt -> (String -> IO ()) -> AppConfig -> IO ()
askDisplayName prompt say cfg = do
    mapM_ say displayNameIntro
    chooseDisplayName nameAttempts prompt say
        >>= mapM_ (writeIORef (cfgDisplayName cfg))

-- | Ask for the name until it is accepted or @attempts@ are used up.
-- 'Nothing': keep the random name.
chooseDisplayName :: Int -> NamePrompt -> (String -> IO ()) -> IO (Maybe String)
chooseDisplayName attempts prompt say
    | attempts <= 0 = Nothing <$ say "  A random name is used; you can change it in Settings."
    | otherwise = do
        entry <- prompt
        case maybe (Right Nothing) checkDisplayName entry of
            Right name -> pure name
            Left why -> do
                say ("  Refused: " ++ why ++ ".")
                chooseDisplayName (attempts - 1) prompt say

-- | The stored name, if the store holds a usable one, becomes the
-- configuration's (at a start and at an unlock).
loadDisplayName :: AppConfig -> IO ()
loadDisplayName cfg = do
    mStore <- readIORef (cfgIdentityStore cfg)
    stored <- maybe (pure Nothing) (`identityStoreSetting` nameKey) mStore
    mapM_ (writeIORef (cfgDisplayName cfg)) (stored >>= sanitizeDisplayName . C8.unpack)

-- | Keep the configuration's name in the store.  Nothing is written
-- without a store or in an ephemeral run; @Left@ says why a write failed.
keepDisplayName :: AppConfig -> IO (Either String ())
keepDisplayName cfg = do
    ephemeral <- readIORef (cfgEphemeral cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Just store | not ephemeral -> do
            name <- readIORef (cfgDisplayName cfg)
            stored <- identityStoreSetting store nameKey
            if stored == Just (C8.pack name)
                then pure (Right ())
                else either (Left . show) Right
                    <$> identityStoreSetSetting store nameKey (Just (C8.pack name))
        _ -> pure (Right ())
