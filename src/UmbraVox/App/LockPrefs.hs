-- SPDX-License-Identifier: Apache-2.0
-- | The settings of the lock screen (D25-10, D25-19, D25-08): what the cover
-- shows, after which time it erases, and whether deleting will ask for the
-- passphrase.  Kept in the encrypted identity store only: no configuration
-- file or command switch sets them.
module UmbraVox.App.LockPrefs
    ( CoverLook(..)
    , LockPrefs(..)
    , defaultLockPrefs
    , lookKey, eraseKey, deleteFreeKey
    , lookLabel
    , movingText
    , nextLook
    , parseMinutes
    , loadLockPrefs
    , saveLook
    , saveEraseAfter
    , saveDeleteFree
    , disableDeleteFree
    ) where

import Data.Char (isDigit, isSpace)
import Data.IORef (readIORef)
import Data.List (dropWhileEnd, find)
import Data.Maybe (fromMaybe)
import qualified Data.ByteString.Char8 as C8

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Screensaver (saverSign, saverWord)
import UmbraVox.App.Switches (SaveProblem, storeSettings)
import UmbraVox.Identity.Store (identityStoreSetting)

data CoverLook = Screensaver | Sign | Plain | PlainWithNews
    deriving stock (Eq, Show, Enum, Bounded)

data LockPrefs = LockPrefs
    { lpLook :: CoverLook
    , lpEraseAfter :: Maybe Int  -- ^ minutes; 'Nothing' is off
    , lpDeleteFree :: Bool       -- ^ delete without the passphrase
    } deriving stock (Eq, Show)

defaultLockPrefs :: LockPrefs
defaultLockPrefs = LockPrefs Screensaver Nothing False

lookKey, eraseKey, deleteFreeKey :: String
lookKey = "cover.look"
eraseKey = "cover.erase"
deleteFreeKey = "cover.delete_free"

lookName :: CoverLook -> String
lookName Screensaver = "saver"
lookName Sign = "sign"
lookName Plain = "plain"
lookName PlainWithNews = "news"

lookLabel :: CoverLook -> String
lookLabel Screensaver = "Moving name (UmbraVOX)"
lookLabel Sign = "Moving sign, without the name"
lookLabel Plain = "Plain"
lookLabel PlainWithNews = "Plain with \"There are new messages.\""

-- | What moves about the screen with this look, if anything does.
movingText :: CoverLook -> Maybe String
movingText Screensaver = Just saverWord
movingText Sign = Just saverSign
movingText _ = Nothing

nextLook :: CoverLook -> CoverLook
nextLook l = if l == maxBound then minBound else succ l

-- | A time of 1 to 1440 minutes, typed as digits.
parseMinutes :: String -> Maybe Int
parseMinutes text
    | null digits || length digits > 4 || not (all isDigit digits) = Nothing
    | n < 1 || n > 1440 = Nothing
    | otherwise = Just n
  where
    digits = dropWhileEnd isSpace (dropWhile isSpace text)
    n = read digits :: Int

-- | The stored settings; what is missing or unreadable is the default.
loadLockPrefs :: AppConfig -> IO LockPrefs
loadLockPrefs cfg = do
    l <- stored cfg lookKey
    e <- stored cfg eraseKey
    d <- stored cfg deleteFreeKey
    pure LockPrefs
        { lpLook = fromMaybe Screensaver (find ((== l) . Just . lookName) [minBound .. maxBound])
        , lpEraseAfter = e >>= parseMinutes
        , lpDeleteFree = d == Just "on" }

stored :: AppConfig -> String -> IO (Maybe String)
stored cfg k = readIORef (cfgIdentityStore cfg) >>= maybe (pure Nothing)
    (\store -> fmap C8.unpack <$> identityStoreSetting store k)

saveLook :: AppConfig -> CoverLook -> IO (Either SaveProblem ())
saveLook cfg l = storeSettings cfg [(lookKey, lookName l)]

saveEraseAfter :: AppConfig -> Maybe Int -> IO (Either SaveProblem ())
saveEraseAfter cfg m = storeSettings cfg [(eraseKey, maybe "off" show m)]

saveDeleteFree :: AppConfig -> Bool -> IO (Either SaveProblem ())
saveDeleteFree cfg on = storeSettings cfg [(deleteFreeKey, if on then "on" else "off")]

-- | Switch deleting without the passphrase off, if it is on (Reset
-- identity).
disableDeleteFree :: AppConfig -> IO (Either SaveProblem ())
disableDeleteFree cfg = loadLockPrefs cfg >>= \p ->
    if lpDeleteFree p then saveDeleteFree cfg False else pure (Right ())
