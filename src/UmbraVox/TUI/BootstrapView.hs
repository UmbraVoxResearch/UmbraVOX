-- SPDX-License-Identifier: Apache-2.0
-- | What the bootstrap screens share.  Signer- and operator-written text goes
-- into body lines only, through 'safeText'.
module UmbraVox.TUI.BootstrapView
    ( whenOpen
    , withStore
    , signerShort
    , dayOf
    , nowSeconds
    , hostPort
    , entryRows
    ) where

import Data.ByteString (ByteString)
import Data.IORef (readIORef)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word64)

import UmbraVox.Identity.Bootstrap (Entry(..), signerId)
import UmbraVox.Identity.BootstrapStore (BootstrapState)
import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)
import UmbraVox.Identity.Pin (toHex)
import UmbraVox.Identity.Store (IdentityStore, identityStoreBootstrap)
import UmbraVox.TUI.Contacts.View (safeText, setStatus)
import UmbraVox.TUI.Types

-- | Run @act@ unless the client is locked: a late action or prompt answer
-- must never draw over the lock screen.
whenOpen :: AppState -> IO () -> IO ()
whenOpen st act = do
    locked <- readIORef (cfgLocked (asConfig st))
    if locked then pure () else act

withStore :: AppState -> (IdentityStore -> BootstrapState -> IO ()) -> IO ()
withStore st act = whenOpen st $
    readIORef (cfgIdentityStore (asConfig st)) >>= maybe
        (setStatus st "Bootstrap lists need the identity store (start without --ephemeral)")
        (\store -> identityStoreBootstrap store >>= act store)

-- | The start of a signer's identifier.
signerShort :: ByteString -> IO String
signerShort key = take 16 . toHex <$> signerId key

dayOf :: Word64 -> String
dayOf t = formatTime defaultTimeLocale "%Y-%m-%d" (posixSecondsToUTCTime (fromIntegral t))

nowSeconds :: IO Word64
nowSeconds = floor <$> getPOSIXTime

hostPort :: String -> Int -> String
hostPort host port = safeText 56 host ++ ":" ++ show port

-- | Two lines for a listed entry: its number, tick, kind and operator, then
-- the address, marked when it is a local one.
entryRows :: Int -> Bool -> String -> Entry -> [String]
entryRows n ticked kind e =
    [ (if ticked then "[x] " else "[ ] ") ++ show n ++ " " ++ kind
        ++ (if null (enOperator e) then "" else ", operator \"" ++ safeText 32 (enOperator e) ++ "\"")
    , "    " ++ hostPort (enHost e) (fromIntegral (enPort e))
        ++ (if classifyRaw (enHost e) == RawLocal then " LOCAL NETWORK" else "") ]
