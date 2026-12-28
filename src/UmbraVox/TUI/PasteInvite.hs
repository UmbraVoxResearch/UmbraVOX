-- SPDX-License-Identifier: Apache-2.0
-- | The one paste field and what follows it ("UmbraVox.App.PasteField").
module UmbraVox.TUI.PasteInvite
    ( openPaste
    , takeCodeText
    ) where

import Control.Concurrent (forkIO)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.IORef (readIORef, writeIORef)

import UmbraVox.App.PasteField
import UmbraVox.App.OwnRelay (CodeResult(..))
import UmbraVox.App.Shutdown (lockedRefused)
import UmbraVox.App.Startup (nudgeRelayRuntime)
import UmbraVox.Identity.Card (ContactCard(..), cardFingerprint)
import UmbraVox.Identity.Link (cleanPastedLink)
import UmbraVox.TUI.Contacts.AddContact (previewCard)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.RuntimeNetwork (connectWithCard, getOrCreateIdentity)
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime)
import UmbraVox.TUI.Types

-- | Longer than any link; more is dropped.
maxField :: Int
maxField = 4096

openPaste :: AppState -> IO ()
openPaste st = field st "" []

-- | The field holding @text@, with @said@ about the last try.  "Open" is
-- chosen, so Enter reads it.
field :: AppState -> String -> [String] -> IO ()
field st text said = do
    let body = [ "Paste your invitation or entry code:", "  " ++ fieldSummary text ]
            ++ [ "" | not (null said) ] ++ said
        m = (plainModal "paste" "Invitation or Entry Code" body [("Open", submit st text), clear])
            { mdSelected = Just 1, mdEdit = Just (typing st text said) }
        clear = ("Clear", field st "" [])
    showModal st m

typing :: AppState -> String -> [String] -> Typed -> IO ()
typing st text said t = case t of
    Typed s -> field st (take maxField (text ++ s)) said
    Erased -> field st (take (length text - 1) text) said
    Pasted s
        | looksWhole s -> submit st (cleanPastedLink s)
        | otherwise -> field st (take maxField (text ++ filter (`notElem` ("\r\n\t" :: String)) s)) said

submit :: AppState -> String -> IO ()
submit st text = readField (asConfig st) text >>= \case
    FieldProblem why -> field st text why
    FieldPreview link -> previewCard st link []
    FieldNew card link -> preview st card link
    FieldCode result@(CodeTaken _ _) keys -> started st result keys
    FieldCode result _ -> field st text (codeLines result)

-- | Read an entry code entered elsewhere (the Connection page).
takeCodeText :: AppState -> String -> IO ()
takeCodeText = submit

-- | Start waiting at a helper of the code and say so if none can be reached.
started :: AppState -> CodeResult -> [ByteString] -> IO ()
started st result keys = do
    ik <- getOrCreateIdentity (asConfig st)
    ensureRelayRuntime st ik
    nudgeRelayRuntime (asConfig st)
    showCode (codeLines result)
    void (forkIO (awaitCodeReach (asConfig st) keys reachTries >>= \none -> when none sayUnreached))
  where
    showCode body = showModal st (plainModal "code-taken" "Entry Code" body [])
    sayUnreached = readIORef (asDialogMode st) >>= \case
        Just (DlgModal m) | mdId m == "code-taken" -> showCode (codeLines result ++ "" : unreachedLines)
        _ -> setStatus st (unwords (take 1 unreachedLines))

-- | Twenty minutes of 100 ms waits: one helper is tried at a time, each that
-- never answers gives way after 5 minutes (at most some 6 with the pauses
-- between rounds), and a code names four at most.
reachTries :: Int
reachTries = 12000

preview :: AppState -> ContactCard -> String -> IO ()
preview st card link = do
    own <- readIORef (cfgDisplayName (asConfig st))
    fp <- cardFingerprint card
    let who = claimedName 32 (ccName card)
        direct = [ "It connects directly: you will see each other's internet address."
                 | null (ccRelays card) ]
        body = [ "Connect with " ++ who ++ "?", "The name is what the invitation says." ]
            ++ direct ++ nameGoesRows own
            ++ [ "Fingerprint:" ] ++ map ("  " ++) (maybe [] fingerprintRows fp)
        m = plainModal "invite-preview" "Invitation" body [("Connect", connect st link)]
    showModal st m { mdSelected = Just 1 }

connect :: AppState -> String -> IO ()
connect st link = do
    leaveModal st
    hidden <- behindCover st
    offline <- readIORef (cfgOffline (asConfig st))
    if hidden then setStatus st lockedRefused
    else if offline then setStatus st "You are offline: go online first (o in the Privacy panel, F5)"
    else do
        writeIORef (asFocus st) ChatPane
        connectWithCard st [] link
