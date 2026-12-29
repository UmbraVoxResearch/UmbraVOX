-- SPDX-License-Identifier: Apache-2.0
-- | Helping others on the screen: the one question, the lines and buttons of
-- the Connection page, and the Advanced page.
module UmbraVox.TUI.HelpScreen
    ( startHelpSharing
    , showHelpQuestion
    , helpSection
    , openAdvanced
    ) where

import Control.Concurrent (ThreadId)
import Data.IORef (modifyIORef', readIORef)
import Control.Monad (when)
import Data.Maybe (isNothing)
import GHC.Clock (getMonotonicTime)
import System.IO (hFlush, stdout)

import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.HelpRules (HelpAnswer(..), codeLines, helpLine, questionLines)
import UmbraVox.App.Helping (HelpingHooks(..), defaultHelpingEnv, startHelping)
import UmbraVox.Network.ProxyState (proxyInUse)
import UmbraVox.TUI.ProxyScreen (proxySection)
import UmbraVox.TUI.Contacts.View (leaveModal, plainModal, setStatus, showModal)
import UmbraVox.TUI.Terminal (clipboardSequence)
import UmbraVox.TUI.Types

startHelpSharing :: AppState -> IO ThreadId
startHelpSharing st = startHelping defaultHelpingEnv
    HelpingHooks { hkActivity = coActivity <$> readIORef (asComposer st), hkAsk = askWhenFree st }
    (asConfig st)

-- | Never over another dialog, a menu or the cover.
askWhenFree :: AppState -> (HelpAnswer -> IO ()) -> IO Bool
askWhenFree st reply = do
    dialog <- readIORef (asDialogMode st)
    menu <- readIORef (asMenuOpen st)
    hidden <- behindCover st
    let free = isNothing dialog && isNothing menu && not hidden
    if free then True <$ (settled >>= \ready -> question st ready reply) else pure False
  where
    -- It opens by itself: a key pressed in its first moments was meant for
    -- something else and does nothing.
    settled = do
        opened <- getMonotonicTime
        pure ((>= opened + 1.5) <$> getMonotonicTime)

-- | "Help everyone" is selected beforehand; closing is no answer.
showHelpQuestion :: AppState -> (HelpAnswer -> IO ()) -> IO ()
showHelpQuestion st = question st (pure True)

-- | Nothing is chosen until @ready@.
question :: AppState -> IO Bool -> (HelpAnswer -> IO ()) -> IO ()
question st ready reply = showModal st
    (plainModal "help-question" "Helping others" questionLines
        [("Help everyone", choose HelpEveryone), ("Off", choose HelpOff)]) { mdSelected = Just 1 }
  where
    choose a = ready >>= \yes -> when yes (leaveModal st >> reply a)

-- | The lines and buttons for the Connection page; none without a helper
-- runner.  @reopen@ shows the page again.
helpSection :: AppState -> IO () -> IO ([String], [(String, IO ())])
helpSection st reopen = readIORef (cfgHelp (asConfig st)) >>= \case
    Nothing -> pure ([], [])
    Just control -> do
        (given, progress) <- hcView control
        pure (["", helpLine given progress], [toggle control given])
  where
    toggle control given
        | given `elem` [HelpEveryone, HelpCode] = ("Helping others: turn off", setAnswer st control HelpOff reopen)
        | otherwise = ("Helping others: turn on", turnOn st control reopen)

-- | Turning on shows the question first, so that its words are read.
turnOn :: AppState -> HelpControl -> IO () -> IO ()
turnOn st control reopen = unlessPrivate st $
    showHelpQuestion st (\a -> setAnswer st control a reopen)

unlessPrivate :: AppState -> IO () -> IO ()
unlessPrivate st act = do
    private <- readIORef (cfgRelayOnly (asConfig st))
    proxied <- proxyInUse
    case (private, proxied) of
        (True, _) -> setStatus st "More privacy is on: helping others is off"
        (_, True) -> setStatus st "A proxy is set: helping others is off"
        _ -> act

setAnswer :: AppState -> HelpControl -> HelpAnswer -> IO () -> IO ()
setAnswer st control new next = do
    saved <- hcAnswer control new
    if saved then next else setStatus st (unsaved new)
  where
    unsaved HelpOff = "Helping others is off now, but this could not be saved"
    unsaved _ = "Helping others needs a saved identity"

-- | The proxy first, then helping where there is a helper runner.
openAdvanced :: AppState -> IO () -> IO ()
openAdvanced st reopen = do
    (proxyLines, proxyButtons) <- proxySection st
    (helpLines, helpButtons) <- readIORef (cfgHelp (asConfig st))
        >>= maybe (pure ([], [])) (helpAdvanced st (openAdvanced st reopen))
    showModal st (plainModal "advanced" "Advanced" (proxyLines ++ helpLines)
        (proxyButtons ++ helpButtons ++ [("Back", reopen)]))

helpAdvanced :: AppState -> IO () -> HelpControl -> IO ([String], [(String, IO ())])
helpAdvanced st again control = do
    (given, progress) <- hcView control
    let codeOnly = unlessPrivate st (setAnswer st control HelpCode again)
    pure ( "" : helpLine given progress : "" : codeLines
         , ("Help only people I give a code", codeOnly)
             : [ ("Copy entry code", copyCode st control) | given == HelpCode ] )

copyCode :: AppState -> HelpControl -> IO ()
copyCode st control = hcCode control >>= \case
    Nothing -> setStatus st "No entry code yet: this computer has not been reached"
    Just code -> do
        putStr (clipboardSequence code)
        hFlush stdout
        -- The lock empties what the app put there.
        modifyIORef' (asCover st) (\u -> u { cuCopied = True })
        setStatus st "Copy requested (your terminal may ignore it). Other programs may read it."
