-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Actions
    ( -- * Re-exports from submodules
      module UmbraVox.TUI.Actions.Session
    , module UmbraVox.TUI.Actions.Export
      -- * Dialog openers
    , startNewConn, showHelp, showAbout, startSettings, startBrowse
    , startVerify, startKeysView, openRegenKeyDialog, regenIdentityKey
      -- * Contact management
    , renameContact, selectLast, adjustContactScroll
      -- * App lifecycle
    , quitApp, setStatus
    ) where

import Control.Exception (catch, SomeException)
import Control.Monad (when, unless, void)
import Data.IORef (readIORef, writeIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import System.IO (hFlush, stdout, stdin, hSetBuffering, hSetEcho, BufferMode(..))
import System.Process (readProcess)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Render (clearScreen, goto, showCursor)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (releaseSecrets, shutdownNetworking)

-- Re-export submodules for backward compatibility
import UmbraVox.TUI.Actions.Session
import UmbraVox.TUI.Actions.Export

-- Dialog openers ----------------------------------------------------------

startNewConn :: AppState -> IO ()
startNewConn st = applyRuntimeEvents st [EventSetDialog (Just DlgNewConn)]

showHelp :: AppState -> IO ()
showHelp st = applyRuntimeEvents st [EventSetDialog (Just DlgHelp)]

showAbout :: AppState -> IO ()
showAbout st = applyRuntimeEvents st [EventSetDialog (Just DlgAbout)]

startSettings :: AppState -> IO ()
startSettings st =
    applyRuntimeEvents st [EventSetDialogTab 0, EventSetDialog (Just DlgSettings)]

startBrowse :: AppState -> IO ()
startBrowse st =
    applyRuntimeEvents st [EventResetBrowse, EventSetDialog (Just DlgBrowse)]

startVerify :: AppState -> IO ()
startVerify st = applyRuntimeEvents st [EventSetDialog (Just DlgVerify)]

startKeysView :: AppState -> IO ()
startKeysView st = do
    applyRuntimeEvents st [EventSetDialog (Just DlgKeys)]
    mIk <- readIORef (cfgIdentity (asConfig st))
    case mIk of
        Nothing -> do
            ik <- genIdentity
            writeIORef (cfgIdentity (asConfig st)) (Just ik)
        Just _  -> pure ()

openRegenKeyDialog :: AppState -> IO ()
openRegenKeyDialog st = do
    writeIORef (asRegenCheckbox st) False
    applyRuntimeEvents st [EventSetDialog (Just DlgRegenKey)]

regenIdentityKey :: AppState -> IO ()
regenIdentityKey st = do
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    -- Clear all existing sessions since the old identity is gone
    writeIORef (cfgSessions (asConfig st)) mempty
    writeIORef (asDialogMode st) Nothing
    writeIORef (asDialogScroll st) 0
    writeIORef (asRegenCheckbox st) False
    setStatus st "Identity regenerated. All sessions cleared."

-- Contact management ------------------------------------------------------

renameContact :: AppState -> IO ()
renameContact st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    sel <- readIORef (asSelected st)
    let entries = Map.toList sessions
    when (sel < length entries) $ do
        let (sid, si) = entries !! sel
        applyRuntimeEvents st
            [ EventSetInput ""
            , EventSetDialog (Just (DlgPrompt ("Rename: " ++ siPeerName si) $ \val ->
                unless (null val) $ do
                    let si' = si { siPeerName = val }
                    modifyIORef' (cfgSessions (asConfig st)) (Map.insert sid si')
                    setStatus st ("Renamed to: " ++ val)
                ))
            ]

selectLast :: AppState -> IO ()
selectLast st = do
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    writeIORef (asSelected st) (max 0 (n-1))
    writeIORef (asFocus st) ChatPane
    writeIORef (asChatScroll st) 0

adjustContactScroll :: AppState -> Int -> IO ()
adjustContactScroll st visRows = do
    sel <- readIORef (asSelected st)
    cScroll <- readIORef (asContactScroll st)
    when (sel < cScroll) $ writeIORef (asContactScroll st) sel
    when (sel >= cScroll + visRows) $
        writeIORef (asContactScroll st) (sel - visRows + 1)

-- App lifecycle -----------------------------------------------------------

setStatus :: AppState -> String -> IO ()
setStatus st msg = writeIORef (asStatusMsg st) msg

-- | Quit (WF-09: "Lock or quit"): the same teardown as the lock, then the
-- end.  The generation moves first, so a late callback of the stopped
-- work says nothing; the listener, the DHT, presence, mDNS, the relays,
-- the dials, the sessions and the requests are stopped
-- ('shutdownNetworking') and the in-memory secrets released
-- ('releaseSecrets') before the terminal is restored.  Idempotent after a
-- lock.  The identity store on disk is untouched; live messages that were
-- not saved are gone (the status bar says whether messages are saved).
quitApp :: AppState -> IO ()
quitApp st = do
    let cfg = asConfig st
    writeIORef (asRunning st) False
    modifyIORef' (cfgLockGeneration cfg) (+ 1)
    _ <- shutdownNetworking cfg "Session closed: quit"
    _ <- releaseSecrets cfg
    logEvent cfg "app.quit" [("result", "quit")]
    -- Restore terminal to sane state before exiting
    clearScreen; goto 1 1; showCursor
    hSetBuffering stdin LineBuffering
    hSetEcho stdin True
    void (readProcess "stty" ["-F", "/dev/tty", "sane"] "" `catch`
          (\(_ :: SomeException) -> pure ""))
    putStrLn "Goodbye."; hFlush stdout
