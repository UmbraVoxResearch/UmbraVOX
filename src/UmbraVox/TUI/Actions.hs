-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Actions
    ( -- * Re-exports from submodules
      module UmbraVox.TUI.Actions.Session
    , module UmbraVox.TUI.Actions.Export
      -- * Dialog openers
    , startNewConn, showHelp, showAbout, startSettings
    , startVerify, startKeysView, openRegenKeyDialog
      -- * Contact management
    , renameContact, adjustContactScroll
      -- * App lifecycle
    , quitApp, confirmQuit, setStatus
    ) where

import Control.Applicative ((<|>))
import Data.Maybe (listToMaybe)
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.Delivery (unconfirmed)
import UmbraVox.App.SessionTrust (contactShownName, nameSessions)
import UmbraVox.TUI.Contacts.Manage (renameFromChat)
import UmbraVox.Chat.Contacts (Contact(..), lookupContact)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.TUI.Contacts.View (safeText)
import Control.Exception (catch, SomeException)
import Control.Monad (forM_, when, unless, void)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import System.IO (hFlush, stdout, stdin, hSetBuffering, hSetEcho, BufferMode(..))
import System.Process (CreateProcess(close_fds), proc, readCreateProcess)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Draft (dropDrafts, syncComposer)
import UmbraVox.TUI.Terminal (mouseOff)
import UmbraVox.TUI.Render (showCursor)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.KeepSession (endKeeping)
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

-- Contact management ------------------------------------------------------

renameContact :: AppState -> IO ()
renameContact st = do
    row <- syncComposer st
    peers <- readIORef (cfgSessionPeers (asConfig st))
    contacts <- readIORef (cfgContacts (asConfig st))
    forM_ row $ \(sid, _) ->
        -- A stored contact's chat renames the contact, as Manage Contact does.
        case Map.lookup sid peers >>= \fp -> lookupContact (Fingerprint fp) contacts of
            Just c -> renameFromChat st (contactFingerprint c)
            Nothing -> renameSession st sid

-- | A chat without a stored contact: the name of this run's session.
renameSession :: AppState -> SessionId -> IO ()
renameSession st sid = do
    writeIORef (asDialogBuf st) ""
    applyRuntimeEvents st
        [ EventSetDialog (Just (DlgPrompt "Rename: this contact" $ \val ->
            unless (null val) $ do
                -- Only the name, and only if the session is still there.
                atomicModifyIORef' (cfgSessions (asConfig st)) $ \m ->
                    (Map.adjust (\s -> s { siPeerName = val }) sid m, ())
                setStatus st ("Renamed to: " ++ val)
            ))
        ]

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
-- | Quit, after asking when something would be lost: an unsent draft, a
-- connected conversation, an unconfirmed message or written Private Notes.
-- A locked program never asks.  Enter alone never chooses "Quit anyway".
confirmQuit :: AppState -> IO ()
confirmQuit st = do
    -- Behind the cover nothing is asked: the question would not show.
    hidden <- behindCover st
    losses <- if hidden then pure [] else quitLosses st
    if null losses
        then quitApp st
        else do
            writeIORef (asDialogScroll st) 0
            writeIORef (asDialogMode st) (Just (DlgModal (quitModal st losses)))

quitModal :: AppState -> [String] -> Modal
quitModal st losses = Modal
    { mdId = quitDialogId, mdTitle = "Quit"
    , mdBody = losses ++ ["", "Live messages are not saved: they are", "gone after you quit."]
    , mdActions = [ ("Quit anyway", quitApp st) ]
    , mdSelected = Nothing
    , mdClose = writeIORef (asDialogMode st) Nothing, mdEdit = Nothing, mdJoined = [], mdRows = [] }

-- | What quitting now would lose, one line each.
quitLosses :: AppState -> IO [String]
quitLosses st = do
    _ <- syncComposer st
    rows <- Map.toList <$> (nameSessions (asConfig st) =<< readIORef (cfgSessions (asConfig st)))
    drafts <- draftOwners st rows
    live <- anyM (isLive . snd) rows
    pending <- anyM (unconfirmed . snd) rows
    notes <- anyM (writtenNotes . snd) rows
    pure $ [ "Unsent text for " ++ who ++ "." | who <- drafts ]
        ++ [ "A chat is connected: quitting ends it." | live ]
        ++ [ "Messages are not confirmed as delivered." | pending ]
        ++ [ "Your Private Notes are not saved." | notes ]
  where
    anyM f xs = or <$> mapM f xs
    isLive si = (`notElem` [Offline, Local]) <$> readIORef (siStatus si)
    writtenNotes si = do
        status <- readIORef (siStatus si)
        history <- readIORef (siHistory si)
        pure (status == Local && any ((== ByOwn) . heAuthor) history)

-- | Whose unsent text there is: the composer's and the other drafts.
draftOwners :: AppState -> [(SessionId, SessionInfo)] -> IO [String]
draftOwners st rows = do
    cs <- readIORef (asComposer st)
    buf <- readIORef (asInputBuf st)
    peers <- readIORef (cfgSessionPeers (asConfig st))
    contacts <- readIORef (cfgContacts (asConfig st))
    let matches (ConvRow row) sid = row == sid
        matches (ConvPeer fp) sid = Map.lookup sid peers == Just fp
        sessionName key = listToMaybe [ siPeerName si | (sid, si) <- rows, matches key sid ]
        contactName (ConvPeer fp) =
            contactShownName contacts (Fingerprint fp) <$ lookupContact (Fingerprint fp) contacts
        contactName (ConvRow _) = Nothing
        name key = maybe "a closed conversation" (safeText 24) (sessionName key <|> contactName key)
        shown = [ maybe "the message box" (name . snd) (coShown cs) | not (null buf) ]
    pure (shown ++ map name (Map.keys (coDrafts cs)))

quitApp :: AppState -> IO ()
quitApp st = do
    let cfg = asConfig st
    writeIORef (asRunning st) False
    modifyIORef' (cfgLockGeneration cfg) (+ 1)
    endKeeping cfg
    _ <- shutdownNetworking cfg "Session closed: quit"
    _ <- releaseSecrets cfg
    readIORef (cfgHelp cfg) >>= mapM_ hcEnd
    dropDrafts st
    logEvent cfg "app.quit" [("result", "quit")]
    -- Restore terminal to sane state before exiting
    showCursor
    putStr mouseOff
    hSetBuffering stdin LineBuffering
    hSetEcho stdin True
    void (readCreateProcess (proc "stty" ["-F", "/dev/tty", "sane"]) { close_fds = True } "" `catch`
          (\(_ :: SomeException) -> pure ""))
    hFlush stdout
