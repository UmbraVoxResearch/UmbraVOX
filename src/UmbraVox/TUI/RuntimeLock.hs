-- SPDX-License-Identifier: Apache-2.0
-- | The full lock and unlock (WF-09, UAT-23; the owner plan's "Lock or
-- quit").  The user reaches it through the cover ("UmbraVox.TUI.Cover":
-- Ctrl+L, then C C).
--
-- The lock is its own state ('cfgLocked'), separate from Go offline
-- ("UmbraVox.TUI.RuntimeReach"), which is the weaker action: offline stops
-- the networking and keeps the identity unlocked.  Locking:
--
--   * sets the flag and moves the lock generation first, so every dial,
--     handshake and relay circuit in flight is refused where it would
--     register ('refuseStale') and says nothing in the interface;
--   * runs the one teardown the quit and the headless exit share
--     ('shutdownNetworking': listener, DHT, presence, mDNS, relays, dials,
--     sessions, requests) and releases the secrets ('releaseSecrets');
--   * clears what the screen showed: input, drafts, dialogs, menus,
--     selection, the card text, the scroll positions.
--
-- The locked screen offers Unlock and Quit only.  The unlock goes through
-- the store's own unlock path ('reopenIdentityStore', never a creation): a
-- wrong passphrase changes nothing and keeps the user locked; the right one
-- installs the same identity and contacts, re-reads the stored settings and
-- switches ('applyStartupPrivacy', as the start does) and restarts only
-- what they allow ('resumeNetworking').  Go offline keeps its value over a
-- lock: a user who was offline is still offline after the unlock.
--
-- Locking needs an identity store to unlock against: a development build
-- running an ephemeral identity (no store path) refuses to lock, because
-- the identity could not be restored.
module UmbraVox.TUI.RuntimeLock
    ( lockApp
    , tryUnlock
    , tryUnlockSecret
    , askResetPassphrase
    , resetIdentityKey
    , lockedStatus
    , lockNoStore
    ) where

import Data.List (intercalate)
import Data.Maybe (catMaybes)
import Data.Time.Clock.POSIX (getPOSIXTime)
import UmbraVox.TUI.RuntimeBootstrap (noticeExpiry)
import Control.Monad (unless, void, when)
import UmbraVox.Identity.Passphrase (passphraseBytes)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)
import UmbraVox.App.Backoff (missed, noMisses, remaining)
import UmbraVox.App.LockPrefs (disableDeleteFree)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown
    ( ShutdownReport(..), abortDirectDials, closeRequestsWhere, releaseSecrets
    , dropSessions, shutdownNetworking, wipeIdentity, wipeStore )
import UmbraVox.App.Startup (identityStorePathFromOptions, reopenIdentityStore)
import UmbraVox.Crypto.SecureBytes (SecureBytes, zeroAndFree)
import UmbraVox.Identity.Store
    ( StoreError(..), identityStoreIdentity, identityStoreReplaceIdentity, unlockIdentityStore )
import UmbraVox.Network.Listener (closeListener)
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork
    ( startDHTParticipation, stopDHTParticipation, syncListener )
import UmbraVox.TUI.RuntimeReach (resumeNetworking)
import UmbraVox.TUI.RuntimeRelay (restartRelayRuntime)
import UmbraVox.TUI.RuntimeSettings (restartMDNS)
import UmbraVox.TUI.StartupPrivacy (applyStartupPrivacy, startupEnvFromProcess)
import UmbraVox.TUI.SecretEntry (clearSecret, wipeDialogSecrets)
import UmbraVox.TUI.Cover (emptyClipboard, showLocked, uncover)
import UmbraVox.TUI.Types
import UmbraVox.TUI.ChatWrap (emptyPaneCache)
import UmbraVox.TUI.Draft (dropDrafts)
import UmbraVox.TUI.Reconnect (offerReconnect)

-- | Shown when there is no identity store to unlock against.
lockNoStore :: String
lockNoStore = "Lock needs an identity store (start with --identity-store FILE): "
    ++ "without one the identity could not be restored"

-- | The status line of the locked screen (written directly: a status of
-- the runtime is not shown while locked, 'applyRuntimeEvent').
lockedStatus :: AppState -> String -> IO ()
lockedStatus st = writeIORef (asStatusMsg st)

-- | Lock the client (WF-09).  Idempotent; without an identity store it
-- refuses and nothing changes.
lockApp :: AppState -> IO ()
lockApp st = do
    let cfg = asConfig st
    locked <- readIORef (cfgLocked cfg)
    unless locked $ do
        mPath <- identityStorePathFromOptions
        case mPath of
            Nothing -> lockedStatus st lockNoStore
            Just _ -> do
                -- The flag and the generation first: a thread that starts
                -- from here on reads the new generation and is refused
                -- after the next lock; one that runs already is refused
                -- where it registers.
                writeIORef (cfgLocked cfg) True
                modifyIORef' (cfgLockGeneration cfg) (+ 1)
                emptyClipboard st
                showLocked st
                r <- shutdownNetworking cfg "Session closed: locked"
                released <- releaseSecrets cfg
                writeIORef (cfgLockClosed cfg) (srSessionsClosed r > 0)
                writeIORef (cfgUnreachable cfg) Nothing
                clearTuiState st
                logEvent cfg "lock"
                    [ ("count", show (srSessionsClosed r)), ("drained", show released)
                    , ("result", "locked") ]
                lockedStatus st ("Locked: " ++ show (srSessionsClosed r)
                    ++ " session(s) closed, " ++ show (srRequestsClosed r)
                    ++ " request(s) closed; enter the passphrase to unlock")

-- | Try the passphrase typed on the locked screen.  Returns whether the
-- client is still locked (the prompt then stays open).  A wrong passphrase
-- makes no change: the store is untouched, nothing starts, one log line
-- without the passphrase says so.
tryUnlock :: AppState -> String -> IO Bool
tryUnlock st pass = do
    -- The same bytes the start's prompt produces for typed input.
    pw <- passphraseBytes pass
    keep <- tryUnlockSecret st pw
    zeroAndFree pw
    pure keep

-- | 'tryUnlock' with the typed bytes, which stay the caller's to free.
tryUnlockSecret :: AppState -> SecureBytes -> IO Bool
tryUnlockSecret st pw = do
    let cfg = asConfig st
    mPath <- identityStorePathFromOptions
    case mPath of
        Nothing -> True <$ lockedStatus st lockNoStore
        Just path -> do
            r <- reopenIdentityStore cfg path pw
            case r of
                Left e -> do
                    logEvent cfg "identity.unlock" [("result", "refused")]
                    True <$ lockedStatus st (unlockRefused e)
                Right ik -> do
                    writeIORef (cfgLocked cfg) False
                    -- The stored settings, switches and relays again, as at
                    -- the start: nothing runs from what was in memory.
                    privacy <- applyStartupPrivacy st =<< startupEnvFromProcess
                    case privacy of
                        Left e -> do
                            -- A configuration the start would refuse too:
                            -- stay locked, with the reason.
                            _ <- releaseSecrets cfg
                            writeIORef (cfgLocked cfg) True
                            logEvent cfg "identity.unlock" [("result", "refused")]
                            True <$ lockedStatus st ("Cannot unlock: " ++ e)
                        Right settingsNotice -> do
                            uncover st
                            now <- floor <$> getPOSIXTime
                            expiry <- noticeExpiry cfg now
                            let notice = case catMaybes [expiry, settingsNotice] of
                                    [] -> Nothing
                                    said -> Just (intercalate "; " said)
                            -- The warning first: the status line is cut.
                            offline <- readIORef (cfgOffline cfg)
                            if offline
                                then do
                                    -- Offline keeps its meaning: nothing runs, and
                                    -- the flags say so although the stored
                                    -- switches allow it.
                                    writeIORef (cfgDHTEnabled cfg) False
                                    writeIORef (cfgMDNSEnabled cfg) False
                                    logEvent cfg "identity.unlock" [("result", "ok"), ("mode", "offline")]
                                    lockedStatus st (maybe "" (++ "; ") expiry
                                        ++ "Unlocked; still offline (Go online, Privacy panel o)")
                                else do
                                    dht <- resumeNetworking st ik "unlock"
                                    logEvent cfg "identity.unlock" [("result", "ok")]
                                    applyRuntimeEvents st [EventSetStatus (maybe "" (++ "; ") notice ++ "Unlocked"
                                        ++ either ("; DHT start failed: " ++) (const "") dht)]
                                    -- Offer them again, if the lock closed any chat.
                                    closed <- readIORef (cfgLockClosed cfg)
                                    when closed (offerReconnect st)
                            pure False

-- | Why an unlock was refused, in the store's words (never the
-- passphrase), with the remedy: a wrong passphrase is entered again and
-- never resets anything (REV-08); an unreadable store is not a passphrase
-- problem and says so.
unlockRefused :: StoreError -> String
unlockRefused StoreWrongPassphrase =
    "Wrong passphrase: still locked, nothing changed; enter it again (a wrong passphrase never resets the identity)"
unlockRefused e =
    "The store could not be read (" ++ show e ++ "): still locked, nothing changed"

-- | What the screen showed of the conversations and the identity goes.
clearTuiState :: AppState -> IO ()
clearTuiState st = do
    -- A passphrase field or flow that is open is wiped, not just dropped.
    readIORef (asDialogMode st) >>= wipeDialogSecrets st
    clearSecret st
    dropDrafts st
    writeIORef (asDialogBuf st) ""
    writeIORef (asStatusMsg st) ""
    writeIORef (asDialogMode st) Nothing
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogTab st) 0
    writeIORef (asMenuOpen st) Nothing
    writeIORef (asMenuIndex st) 0
    writeIORef (asChatScroll st) 0
    writeIORef (asPane st) emptyPaneCache
    writeIORef (asInputScroll st) 0
    writeIORef (asContactScroll st) 0
    writeIORef (asSelectionStart st) Nothing
    writeIORef (asLinkText st) ""
    writeIORef (asLinkUrl st) ""
    writeIORef (asEmojiSearch st) ""
    writeIORef (asLastRenderToken st) Nothing

-- | Ask for the passphrase before the Reset dialog (review R06: "Reset
-- needs re-authentication").  A development build without a store has
-- nothing to re-authenticate against: the dialog opens directly.  The
-- passphrase is checked with the store's own unlock path on a separate
-- handle that is dropped again; the live store is untouched.
askResetPassphrase :: AppState -> IO ()
askResetPassphrase st = do
    mPath <- identityStorePathFromOptions
    case mPath of
        Nothing -> openResetDialog st
        Just path -> clearSecret st >> applyRuntimeEvents st
            [EventSetDialog (Just (DlgPassphrase "Reset identity: enter the passphrase"
                (checkResetPassphrase st path)))]

-- | The prompt's callback: 'True' keeps what is open as it is (a wrong
-- passphrase keeps the prompt, the right one has opened the Reset dialog).
checkResetPassphrase :: AppState -> FilePath -> SecureBytes -> IO Bool
checkResetPassphrase st path pw = do
    now <- getMonotonicTime
    wait <- remaining now <$> readIORef (cfgPassphraseMisses (asConfig st))
    if wait > 0
        then True <$ applyRuntimeEvents st [EventSetStatus
            ("Reset refused: too many wrong entries: wait " ++ show wait ++ " s")]
        else probeResetPassphrase st path pw now

-- | A wrong passphrase counts towards the wait the other questions share.
probeResetPassphrase :: AppState -> FilePath -> SecureBytes -> Double -> IO Bool
probeResetPassphrase st path pw now = do
    r <- unlockIdentityStore path pw
    let note m = case r of
            Left StoreWrongPassphrase -> missed now m
            Left _ -> m
            Right _ -> noMisses
    atomicModifyIORef' (cfgPassphraseMisses (asConfig st)) (\m -> (note m, ()))
    case r of
        Left e -> do
            logEvent (asConfig st) "identity.reset" [("result", "refused")]
            applyRuntimeEvents st [EventSetStatus ("Reset refused: wrong passphrase (" ++ show e ++ ")")]
            pure True
        Right probe -> do
            -- The probe holds a copy of the keys and the passphrase: drop it.
            wipeStore probe
            wipeIdentity (identityStoreIdentity probe)
            openResetDialog st
            pure True

openResetDialog :: AppState -> IO ()
openResetDialog st = do
    writeIORef (asRegenCheckbox st) False
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) (Just DlgRegenKey)

-- | Reset the identity (the Reset dialog's confirmed action, review R06):
-- a new key pair replaces the old one in memory and in the identity store
-- (the contacts, the DHT secret, the settings and the blocked list stay, the
-- cards end);
-- every conversation is closed and removed (its ratchet keys zeroed; Private
-- Notes too), the listener and the relays move to the new identity,
-- the DHT node restarts under it.  A store write failure changes nothing.
resetIdentityKey :: AppState -> IO ()
resetIdentityKey st = do
    -- Deleting without the passphrase does not carry over to a new identity.
    off <- disableDeleteFree (asConfig st)
    case off of
        Left e -> applyRuntimeEvents st [EventSetStatus ("Reset refused: the store could not be written ("
            ++ show e ++ "); the identity is unchanged")]
        Right () -> replaceIdentityKey st

replaceIdentityKey :: AppState -> IO ()
replaceIdentityKey st = do
    let cfg = asConfig st
    newIk <- genIdentity
    mStore <- readIORef (cfgIdentityStore cfg)
    stored <- case mStore of
        Nothing -> pure (Right Nothing)
        Just store -> fmap (fmap Just) (identityStoreReplaceIdentity store newIk)
    case stored of
        Left e -> do
            wipeIdentity newIk
            logEvent cfg "identity.reset" [("result", "failed")]
            applyRuntimeEvents st [EventSetStatus ("Reset refused: the store could not be written ("
                ++ show e ++ "); the identity is unchanged")]
        Right mStore' -> do
            mOld <- readIORef (cfgIdentity cfg)
            maybe (pure ()) wipeIdentity mOld
            writeIORef (cfgIdentity cfg) (Just newIk)
            maybe (pure ()) (\s' -> writeIORef (cfgIdentityStore cfg) (Just s')) mStore'
            -- After the new identity, before anything is closed: work that
            -- reads the new generation sees the new identity, and work
            -- begun earlier registers nothing.
            modifyIORef' (cfgLockGeneration cfg) (+ 1)
            _ <- abortDirectDials cfg
            removed <- dropSessions cfg "Session closed: identity reset"
            writeIORef (cfgLockClosed cfg) False
            writeIORef (cfgUnreachable cfg) Nothing
            _ <- closeRequestsWhere cfg (const True)
            dropDrafts st
            writeIORef (asPane st) emptyPaneCache
            writeIORef (asChatScroll st) 0
            writeIORef (asContactScroll st) 0
            closeListener cfg
            _ <- syncListener st "reset"
            dhtOn <- readIORef (cfgDHTEnabled cfg)
            when dhtOn $ do
                stopDHTParticipation st
                void (startDHTParticipation st)
            restartRelayRuntime st newIk
            -- Nearby discovery starts again with a new random ID.
            mdnsOn <- readIORef (cfgMDNSEnabled cfg)
            when mdnsOn (restartMDNS st)
            logEvent cfg "identity.reset" [("result", "ok"), ("removed", show removed)]
            writeIORef (asDialogMode st) Nothing
            writeIORef (asDialogScroll st) 0
            writeIORef (asRegenCheckbox st) False
            applyRuntimeEvents st
                [EventSetStatus "Identity reset: all conversations removed (notes too); contacts kept."]

