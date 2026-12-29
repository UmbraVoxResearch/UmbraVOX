-- SPDX-License-Identifier: Apache-2.0
-- | Shared test utilities for TUI simulation tests.
-- Provides mock state construction and dialog mode helpers.
module Test.TUI.Sim.Util
    ( mkTestState, mkChatState, typedSecret, coverTyped
    , mkTestConfig
    , withPlaceholderRelay, usePlaceholderRelay
    , addTestContact
    , addTestContactAt
    , calcTestLayout
    , addTestSession
    , addTestSessionWithHistory
    , isDlgNewConn, isDlgSettings, isDlgHelp, isDlgAbout, isDlgKeys
    , isDlgVerify, isDlgNothing
    , modalTitle
    , isDlgPrompt, isDlgPromptWithSubstring
    , isDlgInsertLink, isDlgEmojiPicker
    ) where

import UmbraVox.App.SecretField (secretText)
import UmbraVox.Edit.Highlight (plainLook)
import UmbraVox.Edit.Picker (newPicker)
import Control.Concurrent.MVar (newMVar)
import Control.Exception (SomeException, bracket_, catch)
import Control.Monad (when)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import Text.Printf (printf)
import Test.Util (getProjectTmpDir, strToBS)
import UmbraVox.App.Startup (addPersistentContact, markPersistentContactVerified)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (InvEndpoint, identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..), createIdentityStore)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.App.State (newCoreState)
import UmbraVox.TUI.Types
import UmbraVox.TUI.ChatWrap (emptyPaneCache)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.Chat.OutboundQueue (newQueue, maxQueueDepth, maxMessageAge)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.Crypto.Random (randomBytes)
import Test.Lan (homeLan)

-- | A relay nobody runs: a card needs a relay or an address, and the reader of
-- a card dials no relay it names.
placeholderRelay :: RelayEntry
placeholderRelay = RelayEntry "relay.invalid" 7855 (BS.replicate 32 7)

usePlaceholderRelay :: AppConfig -> IO ()
usePlaceholderRelay cfg = writeIORef (cfgRelayEntries cfg) [placeholderRelay]

-- | Make a card while a relay is configured, then put the relays back.
withPlaceholderRelay :: AppConfig -> IO a -> IO a
withPlaceholderRelay cfg act = do
    old <- readIORef (cfgRelayEntries cfg)
    bracket_ (when (null old) (usePlaceholderRelay cfg)) (writeIORef (cfgRelayEntries cfg) old) act

-- | Create a minimal AppState suitable for testing.
mkTestState :: IO AppState
mkTestState = do
    cfg <- mkTestConfig
    coreState <- newCoreState cfg
    let lay = calcTestLayout
    AppState coreState
        <$> newIORef 0           -- asSelected
        <*> newIORef ContactPane -- asFocus
        <*> newIORef ""          -- asInputBuf
        <*> newIORef ""          -- asDialogBuf
        <*> newIORef True        -- asRichText
        <*> newIORef 0           -- asInputCursor
        <*> newIORef 0           -- asChatScroll
        <*> newIORef 0           -- asInputScroll
        <*> newIORef ""          -- asStatusMsg
        <*> newIORef Nothing     -- asDialogMode
        <*> newIORef lay         -- asLayout
        <*> newIORef 0           -- asContactScroll
        <*> newIORef (40, 120)   -- asTermSize
        <*> newIORef Nothing     -- asMenuOpen
        <*> newIORef 0           -- asMenuIndex
        <*> newIORef 0           -- asDialogTab
        <*> newIORef Nothing     -- asLastRenderToken
        <*> newIORef False       -- asRegenCheckbox
        <*> newIORef 0           -- asDialogScroll
        <*> newIORef Nothing     -- asSelectionStart
        <*> newIORef True        -- asShowIdentity
        <*> newIORef ""          -- asLinkText
        <*> newIORef ""          -- asLinkUrl
        <*> newIORef 0           -- asLinkFocus
        <*> newIORef plainLook
        <*> newIORef newPicker
        <*> newIORef 0           -- asEmojiPage
        <*> newIORef ""          -- asEmojiSearch
        <*> newIORef 0           -- asEmojiCategory
        <*> newIORef emptyComposer
        <*> newIORef []          -- asArrivals
        <*> newIORef emptyPaneCache
        <*> newIORef Nothing     -- asDrawn
        <*> newIORef Nothing     -- asDrag
        <*> newIORef emptyEdit
        <*> newIORef noCover

-- | 'mkTestState' with a live row selected: the composer takes text only
-- then (R21).
mkChatState :: IO AppState
mkChatState = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "peer"
    pure st

calcTestLayout :: Layout
calcTestLayout = calcLayout 40 120

mkTestConfig :: IO AppConfig
mkTestConfig = do
    cfg <- newDefaultAppConfig
    _ <- homeLan cfg   -- never the machine's own network
    writeIORef (cfgDisplayName cfg) "testuser"
    writeIORef (cfgDebugLogPath cfg) "build/test-runtime.log"
    -- Tests use ephemeral mode by default (in-memory storage, no disk
    -- writes).  newDefaultAppConfig defaults this to False (production
    -- default); restore the test-isolation default that was dropped when
    -- mkTestConfig was refactored to delegate to newDefaultAppConfig.
    writeIORef (cfgEphemeral cfg) True
    -- Pin the listen port deterministically.  newDefaultAppConfig calls
    -- findAvailablePort, which probes the host and returns a non-deterministic
    -- port; several settings-overlay tests assert the rendered "Listen port:
    -- 1111" line.  Restore the fixed test-isolation port the pre-refactor
    -- mkTestConfig set explicitly.
    writeIORef (cfgListenPort cfg) 1111
    -- Start mDNS disabled deterministically.  newDefaultAppConfig derives the
    -- initial mDNS state from pluginEnabled PluginDiscovery (enabled in the
    -- default profile); the pre-refactor mkTestConfig pinned it OFF so the
    -- mDNS-toggle tests observe a known starting state ("enabled and applied"
    -- after the first toggle).
    writeIORef (cfgMDNSEnabled cfg) False
    return cfg

-- | Make @peer@ a verified contact of the app state @st@, giving @st@ an
-- unlocked identity store of its own first if it has none (its identity
-- must be set).  The inbound policy accepts only identity-store contacts
-- (requests none, the default; requests card takes others only as requests), so a test
-- whose listener takes a session from a peer makes the peer a contact.
addTestContact :: AppState -> IdentityKey -> IO Bool
addTestContact st peer = addTestContactAt st peer []

-- | 'addTestContact' with the contact's endpoints: a typed address that is
-- one of them knocks as that contact (handshake version 3).
addTestContactAt :: AppState -> IdentityKey -> [InvEndpoint] -> IO Bool
addTestContactAt st peer endpoints = do
    let cfg = asConfig st
    mStore <- readIORef (cfgIdentityStore cfg)
    mOwn <- readIORef (cfgIdentity cfg)
    haveStore <- case (mStore, mOwn) of
        (Just _, _) -> pure True
        (Nothing, Nothing) -> do
            putStrLn "  FAIL: addTestContact: the app state has no identity"
            pure False
        (Nothing, Just own) -> do
            tmp <- getProjectTmpDir
            tag <- randomBytes 8
            let dir = tmp </> "test-contacts"
                path = dir </> (concatMap (printf "%02x") (BS.unpack tag) ++ ".store")
            createDirectoryIfMissing True dir
            removeFile path `catch` (\(_ :: SomeException) -> pure ())
            pw <- fromByteString (strToBS "test contact store passphrase")
            e <- createIdentityStore path pw own
            case e of
                Left err -> do
                    putStrLn ("  FAIL: addTestContact: identity store: " ++ show err)
                    pure False
                Right store -> do
                    writeIORef (cfgIdentityStore cfg) (Just store)
                    pure True
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    case (haveStore, mFp) of
        (True, Just fp) -> do
            let c = StoredContact
                    { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
                    , scX25519Public = ikX25519Public peer, scName = Nothing
                    , scVerified = False, scEndpoints = endpoints, scCapability = BS.empty
                    , scRelays = [], scState = ContactAccepted, scCardToken = BS.empty }
            added <- addPersistentContact cfg c
            verified <- markPersistentContactVerified cfg fp True
            case (added, verified) of
                (Right (), Right ()) -> pure True
                _ -> do
                    putStrLn ("  FAIL: addTestContact: " ++ show (added, verified))
                    pure False
        (True, Nothing) -> do
            putStrLn "  FAIL: addTestContact: no fingerprint for the peer"
            pure False
        _ -> pure False

-- | Add a loopback session with empty history.
addTestSession :: AppConfig -> String -> IO SessionId
addTestSession cfg label = addTestSessionWithHistory cfg label []

-- | Add a loopback session with pre-populated history.
addTestSessionWithHistory :: AppConfig -> String -> [String] -> IO SessionId
addTestSessionWithHistory cfg label history = do
    let bare line = HistoryEntry Nothing ByPeer "" line Nothing Nothing
    sid <- readIORef (cfgNextId cfg)
    writeIORef (cfgNextId cfg) (sid + 1)
    secret <- randomBytes 32
    dhSec <- randomBytes 32
    peerPub <- randomBytes 32
    mSession <- initChatSession secret BS.empty dhSec peerPub
    let session = case mSession of
                      Just s  -> s
                      Nothing -> error ("addTestSessionWithHistory: initChatSession returned Nothing (impossible with r"
                              <> "andom keys)")
    ref <- newIORef session
    lock <- newMVar ()
    histRef <- newIORef (map bare history)
    stRef <- newIORef Local
    oq <- newQueue maxQueueDepth maxMessageAge
    tracker <- newTracker False
    let si = SessionInfo Nothing (RatchetCrypto ref) lock Nothing label histRef stRef oq tracker
    modifyIORef' (cfgSessions cfg) (Map.insert sid si)
    pure sid
  where
    modifyIORef' r f = readIORef r >>= \v -> writeIORef r (f v)

------------------------------------------------------------------------
-- Dialog mode pattern matchers
------------------------------------------------------------------------

isDlgNewConn :: Maybe DialogMode -> Bool
isDlgNewConn (Just DlgNewConn) = True; isDlgNewConn _ = False

-- | The title of an open 'DlgModal'.
modalTitle :: Maybe DialogMode -> Maybe String
modalTitle (Just (DlgModal m)) = Just (mdTitle m); modalTitle _ = Nothing

isDlgSettings :: Maybe DialogMode -> Bool
isDlgSettings (Just DlgSettings) = True; isDlgSettings _ = False

isDlgHelp :: Maybe DialogMode -> Bool
isDlgHelp (Just DlgHelp) = True; isDlgHelp _ = False

isDlgAbout :: Maybe DialogMode -> Bool
isDlgAbout (Just DlgAbout) = True; isDlgAbout _ = False

isDlgKeys :: Maybe DialogMode -> Bool
isDlgKeys (Just DlgKeys) = True; isDlgKeys _ = False

isDlgVerify :: Maybe DialogMode -> Bool
isDlgVerify (Just DlgVerify) = True; isDlgVerify _ = False

isDlgNothing :: Maybe DialogMode -> Bool
isDlgNothing Nothing = True; isDlgNothing _ = False

isDlgPrompt :: Maybe DialogMode -> Bool
isDlgPrompt (Just (DlgPrompt _ _)) = True; isDlgPrompt _ = False

isDlgPromptWithSubstring :: String -> Maybe DialogMode -> Bool
isDlgPromptWithSubstring sub (Just (DlgPrompt title _)) = sub `isInfixOf` title
isDlgPromptWithSubstring _ _ = False

isDlgInsertLink :: Maybe DialogMode -> Bool
isDlgInsertLink (Just DlgInsertLink) = True; isDlgInsertLink _ = False

isDlgEmojiPicker :: Maybe DialogMode -> Bool
isDlgEmojiPicker (Just DlgEmojiPicker) = True; isDlgEmojiPicker _ = False

-- | What the passphrase field of the cover or locked screen holds.
coverTyped :: AppState -> IO String
coverTyped st = maybe (pure "") secretText . seField . cuSecret =<< readIORef (asCover st)

-- | What the open passphrase field holds.
typedSecret :: AppState -> IO String
typedSecret st = maybe (pure "") secretText . seField . euSecret =<< readIORef (asEdit st)
