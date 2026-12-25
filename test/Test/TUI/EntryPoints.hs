-- SPDX-License-Identifier: Apache-2.0
-- | One authorization for every way to a contact action (P14): an action
-- taken from a dialog that was opened before the state changed (locked;
-- contact removed; contact blocked) does nothing and says so.  While
-- locked, the locked screen is what says it: no later status reaches it.
module Test.TUI.EntryPoints (runTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import Test.TUI.Contacts
    (Peer(..), addContactRow, addRequest, cardOf, contactsOf, mkIdentity, mkPeer, row, storeOf)
import Test.Util (assertEq)
import UmbraVox.App.Shutdown (releaseSecrets, shutdownNetworking)
import UmbraVox.App.Startup (removePersistentContact, syncContactsFromStore)
import UmbraVox.Chat.Contacts (contactListToList)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint)
import UmbraVox.Identity.Store
import UmbraVox.TUI.Contacts.AddContact (openAddContact)
import UmbraVox.TUI.Contacts.Blocked (openBlockedContacts)
import UmbraVox.TUI.Contacts.Manage (openManageContacts)
import UmbraVox.TUI.Contacts.Requests (openRequests)
import UmbraVox.TUI.Diagnostics (openDiagnostics)
import UmbraVox.TUI.Types

data Change = Locked | Removed | Blocked
    deriving stock (Eq, Show)

data Subject = Accepted | Pending | Incoming | BlockedOne | CardOnly

-- | An action: its subject, the dialog opened first, the buttons pressed
-- while the state is unchanged, then the button pressed after it changed.
data Action = Action String Subject (AppState -> IO ()) [String] String [Change]

table :: [Action]
table =
    [ request "accept" "Accept", request "decline" "Decline", request "block a request" "Block"
    , manage "open chat" [] "Open Chat", manage "rename" [] "Rename", manage "verify" [] "Verify"
    , manage "mark verified" ["Verify"] "Mark Verified", manage "remove" [] "Remove"
    , manage "remove now" ["Remove"] "Remove now", manage "block" [] "Block"
    , manage "block now" ["Block"] "Block now"
    , outgoing "send again" [] "Send again", outgoing "cancel" [] "Cancel request"
    , outgoing "cancel now" ["Cancel request"] "Cancel it now"
    , Action "unblock" BlockedOne openBlockedContacts ["View 1"] "Unblock" [Locked]
    , Action "unblock now" BlockedOne openBlockedContacts ["View 1", "Unblock"] "Unblock now" [Locked]
    , Action "add contact: send request" CardOnly openAddContact [] "Send Request" [Locked, Blocked]
    , Action "add contact: save only" CardOnly openAddContact [] "Save only" [Locked, Blocked]
    , Action "retry" Pending openDiagnostics [] "Retry" [Locked]
    ]
  where
    request name label = Action name Incoming openRequests ["View 1"] label everything
    manage name path label = Action name Accepted openManageContacts ("View 1" : path) label everything
    outgoing name path label = Action name Pending openRequests ("View 1" : path) label everything
    everything = [Locked, Removed, Blocked]

runTests :: IO Bool
runTests = do
    results <- forM [ (a, c) | a@(Action _ _ _ _ _ changes) <- table, c <- changes ] cell
    pure (and results)

cell :: (Action, Change) -> IO Bool
cell (Action name subject open path label _, change) = do
    me <- mkPeer "entry"
    them <- mkIdentity
    let st = pSt me
    card <- cardOf (fst them) (Just "Ann") []
    prepare me them subject
    open st
    case subject of
        CardOnly -> answer st card
        _ -> pure ()
    mapM_ (\l -> button st l >>= id) path
    act <- button st label
    applyChange me them subject change
    before <- snapshot me change
    writeIORef (asStatusMsg st) (if change == Locked then "Locked" else "")
    act
    said <- saying st (100 :: Int)
    after <- snapshot me change
    assertEq (name ++ ", " ++ show change ++ ": nothing changes, and it is said") (before, True)
        (after, not (null said))

-- | The status, waiting for one written by a dial thread.
saying :: AppState -> Int -> IO String
saying st tries = do
    said <- readIORef (asStatusMsg st)
    if null said && tries > 0 then threadDelay 20000 >> saying st (tries - 1) else pure said

prepare :: Peer -> (IdentityKey, Fingerprint) -> Subject -> IO ()
prepare me them subject = case subject of
    Accepted -> addContactRow me (row them (Just "Ann") ContactAccepted)
        { scCapability = BS.replicate 32 4 }
    Pending -> addContactRow me (row them (Just "Ann") ContactPending)
    Incoming -> () <$ addRequest me (fst them) "192.0.2.1"
    BlockedOne -> blockIt me (fst them)
    CardOnly -> pure ()

blockIt :: Peer -> IdentityKey -> IO ()
blockIt me ik = do
    store <- storeOf me
    r <- identityStoreBlock store (BlockedKey (ikEd25519Public ik) (ikX25519Public ik))
    syncContactsFromStore (asConfig (pSt me)) store
    either (ioError . userError . show) pure r

-- | The lock as 'lockApp' does it, without the passphrase store path.
applyChange :: Peer -> (IdentityKey, Fingerprint) -> Subject -> Change -> IO ()
applyChange me (ik, fp) subject change = case (change, subject) of
    (Locked, _) -> do
        writeIORef (cfgLocked cfg) True
        _ <- shutdownNetworking cfg "test lock"
        _ <- releaseSecrets cfg
        writeIORef (asDialogMode (pSt me)) Nothing
    -- A request is no contact yet: gone means answered already.
    (_, Incoming) -> writeIORef (cfgRequests cfg) Map.empty
    (Removed, _) -> removePersistentContact cfg fp >>= either (ioError . userError . show) pure
    (Blocked, _) -> blockIt me ik
  where
    cfg = asConfig (pSt me)

-- | Contacts, blocked keys, requests and conversations; after a lock only
-- what is in memory can change.
snapshot :: Peer -> Change -> IO String
snapshot me change = do
    let cfg = asConfig (pSt me)
    stored <- if change == Locked then pure "" else do
        contacts <- contactsOf me
        blocked <- storeOf me >>= identityStoreBlocked
        pure (show (map (\c -> (scState c, scName c, scVerified c)) contacts, length blocked))
    memory <- length . contactListToList <$> readIORef (cfgContacts cfg)
    requests <- Map.size <$> readIORef (cfgRequests cfg)
    sessions <- Map.size <$> readIORef (cfgSessions cfg)
    pure (stored ++ " " ++ show (memory, requests, sessions))

button :: AppState -> String -> IO (IO ())
button st label = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgModal m) | Just act <- lookup label (mdActions m) -> pure act
        _ -> ioError (userError ("no button " ++ label))

answer :: AppState -> String -> IO ()
answer st text = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgPrompt _ use) -> use text
        _ -> ioError (userError "no prompt")
