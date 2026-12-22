-- SPDX-License-Identifier: Apache-2.0
-- | The composer without a live session, and Private Notes (review R19,
-- R21, REV-D3): text is neither taken nor sent, the typed draft stays and
-- the reason is shown; notes are one session-only row with one line a note.
module Test.TUI.Composer (runTests) where

import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Char (toLower)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map

import Test.TUI.Sim.Util (addTestContact, addTestSession, mkTestState)
import Test.Util (assertEq)
import UmbraVox.App.Startup (addPendingContact)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..))
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Actions (addSecureNotes, sendCurrentMessage)
import UmbraVox.TUI.Input (handleChat)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Composer"
    putStrLn (replicate 40 '-')
    results <- sequence [testNoSession, testOffline, testPending, testLive, testNotes]
    pure (and results)

-- | Type a key and press Enter on a draft; the draft, the histories and
-- the status afterwards.
attempt :: AppState -> IO (String, String, Int, String)
attempt st = do
    writeIORef (asFocus st) ChatPane
    writeIORef (asInputBuf st) "draft"
    writeIORef (asInputCursor st) 5
    handleChat st (KeyChar 'z')
    typed <- readIORef (asInputBuf st)
    handleChat st KeyEnter
    kept <- readIORef (asInputBuf st)
    sessions <- readIORef (cfgSessions (asConfig st))
    lineCounts <- mapM (fmap length . readIORef . siHistory) (Map.elems sessions)
    status <- readIORef (asStatusMsg st)
    pure (typed, kept, sum lineCounts, map toLower status)

blocked :: String -> String -> AppState -> IO Bool
blocked name reason st = do
    (typed, kept, sent, status) <- attempt st
    assertEq (name ++ ": nothing typed or sent, the draft stays, the reason is said")
        ("draft", "draft", 0, True) (typed, kept, sent, reason `isInfixOf` status)

testNoSession :: IO Bool
testNoSession = mkTestState >>= blocked "no session" "no conversation"

testOffline :: IO Bool
testOffline = do
    st <- mkTestState
    sid <- addTestSession (asConfig st) "gone"
    withSession st sid (\si -> writeIORef (siStatus si) Offline)
    blocked "offline session" "offline" st

withSession :: AppState -> SessionId -> (SessionInfo -> IO ()) -> IO ()
withSession st sid act = readIORef (cfgSessions (asConfig st)) >>= mapM_ act . Map.lookup sid

testPending :: IO Bool
testPending = do
    st <- mkTestState
    own <- genIdentity
    other <- genIdentity
    peer <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just own)
    _ <- addTestContact st other
    mFp <- identityFingerprint (ikEd25519Public peer) (ikX25519Public peer)
    case mFp of
        Nothing -> assertEq "a fingerprint" True False
        Just fp@(Fingerprint fpb) -> do
            _ <- addPendingContact (asConfig st) StoredContact
                { scFingerprint = fp, scEd25519Public = ikEd25519Public peer
                , scX25519Public = ikX25519Public peer, scName = Nothing, scVerified = False
                , scEndpoints = [], scCapability = BS.empty, scRelays = []
                , scState = ContactPending, scCardToken = BS.empty }
            sid <- addTestSession (asConfig st) "asked"
            withSession st sid (\si -> writeIORef (siStatus si) Online)
            modifyIORef' (cfgSessionPeers (asConfig st)) (Map.insert sid fpb)
            blocked "request pending" "pending" st

testLive :: IO Bool
testLive = do
    st <- mkTestState
    _ <- addTestSession (asConfig st) "live"
    (typed, kept, sent, _) <- attempt st
    assertEq "a live session takes and sends text" ("draftz", "", True) (typed, kept, sent > 0)

testNotes :: IO Bool
testNotes = do
    st <- mkTestState
    addSecureNotes st
    addSecureNotes st
    sessions <- readIORef (cfgSessions (asConfig st))
    a <- assertEq "Private Notes is one row, labelled as not saved" (1, True)
        (Map.size sessions, all (("not saved" `isInfixOf`) . siPeerName) (Map.elems sessions))
    writeIORef (asInputBuf st) "remember this"
    sendCurrentMessage st
    hist <- concat <$> mapM (readIORef . siHistory) (Map.elems sessions)
    b <- assertEq "one line for one note, none saying saved" (1, False)
        (length (filter ("remember this" `isInfixOf`) hist), any ("[saved]" `isInfixOf`) hist)
    pure (a && b)
