-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance is two-sided (L22-21): an accepted contact is confirmed
-- only when the other side's acceptance notice has arrived.  Until then
-- nothing is sent.
module Test.TUI.Confirm (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (listToMaybe)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.Timeout (timeout)

import Test.TUI.Contacts (Peer(..), addContactRow, addRequest, contactsOf, mkIdentity, mkPeer, row, storeOf)
import Test.TUI.Screens (screenLines, shot)
import Test.TUI.Sim.Util (addTestSession)
import Test.Util (assertEq, getProjectTmpDir, withLoopback)
import UmbraVox.App.Startup (acceptPersistentContact, markPersistentContactVerified, syncContactsFromStore)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    (ContactState(..), StoredContact(..), identityStoreSetContactCapability, identityStoreSetContactName)
import UmbraVox.Network.Listener (requestNotice)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..))
import UmbraVox.TUI.Actions.Session (addSessionFor, sendCurrentMessage)
import UmbraVox.TUI.Composer (composerBlock)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.Handshake (handshakeInitiator, handshakeResponderOpen)
import UmbraVox.TUI.Render (statusBarTags, statusBarText)
import UmbraVox.TUI.Requests (acceptRequest)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[two-sided-accept] nothing is sent before their app confirms"
    and <$> sequence
        [testAcceptWaits, testRepairedByNewSession, testFailedSaveSaid, testStatusSettles, testRequestNotice
        , testAcceptStatusNames, testHeldStatusClears, testStatusRows]

waiting :: Maybe String
waiting = Just "Waiting for their app to confirm"

testAcceptWaits :: IO Bool
testAcceptWaits = do
    me <- mkPeer "confirm-wait"
    them <- mkIdentity
    sid <- addRequest me (fst them) "192.0.2.1"
    let st = pSt me
        cfg = asConfig st
    pending <- Map.lookup sid <$> readIORef (cfgRequests cfg)
    mapM_ (\pr -> writeIORef (siStatus (prSession pr)) Online) pending
    answer <- acceptRequest cfg sid
    short <- maybe "" (shortFingerprint . scFingerprint) . listToMaybe <$> contactsOf me
    _ <- syncComposer st
    held <- composerBlock st
    writeIORef (asInputBuf st) "too early"
    sendCurrentMessage st
    buf <- readIORef (asInputBuf st)
    said <- readIORef (asStatusMsg st)
    history <- maybe (pure []) (readIORef . siHistory) . Map.lookup sid =<< readIORef (cfgSessions cfg)
    a <- assertEq "after Accept: said, composer held, draft kept, nothing sent"
        (Right ("Waiting for " ++ short ++ " to confirm"), waiting, "too early", True, 0)
        (answer, held, buf, "Waiting for their app" `isInfixOf` said, length (filter ((== ByOwn) . heAuthor) history))
    stored <- contactsOf me
    b <- assertEq "what a restart reads: accepted and not confirmed"
        [(ContactAccepted, True)] [ (scState c, BS.null (scCapability c)) | c <- stored ]
    store <- storeOf me
    mapM_ (\c -> identityStoreSetContactCapability store (scFingerprint c) (BS.replicate 32 5)) stored
    c <- assertEq "once confirmed the composer opens by itself" Nothing =<< composerBlock st
    pure (and [a, b, c])

-- | Installed app (nat): another chat was selected when the request was
-- accepted; their app confirmed and the status stayed "Waiting ...".
testAcceptStatusNames :: IO Bool
testAcceptStatusNames = do
    me <- mkPeer "confirm-names"
    them <- mkIdentity
    stranger <- mkIdentity
    let st = pSt me
        cfg = asConfig st
        short = shortFingerprint (snd them)
    _ <- addTestSession cfg "other"
    addContactRow me (row stranger Nothing ContactAccepted)
    _ <- shot st (24, 80)
    sid <- addRequest me (fst them) "192.0.2.1"
    answer <- acceptRequest cfg sid >>= either (ioError . userError) pure
    writeIORef (asStatusMsg st) answer
    waits <- statusAfterDraw st
    store <- storeOf me
    identityStoreSetContactCapability store (snd them) (BS.replicate 32 5)
        >>= either (ioError . userError . show) pure
    done <- statusAfterDraw st
    writeIORef (asStatusMsg st) "Saved"
    else' <- statusAfterDraw st
    a <- assertEq "names whom it waits for, then says confirmed and not verified; else alone"
        ("Waiting for " ++ short ++ " to confirm", "Confirmed, not verified: " ++ short, "Saved")
        (waits, done, else')
    markPersistentContactVerified cfg (snd them) True >>= either (ioError . userError . show) pure
    writeIORef (asStatusMsg st) answer
    verified <- statusAfterDraw st
    b <- assertEq "already verified" ("Now contacts: " ++ short) verified
    identityStoreSetContactName store (snd them) "Sam" >>= either (ioError . userError . show) pure
    syncContactsFromStore cfg store
    writeIORef (asStatusMsg st) answer
    named <- statusAfterDraw st
    n <- assertEq "a stored contact is named" "Now contacts: Sam" named
    c <- assertEq "whole at 80 columns beside the privacy tag" []
        [ m | m <- [waits, done, verified, named], not (wholeAt80 m) ]
    pure (and [a, b, n, c])

-- | What the composer said about the selected chat goes once it no longer
-- waits.
testHeldStatusClears :: IO Bool
testHeldStatusClears = do
    me <- mkPeer "confirm-held"
    them <- mkIdentity
    let st = pSt me
        cfg = asConfig st
    sid <- addRequest me (fst them) "192.0.2.1"
    pending <- Map.lookup sid <$> readIORef (cfgRequests cfg)
    mapM_ (\pr -> writeIORef (siStatus (prSession pr)) Online) pending
    _ <- acceptRequest cfg sid
    sendCurrentMessage st
    writeIORef (asInputBuf st) "early"
    sendCurrentMessage st
    held <- statusAfterDraw st
    store <- storeOf me
    identityStoreSetContactCapability store (snd them) (BS.replicate 32 5)
        >>= either (ioError . userError . show) pure
    gone <- statusAfterDraw st
    assertEq "kept while the selected chat waits, cleared after"
        ("Waiting for their app to confirm", "") (held, gone)

statusAfterDraw :: AppState -> IO String
statusAfterDraw st = shot st (24, 80) >> readIORef (asStatusMsg st)

wholeAt80 :: String -> Bool
wholeAt80 msg = (' ' : msg) `isInfixOf` line && privacy `isInfixOf` line
  where
    privacy = "REQUESTS: CARD \x00B7 DHT OFF \x00B7 LAN OFF \x00B7 IN OFF"
    line = statusBarText 80 (' ' : msg) (statusBarTags True False True privacy 1 0)

-- | The status row as drawn at 80x24 with the listener on.
drawnRow :: AppState -> String -> IO String
drawnRow st msg = do
    writeIORef (asStatusMsg st) msg
    last . screenLines (24, 80) <$> shot st (24, 80)

-- | The status texts of usability session 2 on the drawn row.
testStatusRows :: IO Bool
testStatusRows = do
    me <- mkPeer "status-rows"
    let st = pSt me
    writeIORef (cfgRequestPolicy (asConfig st)) RequestsCard
    writeIORef (cfgListenerThread (asConfig st)) . Just =<< forkIO (pure ())
    let tag = "REQUESTS: CARD \x00B7 DHT OFF \x00B7 LAN OFF \x00B7 IN ON"
        whole = [ "Press Tab to write a message", "Declined. They can ask again.", requestNotice
                , "Confirmed, not verified: Sam", "Now contacts: Sam" ]
        long = [ "Confirmed, not verified: ", "Now contacts: " ]
    rows <- mapM (drawnRow st) whole
    a <- assertEq "whole beside the tag" []
        [ row' | (m, row') <- zip whole rows, not ((' ' : m) `isInfixOf` row' && tag `isInfixOf` row') ]
    cut <- mapM (\w -> drawnRow st (w ++ replicate 64 'w')) long
    b <- assertEq "a long name never cuts the safety words" []
        [ row' | (w, row') <- zip long cut, not ((' ' : w) `isInfixOf` row' && tag `isInfixOf` row') ]
    pure (a && b)

identityOf :: Peer -> IO (IdentityKey, Fingerprint)
identityOf p = do
    ik <- readIORef (cfgIdentity (asConfig (pSt p))) >>= maybe (ioError (userError "no identity")) pure
    fp <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
        >>= maybe (ioError (userError "no fingerprint")) pure
    pure (ik, fp)

-- | A new session between two peers who already hold each other's rows.
connect :: Peer -> Peer -> IO ()
connect a b = do
    (aIk, Fingerprint aFp) <- identityOf a
    (bIk, Fingerprint bFp) <- identityOf b
    (ta, tb) <- newLoopbackPair "confirm"
    done <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen (AnyTransport tb) bIk (const (pure True)) >>= putMVar done)
    mA <- timeout 20000000 (handshakeInitiator (AnyTransport ta) aIk)
    mB <- timeout 20000000 (takeMVar done)
    case (mA, mB) of
        (Just aSession, Just bSession) -> do
            _ <- addSessionFor (asConfig (pSt b)) (AnyTransport tb) bSession "a" (Just aFp)
            _ <- addSessionFor (asConfig (pSt a)) (AnyTransport ta) aSession "b" (Just bFp)
            pure ()
        _ -> ioError (userError "no handshake")

waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
    ok <- cond
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

confirmed :: Peer -> IO Bool
confirmed p = any (not . BS.null . scCapability) <$> contactsOf p

entries :: Peer -> IO [String]
entries p = readIORef (cfgSessions (asConfig (pSt p)))
    >>= fmap (map heText . concat) . mapM (readIORef . siHistory) . Map.elems

-- | The notice to @a@ was lost: @a@ waits, @b@ is done.  A new session
-- repairs it, once, without a loop.
testRepairedByNewSession :: IO Bool
testRepairedByNewSession = do
    a <- mkPeer "confirm-lost-a"
    b <- mkPeer "confirm-lost-b"
    aId <- identityOf a
    bId <- identityOf b
    addContactRow a (row bId Nothing ContactAccepted)
    addContactRow b (row aId Nothing ContactAccepted)
    bStore <- storeOf b
    _ <- identityStoreSetContactCapability bStore (snd aId) (BS.replicate 32 6)
    before <- confirmed a
    connect a b
    after <- waitFor 10000 (confirmed a)
    threadDelay 500000
    notes <- length <$> entries a
    threadDelay 500000
    later <- length <$> entries a
    opened <- composerBlock (pSt a)
    assertEq "a new session confirms; the composer opens; no endless notices"
        (False, True, Nothing, True) (before, after, opened, notes == later && notes <= 2)

-- | Their acceptance cannot be saved: said, and not taken as confirmed.
testFailedSaveSaid :: IO Bool
testFailedSaveSaid = do
    a <- mkPeer "confirm-unsaved-a"
    b <- mkPeer "confirm-unsaved-b"
    aId <- identityOf a
    bId <- identityOf b
    addContactRow a (row bId Nothing ContactPending)
    addContactRow b (row aId Nothing ContactAccepted)
    tmp <- getProjectTmpDir
    let path = tmp </> "contacts-screens" </> "confirm-unsaved-a.store"
    removeFile path
    createDirectoryIfMissing True (path </> "in-the-way")
    connect a b
    told <- waitFor 10000 (any ("could not be saved" `isInfixOf`) <$> entries a)
    ok <- confirmed a
    assertEq "the failed save is reported; the contact is not confirmed" (True, False) (told, ok)

-- | Installed app, 0a853317: the requester's "pending until accepted"
-- status stayed after the other side had accepted.
testStatusSettles :: IO Bool
testStatusSettles = do
    a <- mkPeer "confirm-status"
    them <- mkIdentity
    let st = pSt a
        cfg = asConfig st
        Fingerprint fp = snd them
    sid <- addTestSession cfg "them"
    modifyIORef' (cfgSessionPeers cfg) (Map.insert sid fp)
    addContactRow a (row them Nothing ContactPending)
    let pending = "Request sent #" ++ show sid ++ " with a contact card to them: pending until accepted"
    writeIORef (asStatusMsg st) pending
    _ <- shot st (24, 80)
    before <- readIORef (asStatusMsg st)
    acceptPersistentContact cfg (row them Nothing ContactAccepted)
        >>= either (ioError . userError . show) pure
    _ <- shot st (24, 80)
    after <- readIORef (asStatusMsg st)
    assertEq "the pending status is replaced once they accepted"
        (pending, shortFingerprint (snd them) ++ " accepted your request") (before, after)

-- | Installed app, 0a853317: the notice named another fingerprint than
-- Contact Requests does, and sent the user to the Privacy panel.
testRequestNotice :: IO Bool
testRequestNotice = do
    assertEq "no code and no claimed name, only the way to the request"
        "New request: F4, Contact Requests" requestNotice
