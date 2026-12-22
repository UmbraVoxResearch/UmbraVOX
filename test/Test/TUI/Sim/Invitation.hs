-- SPDX-License-Identifier: Apache-2.0
-- | TUI simulation tests: the invitation v2 journeys (MVP-ID-01, M40.50).
--
-- "Create Invitation" derives the invitee's presence capability from the
-- inviter's identity seed and the invitee's full fingerprint and binds it
-- into the signed invitation; "Add Contact" on the invitee's side stores
-- it, so the invitee publishes presence under the slot the inviter can
-- recompute.  Exercises the real command handlers and prompt submission.
module Test.TUI.Sim.Invitation (runTests) where

import Control.Exception (IOException, SomeException, displayException, try)
import Data.IORef (readIORef, writeIORef)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Util (assertEq, getProjectTmpDir, strToBS)
import Test.TUI.Sim.Util (isDlgPromptWithSubstring, mkTestState)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Pin
    ( Fingerprint, InvEndpoint(..), deriveInvitationCapability
    , formatFingerprint, identityFingerprint, invCapability
    , invEndpoints, invitationFingerprint, invitationURI, parseInvitationURI
    , verifyInvitation )
import UmbraVox.Identity.Store
    ( createIdentityStore, identityStoreContacts, scCapability
    , scEd25519Public, scVerified )
import UmbraVox.TUI.Input (handleDialog)
import UmbraVox.TUI.RuntimeCommand (commandForMenuItem, runRuntimeCommand)
import UmbraVox.TUI.Types

invitationURIPrefix :: String
invitationURIPrefix = "umbravox://invite#"

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Sim.Invitation"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "tui-sim-invitation"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    inviter <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    invitee <- generateIdentityKey (BS.pack [101 .. 132]) (BS.pack [133 .. 164])
    mInviteeFp <- identityFingerprint (ikEd25519Public invitee) (ikX25519Public invitee)
    case mInviteeFp of
        Nothing -> do
            putStrLn "  FAIL: invitee identity keys are malformed"
            pure False
        Just inviteeFp -> do
                    -- The store-free negative cases run first so that their
                    -- result is visible even where the encrypted store cannot
                    -- be created on the build host (AES-256-GCM cascade, T09).
                    results <- sequence
                        [ testMenuEntry
                        , testCreateInvitationBadFingerprint
                        , testCreateInvitationLockedStore inviteeFp
                        , testInvitationRoundTrip dir inviter invitee inviteeFp
                        ]
                    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
                    pure (and results)

isDlgModal :: Maybe DialogMode -> Bool
isDlgModal (Just (DlgModal _)) = True
isDlgModal _ = False

-- | An 'AppState' whose identity store is unlocked for @identity@.
mkIdentityState :: FilePath -> IdentityKey -> IO (Either String AppState)
mkIdentityState path identity = do
    pw <- fromByteString (strToBS "tui sim invitation passphrase")
    eres <- createIdentityStore path pw identity
    case eres of
        Left e -> pure (Left (show e))
        Right store -> do
            st <- mkTestState
            writeIORef (cfgIdentityStore (asConfig st)) (Just store)
            writeIORef (cfgIdentity (asConfig st)) (Just identity)
            pure (Right st)

-- | Type @input@ into the open prompt and submit it exactly as Enter does.
submitPromptWith :: AppState -> String -> IO ()
submitPromptWith st input = do
    writeIORef (asDialogBuf st) input
    handleDialog st KeyEnter

ourEndpoints :: [InvEndpoint]
ourEndpoints = [InvEndpoint "203.0.113.7" 8443]

testMenuEntry :: IO Bool
testMenuEntry = do
    -- Six since A7 part 2 moved Add, Verify and Remove Contact to F4; Lock
    -- follows Toggle Key Info (item 4).
    a <- assertEq "identity menu has six entries (Lock since WF-09)" 6 (length (menuTabItems MenuIdentity))
    b <- assertEq "identity menu item 5 creates an invitation (Lock is item 4)"
        (Just CmdCreateInvitation) (commandForMenuItem MenuIdentity 5)
    c <- assertEq "Add Contact is the first Contacts item"
        (Just CmdAddContact) (commandForMenuItem MenuContacts 0)
    pure (a && b && c)

-- | Create an invitation on the inviter's side, check its signed content,
-- then add it as a contact on the invitee's side and check that the stored
-- capability is the slot the invitee will publish under.
testInvitationRoundTrip :: FilePath -> IdentityKey -> IdentityKey -> Fingerprint -> IO Bool
testInvitationRoundTrip dir inviter invitee inviteeFp = do
    -- The encrypted identity store needs AES-256-GCM; where the build host
    -- cannot provide it (no AVX/MOVBE, T09) the store cannot be created and
    -- the journey is reported as blocked rather than silently passed.
    mStates <- try $ do
        eA <- mkIdentityState (dir </> "inviter.store") inviter
        eB <- mkIdentityState (dir </> "invitee.store") invitee
        pure ((,) <$> eA <*> eB)
    case mStates of
        Left (e :: SomeException) -> do
            putStrLn ("  FAIL: identity store unavailable on this host: " ++ displayException e)
            pure False
        Right (Left e) -> do
            putStrLn ("  FAIL: identity store: " ++ e)
            pure False
        Right (Right (stA, stB)) -> invitationRoundTrip stA stB inviter inviteeFp

invitationRoundTrip :: AppState -> AppState -> IdentityKey -> Fingerprint -> IO Bool
invitationRoundTrip stA stB inviter inviteeFp = do
    writeIORef (cfgAdvertisedEndpoints (asConfig stA)) ourEndpoints
    runRuntimeCommand stA CmdCreateInvitation
    modeA <- readIORef (asDialogMode stA)
    let opened = isDlgPromptWithSubstring "Create invitation" modeA
    if not opened
        then do
            putStrLn ("  FAIL: expected a Create invitation prompt, got " ++ show modeA)
            pure False
        else do
            submitPromptWith stA (formatFingerprint inviteeFp)
            modeA' <- readIORef (asDialogMode stA)
            shown <- assertEq "submitting the fingerprint shows the invitation overlay"
                (Just DlgInvitation) modeA'
            uri <- readIORef (asInvitationURI stA)
            prefixOk <- assertEq "invitation URI prefix" True
                (take (length invitationURIPrefix) uri == invitationURIPrefix)
            checked <- if null uri
                then pure False
                else checkInvitationContents inviter inviteeFp uri
            -- Invitee side: the same URI adds a pending contact carrying the
            -- capability, and the ordinary prompt closes on submission.
            runRuntimeCommand stB CmdAddContact
            submitPromptWith stB uri
            -- A7 part 2: a preview first; nothing is stored until confirmed.
            previewed <- isDlgModal <$> readIORef (asDialogMode stB)
            storedEarly <- readIORef (cfgIdentityStore (asConfig stB))
                >>= maybe (pure []) identityStoreContacts
            early <- assertEq "the preview stores nothing" (True, 0) (previewed, length storedEarly)
            mapM_ (handleDialog stB) [KeyTab, KeyTab, KeyEnter]
            modeB <- readIORef (asDialogMode stB)
            closed <- assertEq "add contact closes after the confirmation" Nothing modeB
            stored <- checkInviteeContact stB inviter inviteeFp
            statusB <- readIORef (asStatusMsg stB)
            -- Since a752d418 (WF-02) an invitation URI reports that it was
            -- applied; the pending state is checked on the stored contact above.
            let addedPrefix = "Invitation applied: "
            statusOk <- assertEq "add contact status" addedPrefix
                (take (length addedPrefix) statusB)
            pure (shown && prefixOk && checked && early && closed && stored && statusOk)

-- | The invitation produced by the TUI must verify, carry exactly the
-- derived capability and the advertised endpoints, be bound to the
-- inviter's identity and round-trip through the URI codec.
checkInvitationContents :: IdentityKey -> Fingerprint -> String -> IO Bool
checkInvitationContents inviter inviteeFp uri = do
    mInv <- parseInvitationURI uri
    case mInv of
        Nothing -> do
            putStrLn "  FAIL: invitation URI does not parse"
            pure False
        Just inv -> do
            okSig <- verifyInvitation inv
            sigOk <- assertEq "invitation signature verifies" True okSig
            secret <- toByteString (ikEd25519Secret inviter)
            cap <- deriveInvitationCapability secret inviteeFp
            capOk <- assertEq "invitation carries the granted capability"
                cap (invCapability inv)
            epsOk <- assertEq "invitation carries the advertised endpoints"
                ourEndpoints (invEndpoints inv)
            mSelf <- identityFingerprint (ikEd25519Public inviter) (ikX25519Public inviter)
            selfOk <- case mSelf of
                Nothing -> do
                    putStrLn "  FAIL: inviter identity keys are malformed"
                    pure False
                Just selfFp -> do
                    mInvFp <- invitationFingerprint inv
                    assertEq "invitation fingerprint is the inviter's" (Just selfFp) mInvFp
            canonOk <- assertEq "URI round-trips through the invitation codec"
                (Just uri) (invitationURI inv)
            pure (sigOk && capOk && epsOk && selfOk && canonOk)

-- | The invitee's store must hold exactly one pending contact for the
-- inviter whose stored capability is the one the inviter derived.
checkInviteeContact :: AppState -> IdentityKey -> Fingerprint -> IO Bool
checkInviteeContact stB inviter inviteeFp = do
    mStoreB <- readIORef (cfgIdentityStore (asConfig stB))
    case mStoreB of
        Nothing -> do
            putStrLn "  FAIL: invitee store vanished"
            pure False
        Just storeB -> do
            contacts <- identityStoreContacts storeB
            case contacts of
                [c] -> do
                    secret <- toByteString (ikEd25519Secret inviter)
                    cap <- deriveInvitationCapability secret inviteeFp
                    capOk <- assertEq "contact stores the invitation capability"
                        cap (scCapability c)
                    verOk <- assertEq "contact added from invitation is pending"
                        False (scVerified c)
                    ownOk <- assertEq "contact owner is the inviter"
                        (ikEd25519Public inviter) (scEd25519Public c)
                    pure (capOk && verOk && ownOk)
                _ -> do
                    putStrLn ("  FAIL: expected exactly one contact, got " ++ show (length contacts))
                    pure False

-- | A malformed fingerprint must not produce an invitation (no store is
-- consulted: the input is rejected before any key material is read).
testCreateInvitationBadFingerprint :: IO Bool
testCreateInvitationBadFingerprint = do
    st <- mkTestState
    runRuntimeCommand st CmdCreateInvitation
    submitPromptWith st "not a fingerprint"
    mode <- readIORef (asDialogMode st)
    closed <- assertEq "bad fingerprint closes the prompt" Nothing mode
    status <- readIORef (asStatusMsg st)
    msg <- assertEq "bad fingerprint status" "Invalid contact fingerprint" status
    pure (closed && msg)

-- | Without an unlocked identity store no capability can be derived, so no
-- invitation is produced.
testCreateInvitationLockedStore :: Fingerprint -> IO Bool
testCreateInvitationLockedStore inviteeFp = do
    st <- mkTestState
    runRuntimeCommand st CmdCreateInvitation
    submitPromptWith st (formatFingerprint inviteeFp)
    mode <- readIORef (asDialogMode st)
    closed <- assertEq "locked store closes the prompt" Nothing mode
    status <- readIORef (asStatusMsg st)
    msg <- assertEq "locked store status" "Unlock the identity store first" status
    uri <- readIORef (asInvitationURI st)
    none <- assertEq "no invitation produced" "" uri
    pure (closed && msg && none)
