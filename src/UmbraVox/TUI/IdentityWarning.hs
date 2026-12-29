-- SPDX-License-Identifier: Apache-2.0
-- | Contact Identity Changed (UX contract, review of v0.7.0 section 3; A7
-- part 1): another identity answered a dial that was pinned to a contact.
-- Every dial path reports it here.  The dial has already refused: the
-- handshake checks the pin before anything about us is sent, so there is no
-- session and nothing was changed.  The warning offers no way to accept,
-- trust or re-pin; a contact's new identity can only arrive as a separate
-- card, unverified.  While a warning is undismissed its contacts are not
-- dialled again.
--
-- The warning never replaces an open dialog or menu (it opens when that
-- closes), never touches the message draft, and nothing of a dial that
-- spans a lock is shown (WF-09).
--
-- A peer that requires our knock and no longer knows it just hangs up:
-- that looks like an unreachable peer and gives no warning.
module UmbraVox.TUI.IdentityWarning
    ( raiseIdentityWarning
    , openPendingWarning
    , refusedWhileWarned
    , takenDown
    , fingerprintRows
      -- * One dial over several routes
    , MismatchLog
    , newMismatchLog
    , noteMismatch
    , mismatchNotice
    , dialFailed
    ) where

import Control.Exception (SomeException, fromException)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf)
import Data.Maybe (fromMaybe, isNothing)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (epochCurrent)
import UmbraVox.App.Startup (removePersistentContact)
import UmbraVox.Identity.Pin (Fingerprint, formatFingerprint, sanitizeDisplayName, shortFingerprint)
import UmbraVox.Identity.Store
    (StoredContact(..), identityStoreContacts, lookupContact, storedAccepted)
import UmbraVox.Protocol.Handshake (PinMismatch(..))
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types

-- | Where another identity answered during one dial, and what it claimed,
-- newest first.
type MismatchLog = IORef [(String, Maybe Fingerprint)]

newMismatchLog :: IO MismatchLog
newMismatchLog = newIORef []

-- | Record a route's failure when another identity answered there.
noteMismatch :: AppConfig -> MismatchLog -> String -> SomeException -> IO ()
noteMismatch cfg mismatches at e =
    forM_ (fromException e) $ \(PinMismatch claimed) -> do
        logEvent cfg "connect.identity_mismatch" [("at", clean at)]
        modifyIORef' mismatches ((at, claimed) :)

-- | After a later route reached the pinned identity: the words to put before
-- the status (no dialog).
mismatchNotice :: MismatchLog -> IO String
mismatchNotice mismatches = do
    seen <- readIORef mismatches
    pure $ if null seen then "" else
        "WARNING: another identity answered at " ++ intercalate ", " (map (clean . fst) (reverse seen))
        ++ " and was not used. "

-- | No route reached the pinned identity: the warning when another identity
-- answered somewhere, else @fallback@.  @g@ is the dial's lock generation.
dialFailed :: AppState -> Int -> Fingerprint -> MismatchLog -> String -> IO ()
dialFailed st g fp mismatches fallback = do
    seen <- reverse <$> readIORef mismatches
    case seen of
        [] -> do
            current <- epochCurrent (asConfig st) g
            when current (applyRuntimeEvents st [EventSetStatus fallback])
        ((at, claimed) : _) -> raiseIdentityWarning st g [fp] at claimed

-- | Add a warning for the contacts @fps@ (one per set: repeats change
-- nothing) and open it when nothing else is open.
raiseIdentityWarning :: AppState -> Int -> [Fingerprint] -> String -> Maybe Fingerprint -> IO ()
raiseIdentityWarning st g fps at claimed = do
    let cfg = asConfig st
    current <- epochCurrent cfg g
    when current $ do
        atomicModifyIORef' (cfgIdentityWarnings cfg) $ \ws ->
            (if any ((== fps) . iwContacts) ws then ws else ws ++ [IdentityWarning fps (clean at) claimed], ())
        applyRuntimeEvents st [EventSetStatus
            ("WARNING: contact identity changed: another identity answered at " ++ clean at ++ "; refused")]
        openPendingWarning st
        -- A lock while this ran cleared the list before we added to it.
        still <- epochCurrent cfg g
        unless still $ do
            writeIORef (cfgIdentityWarnings cfg) []
            writeIORef (asDialogMode st) Nothing

-- | Whether a warning for any of @fps@ is undismissed: then nothing is
-- dialled, the status says why and the warning opens if it can.
refusedWhileWarned :: AppState -> [Fingerprint] -> IO Bool
refusedWhileWarned st fps = do
    ws <- readIORef (cfgIdentityWarnings (asConfig st))
    let warned = any (\w -> any (`elem` iwContacts w) fps) ws
    when warned $ do
        applyRuntimeEvents st [EventSetStatus "Not dialled: close the identity warning first"]
        openPendingWarning st
    pure warned

-- | Open the oldest undismissed warning, unless a dialog or menu is open.
openPendingWarning :: AppState -> IO ()
openPendingWarning st = do
    let cfg = asConfig st
    hidden <- behindCover st
    menu <- readIORef (asMenuOpen st)
    ws <- readIORef (cfgIdentityWarnings cfg)
    case ws of
        (w : _) | not hidden, isNothing menu -> do
            modal <- view st w Summary
            opened <- atomicModifyIORef' (asDialogMode st) $ \d ->
                if isNothing d then (Just (DlgModal modal), True) else (d, False)
            when opened (writeIORef (asDialogScroll st) 0)
        _ -> pure ()

-- | A dialog that something else takes off the screen (the cover, Lock or
-- Quit) was not answered: a warning then stays waiting.  Only the user's own
-- answer closes it for good.
takenDown :: Modal -> IO ()
takenDown m = unless ("identity-" `isPrefixOf` mdId m) (mdClose m)

data View = Summary | Details | Pinned | ConfirmRemove
    deriving stock (Eq, Show)

-- | A view of one warning.
view :: AppState -> IdentityWarning -> View -> IO Modal
view st w v = do
    contact <- pinnedContact st w
    let go target = view st w target >>= writeIORef (asDialogMode st) . Just . DlgModal
        who = maybe "several contacts that share this address" contactLabel contact
        (body, actions) = case v of
            Summary ->
                ( [ "Refused: another identity answered for", who, "at " ++ iwAt w ++ "."
                  , "", "No session was made and nothing changed."
                  , "Their key changed, or someone else answers."
                  , "Ask the contact over another channel." ]
                , ("Details", go Details) : [ a | Just _ <- [contact]
                    , a <- [("Saved identity", go Pinned), ("Remove", go ConfirmRemove)] ] )
            Details ->
                ( claimedLines (iwClaimed w), [("Back", go Summary)] )
            Pinned ->
                ( maybe ["No single pinned contact."] pinnedLines contact, [("Back", go Summary)] )
            ConfirmRemove ->
                ( [ "Remove " ++ who ++ "?", "This forgets the pinned identity."
                  , "It does not accept the other one." ]
                , [("Back", go Summary), ("Remove now", remove)] )
        remove = do
            forM_ (iwContacts w) $ \fp -> void (removePersistentContact (asConfig st) fp)
            dismiss st w
            writeIORef (asDialogMode st) Nothing
            applyRuntimeEvents st [EventSetStatus ("Contact removed: " ++ who)]
            openPendingWarning st
    pure Modal
        { mdId = "identity-" ++ show v ++ concatMap shortFingerprint (iwContacts w)
        , mdTitle = "Contact Identity Changed"
        , mdBody = body, mdActions = actions, mdSelected = Nothing, mdClose = dismiss st w, mdEdit = Nothing
        , mdJoined = [], mdRows = [] }

dismiss :: AppState -> IdentityWarning -> IO ()
dismiss st w = atomicModifyIORef' (cfgIdentityWarnings (asConfig st)) $ \ws ->
    (filter ((/= iwContacts w) . iwContacts) ws, ())

-- | The stored row of a warning about exactly one contact.
pinnedContact :: AppState -> IdentityWarning -> IO (Maybe StoredContact)
pinnedContact st w = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    contacts <- maybe (pure []) identityStoreContacts mStore
    pure $ case iwContacts w of
        [fp] -> lookupContact fp contacts
        _ -> Nothing

contactLabel :: StoredContact -> String
contactLabel c = fromMaybe (shortFingerprint (scFingerprint c)) (scName c >>= sanitizeDisplayName)

claimedLines :: Maybe Fingerprint -> [String]
claimedLines Nothing = ["The answer carried no well-formed identity."]
claimedLines (Just fp) =
    [ "The other side CLAIMED this fingerprint:" ] ++ fingerprintRows fp ++
    [ "", "It is NOT proven: anyone can send it."
    , "Ask the contact over another channel."
    , "Nothing here accepts or trusts it." ]

pinnedLines :: StoredContact -> [String]
pinnedLines c =
    [ "Pinned contact: " ++ contactLabel c
    , (if storedAccepted c then "accepted" else "pending") ++ ", "
        ++ (if scVerified c then "verified" else "not verified")
    , "Fingerprint:" ] ++ fingerprintRows (scFingerprint c)

-- | A full fingerprint as two rows of eight groups.
fingerprintRows :: Fingerprint -> [String]
fingerprintRows fp = [ take 39 s, drop 40 s ]
  where s = formatFingerprint fp

-- | A host string of a card or a record, safe to draw.
clean :: String -> String
clean = take 64 . filter (\ch -> ch >= ' ' && ch <= '~')
