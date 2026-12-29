-- SPDX-License-Identifier: Apache-2.0
-- | The one paste field (STEP-1 section 3): an invitation or an entry code,
-- told apart here.  An entry code is taken at once; an invitation is only
-- read.  Nothing is dialled or looked up, and nothing pasted is echoed or
-- logged.
module UmbraVox.App.PasteField
    ( FieldResult(..)
    , readField
    , codeLines
    , entryCodeSentence
    , invitationProblem
    , looksWhole
    , awaitCodeReach
    , unreachedLines
    , fieldSummary
    ) where

import Control.Concurrent (threadDelay)
import Data.ByteString (ByteString)
import Data.IORef (readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word32)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.OwnRelay (CodeResult(..), takeEntryText)
import UmbraVox.App.RelayHealth (CodeReach(..), codeReach)
import UmbraVox.App.RelayPick (KnownRelay(..), RelayState(..))
import UmbraVox.Identity.Card
import UmbraVox.Identity.CardAddress (HostClass(..), classifyHost)
import UmbraVox.Identity.Link (cleanPastedLink)
import UmbraVox.Identity.Bootstrap (Entry(..))
import UmbraVox.Identity.EntryCode
    (EntryCode(..), EntryRelay(..), Pasted(..), entryCodeFromText, readPasted)
import UmbraVox.Identity.Pin (Fingerprint, InvEndpoint(..))
import UmbraVox.Identity.Store
    (identityStoreContacts, identityStoreFingerprint, identityStoreRelays, lookupContact, storedAccepted)

data FieldResult
    = FieldNew !ContactCard !String     -- ^ an invitation to connect with one press
    | FieldPreview !String              -- ^ a contact's, or with local addresses: the full preview
    | FieldCode !CodeResult ![ByteString]  -- ^ with the keys of the code that were kept
    | FieldProblem ![String]

entryCodeSentence :: String
entryCodeSentence =
    "The helpers in this code will see your internet address. Only use a code from a source you trust."

-- | A paste that is a whole link is read without a further key.
looksWhole :: String -> Bool
looksWhole = either (const False) (const True) . readPasted

-- | What became of the helpers with @keys@: 'True' once every one of them
-- failed; 'False' once one answered, after a lock, or after @tries@ waits of
-- 100 ms with nothing known.
awaitCodeReach :: AppConfig -> [ByteString] -> Int -> IO Bool
awaitCodeReach cfg keys tries = do
    reach <- codeReach keys <$> readIORef (cfgRelayHealth cfg)
    locked <- readIORef (cfgLocked cfg)
    case reach of
        CodeNoneReached -> pure True
        CodeNotKnown | not locked && tries > 0 ->
            threadDelay 100000 >> awaitCodeReach cfg keys (tries - 1)
        _ -> pure False

unreachedLines :: [String]
unreachedLines =
    [ "None of the helpers in this code can be reached."
    , "Check your connection, or ask for another code." ]

-- | What the field shows of its text: never the whole link.
fieldSummary :: String -> String
fieldSummary "" = "_"
fieldSummary text
    | "umbravox://" `isPrefixOf` clean = take 18 clean ++ "... (" ++ show (length clean) ++ " characters)"
    | otherwise = "(" ++ show (length clean) ++ " characters)"
  where
    clean = cleanPastedLink text

unreadable :: FieldResult
unreadable = FieldProblem
    [ "This is not an invitation or an entry code."
    , "Copy the whole text, from umbravox:// to the end, and paste it again." ]

readField :: AppConfig -> String -> IO FieldResult
readField cfg raw = case readPasted raw of
    Right (PastedEntryCode link) -> do
        keys <- either (const []) (map (enKey . erEntry) . ecRelays) <$> entryCodeFromText link
        result <- takeEntryText cfg link
        -- A helper that was not kept (at most two of one network) is never tried.
        kept <- readIORef (cfgIdentityStore cfg)
            >>= maybe (pure []) (fmap (map krKey . rsKnown) . identityStoreRelays)
        pure (FieldCode result (filter (`elem` kept) keys))
    Right (PastedInvitation link) -> readInvitation cfg link
    Left _ -> pure unreadable

readInvitation :: AppConfig -> String -> IO FieldResult
readInvitation cfg link = readContactCard link >>= \case
    Left e -> pure (FieldProblem [cardReadProblem e])
    Right card -> do
        now <- currentCardMinute
        cardFingerprint card >>= \case
            Nothing -> pure unreadable
            Just fp -> judge cfg now card fp link

judge :: AppConfig -> Word32 -> ContactCard -> Fingerprint -> String -> IO FieldResult
judge cfg now card fp link = readIORef (cfgIdentityStore cfg) >>= \case
    Nothing -> pure (FieldProblem ["No identity store is open: nothing was saved."])
    Just store -> do
        own <- identityStoreFingerprint store
        blocked <- isBlockedFingerprint cfg fp
        known <- lookupContact fp <$> identityStoreContacts store
        pure $ case invitationProblem (own == Just fp) blocked (cardDateProblem now (ccDates card)) of
            Just why | not (maybe False storedAccepted known) -> FieldProblem why
            _ | maybe False storedAccepted known || hasLocal card -> FieldPreview link
            _ -> FieldNew card link

hasLocal :: ContactCard -> Bool
hasLocal = any ((== HostLocal) . classifyHost . invHost) . ccEndpoints

invitationProblem :: Bool -> Bool -> Maybe CardDateProblem -> Maybe [String]
invitationProblem own blocked dates
    | own = Just ["That is your own invitation.", "Send it to the person you want to talk to."]
    | blocked = Just ["You have blocked this person. Nothing was stored or sent."]
    | otherwise = fmap dated dates
  where
    dated CardExpired =
        [ "This invitation has expired.", "Ask for a new one. Check the date and time of this computer." ]
    dated CardFromFuture =
        [ "This invitation is dated in the future.", "Check the date and time of this computer." ]

-- | The title line and what to do next, for every result of an entry code.
codeLines :: CodeResult -> [String]
codeLines result = case result of
    CodeTaken n local ->
        [ "Entry code taken: " ++ show n ++ " helper(s).", entryCodeSentence ]
        ++ [ "These helpers work only in their own local network." | local ]
    CodeNothingUsable -> ["Nothing in this code can be used.", "Ask for another code."]
    CodeExpired -> ["This code has expired.", "Get a newer one. Check the date and time of this computer."]
    CodeUnreadable ->
        [ "This entry code cannot be read."
        , "Copy it whole. If it was made by another version, ask for a new one." ]
    CodeFromFuture -> ["This code is dated in the future.", "Check the date and time of this computer."]
    CodeSuperseded -> ["You already took a newer code from the same source.", "Nothing was changed."]
    CodeNotSaved -> ["The code could not be saved.", "Check the free space on this computer and try again."]
