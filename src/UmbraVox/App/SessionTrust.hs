-- SPDX-License-Identifier: Apache-2.0
-- | Whether a session's peer is verified (owner decision 2026-12-18;
-- doc/recovery/CONTACT-CARD.md, W6 and W7): a session is verified when it
-- is pinned to a contact ('cfgSessionPeers') whose fingerprint the user
-- compared and marked verified.  Every other remote session (an accepted
-- request, a card, trust on first use) is UNVERIFIED: marked in the
-- session list and on the separator, and it gets no file.
--
-- Also how a session with a pinned peer is called on screen.  Display
-- only: 'siPeerName' itself keys the queues and is logged, so a contact's
-- name never goes into it.
module UmbraVox.App.SessionTrust
    ( sessionPeerVerified
    , markUnverified
    , unverifiedMark
    , isMarkedUnverified
    , contactShownName
    , contactLabel
    , contactLabelNow
    , sessionShownName
    , nameSessions
    , clipShownName
    , quotedName
    ) where

import Data.IORef (readIORef)
import Data.Char (isAlpha, isHexDigit, toLower)
import Data.List (isPrefixOf, stripPrefix)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map

import UmbraVox.App.Config (AppConfig(..), SessionId)
import UmbraVox.App.Types (ContactStatus(..), SessionInfo(..))
import UmbraVox.Chat.Contacts
    (Contact(..), ContactList, contactListToList, isVerifiedContact, lookupContact)
import UmbraVox.Identity.Pin (Fingerprint(..), sanitizeDisplayName, shortFingerprint)

-- | The session's pinned peer is a verified contact.
sessionPeerVerified :: AppConfig -> SessionId -> IO Bool
sessionPeerVerified cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    cl <- readIORef (cfgContacts cfg)
    pure (maybe False (\fpb -> isVerifiedContact (Fingerprint fpb) cl) (Map.lookup sid peers))

-- | The sessions for display: a remote session whose peer is not verified
-- gets 'unverifiedMark' before its name, also after its connection has
-- ended.  Computed each frame, so a verification shows at once; local
-- sessions (notes) are not marked.
markUnverified :: AppConfig -> Map SessionId SessionInfo -> IO (Map SessionId SessionInfo)
markUnverified cfg sessions = do
    peers <- readIORef (cfgSessionPeers cfg)
    cl <- readIORef (cfgContacts cfg)
    let verified sid = maybe False (\fpb -> isVerifiedContact (Fingerprint fpb) cl) (Map.lookup sid peers)
        mark sid si = do
            status <- readIORef (siStatus si)
            let remote = isJust (siTransport si) || Map.member sid peers || status == Offline
            pure (if remote && not (verified sid) then si { siPeerName = unverifiedMark ++ siPeerName si } else si)
    Map.traverseWithKey mark sessions

-- | The mark before an unverified peer's name in the session list.
unverifiedMark :: String
unverifiedMark = "[?] "

-- | A session marked by 'markUnverified'.
isMarkedUnverified :: SessionInfo -> Bool
isMarkedUnverified si = unverifiedMark `isPrefixOf` siPeerName si

-- | A contact's stored name, sanitised.
storedName :: Contact -> Maybe String
storedName c = contactDisplayName c >>= sanitizeDisplayName

-- | What the pinned peer @fp@ is called: the contact's name, else the short
-- fingerprint.  The short fingerprint is added to a name that another
-- contact also has (in any case), that reads as the program's own ("You",
-- "system") or that looks like a short fingerprint itself.
contactShownName :: ContactList -> Fingerprint -> String
contactShownName cl fp = case lookupContact fp cl >>= storedName of
    Nothing -> short
    Just n
        | ownWord n || likeFingerprint n || shared n -> n ++ " " ++ short
        | otherwise -> n
  where
    short = shortFingerprint fp
    ownWord n = takeWhile isAlpha (lower n) `elem` ["you", "system"]
    likeFingerprint n = length n == 8 && all isHexDigit n
    shared n = length (filter ((== Just (lower n)) . fmap lower . storedName) (contactListToList cl)) > 1
    lower = map toLower

-- | For a status line: "Dana (c77c860f)", or the short fingerprint alone.
contactLabel :: ContactList -> Fingerprint -> String
contactLabel cl fp = case lookupContact fp cl >>= storedName of
    Nothing -> shortFingerprint fp
    Just n -> n ++ " (" ++ shortFingerprint fp ++ ")"

contactLabelNow :: AppConfig -> Fingerprint -> IO String
contactLabelNow cfg fp = (`contactLabel` fp) <$> readIORef (cfgContacts cfg)

-- | The shown name of session @sid@; 'Nothing' without a pinned peer.
sessionShownName :: AppConfig -> SessionId -> IO (Maybe String)
sessionShownName cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    cl <- readIORef (cfgContacts cfg)
    pure (contactShownName cl . Fingerprint <$> Map.lookup sid peers)

-- | The sessions for display, each pinned one under its shown name.  From
-- memory only, so it can run every frame.
nameSessions :: AppConfig -> Map SessionId SessionInfo -> IO (Map SessionId SessionInfo)
nameSessions cfg sessions = do
    peers <- readIORef (cfgSessionPeers cfg)
    cl <- readIORef (cfgContacts cfg)
    let named sid si = maybe si (\fpb -> si { siPeerName = contactShownName cl (Fingerprint fpb) })
            (Map.lookup sid peers)
    pure (Map.mapWithKey named sessions)

-- | Cut a shown name to @width@ columns (names are ASCII).  Where it ends in
-- a short fingerprint the name is cut first, down to three characters, so
-- that two contacts of one name stay apart.
clipShownName :: Int -> String -> String
clipShownName width shown
    | length shown <= width = shown
    | (' ' : hex) <- suffix, length hex == 8, all isHexDigit hex =
        mark ++ take keep name ++ take (room - keep) suffix
    | otherwise = take width shown
  where
    (mark, rest) = maybe ("", shown) ((,) unverifiedMark) (stripPrefix unverifiedMark shown)
    (name, suffix) = splitAt (length rest - 9) rest
    room = max 0 (width - length mark)
    keep = min room (max 3 (room - 9))

-- | A name somebody else chose (L22-22): printable ASCII, at most @n@
-- characters, always quoted; nothing in it can close the quotes or draw a
-- button.
quotedName :: Int -> String -> String
quotedName n name = "\"" ++ map plain (take n (filter (\ch -> ch >= ' ' && ch <= '~') name)) ++ "\""
  where
    plain '"' = '\''
    plain '[' = '('
    plain ']' = ')'
    plain ch = ch
