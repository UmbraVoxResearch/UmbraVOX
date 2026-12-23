-- SPDX-License-Identifier: Apache-2.0
-- | Shared session and domain types — independent of any TUI layer.
module UmbraVox.App.Types
    ( ContactStatus(..)
    , statusTag
    , SessionInfo(..)
    , SessionCrypto(..)
    , BridgeState(..)
    , HistoryEntry(..)
    , Author(..)
    , DeliveryState(..)
    , ownEntry
    , peerEntry
    , systemEntry
    , noteEntry
    , importedEntry
    , restoredEntry
    , entryPrefix
    , entryIndent
    , historyEntryLine
    , historyLines
    , exportLine
    ) where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar)
import Data.IORef (IORef, readIORef)
import UmbraVox.Chat.OutboundQueue (OutboundQueue)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Network.ProviderCatalog (TransportProviderId)
import UmbraVox.Network.TransportClass (AnyTransport)
import UmbraVox.TUI.Text (printable)

data ContactStatus = Online | Offline | Local | Group | LAN | Bridge
    deriving stock (Eq)

statusTag :: ContactStatus -> String
statusTag Online  = " \x25CF"   -- ● filled circle
statusTag Offline = " \x25CB"   -- ○ empty circle
statusTag Local   = " \x1F512"  -- 🔒 lock
statusTag Group   = " \x1F465"  -- 👥 people
statusTag LAN     = " \x1F5A7"  -- 🖧 network
statusTag Bridge  = " \x21C4"   -- ⇄ bridge arrows

-- | Crypto backend for a session: either the local double-ratchet or
-- an external bridge plugin.
data SessionCrypto
    = RatchetCrypto (IORef ChatSession)
    | BridgeCrypto BridgeState

data BridgeState = BridgeState
    { bsProviderId :: TransportProviderId
    , bsRemoteId   :: String
    }

data SessionInfo = SessionInfo
    { siTransport :: Maybe AnyTransport, siCrypto :: SessionCrypto
    , siSessionLock :: MVar ()
    , siRecvTid :: Maybe ThreadId, siPeerName :: String
    , siHistory :: IORef [HistoryEntry], siStatus :: IORef ContactStatus
    , siOutboundQueue :: OutboundQueue }

-- | Who wrote a history entry.  'Note' is a line of the program's own
-- (connection lost, imported text).
data Author = ByOwn | ByPeer | BySystem | ByNote | ByImport
    deriving stock (Eq, Show)

-- | Where an own message is on its way (L22-09); not set yet.
data DeliveryState = Waiting | NotSent | Sent | Delivered | DeliveryUnknown
    deriving stock (Eq, Show)

-- | One entry of a conversation, newest first in 'siHistory'.
data HistoryEntry = HistoryEntry
    { heTime   :: Maybe String
    , heAuthor :: Author
    , heName   :: String  -- ^ "You", "Peer" or the stored sender's name
    , heText   :: String
    , heState  :: Maybe DeliveryState
    } deriving stock (Eq, Show)

ownEntry, peerEntry, systemEntry :: String -> String -> HistoryEntry
ownEntry now text = HistoryEntry (Just now) ByOwn "You" text Nothing
peerEntry now text = HistoryEntry (Just now) ByPeer "Peer" text Nothing
systemEntry now text = HistoryEntry (Just now) BySystem "system" text Nothing

noteEntry :: String -> HistoryEntry
noteEntry text = HistoryEntry Nothing ByNote "" (dropWhile (== ' ') text) Nothing

-- | A line of an imported file: foreign text, marked so.
importedEntry :: String -> HistoryEntry
importedEntry text = HistoryEntry Nothing ByImport "" text Nothing

-- | A message read back from the database (development build): the stored
-- sender and text, without a time.
restoredEntry :: String -> String -> HistoryEntry
restoredEntry sender text =
    HistoryEntry Nothing (if sender == "You" then ByOwn else ByPeer) sender text Nothing

-- | What stands before the text.  It is never read as markup.  A line of
-- the program's own starts with 'noteMark'; a message starts with its time
-- or sender, and no other row of a message starts in column 0, so no text
-- of a peer can look like one.
entryPrefix :: HistoryEntry -> String
entryPrefix e = case heAuthor e of
    BySystem -> noteMark ++ time ++ "[" ++ heName e ++ "] "
    ByNote -> noteMark
    ByImport -> "(imported) "
    _ | null (heName e) -> ""  -- a bare line (tests)
      | otherwise -> time ++ dropWhile (`elem` ("* " :: String)) (heName e) ++ ": "
  where
    time = maybe "" (\t -> "[" ++ t ++ "] ") (heTime e)

noteMark :: String
noteMark = "*** "

-- | What starts the further rows of an entry.
entryIndent :: HistoryEntry -> String
entryIndent e
    | heAuthor e `elem` [ByNote, BySystem] = noteMark
    | otherwise = "  "

-- | The entry as one line of text (export, tests).
historyEntryLine :: HistoryEntry -> String
historyEntryLine e = entryPrefix e ++ heText e

historyLines :: SessionInfo -> IO [String]
historyLines si = map exportLine <$> readIORef (siHistory si)

-- | The entry as it is written to an export file, without the delivery
-- state: further lines of a text are indented and other control characters
-- are replaced, so that no text can start a line of its own.
exportLine :: HistoryEntry -> String
exportLine e = concatMap safe (historyEntryLine e)
  where
    safe '\n' = "\n  "
    safe '\t' = "\t"
    safe c
        | c == '\x2028' || c == '\x2029' = "\xFFFD"
        | otherwise = [printable c]
