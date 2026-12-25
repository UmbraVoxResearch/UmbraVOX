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
    , exportLine
    , deliveryWord
    , Delivery(..)
    , Tracker(..)
    , newTracker
    , historyEntryLine
    , historyLines
    , addHistory
    ) where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar, newMVar)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word64)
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
    , siOutboundQueue :: OutboundQueue
    , siDelivery :: Tracker }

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
    , heSeq    :: Maybe Int  -- ^ own messages being tracked
    } deriving stock (Eq, Show)

ownEntry, peerEntry, systemEntry :: String -> String -> HistoryEntry
ownEntry now text = HistoryEntry (Just now) ByOwn "You" text Nothing Nothing
peerEntry now text = HistoryEntry (Just now) ByPeer "Peer" text Nothing Nothing
systemEntry now text = HistoryEntry (Just now) BySystem "system" text Nothing Nothing

noteEntry :: String -> HistoryEntry
noteEntry text = HistoryEntry Nothing ByNote "" (dropWhile (== ' ') text) Nothing Nothing

-- | A line of an imported file: foreign text, marked so.
importedEntry :: String -> HistoryEntry
importedEntry text = HistoryEntry Nothing ByImport "" text Nothing Nothing

-- | A message read back from the database (development build): the stored
-- sender and text, without a time.
restoredEntry :: String -> String -> HistoryEntry
restoredEntry sender text =
    HistoryEntry Nothing (if sender == "You" then ByOwn else ByPeer) sender text Nothing Nothing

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
      | otherwise -> time ++ dropWhile (`elem` ("* " :: String)) (heName e) ++ state ++ ": "
  where
    time = maybe "" (\t -> "[" ++ t ++ "] ") (heTime e)
    state = maybe "" (\s -> " (" ++ deliveryWord s ++ ")") (heState e)

noteMark :: String
noteMark = "*** "

-- | What starts the further rows of an entry.
entryIndent :: HistoryEntry -> String
entryIndent e
    | heAuthor e `elem` [ByNote, BySystem] = noteMark
    | otherwise = "  "

deliveryWord :: DeliveryState -> String
deliveryWord s = case s of
    Waiting -> "waiting"
    NotSent -> "not sent"
    Sent -> "sent"
    Delivered -> "delivered"
    DeliveryUnknown -> "delivery unknown"

-- | The entry as one line of text.
historyEntryLine :: HistoryEntry -> String
historyEntryLine e = entryPrefix e ++ heText e

historyLines :: SessionInfo -> IO [String]
historyLines si = map exportLine <$> readIORef (siHistory si)

-- | What a session keeps for delivery acknowledgements (L22-09), in memory
-- only.  Operations: 'UmbraVox.App.Delivery'.
data Delivery = Delivery
    { dvNext    :: Int                   -- ^ next own message number
    , dvWaiting :: [(ByteString, Int)]   -- ^ id and number, newest first
    , dvHolding :: Bool                  -- ^ a request not accepted yet
    , dvHeld    :: [ByteString]          -- ^ ids held until Accept
    , dvAcks    :: [ByteString]          -- ^ ids to acknowledge, oldest first
    , dvSending :: Bool                  -- ^ a sender thread runs
    , dvEnded   :: Bool                  -- ^ the session is over
    , dvUnheard :: Maybe Word64          -- ^ monotonic time of the oldest own text
                                         -- sent since a frame last arrived (L22-23)
    }

data Tracker = Tracker
    { trState :: IORef Delivery
    , trWrite :: MVar ()  -- ^ held while a frame is encrypted and written
    }

-- | @True@ for a request: nothing is acknowledged before Accept.
newTracker :: Bool -> IO Tracker
newTracker holding = Tracker <$> newIORef (Delivery 0 [] holding [] [] False False Nothing) <*> newMVar ()

-- | The entry as it is written to an export file, without the delivery
-- state: further lines of a text are indented and other control characters
-- are replaced, so that no text can start a line of its own.
exportLine :: HistoryEntry -> String
exportLine e = concatMap safe (historyEntryLine e { heState = Nothing })
  where
    safe '\n' = "\n  "
    safe '\t' = "\t"
    safe c
        | c == '\x2028' || c == '\x2029' = "\xFFFD"
        | otherwise = [printable c]

-- | Put entries, newest first, on top of a history in one step: several
-- threads write it, and entries are also updated in place.
addHistory :: IORef [HistoryEntry] -> [HistoryEntry] -> IO ()
addHistory hist new = atomicModifyIORef' hist (\es -> (new ++ es, ()))
