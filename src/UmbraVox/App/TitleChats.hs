-- SPDX-License-Identifier: Apache-2.0
-- | The sign of a new message, in the window title and beside the chat, for
-- the conversations of the client.
module UmbraVox.App.TitleChats
    ( noteArrival
    , noteChatRead
    , setTitleWanted
    , unreadChats
    , titleOutput
    , titleRestoreOutput
    ) where

import Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import UmbraVox.App.Config (AppConfig(..), SessionId)
import UmbraVox.App.TitleSign

chatKey :: AppConfig -> SessionId -> IO ChatKey
chatKey cfg sid = maybe (Left sid) Right . Map.lookup sid <$> readIORef (cfgSessionPeers cfg)

change :: AppConfig -> (TitleState -> TitleState) -> IO ()
change cfg f = atomicModifyIORef' (cfgTitle cfg) (\t -> (f t, ()))

-- | A message arrived; a waiting request gives no sign.
noteArrival :: AppConfig -> SessionId -> IO ()
noteArrival cfg sid = do
    request <- Map.member sid <$> readIORef (cfgRequests cfg)
    key <- chatKey cfg sid
    if request then pure () else change cfg (arrivedIn key)

noteChatRead :: AppConfig -> SessionId -> IO ()
noteChatRead cfg sid = chatKey cfg sid >>= change cfg . readChat

setTitleWanted :: AppConfig -> Bool -> IO ()
setTitleWanted cfg wanted = change cfg (\t -> t { tsWanted = wanted })

-- | Those of the chats that hold a message not read yet, whether the title
-- shows it or not.
unreadChats :: AppConfig -> [SessionId] -> IO [SessionId]
unreadChats cfg sids = do
    unread <- tsUnread <$> readIORef (cfgTitle cfg)
    keys <- mapM (chatKey cfg) sids
    pure [ sid | (sid, key) <- zip sids keys, key `Set.member` unread ]

-- | What to write now; only the thread that draws the screen calls this.
titleOutput :: AppConfig -> Bool -> IO String
titleOutput cfg hidden = do
    sessions <- readIORef (cfgSessions cfg)
    live <- mapM (chatKey cfg) (Map.keys sessions)
    atomicModifyIORef' (cfgTitle cfg) (titleStep hidden . onlyChats live)

-- | What takes the sign out on the way out of the program.
titleRestoreOutput :: AppConfig -> IO String
titleRestoreOutput cfg = atomicModifyIORef' (cfgTitle cfg)
    (\t -> (t { tsShown = False }, if tsShown t then signOff else ""))
