-- SPDX-License-Identifier: Apache-2.0
-- | One draft per conversation.  A message never goes to a person other
-- than the one it was written for: the selection follows the conversation,
-- not its position in the list, and the text on the screen belongs to the
-- conversation shown.  Drafts are kept in memory only and are never logged.
--
-- This is the one module that writes 'asSelected' (suite composer checks
-- it).  A background thread only leaves an 'announceSession'.
module UmbraVox.TUI.Draft
    ( syncComposer, selectRow, selectSession, moveSelection, dropDrafts
    , touched, askedNow, announceSession
    , sameConversation, notePrompt, promptStillHere
    ) where

import Control.Monad (filterM, forM_)
import Data.IORef (atomicModifyIORef', readIORef, writeIORef, modifyIORef')
import Data.List (findIndex)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)

import UmbraVox.Chat.Contacts (lookupContact)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.TUI.Types

-- | What one resolution of the selection sees.
data View = View
    { vwRows    :: [(SessionId, SessionInfo)]
    , vwKey     :: SessionId -> ConvKey
    , vwContact :: ConvKey -> Bool
    , vwLive    :: [SessionId]  -- ^ the sessions that are not offline
    }

-- | Bring the selection and the composer in line with the session list, and
-- return the selected row.  Callers take the recipient from this result and
-- from nowhere else.
syncComposer :: AppState -> IO (Maybe (SessionId, SessionInfo))
syncComposer st = do
    -- Taken before the rows are read: a session is in the list before it
    -- is announced.
    arrived <- atomicModifyIORef' (asArrivals st) (\a -> ([], a))
    view <- readView (asConfig st)
    takeUp st view arrived
    sel <- readIORef (asSelected st)
    readIORef (asComposer st) >>= revoke st view
    cs <- readIORef (asComposer st)
    let chosen = sel /= coIndex cs || isNothing (coShown cs)
    case target view cs sel of
        Just i -> do
            let row@(sid, _) = vwRows view !! i
                newest = maximum (map fst (vwRows view))
            showRow st view (if chosen then cs { coSeen = Just newest } else cs) sid
            writeIORef (asSelected st) i
            pure (Just row)
        Nothing -> do
            leaveRow st cs
            pure Nothing

-- | Select a new session only when the user asked for it and has done
-- nothing since (no key, no other row, no draft on the screen, no dialog),
-- or when no conversation was ever shown.  Anything else leaves the
-- selection and the focus alone; the row is simply there.
takeUp :: AppState -> View -> [(SessionId, Maybe Int)] -> IO ()
takeUp st view arrived = do
    cs <- readIORef (asComposer st)
    idle <- isNothing <$> readIORef (asDialogMode st)
    empty <- null <$> readIORef (asInputBuf st)
    let here = [ (i, t) | (sid, t) <- arrived, Just i <- [findIndex ((== sid) . fst) (vwRows view)] ]
        asked = [ i | (i, Just t) <- here, t == coActivity cs, idle, empty ]
        first = [ i | (i, _) <- here, isNothing (coShown cs), not (coGone cs) ]
    case (reverse asked, reverse first) of
        (i : _, _) -> do
            choose i
            writeIORef (asFocus st) ChatPane
            writeIORef (asChatScroll st) 0
        ([], i : _) -> choose i
        _ -> pure ()
  where
    choose i = do
        writeIORef (asSelected st) i
        modifyIORef' (asComposer st) (\c -> c { coIndex = -1 })

-- | A session made off the UI thread.  @asked@ is the ticket of the
-- connect the user started ('askedNow'), else 'Nothing'.
announceSession :: AppState -> Maybe Int -> SessionId -> IO ()
announceSession st asked sid =
    atomicModifyIORef' (asArrivals st) (\a -> (a ++ [(sid, asked)], ()))

-- | The user pressed a key or chose a row (UI thread).
touched :: AppState -> IO ()
touched st = modifyIORef' (asComposer st) (\cs -> cs { coActivity = coActivity cs + 1 })

-- | The ticket of a connect the user starts now (UI thread).
askedNow :: AppState -> IO (Maybe Int)
askedNow st = do
    touched st
    Just . coActivity <$> readIORef (asComposer st)

readView :: AppConfig -> IO View
readView cfg = do
    rows <- Map.toList <$> readIORef (cfgSessions cfg)
    peers <- readIORef (cfgSessionPeers cfg)
    contacts <- readIORef (cfgContacts cfg)
    live <- filterM (fmap (/= Offline) . readIORef . siStatus . snd) rows
    let key sid = maybe (ConvRow sid) ConvPeer (Map.lookup sid peers)
        isContact (ConvPeer fp) = isJust (lookupContact (Fingerprint fp) contacts)
        isContact (ConvRow _) = False
    pure (View rows key isContact (map fst live))

-- | The row to select: the user's choice when 'asSelected' moved, else the
-- row of the conversation shown, wherever it is now.
target :: View -> ComposerState -> Int -> Maybe Int
target view cs sel
    | null rows || sel < 0 = Nothing
    | sel /= coIndex cs = Just atSel
    | coGone cs = Nothing
    | Just (sid, key) <- coShown cs = follow sid key
    | otherwise = Just atSel
  where
    rows = vwRows view
    atSel = max 0 (min (length rows - 1) sel)
    follow sid key = case findIndex ((== sid) . fst) rows of
        Just i -> Just (fromMaybe i (successor sid key))
        -- A reconnect: the same peer under a new session id.
        Nothing -> case key of
            ConvPeer _ -> findIndex ((== key) . vwKey view . fst) rows
            ConvRow _ -> Nothing
    -- The shown row is offline and the same pinned fingerprint has a
    -- session made since the row was chosen: the same recipient, so the
    -- selection moves there.  Never by name or address.
    successor sid key@(ConvPeer _)
        | sid `notElem` vwLive view =
            listToMaybe (reverse
                [ i | (i, (s, _)) <- zip [0 ..] rows, Just s > coSeen cs
                    , s `elem` vwLive view, vwKey view s == key ])
    successor _ _ = Nothing

-- | A removed or blocked contact's draft is dropped.
revoke :: AppState -> View -> ComposerState -> IO ()
revoke st view cs = do
    let gone key was = was && not (vwContact view key)
        kept = Map.filterWithKey (\k d -> not (gone k (drContact d))) (coDrafts cs)
        shownGone = maybe False (\(_, k) -> gone k (coContact cs)) (coShown cs)
    if shownGone
        then do
            load st Nothing
            writeIORef (asComposer st) cs { coDrafts = kept, coContact = False
                                          , coShown = fmap (\(sid, _) -> (sid, ConvRow sid)) (coShown cs) }
        else writeIORef (asComposer st) cs { coDrafts = kept }

-- | Put the draft of @sid@'s conversation on the screen.
showRow :: AppState -> View -> ComposerState -> SessionId -> IO ()
showRow st view cs sid = do
    let key = vwKey view sid
    drafts <- case coShown cs of
        -- The same conversation; its key may have become known.
        Just (old, oldKey) | old == sid || oldKey == key -> pure (Map.delete oldKey (coDrafts cs))
        Just (_, oldKey) -> do
            stashed <- stash st (coContact cs) oldKey (coDrafts cs)
            load st (Map.lookup key stashed)
            pure stashed
        Nothing -> do
            mapM_ (load st . Just) (Map.lookup key (coDrafts cs))
            pure (coDrafts cs)
    let i = maybe 0 id (findIndex ((== sid) . fst) (vwRows view))
    writeIORef (asComposer st) cs
        { coIndex = i, coShown = Just (sid, key), coContact = vwContact view key
        , coGone = False, coDrafts = Map.delete key drafts }

-- | No row can be selected: keep the draft for its conversation and, if one
-- was shown, select nothing until the user chooses.
leaveRow :: AppState -> ComposerState -> IO ()
leaveRow st cs = case coShown cs of
    Nothing
        | coGone cs -> writeIORef (asSelected st) (-1)
        | otherwise -> pure ()
    Just (_, key) -> do
        drafts <- stash st (coContact cs) key (coDrafts cs)
        load st Nothing
        writeIORef (asSelected st) (-1)
        writeIORef (asComposer st) cs
            { coIndex = -1, coShown = Nothing, coContact = False, coGone = True, coDrafts = drafts }

stash :: AppState -> Bool -> ConvKey -> Map.Map ConvKey Draft -> IO (Map.Map ConvKey Draft)
stash st contact key drafts = do
    d <- Draft <$> readIORef (asInputBuf st) <*> readIORef (asInputCursor st)
        <*> readIORef (asInputScroll st) <*> readIORef (asSelectionStart st) <*> pure contact
    pure (if null (drText d) then Map.delete key drafts else Map.insert key d drafts)

load :: AppState -> Maybe Draft -> IO ()
load st draft = do
    writeIORef (asInputBuf st) (maybe "" drText draft)
    writeIORef (asInputCursor st) (maybe 0 drCursor draft)
    writeIORef (asInputScroll st) (maybe 0 drScroll draft)
    writeIORef (asSelectionStart st) (draft >>= drSelection)

-- | Select the row at @i@, as the user's choice.
selectRow :: AppState -> Int -> IO ()
selectRow st i = do
    touched st
    writeIORef (asSelected st) i
    modifyIORef' (asComposer st) (\cs -> cs { coIndex = -1 })

-- | Select the row of @sid@, as the user's choice; nothing when it is gone.
selectSession :: AppState -> SessionId -> IO ()
selectSession st sid = do
    rows <- Map.keys <$> readIORef (cfgSessions (asConfig st))
    forM_ (findIndex (== sid) rows) $ \i -> do
        selectRow st i
        writeIORef (asChatScroll st) 0

-- | Move the selection with the keys.
moveSelection :: AppState -> (Int -> Int) -> IO ()
moveSelection st f = touched st >> modifyIORef' (asSelected st) f

-- | Forget every draft, with the one on the screen (lock, quit, reset).
dropDrafts :: AppState -> IO ()
dropDrafts st = do
    load st Nothing
    writeIORef (asEdit st) emptyEdit    -- the copy, and what was selected
    writeIORef (asSelected st) 0
    writeIORef (asArrivals st) []
    writeIORef (asComposer st) emptyComposer

shownKey :: AppState -> IO (Maybe ConvKey)
shownKey st = do
    _ <- syncComposer st
    fmap snd . coShown <$> readIORef (asComposer st)

changed :: AppState -> IO ()
changed st = writeIORef (asStatusMsg st) "The conversation changed: nothing was inserted"

-- | A guard for a prompt opened now: it runs the action only while the
-- same conversation is on the screen.
sameConversation :: AppState -> IO (IO () -> IO ())
sameConversation st = do
    opened <- shownKey st
    pure $ \act -> do
        now <- shownKey st
        if now == opened then act else changed st

-- | An insert dialog is opened for the conversation shown.
notePrompt :: AppState -> IO ()
notePrompt st = do
    key <- shownKey st
    modifyIORef' (asComposer st) (\cs -> cs { coPromptFor = Just key })

promptStillHere :: AppState -> IO () -> IO ()
promptStillHere st act = do
    now <- shownKey st
    opened <- coPromptFor <$> readIORef (asComposer st)
    if maybe True (== now) opened then act else changed st
