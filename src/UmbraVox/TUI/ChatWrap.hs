-- SPDX-License-Identifier: Apache-2.0
-- | The conversation pane as rows: each history entry wrapped to the pane
-- width by display width, continuation rows indented by two.  Scrolling,
-- the scrollbar and the render token count these rows.  The rows of an
-- entry are kept and made again only when the entry or the width changes.
module UmbraVox.TUI.ChatWrap
    ( PaneCache
    , emptyPaneCache
    , PaneShape(..)
    , PaneView(..)
    , syncPane
    , wrapEntry
    , paneEntries
    , shownText
    , shownCells
    , entrySpan
    , linkAt
    ) where

import Data.Char (isSpace)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.List (dropWhileEnd)
import Data.Maybe (listToMaybe)
import UmbraVox.Edit.Links (Hyperlink(..), linksIn)
import UmbraVox.Edit.Pick (align)
import UmbraVox.App.Types (Author(..), HistoryEntry(..), entryIndent, entryPrefix)
import UmbraVox.TUI.RichText (RichChar(..), RichStyle(..), plainChars, richBody)
import UmbraVox.TUI.Text (displayWidth, printable)

type Row = [RichChar]

-- | The pane: its interior width, its height in rows, rich text on or off.
data PaneShape = PaneShape
    { psWidth  :: Int
    , psHeight :: Int
    , psRich   :: Bool
    }

data PaneView = PaneView
    { pvTotal  :: Int    -- ^ rows of the whole history
    , pvScroll :: Int    -- ^ rows below the last one shown
    , pvGen    :: Int    -- ^ changes whenever any row changes
    , pvText   :: Int    -- ^ columns for text (one less with a scrollbar)
    , pvBar    :: Bool
    , pvRows   :: [Row]  -- ^ the rows shown, top first
    }

-- | What the last view was made of.  Entries are oldest first.
data PaneCache = PaneCache
    { pcSid     :: Maybe Int
    , pcKey     :: (Int, Bool)        -- ^ text columns, rich
    , pcEntries :: [(HistoryEntry, [Row])]
    , pcGen     :: Int
    , pcScroll  :: Int
    , pcAnchor  :: (Int, Int)         -- ^ entry and row of the bottom row
    }

emptyPaneCache :: PaneCache
emptyPaneCache = PaneCache Nothing (0, False) [] 0 0 (0, 0)

-- | Markup longer than this is shown as written: matching it is quadratic,
-- and a message the program itself sends is never longer.
maxMarkup :: Int
maxMarkup = 4096

-- | The rows of one entry.  The prefix (time, sender) is never read as
-- markup, so a message cannot change it.
wrapEntry :: Bool -> Int -> HistoryEntry -> [Row]
wrapEntry rich width e = wrapRows (plainChars (entryIndent e)) width (entryChars rich e)

-- | An entry as shown, before wrapping.
entryChars :: Bool -> HistoryEntry -> Row
entryChars rich e = plainChars prefix ++ underlined
  where
    underlined = [ if linked c i then c { rcStyle = (rcStyle c) { rsUnderline = True } } else c
                 | (i, c) <- zip [0 ..] body ]
    links = entryLinks e
    -- A marked character knows its place in the text; a plain one is there.
    linked c i = any (\l -> let at = if marked then rcRawBefore c else i
                            in at >= lkFrom l && at < lkTo l) links
    prefix = map printable (entryPrefix e)
    text = map printable (heText e)
    marked = rich && heAuthor e `elem` [ByOwn, ByPeer] && null (drop maxMarkup text)
    body = if marked then richBody text else plainChars text

-- | Break at a space when the next word fits on a continuation row, else
-- where the row is full.
wrapRows :: Row -> Int -> Row -> [Row]
wrapRows indent width = go width
  where
    inner = max 1 (width - length indent)
    next rest = map (indent ++) (conts rest)
    conts rest = if null rest then [] else step rest
    step s = let (row, rest) = cut inner s in row : conts rest
    go w s = let (row, rest) = cut w s in row : next rest
    cut w s = case takeWidth w s of
        (fit, []) -> (fit, [])
        (fit, rest@(c : _))
            | blank c -> (trimEnd fit, dropWhile blank rest)
            | otherwise ->
                let (tailRev, headRev) = break blank (reverse fit)
                    word = reverse tailRev
                    kept = trimEnd (reverse headRev)
                    whole = word ++ takeWhile (not . blank) rest
                in if not (null kept) && null (snd (takeWidth inner whole))
                    then (kept, word ++ rest)
                    else (fit, rest)
    blank = isSpace . rcChar
    trimEnd = dropWhileEnd blank

-- | The characters that fit in @n@ columns, at least one.
takeWidth :: Int -> Row -> (Row, Row)
takeWidth n = go 0
  where
    go _ [] = ([], [])
    go used s@(c : cs)
        | used + w <= n || used == 0 = let (a, b) = go (used + w) cs in (c : a, b)
        | otherwise = ([], s)
      where
        w = displayWidth [rcChar c]

-- | Bring the cache up to date and give the view.  @history@ is newest
-- first.  A view scrolled up keeps its bottom row in place when entries
-- arrive or change, or the pane changes size; at the bottom it stays there.
syncPane :: IORef PaneCache -> IORef Int -> Int -> [HistoryEntry] -> PaneShape -> IO PaneView
syncPane cacheRef scrollRef sid history shape = do
    old <- readIORef cacheRef
    wanted <- readIORef scrollRef
    let height = psHeight shape
        rich = psRich shape
        wide = max 1 (psWidth shape - 1)
        bar = not (null (drop height (concatMap (wrapEntry rich wide) history)))
        columns = if bar then max 1 (wide - 1) else wide
        key = (columns, rich)
        sameRows = pcSid old == Just sid && pcKey old == key
        (entries, changed) = refresh (wrapEntry rich columns) (if sameRows then pcEntries old else []) (reverse history)
        counts = map (length . snd) entries
        total = sum counts
        moved
            | wanted <= 0 = 0
            | pcSid old == Just sid && not (null (pcEntries old)) =
                wanted + (total - 1 - rowOf counts (pcAnchor old)) - pcScroll old
            | otherwise = wanted
        scroll = max 0 (min (total - height) moved)
        gen = if changed || not sameRows then pcGen old + 1 else pcGen old
        rows = take height (drop (max 0 (total - height - scroll)) (concatMap snd entries))
    writeIORef cacheRef (PaneCache (Just sid) key entries gen scroll (anchorOf counts (total - 1 - scroll)))
    writeIORef scrollRef scroll
    pure (PaneView total scroll gen columns bar rows)

-- | The rows of each entry, reusing those of unchanged ones; whether any
-- entry differs from before.
refresh :: (HistoryEntry -> [Row]) -> [(HistoryEntry, [Row])] -> [HistoryEntry]
        -> ([(HistoryEntry, [Row])], Bool)
refresh make = go
  where
    go old [] = ([], not (null old))
    go (o@(e, _) : os) (n : ns)
        | e == n = let (r, c) = go os ns in (o : r, c)
        | otherwise = ((n, make n) : fst (go os ns), True)
    go [] (n : ns) = ((n, make n) : fst (go [] ns), True)

rowOf :: [Int] -> (Int, Int) -> Int
rowOf counts (i, k) = case splitAt (min i (length counts - 1)) counts of
    (before, here : _) -> sum before + max 0 (min k (here - 1))
    (before, []) -> sum before

anchorOf :: [Int] -> Int -> (Int, Int)
anchorOf counts row = go 0 (max 0 row) counts
  where
    go i r (c : cs@(_ : _)) | r >= c = go (i + 1) (r - c) cs
    go i r _ = (i, r)

-- | One entry as the screen shows it, its time and name first.
shownText :: PaneCache -> HistoryEntry -> String
shownText c = map rcChar . entryChars (snd (pcKey c))

-- | The entries of the pane, oldest first, each with its shown text.
paneEntries :: PaneCache -> [(HistoryEntry, String)]
paneEntries c = [ (e, shownText c e) | (e, _) <- pcEntries c ]

-- | For each of the @height@ rows shown: its entry, and for each character
-- its place in the entry's shown text.
shownCells :: PaneCache -> Int -> [(Int, [Maybe Int])]
shownCells c height = take height (drop (max 0 (total - height - pcScroll c)) cells)
  where
    total = sum (map (length . snd) (pcEntries c))
    cells = concat
        [ map ((,) i) (align doc (map (map rcChar) rows))
        | (i, ((_, rows), (_, doc))) <- zip [0 ..] (zip (pcEntries c) (paneEntries c)) ]

-- | The scroll position that shows entry @i@, from the current one.
entrySpan :: PaneCache -> Int -> Int -> Int
entrySpan c height i = case splitAt i (map (length . snd) (pcEntries c)) of
    (before, n : after) ->
        let total = sum before + n + sum after
            start = sum before
            top = total - height - pcScroll c
        in if start < top then total - height - start
           else if start + n > top + height then total - (start + n)
           else pcScroll c
    _ -> pcScroll c

-- | The links of a message.  A very long text is shown as written.
entryLinks :: HistoryEntry -> [Hyperlink]
entryLinks e
    | heAuthor e `elem` [ByOwn, ByPeer], null (drop maxMarkup text) = linksIn text
    | otherwise = []
  where text = map printable (heText e)

-- | The address under place @at@ of entry @i@'s shown text; with no place,
-- the entry's first.
linkAt :: PaneCache -> Int -> Maybe Int -> Maybe String
linkAt c i at = case drop i (paneEntries c) of
    (e, _) : _ -> case at of
        Nothing -> listToMaybe (map lkUrl (entryLinks e))
        Just off ->
            let rich = snd (pcKey c)
                prefix = length (entryPrefix e)
                marked = rich && null (drop maxMarkup (heText e))
                raw = case drop off (entryChars rich e) of
                    ch : _ | off >= prefix -> Just (if marked then rcRawBefore ch else off - prefix)
                    _ -> Nothing
            in raw >>= \r -> listToMaybe [ lkUrl l | l <- entryLinks e, r >= lkFrom l, r < lkTo l ]
    [] -> Nothing
