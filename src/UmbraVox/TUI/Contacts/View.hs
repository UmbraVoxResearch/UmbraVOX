-- SPDX-License-Identifier: Apache-2.0
-- | What the contact screens share (A7 part 2).  Every screen is a 'Modal':
-- a fixed title, body lines and one action list for keys and mouse.  Stored
-- or received text goes into a body only, through 'safeText'.
module UmbraVox.TUI.Contacts.View
    ( showModal
    , leaveModal
    , plainModal, joinValue
    , safeText
    , claimedName
    , nameGoesRows
    , nameAfterAccept
    , paged
    , pageButtons
    , closeSessionsOf
    , setStatus
    ) where

import Data.Char (isSpace)
import Data.List (findIndex, isPrefixOf, tails)
import Control.Exception (SomeException, catch)
import Control.Monad (forM_)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.App.SessionTrust (quotedName)
import UmbraVox.Identity.Pin (Fingerprint(..), sanitizeDisplayName)
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.TUI.IdentityWarning (openPendingWarning)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types

showModal :: AppState -> Modal -> IO ()
showModal st m = do
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) (Just (DlgModal m))

-- | Close the screen before an action runs; a waiting identity warning
-- opens then.
leaveModal :: AppState -> IO ()
leaveModal st = do
    writeIORef (asDialogMode st) Nothing
    openPendingWarning st

-- | A screen with nothing selected.  @view@ tells screens apart.
plainModal :: String -> String -> [String] -> [(String, IO ())] -> Modal
plainModal view title body actions = Modal
    { mdId = view, mdTitle = title, mdBody = body, mdActions = actions
    , mdSelected = Nothing, mdClose = pure (), mdEdit = Nothing, mdJoined = [], mdRows = [] }

-- | Say that the body rows showing @rows@ are one value, to be copied with
-- @sep@ between them.
joinValue :: String -> [String] -> Modal -> Modal
joinValue sep rows m = case findIndex (rows `isPrefixOf`) (tails (map (dropWhile isSpace) (mdBody m))) of
    Just at -> m { mdJoined = mdJoined m ++ [ (at + i, sep) | i <- [1 .. length rows - 1] ] }
    Nothing -> m

-- | Text another party wrote, safe in a body line: printable ASCII, at most
-- @n@ characters, and no square brackets, which would draw a button.
safeText :: Int -> String -> String
safeText n = take n . map plain . filter (\ch -> ch >= ' ' && ch <= '~')
  where
    plain '[' = '('
    plain ']' = ')'
    plain ch = ch

-- | A name somebody else chose, always quoted.
claimedName :: Int -> Maybe String -> String
claimedName n = maybe "(no name)" (quotedName n)

-- | What the send screens say of our name (L22-22): the one that goes.
nameGoesRows :: String -> [String]
nameGoesRows own = case sanitizeDisplayName own of
    Nothing -> ["No name goes with this request (none set)."]
    Just n
        | length (line n) <= 70 -> [line n]
        | otherwise -> ["Your name goes with this request:", "  " ++ quotedName 64 n]
  where
    line n = "Your name " ++ quotedName 64 n ++ " goes with this request."

nameAfterAccept :: String
nameAfterAccept = "Your name is sent only if they accept."

-- | The entries of page @page@ (from 0), numbered over the whole list, with
-- the page actually shown (a shorter list clamps it).
paged :: Int -> Int -> [a] -> (Int, [(Int, a)])
paged size page entries = (page', take size (drop (page' * size) (zip [1 ..] entries)))
  where
    page' = max 0 (min page ((length entries - 1) `div` size))

-- | Previous and Next, where there is such a page.
pageButtons :: Int -> Int -> Int -> (Int -> IO ()) -> [(String, IO ())]
pageButtons size page total go =
    [ ("Previous", go (page - 1)) | page > 0 ]
    ++ [ ("Next", go (page + 1)) | (page + 1) * size < total ]

-- | Close every live session with the identity @fp@.
closeSessionsOf :: AppState -> Fingerprint -> IO ()
closeSessionsOf st (Fingerprint fp) = do
    peers <- readIORef (cfgSessionPeers (asConfig st))
    sessions <- readIORef (cfgSessions (asConfig st))
    forM_ [ t | (sid, peer) <- Map.toList peers, peer == fp
              , Just si <- [Map.lookup sid sessions], Just t <- [siTransport si] ] $ \t ->
        anyClose t `catch` \(_ :: SomeException) -> pure ()

setStatus :: AppState -> String -> IO ()
setStatus st m = applyRuntimeEvents st [EventSetStatus m]
