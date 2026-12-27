-- SPDX-License-Identifier: Apache-2.0
-- | What the covered screen does with a key and with time (D25-07, D25-17,
-- D25-18, D25-19).  Pure: the caller gives the monotonic time in seconds and does
-- what is asked.  Nothing here reads the terminal or the client.
module UmbraVox.App.Cover
    ( Phase(..)
    , WayOn(..)
    , Cover(..)
    , Key(..)
    , Act(..)
    , Asking(..)
    , deleteDue
    , Timer(..)
    , armTimer
    , timedOut
    , newCover
    , lockedCover
    , quietFrom
    , step
    , eraseDue
    , hintShown
    ) where

import Data.Maybe (isNothing)

-- | Covered: everything runs behind it.  Locked: the full lock was done.
data Phase = Covered | Locked
    deriving stock (Eq, Show)

-- | The way past the cover: the passphrase, or (without a saved identity)
-- erasing everything and quitting.
data WayOn = Passphrase | EraseAndQuit
    deriving stock (Eq, Show)

data Cover = Cover
    { cvPhase :: Phase
    , cvWayOn :: WayOn
    , cvPrompt :: Bool             -- ^ the passphrase field is open
    , cvNote :: String             -- ^ what the field says
    , cvHintUntil :: Double
    , cvFirstC :: Maybe Double     -- ^ when the first C of two was pressed
    , cvEraseAt :: Maybe Double    -- ^ both pressed: erase then, unless any input
    , cvQuietUntil :: Double       -- ^ input is ignored until then
    , cvTimer :: Maybe Timer       -- ^ erase by itself after a time
    , cvAsk :: Asking              -- ^ deleting, on the locked screen
    , cvFree :: Bool               -- ^ deleting asks no passphrase
    , cvDeleteAt :: Maybe Double   -- ^ without one: delete then, unless any input
    } deriving stock (Eq, Show)

-- | How far the question about deleting everything is (D25-08): not asked,
-- the warning with y\/N, or the passphrase field after a yes.
data Asking = NotAsked | Warned | Confirming
    deriving stock (Eq, Show)

-- | When the cover was drawn up, by the monotonic and by the wall clock
-- (seconds), and how long it may stay.
data Timer = Timer { tmMono :: Double, tmWall :: Double, tmLimit :: Double }
    deriving stock (Eq, Show)

-- | A key as the cover sees it.  'KOther' is any other key; 'KNoise' is
-- input that is no key press (mouse motion, a terminal's reply, a lost
-- paste): it only cancels.
data Key = KEnter | KEsc | KChar Char | KQuit | KClick | KPaste | KOther | KNoise
    deriving stock (Eq, Show)

-- | What the caller does: nothing, quit, check the passphrase, give the
-- event to the field, or close the field and wipe it.  Deleting without the
-- passphrase is 'deleteDue'.
data Act = Idle | Quit | Submit | Edit | CloseField
    deriving stock (Eq, Show)

-- | The seconds for the second C, without input after it, the hint and the
-- quiet after the full lock.
pairWindow, settle, hintTime, quietTime :: Double
pairWindow = 2
settle = 0.7
hintTime = 5
quietTime = 1

newCover :: WayOn -> Cover
newCover way = Cover Covered way False "" 0 Nothing Nothing 0 Nothing NotAsked False Nothing

-- | The screen after the full lock.
lockedCover :: Cover
lockedCover = (newCover Passphrase) { cvPhase = Locked }

-- | Ignore input for a while from @now@.
quietFrom :: Double -> Cover -> Cover
quietFrom now c = c { cvQuietUntil = now + quietTime }

-- | Arm the erase by itself after @minutes@ (D25-19), from the time of
-- covering.  Keys and wrong passphrases do not move it.
armTimer :: Double -> Double -> Maybe Int -> Cover -> Cover
armTimer mono wall minutes c = c { cvTimer = fmap (Timer mono wall . (* 60) . fromIntegral) minutes }

-- | Whether the time is up, by whichever clock says more has passed (the
-- monotonic one stops while the computer sleeps).  Never without a
-- passphrase: that cover ends the program only on C C.
timedOut :: Double -> Double -> Cover -> Bool
timedOut mono wall c = cvPhase c == Covered && cvWayOn c == Passphrase && maybe False due (cvTimer c)
  where
    due t = max (mono - tmMono t) (wall - tmWall t) >= tmLimit t

-- | One key at @now@.  @waiting@: the wait after wrong passphrases runs.
step :: Double -> Bool -> Key -> Cover -> (Cover, Act)
step now waiting key c
    | now < cvQuietUntil c = (c, Idle)
    | cvPrompt c = fieldStep waiting key c
    | cvAsk c == Warned = (askStep now key c { cvDeleteAt = Nothing } c, quitting)
    | otherwise = closedStep now key c { cvEraseAt = Nothing, cvFirstC = Nothing } c
  where
    quitting = if key == KQuit then Quit else Idle

fieldStep :: Bool -> Key -> Cover -> (Cover, Act)
fieldStep waiting key c = case key of
    KEsc -> (c { cvPrompt = False, cvNote = "", cvAsk = NotAsked }, CloseField)
    KQuit -> (c, Quit)
    _ | waiting -> (c, Idle)
    KEnter -> (c, Submit)
    _ -> (c, Edit)

-- | @cleared@ is the cover with a started erase forgotten, @c@ as it was.
closedStep :: Double -> Key -> Cover -> Cover -> (Cover, Act)
closedStep now key cleared c = case key of
    KChar l | l `elem` ['c', 'C'], cvPhase c == Covered -> (eraseKey now cleared c, Idle)
    KNoise -> (cleared, Idle)
    KPaste -> (cleared, Idle)
    KQuit -> (cleared, Quit)
    _ -> (shownStep key cleared { cvHintUntil = now + hintTime }, Idle)

-- | A key that shows the hint, and what it opens: Enter the passphrase
-- field, D on the locked screen the question about deleting.
shownStep :: Key -> Cover -> Cover
shownStep key hinted = case key of
    KEnter | cvWayOn hinted == Passphrase -> hinted { cvPrompt = True, cvNote = "" }
    KChar l | l `elem` ['d', 'D'], cvPhase hinted == Locked -> hinted { cvAsk = Warned }
    _ -> hinted

-- | The warning: only y goes on, everything else that is input says no.
-- Without the passphrase the delete then waits as C C does, so that keys
-- which arrive in a row do not delete.  @cleared@ is @c@ with that wait
-- forgotten.
askStep :: Double -> Key -> Cover -> Cover -> Cover
askStep now key cleared c = case key of
    KChar l | l `elem` ['y', 'Y'], waiting -> yes
    KNoise | waiting -> c
    KClick | waiting -> c
    _ -> cleared { cvAsk = NotAsked }
  where
    -- No delete is timed yet.
    waiting = isNothing (cvDeleteAt c)
    yes | cvFree c = c { cvDeleteAt = Just (now + settle) }
        | otherwise = cleared { cvAsk = Confirming, cvPrompt = True, cvNote = "" }

-- | Whether the delete without the passphrase is due.
deleteDue :: Double -> Cover -> Bool
deleteDue now c = cvPhase c == Locked && maybe False (now >=) (cvDeleteAt c)

-- | A C: the second one within 'pairWindow' starts the wait before erasing;
-- a third one cancels like any other input.
eraseKey :: Double -> Cover -> Cover -> Cover
eraseKey now cleared c = shown $ case (cvEraseAt c, cvFirstC c) of
    (Just _, _) -> cleared
    (Nothing, Just first) | now - first <= pairWindow -> cleared { cvEraseAt = Just (now + settle) }
    _ -> cleared { cvFirstC = Just now }
  where
    shown x = x { cvHintUntil = now + hintTime }

-- | Whether the full lock is due.
eraseDue :: Double -> Cover -> Bool
eraseDue now c = cvPhase c == Covered && maybe False (now >=) (cvEraseAt c)

hintShown :: Double -> Cover -> Bool
hintShown now c = now < cvHintUntil c
