-- SPDX-License-Identifier: Apache-2.0
-- | The start dialogs without their drawing: the first start on one screen
-- (D25-64), the unlock of a later start and Change passphrase.  Nothing is written
-- here; 'update' takes one event and says whether the flow goes on.
module UmbraVox.App.StartFlow
    ( Flow(..)
    , Step(..)
    , Button(..)
    , Event(..)
    , Outcome(..)
    , View(..)
    , firstStart
    , firstStartNamed
    , Item(..)
    , items
    , startFieldRows
    , unlockStart
    , changeStart
    , flowButtons
    , update
    , wrongEntry
    , view
    , buttons
    , buttonLabel
    , isQuestion
    , chosenPassphrase
    , wipeFlow
    ) where

import qualified Data.ByteString.Char8 as C8
import Data.Char (toLower)

import UmbraVox.App.Backoff
import UmbraVox.App.DisplayName (checkDisplayName)
import UmbraVox.App.SecretField
import UmbraVox.Crypto.SecureBytes (toByteString, zeroAndFree)
import UmbraVox.Edit.Line
import qualified UmbraVox.Identity.Passphrase as Policy
import UmbraVox.ReviewMark (reviewNoticeLines)

data Step
    = StartScreen | ChoosePass | TypePass | WeakPass | ConfirmPass
    | ShowWords | TypeWords | UnlockStep
    deriving stock (Eq, Show)

data Button = BBack | BNext | BMake | BOwn | BShow | BNo | BYes | BUnlock | BQuit
    deriving stock (Eq, Show)

data Event
    = EType String          -- ^ typed text
    | EPaste String         -- ^ pasted text: into a field only
    | EBackspace | EDelete | ELeft | ERight | EHome | EEnd
    | ETab | EBackTab | EEnter | EEsc | EShow | EQuit
    | EPress Button         -- ^ a click
    | EFocus Int            -- ^ a click on a field of the start screen
    deriving stock (Eq, Show)

data Outcome = Going | Quit | Done
    deriving stock (Eq, Show)

data Flow = Flow
    { flStep :: Step
    , flFocus :: Int                 -- ^ index into 'buttons'
    , flName :: Line
    , flPass :: Secret               -- ^ typed (or the unlock entry)
    , flAgain :: Secret              -- ^ the confirmation
    , flWords :: Maybe Secret        -- ^ the generated passphrase
    , flOwn :: Bool                  -- ^ a typed passphrase is used
    , flShown :: Bool
    , flNote :: [String]
    , flMisses :: Misses
    , flChange :: Bool               -- ^ Change passphrase (D25-42)
    }

blank :: Step -> IO Flow
blank step = do
    pass <- emptySecret
    again <- emptySecret
    pure (at step Flow
        { flStep = step, flFocus = 0, flName = Line "" 0 Nothing, flPass = pass, flAgain = again
        , flWords = Nothing, flOwn = True, flShown = False, flNote = [], flMisses = noMisses
        , flChange = False })

firstStart, unlockStart :: IO Flow
firstStart = firstStartNamed ""
unlockStart = blank UnlockStep

-- | The first start with @name@ filled in and selected, so that typing in
-- the field replaces it; the cursor starts in the passphrase field.
firstStartNamed :: String -> IO Flow
firstStartNamed name = do
    flow <- blank StartScreen
    let anchor = if null name then Nothing else Just 0
    pure flow { flName = Line name (length name) anchor }

-- | What Tab walks: the fields of the start screen, then the buttons.
data Item = IName | IPass | IAgain | IButton Button
    deriving stock (Eq, Show)

items :: Flow -> [Item]
items flow = fields ++ map IButton (flowButtons flow)
  where
    fields
        | flStep flow /= StartScreen = []
        | flOwn flow = [IName, IPass, IAgain]
        | otherwise = [IName, IAgain]

-- | The choice of a new passphrase alone, for Change passphrase (D25-42):
-- it ends once the new one is confirmed.
changeStart :: IO Flow
changeStart = at ChoosePass . (\f -> f { flChange = True }) <$> blank ChoosePass

-- | The buttons of the step; a change has nothing before its first step.
flowButtons :: Flow -> [Button]
flowButtons flow
    | flChange flow && flStep flow == ChoosePass = [BMake, BOwn, BQuit]
    | flStep flow == StartScreen = [BShow, if flOwn flow then BMake else BOwn, BNext, BQuit]
    | otherwise = buttons (flStep flow)

buttons :: Step -> [Button]
buttons step = case step of
    StartScreen -> [BShow, BMake, BNext, BQuit]
    ChoosePass -> [BBack, BMake, BOwn, BQuit]
    TypePass -> [BBack, BShow, BNext, BQuit]
    WeakPass -> [BNo, BYes, BQuit]
    ConfirmPass -> [BBack, BShow, BNext, BQuit]
    ShowWords -> [BBack, BNext, BQuit]
    TypeWords -> [BBack, BShow, BNext, BQuit]
    UnlockStep -> [BShow, BUnlock, BQuit]

-- | The button chosen when a step opens.
primary :: Step -> Button
primary step = case step of
    ChoosePass -> BMake
    WeakPass -> BNo
    UnlockStep -> BUnlock
    _ -> BNext

buttonLabel :: Flow -> Button -> String
buttonLabel flow b = case b of
    BBack -> "Back"
    BNext -> if flStep flow == StartScreen then "Start" else "Next"
    BMake -> "Make one for me"
    BOwn -> "Type my own"
    BShow -> showLabel flow
    BNo -> "No"
    BYes -> "Yes, use it"
    BUnlock -> "Unlock"
    BQuit -> if flChange flow then "Cancel" else "Quit"

showLabel :: Flow -> String
showLabel flow
    | flStep flow == StartScreen && not (flOwn flow) = if flShown flow then "Hide words" else "Show words"
    | flShown flow = "Hide"
    | otherwise = "Show"

-- | Go to @step@: its button (or the passphrase field) chosen, nothing
-- shown, no note.
at :: Step -> Flow -> Flow
at step flow =
    let there = flow { flStep = step, flShown = False, flNote = [] }
        first
            | step == StartScreen = 1
            | otherwise = length (takeWhile (/= primary step) (flowButtons there))
    in there { flFocus = first }

-- | A confirmation is asked again whenever its step is entered.
fresh :: Flow -> IO Flow
fresh flow = do
    wipeSecret (flAgain flow)
    again <- emptySecret
    pure flow { flAgain = again }

clearPass :: Flow -> IO Flow
clearPass flow = do
    wipeSecret (flPass flow)
    pass <- emptySecret
    pure flow { flPass = pass }

wipeFlow :: Flow -> IO ()
wipeFlow flow = mapM_ wipeSecret (flPass flow : flAgain flow : maybe [] pure (flWords flow))

-- | The passphrase the flow ended with.
chosenPassphrase :: Flow -> Secret
chosenPassphrase flow
    | flOwn flow = flPass flow
    | otherwise = maybe (flPass flow) id (flWords flow)

-- | A wrong passphrase at the unlock: counted, the field cleared, the
-- remedy said.
wrongEntry :: Double -> Flow -> IO Flow
wrongEntry now flow = do
    cleared <- clearPass flow
    pure cleared
        { flMisses = missed now (flMisses flow)
        , flNote = [ "Wrong passphrase. Nothing was changed."
                   , "Check the keyboard layout and Caps Lock." ] }

-- | The item Tab is on.
focused :: Flow -> Item
focused flow = items flow !! flFocus flow

-- | The secret field typed into now.
field :: Flow -> Maybe (Flow -> Secret, Secret -> Flow -> Flow)
field flow
    | flStep flow == StartScreen = startField (focused flow)
    | flStep flow `elem` [TypePass, UnlockStep] = Just passField
    | flStep flow `elem` [ConfirmPass, TypeWords] = Just againField
    | otherwise = Nothing
  where
    startField item = case item of
        IPass -> Just passField
        IAgain -> Just againField
        _ -> Nothing
    passField = (flPass, \s f -> f { flPass = s })
    againField = (flAgain, \s f -> f { flAgain = s })

update :: Double -> Event -> Flow -> IO (Flow, Outcome)
update now event flow
    | event == EQuit || event == EPress BQuit = pure (flow, Quit)
    -- While the wait runs only Quit counts, also by its button.
    | remaining now (flMisses flow) > 0 = waiting event flow
    | otherwise = case event of
        ETab -> move 1 flow
        EBackTab -> move (-1) flow
        EEnter -> enter flow
        EFocus i -> stay (focusOn i flow)
        EEsc -> escape flow
        EShow -> pressKnown BShow flow
        EPress b -> pressKnown b flow
        EType [c] | isQuestion (flStep flow), Just b <- yesNo c -> press b flow
        _ -> edit event flow

-- | Enter on a field goes to the next one; on the last it starts.
enter :: Flow -> IO (Flow, Outcome)
enter flow = case focused flow of
    IButton b -> press b flow
    IAgain -> press BNext flow
    _ -> move 1 flow

focusOn :: Int -> Flow -> Flow
focusOn i flow
    | i == flFocus flow = flow
    | isField i = flow { flFocus = i, flShown = flShown flow && not (flOwn flow) }
    | otherwise = flow { flFocus = i }
  where
    isField n = case drop n (items flow) of
        (IButton _ : _) -> False
        rest -> not (null rest)

-- | The question that takes y/N.
isQuestion :: Step -> Bool
isQuestion step = step == WeakPass

-- | A typed y or n; a paste is another event and answers nothing.
yesNo :: Char -> Maybe Button
yesNo c = lookup (toLower c) [('y', BYes), ('n', BNo)]

waiting :: Event -> Flow -> IO (Flow, Outcome)
waiting event flow = case event of
    ETab -> move 1 flow
    EBackTab -> move (-1) flow
    EEnter | focused flow == IButton BQuit -> pure (flow, Quit)
    _ -> stay flow

stay :: Flow -> IO (Flow, Outcome)
stay f = pure (f, Going)

move :: Int -> Flow -> IO (Flow, Outcome)
move d f = stay (focusOn ((flFocus f + d) `mod` length (items f)) f)

-- | Esc goes back; at the weak question it says no.
escape :: Flow -> IO (Flow, Outcome)
escape flow
    | flStep flow == WeakPass = press BNo flow
    | flChange flow && flStep flow == ChoosePass = pure (flow, Quit)
    | otherwise = pressKnown BBack flow

-- | A button the step does not have does nothing.
pressKnown :: Button -> Flow -> IO (Flow, Outcome)
pressKnown b flow
    | b `elem` flowButtons flow = press b flow
    | otherwise = stay flow

-- | A key that goes to the field of the step, if it has one.
edit :: Event -> Flow -> IO (Flow, Outcome)
edit event flow
    | flStep flow == StartScreen && focused flow == IName =
        stay flow { flName = editName event (flName flow), flNote = [] }
    | Just (get, set) <- field flow = do
        new <- editSecret event (get flow)
        stay (set new flow) { flNote = [] }
    | event == ELeft = move (-1) flow
    | event == ERight = move 1 flow
    | otherwise = stay flow

editName :: Event -> Line -> Line
editName event l = case event of
    EType t -> replace (filter (>= ' ') t) l
    EPaste t -> replace (filter (>= ' ') t) l
    EBackspace -> eraseBack l
    EDelete -> eraseForward l
    ELeft -> moveTo False (lnCursor l - 1) l
    ERight -> moveTo False (lnCursor l + 1) l
    EHome -> moveTo False 0 l
    EEnd -> moveTo False (length (lnText l)) l
    _ -> l

editSecret :: Event -> Secret -> IO Secret
editSecret event s = case event of
    EType t -> insertSecret t s
    EPaste t -> insertSecret t s
    EBackspace -> eraseSecretBack s
    EDelete -> eraseSecretForward s
    ELeft -> pure (moveSecret (-1) s)
    ERight -> pure (moveSecret 1 s)
    EHome -> pure (moveSecret (negate (secretLength s)) s)
    EEnd -> pure (moveSecret (secretLength s) s)
    _ -> pure s

press :: Button -> Flow -> IO (Flow, Outcome)
press b flow = case b of
    BShow -> stay flow { flShown = not (flShown flow) }
    BQuit -> pure (flow, Quit)
    BBack -> back (flStep flow) flow
    BNext -> next (flStep flow) flow
    BOwn -> ownChosen flow
    BMake -> makeChosen flow
    BNo | flStep flow == WeakPass -> refuseWeak flow
    BYes | flStep flow == WeakPass -> useWeak flow
    BUnlock | flStep flow == UnlockStep -> unlock flow
    _ -> stay flow

ownChosen :: Flow -> IO (Flow, Outcome)
ownChosen flow = case flStep flow of
    ChoosePass -> go TypePass flow { flOwn = True }
    StartScreen -> go StartScreen =<< fresh flow { flOwn = True }
    _ -> stay flow

makeChosen :: Flow -> IO (Flow, Outcome)
makeChosen flow = case flStep flow of
    ChoosePass -> made ShowWords flow
    StartScreen -> made StartScreen =<< fresh =<< clearPass flow
    _ -> stay flow
  where
    made step f = do
        words' <- maybe generate pure (flWords f)
        go step f { flOwn = False, flWords = Just words' }

-- | The one screen had it typed twice already.
useWeak :: Flow -> IO (Flow, Outcome)
useWeak flow
    | flChange flow = go ConfirmPass =<< fresh flow
    | otherwise = pure (flow, Done)

unlock :: Flow -> IO (Flow, Outcome)
unlock flow
    | secretLength (flPass flow) == 0 = stay flow { flNote = [ "Enter your passphrase." ] }
    | otherwise = pure (flow { flNote = [] }, Done)

refuseWeak :: Flow -> IO (Flow, Outcome)
refuseWeak flow = do
    cleared <- clearPass flow
    let note = [ "Not used. " ++ Policy.passphraseRemedy ]
    if flChange flow
        then stay (at TypePass cleared) { flNote = note }
        else do
            f <- fresh cleared
            stay (at StartScreen f) { flNote = note }

go :: Step -> Flow -> IO (Flow, Outcome)
go step f = stay (at step f)

back :: Step -> Flow -> IO (Flow, Outcome)
back step flow = case step of
    ShowWords -> go ChoosePass flow
    TypeWords -> go ShowWords =<< fresh flow
    TypePass -> go ChoosePass flow
    ConfirmPass -> go TypePass =<< fresh flow
    _ -> stay flow

next :: Step -> Flow -> IO (Flow, Outcome)
next step flow = case step of
    StartScreen -> start flow
    ShowWords -> go TypeWords =<< fresh flow
    TypeWords -> checkWords flow
    TypePass -> checkTyped flow
    ConfirmPass -> checkAgain flow
    _ -> stay flow

-- | Start: what is wrong is said and the cursor put there; nothing else
-- that was typed is lost.
start :: Flow -> IO (Flow, Outcome)
start flow = case checkDisplayName (lnText (flName flow)) of
    Left why -> stay (focusOn 0 flow) { flNote = [ "Name not used: " ++ why ++ "." ] }
    Right _
        | flOwn flow -> startTyped flow
        | otherwise -> checkWords flow

startTyped :: Flow -> IO (Flow, Outcome)
startTyped flow
    | secretLength (flPass flow) == 0 =
        stay (focusOn 1 flow) { flNote = [ "Type a passphrase, or press Make one for me." ] }
    | secretLength (flAgain flow) == 0 =
        stay (focusOn 2 flow) { flNote = [ "Type the passphrase again." ] }
    | otherwise = do
        same <- sameSecret (flPass flow) (flAgain flow)
        if same then strength flow else do
            f <- fresh flow
            stay (focusOn 2 f) { flNote = [ "The passphrases differ. Type the second one again." ] }

strength :: Flow -> IO (Flow, Outcome)
strength flow = weakness (flPass flow) >>= \case
    Nothing -> pure (flow, Done)
    Just why -> stay (at WeakPass flow) { flNote = [ "Weak: " ++ Policy.weaknessText why ++ "." ] }

checkWords :: Flow -> IO (Flow, Outcome)
checkWords flow = do
    typed <- unwords . words <$> secretText (flAgain flow)
    right <- maybe (pure "") secretText (flWords flow)
    if typed == right
        then confirmed flow
        else do
            f <- fresh flow
            stay f { flNote = [ "Those are not the words. Type all of them." ] }

checkTyped :: Flow -> IO (Flow, Outcome)
checkTyped flow
    | secretLength (flPass flow) == 0 = stay flow { flNote = [ "Type a passphrase." ] }
    | otherwise = weakness (flPass flow) >>= \w -> case w of
        Nothing -> go ConfirmPass =<< fresh flow
        Just why -> stay (at WeakPass flow) { flNote = [ "Weak: " ++ Policy.weaknessText why ++ "." ] }

checkAgain :: Flow -> IO (Flow, Outcome)
checkAgain flow = do
    same <- sameSecret (flPass flow) (flAgain flow)
    if same
        then confirmed flow
        else do
            f <- fresh flow
            stay f { flNote = [ "The passphrases differ. Type it again." ] }

-- | The new passphrase is confirmed.
confirmed :: Flow -> IO (Flow, Outcome)
confirmed flow = pure (flow, Done)

generate :: IO Secret
generate = do
    buf <- Policy.generateStorePassphrase
    chars <- C8.unpack <$> toByteString buf
    zeroAndFree buf
    insertSecret chars =<< emptySecret

weakness :: Secret -> IO (Maybe Policy.PassphraseWeakness)
weakness s = do
    buf <- secretBytes s
    bytes <- toByteString buf
    zeroAndFree buf
    pure $ case Policy.assessPassphrase bytes of
        Policy.PassphraseWeak why -> Just why
        Policy.PassphraseStrong _ -> Nothing

-- | What a step shows: the title and the lines above its buttons.
data View = View
    { vwTitle :: String
    , vwBody :: [String]
    }

view :: Double -> Flow -> IO View
view now flow = do
    body <- if flStep flow == StartScreen then startBody flow else stepBody flow
    let wait = remaining now (flMisses flow)
        notes = flNote flow ++ [ "Wait " ++ show wait ++ " seconds." | wait > 0 ]
        heading = if flChange flow then changeTitle (flStep flow) else title (flStep flow)
    pure (View heading (body ++ (if null notes then [] else "" : notes)))

stepBody :: Flow -> IO [String]
stepBody flow = do
    typed <- case field flow of
        Just (get, _) -> (: []) <$> masked (flShown flow) (get flow)
        Nothing -> pure []
    shownWords <- if flStep flow == ShowWords then wordLines flow else pure []
    pure (text (flStep flow) ++ shownWords ++ typed)

masked :: Bool -> Secret -> IO String
masked shown s = do
    chars <- if shown then secretText s else pure (replicate (secretLength s) '\x25CF')
    pure (fieldWindow 60 chars (secretCursor s))

wordLines :: Flow -> IO [String]
wordLines flow = case flWords flow of
    Just w -> map (("    " ++) . unwords) . chunks 4 . words <$> secretText w
    Nothing -> pure []
  where
    chunks n xs = if null xs then [] else take n xs : chunks n (drop n xs)

-- | The lines above the name field: the review notice.
startHead :: [String]
startHead = reviewNoticeLines ++ [ "" | not (null reviewNoticeLines) ]

-- | (line of the body, item) for each field of the start screen.
startFieldRows :: Flow -> [(Int, Int)]
startFieldRows flow
    | flStep flow /= StartScreen = []
    | flOwn flow = [ (top + 1, 0), (top + 3, 1), (top + 5, 2) ]
    | otherwise = [ (top + 1, 0), (top + 6, 1) ]
  where
    top = length startHead

startBody :: Flow -> IO [String]
startBody flow = do
    again <- masked (flShown flow && flOwn flow) (flAgain flow)
    let mark item line = (if focused flow == item then "> " else "  ") ++ line
        name = [ "Your name (people you invite see it):"
               , mark IName (fieldWindow 60 (lnText (flName flow)) (lnCursor (flName flow))) ]
    rest <- if flOwn flow
        then do
            pass <- masked (flShown flow) (flPass flow)
            pure [ "Passphrase (it locks this computer's copy; it cannot be recovered):", mark IPass pass
                 , "The passphrase again:", mark IAgain again ]
        else do
            shown <- wordsIfShown flow
            pure ("Write these eight words down, in order:" : shown
                 ++ [ "Type them here (they are hidden while you type):", mark IAgain again ])
    pure (startHead ++ name ++ rest)

-- | The words are on screen until typing starts, and again with Show words.
wordsIfShown :: Flow -> IO [String]
wordsIfShown flow
    | flShown flow || secretLength (flAgain flow) == 0 = wordLines flow
    | otherwise = pure [ "    (hidden)", "" ]

changeTitle :: Step -> String
changeTitle step = case step of
    WeakPass -> "Weak passphrase"
    ConfirmPass -> "New passphrase again"
    ShowWords -> "Your new words"
    TypeWords -> "Confirm the new passphrase"
    _ -> "New passphrase"

title :: Step -> String
title step = case step of
    StartScreen -> "Start"
    WeakPass -> "Weak passphrase"
    UnlockStep -> "Unlock"
    _ -> changeTitle step

text :: Step -> [String]
text step = case step of
    StartScreen -> []
    ChoosePass ->
        [ "A passphrase locks your identity on this device. Anyone who copies"
        , "the store file can try passphrases very quickly, so the best one is"
        , "made for you: eight words to write down." ]
    TypePass ->
        [ "Type a passphrase: six random words or more, never a phrase you have"
        , "read or used. Ctrl+R shows it.", "" ]
    WeakPass ->
        [ "A copy of the store file can be opened by guessing it."
        , "Use it anyway? y/N" ]
    ConfirmPass -> [ "Type the passphrase again.", "" ]
    ShowWords -> [ "Write these eight words down, in order:", "" ]
    TypeWords -> [ "Type all eight words, with a space between them.", "" ]
    UnlockStep -> [ "Enter your passphrase.", "" ]
