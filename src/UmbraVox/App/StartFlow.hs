-- SPDX-License-Identifier: Apache-2.0
-- | The start dialogs (D25-28 to D25-31) without their drawing: the first
-- start in five steps and the unlock of a later start.  Nothing is written
-- here; 'update' takes one event and says whether the flow goes on.
module UmbraVox.App.StartFlow
    ( Flow(..)
    , Step(..)
    , Button(..)
    , Event(..)
    , Outcome(..)
    , View(..)
    , firstStart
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
    = Welcome | NameStep | ChoosePass | TypePass | WeakPass | ConfirmPass
    | ShowWords | TypeWords | AskWho | UnlockStep
    deriving stock (Eq, Show)

data Button = BBack | BNext | BMake | BOwn | BShow | BNo | BYes | BUnlock | BQuit
    deriving stock (Eq, Show)

data Event
    = EType String          -- ^ typed text
    | EPaste String         -- ^ pasted text: into a field only
    | EBackspace | EDelete | ELeft | ERight | EHome | EEnd
    | ETab | EBackTab | EEnter | EEsc | EShow | EQuit
    | EPress Button         -- ^ a click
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
    , flAllow :: Bool                -- ^ who may ask: card holders
    , flChange :: Bool               -- ^ Change passphrase (D25-42)
    }

blank :: Step -> IO Flow
blank step = do
    pass <- emptySecret
    again <- emptySecret
    pure (at step Flow
        { flStep = step, flFocus = 0, flName = Line "" 0 Nothing, flPass = pass, flAgain = again
        , flWords = Nothing, flOwn = True, flShown = False, flNote = [], flMisses = noMisses
        , flAllow = False, flChange = False })

firstStart, unlockStart :: IO Flow
firstStart = blank Welcome
unlockStart = blank UnlockStep

-- | The choice of a new passphrase alone, for Change passphrase (D25-42):
-- it ends once the new one is confirmed.
changeStart :: IO Flow
changeStart = at ChoosePass . (\f -> f { flChange = True }) <$> blank ChoosePass

-- | The buttons of the step; a change has nothing before its first step.
flowButtons :: Flow -> [Button]
flowButtons flow
    | flChange flow && flStep flow == ChoosePass = [BMake, BOwn, BQuit]
    | otherwise = buttons (flStep flow)

buttons :: Step -> [Button]
buttons step = case step of
    Welcome -> [BNext, BQuit]
    NameStep -> [BBack, BNext, BQuit]
    ChoosePass -> [BBack, BMake, BOwn, BQuit]
    TypePass -> [BBack, BShow, BNext, BQuit]
    WeakPass -> [BNo, BYes, BQuit]
    ConfirmPass -> [BBack, BShow, BNext, BQuit]
    ShowWords -> [BBack, BNext, BQuit]
    TypeWords -> [BBack, BShow, BNext, BQuit]
    AskWho -> [BBack, BNo, BYes, BQuit]
    UnlockStep -> [BShow, BUnlock, BQuit]

-- | The button chosen when a step opens.
primary :: Step -> Button
primary step = case step of
    ChoosePass -> BMake
    WeakPass -> BNo
    AskWho -> BNo
    UnlockStep -> BUnlock
    _ -> BNext

buttonLabel :: Flow -> Button -> String
buttonLabel flow b = case b of
    BBack -> "Back"
    BNext -> "Next"
    BMake -> "Make one for me"
    BOwn -> "Type my own"
    BShow -> if flShown flow then "Hide" else "Show"
    BNo -> if flStep flow == WeakPass then "No" else "No (default)"
    BYes -> if flStep flow == WeakPass then "Yes, use it" else "Yes"
    BUnlock -> "Unlock"
    BQuit -> if flChange flow then "Cancel" else "Quit"

-- | Go to @step@: its button chosen, nothing shown, no note.
at :: Step -> Flow -> Flow
at step flow =
    let there = flow { flStep = step, flShown = False, flNote = [] }
    in there { flFocus = length (takeWhile (/= primary step) (flowButtons there)) }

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

-- | The field the step types into.
field :: Step -> Maybe (Flow -> Secret, Secret -> Flow -> Flow)
field step
    | step `elem` [TypePass, UnlockStep] = Just (flPass, \s f -> f { flPass = s })
    | step `elem` [ConfirmPass, TypeWords] = Just (flAgain, \s f -> f { flAgain = s })
    | otherwise = Nothing

update :: Double -> Event -> Flow -> IO (Flow, Outcome)
update now event flow
    | event == EQuit || event == EPress BQuit = pure (flow, Quit)
    -- While the wait runs only Quit counts, also by its button.
    | remaining now (flMisses flow) > 0 = waiting event flow
    | otherwise = case event of
        ETab -> move 1 flow
        EBackTab -> move (-1) flow
        EEnter -> press (flowButtons flow !! flFocus flow) flow
        EEsc -> escape flow
        EShow -> pressKnown BShow flow
        EPress b -> pressKnown b flow
        EType [c] | isQuestion (flStep flow), Just b <- yesNo c -> press b flow
        _ -> edit event flow

-- | The two steps that ask y/N.
isQuestion :: Step -> Bool
isQuestion step = step == WeakPass || step == AskWho

-- | A typed y or n; a paste is another event and answers nothing.
yesNo :: Char -> Maybe Button
yesNo c = lookup (toLower c) [('y', BYes), ('n', BNo)]

waiting :: Event -> Flow -> IO (Flow, Outcome)
waiting event flow = case event of
    ETab -> move 1 flow
    EBackTab -> move (-1) flow
    EEnter | flowButtons flow !! flFocus flow == BQuit -> pure (flow, Quit)
    _ -> stay flow

stay :: Flow -> IO (Flow, Outcome)
stay f = pure (f, Going)

move :: Int -> Flow -> IO (Flow, Outcome)
move d f = stay f { flFocus = (flFocus f + d) `mod` length (flowButtons f) }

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
    | flStep flow == NameStep = stay flow { flName = editName event (flName flow), flNote = [] }
    | Just (get, set) <- field (flStep flow) = do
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
press b flow = case (b, flStep flow) of
    (BShow, _) -> stay flow { flShown = not (flShown flow) }
    (BQuit, _) -> pure (flow, Quit)
    (BBack, step) -> back step flow
    (BNext, step) -> next step flow
    (BOwn, ChoosePass) -> go TypePass flow { flOwn = True }
    (BMake, ChoosePass) -> do
        words' <- maybe generate pure (flWords flow)
        go ShowWords flow { flOwn = False, flWords = Just words' }
    (BNo, WeakPass) -> do
        f <- clearPass flow
        stay (at TypePass f) { flNote = [ "Not used. " ++ Policy.passphraseRemedy ] }
    (BYes, WeakPass) -> go ConfirmPass =<< fresh flow
    (BNo, AskWho) -> pure (flow { flAllow = False }, Done)
    (BYes, AskWho) -> pure (flow { flAllow = True }, Done)
    (BUnlock, UnlockStep)
        | secretLength (flPass flow) == 0 -> stay flow { flNote = [ "Enter your passphrase." ] }
        | otherwise -> pure (flow { flNote = [] }, Done)
    _ -> stay flow

go :: Step -> Flow -> IO (Flow, Outcome)
go step f = stay (at step f)

back :: Step -> Flow -> IO (Flow, Outcome)
back step flow = case step of
    NameStep -> go Welcome flow
    ChoosePass -> go NameStep flow
    ShowWords -> go ChoosePass flow
    TypeWords -> go ShowWords =<< fresh flow
    TypePass -> go ChoosePass flow
    ConfirmPass -> go TypePass =<< fresh flow
    AskWho -> go (if flOwn flow then ConfirmPass else TypeWords) =<< fresh flow
    _ -> stay flow

next :: Step -> Flow -> IO (Flow, Outcome)
next step flow = case step of
    Welcome -> go NameStep flow
    NameStep -> case checkDisplayName (lnText (flName flow)) of
        Left why -> stay flow { flNote = [ "Not used: " ++ why ++ "." ] }
        Right _ -> go ChoosePass flow
    ShowWords -> go TypeWords =<< fresh flow
    TypeWords -> checkWords flow
    TypePass -> checkTyped flow
    ConfirmPass -> checkAgain flow
    _ -> stay flow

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

-- | The new passphrase is confirmed: a change is done, a first start goes
-- on to its last question.
confirmed :: Flow -> IO (Flow, Outcome)
confirmed flow
    | flChange flow = pure (flow, Done)
    | otherwise = go AskWho flow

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
    typed <- case field (flStep flow) of
        Just (get, _) -> do
            let s = get flow
            chars <- if flShown flow then secretText s else pure (replicate (secretLength s) '\x25CF')
            pure [ fieldWindow 60 chars (secretCursor s) ]
        Nothing -> pure []
    shownWords <- case (flStep flow, flWords flow) of
        (ShowWords, Just w) -> do
            ws <- words <$> secretText w
            pure (map (("    " ++) . unwords) (chunks 4 ws))
        _ -> pure []
    let wait = remaining now (flMisses flow)
        notes = flNote flow ++ [ "Wait " ++ show wait ++ " seconds." | wait > 0 ]
        name = [ fieldWindow 60 (lnText (flName flow)) (lnCursor (flName flow)) | flStep flow == NameStep ]
    pure (View (if flChange flow then changeTitle (flStep flow) else title (flStep flow))
        (text (flStep flow) ++ shownWords ++ name ++ typed ++ (if null notes then [] else "" : notes)))
  where
    chunks n xs = if null xs then [] else take n xs : chunks n (drop n xs)

changeTitle :: Step -> String
changeTitle step = case step of
    WeakPass -> "Weak passphrase"
    ConfirmPass -> "New passphrase again"
    ShowWords -> "Your new words"
    TypeWords -> "Confirm the new passphrase"
    _ -> "New passphrase"

title :: Step -> String
title step = case step of
    Welcome -> "Step 1 of 5: welcome"
    NameStep -> "Step 2 of 5: your name"
    ChoosePass -> "Step 3 of 5: passphrase"
    TypePass -> "Step 3 of 5: passphrase"
    WeakPass -> "Step 3 of 5: weak passphrase"
    ConfirmPass -> "Step 4 of 5: confirm"
    ShowWords -> "Step 3 of 5: your words"
    TypeWords -> "Step 4 of 5: confirm"
    AskWho -> "Step 5 of 5: who may ask you"
    UnlockStep -> "Unlock"

text :: Step -> [String]
text step = case step of
    Welcome -> reviewNoticeLines ++ (if null reviewNoticeLines then [] else [""]) ++
        [ "No account or registration is needed."
        , "Your identity and contacts are kept encrypted on this device."
        , "Messages are not kept. A lost passphrase cannot be recovered." ]
    NameStep ->
        [ "People you send a request to, and your contacts, see your"
        , "display name. Leave it empty for a random one.", "" ]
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
    AskWho ->
        [ "Your contact card is what you give to people so that they can reach"
        , "you. May people who have your contact card ask to be your contact?"
        , "Anyone who gets a copy of the card can ask; nobody is added until you"
        , "accept. Find Nearby and Internet discovery are off. You can change all"
        , "of this later (F5)." ]
    UnlockStep -> [ "Enter your passphrase.", "" ]
