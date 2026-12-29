-- SPDX-License-Identifier: Apache-2.0
-- | The simple start on the screens (STEP-1 section 6): the empty main
-- screen, Invite, the one paste field and the results, by keys and by mouse,
-- also at 80x24.  Two apps connect through a relay on the loopback, which
-- the configured relays name.
module Test.TUI.SimpleStart (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import Test.TUI.Contacts hiding (runTests)
import Test.TUI.Sim.Util (usePlaceholderRelay)
import Test.Util (assertEq, withLoopback)
import UmbraVox.App.Invite (invitationLink)
import UmbraVox.App.OwnRelay (CodeResult(..))
import UmbraVox.App.RelayHealth
import UmbraVox.App.RelayPick (DrawnRelay(..), Failing(..), RelayState(..), forbidRelay)
import UmbraVox.App.Shutdown (releaseSecrets, stopRelayRuntime)
import UmbraVox.App.Startup (nudgeRelayRuntime)
import UmbraVox.Identity.Bootstrap (Entry(..))
import UmbraVox.Identity.EntryCode
import UmbraVox.Identity.Store
    ( ContactState(..), StoredContact(..), identityStoreCards, identityStoreChangeRelays
    , identityStoreContacts, identityStoreRelays )
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.App.PasteField (codeLines, entryCodeSentence, unreachedLines)
import UmbraVox.TUI.HomeView (homeActive, homeLines)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.Layout (calcLayout, inputToolbarBounds)
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[simple-start] empty main screen, invite, one paste field"
    and <$> sequence
        [ testHome, testHomeMouse, testNoHelper, testInvite, testSeveral, testPasteNothingLost, testPreview
        , testTwoApps, testDoublePress, testList, testCodes
        , testCodeUnreached, testCodesAllDead, testHealth, testLockClears ]

-- | A state at 80x24 with a store of its own.
fresh :: String -> IO Peer
fresh name = do
    p <- mkPeer name
    writeIORef (asLayout (pSt p)) (calcLayout 24 80)
    writeIORef (asTermSize (pSt p)) (24, 80)
    pure p

-- | A generous limit for an event: the computer may be loaded.
patience :: Int
patience = 90000

waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = cond >>= \ok ->
    if ok || ms <= 0 then pure ok else threadDelay 50000 >> waitFor (ms - 50) cond

keys :: AppState -> [InputEvent] -> IO ()
keys st = mapM_ (handleEvent st)

viewId :: AppState -> IO String
viewId st = maybe "" mdId <$> modal st

-- | Wait for the dialog the other thread puts up.
waitTitle :: AppState -> (String -> Bool) -> IO Bool
waitTitle st ok = waitFor patience (ok <$> viewId st)

testHome :: IO Bool
testHome = do
    st <- pSt <$> fresh "simple-home"
    a <- assertEq "nobody yet: the home screen" True =<< homeActive st
    keys st [KeyEnter]
    b <- assertEq "Enter invites" "invite" =<< viewId st
    keys st [KeyEscape, KeyDown, KeyEnter]
    c <- assertEq "Down, Enter: the paste field" "paste" =<< viewId st
    pure (a && b && c)

testHomeMouse :: IO Bool
testHomeMouse = do
    st <- pSt <$> fresh "simple-mouse"
    lay <- readIORef (asLayout st)
    let rows = [ r | (r, (_, Just _)) <- zip [2 ..] (homeLines 0) ]
    keys st [KeyMouseLeft (rows !! 0) (lLeftW lay + 8)]
    a <- assertEq "a click invites" "invite" =<< viewId st
    keys st [KeyEscape, KeyMouseLeft (rows !! 1) (lLeftW lay + 8)]
    b <- assertEq "a click opens the field" "paste" =<< viewId st
    pure (a && b)

testNoHelper :: IO Bool
testNoHelper = do
    st <- pSt <$> fresh "simple-no-helper"
    writeIORef (cfgAdvertisedEndpoints (asConfig st)) []
    keys st [KeyEnter, KeyEnter]
    a <- assertEq "no helper is not a failure" True =<< waitTitle st (== "invite-no-helper")
    labels <- labelsOf st
    b <- assertEq "it leads to an entry code; no direct without an address"
        ["Enter an entry code", "Find people nearby"] labels
    pure (a && b)

testInvite :: IO Bool
testInvite = do
    st <- pSt <$> fresh "simple-invite"
    usePlaceholderRelay (asConfig st)
    keys st (KeyEnter : map KeyChar "Anna")
    typed <- bodyOf st
    a <- assertEq "typing fills the name at once" True ("For: Anna" `isInfixOf` typed)
    keys st [KeyEnter]
    made <- waitFor patience (("Send the link" `isInfixOf`) <$> bodyOf st)
    said <- bodyOf st
    policy <- readIORef (cfgRequestPolicy (asConfig st))
    b <- assertEq "made: requests on, and said" (True, True, RequestsCard)
        (made, "can now ask to connect" `isInfixOf` said, policy)
    pure (a && b)

testSeveral :: IO Bool
testSeveral = do
    st <- pSt <$> fresh "simple-several"
    keys st [KeyEnter]
    mapM_ (\m -> mapM_ snd (take 1 (drop 2 (mdRows m)))) =<< modal st
    mapM_ (\m -> mapM_ snd (take 1 (drop 3 (mdRows m)))) =<< modal st
    body <- bodyOf st
    assertEq "several: asked about each, and said" (True, True)
        ("(x) Ask me first" `isInfixOf` body, "asked about each one" `isInfixOf` body)

testPasteNothingLost :: IO Bool
testPasteNothingLost = do
    st <- pSt <$> fresh "simple-wrong"
    keys st (KeyDown : KeyEnter : map KeyChar "hello" ++ [KeyEnter])
    body <- bodyOf st
    a <- allShown "the paste field" st
    opened <- click st "Open"
    again <- bodyOf st
    cleared <- click st "Clear"
    empty <- bodyOf st
    b <- assertEq "Open and Clear by mouse" (True, True, True, False)
        (opened, "(5 characters)" `isInfixOf` again, cleared, "(5 characters)" `isInfixOf` empty)
    fmap ((a && b) &&) $ assertEq "not a link: said, and what was typed stays" (True, True, False)
        ("not an invitation" `isInfixOf` body, "(5 characters)" `isInfixOf` body, "hello" `isInfixOf` body)

testPreview :: IO Bool
testPreview = do
    st <- pSt <$> fresh "simple-preview"
    (ik, _) <- mkIdentity
    uri <- cardOf ik (Just "Carol") []
    keys st [KeyDown, KeyEnter, KeyPaste uri]
    a <- assertEq "a pasted invitation is shown at once" "invite-preview" =<< viewId st
    body <- bodyOf st
    b <- assertEq "who it says it is from, quoted; no sentence of the code" (True, False)
        ("\"Carol\"" `isInfixOf` body, entryCodeSentence `isInfixOf` body)
    d <- allShown "the preview" st
    clicked <- click st "Connect"
    c <- assertEq "one click stores the pending contact" (True, True)
        . (,) clicked =<< waitFor patience (not <$> homeActive st)
    pure (a && b && c && d)

relayPort :: Int
relayPort = 19761

-- | Every button of the open dialog is shown at 80x24.
allShown :: String -> AppState -> IO Bool
allShown what st = do
    labels <- labelsOf st
    lns <- maybe [] modalLines <$> modal st
    whole <- screenFits what st
    a <- assertEq (what ++ ": every button is drawn") []
        [ l | l <- "Close" : labels, not (any (("[ " ++ l ++ " ]") `isInfixOf`) lns) ]
    pure (whole && a)

contactsIn :: AppState -> IO [StoredContact]
contactsIn st = readIORef (cfgIdentityStore (asConfig st)) >>= maybe (pure []) identityStoreContacts

confirmedRow :: StoredContact -> Bool
confirmedRow c = scState c == ContactAccepted && not (BS.null (scCapability c))

sessionsOf :: AppState -> IO [SessionInfo]
sessionsOf st = Map.elems <$> readIORef (cfgSessions (asConfig st))

received :: AppState -> String -> IO Bool
received st text = waitFor patience $ do
    infos <- sessionsOf st
    histories <- mapM (readIORef . siHistory) infos
    pure (any ((== text) . heText) (concat histories))

-- | Write @text@ into the chat and send it.
say :: AppState -> String -> IO ()
say st text = do
    writeIORef (asFocus st) ChatPane
    keys st (map KeyChar text ++ [KeyEnter])

-- | Start, invite, paste, connected, a first message both ways; then the
-- safety notice and the Connection page of that chat.
testTwoApps :: IO Bool
testTwoApps = withLoopback $ do
    anna <- fresh "simple-anna"
    ben <- fresh "simple-ben"
    ident <- genNodeIdentity
    rs <- newRelayServer ident defaultRelayLimits (pure [])
    startRelayService rs relayPort >>= \case
        Left e -> assertEq "a relay on the loopback" "" (show e)
        Right svc -> do
            let a = pSt anna
                b = pSt ben
                entry = RelayEntry "127.0.0.1" relayPort (niPublic ident)
            flip finally (mapM_ (stopRelayRuntime . asConfig) [a, b] >> stopRelayService svc) $ do
                mapM_ (\st -> do
                    writeIORef (cfgRelayEntries (asConfig st)) [entry]
                    readIORef (cfgIdentity (asConfig st)) >>= mapM_ (ensureRelayRuntime st)) [a, b]
                connected a b

connected :: AppState -> AppState -> IO Bool
connected a b = do
    keys a (KeyEnter : map KeyChar "Ben" ++ [KeyEnter])
    ok1 <- assertEq "the invitation is made" True
        =<< waitFor patience (("Send the link" `isInfixOf`) <$> bodyOf a)
    store <- readIORef (cfgIdentityStore (asConfig a)) >>= maybe (ioError (userError "no store")) pure
    cards <- identityStoreCards store
    link <- maybe (pure Nothing) (\c -> invitationLink (asConfig a) c False) (listToMaybe cards)
    keys a [KeyEscape]
    keys b [KeyDown, KeyEnter, KeyPaste (fromMaybe "" link)]
    ok2 <- assertEq "the invitation is shown" "invite-preview" =<< viewId b
    keys b [KeyEnter]
    ok3 <- assertEq "both have the chat" True
        =<< waitFor patience ((&&) <$> (not . null <$> sessionsOf a) <*> (not . null <$> sessionsOf b))
    -- Nothing is sent before Anna's app has confirmed; the draft is kept.
    confirmed <- waitFor patience (any confirmedRow <$> contactsIn b)
    ok6b <- assertEq "Ben's contact is confirmed" True confirmed
    say b "hello from Ben"
    ok4 <- assertEq "Anna receives it" True =<< received a "hello from Ben"
    annaConfirmed <- waitFor patience (any confirmedRow <$> contactsIn a)
    ok7 <- assertEq "Anna's contact is confirmed" True annaConfirmed
    writeIORef (asSelected a) 0
    say a "hello from Anna"
    ok5 <- assertEq "Ben receives the answer" True =<< received b "hello from Anna"
    ok6 <- safetyAndConnection b
    pure (and [ok1, ok2, ok3, ok4, ok5, ok6, ok6b, ok7])

safetyAndConnection :: AppState -> IO Bool
safetyAndConnection st = do
    lay <- readIORef (asLayout st)
    let (toolbarRow, _, _, _) = inputToolbarBounds lay
        column = lLeftW lay + 8
    keys st [KeyMouseLeft (toolbarRow + 1) column]
    a <- assertEq "a click on the notice opens the safety number" (Just DlgVerify)
        =<< readIORef (asDialogMode st)
    keys st [KeyEscape, KeyCtrlP]
    b <- assertEq "Ctrl+P too" (Just DlgVerify) =<< readIORef (asDialogMode st)
    keys st [KeyEscape, KeyMouseLeft (lChatH lay + 2) column]
    c <- assertEq "a click on the separator opens Connection" "connection" =<< viewId st
    body <- bodyOf st
    d <- assertEq "it names the helper and the chat, and what one helper sees" (True, True, True, False)
        ( ("127.0.0.1:" ++ show relayPort) `isInfixOf` body, "through one helper" `isInfixOf` body
        , "can see who is talking" `isInfixOf` body, "does not answer" `isInfixOf` body )
    e <- allShown "Connection" st
    keys st [KeyEscape]
    runRuntimeCommand st CmdConnection
    f <- assertEq "from the menu too" "connection" =<< viewId st
    pure (and [a, b, c, d, e, f])

testDoublePress :: IO Bool
testDoublePress = do
    st <- pSt <$> fresh "simple-twice"
    usePlaceholderRelay (asConfig st)
    keys st [KeyEnter]
    a <- allShown "Invite" st
    keys st [KeyEnter, KeyEnter]
    made <- waitFor patience (("Send the link" `isInfixOf`) <$> bodyOf st)
    d <- assertEq "Copy link by mouse uses the same card" True =<< click st "Copy link"
    store <- readIORef (cfgIdentityStore (asConfig st)) >>= maybe (ioError (userError "no store")) pure
    count <- length <$> identityStoreCards store
    b <- assertEq "Enter twice: one card" (True, 1) (made, count)
    c <- allShown "Invite, made" st
    again <- length <$> identityStoreCards store
    e <- assertEq "still one card" 1 again
    pure (a && b && c && d && e)

testList :: IO Bool
testList = do
    st <- pSt <$> fresh "simple-list"
    usePlaceholderRelay (asConfig st)
    keys st (KeyEnter : map KeyChar "Anna" ++ [KeyEnter])
    _ <- waitFor patience (("Send the link" `isInfixOf`) <$> bodyOf st)
    keys st [KeyEscape]
    runRuntimeCommand st CmdInvitations
    listedBody <- bodyOf st
    a <- assertEq "the list" True ("1. Anna: open" `isInfixOf` listedBody)
    keys st [KeyTab, KeyEnter]
    b <- assertEq "Enter opens it" "invitation" =<< viewId st
    c <- allShown "Invitation" st
    _ <- press st "Cancel invitation"
    d <- allShown "Cancel Invitation" st
    clicked <- click st "Yes, cancel it"
    after <- bodyOf st
    e <- assertEq "cancelled, by mouse" (True, True) (clicked, "1. Anna: cancelled" `isInfixOf` after)
    pure (and [a, b, c, d, e])

-- | An entry code of @signer@ for one relay, valid from @from@ to @to@
-- seconds from now.
codeLink :: Int -> Word64 -> (Int, Int) -> String -> Int -> IO String
codeLink signer number (from, to) host relay = do
    now <- floor <$> getPOSIXTime
    let at d = fromIntegral (now + fromIntegral d :: Int)
        bytes :: Int -> BS.ByteString
        bytes n = BS.replicate 32 (fromIntegral n)
        code = EntryCode (bytes signer) number (at from) (at to)
            [EntryRelay (Entry host 7855 (bytes relay) "") (bytes 41)]
    signed <- signEntryCode (bytes signer) code
    maybe (ioError (userError "entry code")) pure (signed >>= entryCodeLink)

-- | Paste @text@ into the field and give what is said.
pasted :: AppState -> String -> IO (String, String)
pasted st text = do
    keys st [KeyEscape, KeyDown, KeyEnter, KeyPaste text]
    result <- (,) <$> viewId st <*> bodyOf st
    keys st [KeyEscape, KeyUp]
    pure result

testCodes :: IO Bool
testCodes = do
    st <- pSt <$> fresh "simple-codes"
    let day = 86400
        says what view needle text = do
            (v, body) <- pasted st text
            assertEq what (view, True) (v, needle `isInfixOf` body)
    store <- readIORef (cfgIdentityStore (asConfig st)) >>= maybe (ioError (userError "no store")) pure
    _ <- identityStoreChangeRelays store (forbidRelay (BS.replicate 32 9))
    nothing <- codeLink 1 1 (0, day) "11.1.0.9" 9
    expired <- codeLink 2 1 (negate (2 * day), negate day) "11.1.0.9" 3
    future <- codeLink 3 1 (10 * day, 11 * day) "11.1.0.9" 3
    newer <- codeLink 4 2 (0, day) "11.1.0.9" 5
    older <- codeLink 4 1 (0, day) "11.1.0.9" 6
    checks <- sequence
        [ says "nothing usable" "paste" "Nothing in this code can be used." nothing
        , says "expired" "paste" "This code has expired." expired
        , says "from the future" "paste" "dated in the future" future
        , says "unreadable" "paste" "cannot be read" "umbravox://entry#AAAA"
        , says "taken" "code-taken" entryCodeSentence newer
        , says "superseded" "paste" "already took a newer code" older
        , assertEq "not saved" True ("could not be saved" `isInfixOf` unwords (codeLines CodeNotSaved)) ]
    mapM_ (stopRelayRuntime . asConfig) [st]
    pure (and checks)

-- | As if the helper in use had been drawn, and failing, for six minutes
-- longer; nothing while it has not failed yet.
sixMinutesOn :: AppConfig -> IO ()
sixMinutesOn cfg = readIORef (cfgIdentityStore cfg) >>= mapM_ (\store -> do
    now <- floor <$> getPOSIXTime
    drawn <- rsDrawn <$> identityStoreRelays store
    case drawn >>= drFailing of
        Just f | flSince f + 300 > now -> do
            _ <- identityStoreChangeRelays store (\s -> s { rsDrawn = older <$> rsDrawn s })
            nudgeRelayRuntime cfg
        _ -> pure ())
  where
    older d = d { drDrawn = drDrawn d - 360, drUntil = drUntil d - 360
                , drFailing = (\f -> f { flSince = flSince f - 360 }) <$> drFailing d }

-- | A code whose only helper does not answer.
testCodeUnreached :: IO Bool
testCodeUnreached = do
    st <- pSt <$> fresh "simple-unreached"
    link <- codeLink 5 1 (0, 86400) "11.1.0.9" 7
    keys st [KeyDown, KeyEnter, KeyPaste link]
    a <- assertEq "taken" "code-taken" =<< viewId st
    flip finally (stopRelayRuntime (asConfig st)) $ do
        b <- assertEq "then: none can be reached" True
            =<< waitFor patience ((unwords (take 1 unreachedLines) `isInfixOf`) <$> bodyOf st)
        keys st [KeyEscape]
        runRuntimeCommand st CmdConnection
        page <- bodyOf st
        c <- assertEq "the Connection page waits for that helper" True ("does not answer" `isInfixOf` page)
        pure (a && b && c)

-- | Codes with three helpers of which none answers: in three networks, and in
-- one, of which the app keeps two.
-- The app gives each of them five minutes; the clock is moved on here.
testCodesAllDead :: IO Bool
testCodesAllDead = (&&)
    <$> codesAllDead "three networks" 3 ["11.1.0.11", "11.2.0.12", "11.3.0.13"]
    <*> codesAllDead "one network" 2 ["11.1.0.11", "11.1.0.12", "11.1.0.13"]

codesAllDead :: String -> Int -> [String] -> IO Bool
codesAllDead name tried hosts = do
    st <- pSt <$> fresh ("simple-all-dead-" ++ show tried)
    -- The test machine has no network, and then no failure counts.
    writeIORef (cfgNetworkAssumed (asConfig st)) True
    now <- floor <$> getPOSIXTime
    let bytes :: Int -> BS.ByteString
        bytes n = BS.replicate 32 (fromIntegral n)
        dead (host, n) = EntryRelay (Entry host 7855 (bytes n) "") (bytes (40 + n))
        code = EntryCode (bytes 6) 1 (fromIntegral (now :: Int)) (fromIntegral (now + 86400))
            (map dead (zip hosts [11 ..]))
    link <- signEntryCode (bytes 6) code >>= maybe (ioError (userError "entry code")) pure . (>>= entryCodeLink)
    keys st [KeyDown, KeyEnter, KeyPaste link]
    a <- assertEq (name ++ ": taken") "code-taken" =<< viewId st
    flip finally (stopRelayRuntime (asConfig st)) $ do
        b <- assertEq (name ++ ": none can be reached: said") True
            =<< waitFor patience (sixMinutesOn (asConfig st)
                >> (unwords (take 1 unreachedLines) `isInfixOf`) <$> bodyOf st)
        health <- readIORef (cfgRelayHealth (asConfig st))
        c <- assertEq (name ++ ": tried") tried (length (filter (isFailing health) (map bytes [11 .. 13])))
        pure (a && b && c)

-- | "None" only after every one of them failed.
testHealth :: IO Bool
testHealth = do
    let one = BS.replicate 32 1
        two = BS.replicate 32 2
        half = healthFailed 5 one Map.empty
        both = healthFailed 6 two half
    assertEq "one of two failed: not known; both: none; an answer: reached"
        (CodeNotKnown, CodeNoneReached, CodeSomeReached, CodeNotKnown)
        ( codeReach [one, two] half, codeReach [one, two] both
        , codeReach [one, two] (healthReached 7 two both), codeReach [] both )

testLockClears :: IO Bool
testLockClears = do
    st <- pSt <$> fresh "simple-lock"
    let cfg = asConfig st
    writeIORef (cfgRelayHealth cfg) (healthFailed 5 (BS.replicate 32 1) Map.empty)
    _ <- releaseSecrets cfg
    assertEq "nothing is known after a lock" True . Map.null =<< readIORef (cfgRelayHealth cfg)
