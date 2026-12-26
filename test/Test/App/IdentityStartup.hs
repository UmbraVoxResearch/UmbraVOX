-- SPDX-License-Identifier: Apache-2.0
-- | Tests for encrypted persistent identity startup (MVP-ID-02, AT-08).
--
-- Exercises the exact startup path: first launch creates the store, a
-- restart unlocks the same identity and contacts, and a wrong passphrase
-- fails closed (the process would exit).  The passphrase policy (owner
-- decision REV-D2, review R05) is tested on its own and on both routes:
-- the estimate, the generated passphrase, the interactive prompt (weak
-- entries refused, the generated passphrase confirmed, a wrong passphrase
-- at the unlock asked again with nothing changed) and the passphrase file.
module Test.App.IdentityStartup (runTests) where

import Control.Exception (SomeException, try)
import Control.Monad (replicateM)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import System.Directory
    ( createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive )
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Posix.Files
    ( ownerReadMode, ownerWriteMode, setFileMode, unionFileModes )

import Test.Util (assertEq, getProjectTmpDir, together)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Startup
    ( addPersistentContact, identityStorePassphraseGuidance
    , initializePersistentIdentity, initializePersistentIdentityWith
    , markPersistentContactVerified, newDefaultAppConfig
    , removePersistentContact, chooseNewPassphrase, fileWeakWarning, PassphraseEntry(..) )
import UmbraVox.Chat.Contacts (contactCount, verifiedContacts)
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.TUI.FirstStart (isYes)
import UmbraVox.Identity.Passphrase
    ( PassphraseVerdict(..), PassphraseWeakness(..), assessPassphrase
    , generatedPassphraseWords, generateStorePassphrase, minPassphraseBits )
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (InvEndpoint(..), identityFingerprint)
import UmbraVox.Identity.Store (ContactState(..), StoredContact(..), identityStoreContacts)

runTests :: IO Bool
runTests = do
    putStrLn "App.IdentityStartup"
    putStrLn (replicate 40 '-')
    tmp <- getProjectTmpDir
    let dir = tmp </> "identity-startup-test"
    _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
    createDirectoryIfMissing True dir
    let storePath = dir </> "identity.store"
        pwPath = dir </> "passphrase"
    writeFile pwPath (sixWords ++ "\n")
    setFileMode pwPath (ownerReadMode `unionFileModes` ownerWriteMode)
    saved <- currentOptions
    setOptions saved { optIdentityStore = Just storePath, optPassphraseFile = Just pwPath }
    results <- withCleanup (sequence
        [ testFirstLaunch storePath
        , testRestartPreservesIdentity storePath
        , testContactPersistence storePath
        , testConcurrentContactAdds
        , testWrongPassphrase pwPath dir
        , testPassphraseGuidance
        , testPassphrasePolicy
        , testGeneratedPassphrase
        , testChooseNewPassphrase
        , testWeakPassphraseFile dir
        , testWeakAccepted
        , testWrongPassphraseRetry pwPath storePath
        ]) (cleanup saved dir)
    pure (and results)
  where
    withCleanup action cleanupAction = do
        r <- try action :: IO (Either SomeException [Bool])
        _ <- cleanupAction
        case r of
            Left e -> do
                putStrLn ("  FAIL: exception: " ++ show e)
                pure [False]
            Right xs -> pure xs
    cleanup saved dir = do
        setOptions saved
        _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
        pure ()

-- | A passphrase of six random words (the shape the guidance names).
sixWords :: String
sixWords = "cinder canvas otter ladder meadow violet"

-- | Four words with one accent ("mon chèvre est beau") as the passphrase
-- file holds it (UTF-8, 0xC3 0xA8) and as the prompt keeps it ('C8.pack'
-- of 'getLine' truncates the character to 0xE8); six words with two
-- accents; "пароль" ("password") as UTF-8.  Review B1 (2026-12-19): by
-- byte class alone the first was 66 bits and the last 84, both accepted.
accentedFourUtf8, accentedFourPrompt, accentedSix, cyrillicWord :: BS.ByteString
accentedFourUtf8 = C8.pack "mon ch" <> BS.pack [0xC3, 0xA8] <> C8.pack "vre est beau"
accentedFourPrompt = C8.pack "mon ch" <> BS.pack [0xE8] <> C8.pack "vre est beau"
accentedSix =
    C8.pack "mon petit ch" <> BS.pack [0xC3, 0xA8] <> C8.pack "vre est tr"
        <> BS.pack [0xC3, 0xA8] <> C8.pack "s beau"
cyrillicWord =
    BS.pack [0xD0, 0xBF, 0xD0, 0xB0, 0xD1, 0x80, 0xD0, 0xBE, 0xD0, 0xBB, 0xD1, 0x8C]

-- | First launch creates the store and installs the identity.
testFirstLaunch :: FilePath -> IO Bool
testFirstLaunch storePath = do
    cfg <- newDefaultAppConfig
    identity <- initializePersistentIdentity cfg
    mStore <- readIORef (cfgIdentityStore cfg)
    a <- assertEq "store handle installed" True (maybe False (const True) mStore)
    mIdentity <- readIORef (cfgIdentity cfg)
    b <- assertEq "identity installed" True
        (maybe False (\ik -> ikEd25519Public ik == ikEd25519Public identity) mIdentity)
    exists <- doesFileExist storePath
    c <- assertEq "store file exists" True exists
    case mStore of
        Nothing -> pure (a && b && c)
        Just store -> do
            contacts <- identityStoreContacts store
            d <- assertEq "fresh store has no contacts" 0 (length contacts)
            pure (a && b && c && d)

-- | A restart unlocks the same identity (public keys unchanged).
testRestartPreservesIdentity :: FilePath -> IO Bool
testRestartPreservesIdentity _storePath = do
    cfg1 <- newDefaultAppConfig
    identity1 <- initializePersistentIdentity cfg1
    cfg2 <- newDefaultAppConfig
    identity2 <- initializePersistentIdentity cfg2
    a <- assertEq "Ed25519 public key survives restart"
        (ikEd25519Public identity1) (ikEd25519Public identity2)
    b <- assertEq "X25519 public key survives restart"
        (ikX25519Public identity1) (ikX25519Public identity2)
    pure (a && b)

-- | Contacts added by several threads at once: memory and store agree.
testConcurrentContactAdds :: IO Bool
testConcurrentContactAdds = do
    cfg <- newDefaultAppConfig
    _ <- initializePersistentIdentity cfg
    let add i = do
            let edPub = C8.pack (replicate 32 i)
                xPub = C8.pack (replicate 31 i ++ "x")
            mfp <- identityFingerprint edPub xPub
            case mfp of
                Nothing -> pure False
                Just fp -> do
                    r <- addPersistentContact cfg StoredContact
                        { scFingerprint = fp, scEd25519Public = edPub, scX25519Public = xPub
                        , scName = Nothing, scVerified = False, scEndpoints = []
                        , scCapability = BS.empty, scRelays = []
                        , scState = ContactAccepted, scCardToken = BS.empty }
                    pure (either (const False) (const True) r)
    added <- together (map add ['k' .. 'r'])
    a <- assertEq "race: every contact added" True (and added)
    mStore <- readIORef (cfgIdentityStore cfg)
    stored <- maybe (pure 0) (fmap length . identityStoreContacts) mStore
    cl <- readIORef (cfgContacts cfg)
    b <- assertEq "race: memory holds what the store holds" stored (contactCount cl)
    pure (a && b)

-- | Contacts added in one process survive a restart with their verified
-- flag, and removal persists too.
testContactPersistence :: FilePath -> IO Bool
testContactPersistence _storePath = do
    cfg <- newDefaultAppConfig
    _ <- initializePersistentIdentity cfg
    -- Build a syntactically valid contact with a matching fingerprint.
    let edPub = C8.pack (replicate 32 'a')
        xPub = C8.pack (replicate 32 'b')
    mfp <- identityFingerprint edPub xPub
    case mfp of
        Nothing -> do
            putStrLn "  FAIL: contact fingerprint"
            pure False
        Just fp -> do
            let contact = StoredContact
                    { scFingerprint = fp
                    , scEd25519Public = edPub
                    , scX25519Public = xPub
                    , scName = Just "bob"
                    , scVerified = False
                    , scEndpoints = [InvEndpoint "198.51.100.9" 8443]
                    , scCapability = BS.empty
                    , scRelays = []
                    , scState = ContactAccepted, scCardToken = BS.empty
                    }
            eAdd <- addPersistentContact cfg contact
            a <- case eAdd of
                Right () -> pure True
                Left e -> do
                    putStrLn ("  FAIL: add contact: " ++ show e)
                    pure False
            eVer <- markPersistentContactVerified cfg fp True
            b <- case eVer of
                Right () -> pure True
                Left e -> do
                    putStrLn ("  FAIL: verify contact: " ++ show e)
                    pure False
            -- Restart: contacts and the verified flag must come back.
            cfg2 <- newDefaultAppConfig
            _ <- initializePersistentIdentity cfg2
            cl2 <- readIORef (cfgContacts cfg2)
            c <- assertEq "contact survives restart" 1 (contactCount cl2)
            d <- assertEq "verified flag survives restart" 1 (length (verifiedContacts cl2))
            eRem <- removePersistentContact cfg2 fp
            e <- case eRem of
                Right () -> pure True
                Left err -> do
                    putStrLn ("  FAIL: remove contact: " ++ show err)
                    pure False
            cfg3 <- newDefaultAppConfig
            _ <- initializePersistentIdentity cfg3
            cl3 <- readIORef (cfgContacts cfg3)
            f <- assertEq "removal survives restart" 0 (contactCount cl3)
            pure (a && b && c && d && e && f)

-- | A wrong passphrase fails closed: the startup path exits instead of
-- silently generating a new identity.
testWrongPassphrase :: FilePath -> FilePath -> IO Bool
testWrongPassphrase pwPath dir = do
    let badPw = dir </> "bad-passphrase"
    C8.writeFile badPw "wrong passphrase\n"
    setFileMode badPw (ownerReadMode `unionFileModes` ownerWriteMode)
    good <- currentOptions
    setOptions good { optPassphraseFile = Just badPw }
    cfg <- newDefaultAppConfig
    result <- try (initializePersistentIdentity cfg)
        :: IO (Either ExitCode IdentityKey)
    setOptions good { optPassphraseFile = Just pwPath }
    case result of
        Left (ExitFailure _) -> do
            putStrLn "  PASS: wrong passphrase fails closed"
            pure True
        Left ExitSuccess -> do
            putStrLn "  FAIL: wrong passphrase exited successfully"
            pure False
        Right _ -> do
            putStrLn "  FAIL: wrong passphrase unlocked the store"
            pure False

-- | T15 / M36E.10: the guidance shown before a new store is created states
-- the known weakness (fast offline guessing of a copied store file), what
-- passphrase to choose, and that it cannot be recovered.
testPassphraseGuidance :: IO Bool
testPassphraseGuidance = do
    let text = unwords (words (unlines identityStorePassphraseGuidance))
        has sub = sub `isInfixOf` text
    assertEq "passphrase guidance states weakness, choice and loss" True
        (has "offline" && has "copies the store file" && has "six random words"
            && has "cannot be recovered")

-- | A prompt that returns scripted answers in order ('Nothing' once they
-- are used up; an empty string is an entry left empty for a generated
-- passphrase) and counts how many times it was asked.
scriptedPrompt :: [Maybe String] -> IO (IORef Int, IO (Maybe PassphraseEntry))
scriptedPrompt answers = do
    ref <- newIORef answers
    asked <- newIORef (0 :: Int)
    let prompt = do
            atomicModifyIORef' asked (\n -> (n + 1, ()))
            next <- atomicModifyIORef' ref (\xs -> case xs of
                (x : rest) -> (rest, x)
                []         -> ([], Nothing))
            case next of
                Nothing   -> pure Nothing
                Just ""   -> pure (Just GeneratePassphrase)
                Just text -> Just . TypedPassphrase <$> fromByteString (C8.pack text)
    pure (asked, prompt)

typed :: String -> IO (Maybe PassphraseEntry)
typed text = Just . TypedPassphrase <$> fromByteString (C8.pack text)

record :: IORef [String] -> String -> IO ()
record ref line = atomicModifyIORef' ref (\l -> (l ++ [line], ()))

-- | Whether a passphrase passes the policy.
passesBytes :: BS.ByteString -> Bool
passesBytes bytes = case assessPassphrase bytes of
    PassphraseStrong _ -> True
    PassphraseWeak _ -> False

isNothingV :: Maybe a -> Bool
isNothingV = maybe True (const False)

-- | The phrase of the generated-passphrase line that was said.
generatedPhrase :: [String] -> String
generatedPhrase said = case dropWhile (not . ("Generated passphrase" `isInfixOf`)) said of
    (_ : line : _) -> dropWhile (== ' ') line
    _ -> ""

-- | REV-D2: the estimate refuses what an offline attacker tries first (a
-- common password, a repeated byte, a sequence, four words, one long
-- word, all digits) and passes the generated shape and the two the
-- guidance names; six words are at or above the floor in bits.  A word
-- is a run of letter bytes in every script (review B1, 2026-12-19): four
-- accented words, as the file and as the prompt hold them, and a single
-- word of another script are refused by the estimate, and six accented
-- words pass.
testPassphrasePolicy :: IO Bool
testPassphrasePolicy = do
    let verdict text = assessPassphrase (C8.pack text)
        passes text = passesBytes (C8.pack text)
        refused =
            [ "x", "P@ssw0rd", "aaaaaaaaaaaaaaaa", "abcdefghij1234567890"
            , "correct horse battery staple", "antidisestablishmentarianism"
            , "12345678901234567890" ]
        accepted = ["kV9mQ2xL7pR4zW8n", "kV9#mQ2$xL7!pR4&zW8(", sixWords]
        common = ["Password2024", "welcome12345678", "sunshine2024"]
        strong bytes = case assessPassphrase bytes of
            PassphraseStrong bits -> bits >= minPassphraseBits
            PassphraseWeak _ -> False
    a <- assertEq "weak passphrases are refused" (replicate (length refused) True)
        (map (not . passes) refused)
    b <- assertEq "the shapes the guidance names pass" (replicate (length accepted) True)
        (map passes accepted)
    c <- assertEq "common passwords are named common" (replicate (length common) True)
        (map (\t -> verdict t == PassphraseWeak WeakCommon) common)
    d <- assertEq "six words reach the floor in bits" True (strong (C8.pack sixWords))
    e <- assertEq "four accented words are four words (file bytes, prompt bytes)"
        [PassphraseWeak (WeakLowBits 50), PassphraseWeak (WeakLowBits 50)]
        (map assessPassphrase [accentedFourUtf8, accentedFourPrompt])
    f <- assertEq "four words outside the common list are refused by the estimate"
        (PassphraseWeak (WeakLowBits 50)) (verdict "cinder canvas otter ladder")
    g <- assertEq "a word in another script is one word, not twelve random bytes"
        (PassphraseWeak (WeakLowBits 11)) (assessPassphrase cyrillicWord)
    h <- assertEq "six words with accents reach the floor" True (strong accentedSix)
    pure (and [a, b, c, d, e, f, g, h])

-- | REV-D2: the generated passphrase passes the policy every time (eight
-- words of the BIP39 list, 88 bits).
testGeneratedPassphrase :: IO Bool
testGeneratedPassphrase = do
    oks <- replicateM 20 $ do
        pw <- generateStorePassphrase
        bytes <- toByteString pw
        pure (passesBytes bytes && length (words (C8.unpack bytes)) == generatedPassphraseWords)
    assertEq "generated passphrases pass the policy" (replicate 20 True) oks

-- | REV-D2 at the prompt: a weak entry is refused with the reason and
-- asked again; a strong one is confirmed by the second entry; three weak
-- entries give nothing; a confirmation that differs starts over; an empty
-- entry gives a generated passphrase that is shown once and typed back;
-- three wrong confirmations give nothing.  What is said never holds a
-- typed passphrase.
testChooseNewPassphrase :: IO Bool
testChooseNewPassphrase = do
    (asked1, prompt1) <- scriptedPrompt [Just "x", Just sixWords, Just sixWords]
    said1 <- newIORef []
    r1 <- chooseNewPassphrase 3 prompt1 no (record said1)
    n1 <- readIORef asked1
    l1 <- readIORef said1
    v1 <- traverse toByteString r1
    a <- assertEq "a weak entry is refused and asked again" (Just (C8.pack sixWords), 3) (v1, n1)
    b <- assertEq "the refusal gives the reason and the remedy, never the entry" True
        (any ("too short" `isInfixOf`) l1 && any ("generated passphrase" `isInfixOf`) l1
            && not (any (sixWords `isInfixOf`) l1))
    (asked2, prompt2) <- scriptedPrompt (replicate 3 (Just "x"))
    r2 <- chooseNewPassphrase 3 prompt2 no (const (pure ()))
    n2 <- readIORef asked2
    c <- assertEq "three weak entries give no passphrase" (True, 3) (isNothingV r2, n2)
    (asked3, prompt3) <- scriptedPrompt [Just sixWords, Just "another phrase entirely", Just "x"]
    r3 <- chooseNewPassphrase 3 prompt3 no (const (pure ()))
    n3 <- readIORef asked3
    -- The differing confirmation uses one attempt, the weak "x" the next;
    -- the fourth prompt gives nothing.
    d <- assertEq "a confirmation that differs starts over" (True, 4) (isNothingV r3, n3)
    -- The generated passphrase: the second entry is what was said, as a
    -- user who wrote the phrase down types it.
    said4 <- newIORef []
    count4 <- newIORef (0 :: Int)
    let prompt4 = do
            k <- atomicModifyIORef' count4 (\n -> (n + 1, n))
            if k == 0
                then pure (Just GeneratePassphrase)
                else do
                    l <- readIORef said4
                    typed (generatedPhrase l)
    r4 <- chooseNewPassphrase 3 prompt4 no (record said4)
    l4 <- readIORef said4
    e <- case r4 of
        Nothing -> assertEq "an empty entry gives the generated passphrase" True False
        Just pw -> do
            bytes <- toByteString pw
            assertEq "an empty entry gives the generated passphrase, shown once"
                (True, 1, True)
                (C8.pack (generatedPhrase l4) == bytes
                    , length (filter ("Generated passphrase" `isInfixOf`) l4)
                    , passesBytes bytes)
    -- A generated passphrase that is never typed back correctly: shown
    -- again on each of the three confirmations, then nothing.
    said5 <- newIORef []
    count5 <- newIORef (0 :: Int)
    let prompt5 = do
            k <- atomicModifyIORef' count5 (\n -> (n + 1, n))
            if k == 0 then pure (Just GeneratePassphrase) else typed "not the phrase"
    r5 <- chooseNewPassphrase 3 prompt5 no (record said5)
    l5 <- readIORef said5
    n5 <- readIORef count5
    f <- assertEq "three wrong confirmations of a generated passphrase give nothing" (True, 4, 3)
        (isNothingV r5, n5, length (filter ("Generated passphrase" `isInfixOf`) l5))
    g <- assertEq "the phrase has a line of its own and no line passes 80 columns" (True, [])
        ( any (\l -> dropWhile (== ' ') l == generatedPhrase l4) l4
        , filter ((> 80) . length) (l4 ++ identityStorePassphraseGuidance) )
    pure (and [a, b, c, d, e, f, g])

-- | D25-26: a weak passphrase in the passphrase file is accepted (with a
-- warning) and the start goes on; an empty file is still fatal.
testWeakPassphraseFile :: FilePath -> IO Bool
testWeakPassphraseFile dir = do
    let weakPw = dir </> "weak-passphrase"
        weakStore = dir </> "weak-identity.store"
        emptyPw = dir </> "empty-passphrase"
        emptyStore = dir </> "empty-identity.store"
    C8.writeFile weakPw "x\n"
    C8.writeFile emptyPw "\n"
    mapM_ (`setFileMode` (ownerReadMode `unionFileModes` ownerWriteMode)) [weakPw, emptyPw]
    good <- currentOptions
    let start store pw = do
            setOptions good { optIdentityStore = Just store, optPassphraseFile = Just pw }
            cfg <- newDefaultAppConfig
            r <- try (initializePersistentIdentity cfg) :: IO (Either ExitCode IdentityKey)
            setOptions good
            (,) (either (const False) (const True) r) <$> doesFileExist store
    a <- assertEq "a weak passphrase file makes the store and the start goes on" (True, True)
        =<< start weakStore weakPw
    b <- assertEq "an empty passphrase file is still fatal" (False, False) =<< start emptyStore emptyPw
    let warning = fileWeakWarning (WeakTooShort 1)
    c <- assertEq "the warning gives the reason, no length or passphrase" (True, False)
        ("too short" `isInfixOf` warning, any (`elem` ['0' .. '9']) warning)
    pure (a && b && c)

-- | D25-25: only a yes accepts a weak typed passphrase; it is then typed
-- again.  An empty entry is never a weak passphrase.
testWeakAccepted :: IO Bool
testWeakAccepted = do
    (asked, prompt) <- scriptedPrompt [Just "1234", Just "1234"]
    r <- chooseNewPassphrase 3 prompt (const (pure True)) (const (pure ()))
    v <- traverse toByteString r
    n <- readIORef asked
    a <- assertEq "yes accepts 1234, confirmed by the second entry" (Just "1234", 2) (v, n)
    (_, prompt') <- scriptedPrompt [Just "1234", Just "1234"]
    said <- newIORef (0 :: Int)
    r' <- chooseNewPassphrase 1 prompt' (const (atomicModifyIORef' said (\k -> (k + 1, False)))) (const (pure ()))
    k <- readIORef said
    b <- assertEq "no refuses, and was asked once" (True, 1) (isNothingV r', k)
    (_, empty) <- scriptedPrompt [Just ""]
    r'' <- chooseNewPassphrase 1 empty (const (ioError (userError "asked"))) (const (pure ()))
    c <- assertEq "an empty entry is not asked about" True (isNothingV r'')
    d <- assertEq "only y or yes is a yes (Enter is no)" [False, False, False, True, True]
        (map isYes ["", "n", "maybe", "y", "Yes"])
    pure (a && b && c && d)

-- | REV-08 at the start: a wrong passphrase at the prompt is asked again
-- and changes nothing; the right one unlocks the same identity (no
-- reset); three wrong entries stop the start after three prompts and
-- leave the store file as it was.
testWrongPassphraseRetry :: FilePath -> FilePath -> IO Bool
testWrongPassphraseRetry pwPath storePath = do
    good <- currentOptions
    right <- C8.takeWhile (/= '\n') <$> BS.readFile pwPath
    before <- BS.readFile storePath
    let rightText = C8.unpack right
    (asked, prompt) <- scriptedPrompt [Just "", Just "wrong one", Just rightText]
    setOptions good { optPassphraseFile = Nothing }
    cfg <- newDefaultAppConfig
    ik <- initializePersistentIdentityWith cfg (Just prompt)
    n <- readIORef asked
    after <- BS.readFile storePath
    a <- assertEq "an empty entry, a wrong one, then the right one unlock after three prompts"
        (3, before) (n, after)
    setOptions good
    cfgFile <- newDefaultAppConfig
    ikFile <- initializePersistentIdentity cfgFile
    b <- assertEq "the unlocked identity is the store's (no reset)" (ikEd25519Public ikFile) (ikEd25519Public ik)
    (asked', prompt') <- scriptedPrompt (replicate 3 (Just "wrong"))
    setOptions good { optPassphraseFile = Nothing }
    cfg2 <- newDefaultAppConfig
    result <- try (initializePersistentIdentityWith cfg2 (Just prompt')) :: IO (Either ExitCode IdentityKey)
    n' <- readIORef asked'
    after' <- BS.readFile storePath
    setOptions good
    c <- assertEq "three wrong entries stop the start after three prompts" (True, 3)
        (either (/= ExitSuccess) (const False) result, n')
    d <- assertEq "the store file is unchanged by a refused start" before after'
    pure (and [a, b, c, d])

no :: PassphraseWeakness -> IO Bool
no _ = pure False
