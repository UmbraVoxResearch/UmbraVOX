-- SPDX-License-Identifier: Apache-2.0
-- | The identity-store passphrase policy (owner decision REV-D2 of
-- 2026-12-19, review R05).
--
-- This module judges a new passphrase; it does not decide (D25-25, D25-26):
-- a weak one is accepted after a question, or with a warning from a
-- passphrase file.  Weak: below 'minPassphraseBits' estimated strength, or a
-- common password or an obvious pattern whatever its estimate.  'generateStorePassphrase' is the local
-- alternative that is offered instead.  An existing store's passphrase
-- is never judged again: it already protects the store, and the remedy
-- for a wrong entry is to enter it again, never a reset.
--
-- The estimate is a floor against the choices an offline attacker tries
-- first (a common list, whole-string patterns, dictionary words, runs),
-- in tenths of a bit with every class rounded down.  A dictionary word is
-- a run of letter bytes in any script, not only ASCII.  The estimate is a
-- heuristic, not a measure: a sentence from a book passes it.  The
-- derivation stays the single fast hash of T15, so a passphrase that
-- passes is still guessable offline at hash speed: threat model row A02b.
module UmbraVox.Identity.Passphrase
    ( PassphraseVerdict(..)
    , PassphraseWeakness(..)
    , assessPassphrase
    , passphraseStrengthBits
    , minPassphraseBits
    , minPassphraseChars
    , weaknessText
    , passphraseRemedy
    , passphraseFileRemedy
    , generateStorePassphrase
    , generatedPassphraseWords
    , passphraseBytes
    , oldForm
    ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

import UmbraVox.Crypto.BIP39 (generatePassphrase)
import UmbraVox.Crypto.SecureBytes (SecureBytes, fromByteString)

-- | The bytes of a typed passphrase: its UTF-8.
passphraseBytes :: String -> IO SecureBytes
passphraseBytes = fromByteString . TE.encodeUtf8 . T.pack

-- | What earlier versions made of typed characters: one byte each, the low
-- one, so other letters than Latin ones lost most of themselves.  'Nothing'
-- when that is the same bytes (ASCII) or @bytes@ are no UTF-8.  A store that
-- opens only with this form is written again with @bytes@.
oldForm :: BS.ByteString -> Maybe BS.ByteString
oldForm bytes = case TE.decodeUtf8' bytes of
    Right text | old <- C8.pack (T.unpack text), old /= bytes -> Just old
    _ -> Nothing

-- | The floor.  At the MVP's single HKDF-SHA256 per guess (about a
-- thousand million guesses per second on one GPU) 60 bits is about
-- thirty years on one device; T15's slow derivation is what closes the
-- gap after the MVP (M36E.BF.17).
minPassphraseBits :: Int
minPassphraseBits = 60

-- | The floor in tenths of a bit (every estimate is an 'Int' in tenths).
minPassphraseTenths :: Int
minPassphraseTenths = 10 * minPassphraseBits

-- | Below this many bytes a passphrase is refused without an estimate.
minPassphraseChars :: Int
minPassphraseChars = 12

-- | The words of a generated passphrase: eight words of the 2048-word
-- BIP39 list are 88 bits, 28 above the floor.
generatedPassphraseWords :: Int
generatedPassphraseWords = 8

-- | One dictionary word of the phrase model, in tenths: log2 2048 = 11.
wordTenths :: Int
wordTenths = 110

-- | One pattern character (the third of a run, the fourth of a
-- sequence): about one bit.
patternTenths :: Int
patternTenths = 10

data PassphraseWeakness
    = WeakTooShort !Int
    -- ^ The byte count, below 'minPassphraseChars'.
    | WeakCommon
    -- ^ A common password, with or without trailing digits, or a whole
    -- string of one repeated byte or one consecutive sequence.
    | WeakLowBits !Int
    -- ^ The estimate in bits, below 'minPassphraseBits'.
    deriving stock (Show, Eq)

data PassphraseVerdict
    = PassphraseStrong !Int
    -- ^ The estimate in bits, at or above the floor.
    | PassphraseWeak !PassphraseWeakness
    deriving stock (Show, Eq)

-- | Judge a passphrase for a new store.
assessPassphrase :: BS.ByteString -> PassphraseVerdict
assessPassphrase pw
    | n < minPassphraseChars = PassphraseWeak (WeakTooShort n)
    | isCommonPassword pw = PassphraseWeak WeakCommon
    | tenths < minPassphraseTenths = PassphraseWeak (WeakLowBits (tenths `div` 10))
    | otherwise = PassphraseStrong (tenths `div` 10)
  where
    n = BS.length pw
    tenths = passphraseStrengthTenths pw

-- | The estimated strength in bits ('passphraseStrengthTenths' rounded
-- down).
passphraseStrengthBits :: BS.ByteString -> Int
passphraseStrengthBits pw = passphraseStrengthTenths pw `div` 10

-- | The estimate: the cheaper of the random-character model and the
-- phrase model, since a passphrase of words cannot be told from one of
-- random letter runs.
passphraseStrengthTenths :: BS.ByteString -> Int
passphraseStrengthTenths pw = min (randomTenths pw) (phraseTenths pw)

-- | The random-character model: every byte contributes its class, except
-- the third of a run of equal bytes, the fourth of a consecutive
-- sequence and the second of a run of bytes at or above 0x80 (one
-- character of another script is several such bytes: a word taken from a
-- list, not random bytes), which count as one bit (a pattern an attacker
-- enumerates first).
randomTenths :: BS.ByteString -> Int
randomTenths = go 0 0 0 0 0 0
  where
    -- acc, previous byte, run of equal bytes, consecutive steps,
    -- direction, bytes at or above 0x80 so far in the current run
    go :: Int -> Word8 -> Int -> Int -> Int -> Int -> BS.ByteString -> Int
    go !acc _ _ _ _ _ rest
        | BS.null rest = acc
    go !acc prev same steps dir high rest =
        let c = BS.head rest
            step = stepOf c prev
            same' = if c == prev then same + 1 else 1
            steps' = if steps > 0 && step == dir then steps + 1 else abs step
            high' = if c >= 128 then high + 1 else 0
            bits =
                if same' >= 3 || steps' >= 3 || high' >= 2
                    then patternTenths
                    else classTenths c
        in go (acc + bits) c same' steps' step high' (BS.tail rest)

-- | The phrase model: a run of three or more letter bytes counts as one
-- dictionary word, two as two random letters, one as one; every other
-- byte counts as in the random model, without pattern credit.  A letter
-- byte is an ASCII letter or any byte at or above 0x80, so a word in
-- every script is one run of one word whatever its encoding (UTF-8 in a
-- passphrase file, or one truncated byte per character from the prompt).
-- Counted by byte class alone such a word was 7 bits a byte: one accent
-- turned a refused four-word phrase into an accepted one (review B1,
-- 2026-12-19).  A non-letter character of another script (punctuation,
-- an emoji) thereby joins the run, which only lowers the estimate.
phraseTenths :: BS.ByteString -> Int
phraseTenths = go 0
  where
    go !acc rest
        | BS.null rest = acc
        | isLetterByte (BS.head rest) =
            let (run, tail') = BS.span isLetterByte rest
            in go (acc + runTenths (BS.length run)) tail'
        | otherwise =
            let (run, tail') = BS.span (not . isLetterByte) rest
            in go (acc + sum (map classTenths (BS.unpack run))) tail'

runTenths :: Int -> Int
runTenths n
    | n >= 3 = wordTenths
    | n == 2 = 94
    | otherwise = 47

-- | Bits of a byte's class in tenths, log2 of the class size rounded
-- down: lower 26, upper 26, digit 10, symbol 33 (printable ASCII apart
-- from letters, digits and space), high 128 (a byte at or above 0x80;
-- one UTF-8 character is several).  A space is a separator: about three
-- choices.
classTenths :: Word8 -> Int
classTenths c
    | c >= 97 && c <= 122 = 47
    | c >= 65 && c <= 90 = 47
    | c >= 48 && c <= 57 = 33
    | c == 32 = 20
    | c >= 128 = 70
    | otherwise = 50

-- | A letter byte of the phrase model: an ASCII letter, or any byte at or
-- above 0x80 (a character of another script in UTF-8, or of the prompt's
-- truncated encoding).  The run is what makes a word: see 'phraseTenths'.
isLetterByte :: Word8 -> Bool
isLetterByte c =
    c >= 128 || (c >= 97 && c <= 122) || (c >= 65 && c <= 90)

-- | +1 or -1 when @c@ follows @prev@ consecutively, else 0.
stepOf :: Word8 -> Word8 -> Int
stepOf c prev
    | diff == 1 = 1
    | diff == -1 = -1
    | otherwise = 0
  where
    diff = fromIntegral c - fromIntegral prev :: Int

-- | The classic most-guessed passwords (lowercase); one of them with
-- trailing digits counts as common too.  Most of them are refused by the
-- estimate as well; the list gives the clearer reason.
commonPasswords :: [String]
commonPasswords =
    [ "password", "passwort", "passphrase", "p@ssw0rd", "passw0rd"
    , "123456", "12345678", "123456789", "1234567890", "123123", "000000"
    , "qwerty", "qwertyuiop", "qwertz", "azerty", "qazwsx", "1q2w3e4r"
    , "letmein", "welcome", "admin", "root", "login", "iloveyou", "monkey"
    , "dragon", "sunshine", "princess", "football", "baseball", "superman"
    , "batman", "trustno1", "master", "shadow", "michael", "jennifer"
    , "charlie", "freedom", "whatever", "starwars", "hello", "abcdef"
    , "abc123", "aaaaaa", "umbravox", "correcthorsebatterystaple"
    ]

-- | A common password (case-insensitive, trailing digits ignored), or a
-- whole string of one repeated byte or of one consecutive sequence.
isCommonPassword :: BS.ByteString -> Bool
isCommonPassword pw =
    base `elem` commonPasswords || isOneRun pw || isOneSequence pw
  where
    base = map toLowerAscii (dropTrailingDigits (C8.unpack pw))

toLowerAscii :: Char -> Char
toLowerAscii c
    | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
    | otherwise = c

dropTrailingDigits :: String -> String
dropTrailingDigits = reverse . dropWhile (\c -> c >= '0' && c <= '9') . reverse

isOneRun :: BS.ByteString -> Bool
isOneRun pw = not (BS.null pw) && BS.all (== BS.head pw) pw

isOneSequence :: BS.ByteString -> Bool
isOneSequence pw = case steps of
    (first : _) -> first /= 0 && all (== first) steps
    [] -> False
  where
    steps = [stepOf c p | (p, c) <- zip (BS.unpack pw) (BS.unpack (BS.drop 1 pw))]

-- | The weakness in the words shown to the user.
weaknessText :: PassphraseWeakness -> String
weaknessText (WeakTooShort n) =
    "too short, " ++ show n ++ " characters where the minimum is "
    ++ show minPassphraseChars
weaknessText WeakCommon = "a common password or an obvious pattern"
weaknessText (WeakLowBits bits) =
    "about " ++ show bits ++ " bits of estimated strength where the minimum is "
    ++ show minPassphraseBits ++ " (a run of three or more letters counts as one word)"

-- | What to do instead, at the interactive prompt.
passphraseRemedy :: String
passphraseRemedy =
    "Leave the entry empty to get a generated passphrase, or type at least six"
    ++ " random words, or 16 or more random characters mixing letters with"
    ++ " digits or symbols; never a phrase you have read or used."

-- | What to do instead, when the passphrase comes from a file.
passphraseFileRemedy :: String
passphraseFileRemedy =
    "Put at least six random words, or 16 or more random characters mixing"
    ++ " letters with digits or symbols, in the passphrase file; or start with an"
    ++ " interactive terminal and leave the entry empty to get a generated one."

-- | A passphrase for a new store: 'generatedPassphraseWords' words of
-- the BIP39 list drawn from the project's CSPRNG (88 bits).  The words
-- pass through a 'String' ('UmbraVox.Crypto.BIP39.generatePassphrase',
-- TODO M15.6) before they are copied into the returned buffer; the caller
-- shows the phrase once and never writes it anywhere.
generateStorePassphrase :: IO SecureBytes
generateStorePassphrase =
    fromByteString . C8.pack =<< generatePassphrase generatedPassphraseWords
