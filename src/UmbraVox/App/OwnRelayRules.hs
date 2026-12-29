-- SPDX-License-Identifier: Apache-2.0
-- | The pure decisions behind "UmbraVox.App.OwnRelay": what is heard from
-- whom, what one round does with it, what is worth writing to the store,
-- which failure counts and what became of an entry code.
module UmbraVox.App.OwnRelayRules
    ( Hint
    , helperSource
    , helperHints
    , announcedHints
    , contactHints
    , applyHints
    , answerOrder
    , addressText
    , Round(..)
    , roundDecision
    , worthSaving
    , countsAsFailure
    , CodeResult(..)
    , takeCode
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (elemIndex, intercalate, nubBy, sortOn)
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Numeric (showHex)

import UmbraVox.App.RelayPick
import UmbraVox.Identity.Bootstrap (AddressClass(..), Entry(..), classifyHost)
import UmbraVox.Identity.EntryCode
    (CodeStanding(..), EntryCode(..), EntryImport(..), EntryRelay(..), judgeEntryCode, takeEntryCode)
import UmbraVox.Network.LiveRelay.Client (RelayError(..))
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry(..), RelayEntry(..))

type Hint = (RelaySource, Heard)

public :: String -> Bool
public = (== Just PublicAddress) . classifyHost

-- | An address of the local network itself; a name is not one.
localAddress :: String -> Bool
localAddress = (== Just PrivateAddress) . classifyHost

-- | The standing of what the relay with @key@ names: never more than
-- 'FromRelay', and never more than the teller's own, so that the relay of a
-- link cannot choose the own relay (D25-78).  @chosen@: the relays of the
-- settings and ticks.  A teller nobody knows counts as a contact's.
helperSource :: [ByteString] -> RelayState -> ByteString -> RelaySource
helperSource chosen st key
    | key `elem` chosen = FromRelay
    | otherwise = case [ s | k <- rsKnown st, krKey k == key, s <- take 1 (krSources k) ] of
        (s : _) -> max FromRelay s
        [] -> FromContact

-- | What a relay's HELPERS_ARE says, with the standing 'helperSource' gave.  A relay on a public address, or known by
-- a name, may name public addresses only, so that it cannot send the app into the local
-- network; a relay that is itself local (own network, lab) may name local ones.
helperHints :: RelaySource -> RelayEntry -> [HelperEntry] -> [Hint]
helperHints source teller = oneHostPerKey . filter allowed . map hint
  where
    hint e = (source, Heard (addressText (heAddress e)) (hePort e) (heRelayKey e)
                               (fromMaybe (BS.replicate 32 0) (heAnnounceKey e)))
    allowed (_, h) = public (hdHost h) || (localAddress (reHost teller) && localAddress (hdHost h))

addressText :: ByteString -> String
addressText a
    | BS.length a == 4 = intercalate "." (map show (BS.unpack a))
    | otherwise = intercalate ":" [ showHex g "" | g <- groups (map fromIntegral (BS.unpack a)) ]
  where
    groups :: [Int] -> [Int]
    groups (h : l : rest) = (h * 256 + l) : groups rest
    groups _ = []

-- | The hints in the order the answer named them, which is what the bound
-- on new ones per answer goes by.
answerOrder :: [HelperEntry] -> [Hint] -> [Hint]
answerOrder entries = sortOn (\(_, h) -> elemIndex (hdKey h) (map heRelayKey entries))

-- | Relays announced in the DHT: anybody may announce, so public only; a name
-- is checked when it is resolved.
announcedHints :: [RelayEntry] -> [Hint]
announcedHints es = oneHostPerKey
    [ (FromDHT, heardEntry e) | e <- es, classifyHost (reHost e) `elem` [Just PublicAddress, Just NamedHost]
    , rePort e >= 1, rePort e <= 65535 ]

-- | Relays contacts and links name.
contactHints :: [RelayEntry] -> [Hint]
contactHints es = oneHostPerKey [ (FromContact, heardEntry e) | e <- es, rePort e >= 1, rePort e <= 65535 ]

heardEntry :: RelayEntry -> Heard
heardEntry e = Heard (reHost e) (fromIntegral (rePort e)) (reKey e) (BS.replicate 32 0)

-- | One answer per key and source, the same one whatever the order, so that
-- two claims never move an entry back and forth.
oneHostPerKey :: [Hint] -> [Hint]
oneHostPerKey = nubBy sameKey . sortOn (\(_, h) -> (hdKey h, hdHost h, hdPort h))
  where
    sameKey (_, a) (_, b) = hdKey a == hdKey b

applyHints :: Word64 -> [Hint] -> RelayState -> RelayState
applyHints now hints st = foldl (\s (src, h) -> hearRelay now src h s) st hints

data Round = Round
    { rdEnv    :: !Env
    , rdDice   :: !Dice
    , rdHints  :: ![Hint]
    , rdChoose :: !Bool    -- ^ 'False': only note what was heard
    }

roundDecision :: Round -> RelayState -> Decision
roundDecision r st
    | rdChoose r = decide (rdEnv r) (rdDice r) noted
    | otherwise = Decision noted NoRelay Nothing
  where
    noted = dropStale now (applyHints now (rdHints r) st)
    now = envNow (rdEnv r)

-- | Whether the difference is worth a write: hearing of a known relay again
-- on the same day is not.
worthSaving :: RelayState -> RelayState -> Bool
worthSaving old new = byDay old /= byDay new
  where
    byDay st = st { rsKnown = [ k { krLast = krLast k `div` 86400 } | k <- rsKnown st ] }

-- | Whether a relay failed: a refusal is an answer, so the relay is there.
countsAsFailure :: RelayError -> Bool
countsAsFailure e = case e of
    RelayRefusedWith _ -> False
    _ -> True

-- | What became of an entry code.
data CodeResult
    = CodeTaken !Int !Bool   -- ^ usable relays; 'True' when all are local addresses
    | CodeNothingUsable
    | CodeExpired
    | CodeUnreadable
    | CodeFromFuture         -- ^ issued in the future: check the computer's clock
    | CodeSuperseded         -- ^ a newer code of this signer was taken before
    | CodeNotSaved
    deriving stock (Eq, Show)

-- | The state changes only for 'CodeTaken'.  @own@: this app's relay keys.
takeCode :: Word64 -> [ByteString] -> EntryCode -> RelayState -> (CodeResult, RelayState)
takeCode now own c st
    | eiExpired judged = (CodeExpired, st)
    | eiNotYetValid judged = (CodeFromFuture, st)
    | eiStanding judged == CodeOlder = (CodeSuperseded, st)
    | otherwise = case takeEntryCode now c st of
        Just (_, new) | n <- usableCount new, n > 0 -> (CodeTaken n (eiOnlyLocal judged), new)
        _ -> (CodeNothingUsable, st)
  where
    judged = judgeEntryCode now (rsCodes st) c
    keys = map (enKey . erEntry) (ecRelays c)
    usableCount new = length
        [ () | k <- rsKnown new, krKey k `elem` keys, FromEntryCode `elem` krSources k
             , krKey k `notElem` own, krKey k `notElem` rsForbidden new ]
