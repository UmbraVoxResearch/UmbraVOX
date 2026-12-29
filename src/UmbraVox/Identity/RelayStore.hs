-- SPDX-License-Identifier: Apache-2.0
-- | The relay section of the identity store (payload version 13): the state
-- of "UmbraVox.App.RelayPick" and its strict encoding.
--
-- > knownCount (1) || per relay: hostLen (1) || host || port (2) || key (32) || announce (32)
-- >                              || sources (1) || first (8) || last (8)
-- > || drawn (1: 0 or 1) [ || key (32) || drawn (8) || until (8)
-- >                        || failing (1) [ || since (8) || days (1) || lastDay (8) ] ]
-- > || drawCount (1) || time (8)*
-- > || forbiddenCount (1) || key (32)*
-- > || firstSources (1) || signerCount (1) || signer (32)* || redrawn (1)
-- > || codeCount (1) || per code: signer (32) || sequence (8) || expires (8)
-- > || standby (1) [ || key (32) ]
-- > || ownRun (1) [ || since (8) || last (8) || days (1) ] || spareRun (1) [ ... ]
-- > || away (1) || back (1) [ || since (8) ]
--
-- Each relay ends with @teller (32) || proved (1) || claimCount (1) || per
-- claim: hostLen (1) || host || port (2)@.
--
-- Version 12 has no days in a run.  Version 11 has neither these relay
-- fields nor the last three lines.  Both are read, not written by a save.
--
-- A set of sources is one bit per source, in the order of the type.
module UmbraVox.Identity.RelayStore
    ( encodeRelayState
    , decodeRelayState
    , encodeRelayStateV12
    , decodeRelayStateV12
    , encodeRelayStateV11
    , decodeRelayStateV11
    ) where

import Control.Monad (replicateM)
import Data.Bits (setBit, testBit)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word64)

import UmbraVox.App.RelayPick
import UmbraVox.Identity.Bootstrap (Get(..), big, bytesG, countG, guardG, numberG, shortBytes, shortG)

-- | Unchecked: the caller refuses a state that is not 'relayStateValid'.
encodeRelayState :: RelayState -> ByteString
encodeRelayState = encodePair (big 1 . fromIntegral . rnDays)

-- | The layout of version 12, for the tests of reading it.
encodeRelayStateV12 :: RelayState -> ByteString
encodeRelayStateV12 = encodePair (const BS.empty)

encodePair :: (Run -> ByteString) -> RelayState -> ByteString
encodePair days st =
    encodeWith claims st
        <> optional id (rsStandby st)
        <> watch (rsWatch st)
  where
    claims k = krTeller k <> flag (krProved k) <> counted address (krClaims k)
    address (host, port) = shortBytes (C8.pack host) <> big 2 (fromIntegral port)
    watch w = optional run (waOwn w) <> optional run (waSpare w) <> flag (waAway w)
        <> optional (big 8) (waBack w)
    run x = big 8 (rnSince x) <> big 8 (rnLast x) <> days x

-- | The layout of version 11, for the tests of reading it.
encodeRelayStateV11 :: RelayState -> ByteString
encodeRelayStateV11 = encodeWith (const BS.empty)

encodeWith :: (KnownRelay -> ByteString) -> RelayState -> ByteString
encodeWith further st =
    counted known (rsKnown st)
        <> optional drawn (rsDrawn st)
        <> counted (big 8) (rsDraws st)
        <> counted id (rsForbidden st)
        <> sources (rsFirstSources st)
        <> counted id (rsFirstSigners st)
        <> flag (rsRedrawn st)
        <> counted code (rsCodes st)
  where
    known k = shortBytes (C8.pack (krHost k)) <> big 2 (fromIntegral (krPort k)) <> krKey k <> krAnnounce k
        <> sources (krSources k) <> big 8 (krFirst k) <> big 8 (krLast k) <> further k
    drawn d = drKey d <> big 8 (drDrawn d) <> big 8 (drUntil d) <> optional failing (drFailing d)
    failing f = big 8 (flSince f) <> big 1 (fromIntegral (flDays f)) <> big 8 (flLastDay f)
    code c = hcSigner c <> big 8 (hcSequence c) <> big 8 (hcExpires c)

counted :: (a -> ByteString) -> [a] -> ByteString
counted f xs = big 1 (fromIntegral (length xs)) <> foldMap f xs

flag :: Bool -> ByteString
flag b = BS.singleton (if b then 1 else 0)

optional :: (a -> ByteString) -> Maybe a -> ByteString
optional f = maybe (flag False) (\x -> flag True <> f x)

sources :: [RelaySource] -> ByteString
sources = BS.singleton . foldl (\w s -> setBit w (fromEnum s)) 0

-- | The state at the start of @bs@ and what follows it; 'Nothing' when it is
-- truncated, malformed or out of bounds.
decodeRelayState, decodeRelayStateV12, decodeRelayStateV11 :: ByteString -> Maybe (RelayState, ByteString)
decodeRelayState = checked (stateG (countG 1))
decodeRelayStateV12 = checked (stateG (pure 0))
decodeRelayStateV11 = checked (baseG (pure unclaimed))

checked :: Get RelayState -> ByteString -> Maybe (RelayState, ByteString)
checked get bs = do
    r@(st, _) <- runGet get bs
    if relayStateValid st then Just r else Nothing

-- | With what reads the days of a run.
stateG :: Get Int -> Get RelayState
stateG days = do
    st <- baseG claimsG
    standby <- optionalG (bytesG 32)
    watch <- watchG days
    pure st { rsStandby = standby, rsWatch = watch }

-- | What version 11 holds; the standby and the watch are empty.
baseG :: Get (KnownRelay -> KnownRelay) -> Get RelayState
baseG further = RelayState
    <$> countedG (maxKnownRelays + maxEnteredRelays) (knownG further)
    <*> optionalG drawnG
    <*> countedG maxPastDraws word
    <*> countedG maxForbiddenRelays (bytesG 32)
    <*> sourcesG
    <*> countedG maxHeldCodes (bytesG 32)
    <*> flagG
    <*> countedG maxHeldCodes (HeldCode <$> bytesG 32 <*> word <*> word)
    <*> pure Nothing
    <*> pure noWatch

watchG :: Get Int -> Get Watch
watchG days = Watch <$> optionalG runG <*> optionalG runG <*> flagG <*> optionalG word
  where
    runG = Run <$> word <*> word <*> days

-- | What a relay of version 11 lacks.
unclaimed :: KnownRelay -> KnownRelay
unclaimed k = k { krTeller = BS.replicate 32 0, krProved = False, krClaims = [] }

claimsG :: Get (KnownRelay -> KnownRelay)
claimsG = do
    teller <- bytesG 32
    proved <- flagG
    claims <- countedG maxRelayClaims ((,) . C8.unpack <$> shortG <*> (fromIntegral <$> numberG 2))
    pure (\k -> k { krTeller = teller, krProved = proved, krClaims = claims })

word :: Get Word64
word = numberG 8

countedG :: Int -> Get a -> Get [a]
countedG most item = do
    n <- countG 1
    guardG (n <= most)
    replicateM n item

flagG :: Get Bool
flagG = do
    n <- countG 1
    guardG (n <= 1)
    pure (n == 1)

optionalG :: Get a -> Get (Maybe a)
optionalG item = flagG >>= \present -> if present then Just <$> item else pure Nothing

sourcesG :: Get [RelaySource]
sourcesG = do
    n <- countG 1
    guardG (n < 2 ^ (fromEnum (maxBound :: RelaySource) + 1))
    pure [ s | s <- [minBound .. maxBound], testBit n (fromEnum s) ]

knownG :: Get (KnownRelay -> KnownRelay) -> Get KnownRelay
knownG further = do
    k <- KnownRelay . C8.unpack
        <$> shortG
        <*> (fromIntegral <$> numberG 2)
        <*> bytesG 32
        <*> bytesG 32
        <*> sourcesG
        <*> word
        <*> word
        <*> pure BS.empty
        <*> pure False
        <*> pure []
    ($ k) <$> further

drawnG :: Get DrawnRelay
drawnG = DrawnRelay <$> bytesG 32 <*> word <*> word <*> optionalG failingG

failingG :: Get Failing
failingG = Failing <$> word <*> countG 1 <*> word
