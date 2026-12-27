-- SPDX-License-Identifier: Apache-2.0
-- | The relay section of the identity store (payload version 11): the state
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
--
-- A set of sources is one bit per source, in the order of the type.
module UmbraVox.Identity.RelayStore
    ( encodeRelayState
    , decodeRelayState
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
encodeRelayState st =
    counted known (rsKnown st)
        <> optional drawn (rsDrawn st)
        <> counted (big 8) (rsDraws st)
        <> counted id (rsForbidden st)
        <> sources (rsFirstSources st)
        <> counted id (rsFirstSigners st)
        <> flag (rsRedrawn st)
        <> counted code (rsCodes st)
  where
    counted f xs = big 1 (fromIntegral (length xs)) <> foldMap f xs
    known k = shortBytes (C8.pack (krHost k)) <> big 2 (fromIntegral (krPort k)) <> krKey k <> krAnnounce k
        <> sources (krSources k) <> big 8 (krFirst k) <> big 8 (krLast k)
    drawn d = drKey d <> big 8 (drDrawn d) <> big 8 (drUntil d) <> optional failing (drFailing d)
    failing f = big 8 (flSince f) <> big 1 (fromIntegral (flDays f)) <> big 8 (flLastDay f)
    code c = hcSigner c <> big 8 (hcSequence c) <> big 8 (hcExpires c)

flag :: Bool -> ByteString
flag b = BS.singleton (if b then 1 else 0)

optional :: (a -> ByteString) -> Maybe a -> ByteString
optional f = maybe (flag False) (\x -> flag True <> f x)

sources :: [RelaySource] -> ByteString
sources = BS.singleton . foldl (\w s -> setBit w (fromEnum s)) 0

-- | The state at the start of @bs@ and what follows it; 'Nothing' when it is
-- truncated, malformed or out of bounds.
decodeRelayState :: ByteString -> Maybe (RelayState, ByteString)
decodeRelayState bs = do
    r@(st, _) <- runGet stateG bs
    if relayStateValid st then Just r else Nothing

stateG :: Get RelayState
stateG = RelayState
    <$> countedG (maxKnownRelays + maxEnteredRelays) knownG
    <*> optionalG drawnG
    <*> countedG maxPastDraws word
    <*> countedG maxForbiddenRelays (bytesG 32)
    <*> sourcesG
    <*> countedG maxHeldCodes (bytesG 32)
    <*> flagG
    <*> countedG maxHeldCodes (HeldCode <$> bytesG 32 <*> word <*> word)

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

knownG :: Get KnownRelay
knownG = KnownRelay . C8.unpack
    <$> shortG
    <*> (fromIntegral <$> numberG 2)
    <*> bytesG 32
    <*> bytesG 32
    <*> sourcesG
    <*> word
    <*> word

drawnG :: Get DrawnRelay
drawnG = DrawnRelay <$> bytesG 32 <*> word <*> word <*> optionalG failingG

failingG :: Get Failing
failingG = Failing <$> word <*> countG 1 <*> word
