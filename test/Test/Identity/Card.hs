-- SPDX-License-Identifier: Apache-2.0
-- | Contact cards (owner decision 2026-12-18; doc/recovery/CONTACT-CARD.md):
-- signed, strict, bounded, and a card signature is never valid without its
-- domain label.
module Test.Identity.Card (runTests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import Test.Util (assertEq)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..), generateIdentityKey)
import UmbraVox.Identity.Card
import UmbraVox.Identity.Pin (InvEndpoint(..), identityFingerprint, toHex)

runTests :: IO Bool
runTests = do
    putStrLn "Identity.Card"
    putStrLn (replicate 40 '-')
    ik <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    edSec <- toByteString (ikEd25519Secret ik)
    let token = BS.replicate 16 5
        eps = [InvEndpoint "198.51.100.7" 7853, InvEndpoint "card.example" 443]
    mCard <- signContactCard edSec (ikX25519Public ik) token (Just "Alice") eps
    case mCard of
        Nothing -> putStrLn "  FAIL: signContactCard" >> pure False
        Just card -> and <$> sequence
            [ testRoundTrip ik card
            , testTamper card
            , testLabelRequired edSec card
            , testBounds edSec ik token
            ]

-- | Encode, decode and the URI give back the card; its fingerprint is the
-- identity's.
testRoundTrip :: IdentityKey -> ContactCard -> IO Bool
testRoundTrip ik card = do
    Just bs <- pure (encodeContactCard card)
    Just uri <- pure (contactCardURI card)
    decoded <- decodeContactCard bs
    parsed <- parseContactCardURI ("  " ++ uri ++ " ")
    fp <- cardFingerprint card
    want <- identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)
    assertEq "card round trip (bytes, URI with spaces), fingerprint of the identity"
        (Just card, Just card, True, True)
        (decoded, parsed, fp == want && fp /= Nothing, BS.length bs <= cardMaxSize)

-- | Any changed byte, a cut, a trailing byte or another prefix is refused.
testTamper :: ContactCard -> IO Bool
testTamper card = do
    Just bs <- pure (encodeContactCard card)
    let flipAt i = BS.take i bs <> BS.singleton (BS.index bs i + 1) <> BS.drop (i + 1) bs
        positions = [0, 6, 7, 40, 80, 100, BS.length bs - 1]
    flipped <- mapM (decodeContactCard . flipAt) positions
    cut <- decodeContactCard (BS.take (BS.length bs - 1) bs)
    trailing <- decodeContactCard (bs <> BS.singleton 0)
    invite <- parseContactCardURI ("umbravox://invite#" ++ toHex bs)
    assertEq "a flipped byte, a cut, a trailing byte or an invitation prefix is refused"
        (replicate (length positions) Nothing, Nothing, Nothing, Nothing)
        (flipped, cut, trailing, invite)

-- | A signature over the body without the domain label does not verify.
testLabelRequired :: BS.ByteString -> ContactCard -> IO Bool
testLabelRequired edSec card = do
    Just bs <- pure (encodeContactCard card)
    let body = BS.take (BS.length bs - 64) bs
    unlabelled <- Ed25519FFI.ed25519Sign edSec body
    r <- decodeContactCard (body <> unlabelled)
    assertEq "a card signed without the label is refused"
        (Nothing, C8.pack "UmbraVOX-card-v1") (r, cardSignatureLabel)

-- | More than four endpoints, a short token or an unprintable name give
-- no card.
testBounds :: BS.ByteString -> IdentityKey -> BS.ByteString -> IO Bool
testBounds edSec ik token = do
    let five = [ InvEndpoint ("h" ++ show i) 1 | i <- [1 .. 5 :: Int] ]
    tooMany <- signContactCard edSec (ikX25519Public ik) token Nothing five
    shortToken <- signContactCard edSec (ikX25519Public ik) (BS.take 8 token) Nothing []
    badName <- signContactCard edSec (ikX25519Public ik) token (Just "a\nb") []
    noName <- signContactCard edSec (ikX25519Public ik) token Nothing []
    assertEq "five endpoints, a short token or a bad name refused; no name and no endpoints is fine"
        (Nothing, Nothing, Nothing, True)
        (tooMany, shortToken, badName, maybe False (const True) noName)
