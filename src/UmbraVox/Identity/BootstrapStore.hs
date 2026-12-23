-- SPDX-License-Identifier: Apache-2.0
-- | What the identity store keeps about bootstrap lists (payload version 9,
-- owner decision D22-38), and its strict encoding.
--
-- > listCount (1) || per list: len (2) || signed manifest || peer ticks (2) || relay ticks (1)
-- > || typedCount (1) || entry*
--
-- Each list is kept as the signed bytes that were imported, so it is checked
-- again when the store is opened.  A tick is one bit per entry, in the
-- list's order; only ticked entries are ever used.  Typed entries are the
-- user's own and depend on no list.
module UmbraVox.Identity.BootstrapStore
    ( BootstrapState(..)
    , StoredList(..)
    , maxSignerLists
    , maxTypedEntries
    , emptyBootstrap
    , droppedNotice
    , defaultPeerTicks
    , importList
    , removeList
    , addTyped
    , removeTyped
    , trustedOf
    , tickedEntries
    , encodeBootstrap
    , decodeBootstrap
    ) where

import Data.Bits (Bits, testBit, setBit, shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word64, Word8)

import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapTrust
import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)

data StoredList = StoredList
    { slBytes      :: !ByteString  -- ^ the signed manifest as imported
    , slManifest   :: !Manifest
    , slPeerTicks  :: !Word16
    , slRelayTicks :: !Word8
    } deriving stock (Eq, Show)

data BootstrapState = BootstrapState
    { bsLists :: ![StoredList]  -- ^ one per signer, ascending by signer key
    , bsTyped :: ![Entry]
    , bsDropped :: !Int
      -- ^ lists and typed entries dropped when the store was read; not stored
    } deriving stock (Eq, Show)

maxSignerLists, maxTypedEntries :: Int
maxSignerLists = 4
maxTypedEntries = 16

emptyBootstrap :: BootstrapState
emptyBootstrap = BootstrapState [] [] 0

-- | The status line shown once when stored content had to be dropped.
droppedNotice :: BootstrapState -> Maybe String
droppedNotice s
    | bsDropped s > 0 = Just "A saved bootstrap list is no longer valid and was removed"
    | otherwise = Nothing

-- | What the preview ticks at first: public addresses and names; never a
-- private address (D22-19).
defaultPeerTicks :: Manifest -> Word16
defaultPeerTicks m =
    foldl setBit 0 [ i | (i, e) <- zip [0 ..] (mfPeers m), classifyHost (enHost e) /= Just PrivateAddress
                                   && classifyRaw (enHost e) /= RawLocal ]

trustedOf :: BootstrapState -> Trusted
trustedOf s = Map.fromList [ (mfSigner m, m) | m <- map slManifest (bsLists s) ]

-- | Import a decoded manifest and its bytes with the ticks of the preview.
-- @trustSigner@ is the user's answer for a new signer.
importList
    :: Word64 -> Bool -> ByteString -> Manifest -> (Word16, Word8) -> BootstrapState
    -> Either ImportRefusal BootstrapState
importList now trustSigner bytes m (peers, relays) s = do
    trusted <- importManifest now trustSigner (trustedOf s) m
    let others = [ l | l <- bsLists s, mfSigner (slManifest l) /= mfSigner m ]
        entry = StoredList bytes m (peers .&. allBits (mfPeers m)) (relays .&. allBits (mfRelays m))
    if Map.size trusted > maxSignerLists
        then Left TooManySigners
        else Right s { bsLists = sortOn (mfSigner . slManifest) (entry : others) }
  where
    allBits :: (Num a, Bits a) => [b] -> a
    allBits es = foldl setBit 0 [0 .. length es - 1]

removeList :: ByteString -> BootstrapState -> BootstrapState
removeList signer s = s { bsLists = [ l | l <- bsLists s, mfSigner (slManifest l) /= signer ] }

-- | An entry for an address already typed replaces it.  'Nothing' when the
-- entry is not valid or there is no room.
addTyped :: Entry -> BootstrapState -> Maybe BootstrapState
addTyped e s
    | not (validEntry e) || length others >= maxTypedEntries = Nothing
    | otherwise = Just s { bsTyped = others ++ [e] }
  where
    others = filter (not . sameAddress e) (bsTyped s)

removeTyped :: Entry -> BootstrapState -> BootstrapState
removeTyped e s = s { bsTyped = filter (/= e) (bsTyped s) }

-- | The ticked peers and relays of every list that has not expired.
tickedEntries :: Word64 -> BootstrapState -> ([Entry], [Entry])
tickedEntries now s =
    (concatMap (\l -> ticked (slPeerTicks l) (mfPeers (slManifest l))) live,
     concatMap (\l -> ticked (slRelayTicks l) (mfRelays (slManifest l))) live)
  where
    live = [ l | l <- bsLists s, listStatus now (slManifest l) /= ListExpired ]
    ticked :: Bits a => a -> [Entry] -> [Entry]
    ticked bits es = [ e | (i, e) <- zip [0 ..] es, testBit bits i ]

be16 :: Word16 -> ByteString
be16 v = BS.pack [ fromIntegral (v `shiftR` 8), fromIntegral v ]

encodeBootstrap :: BootstrapState -> ByteString
encodeBootstrap (BootstrapState lists typed _) =
    BS.singleton (fromIntegral (length lists))
        <> foldMap list lists
        <> BS.singleton (fromIntegral (length typed))
        <> foldMap encodeEntry typed
  where
    list l = be16 (fromIntegral (BS.length (slBytes l))) <> slBytes l
                <> be16 (slPeerTicks l) <> BS.singleton (slRelayTicks l)

-- | The framing is strict: counts and lengths within bounds, one list per
-- signer in order, no tick beyond its list, nothing left over.  What is
-- framed correctly but does not pass today's rules is dropped and counted
-- ('bsDropped'), never used: a list that does not decode or verify goes with
-- its ticks, and so does a typed entry that is not valid or repeats an
-- address.  A tightened rule therefore never locks the store.
decodeBootstrap :: ByteString -> IO (Maybe BootstrapState)
decodeBootstrap bytes = case BS.uncons bytes of
    Just (n, rest) | fromIntegral n <= maxSignerLists -> lists (fromIntegral n :: Int) 0 [] rest
    _ -> pure Nothing
  where
    lists 0 dropped acc rest = pure (finish dropped (reverse acc) rest)
    lists n dropped acc rest
        | BS.length rest < 2 = pure Nothing
        | BS.length body < len + 3 = pure Nothing
        | otherwise = do
            let (raw, after) = BS.splitAt len body
                peers = fromIntegral (BS.index after 0) `shiftL` 8 .|. fromIntegral (BS.index after 1)
                relays = BS.index after 2
                next = lists (n - 1)
            r <- decodeManifest raw
            case r of
                Left _ -> next (dropped + 1) acc (BS.drop 3 after)
                Right m -> next dropped (StoredList raw m peers relays : acc) (BS.drop 3 after)
      where
        len = fromIntegral (BS.index rest 0) * 256 + fromIntegral (BS.index rest 1) :: Int
        body = BS.drop 2 rest
    finish dropped ls rest = do
        (n, afterCount) <- BS.uncons rest
        typed <- framedEntries (fromIntegral n) maxTypedEntries afterCount
        let signers = map (mfSigner . slManifest) ls
            kept = nubBy sameAddress (filter validEntry typed)
            state = BootstrapState ls kept (dropped + length typed - length kept)
        -- What is kept must be exactly the bytes it was read from.
        if and (zipWith (<) signers (drop 1 signers)) && all ticksFit ls
            && (bsDropped state > 0 || encodeBootstrap state == bytes)
            then Just state
            else Nothing
    ticksFit l =
        (fromIntegral (slPeerTicks l) :: Int) < 2 ^ length (mfPeers (slManifest l))
            && (fromIntegral (slRelayTicks l) :: Int) < 2 ^ length (mfRelays (slManifest l))
