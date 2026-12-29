-- SPDX-License-Identifier: Apache-2.0
-- | The frames between the app and its helper process
-- ("UmbraVox.App.HelperProcess", "UmbraVox.Runtime.HelperChild"): a BE16
-- length of at most 'frameMax', then version, code and body.  Both sides
-- take the other's bytes as hostile.
--
-- > to the child    0x01 key(32) port(2) limit(4) x 13 n(1) (len(1) own-address) x n HELPERS_ARE
-- > from the child  0x81 listening
-- >                 0x82 chats helped today(4)
-- >                 0x83 not started, reason(1)
module UmbraVox.Runtime.HelperFrames
    ( HelperSettings(..)
    , FromChild(..)
    , ChildFailure(..)
    , FrameError(..)
    , helperVersion
    , frameMax
    , helpedMax
    , encodeSettings
    , decodeSettings
    , encodeFromChild
    , decodeFromChild
    , readFrame
    ) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word16, Word32)
import System.IO (Handle)

import UmbraVox.Network.DialBack (userPortOk)
import UmbraVox.Network.LiveRelay.Places (PlaceLimits(..))
import UmbraVox.Network.LiveRelay.Protocol
    (HelperEntry, RelayMsg(..), decodeRelayMsg, encodeRelayMsg, helpersMax)
import UmbraVox.Network.LiveRelay.Server (RelayLimits(..), homeRelayLimits)
import UmbraVox.Network.LiveRelay.Spend (DayBytes(..), Pace(..))

-- | What the child is started with.
data HelperSettings = HelperSettings
    { hsKey    :: !ByteString     -- ^ the relay's secret key, 32 bytes
    , hsPort   :: !Word16
    , hsLimits :: !RelayLimits    -- ^ at most 'homeRelayLimits'
    , hsRelays :: ![HelperEntry]  -- ^ relays it may check, at most 'helpersMax'
    , hsOwn    :: ![ByteString]   -- ^ this computer's public addresses, at most 'ownMax'
    } deriving stock Eq

-- | Never the key.
instance Show HelperSettings where
    showsPrec _ s = showString "HelperSettings port=" . shows (hsPort s)
        . showString " limits=" . shows (hsLimits s) . showString " relays=" . shows (hsRelays s)
        . showString " own=" . shows (length (hsOwn s))

data ChildFailure = ChildNotStarted | ChildPortTaken
    deriving stock (Eq, Show, Enum, Bounded)

data FromChild = Ready | Helped !Word32 | Failed !ChildFailure
    deriving stock (Eq, Show)

-- | 'OtherProgram': another version, as after an update of the program.
data FrameError = BadFrame | OtherProgram
    deriving stock (Eq, Show)

helperVersion :: Word8
helperVersion = 2

ownMax :: Int
ownMax = 4

frameMax :: Int
frameMax = 4096

-- | More chats in a day than this is a bad frame.
helpedMax :: Word32
helpedMax = 1000000

be :: Int -> Int -> ByteString
be n v = BS.pack [ fromIntegral (v `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0] ]

unbe :: ByteString -> Int
unbe = BS.foldl' (\a b -> a * 256 + fromIntegral b) 0

frame :: Word8 -> ByteString -> ByteString
frame code body = be 2 (BS.length body + 2) <> BS.pack [helperVersion, code] <> body

-- | (code, body) of a payload of this version.
open :: ByteString -> Either FrameError (Word8, ByteString)
open payload = case BS.unpack (BS.take 2 payload) of
    [v, code]
        | v /= helperVersion -> Left OtherProgram
        | otherwise -> Right (code, BS.drop 2 payload)
    _ -> Left BadFrame

-- | The limits that are sent; 0 for no pace.
limitWords :: RelayLimits -> [Int]
limitWords l =
    [ plBaseTotal p, plBasePerAddress p, plSurplusTotal p, plSurplusPerAddress p
    , plHandshakeReserve p, rlParkedTotal l, rlCircuitsTotal l, rlCircuitBytes l, rlCircuitSeconds l
    , rate (rlCircuitPace l), rate (rlTotalPace l), dbAll (rlDayBytes l), dbSource (rlDayBytes l) ]
  where
    p = rlPlaces l
    rate = maybe 0 paPerSecond

-- | 'homeRelayLimits' lowered to the words; none may be zero or above it.
loweredLimits :: [Int] -> Maybe RelayLimits
loweredLimits ws@[a, b, c, d, e, f, g, h, i, j, k, m, n]
    | and (zipWith within ws (limitWords homeRelayLimits)) = Just homeRelayLimits
        { rlPlaces = PlaceLimits a b c d e
        , rlParkedTotal = f, rlCircuitsTotal = g, rlCircuitBytes = h, rlCircuitSeconds = i
        , rlCircuitPace = paced j (rlCircuitPace homeRelayLimits)
        , rlTotalPace = paced k (rlTotalPace homeRelayLimits)
        , rlDayBytes = DayBytes m n }
  where
    within v most = v >= 1 && v <= most
    paced rate = fmap (\pace -> pace { paPerSecond = rate })
loweredLimits _ = Nothing

-- | The whole frame.
encodeSettings :: HelperSettings -> ByteString
encodeSettings s = frame 0x01 (BS.concat
    [ hsKey s, be 2 (fromIntegral (hsPort s))
    , BS.concat (map (be 4 . min 0xffffffff) (limitWords (hsLimits s)))
    , encodeOwn (take ownMax (hsOwn s))
    , encodeRelayMsg (HelpersAre (take helpersMax (hsRelays s))) ])

encodeOwn :: [ByteString] -> ByteString
encodeOwn own = BS.concat (be 1 (length own) : [ be 1 (BS.length a) <> a | a <- own ])

-- | The addresses and what follows them.
decodeOwn :: ByteString -> Maybe ([ByteString], ByteString)
decodeOwn bs = BS.uncons bs >>= \(n, rest) ->
    if fromIntegral n <= ownMax then addresses (fromIntegral n :: Int) rest else Nothing
  where
    addresses 0 rest = Just ([], rest)
    addresses n rest = BS.uncons rest >>= \(len, more) ->
        let (a, after) = BS.splitAt (fromIntegral len) more
        in if len `elem` [4, 16] && BS.length a == fromIntegral len
            then (\(as, end) -> (a : as, end)) <$> addresses (n - 1) after
            else Nothing

decodeSettings :: ByteString -> Either FrameError HelperSettings
decodeSettings payload = open payload >>= \(code, body) ->
    maybe (Left BadFrame) Right (if code == 0x01 then settings body else Nothing)

settings :: ByteString -> Maybe HelperSettings
settings body = do
    let (key, afterKey) = BS.splitAt 32 body
        (port, afterPort) = BS.splitAt 2 afterKey
        (limits, afterLimits) = BS.splitAt 52 afterPort
        number = fromIntegral (unbe port)
    lowered <- loweredLimits [ unbe (BS.take 4 (BS.drop (4 * x) limits)) | x <- [0 .. 12] ]
    (own, relays) <- decodeOwn afterLimits
    case decodeRelayMsg relays of
        Just (HelpersAre entries)
            | BS.length key == 32 && BS.length limits == 52 && userPortOk (fromIntegral number) ->
                Just (HelperSettings key number lowered entries own)
        _ -> Nothing

-- | The whole frame.
encodeFromChild :: FromChild -> ByteString
encodeFromChild = \case
    Ready -> frame 0x81 BS.empty
    Helped n -> frame 0x82 (be 4 (fromIntegral n))
    Failed why -> frame 0x83 (BS.singleton (fromIntegral (fromEnum why)))

decodeFromChild :: ByteString -> Either FrameError FromChild
decodeFromChild payload = open payload >>= maybe (Left BadFrame) Right . uncurry fromChild

fromChild :: Word8 -> ByteString -> Maybe FromChild
fromChild 0x81 body | BS.null body = Just Ready
fromChild 0x82 body
    | BS.length body == 4 && n <= helpedMax = Just (Helped n)
  where
    n = fromIntegral (unbe body)
fromChild 0x83 body
    | [r] <- BS.unpack body, fromIntegral r <= fromEnum (maxBound :: ChildFailure) =
        Just (Failed (toEnum (fromIntegral r)))
fromChild _ _ = Nothing

-- | The next payload; 'Nothing' at the end of the input or a bad length.
readFrame :: Handle -> IO (Maybe ByteString)
readFrame h = do
    header <- BS.hGet h 2
    let n = unbe header
    if BS.length header /= 2 || n < 1 || n > frameMax
        then pure Nothing
        else do
            payload <- BS.hGet h n
            pure (if BS.length payload == n then Just payload else Nothing)
