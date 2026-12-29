-- SPDX-License-Identifier: Apache-2.0
-- | The sparse ML-KEM ratchet beside the Double Ratchet
-- (doc/recovery/PQ-RATCHET.md, sections 3 to 5).
--
-- One exchange (epoch) runs at a time.  The maker sends an ML-KEM-768
-- encapsulation key in eight pieces, the answerer returns the ciphertext in
-- eight pieces, and both derive an epoch key.  Every frame carries one
-- 156-byte field; the message key of the Double Ratchet is combined with
-- the epoch key.  Randomness is passed in.  A refusal is a value; after one
-- the state must be wiped and the session ended.
--
-- Secrets are kept in 'SecureBytes'.  The values the bindings return
-- (ML-KEM shared secret and decapsulation key) pass through the GC heap,
-- which cannot be zeroed, as in the handshake.
module UmbraVox.Crypto.Signal.PQRatchet
    ( PQRole (..)
    , PQState (..)
    , Lane (..)
    , PQRefusal (..)
    , Random
      -- * Set up
    , splitSession
    , initPQ
    , wipePQ
      -- * Use
    , pqEpochKey
    , pqSend
    , pqReceive
      -- * Schedule
    , deriveEpoch
    , messageKey
      -- * The field
    , fieldSize
    , pieceSize
    , pieceCount
    , emptyField
    ) where

import Control.Exception (IOException, try)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Word (Word8, Word32, Word64)

import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.MLKEM768 as MLKEMFFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.MLKEM.Types (MLKEMCiphertext (..), MLKEMDecapKey (..), MLKEMEncapKey (..))
import UmbraVox.Crypto.SecureBytes (SecureBytes, fromByteString, toByteString, zeroAndFree)

-- | A source of random bytes of the asked length.
type Random = Int -> IO ByteString

-- | The party that started the handshake is the first maker.
data PQRole = FirstMaker | FirstAnswerer
    deriving stock (Show, Eq)

-- | Where the running exchange stands on this side.
data Lane
    = MakeKey
      -- ^ Maker; the key pair is made with its first piece.
    | SendKey !SecureBytes !ByteString !Int
      -- ^ Maker: decapsulation key, encapsulation key, pieces sent.
    | AwaitCiphertext !SecureBytes !ByteString !ByteString !Int
      -- ^ Maker: decapsulation key, encapsulation key, bytes so far, pieces.
    | AwaitKey !ByteString !Int
      -- ^ Answerer: bytes of the key so far, pieces.
    | SendCiphertext !ByteString !Int
      -- ^ Answerer: ciphertext, pieces sent.

-- | The post-quantum state of one side.
data PQState = PQState
    { pqExchange  :: !Word32                  -- ^ epoch of the running exchange
    , pqLane      :: !Lane
    , pqRoot      :: !SecureBytes             -- ^ PR of the latest epoch
    , pqKeys      :: ![(Word32, SecureBytes)] -- ^ epoch keys, at most 'maxKeys'
    , pqLatest    :: !Word32                  -- ^ highest epoch derived
    , pqSendEpoch :: !Word32                  -- ^ epoch of our frames
    , pqFloor     :: !Word32                  -- ^ highest epoch authenticated from the peer
    }

-- | Why the session must end.
data PQRefusal
    = EpochOutsideWindow
    | UnexpectedField
    | PaddingNotZero
    | BadEncapKey
    | EpochLimit
    | KeyFailure
    | TooManyKeys
    deriving stock (Show, Eq)

pieceSize, pieceCount, fieldSize, maxKeys, ekSize, ctSize :: Int
pieceSize = 148
pieceCount = 8
fieldSize = 8 + pieceSize
maxKeys = 3
ekSize = 1184
ctSize = 1088

kindNone, kindKey, kindCiphertext :: Word8
kindNone = 0
kindKey = 1
kindCiphertext = 2

emptyField :: ByteString
emptyField = BS.replicate fieldSize 0

------------------------------------------------------------------------
-- Schedule
------------------------------------------------------------------------

-- | @(rootDR, PR0, K0)@ from the handshake's session secret and transcript
-- hash.
splitSession :: ByteString -> ByteString -> IO (ByteString, SecureBytes, SecureBytes)
splitSession secret transcript = do
    okm <- HKDFFFI.hkdfSHA256 (BS.replicate 32 0) secret (BC.pack "UmbraVox_TR_v1 init" <> transcript) 96
    let (rootDR, rest) = BS.splitAt 32 okm
    pr0 <- fromByteString (BS.take 32 rest)
    k0 <- fromByteString (BS.drop 32 rest)
    pure (rootDR, pr0, k0)

-- | @(PRe, Ke)@ from @PR(e-1)@, the shared secret, and the key and
-- ciphertext of epoch @e@.
deriveEpoch :: ByteString -> ByteString -> Word32 -> ByteString -> ByteString
            -> IO (ByteString, ByteString)
deriveEpoch previous ss e ek ct = do
    hashEK <- SHA256FFI.sha256 ek
    hashCT <- SHA256FFI.sha256 ct
    let info = BS.concat [BC.pack "UmbraVox_TR_v1 epoch", be 8 (fromIntegral e), hashEK, hashCT]
    BS.splitAt 32 <$> HKDFFFI.hkdfSHA256 previous ss info 64

-- | The key of a frame: the epoch key as salt, the message key as input.
messageKey :: ByteString -> Word32 -> ByteString -> IO ByteString
messageKey epochKey e mk =
    HKDFFFI.hkdfSHA256 epochKey mk (BC.pack "UmbraVox_TR_v1 msg" <> be 4 (fromIntegral e)) 32

-- | @n@ bytes, big endian.
be :: Int -> Word64 -> ByteString
be n w = BS.pack [ fromIntegral (w `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0] ]

------------------------------------------------------------------------
-- Set up
------------------------------------------------------------------------

initPQ :: PQRole -> SecureBytes -> SecureBytes -> PQState
initPQ role pr0 k0 = PQState
    { pqExchange = 1
    , pqLane = case role of
        FirstMaker -> MakeKey
        FirstAnswerer -> AwaitKey BS.empty 0
    , pqRoot = pr0
    , pqKeys = [(0, k0)]
    , pqLatest = 0
    , pqSendEpoch = 0
    , pqFloor = 0
    }

-- | Zero every secret of the state.
wipePQ :: PQState -> IO ()
wipePQ st = do
    zeroAndFree (pqRoot st)
    mapM_ (zeroAndFree . snd) (pqKeys st)
    case pqLane st of
        SendKey dk _ _ -> zeroAndFree dk
        AwaitCiphertext dk _ _ _ -> zeroAndFree dk
        _ -> pure ()

------------------------------------------------------------------------
-- Frames
------------------------------------------------------------------------

-- | The key of a frame under this epoch, as a function of its message key;
-- 'Nothing' outside the window (rules 3 and 4).
pqEpochKey :: PQState -> Word32 -> Maybe (ByteString -> IO ByteString)
pqEpochKey st e
    | e < pqFloor st || e > pqLatest st = Nothing
    | otherwise = finish <$> lookup e (pqKeys st)
  where
    finish keySB mk = toByteString keySB >>= \k -> messageKey k e mk

-- | The field of the frame being sent, and the state after it.  The frame's
-- epoch is 'pqSendEpoch'.
pqSend :: Random -> PQState -> IO (Either PQRefusal (PQState, ByteString))
pqSend random st = case pqLane st of
    MakeKey -> makeKey random >>= either (pure . Left) firstPiece
    SendKey dk ek i -> pure (Right (sendKeyPiece st dk ek i))
    SendCiphertext ct i -> pure (sendCiphertextPiece st ct i)
    _ -> pure (Right (st, emptyField))
  where
    firstPiece (dk, ek) = pure (Right (sendKeyPiece st dk ek 0))

-- | A new key pair from 64 random bytes, @d || z@.
makeKey :: Random -> IO (Either PQRefusal (SecureBytes, ByteString))
makeKey random = do
    seed <- random 64
    if BS.length seed /= 64 then pure (Left KeyFailure) else do
        made <- try (MLKEMFFI.mlkemKeyGen (BS.take 32 seed) (BS.drop 32 seed))
        case made of
            Left (_ :: IOException) -> pure (Left KeyFailure)
            Right (MLKEMEncapKey ek, MLKEMDecapKey dk) -> do
                dkSB <- fromByteString dk
                pure (Right (dkSB, ek))

sendKeyPiece :: PQState -> SecureBytes -> ByteString -> Int -> (PQState, ByteString)
sendKeyPiece st dk ek i = (st { pqLane = after }, encodeField kindKey (pqExchange st) i (pieceOf ek i))
  where
    after
        | i + 1 < pieceCount = SendKey dk ek (i + 1)
        | otherwise = AwaitCiphertext dk ek BS.empty 0

-- | After the last piece the answerer is the maker of the next epoch.
sendCiphertextPiece :: PQState -> ByteString -> Int -> Either PQRefusal (PQState, ByteString)
sendCiphertextPiece st ct i
    | i + 1 < pieceCount = Right (st { pqLane = SendCiphertext ct (i + 1) }, field)
    | otherwise = (\next -> (next, field)) <$> nextExchange MakeKey st
  where
    field = encodeField kindCiphertext (pqExchange st) i (pieceOf ct i)

-- | Rule 7: epoch 2^32 - 1 is never started.
nextExchange :: Lane -> PQState -> Either PQRefusal PQState
nextExchange lane st
    | pqExchange st >= maxBound - 1 = Left EpochLimit
    | otherwise = Right st { pqExchange = pqExchange st + 1, pqLane = lane }

pieceOf :: ByteString -> Int -> ByteString
pieceOf whole i = BS.take pieceSize (BS.drop (i * pieceSize) whole)

-- | @kind(1) epoch(4) index(1) spare(2) piece(148)@; an empty field is zeros.
encodeField :: Word8 -> Word32 -> Int -> ByteString -> ByteString
encodeField kind epoch index piece
    | kind == kindNone = emptyField
    | otherwise = BS.concat
        [ BS.singleton kind, be 4 (fromIntegral epoch), BS.pack [fromIntegral index, 0, 0]
        , piece, BS.replicate (pieceSize - BS.length piece) 0 ]

-- | Take the field of a frame that has passed the AEAD check, under the
-- header epoch @e@.  On a refusal the state is not usable any more: the
-- caller wipes the one it gave.
pqReceive :: Random -> PQState -> Word32 -> ByteString -> IO (Either PQRefusal PQState)
pqReceive random st e field
    | e < pqFloor st || e > pqLatest st = pure (Left EpochOutsideWindow)
    | otherwise = case checkField noted field of
        Left refusal -> pure (Left refusal)
        Right piece -> do
            absorbed <- maybe (pure (Right noted)) (absorb random noted) piece
            either (pure . Left) prune absorbed
  where
    -- The answerer switches here.
    noted = st { pqFloor = e, pqSendEpoch = max (pqSendEpoch st) e }

-- | The kind and index the peer's next field must have (rules 1 and 2).
expected :: Lane -> Word8 -> (Word8, Int)
expected (AwaitKey _ n) _ = (kindKey, n)
expected (AwaitCiphertext _ _ _ n) got
    | n > 0 || got /= kindNone = (kindCiphertext, n)
expected _ _ = (kindNone, 0)

-- | 'Nothing' for an empty field, else its piece.
checkField :: PQState -> ByteString -> Either PQRefusal (Maybe ByteString)
checkField st field
    | BS.length field /= fieldSize = Left UnexpectedField
    | field /= encodeField kind (pqExchange st) index piece = Left UnexpectedField
    | kind == kindNone = Right Nothing
    | otherwise = Right (Just piece)
  where
    (kind, index) = expected (pqLane st) (BS.index field 0)
    piece = BS.drop 8 field

absorb :: Random -> PQState -> ByteString -> IO (Either PQRefusal PQState)
absorb random st piece = case pqLane st of
    AwaitKey got n
        | n + 1 < pieceCount -> keep (AwaitKey (got <> piece) (n + 1))
        | otherwise -> encapsulate random st (got <> piece)
    AwaitCiphertext dk ek got n
        | n + 1 < pieceCount -> keep (AwaitCiphertext dk ek (got <> piece) (n + 1))
        | otherwise -> decapsulate st dk ek (got <> piece)
    _ -> pure (Left UnexpectedField)
  where
    keep lane = pure (Right st { pqLane = lane })

-- | Rule 6: a key ML-KEM refuses ends the session.
encapsulate :: Random -> PQState -> ByteString -> IO (Either PQRefusal PQState)
encapsulate random st whole = do
    let ek = BS.take ekSize whole
    m <- random 32
    made <- MLKEMFFI.mlkemEncaps (MLKEMEncapKey ek) m
    case made of
        Nothing -> pure (Left BadEncapKey)
        Just (MLKEMCiphertext ct, ss) -> do
            derived <- derive st ss ek ct
            pure (Right derived { pqLane = SendCiphertext ct 0 })

-- | Rule 5, then decapsulation.  The maker uses the new epoch at once.
decapsulate :: PQState -> SecureBytes -> ByteString -> ByteString -> IO (Either PQRefusal PQState)
decapsulate st dkSB ek whole
    | BS.any (/= 0) padding = pure (Left PaddingNotZero)
    | otherwise = do
        dk <- toByteString dkSB
        opened <- try (MLKEMFFI.mlkemDecaps (MLKEMDecapKey dk) (MLKEMCiphertext ct))
        case opened of
            Left (_ :: IOException) -> pure (Left KeyFailure)
            Right ss -> do
                derived <- derive st ss ek ct
                zeroAndFree dkSB
                pure (nextExchange (AwaitKey BS.empty 0) derived { pqSendEpoch = pqExchange st })
  where
    (ct, padding) = BS.splitAt ctSize whole

-- | Add the key of the running exchange; the old root is zeroed.
derive :: PQState -> ByteString -> ByteString -> ByteString -> IO PQState
derive st ss ek ct = do
    previous <- toByteString (pqRoot st)
    (root, key) <- deriveEpoch previous ss (pqExchange st) ek ct
    rootSB <- fromByteString root
    keySB <- fromByteString key
    zeroAndFree (pqRoot st)
    pure st
        { pqRoot = rootSB
        , pqKeys = pqKeys st ++ [(pqExchange st, keySB)]
        , pqLatest = pqExchange st
        }

-- | Zero the keys below both the floor and our own epoch.  An honest peer
-- never leaves more than 'maxKeys'.
prune :: PQState -> IO (Either PQRefusal PQState)
prune st = do
    let low = min (pqFloor st) (pqSendEpoch st)
        kept = [ entry | entry@(e, _) <- pqKeys st, e >= low ]
    mapM_ (zeroAndFree . snd) [ entry | entry@(e, _) <- pqKeys st, e < low ]
    pure $ if length kept > maxKeys then Left TooManyKeys else Right st { pqKeys = kept }
