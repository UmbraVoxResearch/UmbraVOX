-- SPDX-License-Identifier: Apache-2.0
-- | The sparse ML-KEM ratchet (doc/recovery/PQ-RATCHET.md): agreement, the
-- receiver's rules, frame sizes, replay, the bound on epoch keys, healing,
-- erasure and the vectors of the independent Go implementation.
module Test.Crypto.PQRatchet (runTests) where

import Control.Monad (foldM)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Word (Word8, Word32)
import System.Directory (doesFileExist)

import Test.Crypto.Vectors.JSON (JValue, arrayOf, field, numberOf, parseJSON, stringOf)
import Test.Util (PRNG, assertEq, hexDecode, mkPRNG, nextWord32)
import UmbraVox.Chat.Session
import UmbraVox.Chat.Wire (decodeWire)
import qualified UmbraVox.Crypto.Generated.FFI.MLKEM768 as MLKEMFFI
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Crypto.MLKEM.Types (MLKEMCiphertext (..), MLKEMDecapKey (..))
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (SecureBytes, copySecureBytes, fromByteString, toByteString)
import UmbraVox.Crypto.Signal.DoubleRatchet
    (RatchetError (..), RatchetHeader (..), RatchetState (..), ratchetDecryptWith)
import UmbraVox.Crypto.Signal.PQRatchet

runTests :: IO Bool
runTests = do
    putStrLn "[PQRatchet] Running post-quantum ratchet tests..."
    results <- sequence
        [ testAgreement, testRuleField, testRuleTurns, testRuleWindow, testHeaderRefused
        , testRulePadding, testRuleBadKey, testRuleEpochLimit, testFlippedPiece
        , testSessionEnds, testFrameSizes, testReplay, testTooManyKeys, testEpochKeyMatters
        , testHeal, testHealClassical, testErasure, testVectors ]
    putStrLn $ "[PQRatchet] " ++ show (length (filter id results)) ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

secret, transcript, spkSecret, dhSecret :: ByteString
secret = BS.replicate 32 0x11
transcript = BS.replicate 32 0x22
spkSecret = BS.replicate 32 0x33
dhSecret = BS.replicate 32 0x44

die :: String -> IO a
die = ioError . userError

------------------------------------------------------------------------
-- The exchange alone
------------------------------------------------------------------------

-- | (maker first, answerer first).
newLanes :: IO (PQState, PQState)
newLanes = do
    (_, pr0, k0) <- splitSession secret transcript
    (_, pr0', k0') <- splitSession secret transcript
    pure (initPQ FirstMaker pr0 k0, initPQ FirstAnswerer pr0' k0')

-- | One frame: the header epoch and the field.
emit :: PQState -> IO (PQState, Word32, ByteString)
emit st = pqSend randomBytes st >>= either (die . show) done
  where
    done (st', f) = pure (st', pqSendEpoch st', f)

takeField :: PQState -> Word32 -> ByteString -> IO PQState
takeField st e f = pqReceive randomBytes st e f >>= either (die . show) pure

-- | A frame from the first to the second.
pass :: (PQState, PQState) -> IO (PQState, PQState)
pass (from, to) = do
    (from', e, f) <- emit from
    to' <- takeField to e f
    pure (from', to')

passes :: Int -> (PQState, PQState) -> IO (PQState, PQState)
passes n pair = foldM (\p _ -> pass p) pair [1 .. n]

refusal :: PQState -> Word32 -> ByteString -> IO (Maybe PQRefusal)
refusal st e f = either Just (const Nothing) <$> pqReceive randomBytes st e f

setByte :: Int -> Word8 -> ByteString -> ByteString
setByte i w s = BS.take i s <> BS.singleton w <> BS.drop (i + 1) s

flipByte :: Int -> ByteString -> ByteString
flipByte i s = setByte i (BS.index s i `xor` 1) s

-- | Rules 1: kind, epoch, index, spare bytes and length.
testRuleField :: IO Bool
testRuleField = do
    (a, b) <- newLanes
    (_, e, f) <- emit a
    let bad = [ flipByte 0 f, setByte 0 2 f, flipByte 4 f, flipByte 5 f, flipByte 6 f, flipByte 7 f
              , BS.init f, f <> BS.singleton 0 ]
    got <- mapM (refusal b e) bad
    ok1 <- assertEq "rule 1: wrong kind, epoch, index, spare or length" (map (const (Just UnexpectedField)) bad) got
    (a', b') <- pass (a, b)
    -- The same piece again.
    again <- refusal b' e f
    ok2 <- assertEq "a repeated piece is refused" (Just UnexpectedField) again
    -- While the maker sends, the answerer's field is empty, all zeros.
    dirty <- refusal a' 0 (setByte 100 1 emptyField)
    ok3 <- assertEq "rule 1: an empty field is 156 zero bytes" (Just UnexpectedField) dirty
    pure (ok1 && ok2 && ok3)

-- | Rule 2: whose turn it is.
testRuleTurns :: IO Bool
testRuleTurns = do
    (a, b) <- newLanes
    early <- refusal b 0 emptyField
    ok1 <- assertEq "rule 2: an empty field while the key is collected" (Just UnexpectedField) early
    (_, _, f) <- emit a
    other <- refusal a 0 f
    ok2 <- assertEq "rule 2: a piece to the side that sends" (Just UnexpectedField) other
    (a1, b1) <- passes 8 (a, b)
    quiet <- refusal a1 0 emptyField
    ok3 <- assertEq "rule 2: a waiting maker takes empty fields before the ciphertext" Nothing quiet
    (b2, a2) <- pass (b1, a1)
    gap <- refusal a2 0 emptyField
    ok4 <- assertEq "rule 2: no gap after the first ciphertext piece" (Just UnexpectedField) gap
    (_, e, g) <- emit b2
    swapped <- refusal a2 e (setByte 0 1 g)
    ok5 <- assertEq "a ciphertext piece marked as a key piece" (Just UnexpectedField) swapped
    pure (ok1 && ok2 && ok3 && ok4 && ok5)

-- | Rules 3 and 4 on the state.
testRuleWindow :: IO Bool
testRuleWindow = do
    (a, b) <- newLanes
    above <- refusal b 1 emptyField
    ok1 <- assertEq "rule 3: an epoch not derived yet" (Just EpochOutsideWindow) above
    (a1, b1) <- passes 8 (a, b)
    (_, a2) <- passes 8 (b1, a1)
    -- The maker of epoch 1 has derived it; say the peer has been seen in it.
    let floored = a2 { pqFloor = 1 }
    below <- refusal floored 0 emptyField
    ok2 <- assertEq "rule 3: an epoch that falls" (Just EpochOutsideWindow) below
    ok3 <- assertEq "rule 4: no key outside the window" (True, False, True)
        (isNothing (pqEpochKey floored 0), isNothing (pqEpochKey floored 1), isNothing (pqEpochKey floored 2))
    pure (ok1 && ok2 && ok3)

-- | Rule 5: the zero tail of the last ciphertext piece (52 bytes are used).
testRulePadding :: IO Bool
testRulePadding = do
    (a, b) <- newLanes
    (a1, b1) <- passes 8 (a, b)
    (b2, a2) <- passes 7 (b1, a1)
    (_, e, f) <- emit b2
    got <- refusal a2 e (setByte (8 + 52) 1 f)
    assertEq "rule 5: the ciphertext's tail is zero" (Just PaddingNotZero) got

-- | Rule 6: a key that fails ML-KEM's input check.
testRuleBadKey :: IO Bool
testRuleBadKey = do
    (a, b) <- newLanes
    (_, e, f) <- emit a
    let piece i = setByte 5 i (BS.take 8 f <> BS.replicate pieceSize 0xFF)
    b7 <- foldM (\st i -> takeField st e (piece i)) b [0 .. 6]
    got <- refusal b7 e (piece 7)
    assertEq "rule 6: a key ML-KEM refuses ends the session" (Just BadEncapKey) got

-- | Rule 7: epoch 2^32 - 1 is never started.
testRuleEpochLimit :: IO Bool
testRuleEpochLimit = do
    (_, b) <- newLanes
    let last' = b { pqExchange = maxBound - 1, pqLane = SendCiphertext (BS.replicate 1088 0) 7 }
    got <- either Just (const Nothing) <$> pqSend randomBytes last'
    assertEq "rule 7: the epoch limit ends the session" (Just EpochLimit) got

-- | A flipped bit inside a piece is not seen by the field check (the frame's
-- AEAD authenticates it); if it were let through, the keys would differ.
testFlippedPiece :: IO Bool
testFlippedPiece = do
    (a, b) <- newLanes
    (a1, b1) <- passes 8 (a, b)
    (b2, a2) <- passes 7 (b1, a1)
    (b3, e, f) <- emit b2
    a3 <- takeField a2 e (flipByte 20 f)
    k1 <- keyOf a3 1
    k2 <- keyOf b3 1
    assertEq "a flipped ciphertext bit gives another epoch key" (True, True)
        (k1 /= Nothing, k1 /= k2)

keyOf :: PQState -> Word32 -> IO (Maybe ByteString)
keyOf st e = traverse toByteString (lookup e (pqKeys st))

------------------------------------------------------------------------
-- Sessions
------------------------------------------------------------------------

newPair :: IO (ChatSession, ChatSession)
newPair = do
    spk <- X25519FFI.x25519 spkSecret X25519FFI.x25519Basepoint >>= maybe (die "spk") pure
    alice <- initChatSession secret transcript dhSecret spk >>= maybe (die "init") pure
    bob <- initChatSessionBob secret transcript spkSecret
    pure (alice, bob)

send :: ChatSession -> ByteString -> IO (ChatSession, ByteString)
send s text = sendChatMessage s (BS.replicate 32 5) text 0 >>= either (die . show) pure

recv :: ChatSession -> ByteString -> IO ChatSession
recv s wire = recvChatMessage s Nothing wire >>= \r -> case r of
    Right (Just (s', _, _)) -> pure s'
    Right Nothing -> die "frame not taken"
    Left err -> die (show err)

-- | Two sides and the frames on their way to each.
data Net = Net
    { netA :: !ChatSession, netB :: !ChatSession
    , toA  :: ![ByteString], toB  :: ![ByteString] }

start :: IO Net
start = do
    (a, b) <- newPair
    (a1, w) <- send a "start"
    b1 <- recv b w
    pure (Net a1 b1 [] [])

step :: Int -> Net -> IO Net
step 0 n = do
    (a, w) <- send (netA n) "a"
    pure n { netA = a, toB = toB n ++ [w] }
step 1 n = do
    (b, w) <- send (netB n) "b"
    pure n { netB = b, toA = toA n ++ [w] }
step 2 n@Net { toA = w : rest } = do
    a <- recv (netA n) w
    pure n { netA = a, toA = rest }
step 3 n@Net { toB = w : rest } = do
    b <- recv (netB n) w
    pure n { netB = b, toB = rest }
step _ n = pure n

-- | The epochs that may never fall.
marks :: ChatSession -> (Word32, Word32, Word32)
marks s = (pqLatest pq, pqSendEpoch pq, pqFloor pq)
  where
    pq = csPQ s

-- | Both hold the same key for every epoch both hold, at most three each.
agreed :: Net -> IO Bool
agreed n = do
    let pa = csPQ (netA n)
        pb = csPQ (netB n)
        common = [ e | (e, _) <- pqKeys pa, e `elem` map fst (pqKeys pb) ]
    same <- mapM (\e -> (==) <$> keyOf pa e <*> keyOf pb e) common
    pure (and same && length (pqKeys pa) <= 3 && length (pqKeys pb) <= 3)

randomSteps :: PRNG -> Int -> Net -> IO (Bool, Net)
randomSteps _ 0 n = pure (True, n)
randomSteps g k n = do
    let (w, g') = nextWord32 g
    n' <- step (fromIntegral ((w `div` 65536) `mod` 4)) n
    ok <- agreed n'
    let rose old new = let (a, b, c) = marks old; (d, e, f) = marks new in a <= d && b <= e && c <= f
    if ok && rose (netA n) (netA n') && rose (netB n) (netB n')
        then randomSteps g' (k - 1 :: Int) n'
        else pure (False, n')

testAgreement :: IO Bool
testAgreement = do
    n <- start
    (ok, end) <- randomSteps (mkPRNG 7) 1200 n
    ok1 <- assertEq "random interleaving: equal keys, epochs never fall, at most 3 keys" True ok
    ok2 <- assertEq "random interleaving reached several epochs in both roles" True
        (pqLatest (csPQ (netA end)) >= 4)
    pure (ok1 && ok2)

-- | Rule 4 on a frame, before decryption, and without harm to the session.
testHeaderRefused :: IO Bool
testHeaderRefused = do
    (a, b) <- newPair
    (_, w) <- send a "x"
    r <- recvChatMessage b Nothing (setByte 43 1 w)
    ok1 <- assertEq "rule 4: an epoch outside the window" (Just EpochRefused) (either Just (const Nothing) r)
    _ <- recv b w
    pure ok1

-- | An authentic frame with a wrong field ends the session; so does nothing
-- else here: the honest first frame is taken.
testSessionEnds :: IO Bool
testSessionEnds = do
    (a, b) <- newPair
    -- A sender that leaves the field empty while the key is collected.
    (_, w) <- send a { csPQ = (csPQ a) { pqLane = AwaitKey BS.empty 0 } } "x"
    r <- recvChatMessage b Nothing w
    ok1 <- assertEq "an authentic frame with a wrong field is refused"
        (Just (ExchangeRefused (show UnexpectedField))) (either Just (const Nothing) r)
    later <- sendChatMessage b (BS.replicate 32 5) "y" 0
    ok2 <- assertEq "and the session is over" (Just SessionEnded) (either Just (const Nothing) later)
    root <- toByteString (rsRootKey (csRatchet b))
    pqRootNow <- toByteString (pqRoot (csPQ b))
    ok3 <- assertEq "with its keys erased" (zeros, zeros) (root, pqRootNow)
    pure (ok1 && ok2 && ok3)
  where
    zeros = BS.replicate 32 0

testFrameSizes :: IO Bool
testFrameSizes = do
    n <- start
    -- 40 rounds pass through every phase of both roles.
    (sizes, _) <- foldM oneRound ([], n) [1 .. 40 :: Int]
    assertEq "a frame's length depends on the text's class only" (replicate 40 expected) (reverse sizes)
  where
    texts = [0, 1, 220, 221, 476, 477]
    expected = [472, 472, 472, 728, 728, 1240]
    oneRound (acc, n) _ = do
        (a, ws) <- foldM (\(s, out) len -> do
            (s', w) <- send s (BS.replicate len 7)
            pure (s', out ++ [w])) (netA n, []) texts
        b <- foldM recv (netB n) ws
        (b', back) <- send b "ok"
        a' <- recv a back
        pure (map BS.length ws : acc, n { netA = a', netB = b' })

------------------------------------------------------------------------
-- Replay, the bound on epoch keys, and the epoch key in the frame key
------------------------------------------------------------------------

-- | One frame each way; the frame of the first side is returned too.
exchange :: (ChatSession, ChatSession) -> IO ((ChatSession, ChatSession), ByteString)
exchange (a, b) = do
    (a1, w) <- send a "a"
    b1 <- recv b w
    (b2, back) <- send b1 "b"
    a2 <- recv a1 back
    pure ((a2, b2), w)

exchanges :: Int -> (ChatSession, ChatSession) -> IO ((ChatSession, ChatSession), [ByteString])
exchanges n pair = foldM one (pair, []) [1 .. n]
  where
    one (p, ws) _ = do
        (p', w) <- exchange p
        pure (p', ws ++ [w])

headerEpoch :: ByteString -> IO Word32
headerEpoch w = maybe (die "wire") (\(hdr, _, _) -> pure (rhEpoch hdr)) (decodeWire w)

-- | How a delivery ended: taken, not taken, or the refusal.
outcome :: Either RatchetError (Maybe a) -> String
outcome (Left err) = show err
outcome (Right Nothing) = "not taken"
outcome (Right (Just _)) = "taken"

-- | Frames already received, delivered again after the epoch moved: an
-- older epoch is refused before decryption, the present one does not open,
-- and the session goes on.
testReplay :: IO Bool
testReplay = do
    pair <- newPair
    ((a, b), sent) <- exchanges 60 pair
    epochs <- mapM headerEpoch sent
    let floorNow = pqFloor (csPQ b)
        older = [ w | (w, e) <- zip sent epochs, e < floorNow ]
        current = [ w | (w, e) <- zip sent epochs, e == floorNow ]
    oldGot <- mapM (fmap outcome . recvChatMessage b Nothing) older
    newGot <- mapM (fmap outcome . recvChatMessage b Nothing) current
    ok1 <- assertEq "replay: there are frames of older epochs and of the present one" (True, True)
        (floorNow >= 2 && not (null older), not (null current))
    ok2 <- assertEq "replay: an older epoch is refused by its number" (map (const (show EpochRefused)) older) oldGot
    ok3 <- assertEq "replay: no frame of the present epoch is taken again" [] (filter (== "taken") newGot)
    -- The same session still takes the next frames, both ways.
    ((a', b'), _) <- exchanges 20 (a, b)
    ok4 <- assertEq "replay: the session goes on" True
        (pqLatest (csPQ a') >= pqLatest (csPQ a) && pqFloor (csPQ b') > floorNow)
    pure (ok1 && ok2 && ok3 && ok4)

-- | A dishonest responder: it runs the exchange honestly but marks every
-- frame with epoch 0, so the other side may never drop the key of epoch 0.
markEpochZero :: ChatSession -> IO ChatSession
markEpochZero s = do
    (_, _, k0) <- splitSession secret transcript
    let pq = csPQ s
        keys = (0, k0) : filter ((/= 0) . fst) (pqKeys pq)
    pure s { csPQ = pq { pqSendEpoch = 0, pqFloor = 0, pqKeys = keys } }

-- | Rounds until the honest side refuses; its session and the refusal.
untilRefused :: Int -> (ChatSession, ChatSession) -> IO (Maybe (ChatSession, RatchetError))
untilRefused 0 _ = pure Nothing
untilRefused k (a, b) = do
    (a1, w) <- send a "a"
    b1 <- recv b w
    (b2, back) <- markEpochZero b1 >>= (`send` "b")
    got <- recvChatMessage a1 Nothing back
    case got of
        Left err -> pure (Just (a1, err))
        Right (Just (a2, _, _)) -> untilRefused (k - 1) (a2, b2)
        Right Nothing -> die "frame not taken"

testTooManyKeys :: IO Bool
testTooManyKeys = do
    got <- newPair >>= untilRefused 200
    case got of
        Nothing -> assertEq "too many keys: a peer stuck in epoch 0 is refused" True False
        Just (a, err) -> do
            ok1 <- assertEq "too many keys: a fourth epoch key ends the session"
                (ExchangeRefused (show TooManyKeys)) err
            later <- sendChatMessage a (BS.replicate 32 5) "y" 0
            ok2 <- assertEq "too many keys: nothing more is sent" (Just SessionEnded)
                (either Just (const Nothing) later)
            root <- toByteString (pqRoot (csPQ a))
            ok3 <- assertEq "too many keys: the root is erased" (BS.replicate 32 0) root
            pure (ok1 && ok2 && ok3)

-- | A first frame with fixed randomness, under the given key for epoch 0.
firstFrame :: ByteString -> IO ByteString
firstFrame key = do
    (alice, _) <- newPair
    a <- withEpochZero key alice
    let fixed n = pure (BS.replicate n 9)
    sent <- sendChatMessageWith fixed a (BS.replicate 32 5) "same text" 0
    either (die . show) (pure . snd) sent

withEpochZero :: ByteString -> ChatSession -> IO ChatSession
withEpochZero key s = do
    k <- fromByteString key
    pure s { csPQ = (csPQ s) { pqKeys = [(0, k)] } }

testEpochKeyMatters :: IO Bool
testEpochKeyMatters = do
    let one = BS.replicate 32 0x5A
        two = BS.replicate 32 0xA5
    w1 <- firstFrame one
    again <- firstFrame one
    w2 <- firstFrame two
    ok1 <- assertEq "epoch key: the same inputs give the same frame" w1 again
    ok2 <- assertEq "epoch key: another key, the same header, another ciphertext" (True, False)
        (BS.take 44 w1 == BS.take 44 w2, BS.drop 44 w1 == BS.drop 44 w2)
    (_, bob) <- newPair
    wrong <- withEpochZero two bob >>= \b -> recvChatMessage b Nothing w1
    ok3 <- assertEq "epoch key: refused under the other key" "not taken" (outcome wrong)
    right <- withEpochZero one bob >>= \b -> recvChatMessage b Nothing w1
    ok4 <- assertEq "epoch key: opened under its own" "taken" (outcome right)
    pure (ok1 && ok2 && ok3 && ok4)

------------------------------------------------------------------------
-- Healing
------------------------------------------------------------------------

-- | What a thief knows.  It reads a frame only with its epoch's key.
data Thief = Thief
    { thKeys   :: !(Map.Map Word32 ByteString)
    , thRoots  :: !(Map.Map Word32 ByteString)
    , thPairs  :: !(Map.Map Word32 ByteString)          -- ^ decapsulation keys
    , thPieces :: !(Map.Map (Word32, Word8) [ByteString])
    }

-- | A sent field: header epoch, exchange, kind, piece.
record :: ByteString -> Map.Map (Word32, Word8) [ByteString] -> Map.Map (Word32, Word8) [ByteString]
record f m
    | BS.index f 0 == 0 = m
    | otherwise = Map.insertWith (flip (++)) (word (BS.take 4 (BS.drop 1 f)), BS.index f 0) [BS.drop 8 f] m
  where
    word = BS.foldl' (\acc w -> acc * 256 + fromIntegral w) 0

-- | Everything one side holds, and every field sent so far.
steal :: PQState -> Map.Map (Word32, Word8) [ByteString] -> IO Thief
steal st seen = do
    keys <- mapM (\(e, k) -> (,) e <$> toByteString k) (pqKeys st)
    root <- toByteString (pqRoot st)
    pairs <- case pqLane st of
        SendKey dk _ _ -> held dk
        AwaitCiphertext dk _ _ _ -> held dk
        _ -> pure []
    pure (Thief (Map.fromList keys) (Map.singleton (pqLatest st) root) (Map.fromList pairs) seen)
  where
    held :: SecureBytes -> IO [(Word32, ByteString)]
    held dk = (\b -> [(pqExchange st, b)]) <$> toByteString dk

-- | Derive every epoch the thief now has the parts of.
follow :: Thief -> IO Thief
follow th = case Map.lookupMax (thRoots th) of
    Nothing -> pure th
    Just (done, root) -> do
        let x = done + 1
            whole kind n = BS.take n . BS.concat <$> Map.lookup (x, kind) (thPieces th) >>= full n
            full n s = if BS.length s == n then Just s else Nothing
        case (Map.lookup x (thPairs th), whole 1 1184, whole 2 1088) of
            (Just dk, Just ek, Just ct) -> do
                ss <- MLKEMFFI.mlkemDecaps (MLKEMDecapKey dk) (MLKEMCiphertext ct)
                (root', key) <- deriveEpoch root ss x ek ct
                follow th { thKeys = Map.insert x key (thKeys th), thRoots = Map.insert x root' (thRoots th) }
            _ -> pure th

-- | Whether the thief could read the frame; it learns from it if so.
observe :: Thief -> Word32 -> ByteString -> IO (Bool, Thief)
observe th e f
    | not (Map.member e (thKeys th)) = pure (False, th)
    | otherwise = (,) True <$> follow th { thPieces = record f (thPieces th) }

-- | Alternating frames for @before@ rounds, theft of one side, then 60
-- rounds; per round, whether the thief read each of the two frames.
healRun :: Bool -> Int -> IO [(Bool, Bool)]
healRun maker before = do
    (a, b) <- newLanes
    (a1, b1, seen) <- foldM (\(x, y, s) _ -> do
        (x', e, f) <- emit x
        y' <- takeField y e f
        (y'', e', g) <- emit y'
        x'' <- takeField x' e' g
        pure (x'', y'', record g (record f s))) (a, b, Map.empty) [1 .. before]
    thief <- steal (if maker then a1 else b1) seen >>= follow
    (_, _, _, out) <- foldM (\(x, y, th, out) _ -> do
        (x', e, f) <- emit x
        y' <- takeField y e f
        (r1, th1) <- observe th e f
        (y'', e', g) <- emit y'
        x'' <- takeField x' e' g
        (r2, th2) <- observe th1 e' g
        pure (x'', y'', th2, out ++ [(r1, r2)])) (a1, b1, thief, []) [1 .. 60 :: Int]
    pure out

testHeal :: IO Bool
testHeal = do
    runs <- mapM (\(m, k) -> healRun m k) [ (m, k) | m <- [False, True], k <- [0 .. 33] ]
    ok1 <- assertEq "heal: the thief reads at first (the test is not empty)" True
        (all (\r -> take 1 r == [(True, True)]) runs)
    ok2 <- assertEq "heal: nothing is read after 34 frames per direction" True
        (all (all (== (False, False)) . drop 34) runs)
    pure (ok1 && ok2)

-- | A separate copy of a ratchet state (skipped keys are empty here).
copyRatchet :: RatchetState -> IO RatchetState
copyRatchet rs = do
    dh <- copySecureBytes (fst (rsDHSend rs))
    root <- copySecureBytes (rsRootKey rs)
    out <- copySecureBytes (rsSendChain rs)
    inc <- copySecureBytes (rsRecvChain rs)
    pure rs { rsDHSend = (dh, snd (rsDHSend rs)), rsRootKey = root, rsSendChain = out, rsRecvChain = inc }

-- | The mirror: every ML-KEM secret is handed over (the receiver's own epoch
-- keys), and the X25519 ratchet still shuts the thief out.
testHealClassical :: IO Bool
testHealClassical = do
    n0 <- start
    n <- foldM (\x _ -> foldM (flip step) x [0, 3, 1, 2]) n0 [1 .. 5 :: Int]
    stolen <- copyRatchet (csRatchet (netB n))
    (_, _, reads') <- foldM turn (n, stolen, []) [1 .. 8 :: Int]
    ok1 <- assertEq "mirror: the thief reads at first" [True] (take 1 reads')
    ok2 <- assertEq "mirror: and nothing after the DH steps" (replicate 5 False) (drop 3 reads')
    pure (ok1 && ok2)
  where
    turn (n, th, out) _ = do
        (a, w) <- send (netA n) "a"
        (hdr, ct, tag) <- maybe (die "wire") pure (decodeWire w)
        opened <- ratchetDecryptWith randomBytes (pqEpochKey (csPQ (netB n))) th hdr ct tag
        b <- recv (netB n) w
        (b', back) <- send b "b"
        a' <- recv a back
        let (got, th') = case opened of
                Right (Just (s, _)) -> (True, s)
                _ -> (False, th)
        pure (n { netA = a', netB = b' }, th', out ++ [got])

------------------------------------------------------------------------
-- Erasure
------------------------------------------------------------------------

testErasure :: IO Bool
testErasure = do
    (a, b) <- newLanes
    (a1, b1) <- passes 8 (a, b)
    (b2, a2) <- passes 7 (b1, a1)
    dk <- case pqLane a2 of
        AwaitCiphertext sb _ _ _ -> pure sb
        _ -> die "the maker is not waiting"
    let oldRoot = pqRoot a2
    (b3, a3) <- pass (b2, a2)
    ok1 <- assertEq "dk is zero after decapsulation" (BS.replicate 2400 0) =<< toByteString dk
    ok2 <- assertEq "the old root is zero" (BS.replicate 32 0) =<< toByteString oldRoot
    -- (b3, a3): the old answerer sends its next key, the old maker answers.
    (b4, a4) <- passes 8 (b3, a3)
    k0 <- maybe (die "no K0") pure (lookup 0 (pqKeys b4))
    -- The ciphertext comes marked 1, and its end moves the old answerer to 2.
    (_, b5) <- passes 8 (a4, b4)
    ok3 <- assertEq "the key of epoch 0 is zero once nobody can use it" (True, BS.replicate 32 0)
        . (,) (isNothing (lookup 0 (pqKeys b5))) =<< toByteString k0
    wipePQ b5
    left <- mapM (toByteString . snd) (pqKeys b5)
    ok4 <- assertEq "wiping zeroes every key" True (not (null left) && all (BS.all (== 0)) left)
    pure (ok1 && ok2 && ok3 && ok4)

------------------------------------------------------------------------
-- Vectors of the independent implementation
------------------------------------------------------------------------

vectorPath :: FilePath
vectorPath = "test/vectors/pq-ratchet.json"

-- | A missing or unreadable file is a failure.
testVectors :: IO Bool
testVectors = do
    there <- doesFileExist vectorPath
    if not there then assertEq ("vectors: " ++ vectorPath ++ " exists") True False else do
        text <- readFile vectorPath
        case parseJSON text >>= field "sessions" >>= arrayOf of
            Just sessions@(_ : _) -> and <$> mapM replay sessions
            _ -> assertEq "vectors: at least one session" True False

bytesAt :: String -> JValue -> IO ByteString
bytesAt name v = maybe (die ("vectors: no " ++ name)) (pure . hexDecode) (field name v >>= stringOf)

listAt :: String -> JValue -> [JValue]
listAt name v = maybe [] id (field name v >>= arrayOf)

replay :: JValue -> IO Bool
replay v = do
    cfg <- maybe (die "vectors: no config") pure (field "config" v)
    [ss, th, isec, psec, idA, idB] <- mapM (`bytesAt` cfg)
        [ "SessionSecret", "TranscriptHash", "InitiatorSecret", "PrekeySecret", "InitiatorID", "ResponderID" ]
    spk <- X25519FFI.x25519 psec X25519FFI.x25519Basepoint >>= maybe (die "spk") pure
    a <- initChatSession ss th isec spk >>= maybe (die "init") pure
    b <- initChatSessionBob ss th psec
    draws <- newIORef []
    let events = listAt "events" v
    _ <- foldM (event draws (idA, idB)) (a, b) events
    assertEq ("vectors: " ++ maybe "?" id (field "name" v >>= stringOf) ++ " reproduced") True (not (null events))

-- | The recorded random values, in order.
replayed :: IORef [ByteString] -> Random
replayed ref n = readIORef ref >>= \ds -> case ds of
    d : rest | BS.length d == n -> writeIORef ref rest >> pure d
    _ -> die ("vectors: no recorded value of " ++ show n ++ " bytes")

event :: IORef [ByteString] -> (ByteString, ByteString) -> (ChatSession, ChatSession) -> JValue
      -> IO (ChatSession, ChatSession)
event draws (idA, idB) (a, b) ev = do
    writeIORef draws =<< mapM (bytesAt "value") (listAt "random" ev)
    op <- maybe (die "vectors: no op") pure (field "op" ev >>= stringOf)
    side <- maybe (die "vectors: no side") pure (field "side" ev >>= numberOf)
    let (me, sid) = if side == 0 then (a, idA) else (b, idB)
    me' <- apply draws op sid me ev
    left <- readIORef draws
    if not (null left) then die "vectors: a recorded value was not used" else do
        mapM_ (derivedMatches me') (listAt "derived" ev)
        pure (if side == 0 then (me', b) else (a, me'))

apply :: IORef [ByteString] -> String -> ByteString -> ChatSession -> JValue -> IO ChatSession
apply draws op sid me ev = do
    frame <- bytesAt "frame" ev
    text <- bytesAt "data" ev
    if "send" `isPrefixOf` op
        then do
            (me', w) <- sendChatMessageWith (replayed draws) me sid text 0 >>= either (die . show) pure
            if w == frame then pure me' else die "vectors: another frame"
        else recvChatMessageWith (replayed draws) me Nothing frame >>= \r -> case r of
            Right (Just (me', _, got)) | got == text -> pure me'
            _ -> die "vectors: the frame did not open to its data"

derivedMatches :: ChatSession -> JValue -> IO ()
derivedMatches s v = do
    e <- maybe (die "vectors: no epoch") (pure . fromIntegral) (field "epoch" v >>= numberOf)
    want <- bytesAt "key" v
    got <- keyOf (csPQ s) e
    root <- bytesAt "root" v
    now <- toByteString (pqRoot (csPQ s))
    if got == Just want && (e /= pqLatest (csPQ s) || now == root)
        then pure () else die "vectors: another epoch key or root"
