-- SPDX-License-Identifier: Apache-2.0
-- | {-# REQ "CRYPTO-010" #-} ChaCha20 stream cipher (RFC 8439)
--
-- Pure Haskell reference implementation. NOT constant-time.
--
-- The product draws with 'randomBytes', and with 'freshRandomBytes' for keys
-- that have to be out of reach of a copied generator state.  The exports
-- under "Test seam"
-- run the same code on a generator of the caller's own with the caller's OS
-- inputs, so that a test can make the entropy source fail.  They are for the
-- @random@ suite alone, which fails if another module of src/ or app/ names
-- them; nothing at run time selects the global generator's inputs.
module UmbraVox.Crypto.Random
  ( chacha20Block
  , chacha20Encrypt
  , initCSPRNG
  , randomBytes
  , freshRandomBytes
  , readEntropy
    -- * Test seam
  , OSInputs(..)
  , Generator
  , newGenerator
  , seedGenerator
  , drawFrom
  , drawFreshFrom
  , readEntropyFrom
  ) where

import Data.Bits ((.&.), (.|.), rotateL, shiftL, shiftR, xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Control.Concurrent.MVar
    (MVar, newEmptyMVar, newMVar, modifyMVar_, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Exception (mask, onException)
import Control.Monad (unless)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import Data.Word (Word8, Word32, Word64)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Process (getProcessID)
import System.Posix.Types (CPid(..))

import qualified UmbraVox.Crypto.Generated.FFI.Entropy as Entropy
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Crypto.SecureBytes (SecureBytes, fromByteString, toByteString, zeroAndFree)

------------------------------------------------------------------------
-- RFC 8439 Section 2.1 — Quarter Round
------------------------------------------------------------------------

-- | The ChaCha20 quarter round operation on four 32-bit words.
{-# INLINE quarterRound #-}
quarterRound :: Word32 -> Word32 -> Word32 -> Word32
             -> (Word32, Word32, Word32, Word32)
quarterRound !a0 !b0 !c0 !d0 = (a3, b3, c3, d3)
  where
    !a1 = a0 + b0;  !d1 = (d0 `xor` a1) `rotateL` 16
    !c1 = c0 + d1;  !b1 = (b0 `xor` c1) `rotateL` 12
    !a2 = a1 + b1;  !d2 = (d1 `xor` a2) `rotateL`  8
    !c2 = c1 + d2;  !b2 = (b1 `xor` c2) `rotateL`  7
    -- Rename for clarity (no extra work; GHC will optimise)
    !a3 = a2; !b3 = b2; !c3 = c2; !d3 = d2

------------------------------------------------------------------------
-- RFC 8439 Section 2.3 — ChaCha20 Block Function
------------------------------------------------------------------------

-- | Produce a 64-byte keystream block.
--
-- @chacha20Block key nonce counter@
--
-- * @key@   — 32 bytes
-- * @nonce@ — 12 bytes
-- * @counter@ — block counter
chacha20Block :: ByteString -> ByteString -> Word32 -> ByteString
chacha20Block !key !nonce !counter
    | BS.length key   /= 32 = error "chacha20Block: key must be 32 bytes"
    | BS.length nonce /= 12 = error "chacha20Block: nonce must be 12 bytes"
    | otherwise = serialise finalState
  where
    -- Initial state: constants ++ key ++ counter ++ nonce
    !s0  = 0x61707865  -- "expa"
    !s1  = 0x3320646e  -- "nd 3"
    !s2  = 0x79622d32  -- "2-by"
    !s3  = 0x6b206574  -- "te k"
    !s4  = getLE32 key  0
    !s5  = getLE32 key  4
    !s6  = getLE32 key  8
    !s7  = getLE32 key 12
    !s8  = getLE32 key 16
    !s9  = getLE32 key 20
    !s10 = getLE32 key 24
    !s11 = getLE32 key 28
    !s12 = counter
    !s13 = getLE32 nonce 0
    !s14 = getLE32 nonce 4
    !s15 = getLE32 nonce 8

    -- 20 rounds = 10 iterations of double-round
    !(f0,f1,f2,f3,f4,f5,f6,f7,f8,f9,f10,f11,f12,f13,f14,f15) =
        doubleRound 10 (s0,s1,s2,s3,s4,s5,s6,s7,s8,s9,s10,s11,s12,s13,s14,s15)

    -- Add original state back (mod 2^32)
    finalState =
        ( f0+s0,   f1+s1,   f2+s2,   f3+s3
        , f4+s4,   f5+s5,   f6+s6,   f7+s7
        , f8+s8,   f9+s9,   f10+s10, f11+s11
        , f12+s12, f13+s13, f14+s14, f15+s15
        )

-- | Perform n double-rounds (each = column round + diagonal round).
{-# INLINE doubleRound #-}
doubleRound :: Int
            -> (Word32,Word32,Word32,Word32,Word32,Word32,Word32,Word32,
                Word32,Word32,Word32,Word32,Word32,Word32,Word32,Word32)
            -> (Word32,Word32,Word32,Word32,Word32,Word32,Word32,Word32,
                Word32,Word32,Word32,Word32,Word32,Word32,Word32,Word32)
doubleRound 0 st = st
doubleRound !n ( !x0, !x1, !x2, !x3, !x4, !x5, !x6, !x7
               , !x8, !x9,!x10,!x11,!x12,!x13,!x14,!x15) =
    doubleRound (n-1)
        ( y0', y1', y2', y3', y4', y5', y6', y7'
        , y8', y9',y10',y11',y12',y13',y14',y15')
  where
    -- Column rounds
    !(y0,  y4,  y8, y12) = quarterRound  x0  x4  x8 x12
    !(y1,  y5,  y9, y13) = quarterRound  x1  x5  x9 x13
    !(y2,  y6, y10, y14) = quarterRound  x2  x6 x10 x14
    !(y3,  y7, y11, y15) = quarterRound  x3  x7 x11 x15
    -- Diagonal rounds
    !(y0', y5', y10', y15') = quarterRound y0 y5 y10 y15
    !(y1', y6', y11', y12') = quarterRound y1 y6 y11 y12
    !(y2', y7',  y8', y13') = quarterRound y2 y7  y8 y13
    !(y3', y4',  y9', y14') = quarterRound y3 y4  y9 y14

------------------------------------------------------------------------
-- RFC 8439 Section 2.4 — ChaCha20 Encryption
------------------------------------------------------------------------

-- | Encrypt (or decrypt) a plaintext using ChaCha20.
--
-- @chacha20Encrypt key nonce counter plaintext@
chacha20Encrypt :: ByteString -> ByteString -> Word32 -> ByteString -> ByteString
chacha20Encrypt !key !nonce !counter !plaintext =
    BS.pack $ go counter (BS.unpack plaintext)
  where
    go :: Word32 -> [Word8] -> [Word8]
    go _ [] = []
    go !ctr bytes =
        let !block    = chacha20Block key nonce ctr
            !blockW8  = BS.unpack block
            (!chunk, rest) = splitAt 64 bytes
            !encrypted = zipWith xor chunk blockW8
        in encrypted ++ go (ctr + 1) rest

------------------------------------------------------------------------
-- Helpers — little-endian serialisation
------------------------------------------------------------------------

-- | Read a little-endian Word32 from a ByteString at the given offset.
{-# INLINE getLE32 #-}
getLE32 :: ByteString -> Int -> Word32
getLE32 !bs !off =
    fromIntegral (BS.index bs off)
    .|. (fromIntegral (BS.index bs (off+1)) `shiftL`  8)
    .|. (fromIntegral (BS.index bs (off+2)) `shiftL` 16)
    .|. (fromIntegral (BS.index bs (off+3)) `shiftL` 24)

-- | Write a Word32 as 4 little-endian bytes.
{-# INLINE putLE32 #-}
putLE32 :: Word32 -> [Word8]
putLE32 !w =
    [ fromIntegral (w .&. 0xff)
    , fromIntegral ((w `shiftR`  8) .&. 0xff)
    , fromIntegral ((w `shiftR` 16) .&. 0xff)
    , fromIntegral ((w `shiftR` 24) .&. 0xff)
    ]

-- | Serialise the 16-word state to a 64-byte ByteString (little-endian).
serialise :: (Word32,Word32,Word32,Word32,Word32,Word32,Word32,Word32,
              Word32,Word32,Word32,Word32,Word32,Word32,Word32,Word32)
           -> ByteString
serialise (w0,w1,w2,w3,w4,w5,w6,w7,w8,w9,w10,w11,w12,w13,w14,w15) =
    BS.pack $ concatMap putLE32
        [w0,w1,w2,w3,w4,w5,w6,w7,w8,w9,w10,w11,w12,w13,w14,w15]

------------------------------------------------------------------------
-- CSPRNG — ChaCha20-based cryptographically secure PRNG
------------------------------------------------------------------------

-- | CSPRNG internal state.
data CSPRNGState = CSPRNGState
    { csKey          :: !SecureBytes  -- ^ 32-byte ChaCha20 key (pinned, zeroed on free)
    , csCounter      :: !Word64       -- ^ Block counter (Word64 to prevent overflow)
    , csNonce        :: !ByteString   -- ^ 12-byte nonce (from entropy)
    , csBuffer       :: !ByteString   -- ^ Remaining bytes from last block
    , csOutputs      :: !Int          -- ^ Outputs since last reseed
    , csPID          :: !Int          -- ^ PID at last seed (fork detection)
    , csLastReseedAt :: !Word64       -- ^ POSIX time (seconds) of last reseed
    , csDue          :: !(Maybe Reseed) -- ^ reseed owed before any output
    }

-- | A reseed that is owed: a new state from OS entropy (after a fork), or
-- fresh entropy mixed into the old key (output count, age).
data Reseed = Fresh | Mix
    deriving stock (Eq)

-- | Maximum outputs before mandatory reseed (2^20).
reseedInterval :: Int
reseedInterval = 1048576

-- | Maximum seconds between reseeds regardless of output count (5 minutes).
--
-- Finding:     M20.1.3 — The CSPRNG only reseeded on output count ('reseedInterval')
--              and fork events, but not on elapsed time.  A long-running process
--              that produces fewer than 'reseedInterval' bytes within any 5-minute
--              window would never reseed from fresh OS entropy, reducing forward
--              secrecy against state-compromise extension attacks.
-- Vulnerability: An attacker who captures the CSPRNG state at time T can predict
--              all future outputs until the next reseed.  Without a time-based
--              reseed bound, the window of predictability is unlimited in
--              low-throughput processes (e.g. interactive sessions).
-- Fix:         'ensureState' now also reseeds when the elapsed time since the
--              last reseed exceeds 'reseedIntervalSecs' (300 seconds / 5 minutes),
--              regardless of how many bytes have been produced.
-- Verified:    'ensureState' checks @now - csLastReseedAt >= reseedIntervalSecs@
--              and calls 'reseedCSPRNG' on the time path as well as the count path.
reseedIntervalSecs :: Word64
reseedIntervalSecs = 300

-- | Everything the generator takes from the operating system.
data OSInputs = OSInputs
    { osEntropy :: Int -> IO (Maybe ByteString)  -- ^ OS random bytes
    , osForked  :: IO Bool        -- ^ fork() since the last call (clears it)
    , osTime    :: IO POSIXTime   -- ^ wall clock
    , osPID     :: IO CPid        -- ^ this process
    }

-- | The product's inputs: the only ones the global generator ever gets.
productInputs :: OSInputs
productInputs = OSInputs
    { osEntropy = Entropy.entropyRead
    , osForked  = Entropy.entropyForked
    , osTime    = getPOSIXTime
    , osPID     = getProcessID
    }

-- | A CSPRNG: whether it has had its one filling (the lock of that
-- filling), and its state.
data Generator = Generator !(MVar Bool) !(MVar CSPRNGState)

-- | A generator that has not been seeded yet.
newGenerator :: IO Generator
newGenerator = Generator <$> newMVar False <*> newEmptyMVar

-- | Global CSPRNG.
--
-- M20.1.1: Allocated empty via unsafePerformIO — a pure container
-- allocation with no observable side effects (no entropy read, no file
-- I/O).  The actual seeding happens in 'initCSPRNG' which must be called
-- from main before any 'randomBytes' use.  For backward compatibility
-- (tests, one-off scripts), 'randomBytes' auto-seeds on first call if the
-- state is still empty.
{-# NOINLINE globalGenerator #-}
globalGenerator :: Generator
globalGenerator = unsafePerformIO newGenerator

-- | Eagerly seed the global CSPRNG from OS entropy.
--
-- Call once from application startup (e.g. 'initCoreRuntime').  Safe to
-- call more than once, from any thread: the state is filled exactly once.
--
-- Finding (2026-12-17): this used to fill the global state whenever it was
-- empty, and 'randomBytes' calls it before every draw.  The MVar is also
-- empty while another thread is inside 'modifyMVar' drawing, so a
-- concurrent draw put a second, freshly seeded state in, and the first
-- thread's put-back then blocked until some other thread drew.
-- Vulnerability: liveness, not secrecy (each state is still taken and put
-- back once, and every state is seeded from OS entropy, so no output is
-- repeated).  A draw, and the handshake waiting on it, could hang
-- indefinitely in a quiet process: a relayed handshake stalled for its
-- full 30 s bound while a parking worker drew a key (relay-runtime, about
-- one run in ten).
-- Fix: a separate flag, under its own lock, records the one filling; the
-- state MVar is never filled again.
-- Verified: suite random, testConcurrentDraws (16 threads drawing at once,
-- then a lone draw, all under a bound, no output repeated); relay-runtime
-- repeated 40 times.
initCSPRNG :: IO ()
initCSPRNG = do
    -- M40.33c: register the pthread_atfork child handler (idempotent via
    -- pthread_once) so a fork() sets the C-side flag that 'ensureState'
    -- reads to force an immediate reseed in the child.
    Entropy.entropyInit
    seedGenerator productInputs globalGenerator

-- | Fill a generator, once.  A failed filling leaves it unfilled.
seedGenerator :: OSInputs -> Generator -> IO ()
seedGenerator os (Generator seededVar stateVar) = do
    seeded <- readMVar seededVar
    unless seeded $ modifyMVar_ seededVar $ \done ->
        if done
            then pure True
            else do
                st <- seedCSPRNG os
                -- Empty here: only this filling puts a state, and every
                -- draw waits for it (it seeds first).
                ok <- tryPutMVar stateVar st
                unless ok (error "initCSPRNG: state filled outside its one filling")
                pure True

-- | Read exactly @n@ bytes of OS entropy with pool-ready (blocking) semantics.
--
-- Finding:     M40.7 / M40.35 — the CSPRNG previously read both its key and its
--   nonce from a non-blocking @\/dev\/urandom@ handle. On Linux @\/dev\/urandom@
--   does NOT block before the kernel entropy pool is initialised, so early-boot
--   reads can return low-quality bytes; HKDF-Extract debiases but cannot ADD
--   missing entropy.
-- Vulnerability: identity/prekey secrets generated at early boot could be
--   derived from an under-seeded pool.
-- Fix:         Delegates to 'Entropy.entropyRead' (csrc/entropy/bridge_entropy.c),
--   which uses getrandom(2) flags=0 on Linux (blocks until the pool is ready),
--   getentropy(2) on BSD/illumos/macOS, BCryptGenRandom on Windows, and a
--   bounded @\/dev\/urandom@ fallback only when those are unavailable.
-- Verified:    Returns exactly @n@ bytes or raises an error; the C bridge writes
--   @n@ bytes and reports success (rc == 0) only after a complete read.
readEntropy :: Int -> IO ByteString
readEntropy = readEntropyFrom (osEntropy productInputs)

-- | 'readEntropy' on a given source.
readEntropyFrom :: (Int -> IO (Maybe ByteString)) -> Int -> IO ByteString
readEntropyFrom source n = do
    result <- source n
    case result of
        Just bytes
            | BS.length bytes == n -> return bytes
            | otherwise ->
                error $ "readEntropy: OS CSPRNG returned "
                      ++ show (BS.length bytes) ++ " bytes, expected " ++ show n
        Nothing ->
            error $ "readEntropy: OS CSPRNG failed to provide " ++ show n ++ " bytes"

-- | Encode PID and POSIX time into a 32-byte salt for HKDF-Extract.
-- This makes the salt unique per process and per seeding event,
-- preventing salt reuse across restarts and fork boundaries.
encodePidTime :: CPid -> Double -> ByteString
encodePidTime (CPid pidRaw) timeRaw =
    let !pidW  = fromIntegral pidRaw :: Word64
        !timeW = round (timeRaw * 1e6) :: Word64  -- microseconds
        w64ToBytes :: Word64 -> [Word8]
        w64ToBytes w =
            [ fromIntegral (w .&. 0xff)
            , fromIntegral ((w `shiftR`  8) .&. 0xff)
            , fromIntegral ((w `shiftR` 16) .&. 0xff)
            , fromIntegral ((w `shiftR` 24) .&. 0xff)
            , fromIntegral ((w `shiftR` 32) .&. 0xff)
            , fromIntegral ((w `shiftR` 40) .&. 0xff)
            , fromIntegral ((w `shiftR` 48) .&. 0xff)
            , fromIntegral ((w `shiftR` 56) .&. 0xff)
            ]
        !pidBytes  = w64ToBytes pidW
        !timeBytes = w64ToBytes timeW
        -- 16 bytes of pid+time data, zero-padded to 32 bytes
        !combined  = pidBytes ++ timeBytes ++ replicate 16 0
    in BS.pack combined

-- | XOR two equal-length ByteStrings byte-by-byte.
xorBS :: ByteString -> ByteString -> ByteString
xorBS a b = BS.pack (zipWith xor (BS.unpack a) (BS.unpack b))

-- | Seed (or reseed) the CSPRNG from fresh OS entropy.
--
-- Applies HKDF-Extract to concentrate entropy from /dev/urandom into
-- a uniformly distributed key, guarding against potential bias in the
-- raw entropy source.  PID is captured here for fork detection.
--
-- M17.7.2: The HKDF salt is XORed with PID + current POSIX time to
-- ensure the salt is unique per process and per seeding event.  This
-- prevents accidental salt reuse across fork()ed children or rapid
-- process restarts that land on the same PID.
seedCSPRNG :: OSInputs -> IO CSPRNGState
seedCSPRNG os = do
    entropy <- readEntropyFrom (osEntropy os) 44  -- 32 key + 12 nonce
    pid <- osPID os
    time <- realToFrac <$> osTime os
    let !rawKey  = BS.take 32 entropy
        !nonce   = BS.drop 32 entropy
        !baseSalt = BS.pack [0..31]
        !salt    = baseSalt `xorBS` encodePidTime pid time
        !pidInt  = fromIntegral pid :: Int
        !nowSecs = round time :: Word64
    -- HKDF-Extract (SHA-512): concentrate entropy with the process-unique salt.
    prkBS  <- HKDFFFI.hkdfExtract salt rawKey
    let !keyBS = BS.take 32 prkBS
    key <- fromByteString keyBS
    return CSPRNGState
        { csKey = key, csCounter = 0, csNonce = nonce
        , csBuffer = BS.empty, csOutputs = 0, csPID = pidInt
        , csLastReseedAt = nowSecs, csDue = Nothing }

-- | Reseed using HKDF-Extract(old_key, fresh_entropy) for backtracking
-- resistance, then draw a fresh nonce.
reseedCSPRNG :: OSInputs -> CSPRNGState -> IO CSPRNGState
reseedCSPRNG os old = do
    entropy <- readEntropyFrom (osEntropy os) 44  -- 32 fresh + 12 nonce
    pid <- fromIntegral <$> osPID os
    nowSecs <- round <$> osTime os :: IO Word64
    oldKeyBS <- toByteString (csKey old)
    let !freshKey   = BS.take 32 entropy
        !freshNonce = BS.drop 32 entropy
    -- HKDF-Extract (SHA-512): salt = old key, ikm = fresh entropy
    prk <- HKDFFFI.hkdfExtract oldKeyBS freshKey
    let !newKeyBS = BS.take 32 prk
    newKey <- fromByteString newKeyBS
    -- Deterministically zero the old key before it becomes unreachable.
    zeroAndFree (csKey old)
    return CSPRNGState
        { csKey = newKey, csCounter = 0, csNonce = freshNonce
        , csBuffer = BS.empty, csOutputs = 0, csPID = pid
        , csLastReseedAt = nowSecs, csDue = Nothing }

-- | Record in the state the reseed it owes; 'ensureState' performs it.
--
-- A reseed is owed on:
--
--   1. Fork detected — via EITHER the pthread_atfork child flag ('M40.33c')
--      OR a changed PID (lazy check). Creates a fresh state from OS entropy.
--   2. Output count reached 'reseedInterval' — forward secrecy reseed.
--   3. Time since last reseed exceeds 'reseedIntervalSecs' (M20.1.3) —
--      time-based reseed for low-throughput processes.
--
-- Finding (2026-12-24): the decision and the reseed were one step, so a
-- reseed that failed left no record that one was owed.  Reading the fork
-- flag clears it, and the fork path zeroed the old key before the read that
-- could fail.
-- Vulnerability: after a fork whose PID check could not see it (same PID, as
-- in a new PID namespace) and a failed entropy read, the next draw went on
-- from the parent's state: its buffered bytes, then ChaCha20 under an
-- all-zero key.  A failed reseed by age was likewise forgotten when the
-- clock was set back.
-- Fix: the owed reseed is stored in the state before it is attempted, and
-- that state is what a failure puts back; only a completed reseed clears it.
-- Verified: suite random, testFailedForkReseed and testFailedTimeReseed
-- (red before the fix).
markDue :: OSInputs -> CSPRNGState -> IO CSPRNGState
markDue os s = do
    forked  <- osForked os
    pid     <- fromIntegral <$> osPID os
    nowSecs <- round <$> osTime os :: IO Word64
    let aged = nowSecs - csLastReseedAt s >= reseedIntervalSecs
        due | forked || csPID s /= pid      = Just Fresh
            | csDue s == Just Fresh         = Just Fresh
            | csOutputs s >= reseedInterval || aged = Just Mix
            | otherwise                     = csDue s
    return s { csDue = due }

-- | Perform the owed reseed, if any.
--
-- M40.33e — Fork window is NARROWED, not closed. The pthread_atfork child
-- handler sets a C11 atomic flag immediately on fork(), and 'markDue'
-- reads+clears it (and records it) before any keystream is produced in the
-- child, so a child cannot emit bytes derived from the parent's pre-fork state. However,
-- under the threaded RTS the handler runs in an async-signal context; it only
-- performs an async-signal-safe atomic store (no allocation, no locks), and
-- the actual reseed happens lazily on the child's next 'randomBytes' call
-- under the MVar. Between fork() and that first draw the child holds, but does
-- not use, the inherited state.
--
-- RESIDUAL (M40.36 / review F6a — liveness, NOT confidentiality): if a thread
-- forks() while another thread is holding the global generator's state, the child
-- inherits the MVar in its locked state with no thread alive to release it, so
-- the child's first 'randomBytes' deadlocks. This is the standard
-- locked-mutex-across-fork hazard and is a denial-of-service, not a key-reuse,
-- failure (a deadlocked child emits NO bytes, so it cannot leak parent-derived
-- keystream). Closing it fully requires a pthread_atfork PREPARE/PARENT pair
-- that takes and releases the MVar around fork — tracked as a TODO; the
-- supported model meanwhile is fork-then-exec, or fork only from a thread that
-- is not concurrently drawing randomness.
ensureState :: OSInputs -> CSPRNGState -> IO CSPRNGState
ensureState os s = case csDue s of
    Nothing    -> return s
    Just Mix   -> reseedCSPRNG os s
    Just Fresh -> do
        -- Fork detected — zero old key, fresh state.
        zeroAndFree (csKey s)
        seedCSPRNG os

-- | Draw bytes from the buffer and generate new ChaCha20 blocks as needed.
generate :: Int -> CSPRNGState -> IO (ByteString, CSPRNGState)
generate n st
    | n <= 0    = pure (BS.empty, st)
    | bufLen >= n =
        let !result = BS.take n (csBuffer st)
            !rest   = BS.drop n (csBuffer st)
        in pure (result, st { csBuffer = rest, csOutputs = csOutputs st + n })
    | otherwise = do
        let !fromBuf = csBuffer st
            !needed  = n - bufLen
        (blocks, st') <- generateBlocks needed (st { csBuffer = BS.empty })
        let !combined = BS.append fromBuf blocks
            !result   = BS.take n combined
            !leftover = BS.drop n combined
        pure (result, st' { csBuffer = leftover
                          , csOutputs = csOutputs st + n })
  where
    !bufLen = BS.length (csBuffer st)

-- | Generate enough ChaCha20 blocks to cover the requested byte count.
--
-- Finding: @csCounter@ is @Word64@ but @chacha20Block@ accepts @Word32@;
--   the @fromIntegral@ cast silently truncates if the counter exceeds 2^32.
-- Vulnerability: None in practice.  The reseed interval is 2^20 bytes
--   (see 'reseedInterval').  Each ChaCha20 block is 64 bytes, so at most
--   2^20 / 64 = 16,384 blocks are produced per seed epoch — orders of
--   magnitude below the 2^32 Word32 ceiling.  The counter is also reset to
--   zero on every reseed (see 'reseedCSPRNG' and 'seedCSPRNG').
-- Fix: Explicit bounds assertion below guards the @fromIntegral@ cast and
--   will throw a pure error if the invariant is ever violated, e.g. if the
--   reseed interval is accidentally raised without updating this guard.
-- Verified: Maximum counter value per epoch = reseedInterval `div` 64 =
--   16384, well within Word32 range (max 4,294,967,295).
generateBlocks :: Int -> CSPRNGState -> IO (ByteString, CSPRNGState)
generateBlocks needed st = do
    keyBS <- toByteString (csKey st)
    pure $ go keyBS needed [] st
  where
    go :: ByteString -> Int -> [ByteString] -> CSPRNGState -> (ByteString, CSPRNGState)
    go _   remaining acc s
        | remaining <= 0 = (BS.concat (reverse acc), s)
    go key remaining acc s =
            -- Safety: csCounter is Word64 but chacha20Block takes Word32.
            -- The reseed interval (2^20 bytes / 64 bytes per block = 16384
            -- blocks) guarantees the counter never approaches 2^32.  The
            -- assertion below makes that invariant explicit and will catch
            -- any future configuration change that would violate it.
            let !ctr = csCounter s
                !block = if ctr > 0xFFFFFFFF
                           then error $ "generateBlocks: counter overflow — "
                                     ++ "csCounter exceeded Word32 range ("
                                     ++ show ctr ++ "); reduce reseedInterval"
                           else chacha20Block key (csNonce s)
                                             (fromIntegral ctr)
            in go key (remaining - 64) (block : acc)
                  (s { csCounter = ctr + 1 })

-- | Generate the specified number of cryptographically secure random bytes.
--
-- Backed by a ChaCha20-based CSPRNG seeded from @\/dev\/urandom@.
-- Thread-safe via global 'MVar'. Fork-safe via PID check.
-- Reseeds every 2^20 outputs for forward secrecy.
--
-- Callers should ensure 'initCSPRNG' has been called (e.g. from main).
-- For backward compatibility, auto-seeds on first call if not yet
-- initialised.
randomBytes :: Int -> IO ByteString
randomBytes n
    | n <= 0    = return BS.empty
    | otherwise = do
        -- Auto-seed if initCSPRNG was not called (backward compat for tests)
        Entropy.entropyInit
        drawFrom productInputs globalGenerator n

-- | 'randomBytes' after a reseed from OS entropy: what it returns cannot be
-- computed from any earlier state of the generator.  For the secrets with
-- which a chat or handshake recovers from a stolen state.  If the OS source
-- fails this is an error, and so is every later draw until a read succeeds.
freshRandomBytes :: Int -> IO ByteString
freshRandomBytes n
    | n <= 0    = return BS.empty
    | otherwise = do
        Entropy.entropyInit
        drawFreshFrom productInputs globalGenerator n

-- | 'randomBytes' on a given generator.
drawFrom :: OSInputs -> Generator -> Int -> IO ByteString
drawFrom = drawOwing id

-- | 'freshRandomBytes' on a given generator.
drawFreshFrom :: OSInputs -> Generator -> Int -> IO ByteString
drawFreshFrom = drawOwing $ \s ->
    if csDue s == Just Fresh then s else s { csDue = Just Mix }

-- | Draw, after recording the reseed that @owe@ adds to what is owed.
--
-- The reseed runs masked: it zeroes the old key, so an asynchronous
-- exception between that and the put-back must not restore the old state.
-- The entropy read is therefore not interruptible.
drawOwing :: (CSPRNGState -> CSPRNGState) -> OSInputs -> Generator -> Int
          -> IO ByteString
drawOwing owe os gen@(Generator _ stateVar) n
    | n <= 0    = return BS.empty
    | otherwise = do
        seedGenerator os gen
        mask $ \restore -> do
            -- 'markDue' runs masked, so a fork flag once read is recorded.
            owed <- takeMVar stateVar >>= \s ->
                (owe <$> markDue os s) `onException` putMVar stateVar s
            st <- ensureState os owed `onException` putMVar stateVar owed
            (result, st') <- restore (generate n st)
                `onException` putMVar stateVar st
            putMVar stateVar st'
            return result
