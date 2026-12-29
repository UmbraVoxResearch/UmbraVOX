-- SPDX-License-Identifier: Apache-2.0
-- | Writes a transcript of sessions run here, in the JSON format of
-- test/vectors/pq-ratchet.json, for the independent Go implementation to
-- check (scripts/dev/pq-cross-check.sh).  Not a suite.
module Test.Crypto.PQExport (export) where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (intercalate)
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)

import Test.Util (hexEncode)
import UmbraVox.Chat.Session
import UmbraVox.Chat.Wire (decodeWire)
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetHeader (..), RatchetState (..))
import UmbraVox.Crypto.Signal.PQRatchet

-- | One side: its number, its session, its identity and the frames on the
-- way to it.
data Side = Side
    { sdNumber  :: !Int
    , sdSession :: !ChatSession
    , sdId      :: !ByteString
    , sdInbox   :: ![ByteString]
    }

data Run = Run
    { runA      :: !Side
    , runB      :: !Side
    , runEvents :: ![String]  -- ^ newest first
    }

data Op = SendA Int | SendB Int | RecvA | RecvB

die :: String -> IO a
die = ioError . userError

-- | Alternating frames, then both sides sending before either receives.
script :: [Op]
script =
    SendA 5 : RecvB
    : concat (replicate 40 [ SendB 220, RecvA, SendA 221, RecvB ])
    ++ concat (replicate 30 [ SendA 8, SendA 1500, SendB 12, RecvB, RecvB, RecvA ])

export :: FilePath -> IO Bool
export path = do
    (config, start) <- newRun
    end <- foldM apply start script
    createDirectoryIfMissing True (takeDirectory path)
    let events = reverse (runEvents end)
        vector = object [ ("name", string "haskell"), ("config", config), ("events", array events) ]
    writeFile path (object [ ("version", "1"), ("sessions", array [vector]) ] ++ "\n")
    putStrLn ("pq-export: " ++ show (length events) ++ " events, latest epoch "
        ++ show (pqLatest (csPQ (sdSession (runA end)))))
    -- Both roles must have made an epoch, or the check would show little.
    pure (pqLatest (csPQ (sdSession (runA end))) >= 3)

newRun :: IO (String, Run)
newRun = do
    [secret, transcript, isec, psec, idA, idB] <- mapM (const (randomBytes 32)) [1 .. 6 :: Int]
    spk <- X25519FFI.x25519 psec X25519FFI.x25519Basepoint >>= maybe (die "spk") pure
    a <- initChatSession secret transcript isec spk >>= maybe (die "init") pure
    b <- initChatSessionBob secret transcript psec
    let config = object
            [ ("SessionSecret", bytes secret), ("TranscriptHash", bytes transcript)
            , ("InitiatorSecret", bytes isec), ("PrekeySecret", bytes psec)
            , ("InitiatorID", bytes idA), ("ResponderID", bytes idB) ]
    pure (config, Run (Side 0 a idA []) (Side 1 b idB []) [])

apply :: Run -> Op -> IO Run
apply r op = case op of
    SendA n -> do
        (a, b, ev) <- sendFrom (runA r) (runB r) n
        pure (Run a b (ev : runEvents r))
    SendB n -> do
        (b, a, ev) <- sendFrom (runB r) (runA r) n
        pure (Run a b (ev : runEvents r))
    RecvA -> do
        (a, ev) <- receive (runA r)
        pure r { runA = a, runEvents = ev : runEvents r }
    RecvB -> do
        (b, ev) <- receive (runB r)
        pure r { runB = b, runEvents = ev : runEvents r }

-- | Random values drawn, newest first, each with the name the format gives it.
recording :: IORef [(String, ByteString)] -> (Int -> IO String) -> Random
recording ref name n = do
    value <- randomBytes n
    label <- name n
    atomicModifyIORef' ref (\ds -> ((label, value) : ds, ()))
    pure value

sendFrom :: Side -> Side -> Int -> IO (Side, Side, String)
sendFrom from to size = do
    drawn <- newIORef []
    let text = BS.replicate size (fromIntegral (97 + sdNumber from))
        name n = if n == 64 then pure "mlkem-seed" else die "pq-export: unexpected draw in a send"
    sent <- sendChatMessageWith (recording drawn name) (sdSession from) (sdId from) text 0
    (session, wire) <- either (die . show) pure sent
    ev <- event "send" from session text wire drawn
    pure (from { sdSession = session }, to { sdInbox = sdInbox to ++ [wire] }, ev)

-- | A 32-byte draw is the new X25519 secret first, if the frame carries a
-- new DH key, and ML-KEM's encapsulation randomness otherwise.
receive :: Side -> IO (Side, String)
receive me = do
    (wire, rest) <- case sdInbox me of
        w : ws -> pure (w, ws)
        [] -> die "pq-export: nothing to receive"
    (hdr, _, _) <- maybe (die "pq-export: wire") pure (decodeWire wire)
    dhStep <- newIORef (rsDHRecv (csRatchet (sdSession me)) /= Just (rhDHPublic hdr))
    drawn <- newIORef []
    let name n
            | n /= 32 = die "pq-export: unexpected draw in a receive"
            | otherwise = do
                first <- atomicModifyIORef' dhStep (\s -> (False, s))
                pure (if first then "x25519" else "mlkem-m")
    got <- recvChatMessageWith (recording drawn name) (sdSession me) Nothing wire
    (session, text) <- case got of
        Right (Just (s, _, t)) -> pure (s, t)
        _ -> die "pq-export: a frame was not taken"
    ev <- event "recv" me session text wire drawn
    pure (me { sdSession = session, sdInbox = rest }, ev)

-- | The event, with the epoch secrets if it derived an epoch.
event :: String -> Side -> ChatSession -> ByteString -> ByteString -> IORef [(String, ByteString)] -> IO String
event op before after text wire drawn = do
    draws <- atomicModifyIORef' drawn (\ds -> ([], reverse ds))
    derived <- newEpoch (pqLatest (csPQ (sdSession before))) (csPQ after)
    pure (object
        [ ("op", string op), ("side", show (sdNumber before)), ("data", bytes text)
        , ("random", array [ object [ ("label", string l), ("value", bytes v) ] | (l, v) <- draws ])
        , ("frame", bytes wire), ("derived", array derived) ])

newEpoch :: Word32 -> PQState -> IO [String]
newEpoch old pq
    | pqLatest pq == old = pure []
    | otherwise = do
        key <- maybe (die "pq-export: no epoch key") toByteString (lookup (pqLatest pq) (pqKeys pq))
        root <- toByteString (pqRoot pq)
        pure [ object [ ("epoch", show (pqLatest pq)), ("root", bytes root), ("key", bytes key) ] ]

-- JSON.  Every string written is fixed or hexadecimal: nothing to escape.

string :: String -> String
string s = "\"" ++ s ++ "\""

bytes :: ByteString -> String
bytes = string . hexEncode

array :: [String] -> String
array xs = "[" ++ intercalate "," xs ++ "]"

object :: [(String, String)] -> String
object fields = "{" ++ intercalate "," [ string k ++ ":" ++ v | (k, v) <- fields ] ++ "}"
