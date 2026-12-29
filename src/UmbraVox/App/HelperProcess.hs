-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | The app's side of the helper process ("UmbraVox.Runtime.HelperChild"):
-- start, stop, state and today's count.  What the child says is taken as
-- hostile and no text of it exists here.  A child that ends is started again
-- after a growing pause; after 'endsMax' ends in a row the helper stays off
-- for as long as this 'Helper' lives, which is one start of the app.  A port
-- another program holds is no end: tried again after 'portSeconds'.
module UmbraVox.App.HelperProcess
    ( Helper
    , HelperEnv(..)
    , HelperState(..)
    , OffReason(..)
    , defaultHelperEnv
    , newHelper
    , startHelper
    , stopHelper
    , helperState
    , helperPid
    , helperKeys
    , noteHelperKey
    , storedHelperKeys
    , halfOf
    , selfCommand
    , loaderPrefix
    ) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, evaluate, finally, mask_, try, uninterruptibleMask_)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, nub)
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Environment (getExecutablePath)
import System.FilePath (takeFileName)
import System.IO (Handle, IOMode(..), hClose, hFlush, hGetContents, hSetEncoding, withBinaryFile, withFile)
import System.IO.Unsafe (unsafePerformIO)
import System.Process
#ifndef mingw32_HOST_OS
import System.Posix.Signals (sigKILL, signalProcess)
#endif

import UmbraVox.App.HelpRules (HelpNet(..), HelpState(..), NetKey(..))
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Store (IdentityStore, identityStoreHelp)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (helpersMax)
import UmbraVox.Runtime.HelperFrames

-- | How the child is started, and time and chance.
data HelperEnv = HelperEnv
    { heCommand :: IO (FilePath, [String])
    , heClock   :: IO Double           -- ^ seconds
    , heSleep   :: Double -> IO ()     -- ^ seconds
    , heRandom  :: IO Double           -- ^ 0 to 1
    }

data OffReason = TooManyEnds | ProgramChanged
    deriving stock (Eq, Show)

data HelperState
    = HelperStopped
    | HelperStarting
    | HelperRunning !Int   -- ^ listening; chats helped today
    | HelperPaused         -- ^ the child ended; started again soon
    | HelperPortBusy       -- ^ its port is taken; started again later
    | HelperOff !OffReason
    deriving stock (Eq, Show)

data Helper = Helper
    { hpEnv    :: !HelperEnv
    , hpThread :: !(MVar (Maybe (ThreadId, MVar ())))
    , hpState  :: !(IORef HelperState)
    , hpPid    :: !(IORef (Maybe Pid))
    , hpEnds   :: !(IORef Int)  -- ^ ends in a row
    }

data RunEnd = Ended | OtherProgramSpoke | PortTaken

endsMax :: Int
endsMax = 4

-- | A child that ran this long starts the count of ends anew.
stableSeconds :: Double
stableSeconds = 600

-- | The wait after a taken port.
portSeconds :: Double
portSeconds = 180

-- | 5, 30 and 180 s, each up to half longer.
pauseSeconds :: Int -> Double -> Double
pauseSeconds ends r = 5 * 6 ^ max 0 (ends - 1) * (1 + r / 2)

defaultHelperEnv :: HelperEnv
defaultHelperEnv = HelperEnv selfCommand getMonotonicTime
    (\s -> threadDelay (round (s * 1000000)))
    ((/ 256) . fromIntegral . firstByte <$> randomBytes 1)
  where
    firstByte :: ByteString -> Word8
    firstByte = BS.foldl' (\_ b -> b) 0

-- | One for each start of the app.
newHelper :: HelperEnv -> IO Helper
newHelper how = Helper how <$> newMVar Nothing <*> newIORef HelperStopped
    <*> newIORef Nothing <*> newIORef 0

helperState :: Helper -> IO HelperState
helperState = readIORef . hpState

-- | The child's process, for tests.
helperPid :: Helper -> IO (Maybe Pid)
helperPid = readIORef . hpPid

{-# NOINLINE helperKeysRef #-}
helperKeysRef :: IORef [ByteString]
helperKeysRef = unsafePerformIO (newIORef [])

-- | The public keys of the helpers this process started.
helperKeys :: IO [ByteString]
helperKeys = readIORef helperKeysRef

-- | Count the public key of @secret@ as one of this app's own.
noteHelperKey :: ByteString -> IO ()
noteHelperKey secret = mkNodeIdentity secret >>= mapM_ (\ident ->
    atomicModifyIORef' helperKeysRef (\keys -> (nub (niPublic ident : keys), ())))

-- | 'helperKeys' with the keys the open store holds, so that they count as
-- this app's own before any helper was started.
storedHelperKeys :: IdentityStore -> IO [ByteString]
storedHelperKeys store = do
    state <- identityStoreHelp store
    mapM_ noteHelperKey [ nkSecret k | Just k <- map hnWorks (hpNets state) ]
    helperKeys

-- | A random half: at least one of a list that has any, at most 'helpersMax'.
halfOf :: IO Double -> [a] -> IO [a]
halfOf random entries = some (min helpersMax (max 1 (length entries `div` 2))) entries
  where
    some :: Int -> [b] -> IO [b]
    some n xs
        | n <= 0 || null xs = pure []
        | otherwise = do
            r <- random
            let at = max 0 (min (length xs - 1) (floor (r * fromIntegral (length xs))))
                (before, rest) = splitAt at xs
            (take 1 rest ++) <$> some (n - 1) (before ++ drop 1 rest)

-- | Start, or start again with other settings.  Nothing once off.
startHelper :: Helper -> HelperSettings -> IO ()
startHelper h s = modifyMVar_ (hpThread h) $ \old -> do
    mapM_ endThread old
    readIORef (hpState h) >>= \case
        HelperOff _ -> pure Nothing
        _ -> do
            noteHelperKey (hsKey s)
            writeIORef (hpState h) HelperStarting
            done <- newEmptyMVar
            thread <- mask_ $ forkIOWithUnmask $ \unmask ->
                unmask (supervise h s) `finally` putMVar done ()
            pure (Just (thread, done))

-- | Returns when the child is gone.
stopHelper :: Helper -> IO ()
stopHelper h = modifyMVar_ (hpThread h) $ \old -> do
    mapM_ endThread old
    modifyIORef' (hpState h) stopped
    pure Nothing
  where
    stopped (HelperOff why) = HelperOff why
    stopped _ = HelperStopped

endThread :: (ThreadId, MVar ()) -> IO ()
endThread (thread, done) = killThread thread >> takeMVar done

supervise :: Helper -> HelperSettings -> IO ()
supervise h s = do
    start <- heClock (hpEnv h)
    end <- runChild h s
    lived <- subtract start <$> heClock (hpEnv h)
    case end of
        OtherProgramSpoke -> writeIORef (hpState h) (HelperOff ProgramChanged)
        PortTaken -> restart HelperPortBusy portSeconds
        Ended -> do
            ends <- atomicModifyIORef' (hpEnds h) $ \n ->
                let n' = if lived >= stableSeconds then 1 else n + 1 in (n', n')
            if ends >= endsMax
                then writeIORef (hpState h) (HelperOff TooManyEnds)
                else heRandom (hpEnv h) >>= restart HelperPaused . pauseSeconds ends
  where
    restart waiting seconds = do
        writeIORef (hpState h) waiting
        heSleep (hpEnv h) seconds
        writeIORef (hpState h) HelperStarting
        supervise h s

-- | One child, from its start to its end.
runChild :: Helper -> HelperSettings -> IO RunEnd
runChild h s = either (\(_ :: IOException) -> Ended) id
    <$> try (bracket (spawn h) (dismiss h) (converse h s))

nullDevice :: FilePath
#ifndef mingw32_HOST_OS
nullDevice = "/dev/null"
#else
nullDevice = "NUL"
#endif

-- | No environment, no inherited descriptor, a session of its own.
spawn :: Helper -> IO (Handle, Handle, ProcessHandle)
spawn h = do
    (program, args) <- heCommand (hpEnv h)
    withBinaryFile nullDevice WriteMode $ \nowhere -> do
        (Just input, Just output, _, ph) <- createProcess (proc program args)
            { std_in = CreatePipe, std_out = CreatePipe, std_err = UseHandle nowhere
            , env = Just [], cwd = Just "/", close_fds = True, new_session = True }
        getPid ph >>= writeIORef (hpPid h)
        pure (input, output, ph)

-- | Close its input, which ends it; then ask it to end, then kill it.  Every
-- wait has a bound and nothing interrupts it, so that a child that does not
-- end neither holds the app nor outlives a stop.
dismiss :: Helper -> (Handle, Handle, ProcessHandle) -> IO ()
dismiss h (input, output, ph) = uninterruptibleMask_ $ do
    quietly (hClose input)
    gone <- exitedWithin ph 100   -- 5 s
    unless gone $ do
        quietly (terminateProcess ph)
        asked <- exitedWithin ph 40   -- 2 s
        unless asked $ do
            quietly (killHard ph)
            void (exitedWithin ph 40)
    quietly (hClose output)
    writeIORef (hpPid h) Nothing

quietly :: IO () -> IO ()
quietly act = void (try act :: IO (Either IOException ()))

-- | Polled: 'waitForProcess' cannot be given up.
exitedWithin :: ProcessHandle -> Int -> IO Bool
exitedWithin ph n = getProcessExitCode ph >>= \case
    Just _ -> pure True
    Nothing
        | n <= 0 -> pure False
        | otherwise -> threadDelay 50000 >> exitedWithin ph (n - 1)

-- | 'getPid' has nothing once the process was reaped, so no other process
-- is signalled.
killHard :: ProcessHandle -> IO ()
#ifndef mingw32_HOST_OS
killHard ph = getPid ph >>= mapM_ (signalProcess sigKILL)
#else
killHard = terminateProcess
#endif

converse :: Helper -> HelperSettings -> (Handle, Handle, ProcessHandle) -> IO RunEnd
converse h s (input, output, _) = do
    -- Anew at each start: what a helper leaves out says little.
    relays <- halfOf (heRandom (hpEnv h)) (hsRelays s)
    BS.hPut input (encodeSettings s { hsRelays = relays })
    hFlush input
    hear h output

hear :: Helper -> Handle -> IO RunEnd
hear h output = readFrame output >>= \case
    Nothing -> pure Ended
    Just payload -> case decodeFromChild payload of
        Left OtherProgram -> pure OtherProgramSpoke
        Left BadFrame -> pure Ended
        Right said -> heed h output said

heed :: Helper -> Handle -> FromChild -> IO RunEnd
heed h output = \case
    Failed ChildPortTaken -> pure PortTaken
    Failed ChildNotStarted -> pure Ended
    Ready -> running 0
    Helped n -> running (fromIntegral n)
  where
    running n = writeIORef (hpState h) (HelperRunning n) >> hear h output

-- | This program as a helper.  A package runs it through its own loader
-- (@packaging/linux-x86_64/launcher.sh@), and the executable's path is then
-- the loader's.
selfCommand :: IO (FilePath, [String])
selfCommand = do
    exe <- getExecutablePath
    before <- if "ld-linux" `isPrefixOf` takeFileName exe then loaderArgs else pure []
    pure (exe, before ++ ["relay", "--child", "+RTS", "-N1", "-M256m", "-RTS"])

loaderArgs :: IO [String]
loaderArgs = do
    encoding <- getFileSystemEncoding
    withFile "/proc/self/cmdline" ReadMode $ \file -> do
        hSetEncoding file encoding
        line <- hGetContents file
        _ <- evaluate (length line)
        pure (maybe [] id (loaderPrefix (drop 1 (nulSplit line))))
  where
    nulSplit s = case break (== '\0') s of
        (part, _ : rest) -> part : nulSplit rest
        (part, []) -> [part | not (null part)]

-- | The loader's own arguments up to and including the program it runs.
loaderPrefix :: [String] -> Maybe [String]
loaderPrefix = \case
    option : value : rest
        | option `elem` ["--library-path", "--argv0"] -> ([option, value] ++) <$> loaderPrefix rest
    "--inhibit-cache" : rest -> ("--inhibit-cache" :) <$> loaderPrefix rest
    program : _ | not ("-" `isPrefixOf` program) -> Just [program]
    _ -> Nothing
