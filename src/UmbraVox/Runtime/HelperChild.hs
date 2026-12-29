-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | @umbravox relay --child@: the helper relay as a process of the app.
--
-- It reads no configuration, data folder or identity store and writes no
-- file.  Everything comes in one frame on its input
-- ("UmbraVox.Runtime.HelperFrames"); the end of the input, or anything more
-- on it, ends the whole process at once.
module UmbraVox.Runtime.HelperChild
    ( runHelperChild
    , childServer
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import Data.Word (Word32)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hFlush, hIsTerminalDevice, hPutStrLn, hSetBinaryMode, stderr, stdin, stdout)
#ifndef mingw32_HOST_OS
import System.Posix.Process (exitImmediately)
#endif

import UmbraVox.App.CoreDump (applyChildLimits)
import UmbraVox.Crypto.Random (initCSPRNG)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Runtime.HelperFrames
import UmbraVox.Runtime.HelperProve

runHelperChild :: IO ()
runHelperChild = do
    terminal <- hIsTerminalDevice stdin
    when terminal $ do
        hPutStrLn stderr "umbravox: relay --child is started by the app, not by hand"
        exitWith (ExitFailure 2)
    applyChildLimits
    mapM_ (`hSetBinaryMode` True) [stdin, stdout]
    readFrame stdin >>= mapM_ (begin . decodeSettings)
    endNow

begin :: Either FrameError HelperSettings -> IO ()
begin = \case
    Right s -> serve s
    -- The version of the answer tells the app.
    Left OtherProgram -> say (Failed ChildNotStarted)
    Left BadFrame -> pure ()

-- | Run the relay until the input says to end.
serve :: HelperSettings -> IO ()
serve s = do
    initCSPRNG
    mkNodeIdentity (hsKey s) >>= \case
        Nothing -> say (Failed ChildNotStarted)
        Just ident -> do
            rs <- childServer ident s
            startRelayService rs (fromIntegral (hsPort s)) >>= \case
                Left _ -> say (Failed ChildPortTaken)
                Right _ -> do
                    -- A thread of its own: an app that does not read stops
                    -- the reports, never the relay.
                    _ <- forkIO (say Ready >> report rs 0)
                    _ <- forkIO (proveRelays (defaultProver rs) (niPublic ident) (hsRelays s))
                    awaitEnd

-- | The child's relay, told the addresses it must not extend to.
childServer :: DHTNodeIdentity -> HelperSettings -> IO RelayServer
childServer ident s = do
    rs <- newRelayServer ident (hsLimits s) (pure [])
    setOwnAddresses rs (pure (hsOwn s))
    pure rs

-- | The count, whenever it changed; what could not be sent in time is dropped.
report :: RelayServer -> Word32 -> IO ()
report rs said = do
    threadDelay 1000000
    n <- min helpedMax . fromIntegral <$> relayHelpedToday rs
    when (n /= said) $ say (Helped n)
    report rs n

say :: FromChild -> IO ()
say msg = void (try (BS.hPut stdout (encodeFromChild msg) >> hFlush stdout) :: IO (Either IOException ()))

-- | Returns at the end of the input, a further byte or a read error.
awaitEnd :: IO ()
awaitEnd = void (try (BS.hGetSome stdin 1) :: IO (Either IOException BS.ByteString))

-- | End the process without waiting for any thread or connection.
endNow :: IO ()
#ifndef mingw32_HOST_OS
endNow = exitImmediately ExitSuccess
#else
endNow = exitWith ExitSuccess
#endif
