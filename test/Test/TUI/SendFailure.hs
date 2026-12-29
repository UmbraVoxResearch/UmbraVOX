-- SPDX-License-Identifier: Apache-2.0
-- | A frame that is encrypted but not written ends the session: after a
-- failed write, or an exception between encrypting and writing, the keys are
-- wiped, the transport is shut down and nothing more can be sent.
module Test.TUI.SendFailure (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (join)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq)
import UmbraVox.Chat.Session
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetError (..), RatchetState (..))
import UmbraVox.Crypto.Signal.PQRatchet (PQState (..))
import UmbraVox.Network.TransportClass (AnyTransport (..), TransportHandle (..))
import UmbraVox.Protocol.Handshake (genIdentity)
import UmbraVox.TUI.Actions.Session (addSessionFor, sendCurrentMessage)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.SendFailure"
    putStrLn (replicate 40 '-')
    results <- sequence [ testWriteFails, testThrowsBeforeWrite ]
    pure (and results)

-- | Counts writes, then runs the hook; records a shutdown.  Nothing arrives.
data Watched = Watched
    { waHook   :: !(IORef (IO ()))
    , waWrites :: !(IORef Int)
    , waShut   :: !(IORef Bool)
    }

instance TransportHandle Watched where
    thSend w _ = do
        atomicModifyIORef' (waWrites w) (\n -> (n + 1, ()))
        join (readIORef (waHook w))
    thRecv _ _ = threadDelay maxBound >> pure BS.empty
    thClose _ = pure ()
    thShutdown w = writeIORef (waShut w) True
    thInfo _ = "watched"

-- | One remote session, selected, with a text in the box.  The write of the
-- session start is not counted.
watched :: IO (AppState, SessionInfo, Watched)
watched = do
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) . Just =<< genIdentity
    w <- Watched <$> newIORef (pure ()) <*> newIORef 0 <*> newIORef False
    mSession <- initChatSession (BS.replicate 32 1) BS.empty (BS.replicate 32 2) (BS.replicate 32 9)
    session <- maybe (ioError (userError "no session")) pure mSession
    sid <- addSessionFor (asConfig st) (AnyTransport w) session "peer" Nothing
    sessions <- readIORef (cfgSessions (asConfig st))
    si <- maybe (ioError (userError "no session row")) pure (Map.lookup sid sessions)
    writeIORef (waWrites w) 0
    writeIORef (asSelected st) 0
    writeIORef (asInputBuf st) "lost text"
    pure (st, si, w)

-- | The keys are zero, the transport is shut, and neither the app nor the
-- session itself sends anything more.
deadAfter :: String -> AppState -> SessionInfo -> Watched -> IO Bool
deadAfter name st si w = do
    ref <- case siCrypto si of
        RatchetCrypto r -> pure r
        _ -> ioError (userError "not a ratchet session")
    session <- readIORef ref
    over <- readIORef (csEnded session)
    keys <- mapM toByteString
        ([ rsRootKey (csRatchet session), rsSendChain (csRatchet session), pqRoot (csPQ session) ]
         ++ map snd (pqKeys (csPQ session)))
    shut <- readIORef (waShut w)
    a <- assertEq (name ++ ": session ended, keys zero, transport shut down") (True, True, True)
        (over, all (BS.all (== 0)) keys, shut)
    before <- readIORef (waWrites w)
    writeIORef (waHook w) (pure ())
    writeIORef (asInputBuf st) "again"
    sendCurrentMessage st
    direct <- sendChatMessage session (BS.replicate 32 5) "again" 0
    after <- readIORef (waWrites w)
    b <- assertEq (name ++ ": nothing more is written") (before, Just SessionEnded)
        (after, either Just (const Nothing) direct)
    pure (a && b)

testWriteFails :: IO Bool
testWriteFails = do
    (st, si, w) <- watched
    writeIORef (waHook w) (throwIO (userError "broken pipe"))
    sendCurrentMessage st
    n <- readIORef (waWrites w)
    ok <- assertEq "write fails: one write was tried" 1 n
    (ok &&) <$> deadAfter "write fails" st si w

-- | The list of waiting messages is given a tail that throws.  Entering the
-- message is fine; reading past its end, after encryption and before the
-- write, raises.
testThrowsBeforeWrite :: IO Bool
testThrowsBeforeWrite = do
    (st, si, w) <- watched
    let tracker = trState (siDelivery si)
    modifyIORef' tracker (\d -> d { dvWaiting = (BS.empty, -1) : error "injected before the write" })
    got <- try (sendCurrentMessage st)
    modifyIORef' tracker (\d -> d { dvWaiting = [] })
    n <- readIORef (waWrites w)
    ok <- assertEq "exception before the write: raised, nothing written" (True, 0)
        (either (\(_ :: SomeException) -> True) (const False) got, n)
    (ok &&) <$> deadAfter "exception before the write" st si w
