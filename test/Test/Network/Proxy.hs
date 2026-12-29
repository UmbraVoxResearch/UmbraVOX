-- SPDX-License-Identifier: Apache-2.0
-- | The SOCKS5 proxy setting, against a small proxy on 127.0.0.1: everything
-- goes through it or fails, and no name is looked up here.
module Test.Network.Proxy (runTests) where

import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Exception (IOException, SomeException, bracket, finally, try)
import Control.Monad (forever, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf, nub)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))

import Test.Network.RelayParkUtil (meet, parkAt, unparkAt, waitFor)
import Test.Util (assertEq, getProjectTmpDir, strToBS)
import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.Helping (HelpingEnv(..), defaultHelpingEnv)
import UmbraVox.App.Proxy (proxyStateLine, switchProxy)
import UmbraVox.App.Relays (publicAddressOf)
import UmbraVox.App.Startup (newDefaultAppConfig)
import UmbraVox.App.Switches (loadSwitches, socksProxyKey, storeSettings)
import UmbraVox.Crypto.SecureBytes (fromByteString)
import UmbraVox.Crypto.Signal.X3DH (generateIdentityKey)
import UmbraVox.Identity.CardAddress (publicDialHost)
import UmbraVox.Identity.Store (IdentityStore, createIdentityStore, unlockIdentityStore)
import UmbraVox.Network.BootstrapPeers (systemResolver)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.LiveRelay.Server
    (defaultRelayLimits, newRelayServer, startRelayService, stopRelayService)
import UmbraVox.Network.ProxyState
import UmbraVox.Network.Transport (accept, close, closeListener, connect, deafListener, listenOn)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose, anyRecv, anySend)

runTests :: IO Bool
runTests = and <$> mapM isolated
    [ testAddresses, testRelayThrough, testNoLookup, testProxyDown, testBadAnswers, testSwitchedOff
    , testKept, testOneDoor ]
  where
    -- The route is one value for the process.
    isolated t = t `finally` (setProxyRoute RouteDirect >> setProxyLimitUs defaultProxyLimitUs)

------------------------------------------------------------------------
-- A SOCKS5 proxy
------------------------------------------------------------------------

data Manner = Honest | Refuses | Short | NotSocks | BadType | Silent

data Asked = Asked
    { akUser :: !BS.ByteString
    , akType :: !Word
    , akHost :: !String
    } deriving stock (Eq, Show)

data Fake = Fake
    { fkPort  :: !Int
    , fkAsked :: !(IORef [Asked])
    , fkEnded :: !(IORef Int)  -- ^ clients that closed their side
    }

localSocket :: IO (NS.Socket, Int)
localSocket = do
    sock <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
    NS.bind sock (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
    NS.listen sock 16
    port <- NS.socketPort sock
    pure (sock, fromIntegral port)

withServer :: (NS.Socket -> IO ()) -> (Int -> IO a) -> IO a
withServer serve act = bracket start stop (act . snd . fst)
  where
    start = do
        (sock, port) <- localSocket
        tid <- forkIO $ forever $ do
            (c, _) <- NS.accept sock
            void (forkIO (ignoring (serve c) `finally` NS.close c))
        pure ((sock, port), tid)
    stop ((sock, _), tid) = killThread (tid :: ThreadId) >> NS.close sock

ignoring :: IO () -> IO ()
ignoring act = void (try act :: IO (Either SomeException ()))

withProxy :: Manner -> (Fake -> IO a) -> IO a
withProxy manner act = do
    asked <- newIORef []
    ended <- newIORef 0
    withServer (serveSocks manner asked ended) (\port -> act (Fake port asked ended))

exactly :: NS.Socket -> Int -> IO BS.ByteString
exactly _ 0 = pure BS.empty
exactly s n = do
    b <- NSB.recv s n
    if BS.null b then ioError (userError "closed") else (b <>) <$> exactly s (n - BS.length b)

byteOf :: NS.Socket -> IO Int
byteOf s = fromIntegral . BS.head <$> exactly s 1

sizedOf :: NS.Socket -> IO BS.ByteString
sizedOf s = byteOf s >>= exactly s

serveSocks :: Manner -> IORef [Asked] -> IORef Int -> NS.Socket -> IO ()
serveSocks manner asked ended c = do
    _ <- exactly c 1
    methods <- sizedOf c
    case manner of
        Silent -> untilClosed
        NotSocks -> NSB.sendAll c (strToBS "HTTP/1.1 400 Bad Request\r\n\r\n") >> untilClosed
        Short -> NSB.sendAll c (BS.singleton 5)
        _ -> do
            user <- greet (2 `BS.elem` methods)
            request user
  where
    greet False = NSB.sendAll c (BS.pack [5, 0]) >> pure BS.empty
    greet True = do
        NSB.sendAll c (BS.pack [5, 2])
        _ <- exactly c 1
        user <- sizedOf c
        _ <- sizedOf c
        NSB.sendAll c (BS.pack [1, 0])
        pure user
    request user = do
        _ <- exactly c 3
        atyp <- byteOf c
        host <- case atyp of
            1 -> dotted . BS.unpack <$> exactly c 4
            3 -> C8.unpack <$> sizedOf c
            _ -> ioError (userError "address type")
        p <- BS.unpack <$> exactly c 2
        let port = sum (zipWith (*) (map fromIntegral p) [256, 1]) :: Int
        atomicModifyIORef' asked (\l -> (l ++ [Asked user (fromIntegral atyp) host], ()))
        case manner of
            Refuses -> reply 2 1
            BadType -> reply 0 9 >> untilClosed
            _ -> tunnel port
    dotted = foldr1 (\a b -> a ++ "." ++ b) . map show
    reply status atyp = NSB.sendAll c (BS.pack [5, status, 0, atyp, 0, 0, 0, 0, 0, 0])
    -- Every name is this computer: the lookup happens at the proxy.
    tunnel port = bracket (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \s -> do
        NS.connect s (NS.SockAddrInet (fromIntegral port) (NS.tupleToHostAddress (127, 0, 0, 1)))
        reply 0 1
        back <- forkIO (ignoring (pipe s c))
        pipe c s `finally` killThread back
    pipe from to = do
        b <- NSB.recv from 4096
        if BS.null b then NS.shutdown to NS.ShutdownBoth else NSB.sendAll to b >> pipe from to
    untilClosed = do
        _ <- try (NSB.recv c 4096 >>= \b -> if BS.null b then pure () else ioError (userError "more"))
            :: IO (Either IOException ())
        atomicModifyIORef' ended (\n -> (n + 1, ()))

through :: Int -> IO ()
through port = setProxyRoute (RouteVia (ProxyAddr "127.0.0.1" port))

-- | A listener that counts whoever reaches it.
withTarget :: (Int -> IORef Int -> IO a) -> IO a
withTarget act = do
    count <- newIORef 0
    withServer (\_ -> atomicModifyIORef' count (\n -> (n + 1, ()))) (`act` count)

-- | Why a connection failed; 'Nothing' when it did not.
failureOf :: String -> Int -> IO (Maybe String)
failureOf host port = either (\(e :: SomeException) -> Just (show e)) (const Nothing)
    <$> try (connect host port >>= close)

------------------------------------------------------------------------
-- Tests
------------------------------------------------------------------------

testAddresses :: IO Bool
testAddresses = assertEq "addresses: numeric or localhost with a port, nothing else"
    ( map (Right . uncurry ProxyAddr) [("127.0.0.1", 9050), ("localhost", 1), ("::1", 9150)]
    , replicate 8 False )
    ( map parseProxyAddr ["127.0.0.1:9050", "localhost:1", "[::1]:9150"]
    , map (either (const False) (const True) . parseProxyAddr)
        ["", "127.0.0.1", "proxy.example:9050", "127.0.0.1:0", "127.0.0.1:65536", "256.0.0.1:9", "::1:9050", ":9050"] )

freeRelayPort :: IO Int
freeRelayPort = bracket localSocket (NS.close . fst) (pure . snd)

exchange :: AnyTransport -> AnyTransport -> IO BS.ByteString
exchange from to = do
    anySend from (strToBS "hello through the proxy")
    anyRecv to 23

testRelayThrough :: IO Bool
testRelayThrough = withProxy Honest $ \fake -> do
    ident <- genNodeIdentity
    server <- newRelayServer ident defaultRelayLimits (pure [])
    port <- freeRelayPort
    startRelayService server port >>= \case
        Left e -> assertEq "the relay starts" "" e
        Right service -> flip finally (stopRelayService service) $ do
            through (fkPort fake)
            let one = RelayEntry "relay.invalid" port (niPublic ident)
                two = one { reHost = "other.invalid" }
            ok1 <- parkAndTalk one
            ok2 <- parkAndTalk two
            asked <- readIORef (fkAsked fake)
            a <- assertEq "park and chat through the proxy, at two relays" (True, True) (ok1, ok2)
            b <- assertEq "the proxy got names, as names" [(3, "relay.invalid"), (3, "other.invalid")]
                (nub [ (akType x, akHost x) | x <- asked ])
            -- At each relay a park, a join and an accept.
            let users = map akUser asked
            c <- assertEq "every connection has a user name of its own" (6, 6, False)
                (length users, length (nub users), any BS.null users)
            pure (a && b && c)
  where
    parkAndTalk entry = do
        let rid = BS.replicate 32 (fromIntegral (length (reHost entry)))
        parkAt entry [rid] >>= \case
            Left _ -> pure False
            Right p -> flip finally (unparkAt p) $ meet entry p [rid] >>= \case
                Left _ -> pure False
                Right (j, acceptor) -> do
                    got <- exchange j acceptor
                    anyClose j
                    anyClose acceptor
                    pure (got == strToBS "hello through the proxy")

testNoLookup :: IO Bool
testNoLookup = do
    cfg <- newDefaultAppConfig
    through 1
    looked <- newIORef (0 :: Int)
    let resolver _ = modifyIORef' looked (+ 1) >> pure ["93.184.216.34"]
    relay <- publicAddressOf resolver cfg "relay.invalid"
    local <- publicAddressOf resolver cfg "printer.local"
    card <- publicDialHost "card.invalid"
    system <- systemResolver "localhost"
    n <- readIORef looked
    assertEq "names go on as names; local names are dropped; nothing is looked up"
        (Just "relay.invalid", Nothing, Just "card.invalid", [], 0) (relay, local, card, system, n)

testProxyDown :: IO Bool
testProxyDown = withTarget $ \target count -> do
    dead <- freeRelayPort
    through dead
    why <- failureOf "127.0.0.1" target
    line <- proxyStateLine
    setProxyRoute RouteBlocked
    blocked <- failureOf "127.0.0.1" target
    setProxyRoute RouteDirect
    -- The control connection shows the counter works and was the only one.
    direct <- failureOf "127.0.0.1" target
    seen <- waitFor ((>= 1) <$> readIORef count)
    n <- readIORef count
    none <- proxyStateLine
    assertEq "no proxy, no connection; only the later direct one arrives"
        ( Just "Your proxy does not answer.", Just "Your proxy does not answer."
        , Just "Your proxy does not answer.", Nothing, True, 1, Nothing )
        (why, line, blocked, direct, seen, n, none)

testBadAnswers :: IO Bool
testBadAnswers = withTarget $ \target count -> do
    setProxyLimitUs 500000
    let try' manner = withProxy manner $ \fake -> do
            through (fkPort fake)
            why <- failureOf "127.0.0.1" target
            pure (fake, why)
        silentProxy = Just "Your proxy does not answer."
        closes manner = withProxy manner $ \fake -> do
            through (fkPort fake)
            why <- failureOf "127.0.0.1" target
            closed <- waitFor ((>= 1) <$> readIORef (fkEnded fake))
            pure (why, closed)
    (_, refused) <- try' Refuses
    down <- proxyDown
    (_, short) <- try' Short
    others <- mapM closes [NotSocks, BadType, Silent]
    n <- readIORef count
    a <- assertEq "a refusal is said and is not a silent proxy" (True, False)
        (maybe False ("connection not allowed" `isInfixOf`) refused, down)
    b <- assertEq "short, wrong, unknown and late answers fail and close the socket"
        (silentProxy, replicate 3 (silentProxy, True), 0) (short, others, n)
    pure (a && b)

testSwitchedOff :: IO Bool
testSwitchedOff = do
    let flags = (,) <$> enProxy defaultHelpingEnv <*> proxyInUse
    before <- flags
    through 1
    during <- flags
    port <- freeRelayPort
    listening <- try (listenOn port >>= closeListener) :: IO (Either IOException ())
    deaf <- deafListener
    accepted <- try (accept deaf >>= close) :: IO (Either IOException ())
    setProxyRoute RouteDirect
    again <- try (listenOn port >>= closeListener) :: IO (Either IOException ())
    assertEq "helping off and no listener with a proxy; both back without"
        ((False, False), (True, True), False, False, True)
        (before, during, either (const False) (const True) listening, either (const False) (const True) accepted,
         either (const False) (const True) again)

testKept :: IO Bool
testKept = do
    tmp <- getProjectTmpDir
    let dir = tmp </> "proxy-test"
        path = dir </> "store"
        pass = fromByteString (strToBS "proxy test passphrase")
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    createDirectoryIfMissing True dir
    identity <- generateIdentityKey (BS.pack [1 .. 32]) (BS.pack [33 .. 64])
    created <- pass >>= \pw -> createIdentityStore path pw identity
    ok <- case created of
        Left e -> assertEq "store created" "" (show e)
        Right store -> keptIn store (pass >>= unlockIdentityStore path)
    _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
    pure ok
  where
    keptIn store reopen = do
        cfg <- configOn store
        steps <- newIORef []
        let step :: String -> IO ()
            step name = do
                r <- proxyRoute
                modifyIORef' steps (++ [(name, r == RouteDirect)])
            set = switchProxy cfg (step "off") (step "on")
        _ <- set (Just (ProxyAddr "127.0.0.1" 9050))
        first <- restarted reopen
        _ <- set Nothing
        second <- restarted reopen
        _ <- storeSettings cfg [(socksProxyKey, "not an address")]
        third <- restarted reopen
        order <- readIORef steps
        a <- assertEq "the setting survives a restart, unset goes back, unreadable blocks"
            (Just (RouteVia (ProxyAddr "127.0.0.1" 9050)), Just RouteDirect, Just RouteBlocked)
            (first, second, third)
        b <- assertEq "set before closing; removed only after closing"
            [("off", False), ("on", False), ("off", False), ("on", True)] order
        pure (a && b)
    configOn :: IdentityStore -> IO AppConfig
    configOn store = do
        cfg <- newDefaultAppConfig
        writeIORef (cfgIdentityStore cfg) (Just store)
        pure cfg
    restarted reopen = do
        setProxyRoute RouteDirect
        reopen >>= \case
            Left _ -> pure Nothing
            Right store -> configOn store >>= loadSwitches >> Just <$> proxyRoute

-- | Only these modules open a connection or look up a name.  A new one must
-- go through "UmbraVox.Network.Transport" or ask 'proxyInUse'.
testOneDoor :: IO Bool
testOneDoor = do
    files <- sources "src/UmbraVox"
    found <- mapM (\f -> (,) f . dials <$> readFile f) files
    let others = [ f | (f, True) <- found, not (any (`isSuffixOf` f) allowed) ]
    a <- assertEq "the sources were read" True (length files > 50)
    b <- assertEq "no other module connects or looks up" [] others
    pure (a && b)
  where
    dials src = any (\l -> not (isComment l) && any (`isInfixOf` l) ["NS.connect", "NS.getAddrInfo"]) (lines src)
    isComment l = take 2 (dropWhile (== ' ') l) == "--"
    allowed =
        [ "Network/Transport.hs", "Network/Transport/Socks5.hs"
        -- ask the proxy setting first
        , "Identity/CardAddress.hs", "Network/BootstrapPeers.hs", "Network/DHT/DNSBootstrap.hs"
        -- numeric only, this computer or this network only
        , "Network/DHT/Netgroup.hs", "App/Startup.hs", "Chat/API.hs", "App/OwnRelay.hs", "Network/LocalNet.hs"
        -- not used by the client (bridges and UDP, after the MVP)
        , "Network/Transport/UDP.hs", "Network/Transport/XMPP.hs", "Network/Transport/Discord.hs"
        , "Network/Transport/Matrix.hs", "Network/Transport/SignalServer.hs", "Bridge/Signal/WebSocket.hs" ]
    sources dir = do
        names <- listDirectory dir
        fmap concat . mapM (\n -> do
            let path = dir </> n
            isDir <- doesDirectoryExist path
            if isDir then sources path else pure [ path | ".hs" `isSuffixOf` path ]) $ names
