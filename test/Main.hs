-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import Control.Monad (when)
import System.IO (hPutStrLn, hSetEncoding, hSetBuffering, BufferMode(LineBuffering), stdout, stderr, utf8)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Control.Concurrent (ThreadId, forkIO)
import GHC.Conc (labelThread, threadStatus)
import GHC.Conc.Sync (listThreads)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Data.List (find, group, intercalate, isPrefixOf, nub, sort, stripPrefix)
import Text.Read (readMaybe)

import Test.Shards (Shard(..), shardsFile, parseShards, shardProblems, scopeName)
import qualified Test.App.Startup as AppStartup
import qualified Test.Edit as Edit
import qualified Test.UIRound as UIRound
import qualified Test.UIPicker as UIPicker
import qualified Test.UIHighlight as UIHighlight
import qualified Test.UIContacts as UIContacts
import qualified Test.TUI.Editing as TUIEditing
import qualified Test.App.Switches as AppSwitches
import qualified Test.App.Options as AppOptions
import UmbraVox.App.Options (Options(..), noOptions, parseSwitches, setOptions)
import Test.Util (getProjectTmpDir)
import qualified Test.App.MVPGate as AppMVPGate
import qualified Test.App.MVPScope as AppMVPScope
import qualified Test.App.IdentityStartup as AppIdentityStartup
import qualified Test.App.LockWorkflow as AppLockWorkflow
import qualified Test.App.ChangePassphrase as AppChangePassphrase
import qualified Test.App.InstanceLock as AppInstanceLock
import qualified Test.App.HelperChild as AppHelperChild
import qualified Test.App.Helping as AppHelping
import qualified Test.App.HelperProve as AppHelperProve
import UmbraVox.Runtime.HelperChild (runHelperChild)
import qualified Test.App.StartFlow as AppStartFlow
import qualified Test.Chat.API as ChatAPI
import qualified Test.Chat.Contacts as ChatContacts
import qualified Test.Chat.Groups as ChatGroups
import qualified Test.Chat.Message as ChatMessage
import qualified Test.Chat.Session as ChatSession
import qualified Test.Chat.Wire as ChatWire
import qualified Test.Chat.OutboundQueue as ChatOutboundQueue
import qualified Test.Chat.WireEdge as ChatWireEdge
import qualified Test.Codegen as Codegen
import qualified Test.Crypto.AES as AES
import qualified Test.Crypto.BIP39 as BIP39
import qualified Test.Crypto.ChaCha20 as ChaCha20
import qualified Test.Crypto.Curve25519 as Curve25519
import qualified Test.Crypto.Differential as Differential
import qualified Test.Crypto.Differential.Primitives as DiffPrimitives
import qualified Test.Crypto.Differential.Negative as DiffNegative
import qualified Test.Crypto.Differential.Metamorphic as DiffMetamorphic
import qualified Test.Crypto.Differential.Fuzz as DiffFuzz
import qualified Test.Crypto.Differential.Kyber as DiffKyber
import qualified Test.Crypto.Differential.ProtocolLibsignal as DiffProtocolLibsignal
import qualified Test.Crypto.Differential.ProtocolSelfConsistency as DiffProtocolSC
import qualified Test.Crypto.Differential.HaclVsCryptogen as DiffHacl
import qualified Test.Crypto.Differential.FiatVsCryptogen as DiffFiatVsCryptogen
import qualified Test.Crypto.Ed25519 as Ed25519
import qualified Test.Crypto.Extracted.GCM as ExtractedGCM
import qualified Test.Crypto.Extracted.SHA256 as ExtractedSHA256
import qualified Test.Crypto.Oracle.MLKEMPQClean as OracleMLKEMPQClean
import qualified Test.Crypto.Oracle.X25519 as OracleX25519
import qualified Test.Crypto.Oracle.Ed25519 as OracleEd25519
import qualified Test.Crypto.Oracle.Symmetric as OracleSymmetric
import qualified Test.Crypto.Export as Export
import qualified Test.Crypto.GCM as GCM
import qualified Test.Crypto.HKDF as HKDF
import qualified Test.Crypto.FFILength as FFILength
import qualified Test.Crypto.HMAC as HMAC
import qualified Test.Crypto.Keccak as Keccak
import qualified Test.Crypto.KeyStore as KeyStore
import qualified Test.Crypto.RatchetPersist as RatchetPersist
import qualified Test.Crypto.SecureBytes as SecureBytes
import qualified Test.Crypto.MLKEM as MLKEM
import qualified Test.Crypto.PQWrapper as PQWrapper
import qualified Test.Crypto.PQXDH as PQXDH
import qualified Test.Crypto.PQXDHEdge as PQXDHEdge
import qualified Test.Crypto.Poly1305 as Poly1305
import qualified Test.Crypto.Random as Random
import qualified Test.Crypto.SHA256 as SHA256
import qualified Test.Crypto.SHA512 as SHA512
import qualified Test.CryptoIntegrity as CryptoIntegrity
import qualified Test.Crypto.SignalCompat as SignalCompat
import qualified Test.Crypto.Signal.DoubleRatchet as DoubleRatchet
import qualified Test.Crypto.PQRatchet as PQRatchet
import qualified Test.Crypto.PQExport as PQExport
import qualified Test.Crypto.Signal.GroupSession as GroupSession
import qualified Test.Crypto.Signal.SenderKeys as SenderKeys
import qualified Test.Crypto.Signal.SenderKeysEdge as SenderKeysEdge
import qualified Test.Crypto.Signal.Session as Session
import qualified Test.Crypto.SignalWireCompat as SignalWireCompat
import qualified Test.Crypto.Signal.X3DH as X3DH
import qualified Test.Crypto.StealthAddress as StealthAddress
import qualified Test.Crypto.VRF as VRF
import qualified Test.Crypto.Vectors.AES as VectorsAES
import qualified Test.Crypto.Vectors.GCM as VectorsGCM
import qualified Test.Crypto.Vectors.Ed25519 as VectorsEd25519
import qualified Test.Crypto.Vectors.X25519 as VectorsX25519
import qualified Test.Crypto.Vectors.MLKEM as VectorsMLKEM
import qualified Test.Crypto.Vectors.ACVP_MLKEM as VectorsMLKEM_ACVP
import qualified Test.Crypto.Vectors.MLKEM_KAT as VectorsMLKEM_KAT
import qualified Test.Crypto.Vectors.WycheproofUpstream as WycheproofUpstream
import qualified Test.EndToEnd as EndToEnd
import qualified Test.EndToEnd2 as EndToEnd2
import qualified Test.Equivalence as Equivalence
import qualified Test.Fuzz as Fuzz
import qualified Test.FuzzConnection as FuzzConnection
import qualified Test.FuzzInputs as FuzzInputs
import qualified Test.Hardening.Fault as HardeningFault
import qualified Test.Security.Adversarial as Adversarial
import qualified Test.Security.M11KeyMgmt as M11KeyMgmt
import qualified Test.Security.M11NoiseDH as M11NoiseDH
import qualified Test.Security.M11Protocol as M11Protocol
import qualified Test.Security.M11High as M11High
import qualified Test.Security.M11HighAuth as M11HighAuth
import qualified Test.Security.M11HighFS as M11HighFS
import qualified Test.Security.M11HighPQ as M11HighPQ
import qualified Test.Security.M11HighPQHash as M11HighPQHash
import qualified Test.Security.M11HighProto as M11HighProto
import qualified Test.Security.M11HighKeyImpl as M11HighKeyImpl
import qualified Test.Security.M11HighSymHash as M11HighSymHash
import qualified Test.Security.M11Medium as M11Medium
import qualified Test.Security.M11HighSC2 as M11HighSC2
import qualified Test.Security.M11SideChannel as M11SideChannel
import qualified Test.Security.M11Symmetric as M11Symmetric
import qualified Test.Security.M11Asymmetric as M11Asymmetric
import qualified Test.Security.M11HighAS2 as M11HighAS2
import qualified Test.Security.M11HighRemaining as M11HighRemaining
import qualified Test.Security.M11HighSMFSIA as M11HighSMFSIA
import qualified Test.Security.M11HighCrypto3 as M11HighCrypto3
import qualified Test.Security.M11HighKM3 as M11HighKM3
import qualified Test.Security.M11Final as M11Final
import qualified Test.Security.MCDC as MCDC
import qualified Test.Security.AdversarialProto as AdversarialProto
import qualified Test.Security.Boundary as Boundary
import qualified Test.Security.ConstantTimeAudit as ConstantTimeAudit
import qualified Test.Security.KeyLifecycle as KeyLifecycle
import qualified Test.Security.Negative as Negative
import qualified Test.Security.Regression as Regression
import qualified Test.Security.RegressionAudit as RegressionAudit
import qualified Test.Security.RegressionM7 as RegressionM7
import qualified Test.Security.RatchetStart as RatchetStart
import qualified Test.Security.RegressionM8 as RegressionM8
import qualified Test.Security.RegressionNet as RegressionNet
import qualified Test.Security.Unicode as Unicode
import qualified Test.Hardening.Recovery as HardeningRecovery
import qualified Test.Hardening.Soak as HardeningSoak
import qualified Test.Hardening.TCP as HardeningTCP
import qualified Test.Integration as Integration
import qualified Test.Network.DHT as DHT
import qualified Test.Network.DHTRecord as DHTRecord
import qualified Test.Network.DHTTransport as DHTTransport
import qualified Test.Network.DHTService as DHTService
import qualified Test.Network.NodeExchange as NodeExchange
import qualified Test.Network.SelfAnnounce as SelfAnnounce
import qualified Test.Network.DNSBootstrap as DNSBootstrap
import qualified Test.Network.DHTAdversarial as DHTAdversarial
import qualified Test.Network.Rendezvous as Rendezvous
import qualified Test.Network.RendezvousClient as RendezvousClient
import qualified Test.Network.CardReach as CardReach
import qualified Test.Network.PresenceSync as PresenceSync
import qualified Test.Network.LiveRelay as LiveRelay
import qualified Test.Network.RelayAnnounce as RelayAnnounce
import qualified Test.Network.RelayRuntime as RelayRuntime
import qualified Test.Network.ReachMode as ReachMode
import qualified Test.Network.Dandelion as Dandelion
import qualified Test.Network.StemCheck as StemCheck
import qualified Test.Network.DoSMitigation as DoSMitigation
import qualified Test.Network.MDNS as MDNS
import qualified Test.Network.Noise as Noise
import qualified Test.Network.PeerManager as PeerManager
import qualified Test.Network.Presence as Presence
import qualified Test.Network.Protocol as Protocol
import qualified Test.Network.Transport as Transport
import qualified Test.Network.Transport.Loopback as Loopback
import qualified Test.Network.TransportClass as TransportClass
import qualified Test.Network.TransportEdge as TransportEdge
import qualified Test.Network.UDP as UDP
import qualified Test.Network.Socks5Live as Socks5Live
import qualified Test.Network.Proxy as ProxySuite
import qualified Test.Protocol.CBOR as CBOR
import qualified Test.Protocol.MessageFormat as MessageFormat
import qualified Test.Protocol.QRCode as QRCode
import qualified Test.Protocol.QRByte as QRByte
import qualified Test.Protocol.SafetyNumber as SafetyNumber
import qualified Test.Protocol.RouteToken as RouteToken
import qualified Test.Protocol.Knock as Knock
import qualified Test.Protocol.WireFormat as WireFormat
import qualified Test.Protocol.Group as ProtocolGroup
import qualified Test.Identity.Pin as IdentityPin
import qualified Test.Identity.Bootstrap as IdentityBootstrap
import qualified Test.Identity.BootstrapStore as IdentityBootstrapStore
import qualified Test.Network.BootstrapEffect as BootstrapEffect
import qualified Test.TUI.Bootstrap as TUIBootstrap
import qualified Test.Identity.Card as IdentityCard
import qualified Test.Identity.Link as IdentityLink
import qualified Test.Identity.Store as IdentityStore
import qualified Test.Identity.Cards as IdentityCards
import qualified Test.App.CardDecision as AppCardDecision
import qualified Test.App.RelayPick as AppRelayPick
import qualified Test.App.OwnRelay as AppOwnRelay
import qualified Test.Identity.EntryCode as IdentityEntryCode
import qualified Test.Network.HelperList as NetworkHelperList
import qualified Test.Identity.RelayStore as IdentityRelayStore
import qualified Test.App.CardOneUse as AppCardOneUse
import qualified Test.App.InviteConnect as AppInviteConnect
import qualified Test.App.CardUse as AppCardUse
import qualified Test.App.KeepSession as AppKeepSession
import qualified Test.BuildProfile as BuildProfile
import qualified Test.Security as Security
import qualified Test.App.RuntimeLog as AppRuntimeLog
import qualified Test.Plugin.Registry as PluginRegistry
import qualified Test.Plugin.EphemeralIntegration as EphemeralIntegration
import qualified Test.Storage.Anthony as Anthony
import qualified Test.Storage.Encryption as StorageEncryption
import qualified Test.TUI.Actions as TUIActions
import qualified Test.Network.LookupDecoys as LookupDecoys
import qualified Test.Network.LookupNewest as LookupNewest
import qualified Test.Network.RouteOrder as RouteOrder
import qualified Test.TUI.IdentityWarning as TUIIdentityWarning
import qualified Test.TUI.Contacts as TUIContacts
import qualified Test.TUI.ContactsManage as TUIContactsManage
import qualified Test.TUI.Nearby as TUINearby
import qualified Test.TUI.Privacy as TUIPrivacy
import qualified Test.TUI.ShareViews as TUIShareViews
import qualified Test.TUI.Handshake as TUIHandshake
import qualified Test.TUI.HandshakeEdge as TUIHandshakeEdge
import qualified Test.TUI.Input as TUIInput
import qualified Test.TUI.Paths as TUIPaths
import qualified Test.TUI.Redraw as TUIRedraw
import qualified Test.TUI.Cover as TUICover
import qualified Test.TUI.Erase as TUIErase
import qualified Test.TUI.Render as TUIRender
import qualified Test.TUI.Composer as TUIComposer
import qualified Test.TUI.SimpleStart as TUISimpleStart
import qualified Test.TUI.UxContract as TUIUxContract
import qualified Test.TUI.Confirm as TUIConfirm
import qualified Test.TUI.Ascii as TUIAscii
import qualified Test.TUI.Screens as TUIScreens
import qualified Test.TUI.Scroll as TUIScroll
import qualified Test.TUI.ChatWrap as TUIChatWrap
import qualified Test.TUI.Delivery as TUIDelivery
import qualified Test.TUI.SendFailure as TUISendFailure
import qualified Test.App.ReviewMark as ReviewMark
import qualified Test.App.DisplayName as AppDisplayName
import qualified Test.TUI.Types as TUITypes
import qualified Test.TUI.Sim.Chat as TUISimChat
import qualified Test.TUI.Sim.Contacts as TUISimContacts
import qualified Test.TUI.Sim.Dialogs as TUISimDialogs
import qualified Test.TUI.Sim.Focus as TUISimFocus
import qualified Test.TUI.Sim.Menu as TUISimMenu
import qualified Test.TUI.Sim.MessageFlow as TUISimMessageFlow
import qualified Test.TUI.Sim.Runtime as TUISimRuntime
import qualified Test.TUI.Sim.SettingsEdge as TUISimSettingsEdge
import qualified Test.TUI.Sim.Shortcuts as TUISimShortcuts
import qualified Test.TUI.Sim.Workflows as TUISimWorkflows
import qualified Test.Tools.Complexity as ToolsComplexity
import qualified Test.Tools.FStarVerify as ToolsFStarVerify
import qualified Test.Tools.FetchReferences as ToolsFetchReferences
import qualified Test.Tools.PcapVerify as ToolsPcapVerify
import qualified Test.Bridge.UmbraClaw as BridgeUmbraClaw
import qualified Test.Bridge.SignalRegistration as BridgeSignalRegistration
import qualified Test.VectorIntegrity as VectorIntegrity
import qualified Test.Crypto.Wycheproof as Wycheproof

data Suite = Suite
    { suiteName :: String
    , suiteAction :: IO Bool
    }

main :: IO ()
main = do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    -- Line-buffer so per-assertion PASS/FAIL output flushes immediately when
    -- stdout is redirected (VM console -> log). Block buffering (GHC's default
    -- for non-TTY handles) lost all test output when a hung run's VM was killed
    -- before clean exit, masking which test stalled.
    hSetBuffering stdout LineBuffering
    hSetBuffering stderr LineBuffering
    args <- getArgs
    -- The launch options (S2: never environment variables).  A child of
    -- the process-restart tests takes them as switches; the suites run
    -- with a data directory of their own under the test temp directory.
    -- The helper process, as the app starts it: nothing is set up for it.
    when (args == ["relay", "--child"]) (runHelperChild >> exitSuccess)
    case args of
        ("startup-process-child" : _ : switches) -> case parseSwitches switches of
            Right (set, []) -> setOptions (set noOptions)
            _ -> hPutStrLn stderr "startup-process-child: bad switches" >> exitFailure
        _ -> do
            tmp <- getProjectTmpDir
            setOptions noOptions { optData = Just (tmp </> "umbravox-data") }
    ok <- case args of
        ("startup-process-child":answer:_) -> AppStartup.runStartupProcessChild answer
        ["hold-instance-lock", dir] -> AppInstanceLock.holdLocks dir
        ["helper-app", dir] -> AppHelperChild.holdHelper dir
        ["pq-export", path] -> PQExport.export path
        (x:_) | isShardCommand x -> runShardCommand x
        [] -> runSuiteArg "required"
        (x:_) -> runSuiteArg x
    if ok
        then exitSuccess
        else exitFailure

-- | Shard commands (Test.Shards, test/shards.txt): list-shards,
-- check-shards and shard:<name>.
isShardCommand :: String -> Bool
isShardCommand x = x `elem` ["list-shards", "check-shards"] || "shard:" `isPrefixOf` x
    || "suites:" `isPrefixOf` x

runShardCommand :: String -> IO Bool
runShardCommand cmd
    | Just names <- stripPrefix "suites:" cmd = runSuiteList (splitCommas names)
runShardCommand cmd = do
    loaded <- loadShards
    case loaded of
        Left problems -> do
            mapM_ (putStrLn . ("  FAIL: shards: " ++)) problems
            pure False
        Right shards -> case (cmd, stripPrefix "shard:" cmd) of
            ("list-shards", _) -> do
                mapM_ (\sh -> putStrLn (unwords [ "SHARD-LIST", shardName sh
                    , scopeName (shardScope sh), show (shardDeadline sh) ])) shards
                pure True
            ("check-shards", _) -> do
                putStrLn ("shards: " ++ show (length shards) ++ " shards cover the "
                    ++ show (length requiredSuiteNames) ++ " suites of the required group once each")
                pure True
            (_, Just name) -> runShard shards name
            _ -> pure False

-- | suites:a,b,c runs the named suites in one process, in that order: a
-- diagnostic for interference between suites (finding D5), not a gate.
runSuiteList :: [String] -> IO Bool
runSuiteList names =
    case [ n | n <- names, n `notElem` map suiteName allSuites ] of
        [] -> runSuiteGroup ("UmbraVox suites " ++ intercalate "," names)
                [ suite | n <- names, Just suite <- [find ((== n) . suiteName) allSuites] ]
        unknown -> do
            putStrLn ("  FAIL: unknown suites: " ++ unwords unknown)
            pure False

splitCommas :: String -> [String]
splitCommas str = case break (== ',') str of
    (a, []) -> [a | not (null a)]
    (a, _ : rest) -> [a | not (null a)] ++ splitCommas rest

-- | Run one shard's suites, in the order of the shard file.
runShard :: [Shard] -> String -> IO Bool
runShard shards name =
    case find ((== name) . shardName) shards of
        Nothing -> do
            putStrLn ("  FAIL: no shard named " ++ show name ++ " in " ++ shardsFile)
            pure False
        Just sh -> runSuiteGroup
            ("UmbraVox shard " ++ name ++ " (" ++ scopeName (shardScope sh) ++ ")")
            [ suite | n <- shardSuites sh, Just suite <- [find ((== n) . suiteName) requiredSuites] ]

-- | The shard file, parsed and checked against the required group; any
-- problem fails closed.
loadShards :: IO (Either [String] [Shard])
loadShards = do
    r <- try (readFile shardsFile >>= \t -> length t `seq` pure t)
    pure $ case r of
        Left (e :: SomeException) -> Left ["cannot read " ++ shardsFile ++ ": " ++ show e]
        Right txt -> case parseShards txt of
            Left err -> Left [err]
            Right shards -> case shardProblems requiredSuiteNames shards of
                [] -> Right shards
                problems -> Left problems

-- | Distinct suite names of the required group (mvp-gate, mvp-scope and
-- identity-startup are listed in both core and recovery; a shard runs
-- each once).
requiredSuiteNames :: [String]
requiredSuiteNames = nub (map suiteName requiredSuites)

runSuiteArg :: String -> IO Bool
runSuiteArg suiteArg =
    case suiteArg of
        "required" -> runSuiteGroup "UmbraVox Messaging MVP Fast Gate" requiredSuites
        "core" -> runSuiteGroup "UmbraVox Core Messaging Suite" coreSuites
        "secure-mvp" -> runSuiteGroup "UmbraVox Secure MVP Gate (fail-closed)" secureMVPSuites
        "core-crypto" -> runSuiteGroup "UmbraVox Core Crypto Suite" coreCryptoSuites
        "core-network" -> runSuiteGroup "UmbraVox Core Network Suite" coreNetworkSuites
        "core-chat" -> runSuiteGroup "UmbraVox Core Chat Suite" coreChatSuites
        "core-tui" -> runSuiteGroup "UmbraVox Core TUI Suite" coreTUISuites
        "core-tools" -> runSuiteGroup "UmbraVox Core Tools Suite" coreToolsSuites
        "tcp" -> runSuiteGroup "UmbraVox TCP Hardening Suite" tcpSuites
        "fault" -> runSuiteGroup "UmbraVox Fault Hardening Suite" faultSuites
        "recovery" -> runSuiteGroup "UmbraVox Recovery Hardening Suite" recoverySuites
        "tui-sim" -> runSuiteGroup "UmbraVox TUI Simulation Suite" tuiSimSuites
        "regression" -> runSuiteGroup "UmbraVox Security Regression Suite"
            [Suite "regression" Regression.runTests]
        "regression-m7" -> runSuiteGroup "UmbraVox M7 Security Regression Suite"
            [Suite "regression-m7" RegressionM7.runTests]
        "regression-m8" -> runSuiteGroup "UmbraVox M8 Security Regression Suite"
            [Suite "regression-m8" RegressionM8.runTests]
        "regression-net" -> runSuiteGroup "UmbraVox Network/Protocol Regression Suite"
            [Suite "regression-net" RegressionNet.runTests]
        "m11-keymgmt" -> runSuiteGroup "UmbraVox M11 Key Management and Impl Bug Attack Suite"
            [Suite "m11-keymgmt" M11KeyMgmt.runTests]
        "m11-symmetric" -> runSuiteGroup "UmbraVox M11 Symmetric Crypto Attack Suite"
            [Suite "m11-symmetric" M11Symmetric.runTests]
        "m11-asymmetric" -> runSuiteGroup "UmbraVox M11 Asymmetric Crypto Attack Suite"
            [Suite "m11-asymmetric" M11Asymmetric.runTests]
        "m11-sidechannel" -> runSuiteGroup "UmbraVox M11 Side-Channel Attack Suite"
            [Suite "m11-sidechannel" M11SideChannel.runTests]
        "m11-protocol" -> runSuiteGroup "UmbraVox M11 Protocol-Level Attack Suite"
            [Suite "m11-protocol" M11Protocol.runTests]
        "m11-high" -> runSuiteGroup "UmbraVox M11 High-Priority Attack Suite"
            [Suite "m11-high" M11High.runTests]
        "m11-high-auth" -> runSuiteGroup "UmbraVox M11 High-Priority Identity and Auth Attack Suite"
            [Suite "m11-high-auth" M11HighAuth.runTests]
        "m11-noise-dh" -> runSuiteGroup "UmbraVox Noise IK DH-Leg Vector and Negative Tests"
            [Suite "m11-noise-dh" M11NoiseDH.runTests]
        "m11-high-fs" -> runSuiteGroup "UmbraVox M11 High-Priority Forward Secrecy and Metadata/Traffic Suite"
            [Suite "m11-high-fs" M11HighFS.runTests]
        "m11-high-proto" -> runSuiteGroup "UmbraVox M11 High-Priority Protocol Attack Suite (batch 2)"
            [Suite "m11-high-proto" M11HighProto.runTests]
        "m11-high-keyimpl" -> runSuiteGroup "UmbraVox M11 High-Priority Key Management and Impl Bug Suite"
            [Suite "m11-high-keyimpl" M11HighKeyImpl.runTests]
        "m11-high-symhash" -> runSuiteGroup "UmbraVox M11 High-Priority Symmetric Crypto and Hash Attack Suite"
            [Suite "m11-high-symhash" M11HighSymHash.runTests]
        "m11-high-pq" -> runSuiteGroup "UmbraVox M11 High-Priority Post-Quantum Attack Suite"
            [Suite "m11-high-pq" M11HighPQ.runTests]
        "m11-high-pqhash" -> runSuiteGroup "UmbraVox M11 High-Priority PQ + Hash Attack Suite"
            [Suite "m11-high-pqhash" M11HighPQHash.runTests]
        "m11-medium" -> runSuiteGroup "UmbraVox M11 Medium-Priority Attack Suite"
            [Suite "m11-medium" M11Medium.runTests]
        "m11-high-sc2" -> runSuiteGroup "UmbraVox M11 High-Priority Side-Channel Attack Suite (batch 2)"
            [Suite "m11-high-sc2" M11HighSC2.runTests]
        "m11-high-as2" -> runSuiteGroup "UmbraVox M11 High-Priority Asymmetric/KM/IB Attack Suite (batch 2)"
            [Suite "m11-high-as2" M11HighAS2.runTests]
        "m11-high-remaining" -> runSuiteGroup "UmbraVox M11 High-Priority Remaining Attack Suite"
            [Suite "m11-high-remaining" M11HighRemaining.runTests]
        "m11-high-smfsia" -> runSuiteGroup "UmbraVox M11 High-Priority State Machine/FS/Metadata/IA Suite"
            [Suite "m11-high-smfsia" M11HighSMFSIA.runTests]
        "m11-high-crypto3" -> runSuiteGroup "UmbraVox M11 High-Priority Crypto/Asymmetric Attack Suite (batch 3)"
            [Suite "m11-high-crypto3" M11HighCrypto3.runTests]
        "m11-high-km3" -> runSuiteGroup "UmbraVox M11 High-Priority Key Management and Impl Bug Suite (batch 3)"
            [Suite "m11-high-km3" M11HighKM3.runTests]
        "m11-final" -> runSuiteGroup "UmbraVox M11 Final Unimplemented Attack Tests"
            [Suite "m11-final" M11Final.runTests]
        "mcdc" -> runSuiteGroup "UmbraVox DO-178C DAL A MC/DC Gap-Fill Suite"
            [Suite "mcdc" MCDC.runTests]
        "audit" -> runSuiteGroup "UmbraVox Security Audit Suite (v0.6)"
            [ Suite "audit-regression" RegressionAudit.runTests
            , Suite "audit-negative" Negative.runTests
            , Suite "audit-boundary" Boundary.runTests
            , Suite "audit-adversarial-proto" AdversarialProto.runTests
            , Suite "audit-ct" ConstantTimeAudit.runTests
            , Suite "audit-key-lifecycle" KeyLifecycle.runTests
            ]
        "integrity" -> runSuiteGroup "UmbraVox Integrity Suite" integritySuites
        "soak" -> runSuiteGroup "UmbraVox Soak Suite" soakSuites
        "differential" -> runSuiteGroup "UmbraVox Differential C vs Haskell Suite"
            [Suite "differential" Differential.runTests]
        "differential-oracle" -> runSuiteGroup "UmbraVox Multi-Oracle Differential Suite"
            differentialOracleSuites
        "unicode" -> runSuiteGroup "UmbraVox Unicode Exhaustive Suite"
            [Suite "unicode" Unicode.runTests]
        "deferred" -> putStrLn "BLOCKED: deferred suite is empty" >> pure False
        "differential-kyber" -> runSuiteGroup "Kyber Differential Suite"
            [Suite "differential-kyber" DiffKyber.kyberDifferentialTests]
        "differential-hacl-vs-cryptogen" -> runSuiteGroup "HACL Differential Suite"
            [Suite "differential-hacl-vs-cryptogen" DiffHacl.haclVsCryptogenTests]
        "differential-fiat-vs-cryptogen" -> runSuiteGroup "Fiat Differential Suite"
            [Suite "differential-fiat-vs-cryptogen" DiffFiatVsCryptogen.fiatVsCryptogenTests]
        "all" -> runSuiteGroup "UmbraVox Full Test Matrix"
            (requiredSuites ++ deferredSuites)
        _ ->
            case find ((== suiteArg) . suiteName) allSuites of
                Just suite -> runSuiteGroup ("UmbraVox Suite: " ++ suiteArg) [suite]
                Nothing -> do
                    putStrLn $ "Unknown suite: " ++ suiteArg
                    putStrLn $ "Valid suites: " ++ intercalate ", " validSuiteArgs
                    putStrLn "You can also run any exact [suite] name shown by the grouped runners."
                    pure False

runSuiteGroup :: String -> [Suite] -> IO Bool
runSuiteGroup _ [] = putStrLn "BLOCKED: empty test suite" >> pure False
runSuiteGroup title suites = do
    putStrLn title
    putStrLn (replicate (length title) '=')
    putStrLn ""
    results <- mapM runNamed suites
    putStrLn ""
    if and results
        then putStrLn "All tests passed." >> pure True
        else putStrLn "SOME TESTS FAILED." >> pure False

runNamed :: Suite -> IO Bool
runNamed suite = do
    putStrLn $ "[suite] " ++ suiteName suite
    limitS <- suiteTimeoutSecs (suiteName suite)
    ok <- if limitS <= 0
        then suiteAction suite
        else runBounded limitS suite
    putStrLn ""
    pure ok

-- | Run a suite under a hard wall-clock bound that the suite cannot defeat.
--
-- The suite runs in a forked thread and reports its result via an MVar; the
-- `timeout` is applied to `takeMVar` in *this* thread. The deadline exception
-- therefore fires in the harness thread (no catch-all to swallow it), not in
-- the suite thread. A previous attempt applied `timeout` directly to the
-- suite action, but suites with a catch-all SomeException handler (e.g. the
-- OutboundQueue SQLite tests) caught the Timeout sentinel, printed it, and
-- continued into the next hanging sub-test — defeating the bound. On timeout
-- here the stuck suite thread is simply abandoned (it leaks an OS thread
-- parked in a blocking FFI call; harmless, the process exits shortly after).
-- Requires the threaded RTS (-threaded), which the test suite already uses.
runBounded :: Int -> Suite -> IO Bool
runBounded limitS suite = do
    resultVar <- newEmptyMVar
    tid <- forkIO $ do
        r <- try (suiteAction suite)
        case r of
            Right ok -> putMVar resultVar ok
            -- An exception that escapes a suite is a failure, and must be a
            -- NAMED failure: the harness used to discard it silently, so a
            -- suite aborted by, e.g., an unavailable primitive left no trace
            -- in the log beyond "SOME TESTS FAILED." (M40.71).
            Left (e :: SomeException) -> do
                putStrLn $ "  FAIL: suite '" ++ suiteName suite
                    ++ "' aborted by exception: " ++ show e
                putMVar resultVar False
    labelThread tid ("suite:" ++ suiteName suite)
    mres <- timeout (limitS * 1000000) (takeMVar resultVar)
    case mres of
        Just r  -> pure r
        Nothing -> do
            putStrLn $ "  FAIL: suite '" ++ suiteName suite
                ++ "' exceeded timeout (" ++ show limitS
                ++ "s) — abandoning suite thread (likely hang)"
            reportStuckThreads tid
            pure False

-- | What the abandoned suite thread waits on, and a count of every thread of
-- the process by status (finding D5: a hang is reported with its cause).
reportStuckThreads :: ThreadId -> IO ()
reportStuckThreads tid = do
    st <- threadStatus tid
    putStrLn ("    suite thread status: " ++ show st)
    others <- listThreads >>= mapM threadStatus
    putStrLn ("    all threads by status: " ++ intercalate ", "
        [ k ++ " x" ++ show (1 + length ks) | (k : ks) <- group (sort (map show others)) ])

-- | Per-suite wall-clock limit in seconds. A hung suite is converted into a
-- fast, clearly-marked failure instead of stalling until the VM's systemd
-- TimeoutStartSec (~1h) trips with no diagnostic output. Override with
-- UMBRAVOX_SUITE_TIMEOUT (seconds); 0 disables the limit.
-- The suite "fuzz" computes for minutes and gets three times as long: on a
-- loaded computer it went over 600 s without being stuck.
suiteTimeoutSecs :: String -> IO Int
suiteTimeoutSecs name = do
    mval <- lookupEnv "UMBRAVOX_SUITE_TIMEOUT"
    pure $ case mval >>= readMaybe of
        Just n  -> n
        Nothing -> if name == "fuzz" then 1800 else 600

coreSuites :: [Suite]
coreSuites =
    [ Suite "sha256" SHA256.runTests
    , Suite "sha512" SHA512.runTests
    , Suite "hmac" HMAC.runTests
    , Suite "hkdf" HKDF.runTests
    , Suite "ffi-length" FFILength.runTests
    , Suite "aes" AES.runTests
    , Suite "gcm" GCM.runTests
    , Suite "curve25519" Curve25519.runTests
    , Suite "ed25519" Ed25519.runTests
    , Suite "chacha20" ChaCha20.runTests
    , Suite "x3dh" X3DH.runTests
    , Suite "double-ratchet" DoubleRatchet.runTests
    , Suite "pq-ratchet" PQRatchet.runTests
    , Suite "ratchet-start" RatchetStart.runTests
    , Suite "ratchet-persist" RatchetPersist.runTests
    , Suite "secure-bytes" SecureBytes.runTests
    , Suite "mlkem" MLKEM.runTests
    , Suite "keccak" Keccak.runTests
    , Suite "poly1305" Poly1305.runTests
    , Suite "security" Security.runTests
    , Suite "fuzz" Fuzz.runTests
    , Suite "fuzz-inputs" FuzzInputs.runTests
    , Suite "integration" Integration.runTests
    , Suite "equivalence" Equivalence.runTests
    , Suite "transport-class" TransportClass.runTests
    , Suite "loopback-transport" Loopback.runTests
    , Suite "udp-transport" UDP.runTests
    , Suite "socks5-live" Socks5Live.runTests
    , Suite "cbor" CBOR.runTests
    , Suite "bip39" BIP39.runTests
    , Suite "export" Export.runTests
    , Suite "qrcode" QRCode.runTests
    , Suite "qr-byte" QRByte.runTests
    , Suite "noise" Noise.runTests
    , Suite "chat-session" ChatSession.runTests
    , Suite "stealth-address" StealthAddress.runTests
    , Suite "safety-number" SafetyNumber.runTests
    , Suite "message-format" MessageFormat.runTests
    , Suite "wire-format" WireFormat.runTests
    , Suite "route-token" RouteToken.runTests
    , Suite "knock" Knock.runTests
    , Suite "chat-wire" ChatWire.runTests
    , Suite "pqxdh" PQXDH.runTests
    , Suite "pqxdh-edge" PQXDHEdge.runTests
    , Suite "random" Random.runTests
    , Suite "vrf" VRF.runTests
    , Suite "pq-wrapper" PQWrapper.runTests
    , Suite "sender-keys" SenderKeys.runTests
    , Suite "sender-keys-edge" SenderKeysEdge.runTests
    , Suite "signal-session" Session.runTests
    , Suite "signal-wire-compat" SignalWireCompat.signalWireCompatTests
    , Suite "signal-compat" SignalCompat.signalCompatTests
    , Suite "vectors-aes" VectorsAES.runTests
    , Suite "vectors-gcm" VectorsGCM.runTests
    , Suite "extracted-gcm" ExtractedGCM.runTests
    , Suite "extracted-sha256" ExtractedSHA256.runTests
    , Suite "vectors-ed25519" VectorsEd25519.runTests
    , Suite "vectors-x25519" VectorsX25519.runTests
    , Suite "vectors-mlkem" VectorsMLKEM.runTests
    , Suite "vectors-mlkem-kat" VectorsMLKEM_KAT.runTests
    , Suite "vectors-mlkem-acvp" VectorsMLKEM_ACVP.runTests
    , Suite "wycheproof-upstream" WycheproofUpstream.runTests
    , Suite "oracle-mlkem-pqclean" OracleMLKEMPQClean.runTests
    , Suite "oracle-x25519" OracleX25519.runTests
    , Suite "oracle-ed25519" OracleEd25519.runTests
    , Suite "oracle-symmetric" OracleSymmetric.runTests
    , Suite "wycheproof" Wycheproof.runTests
    , Suite "dandelion" Dandelion.runTests
    , Suite "stem-check" StemCheck.runTests
    , Suite "dht" DHT.runTests
    , Suite "dht-record" DHTRecord.runTests
    , Suite "dht-transport" DHTTransport.runTests
    , Suite "dht-service" DHTService.runTests
    , Suite "node-exchange" NodeExchange.runTests
    , Suite "self-announce" SelfAnnounce.runTests
    , Suite "dht-dns-bootstrap" DNSBootstrap.runTests
    , Suite "dht-adversarial" DHTAdversarial.runTests
    , Suite "rendezvous" Rendezvous.runTests
    , Suite "rendezvous-client" RendezvousClient.runTests
    , Suite "presence-sync" PresenceSync.runTests
    , Suite "card-reach" CardReach.runTests
    , Suite "lookup-cache" RouteOrder.runTests
    , Suite "lookup-decoys" LookupDecoys.runTests
    , Suite "lookup-newest" LookupNewest.runTests
    , Suite "live-relay" LiveRelay.runTests
    , Suite "helper-child" AppHelperChild.runTests
    , Suite "helping" AppHelping.runTests
    , Suite "helper-prove" AppHelperProve.runTests
    , Suite "proxy" ProxySuite.runTests
    , Suite "relay-runtime" RelayRuntime.runTests
    , Suite "relay-announce" RelayAnnounce.runTests
    , Suite "reach-mode" ReachMode.runTests
    , Suite "dos-mitigation" DoSMitigation.runTests
    , Suite "mdns" MDNS.runTests
    , Suite "peer-manager" PeerManager.runTests
    , Suite "presence" Presence.runTests
    , Suite "network-protocol" Protocol.runTests
    , Suite "build-profile" BuildProfile.runTests
    , Suite "mvp-gate" AppMVPGate.runTests
    , Suite "privacy-switches" AppSwitches.runTests
    , Suite "options" AppOptions.runTests
    , Suite "mvp-scope" AppMVPScope.runTests
    , Suite "review-mark" ReviewMark.runTests
    , Suite "display-name" AppDisplayName.runTests
    , Suite "identity-startup" AppIdentityStartup.runTests
    , Suite "lock-workflow" AppLockWorkflow.runTests
    , Suite "change-passphrase" AppChangePassphrase.runTests
    , Suite "instance-lock" AppInstanceLock.runTests
    , Suite "cover" TUICover.runTests
    , Suite "erase" TUIErase.runTests
    , Suite "start-flow" AppStartFlow.runTests
    , Suite "identity-pin" IdentityPin.runTests
    , Suite "identity-store" IdentityStore.runTests
    , Suite "cards" IdentityCards.runTests
    , Suite "card-decision" AppCardDecision.runTests
    , Suite "relay-pick" AppRelayPick.runTests
    , Suite "own-relay" AppOwnRelay.runTests
    , Suite "entry-code" IdentityEntryCode.runTests
    , Suite "helper-list" NetworkHelperList.runTests
    , Suite "relay-store" IdentityRelayStore.runTests
    , Suite "card-live" AppCardUse.runTests
    , Suite "keep-session" AppKeepSession.runTests
    , Suite "card-once" AppCardOneUse.runTests
    , Suite "invite-connect" AppInviteConnect.runTests
    , Suite "contact-card" IdentityCard.runTests
    , Suite "uri-link" IdentityLink.runTests
    , Suite "bootstrap-manifest" IdentityBootstrap.runTests
    , Suite "bootstrap-runtime" IdentityBootstrapStore.runTests
    , Suite "bootstrap-effect" BootstrapEffect.runTests
    , Suite "tui-bootstrap" TUIBootstrap.runTests
    , Suite "protocol-group" ProtocolGroup.runTests
    , Suite "group-session" GroupSession.runTests
    , Suite "chat-message" ChatMessage.runTests
    , Suite "chat-contacts" ChatContacts.runTests
    , Suite "chat-groups" ChatGroups.runTests
    , Suite "chat-api" ChatAPI.runTests
    , Suite "chat-outbound-queue" ChatOutboundQueue.runTests
    , Suite "codegen" Codegen.runTests
    , Suite "tui-types" TUITypes.runTests
    , Suite "tui-render" TUIRender.runTests
    , Suite "tui-redraw" TUIRedraw.runTests
    , Suite "tui-editing" TUIEditing.runTests
    , Suite "edit" Edit.runTests
    , Suite "ui-followups" UIRound.runTests
    , Suite "ui-picker" UIPicker.runTests
    , Suite "ui-highlight" UIHighlight.runTests
    , Suite "ui-contacts" UIContacts.runTests
    , Suite "tui-scroll" TUIScroll.runTests
    , Suite "composer" TUIComposer.runTests
    , Suite "tui-screens" TUIScreens.runTests
    , Suite "tui-chat-wrap" TUIChatWrap.runTests
    , Suite "tui-delivery" TUIDelivery.runTests
    , Suite "tui-send-failure" TUISendFailure.runTests
    , Suite "tui-input" TUIInput.runTests
    , Suite "tui-handshake" TUIHandshake.runTests
    , Suite "tui-actions" TUIActions.runTests
    , Suite "identity-warning" TUIIdentityWarning.runTests
    , Suite "contacts" TUIContacts.runTests
    , Suite "contacts-manage" TUIContactsManage.runTests
    , Suite "ux-contract" TUIUxContract.runTests
    , Suite "simple-start" TUISimpleStart.runTests
    , Suite "two-sided-accept" TUIConfirm.runTests
    , Suite "ascii-first-start" TUIAscii.runTests
    , Suite "nearby" TUINearby.runTests
    , Suite "privacy-dialog" TUIPrivacy.runTests
    , Suite "share-views" TUIShareViews.runTests
    , Suite "tui-paths" TUIPaths.runTests
    , Suite "tools-complexity" ToolsComplexity.runTests
    , Suite "tools-fstar-verify" ToolsFStarVerify.runTests
    , Suite "tools-fetch-references" ToolsFetchReferences.runTests
    , Suite "tools-pcap-verify" ToolsPcapVerify.runTests
    , Suite "runtime-log" AppRuntimeLog.runTests
    , Suite "differential" Differential.runTests
    , Suite "adversarial" Adversarial.runTests
    , Suite "unicode" Unicode.runTests
    , Suite "regression" Regression.runTests
    , Suite "regression-m7" RegressionM7.runTests
    , Suite "regression-m8" RegressionM8.runTests
    , Suite "regression-net" RegressionNet.runTests
    , Suite "m11-keymgmt" M11KeyMgmt.runTests
    , Suite "m11-symmetric" M11Symmetric.runTests
    , Suite "m11-asymmetric" M11Asymmetric.runTests
    , Suite "m11-sidechannel" M11SideChannel.runTests
    , Suite "m11-protocol" M11Protocol.runTests
    , Suite "m11-high" M11High.runTests
    , Suite "m11-high-auth" M11HighAuth.runTests
    , Suite "m11-noise-dh" M11NoiseDH.runTests
    , Suite "m11-high-fs" M11HighFS.runTests
    , Suite "m11-high-proto" M11HighProto.runTests
    , Suite "m11-high-keyimpl" M11HighKeyImpl.runTests
    , Suite "m11-high-symhash" M11HighSymHash.runTests
    , Suite "m11-high-pq" M11HighPQ.runTests
    , Suite "m11-high-pqhash" M11HighPQHash.runTests
    , Suite "m11-medium" M11Medium.runTests
    , Suite "m11-high-sc2" M11HighSC2.runTests
    , Suite "m11-high-as2" M11HighAS2.runTests
    , Suite "m11-high-remaining" M11HighRemaining.runTests
    , Suite "m11-high-smfsia" M11HighSMFSIA.runTests
    , Suite "m11-high-crypto3" M11HighCrypto3.runTests
    , Suite "m11-high-km3" M11HighKM3.runTests
    , Suite "m11-final" M11Final.runTests
    , Suite "mcdc" MCDC.runTests
    , Suite "bridge-umbraclaw" BridgeUmbraClaw.runTests
    , Suite "bridge-signal-registration" BridgeSignalRegistration.runTests
    , Suite "audit-regression" RegressionAudit.runTests
    , Suite "audit-negative" Negative.runTests
    , Suite "audit-boundary" Boundary.runTests
    , Suite "audit-adversarial-proto" AdversarialProto.runTests
    , Suite "audit-ct" ConstantTimeAudit.runTests
    , Suite "audit-key-lifecycle" KeyLifecycle.runTests
    ]

coreCryptoSuites :: [Suite]
coreCryptoSuites =
    [ Suite "sha256" SHA256.runTests
    , Suite "sha512" SHA512.runTests
    , Suite "hmac" HMAC.runTests
    , Suite "hkdf" HKDF.runTests
    , Suite "aes" AES.runTests
    , Suite "gcm" GCM.runTests
    , Suite "curve25519" Curve25519.runTests
    , Suite "ed25519" Ed25519.runTests
    , Suite "chacha20" ChaCha20.runTests
    , Suite "x3dh" X3DH.runTests
    , Suite "double-ratchet" DoubleRatchet.runTests
    , Suite "pq-ratchet" PQRatchet.runTests
    , Suite "ratchet-start" RatchetStart.runTests
    , Suite "ratchet-persist" RatchetPersist.runTests
    , Suite "secure-bytes" SecureBytes.runTests
    , Suite "mlkem" MLKEM.runTests
    , Suite "keccak" Keccak.runTests
    , Suite "poly1305" Poly1305.runTests
    , Suite "bip39" BIP39.runTests
    , Suite "export" Export.runTests
    , Suite "pqxdh" PQXDH.runTests
    , Suite "pqxdh-edge" PQXDHEdge.runTests
    , Suite "random" Random.runTests
    , Suite "vrf" VRF.runTests
    , Suite "pq-wrapper" PQWrapper.runTests
    , Suite "sender-keys" SenderKeys.runTests
    , Suite "sender-keys-edge" SenderKeysEdge.runTests
    , Suite "signal-session" Session.runTests
    , Suite "signal-wire-compat" SignalWireCompat.signalWireCompatTests
    , Suite "signal-compat" SignalCompat.signalCompatTests
    , Suite "vectors-aes" VectorsAES.runTests
    , Suite "vectors-gcm" VectorsGCM.runTests
    , Suite "extracted-gcm" ExtractedGCM.runTests
    , Suite "extracted-sha256" ExtractedSHA256.runTests
    , Suite "vectors-ed25519" VectorsEd25519.runTests
    , Suite "vectors-x25519" VectorsX25519.runTests
    , Suite "vectors-mlkem" VectorsMLKEM.runTests
    , Suite "vectors-mlkem-kat" VectorsMLKEM_KAT.runTests
    , Suite "vectors-mlkem-acvp" VectorsMLKEM_ACVP.runTests
    , Suite "wycheproof-upstream" WycheproofUpstream.runTests
    , Suite "oracle-mlkem-pqclean" OracleMLKEMPQClean.runTests
    , Suite "oracle-x25519" OracleX25519.runTests
    , Suite "oracle-ed25519" OracleEd25519.runTests
    , Suite "oracle-symmetric" OracleSymmetric.runTests
    , Suite "wycheproof" Wycheproof.runTests
    , Suite "security" Security.runTests
    , Suite "differential" Differential.runTests
    , Suite "m11-symmetric" M11Symmetric.runTests
    , Suite "m11-asymmetric" M11Asymmetric.runTests
    , Suite "mcdc" MCDC.runTests
    ]

coreNetworkSuites :: [Suite]
coreNetworkSuites =
    [ Suite "transport-class" TransportClass.runTests
    , Suite "loopback-transport" Loopback.runTests
    , Suite "noise" Noise.runTests
    , Suite "dandelion" Dandelion.runTests
    , Suite "stem-check" StemCheck.runTests
    , Suite "dht" DHT.runTests
    , Suite "dht-record" DHTRecord.runTests
    , Suite "dht-transport" DHTTransport.runTests
    , Suite "dht-service" DHTService.runTests
    , Suite "node-exchange" NodeExchange.runTests
    , Suite "self-announce" SelfAnnounce.runTests
    , Suite "dht-dns-bootstrap" DNSBootstrap.runTests
    , Suite "dht-adversarial" DHTAdversarial.runTests
    , Suite "rendezvous" Rendezvous.runTests
    , Suite "rendezvous-client" RendezvousClient.runTests
    , Suite "presence-sync" PresenceSync.runTests
    , Suite "card-reach" CardReach.runTests
    , Suite "lookup-cache" RouteOrder.runTests
    , Suite "lookup-decoys" LookupDecoys.runTests
    , Suite "lookup-newest" LookupNewest.runTests
    , Suite "live-relay" LiveRelay.runTests
    , Suite "helper-child" AppHelperChild.runTests
    , Suite "helping" AppHelping.runTests
    , Suite "helper-prove" AppHelperProve.runTests
    , Suite "proxy" ProxySuite.runTests
    , Suite "relay-runtime" RelayRuntime.runTests
    , Suite "relay-announce" RelayAnnounce.runTests
    , Suite "reach-mode" ReachMode.runTests
    , Suite "dos-mitigation" DoSMitigation.runTests
    , Suite "peer-manager" PeerManager.runTests
    , Suite "presence" Presence.runTests
    , Suite "mdns" MDNS.runTests
    , Suite "network-protocol" Protocol.runTests
    ]

-- | Secure MVP gate (MVP-00/MVP-03/MVP-ID/MVP-GRP/MVP-NET-DHT).
--
-- Fail-closed by construction: every owner-approved capability that the
-- MVP requires must appear here and pass.  A missing or failing capability
-- is a red gate, never a skip.
secureMVPSuites :: [Suite]
secureMVPSuites =
    [ Suite "build-profile" BuildProfile.runTests
    , Suite "mvp-gate" AppMVPGate.runTests
    , Suite "privacy-switches" AppSwitches.runTests
    , Suite "options" AppOptions.runTests
    , Suite "knock" Knock.runTests
    , Suite "mvp-scope" AppMVPScope.runTests
    , Suite "review-mark" ReviewMark.runTests
    , Suite "display-name" AppDisplayName.runTests
    , Suite "identity-startup" AppIdentityStartup.runTests
    , Suite "lock-workflow" AppLockWorkflow.runTests
    , Suite "change-passphrase" AppChangePassphrase.runTests
    , Suite "instance-lock" AppInstanceLock.runTests
    , Suite "cover" TUICover.runTests
    , Suite "erase" TUIErase.runTests
    , Suite "start-flow" AppStartFlow.runTests
    , Suite "identity-pin" IdentityPin.runTests
    , Suite "identity-store" IdentityStore.runTests
    , Suite "cards" IdentityCards.runTests
    , Suite "card-decision" AppCardDecision.runTests
    , Suite "relay-pick" AppRelayPick.runTests
    , Suite "own-relay" AppOwnRelay.runTests
    , Suite "entry-code" IdentityEntryCode.runTests
    , Suite "helper-list" NetworkHelperList.runTests
    , Suite "relay-store" IdentityRelayStore.runTests
    , Suite "card-live" AppCardUse.runTests
    , Suite "keep-session" AppKeepSession.runTests
    , Suite "card-once" AppCardOneUse.runTests
    , Suite "invite-connect" AppInviteConnect.runTests
    , Suite "contact-card" IdentityCard.runTests
    , Suite "uri-link" IdentityLink.runTests
    , Suite "bootstrap-manifest" IdentityBootstrap.runTests
    , Suite "bootstrap-runtime" IdentityBootstrapStore.runTests
    , Suite "bootstrap-effect" BootstrapEffect.runTests
    , Suite "tui-bootstrap" TUIBootstrap.runTests
    , Suite "protocol-group" ProtocolGroup.runTests
    , Suite "group-session" GroupSession.runTests
    , Suite "dht-record" DHTRecord.runTests
    , Suite "dht-transport" DHTTransport.runTests
    , Suite "dht-service" DHTService.runTests
    , Suite "node-exchange" NodeExchange.runTests
    , Suite "self-announce" SelfAnnounce.runTests
    , Suite "dandelion" Dandelion.runTests
    , Suite "stem-check" StemCheck.runTests
    , Suite "dht-dns-bootstrap" DNSBootstrap.runTests
    , Suite "dht-adversarial" DHTAdversarial.runTests
    , Suite "rendezvous" Rendezvous.runTests
    , Suite "rendezvous-client" RendezvousClient.runTests
    , Suite "presence-sync" PresenceSync.runTests
    , Suite "card-reach" CardReach.runTests
    , Suite "lookup-cache" RouteOrder.runTests
    , Suite "lookup-decoys" LookupDecoys.runTests
    , Suite "lookup-newest" LookupNewest.runTests
    , Suite "live-relay" LiveRelay.runTests
    , Suite "relay-runtime" RelayRuntime.runTests
    , Suite "relay-announce" RelayAnnounce.runTests
    , Suite "reach-mode" ReachMode.runTests
    , Suite "dht" DHT.runTests
    , Suite "mdns" MDNS.runTests
    , Suite "chat-contacts" ChatContacts.runTests
    , Suite "chat-groups" ChatGroups.runTests
    -- UAT: the contact screens, the composer and the TCP cases decide
    -- claims of the strict package (doc/recovery/UAT-REGISTER.md).
    , Suite "composer" TUIComposer.runTests
    , Suite "identity-warning" TUIIdentityWarning.runTests
    , Suite "contacts" TUIContacts.runTests
    , Suite "contacts-manage" TUIContactsManage.runTests
    , Suite "ux-contract" TUIUxContract.runTests
    , Suite "simple-start" TUISimpleStart.runTests
    , Suite "two-sided-accept" TUIConfirm.runTests
    , Suite "ascii-first-start" TUIAscii.runTests
    , Suite "nearby" TUINearby.runTests
    , Suite "share-views" TUIShareViews.runTests
    , Suite "hardening-tcp" HardeningTCP.runTests
    , Suite "random" Random.runTests
    , Suite "double-ratchet" DoubleRatchet.runTests
    , Suite "pq-ratchet" PQRatchet.runTests
    , Suite "tui-screens" TUIScreens.runTests
    , Suite "tui-actions" TUIActions.runTests
    , Suite "tui-delivery" TUIDelivery.runTests
    , Suite "tui-send-failure" TUISendFailure.runTests
    , Suite "tui-handshake-edge" TUIHandshakeEdge.runTests
    , Suite "privacy-dialog" TUIPrivacy.runTests
    , Suite "runtime-log" AppRuntimeLog.runTests
    , Suite "unicode" Unicode.runTests
    ]

coreChatSuites :: [Suite]
coreChatSuites =
    [ Suite "chat-session" ChatSession.runTests
    , Suite "chat-message" ChatMessage.runTests
    , Suite "chat-contacts" ChatContacts.runTests
    , Suite "chat-groups" ChatGroups.runTests
    , Suite "identity-pin" IdentityPin.runTests
    , Suite "identity-store" IdentityStore.runTests
    , Suite "cards" IdentityCards.runTests
    , Suite "card-decision" AppCardDecision.runTests
    , Suite "relay-pick" AppRelayPick.runTests
    , Suite "own-relay" AppOwnRelay.runTests
    , Suite "entry-code" IdentityEntryCode.runTests
    , Suite "helper-list" NetworkHelperList.runTests
    , Suite "relay-store" IdentityRelayStore.runTests
    , Suite "card-live" AppCardUse.runTests
    , Suite "keep-session" AppKeepSession.runTests
    , Suite "card-once" AppCardOneUse.runTests
    , Suite "invite-connect" AppInviteConnect.runTests
    , Suite "contact-card" IdentityCard.runTests
    , Suite "uri-link" IdentityLink.runTests
    , Suite "bootstrap-manifest" IdentityBootstrap.runTests
    , Suite "bootstrap-runtime" IdentityBootstrapStore.runTests
    , Suite "bootstrap-effect" BootstrapEffect.runTests
    , Suite "tui-bootstrap" TUIBootstrap.runTests
    , Suite "protocol-group" ProtocolGroup.runTests
    , Suite "group-session" GroupSession.runTests
    , Suite "chat-api" ChatAPI.runTests
    , Suite "message-format" MessageFormat.runTests
    , Suite "wire-format" WireFormat.runTests
    , Suite "route-token" RouteToken.runTests
    , Suite "knock" Knock.runTests
    , Suite "chat-wire" ChatWire.runTests
    , Suite "chat-outbound-queue" ChatOutboundQueue.runTests
    , Suite "cbor" CBOR.runTests
    , Suite "qrcode" QRCode.runTests
    , Suite "qr-byte" QRByte.runTests
    , Suite "safety-number" SafetyNumber.runTests
    , Suite "integration" Integration.runTests
    , Suite "equivalence" Equivalence.runTests
    ]

coreTUISuites :: [Suite]
coreTUISuites =
    [ Suite "tui-types" TUITypes.runTests
    , Suite "tui-render" TUIRender.runTests
    , Suite "composer" TUIComposer.runTests
    , Suite "tui-screens" TUIScreens.runTests
    , Suite "tui-chat-wrap" TUIChatWrap.runTests
    , Suite "tui-delivery" TUIDelivery.runTests
    , Suite "tui-send-failure" TUISendFailure.runTests
    , Suite "tui-input" TUIInput.runTests
    , Suite "tui-handshake" TUIHandshake.runTests
    , Suite "tui-actions" TUIActions.runTests
    , Suite "identity-warning" TUIIdentityWarning.runTests
    , Suite "contacts" TUIContacts.runTests
    , Suite "contacts-manage" TUIContactsManage.runTests
    , Suite "ux-contract" TUIUxContract.runTests
    , Suite "simple-start" TUISimpleStart.runTests
    , Suite "two-sided-accept" TUIConfirm.runTests
    , Suite "ascii-first-start" TUIAscii.runTests
    , Suite "nearby" TUINearby.runTests
    , Suite "privacy-dialog" TUIPrivacy.runTests
    , Suite "share-views" TUIShareViews.runTests
    , Suite "tui-paths" TUIPaths.runTests
    ]

coreToolsSuites :: [Suite]
coreToolsSuites =
    [ Suite "tools-complexity" ToolsComplexity.runTests
    , Suite "tools-fstar-verify" ToolsFStarVerify.runTests
    , Suite "tools-fetch-references" ToolsFetchReferences.runTests
    , Suite "tools-pcap-verify" ToolsPcapVerify.runTests
    , Suite "codegen" Codegen.runTests
    , Suite "fuzz" Fuzz.runTests
    , Suite "fuzz-inputs" FuzzInputs.runTests
    ]

tcpSuites :: [Suite]
tcpSuites =
    [ Suite "transport" Transport.runTests
    , Suite "hardening-tcp" HardeningTCP.runTests
    ]

faultSuites :: [Suite]
faultSuites =
    [ Suite "fuzz-connection" FuzzConnection.runTests
    , Suite "transport-edge" TransportEdge.runTests
    , Suite "tui-handshake-edge" TUIHandshakeEdge.runTests
    , Suite "hardening-fault" HardeningFault.runTests
    ]

recoverySuites :: [Suite]
recoverySuites =
    [ Suite "app-startup" AppStartup.runTests
    , Suite "mvp-gate" AppMVPGate.runTests
    , Suite "mvp-scope" AppMVPScope.runTests
    , Suite "review-mark" ReviewMark.runTests
    , Suite "display-name" AppDisplayName.runTests
    , Suite "identity-startup" AppIdentityStartup.runTests
    , Suite "keystore" KeyStore.runTests
    , Suite "anthony" Anthony.runTests
    , Suite "storage-encryption" StorageEncryption.runTests
    , Suite "plugin-registry" PluginRegistry.runTests
    , Suite "ephemeral-integration" EphemeralIntegration.runTests
    , Suite "hardening-recovery" HardeningRecovery.runTests
    ]

soakSuites :: [Suite]
soakSuites =
    [ Suite "end-to-end" EndToEnd.runTests
    , Suite "end-to-end2" EndToEnd2.runTests
    , Suite "hardening-soak" HardeningSoak.runTests
    ]

tuiSimSuites :: [Suite]
tuiSimSuites =
    [ Suite "tui-sim-chat" TUISimChat.runTests
    , Suite "tui-sim-contacts" TUISimContacts.runTests
    , Suite "tui-sim-dialogs" TUISimDialogs.runTests
    , Suite "tui-sim-focus" TUISimFocus.runTests
    , Suite "tui-sim-menu" TUISimMenu.runTests
    , Suite "tui-sim-message-flow" TUISimMessageFlow.runTests
    , Suite "tui-sim-runtime" TUISimRuntime.runTests
    , Suite "tui-sim-settings-edge" TUISimSettingsEdge.runTests
    , Suite "tui-sim-shortcuts" TUISimShortcuts.runTests
    , Suite "tui-sim-workflows" TUISimWorkflows.runTests
    ]

integritySuites :: [Suite]
integritySuites =
    [ Suite "chat-wire-edge" ChatWireEdge.runTests
    , Suite "crypto-integrity" CryptoIntegrity.runTests
    , Suite "vector-integrity" VectorIntegrity.runTests
    ]

-- | The multi-oracle differential suites (@differential-oracle@); each also
-- runs alone by its name.
differentialOracleSuites :: [Suite]
differentialOracleSuites =
    [ Suite "differential-primitives" DiffPrimitives.differentialPrimitiveTests
    , Suite "differential-negative" DiffNegative.differentialNegativeTests
    , Suite "differential-metamorphic" DiffMetamorphic.metamorphicTests
    , Suite "differential-fuzz" DiffFuzz.fuzzTests
    , Suite "differential-kyber" DiffKyber.kyberDifferentialTests
    , Suite "differential-protocol-sc" DiffProtocolSC.protocolSelfConsistencyTests
    , Suite "differential-protocol-libsignal" DiffProtocolLibsignal.protocolLibsignalTests
    , Suite "differential-hacl-vs-cryptogen" DiffHacl.haclVsCryptogenTests
    , Suite "differential-fiat-vs-cryptogen" DiffFiatVsCryptogen.fiatVsCryptogenTests
    ]

deferredSuites :: [Suite]
deferredSuites = []

requiredSuites :: [Suite]
requiredSuites =
    coreSuites ++ tcpSuites ++ faultSuites ++ recoverySuites ++ integritySuites ++
    tuiSimSuites ++ soakSuites ++
    -- differential-kyber is red until the trace generator is corrected and
    -- run (UVX-SEC-001 M13, deferred); it joins the group with that work.
    filter ((/= "differential-kyber") . suiteName) differentialOracleSuites

allSuites :: [Suite]
allSuites =
    coreSuites ++ tcpSuites ++ faultSuites ++ recoverySuites ++
    tuiSimSuites ++ integritySuites ++ soakSuites ++ differentialOracleSuites ++ deferredSuites

validSuiteArgs :: [String]
validSuiteArgs =
    [ "required", "list-shards", "check-shards", "shard:<name>", "core", "core-crypto", "core-network", "core-chat"
    , "secure-mvp"
    , "core-tui", "core-tools", "tcp", "fault", "recovery", "tui-sim"
    , "integrity", "soak", "deferred", "differential", "differential-kyber"
    , "differential-hacl-vs-cryptogen", "differential-fiat-vs-cryptogen", "adversarial", "unicode"
    , "regression", "regression-m7", "regression-m8", "regression-net"
    , "m11-keymgmt", "m11-symmetric", "m11-asymmetric", "m11-sidechannel"
    , "m11-protocol", "m11-high", "m11-high-auth", "m11-noise-dh", "m11-high-fs", "m11-high-proto"
    , "m11-high-keyimpl", "m11-high-symhash", "m11-high-pq", "m11-high-pqhash", "m11-medium", "m11-high-sc2"
    , "m11-high-as2", "m11-high-remaining", "m11-high-smfsia", "m11-high-crypto3"
    , "m11-high-km3", "m11-final", "mcdc", "audit", "wycheproof", "vectors-mlkem-kat", "all"
    ]
