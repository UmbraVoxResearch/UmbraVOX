-- SPDX-License-Identifier: Apache-2.0
-- | What kind of address a contact card names (owner decision 2026-12-22,
-- as D22-19 for bootstrap lists): a local one is shown marked and unticked
-- and is used only when the user ticks it; an unspecified, multicast or
-- loopback one is refused.  Host names are judged as names, without a
-- lookup; what they resolve to is checked when they are dialled
-- ('publicDialHost').
module UmbraVox.Identity.CardAddress
    ( HostClass(..)
    , classifyHost
    , refusedCardHost
    , publicDialHost
    , guardedCardHost
    , recordRelayRoutes
    , privateTargets
    ) where

import Control.Exception (IOException, try)
import Data.List (find, nub)
import Data.Maybe (catMaybes, listToMaybe, mapMaybe)
import qualified Network.Socket as NS

import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)
import UmbraVox.Network.ProxyState (passedToProxy)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))

data HostClass
    = HostRefused   -- ^ unspecified, multicast, reserved or malformed numeric
    | HostLoopback
    | HostLocal     -- ^ private, unique-local, link-local, shared, @.local@
    | HostPublic
    | HostName
    deriving stock (Eq, Show)

classifyHost :: String -> HostClass
classifyHost raw = case classifyRaw raw of
    RawRefused -> HostRefused
    RawLoopback -> HostLoopback
    RawLinkLocal -> HostLocal  -- a card's local address may be ticked
    RawLocal -> HostLocal
    RawPublic -> HostPublic
    RawName -> HostName

loopbackAllowed :: IO Bool
loopbackAllowed = (== Just True) . optAllowLoopback <$> currentOptions

-- | A host no card may carry.
refusedCardHost :: String -> IO Bool
refusedCardHost host = case classifyHost host of
    HostRefused -> pure True
    HostLoopback -> not <$> loopbackAllowed
    _ -> pure False

-- | The numeric address to dial for a host name from a card: one it
-- resolves to that is public (loopback where allowed).  A name must not
-- reach a local address the user never ticked.
publicDialHost :: String -> IO (Maybe String)
publicDialHost name = passedToProxy name >>= maybe (publicLookedUp name) pure

publicLookedUp :: String -> IO (Maybe String)
publicLookedUp name = do
    allow <- loopbackAllowed
    found <- try (NS.getAddrInfo (Just hints) (Just name) Nothing)
    numeric <- case found of
        Left (_ :: IOException) -> pure []
        Right infos -> catMaybes <$> mapM numericHost infos
    let fine h = case classifyHost h of
            HostPublic -> True
            HostLoopback -> allow
            _ -> False
    pure (listToMaybe (filter fine numeric))
  where
    hints = NS.defaultHints { NS.addrSocketType = NS.Stream }
    numericHost info = fst <$> NS.getNameInfo [NS.NI_NUMERICHOST] True False (NS.addrAddress info)

-- | What to dial for a card's host.  @guard@ throws when nothing may be
-- dialled now; it runs before anything else, so no name is looked up then.
guardedCardHost :: IO () -> (String -> IO (Maybe String)) -> String -> IO String
guardedCardHost guard resolve h = do
    guard
    refused <- refusedCardHost h
    if refused then nothing "is not an address to dial"
    else if classifyHost h /= HostName then pure h
    else resolve h >>= maybe (nothing "has no public address") pure
  where
    nothing why = ioError (userError (h ++ " " ++ why))

-- | The relays of a card request.  One the user configured (host, port and
-- key) is used as it is.  Any other was named by the card owner's record:
-- it is used only while @open@ allows a dial, never at a local or refused
-- host, and a name only at the public address it resolves to.
recordRelayRoutes :: IO Bool -> (String -> IO (Maybe String)) -> [RelayEntry] -> [RelayEntry] -> IO [RelayEntry]
recordRelayRoutes open resolve configured = fmap catMaybes . mapM route
  where
    route relay
        | relay `elem` configured = pure (Just relay)
        | otherwise = open >>= \allowed -> if allowed then named relay else pure Nothing
    named relay = do
        let h = reHost relay
        refused <- refusedCardHost h
        case classifyHost h of
            _ | refused -> pure Nothing
            HostLocal -> pure Nothing
            HostName -> fmap (\n -> relay { reHost = n }) <$> resolve h
            _ -> pure (Just relay)

-- | Relay-only: the helpers of @theirs@ that may stand at the far end of a
-- join, given our own entries @mine@.  Ours replaces theirs for the same key,
-- so a host somebody else gave for it is never dialled.  Nothing is looked up:
-- a name stays only behind a proxy.
privateTargets :: Bool -> [RelayEntry] -> [RelayEntry] -> [RelayEntry]
privateTargets proxied mine = nub . mapMaybe target
  where
    target r = case find ((== reKey r) . reKey) mine of
        Just own -> Just own
        Nothing
            | classifyHost (reHost r) == HostPublic -> Just r
            | classifyHost (reHost r) == HostName && proxied -> Just r
            | otherwise -> Nothing
