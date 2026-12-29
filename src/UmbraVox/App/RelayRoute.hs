-- SPDX-License-Identifier: Apache-2.0
-- | Which helpers carry a join (doc/recovery/TWO-RELAYS.md).  Every join goes
-- through two: one of ours, then the contact's.  When ours do not answer,
-- another known relay is drawn as the first.  One alone only where the contact's
-- relay is one of ours (or we have none), or a name a proxy forbids to look up.
-- A refusal by a relay of ours never leads to fewer helpers.
module UmbraVox.App.RelayRoute
    ( RouteEnv(..)
    , routeEnv
    , Plan(..)
    , planFor
    , JoinOps(..)
    , Miss(..)
    , Retry(..)
    , runPlan
    , lastResort
    , otherRelays
    , failureText
    , oneFailureText
    , tooLong
    , noAnswer
    , withReason
    ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef (readIORef)
import Data.List (find, intercalate, isInfixOf, nubBy)
import Data.Maybe (fromMaybe, listToMaybe)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.HelperProcess (helperKeys, storedHelperKeys)
import UmbraVox.App.RelayPick
    (KnownRelay(..), RelaySource(..), RelayState(..), emptyRelayState, relayNetwork)
import UmbraVox.App.Relays (pairRelays, publicAddressOf)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Identity.Store (identityStoreRelays)
import UmbraVox.Network.BootstrapPeers (systemResolver)
import UmbraVox.Network.LiveRelay.Client (RelayError(..))
import UmbraVox.Network.LiveRelay.Protocol (RefuseReason(..), RelayEntry(..))
import UmbraVox.Network.LiveRelay.TwoRelay (TwoRelayError(..), numericAddress, sameRelay)
import UmbraVox.Network.ProxyState (proxyInUse)
import UmbraVox.Network.TransportClass
    (AnyTransport(..), HelperRoute(..), OneWhy(..), TransportHandle(..), anyClose, anyInfo, anyLocalAddress
    , anyPeerAddress, anyRecv, anySend, anyShutdown)

data RouteEnv = RouteEnv
    { rvMine   :: [RelayEntry]  -- ^ our own helpers, preferred first
    , rvProxy  :: Bool
    , rvLookup :: String -> IO (Maybe String)  -- ^ a public address of a name
    , rvKnown  :: [RelayEntry]  -- ^ every relay we have an address for
    , rvOther  :: [RelayEntry] -> RelayEntry -> IO (Maybe RelayEntry)
      -- ^ a relay to stand first before the second, none of @targets@
    }

routeEnv :: AppConfig -> IO RouteEnv
routeEnv cfg = do
    mine <- pairRelays cfg
    proxied <- proxyInUse
    store <- readIORef (cfgIdentityStore cfg)
    st <- maybe (pure emptyRelayState) identityStoreRelays store
    helpers <- maybe helperKeys storedHelperKeys store
    configured <- readIORef (cfgRelayEntries cfg)
    let other targets = pickOne . otherRelays st (helpers ++ map reKey (mine ++ targets))
    pure (RouteEnv mine proxied (publicAddressOf systemResolver cfg)
        (configured ++ mine ++ map knownEntry (rsKnown st)) other)

knownEntry :: KnownRelay -> RelayEntry
knownEntry k = RelayEntry (krHost k) (fromIntegral (krPort k)) (krKey k)

-- | Relays that may stand first for this one dial: key proved where it is,
-- not forbidden, never named by a contact, and in another network than the
-- second.  Nothing is stored for having been used here.
otherRelays :: RelayState -> [ByteString] -> RelayEntry -> [RelayEntry]
otherRelays st excluded second = [ knownEntry k | k <- rsKnown st, fits k ]
  where
    fits k = and
        [ krProved k, krKey k `notElem` (excluded ++ rsForbidden st), FromContact `notElem` krSources k
        , not (isName (knownEntry k)), net (krHost k) /= net (reHost second) ]
    net = relayNetwork (const Nothing)

pickOne :: [a] -> IO (Maybe a)
pickOne [] = pure Nothing
pickOne xs = do
    bytes <- randomBytes 4
    let n = BS.foldl' (\total b -> total * 256 + fromIntegral b) (0 :: Int) bytes
    pure (listToMaybe (drop (n `mod` length xs) xs))

data Plan
    = PlanOne OneWhy RelayEntry
    | PlanTwo [RelayEntry] RelayEntry  -- ^ our first helpers (up to two), and the contact's by number
    deriving stock (Eq, Show)

-- | The route to @target@; @targets@ are all the contact's helpers.  No first
-- relay of our own leaves the list empty, for 'lastResort'.
planFor :: RouteEnv -> [RelayEntry] -> RelayEntry -> IO (Either String Plan)
planFor env targets target
    | not (null (firstsFor env target)) = numbered env target
    | null (rvMine env) && length (nubBy sameRelay targets) > 1 = pure (Left noOwnHelper)
    | otherwise = numbered env (fromMaybe target (find ((== reKey target) . reKey) (rvMine env)))

firstsFor :: RouteEnv -> RelayEntry -> [RelayEntry]
firstsFor env target = take 2 (filter (not . sameRelay target) (rvMine env))

isName :: RelayEntry -> Bool
isName e = null (numericAddress (reHost e))

lookedUp :: RouteEnv -> RelayEntry -> IO (Either String RelayEntry)
lookedUp env target = maybe (Left notFound) (\a -> Right target { reHost = a }) <$> rvLookup env (reHost target)

-- | The contact's helper needs a number for EXTEND.  Behind a proxy nothing
-- is looked up: a number we already have for the same key, or one helper.
numbered :: RouteEnv -> RelayEntry -> IO (Either String Plan)
numbered env target
    | not (isName target) = pure (Right (two target))
    | not (rvProxy env) = fmap two <$> lookedUp env target
    | otherwise = pure . Right $ case find sameNumbered (rvKnown env) of
        Just k -> two target { reHost = reHost k, rePort = rePort k }
        Nothing -> PlanOne NameBehindProxy target
  where
    sameNumbered k = reKey k == reKey target && not (isName k)
    two t = PlanTwo (firstsFor env t) t

data JoinOps = JoinOps
    { opOne :: RelayEntry -> IO (Either RelayError AnyTransport)
    , opTwo :: RelayEntry -> RelayEntry -> IO (Either TwoRelayError AnyTransport)
    }

-- | A plan that did not join: what to log, and what may still be tried.
data Miss = Miss String (Maybe Retry)

-- | The second relay to try again, and why it may be dialled alone, if it may.
data Retry = Retry RelayEntry (Maybe OneWhy)

-- | Dial the plan with our own helpers.  The second of them is tried once, and
-- only when the first one failed or could not reach the contact's.
runPlan :: [RelayEntry] -> JoinOps -> Plan -> IO (Either Miss AnyTransport)
runPlan mine ops = \case
    PlanOne why relay ->
        either (\e -> Left (Miss (oneFailureText e) Nothing)) (Right . routed (ViaOneHelper why))
            <$> opOne ops relay
    PlanTwo firsts target -> viaFirsts mine ops target [] firsts

viaFirsts :: [RelayEntry] -> JoinOps -> RelayEntry -> [TwoRelayError] -> [RelayEntry]
          -> IO (Either Miss AnyTransport)
viaFirsts mine _ target failed [] =
    pure (Left (Miss (said failed) (Just (Retry target (aloneWhy mine target failed)))))
viaFirsts mine ops target failed (first : rest) = opTwo ops first target >>= \case
    Right t -> pure (Right (routed ViaTwoHelpers t))
    Left why
        | mayTryOther why -> viaFirsts mine ops target (why : failed) rest
        | otherwise -> pure (Left (Miss (said (why : failed)) Nothing))

-- | Newest first in, oldest first out.
said :: [TwoRelayError] -> String
said = intercalate "; " . reverse . map failureText

-- | Alone only to a relay of ours (or when we have none), and after failures
-- of our own only when each did not answer or was full: a refusal of another
-- kind must not cost the second helper.
aloneWhy :: [RelayEntry] -> RelayEntry -> [TwoRelayError] -> Maybe OneWhy
aloneWhy mine target failed
    | null failed = if null mine || ours then Just OnlyHelper else Nothing
    | ours && all downOrFull failed = Just OtherDown
    | otherwise = Nothing
  where
    ours = any ((== reKey target) . reKey) mine

downOrFull :: TwoRelayError -> Bool
downOrFull = \case
    TwoFirst (RelayUnreachable _) -> True
    TwoFirst (RelayRefusedWith RefuseQuota) -> True
    _ -> False

mayTryOther :: TwoRelayError -> Bool
mayTryOther = \case
    TwoFirst _ -> True
    TwoNoCircuit -> True
    _ -> False

-- | After every plan failed: another known relay as the first, and only when
-- there is none or it fails, the contact's alone where that is allowed.
lastResort :: RouteEnv -> JoinOps -> [RelayEntry] -> Retry -> IO (Either String AnyTransport)
lastResort env ops targets (Retry target may) = rvOther env targets target >>= \case
    Nothing -> alone
    Just other -> opTwo ops other target >>= \case
        Right t -> pure (Right (routed ViaTwoHelpers t))
        Left (TwoSecond e) -> pure (Left (oneFailureText e))
        Left _
            | null (rvMine env) -> pure (Left "")
            | otherwise -> alone
  where
    alone = case may of
        Nothing -> pure (Left "")
        Just why -> either (Left . oneFailureText) (Right . routed (ViaOneHelper why)) <$> opOne ops target

yourUpdate, theirUpdate, yourFull, yourSilent, noPath, notOnline, theirFull, theirSilent :: String
yourUpdate = "Update needed: your helper"
theirUpdate = "Update needed: contact's helper"
yourFull = "Your helper is full"
yourSilent = "Your helper does not answer"
noPath = "Your helper cannot reach the other"
notOnline = "Contact not online at that helper"
theirFull = "Contact's helper is full"
theirSilent = "Contact's helper does not answer"

tooLong, noAnswer, noOwnHelper, notFound, badAddress, sameBoth :: String
tooLong = "The helpers took too long"
noAnswer = "No answer through the helper"
noOwnHelper = "No helper of your own is known yet"
notFound = "Contact's helper address not found"
badAddress = "Contact's helper address unusable"
sameBoth = "Both helpers are the same one"

failureText :: TwoRelayError -> String
failureText = \case
    TwoSameRelay -> sameBoth
    TwoBadRequest -> badAddress
    TwoFirst (RelayRefusedWith RefuseVersion) -> yourUpdate
    TwoFirst (RelayRefusedWith RefuseQuota) -> yourFull
    TwoFirst _ -> yourSilent
    TwoNoCircuit -> noPath
    TwoSecond e -> oneFailureText e
    TwoTimedOut -> tooLong

-- | A failure of the contact's helper.
oneFailureText :: RelayError -> String
oneFailureText = \case
    RelayRefusedWith RefuseUnavailable -> notOnline
    RelayRefusedWith RefuseVersion -> theirUpdate
    RelayRefusedWith RefuseQuota -> theirFull
    _ -> theirSilent

-- | A dial's status line: the helper's part in it first, short enough to be
-- seen whole at 80 columns beside the settings.
withReason :: String -> String -> String
withReason why status = maybe status (\reason -> reason ++ ". " ++ status) (find (`isInfixOf` why) order)
  where
    order =
        [ yourUpdate, theirUpdate, notOnline, theirFull, yourFull, yourSilent, theirSilent, noPath, tooLong
        , noAnswer, noOwnHelper, notFound, badAddress, sameBoth ]

-- | A circuit that says how it was joined.
data Routed = Routed HelperRoute AnyTransport

routed :: HelperRoute -> AnyTransport -> AnyTransport
routed route = AnyTransport . Routed route

instance TransportHandle Routed where
    thSend (Routed _ t) = anySend t
    thRecv (Routed _ t) = anyRecv t
    thClose (Routed _ t) = anyClose t
    thShutdown (Routed _ t) = anyShutdown t
    thInfo (Routed _ t) = anyInfo t
    thPeerAddress (Routed _ t) = anyPeerAddress t
    thLocalAddress (Routed _ t) = anyLocalAddress t
    thHelperRoute (Routed route _) = Just route
