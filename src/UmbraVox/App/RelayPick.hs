-- SPDX-License-Identifier: Apache-2.0
-- | Which relay is this user's own: the relays known, where each was heard
-- of, and the rules for drawing one.  Pure: time and random values are
-- arguments, and nothing is stored or dialled here.
--
-- A relay the user entered is the user's choice and nothing is drawn.
-- Otherwise one is drawn among the relays of entry codes, other relays and
-- the DHT, one candidate per network.  A relay named only by a contact or a
-- link is taken provisionally while there is no other.  A drawn relay that
-- never answered soon gives way to the next one of an entry code.
--
-- Beside the drawn relay a standby from another network is kept, never one
-- that only a contact or a link named.  It serves while the drawn one fails, and
-- takes its place when that has lasted for hours.
--
-- Times are POSIX seconds.
module UmbraVox.App.RelayPick
    ( -- * What is known
      RelaySource(..)
    , KnownRelay(..)
    , DrawnRelay(..)
    , Failing(..)
    , Run(..)
    , Watch(..)
    , noWatch
    , Address
    , HeldCode(..)
    , RelayState(..)
    , emptyRelayState
    , Heard(..)
      -- * Bounds
    , maxKnownRelays
    , maxEnteredRelays
    , maxForbiddenRelays
    , maxHeldCodes
    , maxRelaysPerSource
    , maxRelaysPerNetwork
    , maxPastDraws
    , relayStaleAfter
    , relayAwayLimit
    , relayAwayDays
    , relayLifeShortest
    , relayLifeLongest
    , maxUnansweredDraws
    , maxTellerRelays
    , maxNewPerAnswer
    , maxRelayClaims
    , standbyAfter
    , returnAfter
    , bothAwayAfter
    , takeoverAfter
    , preferredAge
    , relayStateValid
      -- * Changes
    , hearRelay
    , hearNewerCode
    , hearAnswer
    , dropStale
    , claimProved
    , forbidRelay
    , removeRelay
    , holdCode
    , relayReached
    , relayFailed
      -- * Drawing
    , RelayNet(..)
    , relayNetwork
    , Env(..)
    , Dice(..)
    , Choice(..)
    , DrawReason(..)
    , Decision(..)
    , candidates
    , provisionalCandidates
    , drawAllowed
    , unansweredDue
    , pairKeys
    , servingKeys
    , decide
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (find, maximumBy, nub, nubBy, sort, sortOn, (\\))
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down(..), comparing)
import Data.Word (Word16, Word64)

import UmbraVox.Identity.Bootstrap (classifyHost)
import UmbraVox.Identity.HostClass (parseIPv4, parseIPv6)

-- | Where a relay was heard of, the most trusted first.
data RelaySource
    = FromUser        -- ^ entered by the user
    | FromEntryCode
    | FromRelay       -- ^ told by a relay
    | FromDHT
    | FromContact     -- ^ named by a contact or a link
    deriving stock (Eq, Ord, Show, Enum, Bounded)

data KnownRelay = KnownRelay
    { krHost     :: !String
    , krPort     :: !Word16
    , krKey      :: !ByteString     -- ^ 32 bytes; what identifies the relay
    , krAnnounce :: !ByteString     -- ^ 32 bytes, zeros if unknown
    , krSources  :: ![RelaySource]  -- ^ not empty, ascending
    , krFirst    :: !Word64
    , krLast     :: !Word64         -- ^ last heard of or reached
    , krTeller   :: !ByteString     -- ^ the relay that first named it, zeros if none did
    , krProved   :: !Bool           -- ^ its key was proved at this address
    , krClaims   :: ![Address]      -- ^ other addresses claimed, newest first
    } deriving stock (Eq, Show)

data DrawnRelay = DrawnRelay
    { drKey     :: !ByteString
    , drDrawn   :: !Word64
    , drUntil   :: !Word64
    , drFailing :: !(Maybe Failing) -- ^ set while every try has failed
    } deriving stock (Eq, Show)

-- | The tries that failed since the last one that succeeded.
data Failing = Failing
    { flSince   :: !Word64  -- ^ the first one
    , flDays    :: !Int     -- ^ days with a failed try, 1 to 255
    , flLastDay :: !Word64  -- ^ the last such day, counted from 1970
    } deriving stock (Eq, Show)

-- | A host and a port.
type Address = (String, Word16)

-- | Failed tries without a long gap: a gap (no network, asleep, closed)
-- starts anew.
data Run = Run
    { rnSince :: !Word64
    , rnLast  :: !Word64
    , rnDays  :: !Int  -- ^ of the standby: days with a failed try since it last answered
    } deriving stock (Eq, Show)

-- | How the pair does.
data Watch = Watch
    { waOwn   :: !(Maybe Run)     -- ^ the drawn relay's tries fail
    , waSpare :: !(Maybe Run)     -- ^ the standby's
    , waAway  :: !Bool            -- ^ the standby serves
    , waBack  :: !(Maybe Word64)  -- ^ while away: the drawn one answers again since
    } deriving stock (Eq, Show)

noWatch :: Watch
noWatch = Watch Nothing Nothing False Nothing

-- | An entry code taken before: what tells an older one from a newer one.
data HeldCode = HeldCode
    { hcSigner   :: !ByteString
    , hcSequence :: !Word64
    , hcExpires  :: !Word64
    } deriving stock (Eq, Show)

data RelayState = RelayState
    { rsKnown        :: ![KnownRelay]
    , rsDrawn        :: !(Maybe DrawnRelay)
    , rsDraws        :: ![Word64]       -- ^ counted draws, newest first
    , rsForbidden    :: ![ByteString]   -- ^ relay keys, newest first
    , rsFirstSources :: ![RelaySource]  -- ^ sources known at the first draw
    , rsFirstSigners :: ![ByteString]   -- ^ entry code signers at the first draw
    , rsRedrawn      :: !Bool           -- ^ drawn again for further sources
    , rsCodes        :: ![HeldCode]     -- ^ newest first
    , rsStandby      :: !(Maybe ByteString)  -- ^ relay key
    , rsWatch        :: !Watch
    } deriving stock (Eq, Show)

emptyRelayState :: RelayState
emptyRelayState = RelayState [] Nothing [] [] [] [] False [] Nothing noWatch

-- | A relay as somebody names it.
data Heard = Heard
    { hdHost     :: !String
    , hdPort     :: !Word16
    , hdKey      :: !ByteString
    , hdAnnounce :: !ByteString
    } deriving stock (Eq, Show)

maxKnownRelays, maxEnteredRelays, maxForbiddenRelays, maxHeldCodes :: Int
maxKnownRelays = 20     -- ^ besides those the user entered
maxEnteredRelays = 8
maxForbiddenRelays = 32
maxHeldCodes = 4

maxRelaysPerSource, maxRelaysPerNetwork, maxPastDraws :: Int
maxRelaysPerSource = 8
maxRelaysPerNetwork = 2
maxPastDraws = 3

relayAwayDays :: Int
relayAwayDays = 3

day, relayStaleAfter, relayAwayLimit, relayLifeShortest, relayLifeLongest :: Word64
day = 86400
relayStaleAfter = 60 * day
relayAwayLimit = 7 * day
relayLifeShortest = 60 * day
relayLifeLongest = 120 * day

maxTellerRelays, maxNewPerAnswer, maxRelayClaims :: Int
maxTellerRelays = 3
maxNewPerAnswer = 2
maxRelayClaims = 3

-- | The standby serves after this much failing; the drawn relay serves again
-- after answering this long; both failing this long draws anew.
standbyAfter, returnAfter, bothAwayAfter, takeoverAfter, takeoverSeen :: Word64
standbyAfter = 180
returnAfter = 600
bothAwayAfter = 3600
takeoverAfter = 3 * 3600
takeoverSeen = 1800

-- | The longest gap between two tries of one run; tries are at most 90 s and
-- a connect apart.  A run's last try is written once a minute.
runGap, runGrain :: Word64
runGap = 180
runGrain = 60

-- | Drawing prefers relays first heard of this long ago.
preferredAge :: Word64
preferredAge = 3 * day

-- | How long a relay that only others named is kept unnamed.
toldStaleAfter :: Word64
toldStaleAfter = 7 * day

-- | A drawn relay whose failing began within 'firstAnswerWindow' of its draw
-- has not answered; after 'unansweredLimit' of that another one is tried, at
-- most 'maxUnansweredDraws' times in a row.
firstAnswerWindow, unansweredLimit, maxUnansweredDraws :: Word64
firstAnswerWindow = 600
unansweredLimit = 300
maxUnansweredDraws = 3

------------------------------------------------------------------------
-- Networks

-- | One network: an IPv4 \/16, an IPv6 \/32, or a name not resolved.
data RelayNet = Net4 !Int !Int | Net6 !Int !Int | NetName !String
    deriving stock (Eq, Show)

-- | @resolve@ gives the address of a name when it is known.
relayNetwork :: (String -> Maybe String) -> String -> RelayNet
relayNetwork resolve name = fromMaybe (NetName plain) (addressNet (fromMaybe plain (resolve plain)))
  where
    plain = reverse (dropWhile (== '.') (reverse (map toLower name)))

addressNet :: String -> Maybe RelayNet
addressNet host = case (parseIPv4 host, parseIPv6 host) of
    (Just (a : b : _), _) -> Just (Net4 a b)
    (_, Just gs) -> Just (groupsNet gs)
    _ -> Nothing

-- | A mapped, NAT64 or 6to4 address is in the network of its IPv4 address.
groupsNet :: [Int] -> RelayNet
groupsNet gs = case gs of
    [0, 0, 0, 0, 0, 0xffff, g, _] -> v4 g
    [0x64, 0xff9b, 0, 0, 0, 0, g, _] -> v4 g
    0x2002 : g : _ -> v4 g
    a : b : _ -> Net6 a b
    _ -> Net6 0 0
  where
    v4 g = Net4 (g `div` 256) (g `mod` 256)

------------------------------------------------------------------------
-- Changes

entered, drawableSource :: KnownRelay -> Bool
entered k = FromUser `elem` krSources k
drawableSource k = any (/= FromContact) (krSources k)

provisional :: KnownRelay -> Bool
provisional k = krSources k == [FromContact]

best :: KnownRelay -> RelaySource
best k = fromMaybe FromContact (listToMaybe (krSources k))

printable :: String -> Bool
printable h = not (null h) && length h <= 253 && all (\c -> c > ' ' && c <= '~') h

-- | A host the user typed may be any address; one heard from others must
-- pass the rules of a signed list.
heardValid :: RelaySource -> Heard -> Bool
heardValid src h =
    BS.length (hdKey h) == 32 && BS.length (hdAnnounce h) == 32 && hdPort h >= 1
        && printable (hdHost h) && (src == FromUser || classifyHost (hdHost h) /= Nothing)

-- | Note a relay.  One that does not fit the bounds is left out.  Entering a
-- relay lifts an earlier ban on it.
hearRelay :: Word64 -> RelaySource -> Heard -> RelayState -> RelayState
hearRelay now = hearWith False now noTeller

noTeller :: ByteString
noTeller = BS.replicate 32 0

-- | A relay of an entry code newer than the one held of its signer: unlike
-- another hint it may move the drawn relay while that one still answers.
hearNewerCode :: Word64 -> Heard -> RelayState -> RelayState
hearNewerCode now = hearWith True now noTeller FromEntryCode

-- | One answer of the relay @teller@, in the order given: at most
-- 'maxNewPerAnswer' relays not known before, and at most 'maxTellerRelays'
-- kept of one teller.
hearAnswer :: Word64 -> ByteString -> [(RelaySource, Heard)] -> RelayState -> RelayState
hearAnswer now teller hints st0 = fst (foldl one (dropStale now st0, maxNewPerAnswer) hints)
  where
    one (st, left) (src, h)
        | knows (hdKey h) st = (hearKnown now teller src h st, left)
        | left <= 0 || toldBy st >= maxTellerRelays = (st, left)
        | otherwise =
            let new = hearTold now teller src h st
            in (new, if knows (hdKey h) new then left - 1 else left)
    toldBy st = length (filter ((== teller) . krTeller) (rsKnown st))
    knows key = any ((== key) . krKey) . rsKnown

-- | A known relay named in an answer.  Only the relay that first named it
-- may move it as any source does; another address told by anyone else is
-- only claimed, and does not count as hearing of the relay.
hearKnown :: Word64 -> ByteString -> RelaySource -> Heard -> RelayState -> RelayState
hearKnown now teller src h st
    | any asBefore (rsKnown st) || not (heardValid src h) = hearRelay now src h st
    | otherwise = st { rsKnown = map claim (rsKnown st) }
  where
    address = (hdHost h, hdPort h)
    asBefore k = krKey k == hdKey h && (krTeller k == teller || (krHost k, krPort k) == address)
    claim k
        | krKey k /= hdKey h || entered k = k
        | otherwise = claimed address k { krSources = sort (nub (src : krSources k)) }

hearTold :: Word64 -> ByteString -> RelaySource -> Heard -> RelayState -> RelayState
hearTold = hearWith False

hearWith :: Bool -> Word64 -> ByteString -> RelaySource -> Heard -> RelayState -> RelayState
hearWith newer now teller src h st0
    | not (heardValid src h) = st0
    | otherwise = noteRelay newer now teller src h (liftBan src (hdKey h) (dropStale now st0))

liftBan :: RelaySource -> ByteString -> RelayState -> RelayState
liftBan src key st
    | src == FromUser = st { rsForbidden = filter (/= key) (rsForbidden st) }
    | otherwise = st

noteRelay :: Bool -> Word64 -> ByteString -> RelaySource -> Heard -> RelayState -> RelayState
noteRelay newer now teller src h st = case find ((== hdKey h) . krKey) (rsKnown st) of
    Nothing -> addNew now (newRelay now teller src h) st
    Just old
        | src == FromUser && not (entered old) && enteredCount st >= maxEnteredRelays -> st
        | otherwise -> st { rsKnown = map (mergeSame newer now src h st) (rsKnown st) }

newRelay :: Word64 -> ByteString -> RelaySource -> Heard -> KnownRelay
newRelay now teller src h =
    KnownRelay (hdHost h) (hdPort h) (hdKey h) (hdAnnounce h) [src] now now teller False []

mergeSame :: Bool -> Word64 -> RelaySource -> Heard -> RelayState -> KnownRelay -> KnownRelay
mergeSame newer now src h st k
    | krKey k == hdKey h = merge (moveFor newer src st k) now src h k
    | otherwise = k

data Move = Move | Claim | Stay

-- | What a hint may do to where a known relay is.  The user and a newer
-- entry code move it.  One of the pair, or one whose key was proved where it
-- is, is otherwise not moved: the address is only claimed, and tried beside
-- the old one while that fails.  Any other follows a source at least as
-- trusted as its best one.
moveFor :: Bool -> RelaySource -> RelayState -> KnownRelay -> Move
moveFor newer src st k
    | src == FromUser || (newer && not (entered k)) = Move
    | entered k = Stay
    | inPair st k || krProved k = Claim
    | src <= best k = Move
    | otherwise = Stay

merge :: Move -> Word64 -> RelaySource -> Heard -> KnownRelay -> KnownRelay
merge move now src h k = case move of
    Move -> (moved (hdHost h, hdPort h) seen) { krAnnounce = announce (hdAnnounce h) }
    Claim -> claimed (hdHost h, hdPort h) (filled seen)
    Stay -> filled seen
  where
    seen = k { krSources = sort (nub (src : krSources k)), krLast = max now (krLast k) }
    filled r = r { krAnnounce = if unknown (krAnnounce k) then hdAnnounce h else krAnnounce k }
    unknown = BS.all (== 0)
    announce new = if unknown new then krAnnounce k else new

-- | The relay at another address: nothing is proved there.
moved :: Address -> KnownRelay -> KnownRelay
moved a@(host, port) k
    | a == (krHost k, krPort k) = k
    | otherwise = k { krHost = host, krPort = port, krProved = False, krClaims = [] }

claimed :: Address -> KnownRelay -> KnownRelay
claimed a k
    | a == (krHost k, krPort k) || a `elem` krClaims k = k
    | otherwise = k { krClaims = take maxRelayClaims (a : krClaims k) }

-- | The key was proved at a claimed address: the relay is there.
claimProved :: Word64 -> ByteString -> Address -> RelayState -> RelayState
claimProved now key a@(host, port) st
    | any claims (rsKnown st) = relayReached now key st { rsKnown = map move (rsKnown st) }
    | otherwise = st
  where
    claims k = krKey k == key && a `elem` krClaims k
    move k = if claims k then k { krHost = host, krPort = port, krClaims = [] } else k

enteredCount :: RelayState -> Int
enteredCount = length . filter entered . rsKnown

addNew :: Word64 -> KnownRelay -> RelayState -> RelayState
addNew now k st
    | entered k = if enteredCount st < maxEnteredRelays then appended st else st
    | full sameNet maxRelaysPerNetwork = pushOut (\v -> sameNet v && (not sourceFull || sameSource v))
    | sourceFull = pushOut sameSource
    | length others < maxKnownRelays = appended st
    | otherwise = pushOut (const True)
  where
    others = filter (not . entered) (rsKnown st)
    sameSource = (== best k) . best
    sourceFull = full sameSource maxRelaysPerSource
    full among most = length (filter among others) >= most
    net = relayNetwork (const Nothing) . krHost
    sameNet = (== net k) . net
    appended s = s { rsKnown = rsKnown s ++ [k] }
    pushOut among = maybe st (\v -> appended (removeRelay (krKey v) st)) (victim now among k st)

-- | The relay among those given that a new one may push out: a less trusted
-- one, or one as trusted that was not heard of for longer; the least trusted,
-- then the longest unheard of; never one of the pair.
victim :: Word64 -> (KnownRelay -> Bool) -> KnownRelay -> RelayState -> Maybe KnownRelay
victim now among new st = case filter gives (rsKnown st) of
    [] -> Nothing
    vs -> Just (maximumBy (comparing (\v -> (best v, Down (krLast v)))) vs)
  where
    gives v = among v && not (entered v) && not (inPair st v)
        && (best v > best new || (best v == best new && krLast v < now))

isDrawn, inPair :: RelayState -> KnownRelay -> Bool
isDrawn st k = fmap drKey (rsDrawn st) == Just (krKey k)
inPair st k = isDrawn st k || rsStandby st == Just (krKey k)

dropStale :: Word64 -> RelayState -> RelayState
dropStale now st = st { rsKnown = filter fresh (rsKnown st) }
  where
    fresh k = entered k || inPair st k || now < krLast k + kept k
    kept k = if told k then toldStaleAfter else relayStaleAfter
    told k = best k `elem` [FromRelay, FromDHT] || (best k == FromContact && krTeller k /= noTeller)

forbidRelay :: ByteString -> RelayState -> RelayState
forbidRelay key st
    | BS.length key /= 32 = st
    | otherwise = st { rsForbidden = take maxForbiddenRelays (key : filter (/= key) (rsForbidden st)) }

removeRelay :: ByteString -> RelayState -> RelayState
removeRelay key st = st
    { rsKnown = filter ((/= key) . krKey) (rsKnown st)
    , rsDrawn = if fmap drKey (rsDrawn st) == Just key then Nothing else rsDrawn st
    , rsStandby = if rsStandby st == Just key then Nothing else rsStandby st }

-- | Keep the newest code of a signer; an older one changes nothing.
holdCode :: HeldCode -> RelayState -> RelayState
holdCode c st
    | any newer (rsCodes st) = st
    | otherwise = st { rsCodes = take maxHeldCodes (c : filter ((/= hcSigner c) . hcSigner) (rsCodes st)) }
  where
    newer old = hcSigner old == hcSigner c && hcSequence old > hcSequence c

relayReached :: Word64 -> ByteString -> RelayState -> RelayState
relayReached now key = reached now key . notAhead now

reached :: Word64 -> ByteString -> RelayState -> RelayState
reached now key st = st
    { rsKnown = [ if krKey k == key then k { krLast = max now (krLast k), krProved = True } else k
                | k <- rsKnown st ]
    , rsDrawn = fmap (\d -> if drKey d == key then answered d else d) (rsDrawn st)
    , rsWatch = watchReached now key st }
  where
    -- An answer also ends a run of unanswered draws.
    answered d = d { drFailing = Nothing, drUntil = min (drUntil d) (drDrawn d + relayLifeLongest) }

watchReached :: Word64 -> ByteString -> RelayState -> Watch
watchReached now key st
    | fmap drKey (rsDrawn st) == Just key = w { waOwn = Nothing, waBack = back }
    | rsStandby st == Just key = w { waSpare = Nothing }
    | otherwise = w
  where
    w = rsWatch st
    back = if waAway w then Just (fromMaybe now (waBack w)) else Nothing

-- | How many draws in a row led to this one because the relay before never
-- answered.  Kept in the life: an ordinary one is at most 'relayLifeLongest',
-- such a one is that and one second per draw, so the store needs no field.
unansweredDraws :: DrawnRelay -> Word64
unansweredDraws d
    | drUntil d > drDrawn d + relayLifeLongest = drUntil d - drDrawn d - relayLifeLongest
    | otherwise = 0

-- | A try failed while this computer had a network.
relayFailed :: Word64 -> ByteString -> RelayState -> RelayState
relayFailed now key st0 = st { rsDrawn = fmap note (rsDrawn st), rsWatch = watchFailed now key st }
  where
    st = notAhead now st0
    note d
        | drKey d == key = d { drFailing = Just (failedAgain now (drFailing d)) }
        | otherwise = d

-- | The standby serves once the drawn relay has failed long enough.
watchFailed :: Word64 -> ByteString -> RelayState -> Watch
watchFailed now key st
    | fmap drKey (rsDrawn st) == Just key =
        let run = extendRun now (waOwn w)
            due = isJust (rsStandby st) && now >= rnSince run + standbyAfter
        in w { waOwn = Just run, waBack = Nothing, waAway = waAway w || due }
    | rsStandby st == Just key = w { waSpare = Just (extendSpare now (waSpare w)) }
    | otherwise = w
  where
    w = rsWatch st

extendRun :: Word64 -> Maybe Run -> Run
extendRun now (Just r)
    | now <= rnLast r + runGap = if now >= rnLast r + runGrain then r { rnLast = now } else r
extendRun now _ = Run now now 0

-- | The standby's run also counts the days with a failed try.
extendSpare :: Word64 -> Maybe Run -> Run
extendSpare now Nothing = Run now now 1
extendSpare now (Just r)
    | now > rnLast r + runGap = Run now now days
    | newDay || now >= rnLast r + runGrain = r { rnLast = now, rnDays = days }
    | otherwise = r
  where
    newDay = now `div` day > rnLast r `div` day
    days = min 255 (rnDays r + (if newDay then 1 else 0))

-- | A stored time later than now counts as now: the clock was ahead, or was
-- set back.
notAhead :: Word64 -> RelayState -> RelayState
notAhead now st = st
    { rsDrawn = drawnNotAhead now <$> rsDrawn st
    , rsDraws = map (min now) (rsDraws st)
    , rsWatch = watchNotAhead now (rsWatch st) }

-- | The life keeps its length, which 'unansweredDraws' reads.
drawnNotAhead :: Word64 -> DrawnRelay -> DrawnRelay
drawnNotAhead now d = d
    { drDrawn = drawn, drUntil = drUntil d - (drDrawn d - drawn)
    , drFailing = failingNotAhead now <$> drFailing d }
  where
    drawn = min now (drDrawn d)

failingNotAhead :: Word64 -> Failing -> Failing
failingNotAhead now f = f { flSince = since, flLastDay = max (since `div` day) (min (now `div` day) (flLastDay f)) }
  where
    since = min now (flSince f)

watchNotAhead :: Word64 -> Watch -> Watch
watchNotAhead now w = w { waOwn = back <$> waOwn w, waSpare = back <$> waSpare w, waBack = min now <$> waBack w }
  where
    back r = r { rnSince = min now (rnSince r), rnLast = min now (rnLast r) }

-- | A standby that failed on this many days without an answer is replaced.
standbyDeadDays :: Int
standbyDeadDays = 3

deadStandby :: RelayState -> [ByteString]
deadStandby st =
    [ s | Just s <- [rsStandby st], maybe False ((>= standbyDeadDays) . rnDays) (waSpare (rsWatch st)) ]

-- | Back to the drawn relay once it has answered long enough.
settle :: Word64 -> RelayState -> RelayState
settle now st = case waBack w of
    Just since | waAway w && now >= since + returnAfter ->
        st { rsWatch = w { waAway = False, waBack = Nothing } }
    _ -> st
  where
    w = rsWatch st

failedAgain :: Word64 -> Maybe Failing -> Failing
failedAgain now Nothing = Failing now 1 (now `div` day)
failedAgain now (Just f)
    | now `div` day > flLastDay f = f { flDays = min 255 (flDays f + 1), flLastDay = now `div` day }
    | otherwise = f

------------------------------------------------------------------------
-- Drawing

data Env = Env
    { envNow     :: !Word64
    , envOwnKeys :: ![ByteString]               -- ^ this app's own relay keys
    , envResolve :: !(String -> Maybe String)   -- ^ addresses of names, as known
    }

-- | Two independent uniform random values.
data Dice = Dice { dicePick :: !Word64, diceLife :: !Word64 }

data Choice
    = Chosen ![KnownRelay]     -- ^ the user's own
    | Own !KnownRelay !Bool    -- ^ drawn; 'True' while provisional
    | NoRelay
    deriving stock (Eq, Show)

data DrawReason
    = FirstDraw
    | Unusable             -- ^ forbidden, or this app itself
    | ProvisionalGivesWay
    | NeverAnswered        -- ^ not once since it was drawn
    | BothAway             -- ^ it and the standby
    | StandbyTakesOver     -- ^ it long, while the standby serves
    | LongAway
    | LifeOver
    | MoreSources
    deriving stock (Eq, Show)

data Decision = Decision
    { dcState  :: !RelayState
    , dcChoice :: !Choice
    , dcDrew   :: !(Maybe DrawReason)  -- ^ set when a relay was drawn
    } deriving stock (Eq, Show)

usable :: Env -> RelayState -> KnownRelay -> Bool
usable env st k = krKey k `notElem` envOwnKeys env && krKey k `notElem` rsForbidden st

-- | One relay per network: the most trusted, then the longest known, so
-- that further addresses in one network never add a chance.
onePerNetwork :: Env -> [KnownRelay] -> [KnownRelay]
onePerNetwork env = nubBy sameNet . sortOn (\k -> (best k, krFirst k, krKey k))
  where
    net = relayNetwork (envResolve env) . krHost
    sameNet a b = net a == net b

candidates, provisionalCandidates :: Env -> RelayState -> [KnownRelay]
candidates env st = onePerNetwork env [ k | k <- rsKnown st, usable env st k, drawableSource k ]
provisionalCandidates env st = onePerNetwork env [ k | k <- rsKnown st, usable env st k, provisional k ]

-- | At most one draw in 24 hours and three in 30 days.
drawAllowed :: Word64 -> [Word64] -> Bool
drawAllowed = drawsBelow 3

-- | None within 24 hours and fewer than @most@ within 30 days.
drawsBelow :: Int -> Word64 -> [Word64] -> Bool
drawsBelow most now draws = within day == 0 && within (30 * day) < most
  where
    within span' = length (filter (\t -> now < t + span') draws)

sourcesKnown :: Env -> RelayState -> [RelaySource]
sourcesKnown env st =
    sort (nub [ s | k <- rsKnown st, usable env st k, s <- krSources k, s /= FromContact ])

-- | The drawn relay and the standby; the second only while there is one.
pairKeys :: RelayState -> [ByteString]
pairKeys st = maybe [] (\d -> [drKey d]) (rsDrawn st) ++ maybe [] pure (rsStandby st)

-- | The relay or relays to wait at: the drawn one; while the standby serves,
-- it first and the drawn one beside it, to see whether that answers again.
servingKeys :: RelayState -> [ByteString]
servingKeys st
    | waAway (rsWatch st), Just s <- rsStandby st = s : filter (/= s) (pairKeys st)
    | otherwise = take 1 (pairKeys st)

decide :: Env -> Dice -> RelayState -> Decision
decide env dice st0 = case filter (\k -> entered k && usable env st k) (rsKnown st) of
    [] -> pairUp env dice st (maybe (draw env dice FirstDraw Nothing st) (reconsider env dice st) (drawnOf st))
    own -> Decision st { rsStandby = Nothing, rsWatch = noWatch } (Chosen own) Nothing
  where
    st = settle (envNow env) (notAhead (envNow env) st0)

-- | Keep the standby, or take another one, beside what was decided.
pairUp :: Env -> Dice -> RelayState -> Decision -> Decision
pairUp env dice before d = d { dcState = fresh { rsStandby = standby, rsWatch = watch } }
  where
    fresh = dcState d
    own = drawnOf fresh
    avoid = deadStandby fresh
        ++ (if dcDrew d `elem` [Just BothAway, Just StandbyTakesOver] then pairKeys before else [])
    standby = own >>= \(_, k) -> standbyFor env dice avoid fresh k
    watch
        | fmap (drKey . fst) own /= fmap drKey (rsDrawn before) = noWatch
        | standby == rsStandby before = rsWatch fresh
        | otherwise = (rsWatch fresh) { waSpare = Nothing, waAway = False, waBack = Nothing }

-- | A relay of another network than @own@ that a draw could take, so never
-- one that only a contact or a link named.  The present one stays unless it
-- is to be avoided.
standbyFor :: Env -> Dice -> [ByteString] -> RelayState -> KnownRelay -> Maybe ByteString
standbyFor env dice avoid st own = case filter ((== rsStandby st) . Just . krKey) others of
    (k : _) -> Just (krKey k)
    [] -> krKey <$> pick (diceLife dice) (preferred env (unlessNone (`notElem` avoid) krKey pool))
  where
    net = relayNetwork (envResolve env) . krHost
    fits k = usable env st k && drawableSource k && krKey k /= krKey own && net k /= net own
    others = [ k | k <- rsKnown st, fits k, krKey k `notElem` avoid ]
    pool = filter fits (candidates env st)

unlessNone :: (b -> Bool) -> (a -> b) -> [a] -> [a]
unlessNone good f xs = case filter (good . f) xs of
    [] -> xs
    ys -> ys

preferred :: Env -> [KnownRelay] -> [KnownRelay]
preferred env = unlessNone (\first -> first + preferredAge <= envNow env) krFirst

drawnOf :: RelayState -> Maybe (DrawnRelay, KnownRelay)
drawnOf st = do
    d <- rsDrawn st
    k <- find ((== drKey d) . krKey) (rsKnown st)
    pure (d, k)

reconsider :: Env -> Dice -> RelayState -> (DrawnRelay, KnownRelay) -> Decision
reconsider env dice st (d, k) = case reasonToDraw env st d k of
    Just why | unlimited why k || drawAllowed (envNow env) (rsDraws st) -> draw env dice why (Just k) st
    _ -> keep st k

keep :: RelayState -> KnownRelay -> Decision
keep st k = Decision st (Own k (provisional k)) Nothing

unlimited :: DrawReason -> KnownRelay -> Bool
unlimited why k = why `elem` [Unusable, ProvisionalGivesWay, NeverAnswered] || provisional k

reasonToDraw :: Env -> RelayState -> DrawnRelay -> KnownRelay -> Maybe DrawReason
reasonToDraw env st d k = listToMaybe
    [ why
    | (why, True) <-
        [ (Unusable, not (usable env st k))
        , (ProvisionalGivesWay, provisional k && not (null (candidates env st)))
        , (NeverAnswered, neverAnswered env st d k)
        , (BothAway, bothAway (envNow env) (rsWatch st))
        , (StandbyTakesOver, takeoverDue env st d k)
        , (LongAway, maybe False (away (envNow env)) (drFailing d))
        , (LifeOver, envNow env >= drUntil d)
        , (MoreSources, envNow env >= drDrawn d + day && furtherSources env st k)
        ]
    ]

-- | Whether the drawn relay is to give way because it never answered.  A
-- provisional one has no relay of an entry code beside it that would not have
-- replaced it already ('ProvisionalGivesWay').
neverAnswered :: Env -> RelayState -> DrawnRelay -> KnownRelay -> Bool
neverAnswered env st d k =
    maybe False silent (drFailing d) && unansweredDraws d < maxUnansweredDraws && not (null (otherEntries env st k))
  where
    silent f = flSince f <= drDrawn d + firstAnswerWindow && envNow env >= flSince f + unansweredLimit

-- | 'neverAnswered' of the relay drawn in @st@, unless the user entered one:
-- what tells the runtime not to wait for its next round.
unansweredDue :: Env -> RelayState -> Bool
unansweredDue env st =
    not (any entered (rsKnown st)) && maybe False (uncurry (neverAnswered env st)) (drawnOf st)

otherEntries :: Env -> RelayState -> KnownRelay -> [KnownRelay]
otherEntries env st k =
    [ o | o <- rsKnown st, usable env st o, FromEntryCode `elem` krSources o, krKey o /= krKey k ]

-- | The entry code relay after @k@ in key order, around the end: not by
-- chance, so that a code's four relays are all tried within the bound.
nextEntry :: Env -> RelayState -> KnownRelay -> Maybe KnownRelay
nextEntry env st k = listToMaybe (after ++ before)
  where
    (before, after) = span ((< krKey k) . krKey) (sortOn krKey (otherEntries env st k))

bothAway :: Word64 -> Watch -> Bool
bothAway now w = waAway w && long (waOwn w) && long (waSpare w)
  where
    long = lasted now bothAwayAfter

-- | Whether a run is this long and still going on.
lasted :: Word64 -> Word64 -> Maybe Run -> Bool
lasted now span' = maybe False (\r -> now >= rnSince r + span' && now <= rnLast r + runGap + runGrain)

-- | The standby is to become the own relay: nothing new is drawn, so nothing
-- further learns of this computer.  One of the three draws of 30 days is left
-- for 'BothAway'.  The hours count from the stored first failure, so closing
-- the app does not start them again; now it must have failed for a while too.
takeoverDue :: Env -> RelayState -> DrawnRelay -> KnownRelay -> Bool
takeoverDue env st d k = not (provisional k) && waAway w && isNothing (waSpare w)
    && maybe False long (drFailing d) && lasted (envNow env) takeoverSeen (waOwn w)
    && isJust (standbyKnown env st)
    && drawsBelow 2 (envNow env) (rsDraws st)
  where
    w = rsWatch st
    long f = envNow env >= flSince f + takeoverAfter

standbyKnown :: Env -> RelayState -> Maybe KnownRelay
standbyKnown env st = find fits (rsKnown st)
  where
    fits k = rsStandby st == Just (krKey k) && usable env st k

away :: Word64 -> Failing -> Bool
away now f = now >= flSince f + relayAwayLimit && flDays f >= relayAwayDays

furtherSources :: Env -> RelayState -> KnownRelay -> Bool
furtherSources env st k =
    not (rsRedrawn st) && not (provisional k) && furtherCount env st >= 2

-- | What was not known at the first draw: each kind of source once, and each
-- further entry code signer, since the user entered that code.
furtherCount :: Env -> RelayState -> Int
furtherCount env st = length kinds + max 0 (length signers - counted)
  where
    kinds = sourcesKnown env st \\ rsFirstSources st
    signers = map hcSigner (rsCodes st) \\ rsFirstSigners st
    -- The first code is counted by its kind, or was there at the first draw.
    counted
        | FromEntryCode `elem` kinds = 1
        | null (rsFirstSigners st) && FromEntryCode `elem` rsFirstSources st = 1
        | otherwise = 0

-- | Draw for @why@.  A relay that is away or at the end of its life is not
-- drawn again while there is another; with no other it stays.
draw :: Env -> Dice -> DrawReason -> Maybe KnownRelay -> RelayState -> Decision
draw env dice why current st = case picked of
    Just k -> Decision (drawnState env dice why k st) (Own k (provisional k)) (Just why)
    Nothing -> nothingToDraw env current st
  where
    picked
        | why == NeverAnswered = current >>= nextEntry env st
        | why == StandbyTakesOver = standbyKnown env st
        | otherwise = pick (dicePick dice) (preferred env (filter other pool))
    pool = case candidates env st of
        [] -> provisionalCandidates env st
        cs -> cs
    other k
        | why == BothAway = krKey k `notElem` pairKeys st
        | otherwise = why `notElem` [LongAway, LifeOver] || Just (krKey k) /= fmap krKey current

nothingToDraw :: Env -> Maybe KnownRelay -> RelayState -> Decision
nothingToDraw env current st = case current of
    Just k | usable env st k -> keep st k
    _ -> Decision st { rsDrawn = Nothing } NoRelay Nothing

pick :: Word64 -> [a] -> Maybe a
pick _ [] = Nothing
pick r xs = listToMaybe (drop (fromIntegral (r `mod` fromIntegral (length xs))) xs)

-- | The limits are about replacing one that failed: neither the first draw, a provisional one
-- nor one for a relay that never answered is counted.
drawnState :: Env -> Dice -> DrawReason -> KnownRelay -> RelayState -> RelayState
drawnState env dice why k st
    | provisional k || why == NeverAnswered = st { rsDrawn = Just new }
    | otherwise = st
        { rsDrawn = Just new
        , rsDraws = if why == FirstDraw then rsDraws st else take maxPastDraws (envNow env : rsDraws st)
        , rsFirstSources = if null (rsFirstSources st) then sourcesKnown env st else rsFirstSources st
        , rsFirstSigners =
            if null (rsFirstSources st) then map hcSigner (rsCodes st) else rsFirstSigners st
        , rsRedrawn = rsRedrawn st || why == MoreSources }
  where
    new = DrawnRelay (krKey k) (envNow env) (envNow env + life) Nothing
    life
        | why == NeverAnswered = relayLifeLongest + maybe 0 unansweredDraws (rsDrawn st) + 1
        | otherwise = relayLifeShortest + diceLife dice `mod` (relayLifeLongest - relayLifeShortest + 1)

------------------------------------------------------------------------
-- What may be stored

ascending :: Ord a => [a] -> Bool
ascending xs = and (zipWith (<) xs (drop 1 xs))

distinct :: Eq a => [a] -> Bool
distinct xs = length (nub xs) == length xs

knownValid :: KnownRelay -> Bool
knownValid k =
    all ((== 32) . BS.length) [krKey k, krAnnounce k] && krPort k >= 1 && printable (krHost k)
        && not (null (krSources k)) && ascending (krSources k)
        && BS.length (krTeller k) == 32 && length (krClaims k) <= maxRelayClaims
        && all (\(h, p) -> printable h && p >= 1) (krClaims k)

-- | The bounds and shape of a state; the per-source and per-network limits
-- are rules for adding and are not checked here.
relayStateValid :: RelayState -> Bool
relayStateValid st = and
    [ knownListValid st
    , maybe True (drawnValid st) (rsDrawn st)
    , length (rsDraws st) <= maxPastDraws
    , length (rsForbidden st) <= maxForbiddenRelays
    , all ((== 32) . BS.length) (rsForbidden st) && distinct (rsForbidden st)
    , ascending (rsFirstSources st)
    , signersValid (rsFirstSigners st)
    , codesValid (rsCodes st)
    , maybe True (standbyValid st) (rsStandby st)
    ]

standbyValid :: RelayState -> ByteString -> Bool
standbyValid st key = key `elem` map krKey (rsKnown st) && fmap drKey (rsDrawn st) /= Just key

drawnValid :: RelayState -> DrawnRelay -> Bool
drawnValid st d = drKey d `elem` map krKey (rsKnown st) && maybe True failingValid (drFailing d)
  where
    failingValid f = flDays f >= 1 && flDays f <= 255 && flLastDay f >= flSince f `div` day

signersValid :: [ByteString] -> Bool
signersValid ss = length ss <= maxHeldCodes && all ((== 32) . BS.length) ss && distinct ss

knownListValid :: RelayState -> Bool
knownListValid st =
    all knownValid known && distinct (map krKey known)
        && enteredCount st <= maxEnteredRelays && length known - enteredCount st <= maxKnownRelays
  where
    known = rsKnown st

codesValid :: [HeldCode] -> Bool
codesValid cs =
    length cs <= maxHeldCodes && all ((== 32) . BS.length . hcSigner) cs && distinct (map hcSigner cs)
