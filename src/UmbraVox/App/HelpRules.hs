-- SPDX-License-Identifier: Apache-2.0
-- | When and whether this computer helps others connect (D25-81, D25-93;
-- doc/recovery/STEP-2.md, part D): what is remembered and the decision taken
-- from the facts.  Pure; "UmbraVox.App.Helping" acts on it.
--
-- Times are POSIX seconds, days are counted from 1970.
module UmbraVox.App.HelpRules
    ( HelpAnswer(..)
    , NetKey(..)
    , HelpNet(..)
    , HelpState(..)
    , emptyHelpState
    , helpStateValid
    , maxHelpNets
    , portLow
    , portHigh
    , portFor
    , helpingWanted
    , dayOf
    , noteUse
    , netOf
    , noteTried
    , noteWorks
    , noteAddress
    , noteAsked
    , notAhead
    , chooseAddress
    , Facts(..)
    , Action(..)
    , decide
    , listingRelays
    , ownListing
    , maxListingRelays
    , checkingRelays
    , checkEntry
    , Progress(..)
    , helpLine
    , questionLines
    , codeLines
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Bits (shiftR)
import Data.List (find, nub, sortOn)
import Data.Word (Word16, Word64, Word8)

import UmbraVox.App.RelayPick (KnownRelay(..), RelaySource(..), RelayState(..), pairKeys)
import UmbraVox.Identity.HostClass (parseIPv4, parseIPv6)
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry(..), helpersMax)
import UmbraVox.Network.LiveRelay.Reach (publicAddress)

data HelpAnswer = Unanswered | HelpEveryone | HelpCode | HelpOff
    deriving stock (Eq, Show, Enum, Bounded)

-- | The relay key and port of a network where a check succeeded, and the
-- address the relay reported there.
data NetKey = NetKey
    { nkSecret  :: !ByteString  -- ^ 32 bytes
    , nkPort    :: !Word16
    , nkAddress :: !ByteString  -- ^ 4 or 16 bytes
    } deriving stock Eq

-- | Never the key.
instance Show NetKey where
    showsPrec _ k = showString "NetKey port=" . shows (nkPort k)

-- | A network, known only by its keyed hash.
data HelpNet = HelpNet
    { hnTag   :: !ByteString     -- ^ 32 bytes
    , hnUsed  :: !Word64         -- ^ day last used
    , hnTried :: !Word64         -- ^ day of the last failed check, 0 none
    , hnWorks :: !(Maybe NetKey)
    } deriving stock (Eq, Show)

data HelpState = HelpState
    { hpAnswer  :: !HelpAnswer
    , hpDays    :: !Word8        -- ^ days of use, up to 'daysNeeded'
    , hpDay     :: !Word64       -- ^ the last such day
    , hpChatted :: !Bool         -- ^ a chat was connected once
    , hpAsked   :: !Word64       -- ^ day the question was last shown, 0 none
    , hpSalt    :: !ByteString   -- ^ key of the network hash; empty or 32 bytes
    , hpNets    :: ![HelpNet]    -- ^ at most 'maxHelpNets'
    } deriving stock Eq

instance Show HelpState where
    showsPrec _ s = showString "HelpState " . shows (hpAnswer s, hpDays s, hpChatted s, hpAsked s, hpNets s)

emptyHelpState :: HelpState
emptyHelpState = HelpState Unanswered 0 0 False 0 BS.empty []

maxHelpNets :: Int
maxHelpNets = 8

daysNeeded :: Word8
daysNeeded = 3

portLow, portHigh :: Word16
portLow = 20000
portHigh = 60000

-- | A port for a chance from 0 to 1.
portFor :: Double -> Word16
portFor r = portLow + floor (max 0 (min 1 r) * fromIntegral (portHigh - portLow))

helpStateValid :: HelpState -> Bool
helpStateValid s = hpDays s <= daysNeeded && BS.length (hpSalt s) `elem` [0, 32]
    && length (hpNets s) <= maxHelpNets && all netValid (hpNets s)
    && length (nub (map hnTag (hpNets s))) == length (hpNets s)

netValid :: HelpNet -> Bool
netValid n = BS.length (hnTag n) == 32 && maybe True keyValid (hnWorks n)
  where
    keyValid k = BS.length (nkSecret k) == 32 && nkPort k >= portLow && nkPort k <= portHigh
        && BS.length (nkAddress k) `elem` [4, 16]

helpingWanted :: HelpState -> Bool
helpingWanted s = hpAnswer s `elem` [HelpEveryone, HelpCode]

dayOf :: Word64 -> Word64
dayOf = (`div` 86400)

-- | The app runs with its store open: count the day and a connected chat.
noteUse :: Word64 -> Bool -> HelpState -> HelpState
noteUse now chatted s = counted { hpChatted = hpChatted s || chatted }
  where
    today = dayOf now
    counted
        | today /= hpDay s && hpDays s < daysNeeded = s { hpDays = hpDays s + 1, hpDay = today }
        | otherwise = s

netOf :: ByteString -> HelpState -> Maybe HelpNet
netOf tag = find ((== tag) . hnTag) . hpNets

-- | Change the entry of a network, made if missing; the least recently used
-- goes when the list is full.
onNet :: ByteString -> Word64 -> (HelpNet -> HelpNet) -> HelpState -> HelpState
onNet tag now f s = s { hpNets = f entry : kept }
  where
    today = dayOf now
    others = filter ((/= tag) . hnTag) (hpNets s)
    kept = take (maxHelpNets - 1) (sortOn (negate . toInteger . hnUsed) others)
    entry = maybe (HelpNet tag today 0 Nothing) (\n -> n { hnUsed = today }) (netOf tag s)

noteTried :: ByteString -> Word64 -> HelpState -> HelpState
noteTried tag now = onNet tag now (\n -> n { hnTried = dayOf now })

noteWorks :: ByteString -> Word64 -> NetKey -> HelpState -> HelpState
noteWorks tag now key = onNet tag now (\n -> n { hnTried = 0, hnWorks = Just key })

noteAddress :: ByteString -> Word64 -> ByteString -> HelpState -> HelpState
noteAddress tag now address = onNet tag now (\n -> n { hnWorks = fmap moved (hnWorks n) })
  where
    moved k = k { nkAddress = address }

noteAsked :: Word64 -> HelpState -> HelpState
noteAsked now s = s { hpAsked = dayOf now }

-- | A stored day later than today counts as today: the clock was ahead.
notAhead :: Word64 -> HelpState -> HelpState
notAhead now s = s { hpDay = back (hpDay s), hpAsked = back (hpAsked s), hpNets = map net (hpNets s) }
  where
    back = min (dayOf now)
    net n = n { hnUsed = back (hnUsed n), hnTried = back (hnTried n) }

-- | The address to take from what the relays of one round reported: only a
-- public one; where they differ, one that two of them gave.  'Nothing' keeps
-- the address known before.
chooseAddress :: [ByteString] -> Maybe ByteString
chooseAddress found = case nub usable of
    [one] -> Just one
    _ -> find (\a -> length (filter (== a) usable) >= 2) usable
  where
    usable = filter publicAddress found

data Facts = Facts
    { faNow        :: !Word64
    , faUptime     :: !Double  -- ^ seconds since the app started
    , faIdle       :: !Double  -- ^ seconds since the user last typed
    , faStartAfter :: !Double  -- ^ uptime at which the child starts
    , faByHand     :: !Bool    -- ^ just turned on by the user
    , faLocked     :: !Bool
    , faOffline    :: !Bool
    , faProxy      :: !Bool
    , faRelayOnly  :: !Bool
    , faNet        :: !(Maybe ByteString)  -- ^ the network's tag, if it can be told
    } deriving stock (Eq, Show)

data Action
    = Stop                 -- ^ no helper runs
    | SwitchOff            -- ^ More privacy turns helping off
    | Check                -- ^ try whether this computer can be reached
    | Ask                  -- ^ show the question
    | Start !NetKey        -- ^ the helper runs
    deriving stock (Eq, Show)

decide :: HelpState -> Facts -> Action
decide s f
    | faOffline f || faProxy f = Stop
    | faRelayOnly f = if helpingWanted s then SwitchOff else Stop
    | hpAnswer s == HelpOff = Stop
    | otherwise = maybe Stop (onNetwork s f) (faNet f)

onNetwork :: HelpState -> Facts -> ByteString -> Action
onNetwork s f tag = case netOf tag s >>= hnWorks of
    Just key
        | helpingWanted s -> if due f then Start key else Stop
        | mayAsk s f -> Ask
        | otherwise -> Stop
    Nothing -> if mayCheck s f (netOf tag s) then Check else Stop

due :: Facts -> Bool
due f = faByHand f || faUptime f >= faStartAfter f

-- | Use on three days, a chat once, an hour of running and nobody typing.
quietEnough :: HelpState -> Facts -> Bool
quietEnough s f = hpDays s >= daysNeeded && hpChatted s && faUptime f >= 3600 && faIdle f >= 300
    && not (faLocked f)

-- | Not again on a day it was shown: closing it is no answer.
mayAsk :: HelpState -> Facts -> Bool
mayAsk s f = quietEnough s f && hpAsked s < dayOf (faNow f)

-- | At most once a day on a network, unless the user asked for it.
mayCheck :: HelpState -> Facts -> Maybe HelpNet -> Bool
mayCheck s f net
    | faLocked f = False
    | tried && not (faByHand f) = False
    | helpingWanted s = due f
    | otherwise = quietEnough s f
  where
    tried = maybe False ((== dayOf (faNow f)) . hnTried) net

maxListingRelays :: Int
maxListingRelays = 3

-- | Where the helper may ask to be listed: relays not only named by a
-- contact or a link.  @never@: the app's own keys and the relays of the
-- settings.  @avoid@: contacts' relays.  These and the own pair are left
-- out, since friends could match the address and the person.  When nothing
-- else fits, the own pair is used: otherwise a network that begins with one
-- server never lists a helper.
listingRelays :: [ByteString] -> [ByteString] -> RelayState -> [KnownRelay]
listingRelays never avoid st =
    take maxListingRelays (sortOn krFirst (if null outside then ownListing never st else outside))
  where
    outside = filter (\k -> krKey k `notElem` (avoid ++ pairKeys st)) (listable never st)

-- | Those of the own pair, also used when no other one answers.
ownListing :: [ByteString] -> RelayState -> [KnownRelay]
ownListing never st = filter ((`elem` pairKeys st) . krKey) (listable never st)

listable :: [ByteString] -> RelayState -> [KnownRelay]
listable never st =
    [ k | k <- rsKnown st, krKey k `notElem` (never ++ rsForbidden st)
        , any (`notElem` [FromContact, FromUser]) (krSources k) ]

-- | Neither excluded, forbidden nor one of the own pair.
unbarred :: [ByteString] -> RelayState -> KnownRelay -> Bool
unbarred excluded st k = krKey k `notElem` (excluded ++ pairKeys st ++ rsForbidden st)

-- | The relays the helper may check and then name (part E): heard of from
-- another relay, never named by a contact, a link or the user, and with a
-- public numeric address.  A name is not looked up.
checkingRelays :: [ByteString] -> RelayState -> [HelperEntry]
checkingRelays excluded st =
    take helpersMax [ e | k <- sortOn krFirst (rsKnown st), fits k, Just e <- [checkEntry k] ]
  where
    fits k = unbarred excluded st k && FromRelay `elem` krSources k
        && all (`notElem` [FromContact, FromUser]) (krSources k)

checkEntry :: KnownRelay -> Maybe HelperEntry
checkEntry k = do
    raw <- addressBytes (krHost k)
    if publicAddress raw then Just (HelperEntry raw (krPort k) (krKey k) Nothing) else Nothing

addressBytes :: String -> Maybe ByteString
addressBytes host = case (parseIPv4 host, parseIPv6 host) of
    (Just octets, _) -> Just (BS.pack (map fromIntegral octets))
    (_, Just groups) -> Just (BS.pack (concatMap pair groups))
    _ -> Nothing
  where
    pair g = [fromIntegral (g `shiftR` 8), fromIntegral g]

data Progress
    = ProgressOff
    | Unreachable
    | Starting
    | On !Int      -- ^ chats helped today
    | Stopped      -- ^ after repeated errors
    | PortBusy
    deriving stock (Eq, Show)

-- | The line of the Connection page.
helpLine :: HelpAnswer -> Progress -> String
helpLine answer progress = "Helping others: " ++ case progress of
    ProgressOff -> "off."
    Unreachable -> "this computer cannot be reached."
    Starting -> "starting."
    On n -> "on" ++ codeOnly ++ ", " ++ show n ++ (if n == 1 then " chat" else " chats") ++ " helped today."
    Stopped -> "stopped after repeated errors."
    PortBusy -> "waiting: its port is in use."
  where
    codeOnly = if answer == HelpCode then " (code only)" else ""

-- | The question (D25-93), wrapped.
questionLines :: [String]
questionLines =
    [ "This computer can help others connect. Its internet address will"
    , "then be public, and others can see when UmbraVOX runs here. A"
    , "contact might work out that it is yours. It does not show your name"
    , "or your messages. You can change this in Settings. If you switch it"
    , "off later, others may still remember the address." ]

codeLines :: [String]
codeLines =
    [ "Anyone who has the code can use this computer and sees its internet"
    , "address; they will know it is yours, and their invitations pass it"
    , "on. The code stops working when your address changes." ]
