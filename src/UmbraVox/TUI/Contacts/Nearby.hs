-- SPDX-License-Identifier: Apache-2.0
-- | F4 > Find Nearby (A8, D22-23/39/40): the random IDs found on the local
-- network, what is and is not known about each, and Send Request.  Nothing
-- a peer wrote is shown: the ID is printed as our own hex digits, and the
-- network's service label never.
module UmbraVox.TUI.Contacts.Nearby
    ( openNearby
    ) where

import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Char (intToDigit)
import Data.IORef (readIORef)
import Data.List (find)

import UmbraVox.App.Nearby (nearbyPeers, nearbyRemaining, timeLeft)
import UmbraVox.Network.MDNS (MDNSPeer(..))
import UmbraVox.TUI.Contacts.View
import UmbraVox.Network.LocalNet (LanState(..), NetInfo(..), showIPv4)
import UmbraVox.TUI.RuntimeNetwork (connectNearby, syncListener)
import UmbraVox.TUI.RuntimeReach (toggleNearbyRequests)
import UmbraVox.TUI.RuntimeSettings (toggleMDNSSetting)
import UmbraVox.TUI.Types

pageSize :: Int
pageSize = 4

openNearby :: AppState -> IO ()
openNearby st = listView st 0

-- | The ID as shown: its first 16 hex digits.
shortId :: BS.ByteString -> String
shortId = concatMap hex . BS.unpack . BS.take 8
  where
    hex w = [intToDigit (fromIntegral w `div` 16), intToDigit (fromIntegral w `mod` 16)]

whereOn :: NetInfo -> String
whereOn n = "On " ++ take 15 (niInterface n) ++ ", address " ++ showIPv4 (niAddress n)

listView :: AppState -> Int -> IO ()
listView st page = do
    let cfg = asConfig st
    on <- readIORef (cfgMDNSEnabled cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    offline <- readIORef (cfgOffline cfg)
    peers <- nearbyPeers cfg
    view <- readIORef (lanView (cfgLan cfg))
    left <- nearbyRemaining cfg
    let (page', shown) = paged pageSize page peers
        blocked
            | offline = Just "You are offline: go online first."
            | relayOnly = Just "Relay-only is on: no local network is used."
            | otherwise = Nothing
        offBody =
            [ either id (const "Find Nearby is off.") view
            , ""
            , "When on, your local network sees your address,"
            , "your port, a random ID and that you run UmbraVOX."
            , "The ID is new at each start of Find Nearby."
            , "A port other than the default can identify you"
            , "again. No name and no key is announced." ]
        onBody =
            [ "Find Nearby is on. Found: " ++ show (length peers) ++ " (none verified)"
            , maybe "" whereOn (either (const Nothing) id view)
            , "" ]
            ++ (if null shown then ["No one yet. Wait a moment, then Refresh."]
                else [ show n ++ ". ID " ++ shortId (mdnsPubkey p) | (n, p) <- shown ])
            ++ [ "" ]
            ++ if left > 0
                then [ "Nearby requests: ON, " ++ timeLeft left ++ " left."
                     , "Devices here can ask, get your identity and"
                     , "know you again." ]
                else [ "Nearby requests: OFF (on lasts 10 minutes)." ]
        toggle = do
            toggleMDNSSetting st
            void (syncListener st "settings")
            listView st 0
        nearbyRequests = do
            toggleNearbyRequests st
            listView st page'
        actions
            | not on = [ ("Turn on", toggle) ]
            | otherwise =
                [ ("View " ++ show n, peerView st (mdnsPubkey p, mdnsIP p)) | (n, p) <- shown ]
                ++ pageButtons pageSize page' (length peers) (listView st)
                ++ [ ("Refresh", listView st page'), ("Turn off", toggle)
                   , ("Nearby requests: turn " ++ (if left > 0 then "off" else "on"), nearbyRequests) ]
    showModal st $ case blocked of
        Just why -> plainModal "nearby-blocked" "Find Nearby" [why] []
        Nothing -> plainModal ("nearby-" ++ show on ++ show page') "Find Nearby"
            (if on then onBody else offBody) actions

-- | The peer with this ID at this address, if it is still listed (an ID
-- may be announced from more than one).
listed :: AppState -> (BS.ByteString, String) -> IO (Maybe MDNSPeer)
listed st key = find ((== key) . (\p -> (mdnsPubkey p, mdnsIP p))) <$> nearbyPeers (asConfig st)

gone :: AppState -> IO ()
gone st = do
    listView st 0
    setStatus st "That ID is not announced any more: nothing was sent"

peerView :: AppState -> (BS.ByteString, String) -> IO ()
peerView st key@(ident, _) = listed st key >>= maybe (gone st) view
  where
    view p = showModal st (plainModal ("nearby-peer-" ++ shortId ident) "Nearby User"
        [ "ID: " ++ shortId ident ++ " (random)"
        , "At: " ++ safeText 40 (mdnsIP p) ++ " port " ++ show (mdnsPort p)
        , ""
        , "Not known: name, fingerprint, who this is."
        , "Anyone on your network can announce an ID."
        , "They must turn on nearby requests, or your"
        , "request will fail."
        , ""
        , "Send Request shows your identity to whoever"
        , "answers there. Compare theirs before you trust."
        , nameAfterAccept ]
        [ ("Send Request", send), ("Back", listView st 0) ])
    -- Checked again when pressed: the address is the one announced now.
    send = listed st key >>= maybe (gone st) (\p -> do
        leaveModal st
        connectNearby st ident (mdnsIP p) (mdnsPort p))
