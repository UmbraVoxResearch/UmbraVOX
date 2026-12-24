-- SPDX-License-Identifier: Apache-2.0
-- | Bootstrap Peers and Relays (F2; UX contract section 3): the imported
-- lists with a tick per peer and relay, typed nodes, the user's relays.
-- Every action reads the store again and finds its list by signer and bytes,
-- or its node or relay by value, never by a list position.
module UmbraVox.TUI.BootstrapScreen
    ( openBootstrap
    , offerBootstrapNode
    ) where

import Data.Bits (complementBit, testBit)
import Data.ByteString (ByteString)
import Data.IORef (readIORef, writeIORef)

import UmbraVox.App.Connectivity (internetState, netStateText)
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapStore
import UmbraVox.Identity.BootstrapTrust
import UmbraVox.Identity.Store (IdentityStore, identityStoreBootstrap, identityStoreChangeBootstrap)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..), parseRelayEntry, renderRelayEntry)
import UmbraVox.TUI.BootstrapApply (applyBootstrapChange)
import UmbraVox.TUI.BootstrapImport (askImport)
import UmbraVox.TUI.BootstrapView
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.RuntimeRelay (applyRelaySetting)
import UmbraVox.TUI.Types

openBootstrap :: AppState -> IO ()
openBootstrap st = mainView st []

-- | After the user switched discovery on: when there is no node at all, say
-- so and offer to add one.
offerBootstrapNode :: AppState -> IO ()
offerBootstrapNode st = whenOpen st $ do
    let cfg = asConfig st
    on <- readIORef (cfgDHTEnabled cfg)
    configured <- readIORef (cfgDHTBootstrapNodes cfg)
    dns <- readIORef (cfgDHTBootstrapDNS cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    state <- maybe (pure emptyBootstrap) identityStoreBootstrap mStore
    now <- nowSeconds
    opts <- currentOptions
    let none = null configured && dns == Nothing && null (bsTyped state)
            && null (fst (tickedEntries now state))
    if on && none && optDHTBootstrapNode opts /= Just True
        then mainView st ["Discovery is on but there is no node to start from."]
        else pure ()

mainView :: AppState -> [String] -> IO ()
mainView st notes = whenOpen st $ do
    let cfg = asConfig st
    mStore <- readIORef (cfgIdentityStore cfg)
    state <- maybe (pure emptyBootstrap) identityStoreBootstrap mStore
    relays <- length <$> readIORef (cfgRelayEntries cfg)
    nodes <- length <$> readIORef (cfgDHTBootstrapNodes cfg)
    on <- readIORef (cfgDHTEnabled cfg)
    offline <- readIORef (cfgOffline cfg)
    mode <- currentReachMode cfg
    internet <- internetState cfg
    now <- nowSeconds
    let statuses = map (listStatus now . slManifest) (bsLists state)
        empty = null (bsLists state) && null (bsTyped state) && relays == 0 && nodes == 0
        warning
            | ListExpired `elem` statuses =
                [ "A list EXPIRED: its nodes are not used."
                , "Import a newer link, or add a node." ]
            | ListExpiresSoon `elem` statuses =
                [ "A list expires within 14 days: import a newer"
                , "link from its signer, or add a node." ]
            | otherwise = []
        reach
            | offline = "You are offline: changes are stored only."
            | mode == Penumbra = "Relay-only: no discovery; ticked relays are used."
            | on = "Internet discovery: " ++ netStateText internet
            | otherwise = "Discovery is off: no list node is contacted."
        body = notes
            ++ [ "Lists: " ++ show (length (bsLists state)) ++ "   Typed nodes: "
                 ++ show (length (bsTyped state)) ++ "   Your relays: " ++ show relays
               , reach ]
            ++ warning
            ++ (if empty then [ "Nothing here yet. The project publishes no"
                              , "public list: import a link someone gave you,"
                              , "or add one node or relay by hand." ] else [])
    showModal st (plainModal "boot-main" "Bootstrap Peers and Relays" body
        [ ("Import Link", askImport st (openBootstrap st)), ("Lists", listsView st 0)
        , ("Add Node", askNode st), ("Add Relay", askRelay st)
        , ("Nodes and Relays", manualView st 0) ])

-- Lists ---------------------------------------------------------------------

listsView :: AppState -> Int -> IO ()
listsView st page = withStore st $ \_ state -> do
    now <- nowSeconds
    let (page', shown) = paged 4 page (bsLists state)
    rows <- mapM (row now) shown
    let body
            | null (bsLists state) =
                [ "No list imported.", "", "Import a link you were given, or add a", "node or relay by hand." ]
            | otherwise = "Imported lists (signer, expiry):" : "" : rows
        actions =
            [ ("View " ++ show n, listView st (mfSigner (slManifest l)) (slBytes l) 0) | (n, l) <- shown ]
            ++ pageButtons 4 page' (length (bsLists state)) (listsView st)
            ++ [ ("Back", openBootstrap st) ]
    showModal st (plainModal ("boot-lists-" ++ show page') "Bootstrap Lists" body actions)
  where
    row now (n, l) = do
        let m = slManifest l
        short <- signerShort (mfSigner m)
        let note = case listStatus now m of
                ListExpired -> " EXPIRED"
                ListExpiresSoon -> " expires soon"
                ListValid -> ""
        pure (show (n :: Int) ++ ". " ++ short ++ "  " ++ dayOf (mfExpires m) ++ note)

-- | Run @act@ on the list as it was shown; else nothing is done.
withList :: AppState -> ByteString -> ByteString -> (IdentityStore -> StoredList -> IO ()) -> IO ()
withList st signer bytes act = withStore st $ \store state ->
    case [ l | l <- bsLists state, mfSigner (slManifest l) == signer, slBytes l == bytes ] of
        (l : _) -> act store l
        [] -> do
            listsView st 0
            setStatus st "That list changed or is gone: nothing was done"

listView :: AppState -> ByteString -> ByteString -> Int -> IO ()
listView st signer bytes page = withList st signer bytes $ \_ l -> do
    now <- nowSeconds
    short <- signerShort signer
    let m = slManifest l
        entries = [ ("Peer", e, testBit (slPeerTicks l) i, Left i) | (i, e) <- zip [0 ..] (mfPeers m) ]
            ++ [ ("Relay", e, testBit (slRelayTicks l) i, Right i) | (i, e) <- zip [0 ..] (mfRelays m) ]
        (page', shown) = paged 3 page entries
        status = case listStatus now m of
            ListExpired -> "EXPIRED: not used. Import a newer link."
            ListExpiresSoon -> "Expires within 14 days: import a newer link."
            ListValid -> "Only ticked entries are used."
        body =
            [ "Signer " ++ short ++ " (not checked by anyone)"
            , "Issued " ++ dayOf (mfIssued m) ++ ", expires " ++ dayOf (mfExpires m)
            , status ]
            ++ concat [ entryRows n t kind e | (n, (kind, e, t, _)) <- shown ]
        actions =
            [ ((if t then "Untick " else "Tick ") ++ show n, toggle st signer bytes at page')
            | (n, (_, _, t, at)) <- shown ]
            ++ pageButtons 3 page' (length entries) (listView st signer bytes)
            ++ [ ("Remove List", confirmRemoveList st signer bytes), ("Back", listsView st 0) ]
    showModal st (plainModal ("boot-list-" ++ short ++ "-" ++ show page') "Bootstrap List" body actions)

toggle :: AppState -> ByteString -> ByteString -> Either Int Int -> Int -> IO ()
toggle st signer bytes at page = withList st signer bytes $ \store _ -> do
    let flipped l
            | mfSigner (slManifest l) /= signer || slBytes l /= bytes = l
            | otherwise = case at of
                Left i -> l { slPeerTicks = complementBit (slPeerTicks l) i }
                Right i -> l { slRelayTicks = complementBit (slRelayTicks l) i }
    changed st store (\s -> Just s { bsLists = map flipped (bsLists s) }) (listView st signer bytes page)

confirmRemoveList :: AppState -> ByteString -> ByteString -> IO ()
confirmRemoveList st signer bytes = withList st signer bytes $ \_ _ -> do
    short <- signerShort signer
    showModal st (plainModal ("boot-remove-" ++ short) "Remove List"
        [ "Remove the list of signer " ++ short ++ "?"
        , "No new connection uses its peers and relays."
        , "An open chat through one stays until it ends."
        , "An older list of that signer could then be"
        , "imported again later." ]
        [ ("Remove now", removeListNow st signer bytes), ("Back", listView st signer bytes 0) ])

removeListNow :: AppState -> ByteString -> ByteString -> IO ()
removeListNow st signer bytes = withList st signer bytes $ \store _ ->
    changed st store (Just . removeList signer) (listsView st 0)

-- | Save, act at once, redraw.
changed :: AppState -> IdentityStore -> (BootstrapState -> Maybe BootstrapState) -> IO () -> IO ()
changed st store f redraw = do
    r <- identityStoreChangeBootstrap store f
    case r of
        Left e -> redraw >> setStatus st ("Not changed: " ++ show e)
        Right () -> do
            applyBootstrapChange st
            redraw

-- Typed nodes and relays ------------------------------------------------------

manualView :: AppState -> Int -> IO ()
manualView st page = whenOpen st $ do
    let cfg = asConfig st
    mStore <- readIORef (cfgIdentityStore cfg)
    state <- maybe (pure emptyBootstrap) identityStoreBootstrap mStore
    relays <- readIORef (cfgRelayEntries cfg)
    nodes <- readIORef (cfgDHTBootstrapNodes cfg)
    let items =
            [ ("Node " ++ hostPort (enHost e) (fromIntegral (enPort e)), Just (confirmRemoveNode st e))
            | e <- bsTyped state ]
            ++ [ ("Relay " ++ hostPort (reHost r) (rePort r), Just (confirmRemoveRelay st r)) | r <- relays ]
            ++ [ ("Configured node " ++ safeText 48 (takeWhile (/= '#') n), Nothing) | n <- nodes ]
        (page', shown) = paged 6 page items
        body
            | null items = [ "No node or relay added by hand." ]
            | otherwise = [ show n ++ ". " ++ text | (n, (text, _)) <- shown ]
        actions =
            [ ("Remove " ++ show n, act) | (n, (_, Just act)) <- shown ]
            ++ pageButtons 6 page' (length items) (manualView st)
            ++ [ ("Back", openBootstrap st) ]
    showModal st (plainModal ("boot-manual-" ++ show page') "Nodes and Relays" body actions)

confirmRemoveNode :: AppState -> Entry -> IO ()
confirmRemoveNode st e = whenOpen st $
    showModal st (plainModal "boot-remove-node" "Remove Node"
        [ "Remove the node " ++ hostPort (enHost e) (fromIntegral (enPort e)) ++ "?" ]
        [ ("Remove now", withStore st $ \store _ ->
              changed st store (Just . removeTyped e) (manualView st 0))
        , ("Back", manualView st 0) ])

confirmRemoveRelay :: AppState -> RelayEntry -> IO ()
confirmRemoveRelay st r = whenOpen st $
    showModal st (plainModal "boot-remove-relay" "Remove Relay"
        [ "Remove the relay " ++ hostPort (reHost r) (rePort r) ++ "?" ]
        [ ("Remove now", setRelays st (filter (/= r)) (manualView st 0)), ("Back", manualView st 0) ])

setRelays :: AppState -> ([RelayEntry] -> [RelayEntry]) -> IO () -> IO ()
setRelays st f redraw = whenOpen st $ do
    let cfg = asConfig st
    mIk <- readIORef (cfgIdentity cfg)
    case mIk of
        Nothing -> setStatus st "No identity yet: nothing changed"
        Just ik -> do
            relays <- readIORef (cfgRelayEntries cfg)
            redraw
            applyRelaySetting st ik (concatMap ((++ ",") . renderRelayEntry) (f relays))
            redraw

ask :: AppState -> String -> (RelayEntry -> IO ()) -> IO ()
ask st title use = whenOpen st $ do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $ DlgPrompt title $ \raw -> whenOpen st $
        case parseRelayEntry (filter (/= ' ') raw) of
            Just r -> use r
            Nothing -> openBootstrap st >> setStatus st "Not host:port#key (64 hex digits): nothing added"

askNode :: AppState -> IO ()
askNode st = ask st "Add node: host:port#key" $ \r -> withStore st $ \store state -> do
    let e = Entry (reHost r) (fromIntegral (rePort r)) (reKey r) ""
    case addTyped e state of
        Nothing -> openBootstrap st >> setStatus st "That node cannot be added (address or limit)"
        Just _ -> changed st store (addTyped e) (openBootstrap st >> setStatus st "Node added")

askRelay :: AppState -> IO ()
askRelay st = ask st "Add relay: host:port#key" $ \r ->
    setRelays st (\old -> filter (/= r) old ++ [r]) (openBootstrap st)
