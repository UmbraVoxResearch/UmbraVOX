-- SPDX-License-Identifier: Apache-2.0
-- | Import of a bootstrap list: paste the link, see the preview, choose.
-- Nothing is stored or contacted before the user chooses; a new signer needs
-- the explicit "Trust and Import".
module UmbraVox.TUI.BootstrapImport
    ( askImport
    , previewLink
    ) where

import Data.Bits (complementBit, testBit)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.IORef (writeIORef)
import Data.List (dropWhileEnd)
import Data.Word (Word16, Word8)

import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapStore
import UmbraVox.Identity.BootstrapTrust
import UmbraVox.Identity.Link (LinkKind(..), cleanPastedLink, decodeLinkAs)
import UmbraVox.Identity.Store (identityStoreChangeBootstrap)
import UmbraVox.TUI.BootstrapApply (applyBootstrapChange)
import UmbraVox.TUI.BootstrapView
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.Types

data Preview = Preview
    { pvBytes  :: !ByteString
    , pvList   :: !Manifest
    , pvPeers  :: !Word16
    , pvRelays :: !Word8
    }

-- | Ask for the link; @back@ redraws the screen it was opened from.
askImport :: AppState -> IO () -> IO ()
askImport st back = whenOpen st $ do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $
        DlgPrompt "Import list: paste a bootstrap link" (previewLink st back . trim)
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

previewLink :: AppState -> IO () -> String -> IO ()
previewLink st back raw = withStore st $ \_ state ->
    case decodeLinkAs LinkBootstrap (cleanPastedLink raw) of
        Left _ -> refused st back "Not a bootstrap link (umbravox://bootstrap#...)."
        Right bytes -> decodeManifest bytes >>= \r -> case r of
            Left ManifestBadSignature -> refused st back "The signature does not match."
            Left _ -> refused st back "The list is not well formed."
            Right m -> do
                now <- nowSeconds
                case checkImport now (trustedOf state) m of
                    Left why -> refused st back (refusalText why)
                    Right SameList -> refused st back "That list is already imported."
                    Right NewSigner | length (bsLists state) >= maxSignerLists ->
                        refused st back (refusalText TooManySigners)
                    Right _ -> showPreview st back (initial state bytes m) 0

-- | Ticks of the preview: the default ones; an entry already listed by this
-- signer keeps the user's choice; a new relay is unticked.
initial :: BootstrapState -> ByteString -> Manifest -> Preview
initial state bytes m = Preview bytes m peers relays
  where
    old = [ l | l <- bsLists state, mfSigner (slManifest l) == mfSigner m ]
    was pick ticks e = [ testBit (ticks l) i | l <- old, (i, o) <- zip [0 ..] (pick (slManifest l))
                                             , sameAddress o e, enKey o == enKey e ]
    bits pick ticks fallback es = sum
        [ 2 ^ i | (i, e) <- zip [0 :: Int ..] es
                , case was pick ticks e of (t : _) -> t
                                           [] -> fallback i ]
    peers = bits mfPeers (fromIntegral . slPeerTicks :: StoredList -> Integer)
                (testBit (defaultPeerTicks m)) (mfPeers m)
    relays = bits mfRelays (fromIntegral . slRelayTicks :: StoredList -> Integer)
                (const False) (mfRelays m)

refusalText :: ImportRefusal -> String
refusalText why = case why of
    ListIsExpired -> "The list has expired: ask for a newer one."
    IssuedInFuture -> "The list is dated in the future: check this computer's clock."
    OlderSequence -> "Older than the list of this signer you already have."
    ConflictingContent -> "Same number as the list you have, but other content."
    SignerNotTrusted -> "The signer is not trusted."
    TooManySigners -> "Lists of 4 signers are kept: remove one first."

refused :: AppState -> IO () -> String -> IO ()
refused st back why = showModal st (plainModal "boot-refused" "Not Imported"
    [ why, "Nothing was stored or contacted." ] [("Back", back)])

pageSize :: Int
pageSize = 3

showPreview :: AppState -> IO () -> Preview -> Int -> IO ()
showPreview st back pv page = withStore st $ \_ state -> do
    let m = pvList pv
        entries = [ ("Peer", e, testBit (pvPeers pv) i, Left i) | (i, e) <- zip [0 ..] (mfPeers m) ]
            ++ [ ("Relay", e, testBit (pvRelays pv) i, Right i) | (i, e) <- zip [0 ..] (mfRelays m) ]
        (page', shown) = paged pageSize page entries
        new = mfSigner m `notElem` map (mfSigner . slManifest) (bsLists state)
    short <- signerShort (mfSigner m)
    now <- nowSeconds
    let flipped (Left i) = pv { pvPeers = complementBit (pvPeers pv) i }
        flipped (Right i) = pv { pvRelays = complementBit (pvRelays pv) i }
        body =
            [ "Signer " ++ short ++ "  (number " ++ show (mfSequence m) ++ ")"
            , "Issued " ++ dayOf (mfIssued m) ++ ", expires " ++ dayOf (mfExpires m)
                ++ (if listStatus now m == ListExpiresSoon then " SOON" else "")
            , if new then "New signer. A valid signature is not trust."
                     else "Newer list of a signer you trust."
            , "Nothing is stored or contacted yet."
            , "A name is looked up by your system's name service,"
            , "an address is not." ]
            ++ concat [ entryRows n t kind e | (n, (kind, e, t, _)) <- shown ]
        actions =
            [ ((if t then "Untick " else "Tick ") ++ show n, showPreview st back (flipped at) page')
            | (n, (_, _, t, at)) <- shown ]
            ++ pageButtons pageSize page' (length entries) (showPreview st back pv)
            ++ [ (if new then "Trust and Import" else "Import", importNow st back pv), ("Back", back) ]
    showModal st (plainModal ("boot-preview-" ++ short ++ "-" ++ show page') "Import List" body actions)

importNow :: AppState -> IO () -> Preview -> IO ()
importNow st back pv = withStore st $ \store state -> do
    now <- nowSeconds
    let apply = importList now True (pvBytes pv) (pvList pv) (pvPeers pv, pvRelays pv)
    case apply state of
        Left why -> refused st back (refusalText why)
        Right _ -> do
            r <- identityStoreChangeBootstrap store (either (const Nothing) Just . apply)
            case r of
                Left e -> refused st back ("Not saved: " ++ show e)
                Right () -> do
                    applyBootstrapChange st
                    back
                    setStatus st "List imported"
