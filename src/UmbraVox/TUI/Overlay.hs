-- SPDX-License-Identifier: Apache-2.0
-- | The text and look of each dialog: what is drawn and what is clicked
-- come from the same lines.
module UmbraVox.TUI.Overlay
    ( overlayOf
    ) where

import Data.Maybe (isJust)
import UmbraVox.Edit.Markup (selectedLink)
import Data.IORef (readIORef)
import GHC.Clock (getMonotonicTime)

import UmbraVox.TUI.Dialog
import UmbraVox.TUI.FlowView (startOverlay)
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.SecretEntry (secretView)
import UmbraVox.TUI.Types

-- | The open dialog; 'Nothing' for a full view, which draws itself.
overlayOf :: AppState -> DialogMode -> IO (Maybe Overlay)
overlayOf st dlg = case dlg of
    DlgHelp -> plain "Help" helpOverlayLines
    DlgAbout -> plain "About UmbraVOX" aboutOverlayLines
    DlgKeys -> keysOverlayLines st >>= plain "Identity & Keys"
    DlgSettings -> settingsOverlayLines st >>= plain "Preferences"
    DlgNewConn -> plain "New Conversation" newConnOverlayLines
    DlgVerify -> verifyOverlayLines st >>= plain "Verify Keys"
    -- Red for the identity warning only.
    DlgModal m -> pure $ Just (Overlay (mdTitle m) (modalLines m)
        (if take 9 (mdId m) == "identity-" then 31 else 35) "Tab: choose  Enter: press  Esc: close")
    DlgRegenKey -> readIORef (asRegenCheckbox st) >>= regenKeyOverlayLines >>= red "Reset Identity"
    DlgExportWarn -> readIORef (asRegenCheckbox st) >>= red "Export Warning" . exportWarnOverlayLines
    DlgExportKeys -> exportKeysOverlayLines st >>= plain "Export Identity Keys"
    DlgPrivacy -> privacyOverlayLines st >>= plain "Privacy (F5)"
    DlgAnnouncedRelays -> announcedRelaysOverlayLines st >>= plain "Announced relays"
    DlgInsertLink -> do
        txt <- readIORef (asLinkText st)
        url <- readIORef (asLinkUrl st)
        focus <- readIORef (asLinkFocus st)
        existing <- isJust <$> (selectedLink <$> readIORef (asInputBuf st)
            <*> readIORef (asSelectionStart st) <*> readIORef (asInputCursor st))
        plain "Insert Link" (insertLinkOverlayLines existing txt url focus)
    DlgEmojiPicker -> do
        q <- readIORef (asEmojiSearch st)
        cat <- readIORef (asEmojiCategory st)
        page <- readIORef (asEmojiPage st)
        picker <- readIORef (asPicker st)
        plain "Emoji Picker" (emojiPickerOverlayLines picker q cat page)
    DlgBridgeSelect -> plain "Bridge Provider" bridgeSelectOverlayLines
    DlgBridgeAuth -> plain "Bridge Authentication" bridgeAuthOverlayLines
    DlgBridgeContacts -> plain "Bridge Contacts" bridgeContactsOverlayLines
    DlgPrompt title _ -> readIORef (asDialogBuf st) >>= plain title . promptOverlayLines title
    DlgGuide title lns -> plain title lns
    DlgPassphrase title _ -> do
        field <- secretView st
        plain title (passphraseOverlayLines title field)
    DlgFlow _ ref -> do
        now <- getMonotonicTime
        readIORef ref >>= fmap Just . startOverlay now
    DlgFull _ -> pure Nothing
  where
    plain title = pure . Just . overlay title
    red title lns = pure (Just (Overlay title lns 31 ""))
