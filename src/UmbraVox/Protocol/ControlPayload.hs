-- SPDX-License-Identifier: Apache-2.0
-- | Control payloads inside a chat session (owner decisions 2026-12-17).
--
-- They travel as ordinary encrypted chat payloads, so the session's
-- authentication covers them, and they start with the byte @0xFF@, which
-- UTF-8 text never contains: typed text can never be taken for one.  A
-- receiver never shows a control payload; one it does not know is dropped.
--
-- * Session start, @0xFF "UVSS" 0x01@, nothing after: the initiator sends
--   it right after the handshake.  Receiving it runs the responder's first
--   DH ratchet step, so the responder can send (the WireGuard keepalive
--   rule; see 'UmbraVox.Crypto.Signal.DoubleRatchet.NoSendingChain').
-- * Relay notice, @0xFF "UVRL" 0x01 count(1) relay*@ (T04 item 5B): the
--   relays we wait at for the contact of this session, each as in
--   invitation version 3 ('UmbraVox.Identity.Pin.encodeInvRelays'); a count
--   of 0 says we wait at none.  Decoding is strict: more than
--   'UmbraVox.Identity.Pin.invitationMaxRelays' relays, a malformed relay
--   or trailing bytes refuse the whole notice.
module UmbraVox.Protocol.ControlPayload
    ( isControlPayload
    , sessionStartPayload
    , isSessionStart
    , isRelayNotice
    , encodeRelayNotice
    , decodeRelayNotice
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import UmbraVox.Identity.Pin (InvRelay, encodeInvRelays, parseInvRelays)

isControlPayload :: ByteString -> Bool
isControlPayload bs = BS.take 1 bs == BS.singleton 0xFF

sessionStartPayload :: ByteString
sessionStartPayload = BS.pack [0xFF, 0x55, 0x56, 0x53, 0x53, 0x01]

isSessionStart :: ByteString -> Bool
isSessionStart = (== sessionStartPayload)

relayNoticeTag :: ByteString
relayNoticeTag = BS.pack [0xFF, 0x55, 0x56, 0x52, 0x4C, 0x01]

isRelayNotice :: ByteString -> Bool
isRelayNotice = BS.isPrefixOf relayNoticeTag

encodeRelayNotice :: [InvRelay] -> Maybe ByteString
encodeRelayNotice [] = Just (relayNoticeTag <> BS.singleton 0)
encodeRelayNotice relays = (relayNoticeTag <>) <$> encodeInvRelays relays

decodeRelayNotice :: ByteString -> Maybe [InvRelay]
decodeRelayNotice bs
    | not (isRelayNotice bs) = Nothing
    | otherwise = case parseInvRelays (BS.drop (BS.length relayNoticeTag) bs) of
        Just (relays, rest) | BS.null rest -> Just relays
        _ -> Nothing
