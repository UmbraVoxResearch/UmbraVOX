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
-- * Acceptance notice, @0xFF "UVRA" 0x01 capability(32)@ (MVP-S04 and
--   MVP-S05, 2026-12-18; UVS-02/05): "I have accepted you, and this is the
--   presence capability I issue you" (the sender's
--   'UmbraVox.Identity.Pin.deriveInvitationCapability' for the receiver: the
--   receiver publishes its presence and parks at relays under it, the
--   sender looks it up; one direction per issuer, as with invitations).
--   Sent at the start of every session pinned to an accepted contact, so an
--   interrupted acceptance is reconciled at the next session with the exact
--   peer.  The receiver promotes its pending row of that exact pinned
--   identity to accepted (its own consent was the request it sent) and
--   keeps the capability for an accepted row only.  Exactly 38 bytes;
--   anything else is malformed.  Proposed wire value: T01/T03 review before
--   the wire is frozen.
module UmbraVox.Protocol.ControlPayload
    ( isControlPayload
    , sessionStartPayload
    , isSessionStart
    , isRelayNotice
    , encodeRelayNotice
    , decodeRelayNotice
    , isAcceptNotice
    , encodeAcceptNotice
    , decodeAcceptNotice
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

acceptNoticeTag :: ByteString
acceptNoticeTag = BS.pack [0xFF, 0x55, 0x56, 0x52, 0x41, 0x01]

isAcceptNotice :: ByteString -> Bool
isAcceptNotice = BS.isPrefixOf acceptNoticeTag

-- | An acceptance notice carrying the 32-byte capability we issue the peer.
encodeAcceptNotice :: ByteString -> Maybe ByteString
encodeAcceptNotice cap
    | BS.length cap == 32 = Just (acceptNoticeTag <> cap)
    | otherwise = Nothing

-- | The capability of a well-formed acceptance notice.
decodeAcceptNotice :: ByteString -> Maybe ByteString
decodeAcceptNotice bs
    | isAcceptNotice bs && BS.length bs == BS.length acceptNoticeTag + 32 =
        Just (BS.drop (BS.length acceptNoticeTag) bs)
    | otherwise = Nothing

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
