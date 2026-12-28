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
--   the identity store ('UmbraVox.Identity.Pin.encodeInvRelays'); a count
--   of 0 says we wait at none.  Decoding is strict: more than
--   'UmbraVox.Identity.Pin.invitationMaxRelays' relays, a malformed relay
--   or trailing bytes refuse the whole notice.
-- * Acceptance notice, @0xFF "UVRA" 0x01 capability(32)@ (MVP-S04 and
--   MVP-S05, 2026-12-18; UVS-02/05): "I have accepted you, and this is the
--   presence capability I issue you" (the sender's
--   'UmbraVox.Identity.Pin.deriveInvitationCapability' for the receiver: the
--   receiver publishes its presence and parks at relays under it, the
--   sender looks it up; one direction per issuer).
--   Sent at the start of every session pinned to an accepted contact, so an
--   interrupted acceptance is reconciled at the next session with the exact
--   peer.  The receiver promotes its pending row of that exact pinned
--   identity to accepted (its own consent was the request it sent) and
--   keeps the capability for an accepted row only.  Exactly 38 bytes;
--   anything else is malformed.  Proposed wire value: T01/T03 review before
--   the wire is frozen.
-- * Delivery acknowledgement, @0xFF "UVDA" 0x01 n(1) id(16)*n@ (L22-09):
--   n is 1 to 16 and the length exactly 7 + 16n; anything else is ignored
--   whole.  An id is
--   'UmbraVox.App.Delivery.messageId' of a text the receiver put into the
--   conversation.  Proposed wire value: T01/T03 review before the wire is
--   frozen.
-- * Name notice, @0xFF "UVDN" 0x01 len(1) name(len)@ (L22-22): the sender's
--   display name, 1 to 64 printable ASCII characters that
--   'UmbraVox.Identity.Pin.sanitizeDisplayName' leaves unchanged, the length
--   exactly 7 + len; anything else is dropped whole.  A claim, never an
--   identity.  Proposed wire value: T01/T03 review before the wire is
--   frozen.
--
-- * Keepalive, @0xFF "UVKA" 0x01@ (are you there) and @0x02@ (yes), nothing
--   after: sent in quiet sessions and answered by the peer
--   ("UmbraVox.App.KeepSession").
module UmbraVox.Protocol.ControlPayload
    ( isControlPayload
    , sessionStartPayload
    , isSessionStart
    , keepAlivePingPayload
    , keepAlivePongPayload
    , isKeepAlivePing
    , isKeepAlivePong
    , isRelayNotice
    , encodeRelayNotice
    , decodeRelayNotice
    , isAcceptNotice
    , encodeAcceptNotice
    , decodeAcceptNotice
    , isDeliveryAck
    , maxAckIds
    , deliveryIdSize
    , encodeDeliveryAck
    , decodeDeliveryAck
    , isNameNotice
    , encodeNameNotice
    , decodeNameNotice
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8

import UmbraVox.Identity.Pin
    (InvRelay, encodeInvRelays, invitationMaxNameLength, parseInvRelays, sanitizeDisplayName)

isControlPayload :: ByteString -> Bool
isControlPayload bs = BS.take 1 bs == BS.singleton 0xFF

sessionStartPayload :: ByteString
sessionStartPayload = BS.pack [0xFF, 0x55, 0x56, 0x53, 0x53, 0x01]

isSessionStart :: ByteString -> Bool
isSessionStart = (== sessionStartPayload)

keepAlivePingPayload, keepAlivePongPayload :: ByteString
keepAlivePingPayload = BS.pack [0xFF, 0x55, 0x56, 0x4B, 0x41, 0x01]
keepAlivePongPayload = BS.pack [0xFF, 0x55, 0x56, 0x4B, 0x41, 0x02]

isKeepAlivePing, isKeepAlivePong :: ByteString -> Bool
isKeepAlivePing = (== keepAlivePingPayload)
isKeepAlivePong = (== keepAlivePongPayload)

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

deliveryAckTag :: ByteString
deliveryAckTag = BS.pack [0xFF, 0x55, 0x56, 0x44, 0x41, 0x01]

maxAckIds, deliveryIdSize :: Int
maxAckIds = 16
deliveryIdSize = 16

isDeliveryAck :: ByteString -> Bool
isDeliveryAck = BS.isPrefixOf deliveryAckTag

encodeDeliveryAck :: [ByteString] -> Maybe ByteString
encodeDeliveryAck ids
    | null ids || length ids > maxAckIds || any ((/= deliveryIdSize) . BS.length) ids = Nothing
    | otherwise = Just (deliveryAckTag <> BS.singleton (fromIntegral (length ids)) <> BS.concat ids)

decodeDeliveryAck :: ByteString -> Maybe [ByteString]
decodeDeliveryAck bs
    | not (isDeliveryAck bs) || BS.length bs < 7 = Nothing
    | n < 1 || n > maxAckIds || BS.length body /= n * deliveryIdSize = Nothing
    | otherwise = Just [ BS.take deliveryIdSize (BS.drop (i * deliveryIdSize) body) | i <- [0 .. n - 1] ]
  where
    n = fromIntegral (BS.index bs 6) :: Int
    body = BS.drop 7 bs

nameNoticeTag :: ByteString
nameNoticeTag = BS.pack [0xFF, 0x55, 0x56, 0x44, 0x4E, 0x01]

isNameNotice :: ByteString -> Bool
isNameNotice = BS.isPrefixOf nameNoticeTag

encodeNameNotice :: String -> Maybe ByteString
encodeNameNotice name
    | sanitizeDisplayName name /= Just name = Nothing
    | otherwise = Just (nameNoticeTag <> BS.singleton (fromIntegral (length name)) <> C8.pack name)

decodeNameNotice :: ByteString -> Maybe String
decodeNameNotice bs
    | not (isNameNotice bs) || BS.length bs < 7 = Nothing
    | n < 1 || n > invitationMaxNameLength || BS.length body /= n = Nothing
    | sanitizeDisplayName name /= Just name = Nothing
    | otherwise = Just name
  where
    n = fromIntegral (BS.index bs 6) :: Int
    body = BS.drop 7 bs
    name = C8.unpack body
