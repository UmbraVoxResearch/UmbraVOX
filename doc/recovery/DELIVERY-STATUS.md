# Delivery status and message padding (L22-09, L22-10)

Status: design decided 2026-12-23 after three reviews (protocol security, privacy, usability); built the same
day (suites `tui-delivery`, `chat-wire`, `live-relay`). Two new wire values, open for the T01/T03 review before the wire is frozen. Requirement: FINISH-PRODUCTION-MVP.md section on the
route manager ("Only authenticated recipient acknowledgements mark delivered"), UAT-12, AT-09.

## Acknowledgement

1. **Identifier.** First 16 bytes of `SHA-256("UmbraVOX-delivery-v1" || frame)`, the ratchet frame (`encodeWire`)
   exactly as sent and received, without the outer length. The sender registers it as waiting before the frame is
   written, in a table that belongs to the session. It is never logged: a relay can compute it too.
2. **Payload.** `FF 55 56 44 41 01 || n || id*n`, n = 1 to 16, length exactly 7 + 16n; anything else is ignored whole.
3. **What is acknowledged.** Only a text that was decrypted, is valid and visible (not blank or invisible only, not a
   placeholder for something we did not show), and was put into the conversation. Never a control payload.
4. **When.** A sender of its own per session collects ids and sends them together after a random 0.2 to 1.0 s, at most
   16 in one payload. A blocked or failed send never stops the receiver.
5. **Requests.** Nothing is acknowledged before Accept. On Accept the acceptance notice goes first, then the ids of the
   held messages that are shown. Whether a message is held or shown is decided in one step with Accept. Messages
   dropped over the limit, Decline, Block and expiry: never.
6. **Sender's states**, in memory, per message:
   - `waiting`: not sent yet; `not sent`: the session ended before it left the device;
   - `sent`: written to the connection; `delivered`: acknowledged in this session;
   - `delivery unknown`: the session ended without an acknowledgement.
   The final states follow from the session being over, whichever way it ended. At most 256 ids wait per session; the
   oldest become `delivery unknown`. Unknown, repeated or foreign ids change nothing. Nothing is sent again by itself.
7. **Screen.** `[14:05] You (delivered): text`, on every own line, drawn outside the text and its markup. None in
   Private Notes, on peer lines or on loaded lines. The state is kept in the entry's type, never read from the text.
8. **Texts.**
   - Help: `waiting: not sent yet. It goes when the connection is ready.` / `sent: on its way. Their app has not
     answered yet.` / `delivered: their app added it to the conversation. It does not mean they read it.` / `not sent:
     it never left this device.` / `delivery unknown: the connection ended first. It may or may not have arrived.`
   - After a session ends with such messages: `Some messages may not have arrived. UmbraVOX will not send them again.`
   - Refused at once: `Not sent: NAME is not connected. Your text is still in the box.`
   - Quit with messages waiting or sent: `Some messages are not confirmed as delivered. Quit anyway?` Lock never asks.
9. **Not in the MVP:** sending again, read receipts, a setting that switches acknowledgements off.

## Padding

Finding: a live frame is 92 bytes plus the exact length of the payload, so a relay or an observer sees the length of
every message, and would recognise every acknowledgement. `padToBucket` is not on this path.

Decision: the encrypted payload carries its true length and is padded with zero bytes so that the plaintext is 256,
512 or 1024 bytes, above that a multiple of 1024; the same for texts and control payloads. The receiver checks the
length and the zero bytes and refuses anything else. A version mark refuses a peer without padding clearly at the
handshake. Since 2026-12-29 every frame is 160 bytes longer (the post-quantum field of 156 bytes and the epoch in the
header), whatever it carries. What remains visible: the size class, the time and the direction of every frame. An acknowledgement can
still be guessed from its timing.

## Tests

Acknowledgement dropped, repeated, unknown, malformed, from another session with the same peer, arriving at once;
control, blank, invalid and placeholder texts not acknowledged; request accepted, declined, and accepted while a
message arrives; queued message of the responder; every way a session can end; both sides sending at once; equal frame
size for an acknowledgement and a short text; wrong padding refused; an acknowledgement for an older line redraws it;
a long rich-text message keeps its state at 80x24.
