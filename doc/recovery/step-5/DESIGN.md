# Step 5: always-on privacy measures and "More privacy" (design draft of the lead, 2026-12-29)

## 1. Always on (D25-72)
- Every frame of a chat (text, acknowledgement, keepalive, notices) waits a random time of 0 to 2 s, drawn anew,
  in one queue per chat, so the order stays. One writer per chat takes from it. Quit, Offline, lock: the queue is dropped
  and the messages in it are shown as not sent, never as sent.
- An acknowledgement waits too: its time otherwise tells the distance and that somebody is there.
- Sizes: classes 256, 512, 1024 stay; a short text, an acknowledgement and a keepalive are one size already.
- Relays of the two sides in different networks: done in step 4.

## 2. "More privacy" (D25-73), off at first
- **Pace:** per chat one frame at each tick of a fixed schedule, always class 256 (495 bytes on the wire), whether something waits or not. An
  empty tick sends a filler: a control payload that the receiver drops after decryption. The schedule never depends on
  the queue, on typing or on what arrives; a missed tick (sleep, stall) is not made up for in a burst.
- **Longer texts** are cut into parts of one tick each (new control payload: message number, part, count, bytes;
  bounded, one message at a time, all parts or nothing). Today's one frame of the text's size would show it.
- **The other direction:** what arrives here is as visible as what leaves. The app asks the contact's app to keep the
  same pace while the switch is on (a control payload; the contact's app may refuse when its own limits forbid it).
- **Online status is not hidden** (D25-107): only the other app could keep it. The draft still holds the code for it.
- Helping others is off while it is on (already so).
- The state shown is true: "steady" only when both directions are paced.

## 3. What it does not do
Hide that UmbraVOX runs, that a chat is open, or how many; protect from two relays together over a long time, or from
somebody who sees the start and end of connections. A first connect and a reconnect are visible.

## 4. Open: numbers (measure before setting)
Load per chat and day at the chosen tick, against the limits of a home helper (1 GiB a day in all, 100 MiB for one
address, both ways counted twice). Owner: pace against cost.

Computed (495 bytes a tick, class 256): every 5 s 8.6 MB a day one way, 17 MB both ways, 34 MB counted at each helper
(in and out); every 10 s half of it. Class 512 costs 1.5 times as much. A home helper's 100 MiB for one address then
carries 2 such chats at 5 s beside the rest, its 1 GiB about 29. A text of 200 bytes fits one tick; 1000 bytes take 5.

## 5. Tests
Pure schedule with an injected clock and random source: tick times identical with an empty and a full queue; sizes
identical; order kept; parts joined, refused when out of order, too many or too large; dropped queue shown as not
sent; filler never shown, never acknowledged, never a sign in the title; a contact that does not pace is shown as such.
