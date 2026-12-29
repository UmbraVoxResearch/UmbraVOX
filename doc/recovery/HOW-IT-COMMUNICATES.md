# How everything communicates

2026-12-27. For a reader who is not a network specialist. It follows the approved plan (SIMPLE-START.md, decisions up
to D25-82, TWO-RELAYS.md section 0).

Every statement is marked:

- **EXISTS**: in the program today and covered by its tests.
- **STEP n**: planned for that step of the plan, not built.
- **OPEN**: the plan needs it, but no step names it yet (the third plan review gives the number, for example F3).

Two things to keep in mind throughout. **No outside experts have checked this program.** And everything that EXISTS
has been tested in a laboratory network only; the first trial over the real internet is step 0.

The steps: 0 two trials; 1 simple start with one relay; 2 two relays; 3 helping; 4 remaining screens and waiting
messages; 5 privacy switches and proxy.

---

## 1. The parts

| Part | What it is | What it stores | State |
|---|---|---|---|
| **App** | the program on your computer | on disk, one file locked with your passphrase: your identity keys, your contacts and their keys, blocked people, settings, known helpers. **Messages are kept in memory only and are gone when you quit** | EXISTS |
| **Contact** | another person's app whose keys yours has stored | the same on their side | EXISTS |
| **Relay** (also called **helper**) | a computer that can be reached from the internet and passes sealed packets between two apps that cannot reach each other. A relay is a helper seen from the user who uses it | on disk: its own key, nothing else. In memory, while a connection is open: the internet address of each connected app, the meeting points they wait at, counters for its limits. It keeps no messages and writes no addresses to a log | EXISTS as a program (`umbravox relay`) that the user must enter by hand. Found and used by itself: STEP 1. Run by ordinary users: STEP 3 |
| **Shared directory** (DHT) | a notice board that the helpers keep together. No one computer holds all of it | small sealed notes for about an hour: "contact X now waits at relay R" (readable only by that one contact), and "a relay with this key is at this address" (public) | EXISTS, switched off until the user turns it on. On by itself: OPEN (F5), belongs to step 3 |
| **Invitation** | a link you send to one person or several. Today it is called a contact card | it is text, stored where you send it. Contents in section 3 | EXISTS with addresses in it. With helpers instead of addresses: STEP 1 |
| **Entry code** | a short text that names one to four helpers, for somebody who knows no helper yet | text, from the project page or from anybody | STEP 1. A signed list of this kind EXISTS and can be reused (F1) |

**Why relays at all.** Most home computers cannot be called from outside: the home router lets connections out, not
in. Two such computers can only meet at a third one that can be called. That third one is the relay. Both apps
connect *out* to it; it joins the two connections.

```
   your app                relay                 friend's app
  (behind a router)   (can be reached)        (behind a router)
        |  ---- out ---->  |  <---- out ----  |
        |                  |                  |
        +====== sealed packets pass through ==+
```

**Keys, in one paragraph.** Every app makes its own secret keys at the first start and never sends them anywhere. The
matching public keys are what an invitation carries. A relay has a key too; an app talks to a relay only after the
relay has proved that key. (EXISTS)

---

## 2. First start and entry

### What happens on the screen

One screen: a name (filled in), a passphrase, "No outside experts have checked its security yet". Start. (STEP 1; today
there are several dialogs.)

At this point the app has made its keys and **has contacted nobody**. Nothing is opened, nothing is announced.
(STEP 1 as a rule; D25-81.)

### Way in A: with an entry code

```
 1. you paste the code            code = "helper H is at <address>, its key is K"
 2. your app --> H                opens a connection out to H
 3. H proves key K                your app checks it; a wrong key ends it here
 4. your app waits at H           so that people you invite can find you
 5. your app asks H: which other helpers do you know?      (OPEN, F3: this question does not exist yet)
```

| | |
|---|---|
| What H learns | your internet address, and when your app is running. Not your name, not your keys, not your contacts |
| A fake code | names helpers run by whoever made it. They learn the same as above, and they can answer step 5 with their own friends only. They cannot read messages or pretend to be a contact. **So take a code only from somebody you would trust with your address** (OPEN, F2: the plan does not yet say this on the screen) |
| An outdated code | no helper answers. The app can only say so, and you need a newer code (OPEN, F4b) |
| The period with one helper | every code names the same one helper, run by the owner. If it is off, nobody can start (D25-82) |

### Way in B: with a friend's link only

The link names the friend's helper. Your app uses it for two things: to reach the friend, and as a first helper of
its own until it knows another.

```
 1. you paste Anna's link
 2. your app --> Anna's helper H      (H proves its key)
 3. "connect me to the meeting point of this invitation"  -> you and Anna are joined (section 3)
 4. your app also waits at H, so that Anna can call you back later
 5. when your app learns a helper from another source, it moves there   (STEP 1 rule; needs F3)
```

The rule behind step 5 (D25-78): a helper that the person who invited you named is **never kept as your own for
good**, because if that person runs it, they would see your address for months. While it is the only one known, it
serves, and the app says so.

In the period with one helper, way A and way B lead to the same helper.

---

## 3. Inviting and the first connection

### What the link contains

| In the link | Why | State |
|---|---|---|
| your two public identity keys | so that the other app knows exactly whom to expect | EXISTS |
| the name you chose | shown to the other person | EXISTS |
| a random one-time secret (16 bytes) | proves "I hold this link" | EXISTS |
| dates: made on, valid until (7 days) | an old link stops working | EXISTS (the 7 days: STEP 1) |
| your helper or helpers: address and key | where to find you | STEP 1 |
| your signature over all of it | nobody can change a part without it showing | EXISTS |
| **not** your internet address | | STEP 1. Today the link can carry addresses. With "Invite directly" it still will, and both are told |

The label "For Anna" stays in your app and is not in the link.

### One person, connected at once

```
   Ben (invites)                    helper H                     Anna (invited)
   -------------                    --------                     --------------
1. waits at H under a meeting
   point made from the link    -->  "somebody waits at #7f.."
2. sends the link to Anna by mail, chat or on paper  - - - - - - - - - - - ->
3.                                                          pastes the link,
                                                            "Connect with Ben?"  yes
4.                                  <--  "join #7f.."  ---  connects out to H
5.  <======== H joins the two connections; from here it only passes sealed packets ========>
6.  <-- first packet: "I hold your link" (a check value made with the one-time secret)
    Without it Ben's app answers nothing at all.
7.  <=> key agreement: both apps make fresh shared keys; Anna's app checks that the
        other side really holds the keys named in the link.
8.  Ben's app: one-person link -> Anna is a contact at once; the link is used up.
9.  chat opens on both sides: "Not verified yet: compare the safety number."
```

Steps 1, 4 to 7 and 9 EXIST (with a relay entered by hand, and Ben accepting by hand). Step 8, accepting at once, is
STEP 1.

**Both must be online at the same moment.** No server keeps the request. If Ben's computer is off when Anna pastes
the link, her app has to keep trying until he is there (the plan should say so; review-plan-3, section 3).

### How each side proves itself

| | Proves | By |
|---|---|---|
| The helper | that it is the helper named | its key, before the app sends anything |
| Anna, to Ben | that she holds the link | the check value in her first packet |
| Ben, to Anna | that he holds the keys in the link | the key agreement fails otherwise |
| Anna, as a person | **nothing yet**. Ben's app learns her keys in this moment and remembers them. It cannot know whose hands the link was in | the safety number (below) |

### "Ask me first" and links for several people

- **Ask me first** (off for one person, on for several; D25-67): step 8 becomes "Ben sees a request with the name the
  other side typed, marked as not checked, and accepts, declines or blocks". Requests by hand EXIST.
- **Several people:** the same link works many times until it ends; each person is accepted by hand. Reusable links
  EXIST; at most 8 requests wait per link.

### What somebody who intercepts the link can do

| The interceptor | Result |
|---|---|
| only reads it | learns Ben's name, his public keys and his helpers. Can see whether somebody waits at the meeting point. Cannot read any chat |
| uses a one-person link before Anna | becomes Ben's contact under the label "Anna". The real Anna gets no answer; her app says that the link may have been used or Ben may be offline. Ben should be told that a second person tried (STEP 1, F12) |
| occupies the meeting point | Ben's requests are delayed. Nobody is impersonated |
| **replaces the link on its way with one of their own**, and uses the real one toward Ben | sits in the middle and reads everything. Neither app can notice this by itself |

### The safety number

Both apps show the same number, made from both people's identity keys. Compare it over another channel: in person,
or read it aloud on a phone call. If it is the same on both sides, nobody sits in the middle and the contact is the
person you meant. If it differs, stop. (EXISTS.) Until then the chat is marked "not verified".

Once a contact is stored, your app accepts only those exact keys for that contact, for good. A later change shows a
warning "Contact identity changed". (EXISTS.)

---

## 4. One message, from key press to the other screen

### The layers

Think of a letter in a sealed envelope, put into a second envelope for the courier.

```
   "see you at 8"
        |
  [1] filled up to a fixed size (256 or 512 bytes), so the length says little        EXISTS
        |
  [2] sealed for the friend: a new key for every message                             EXISTS
        |      only the two apps can open this
        |
  [3] sealed for the friend's relay  (step 2 only)                                   STEP 2
        |      only your app and the friend's relay can open this
        |
  [4] sealed for the relay your app is connected to                                  EXISTS
        |      only your app and that relay can open this
        v
   the internet
```

### Step 1: one relay

```
 your app ==[4]==> relay ==[4']==> friend's app          inside: [2], which the relay cannot open
```

1. You press Enter. The app fills the text up [1] and seals it [2].
2. It seals that again for the relay [4] and sends it out on the connection it already holds.
3. The relay opens [4], finds a sealed packet it cannot read, seals it for the friend's connection [4'] and sends it.
4. The friend's app opens [4'], then [2], and shows the text.
5. The friend's app sends a small sealed confirmation back the same way. Your screen marks the message as arrived;
   if nothing comes within 30 seconds it says that the message may not have arrived. (EXISTS)

### Step 2: two relays

```
 your app ==[4]==> your relay ==[3]==> friend's relay ==[4']==> friend's app
                   opens [4],          opens [3],
                   sees [3]            sees [2]
```

Your app first asks its own relay: "connect me to the relay with this address and key." Your relay does so only if
the other side proves that key. Then your app makes a second sealed connection *through* the first, to the friend's
relay, and names the meeting point only inside it.

### Who can open which layer

| Layer | Your app | Your relay | Friend's relay | Friend's app | Anybody else |
|---|---|---|---|---|---|
| [2] the message | yes | no | no | yes | no |
| [3] which meeting point is joined (step 2) | yes | no | yes | - | no |
| [4] the connection to your relay | yes | yes | - | - | no |
| the outside of the packets: size, time, the two addresses of each connection | | sees its own two connections | sees its own two | | your internet provider sees your side |

What the plan adds to this: a random delay of up to about 2 seconds per message and one size for short messages
(always on, STEP 5); with "More privacy", packets at a steady pace whether you type or not (STEP 5).

---

## 5. When things go wrong

| Situation | Today (EXISTS) | Planned |
|---|---|---|
| **The friend is offline** | the message cannot be sent | STEP 4: it waits in *your* app, marked as waiting, can be taken back, and goes out when both are online. No server keeps it. It is lost if you quit or lock fully; the quit question says so |
| **A connection drops** (router forgot it, sleep, Wi-Fi change) | nobody notices for up to an hour; the chat ends; you press Reconnect | STEP 1: a small sign of life every minute or so; a dead connection is noticed within about a minute; "Reconnecting..." in the same chat. To avoid two connections at once, the side whose key number is smaller dials first |
| **Your address changes** | as above | STEP 1: nothing to do. Your app always connects *out*; it notices the dead connection and dials the relay again from the new address |
| **Your relay disappears** | the chat ends; you enter another relay by hand | STEP 1: with one helper in the world, everything waits until it is back. STEP 2: your app knows two; it moves to the second, and your contacts try both because your invitation and your app's notices name both. A third is drawn only after 7 days away, at most one a day and three a month, so that nobody can push you onto a relay of theirs by knocking yours over |
| **A helper changes its address** | its entry is dead | STEP 3: the helper posts its new address on the directory, signed. Apps that lost it look it up. For that, every stored entry must also carry the key the note is filed under (OPEN, F4) |
| **Your contact moves to another relay while you chat** | their app tells yours inside the sealed chat (EXISTS) | the same |
| **Both changed everything while apart** | lost | STEP 3: each app posts a sealed note on the directory, "I now wait at relay R", under a label that changes every hour and that only the one contact can work out and open. That needs helpers in at least three different networks. **In a small network it does not work, and the way out is a new invitation.** The app says so |

What "waits" means: the app keeps trying by itself with growing pauses (2 seconds up to a minute). It never
silently takes a shorter or more open path: not one relay instead of two, and never a direct connection (section 0
of TWO-RELAYS).

---

## 6. Becoming a helper

Everything here is STEP 3, except the relay program itself, which EXISTS.

### How it starts

```
 day 1      your app is a client only. Nothing opened, nothing announced.
 later      the app notices: this computer can be reached from outside,
            or its router answers a request to open a port.
            (Finding this out needs a helper to try a connection back: OPEN, F16.)
 one message, once:
            "This computer can help others connect. Its internet address will
             then be public, and others can see when UmbraVOX runs here. A
             contact might work out that it is yours. It does not show your
             name or your messages. You can change this in Settings. If you
             switch it off later, others may still remember the address.
             (o) Help everyone   ( ) Off"
```

People whose computer cannot help (most, behind routers they do not control) are never asked.

### What a helper does, sees and keeps

| | |
|---|---|
| Does | lets apps wait at it; joins two connections; passes sealed packets. From step 2: connects onward to another helper when asked. Answers the directory's questions and holds its small notes |
| Sees | the internet address of every app connected to it and when; which waiting point is joined; how much flows. As a first relay (step 2): which other relay each of its users connects to. As a second relay: the first relay's address, not the user's |
| Never sees | message text, names, identity keys of strangers, anybody's contact list |
| Keeps | its own key, so that others recognise it after a restart. No log of addresses |
| Is exposed to | its address is public as a helper, for good. Its line and router carry other people's traffic within limits. From step 2 its address opens connections to other helpers that strangers name; only to public addresses that prove a helper key, never to anything else |

It runs as a separate process that cannot open your identity, contacts or chats, and it goes on while the app is
locked. Turning it off ends its connections.

### Limits

Per address, per connection and per day; your own use of the computer first, then contacts, then everybody alike.
Numbers are starting values from judgement and are measured in the test network before they are fixed. There is no
payment, no score and no ledger; people who cannot help are served like everybody else.

### How others learn of a helper

1. It posts a signed note on the directory: address and key, renewed every 15 minutes (EXISTS for the stand-alone
   relay, off by default).
2. Helpers tell the apps connected to them which others they know (OPEN, F3).
3. Somebody makes an entry code that names it and hands the code out, in public or privately. A helper can stay
   unannounced and be known by code only, for example where the public ones are blocked.

An app keeps about 20 helpers and draws its own among them, at most one candidate per network, and keeps the drawn
one for 60 to 120 days. Reason for keeping: each new draw is a new chance to land on a helper run by a spy.

### How the network lives without the first helper

```
 start:   [first helper, run by the owner]  <- every app                 one point; if it is off, nobody connects
 growth:  some users can be reached and say yes -> more helpers; apps learn of them and spread out
 test:    switch the first helper off for good, restart all apps:
          every app still knows other helpers -> contacts found again;
          a newcomer enters with a friend's link, which names the friend's helper
```

That test is the measure of the principle "all servers gone" (D25-69) and is run in the laboratory in step 3.
**Honest limits:** until others join, the first helper is a server in all but name. The network grows only if enough
users can be reached; nobody has measured how many can (step 0). Helpers that are laptops, off at night, carry less
than helpers that are always on; the same program can run without a screen on an always-on computer.

---

## 7. More privacy, the proxy, nearby, and "Invite directly"

| Feature | What it does | What it costs or shows | State |
|---|---|---|---|
| **Always on** | one size for short messages; a random delay; your relay and your friend's in different networks where possible; a separate, hourly changing meeting point per contact; extra meeting points and lookups that mean nothing (decoys) | up to about 2 s per message | fixed sizes, changing meeting points and decoys EXIST; delay and the rest STEP 5 |
| **More privacy** (one switch, off at first) | packets at a steady pace, real or empty, so that nobody sees *when* you write; your online status is shown to contacts as "unknown" | about 9 MB a day per connection; load on helpers. It does not hide you from somebody who watches large parts of the internet for long, and the switch says so | STEP 5 |
| **Proxy** (Advanced) | you give the address of a SOCKS5 proxy, for example a Tor you run yourself. Every connection then goes through it; if it is down the app waits and never goes around it | your relay sees the proxy's address, not yours. The app opens no port, does not help others, and nearby search is off. Shown as "Connected through your proxy", never as "anonymous". The friend needs no proxy | the proxy code EXISTS and is tested; nothing uses it yet. STEP 5 |
| **Find people nearby** (off at first) | finds apps on the same local network, also without internet; a request works for ten minutes after you switch it on | others on that network see that the app runs there | EXISTS |
| **Invite directly** | only when no helper can be reached and your computer can be reached itself: the link then carries your address, and the invited app connects straight to yours | **both see each other's internet address**, and both are told before it happens. If your address changes, a new invitation is needed | direct connections EXIST today; as the explicit exception STEP 1 (D25-78) |

Tor itself is not built in (D25-76).

---

## 8. Who learns what

"Address" = your internet address, which shows roughly where you are and who your provider is. "Who talks to whom" is
meant as addresses, never as names.

| Who | Step 1 (one relay) | From step 2 (two relays) |
|---|---|---|
| **Your contact** | your name, your messages, when you are online, which helper you use, your keys. Not your address | the same. With "More privacy": not when you are online. A rough hint of distance from response times |
| **Your own relay** | your address, when your app runs, when a chat starts and how much flows. Not the text, not your name | the same, and which *relay* each chat goes to. **Not your contact's address.** In a small network the relay nearly names the person |
| **Your contact's relay** | **your address and your contact's address**: it sees who talks to whom, when and how much. Not the text | your contact's address, and the address of your relay. **Not your address** |
| *With one helper in the world, the two rows above are the same machine, in both steps: it sees both addresses.* | | |
| **Other helpers** | nothing about you, unless your app asks them something | the same. A helper your app once tested as a spare has seen your address once |
| **Directory nodes** (they are helpers) | nothing: the directory is not used by itself yet | from step 3, when the directory is used by itself: the address of an app that asks them, and which changing labels it asks for. Not names, contacts or text. The publisher of a note is hidden from the nodes that store it when helpers in three networks exist (EXISTS) |
| **Your internet provider** | that you connect to helpers, when and how much; very probably that it is UmbraVOX. Not the text, not with whom | the same |
| **Somebody who reads an invitation on its way** | the inviter's name, public keys and helpers; can try to be first (section 3) | the same |
| **Somebody with your computer, app locked or closed** | that the program is there, its sealed file and its size. Nothing inside without the passphrase. No messages: they were never on disk | the same; from step 3 also that the computer is a helper |
| **Somebody with your computer, app open, or malicious software on it** | everything | everything |
| **Somebody watching much of the internet** | who talks to whom and when, by matching the timing of packets going into and out of relays | the same. Two relays, delay and steady traffic make it harder, not impossible |

If you help others (step 3): anybody can learn that UmbraVOX runs at your address.

---

## 9. How well each thing is protected

No promise here goes beyond what the project's own tests and proofs show. No outside expert has reviewed the design
or the code. Nothing has run on the real internet yet.

**Well protected, as far as the project's own evidence goes**

- The text of your messages, against relays, directory nodes, your provider and anybody on the line. Each message
  has its own key; keys of past messages are thrown away.
- The key agreement also uses a method meant to withstand future quantum computers (ML-KEM-768 together with
  X25519). The signatures do not.
- A stored contact cannot be replaced by somebody else without a warning.
- Your contact list and your identity are on no server. On your disk they are sealed with your passphrase; their
  safety there is as good as the passphrase.
- A stranger who probes your app or your meeting points gets no answer at all without a valid link or contact key.

**Partly protected**

- **Your address, from your contacts:** hidden as long as you never "Invite directly" and do not take your contact's
  own helper as yours.
- **Who talks to whom, from a single helper:** from step 2 and with two helpers that do not work together. Not in
  step 1, and not while one helper serves everybody.
- **When you are online:** hidden from contacts only with "More privacy"; never from your own relay.
- **The first contact:** safe against somebody who only listens. Against somebody who can replace the link, only
  after you compared the safety number.
- **Message sizes and times:** blurred by fixed sizes and delay; hidden better with "More privacy".
- **Reaching each other at all:** depends on helpers being there. Anybody who holds your link can delay requests to you.

**Not protected, and the program says so**

- That you use UmbraVOX: visible to your provider and to every helper you touch.
- Two relays that work together, or one party that runs both.
- Somebody who watches both ends of a conversation, or large parts of the internet.
- Very small networks: the relay a person uses nearly names the person.
- The address of anybody who helps: it is public.
- An infected or seized computer while the app is open.
- A fake entry code: its helpers see your address (not your messages).
- Messages that were waiting when you quit: they are gone.
