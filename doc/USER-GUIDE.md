# UmbraVOX user guide (Linux x86-64, terminal)

**UmbraVOX has not been independently verified.**
**No outside experts have checked its security yet.**

Read that twice before you trust it with anything that could hurt you. The
app shows the same sentence when it starts and keeps **No outside review** in
the menu bar. No setting hides it.

This guide is for the installed terminal package (strict profile). You need
no source code and no programming tools.

## 1. What you need

- A Linux computer with an x86-64 processor (with SSE4.2).
- A terminal that shows UTF-8 text, at least **80 columns by 24 rows**
  (at most 300 by 100).
- The package file `umbravox-<version>-linux-x86_64-strict.tar.gz` and the
  file `SHA256SUMS` from the same build.

## 2. Check and unpack the package

1. Compute the checksum of the file you have:

       sha256sum umbravox-<version>-linux-x86_64-strict.tar.gz

2. Compare it with the line for that file in `SHA256SUMS`. All 64 characters
   must be the same. If not, delete the file and get it again.
3. A matching checksum only shows that the file is the one the list names.
   These packages are **unsigned development builds** unless the owner of the
   project has published a signed release that names your file's checksum.
   Get both files from a place you trust.
4. Unpack it. You do not need administrator rights:

       tar -xzf umbravox-<version>-linux-x86_64-strict.tar.gz

5. Test that it starts:

       umbravox-<version>-linux-x86_64-strict/bin/umbravox --version

The folder `share/doc/umbravox/` inside it holds `INSTALL.txt`,
`STATUS.txt` and this guide (`USER-GUIDE.md`). To remove the program, delete the unpacked folder.

## 3. First start

    umbravox-<version>-linux-x86_64-strict/bin/umbravox

Your identity, contacts and settings go into the **data folder**,
`~/.umbravox`. To use another one, add `--data FOLDER` at every start.

The first start is one screen: your name, a passphrase (typed twice, or
**Make one for me**), **Start** and **Quit**. Quit (also Ctrl+Q or Ctrl+C)
leaves nothing behind. Nothing is opened or announced on the first day.

### 3.1 Your name

The name is filled in; typing replaces it. People you invite see it, and it
goes with every request you send. Use plain ASCII, at most 64 characters. You
can change it later (F2, Settings, 2). It is not proof of who you are: anyone
can use any name.

### 3.2 Passphrase

The passphrase locks the **identity store** on your computer: your private
keys, your contacts, your blocked list, your name and your settings.

- **It cannot be recovered.** There is no reset and no central account. If
  you lose it, you lose this identity and these contacts.
- **It is all that protects the store file.** This version turns the
  passphrase into a key with one fast step. Anyone who copies the file can try
  many passphrases very quickly. A slower method is planned for later.

You have two choices.

- **Type your own**, twice. Best is six or more random words, or 16 or more
  random characters that mix letters with digits or symbols. Never use a
  sentence you have read or used. A weak one (under 12 characters or about 60
  bits of strength) is used only if you press **y** or **Yes, use it**; **No**
  is chosen.
- **Make one for me.** It shows eight words on the same screen. Write them
  down, keep the paper safe and type all eight below them.

Wherever you type a passphrase (the start, the unlock after a lock, resetting
your identity, changing it) it shows as dots. **Show** (Ctrl+R or a click)
reveals it until you press it again or leave the field. You can paste, never
copy.

Without a terminal the same questions are asked as plain text. A weak
passphrase from a passphrase file is used, with a warning.

Every letter counts, in any alphabet. Type accented letters the same way each
time: a computer can write the same accented letter in two ways, and UmbraVOX
takes them as different. An identity made by an earlier version with letters
outside plain English is still opened by the same passphrase, and is saved
again in the new way the first time.

### 3.3 Your first chat

With nobody there yet, the main screen offers two actions. Use Up, Down and
Enter, or click.

- **Invite someone.** Give the person a label (only you see it), then **Copy
  link**, **Show QR** or **Save**, and send it to your friend. Keep UmbraVOX
  running. **One person**: whoever opens it first is connected at once; tick
  **Ask me first** to decide yourself. **Several people**: each one is asked
  about. Making an invitation turns requests on, and the app says so.
- **I have an invitation or entry code.** Paste what you were given, then
  **Connect**. The app shows **Waiting for ... to be online** until your
  friend is there.

To get there you need a **helper**: a relay that passes on your traffic. It
sees your internet address and who talks with whom, never what. An invitation
names one. An **entry code** names one to four; get it from the project page,
a friend or a local group, and only from a source you trust. If no helper is
known, the Invite dialog says so and offers to take an entry code, to invite
directly (your friend sees your address) or to find people nearby.

The chat says **Not verified yet: compare the safety number** until you have
done so (Ctrl+P, section 7). **F4, Invitations** lists what you made, with its
state, and can cancel it. **F4, Connection** (or a click on the line above the
messages) shows your helper and whether it answers.

### 3.4 Later starts

Only one UmbraVOX runs at a time with the same data folder or identity. A
second one says `UmbraVOX is already running` and ends without changing
anything. Nothing is left behind by a crash that would keep the next start out.

A dialog asks for the passphrase. After a wrong one it says so and you try
again; after three wrong ones it waits 1, 2, 4 and up to 30 seconds between
tries. **Quit** always works, also with Tab and Enter during a wait. Nothing
is changed or erased. Never delete the store file because of a wrong
passphrase. Without a terminal you get three tries.

To change your passphrase, open F2, **Settings**, the **Security** tab and
press **p**. It asks for the current one. Then, as at the first start, choose
**Make one for me** (write the eight words down, then type them all) or
**Type my own** (twice). A weak one gets the same question: **y** or **n**,
and Enter means no. Copies or
backups of the store made earlier still open with the old passphrase. If you
use a passphrase file, change the file too.

## 4. The screen

- **Top: menu bar.** Press F1 Help, F2 Prefs, F3 Identity, F4 Contacts, or
  click a title. Click **Quit** to quit. F5 opens **Privacy and
  Connectivity**.
- **Left: conversations,** with your own name and fingerprint below. (F3,
  **Toggle Key Info** hides or shows that panel.)
- **Right: the messages** of the selected conversation and the message box.
  With no chat open, this side says how to open one, that locking closed your
  chats, or that a contact could not be reached.
- **Bottom: status bar.** It shows the last message of the app and, on the
  right, facts such as `IDENTITY STORED ON THIS DEVICE`, `MESSAGES NOT
  SAVED`, `REQUESTS: NONE · DHT OFF · LAN OFF · IN OFF`. A click on it opens
  Privacy and Connectivity. On a narrow screen some words are shortened or
  left out.

Keys on the main screen:

| Key | What it does |
|---|---|
| Tab | Move between conversations, messages and the identity panel. If typing does nothing, press Tab. |
| Up, Down | Choose a conversation, or scroll. |
| Page Up, Page Down | Scroll a page. |
| Enter | In the list: go to the message box. In the box: send. |
| Ctrl+N | New Conversation. |
| Ctrl+L | Lock screen: cover it. |
| Ctrl+Q or Ctrl+D | Quit. It asks first if something would be lost. |
| Ctrl+B, Ctrl+T, Ctrl+U, Ctrl+K | Bold, italic, underline, link. |
| Ctrl+R, Ctrl+E | Colour, emoji. |
| Copying messages | Inside one message only its marked text is copied. Across several, each comes with its time and name. |
| Ctrl+K on a link | Edit its text and address, or **Remove link** (the text stays). |
| In the emoji list | Arrows choose, Enter inserts, Tab and Shift+Tab change the category, Page Up/Down turn pages. `/` (or a click on the search box) searches by name; Esc leaves the search. |
| Ctrl+C, Ctrl+X, Ctrl+V, Ctrl+A | Copy, cut, paste what was copied here, select all. |
| Shift+arrows, Ctrl+Left/Right | Select, move by word. With an empty message box Shift+Up/Down selects messages. |
| Mouse | Drag to select; double click takes a word, triple click a line; right click opens a menu. A click on a link shows its full address before anything is opened. |

What is chosen now (a menu entry, contact, button or emoji) is shown in
inverse, and the part of the screen that has the keyboard has a heavy border.
On a terminal that answers for colour, colour is used instead. F2,
**Preferences**, **h** sets this: automatic, always inverse or always colour.
With a saved identity, **v** on the **Security** tab opens the settings of the
lock screen (section 11).

In the identity panel, Enter opens **My Identity** (your name and full
fingerprint). Where the panel is too small for the whole fingerprint it says so
instead of cutting it.

**F1** Help holds Getting Started, Keyboard and Mouse Controls, Troubleshooting
and About. **F3** holds My Identity, Edit Display Name, Share My Card, Toggle
Key Info, Lock screen and Reset Identity.

In a menu, use the arrows and Enter, or the mouse. In a dialog, use Tab or the
arrows to select a button and Enter to press it. Letters do nothing there.
Esc or `[X]` closes it. Privacy and Connectivity is different: there, the
letter or number in `[ ]` acts.

### 4.1 ASCII drawing

`ascii = on` in the configuration file, or `--ascii`, draws with ASCII only and
without colour. Other characters, also in names and messages, show as `?`;
what is stored and sent does not change. A QR code cannot be drawn in this
mode: use the text view or Save.

## 5. Connecting: how you reach each other

Read this before you exchange cards. **UmbraVOX has no central server and
stores no messages for you.** Both of you must be running it, unlocked and
online, at the same time. Discovery is **off** until you turn it on. A relay
is used when you set one, or when the app has picked one (section 5.3). Until
you have one of the ways below, nobody can connect in to you.

| Way | What it needs | What others learn |
|---|---|---|
| Direct | An address that reaches you: `advertised_endpoint` (below), or Find Nearby. | The person you connect to sees your address. |
| Find Nearby | Both on the same local network. | Your network sees your address, port, a random ID and that you run UmbraVOX. |
| Internet discovery (DHT) | Internet, and at least one starting node. | Other nodes see your address. |
| Relay | A relay someone runs, and its entry `host:port#key`. | The relay sees your address, and who talks with whom and when. It cannot read the messages. |

### 5.1 Internet discovery

F5, then **d**. It helps contacts find you again when your address changes,
and lets people with your card find you. It needs a **starting node**, and
the package comes with **no public list**. Get an entry from someone you
trust (see 5.6). Without one, the status stays "Joining: no other node
reached yet". To publish your own records, your node must also know nodes in
at least 3 other networks; otherwise the Privacy screen says "not published".

### 5.2 Find Nearby

F4, **Find Nearby**, **Turn on**. It lists random IDs only: no names and no
keys. Each ID is new at every start. Anyone on your network can announce an
ID, so it proves nothing. A port other than the default (7853) can be used to
recognise you again.

**You turn it on once on each network.** Turning it on remembers the network
you are on (its interface, subnet and router), as a salted hash inside your
encrypted store, for at most 16 networks. On any other network it stays off
and says so, at the start, after an unlock, after going online and when you
change networks while it runs. Back on a remembered network it comes on again
with a new ID. **Turn off** forgets the network you are on. A network whose
router cannot be recognised is allowed until you quit. To recognise the router, one
empty packet may be sent to it while Find Nearby is wanted. It never runs on a VPN
(point-to-point) link, sends and listens on one interface only, and ignores
devices outside that subnet. The Privacy panel and this screen name the
interface and address in use. If you used an earlier version with Find Nearby
on, turn it on once again.

Limits: an attacker can copy a router's hardware address, a bridged VPN looks
like a local network, and the chat port itself still listens on all
interfaces.

To ask someone nearby: choose **View**, then **Send Request**. Your identity
is shown to whoever answers there. It works only if they have switched on
**Nearby requests**.

To receive requests from nearby people, press **Nearby requests: turn on**
(or F5, then **n**). It lasts **10 minutes**. While it is on, any device on
your network can ask, get your identity and know you again. It also ends when
you quit, lock, go offline, turn on relay-only or turn Find Nearby off.

### 5.3 Relays

A relay is a computer someone runs that passes your messages on when no
direct connection works. It cannot read them.

When you connect to a contact through relays, the app uses two in a row: one of
yours, then your contact's. Neither alone sees both internet addresses. The line
above the chat shows `[2 helpers]`. It shows `[1 helper]` when only one could be
used, for example because you both use the same relay and no other is known; that
one then sees both addresses. When your contact connected to you, it shows
`[helper]`: their app chose. F4, Connection, explains it for the open chat. If a
relay is why a contact cannot be reached, the status line says why. Two relays
do not help if they work together, or against somebody who can watch both ends.

Press F2, **Settings**, use the right arrow to the **Discovery** tab, press
**7** and enter the relay entry (`host:port#key`, at most four, separated by
commas). The list is kept in your store. A relay keeps you reachable behind a
home router.
**6** lists relays announced on the network. A listing is not trust: anyone
can announce a relay.

**Your own relay.** If you set no relay, the app picks one from those it knows
and keeps it, usually for two to four months. It keeps a second one from
another network, which takes over while the first does not answer, and replaces
it after 3 hours. It knows relays from an entry code, from other relays, from the
list in 6 and from the cards and contacts you have. A relay named only by a
card or a contact is used until another one is known. Relays that such a relay
tells the app about count no more than it does. So **adding a card that
names a relay can make the app connect to that relay**, which then sees your
address. A relay you set yourself always comes first. **Path** "direct only"
(5.4) uses no relay.

While a relay is in use the app keeps one connection to it, also before you
have contacts, and asks it now and then for other relays.

### 5.4 Relay-only and direct only

- **Relay-only** (F5, **2**): contacts connect through your relays only.
  Contacts do not see your address; your relay does. It turns Internet
  discovery and Find Nearby off and refuses them. It needs a relay first: one
  you set, or one the app picked that is not known only from a card or a
  contact, nor only from such a relay.
- **Path** (F5, **p**): "direct first, relays as backup" (normal) or "direct
  only (no relay)".

### 5.5 Offline

F5, **o**: close every session and connect to nothing until you press **o**
again or restart. Your identity stays unlocked.

### 5.6 Options file and starting nodes

Some settings can only be given at start, in the file `~/.umbravox/config`,
one `key = value` per line (`#` starts a comment). The file must be yours and
others must not be able to write it. Each key also works as a switch, for
example `--dht`. `bin/umbravox --help` lists them.

    # an address that reaches you (for example after a port forward)
    advertised_endpoint = example.org:7853
    # a starting node for Internet discovery
    dht_bootstrap = host:port#key

A home router usually blocks incoming connections. Then use a relay, or set up
a port forward and `advertised_endpoint`.

**Bootstrap Peers and Relays.** Press F2, **Bootstrap Peers and Relays**, or
F5, **b**. **Import Link** takes a signed list from a link
(`umbravox://bootstrap#...`) that someone gave you. Before anything is stored
or contacted you see a preview with a tick for every entry; relays and local
network addresses start unticked. A valid signature shows who signed the
list, not that you should trust them: for a new signer you choose **Trust and
Import**. **Add Node** and **Add Relay** add one by hand (`host:port#key`).
**Lists** and **Nodes and Relays** change ticks and remove entries. A name in
an entry is looked up by your system's name service, an address is not.
Lists of at most 4 signers are kept. You are warned 14 days before a list
expires; after that its nodes and relays are not used, and you import a newer
one. A chat already open through a removed or expired relay stays open until
it ends.

**Findable.** F5, **a**, then **Switch on** after reading the warning. Off
unless you switch it on. It lets other nodes
list your device, so it helps the network. They learn your address and port
and that UmbraVOX runs there, and may follow it. Your name and contacts are
not given. It needs Internet discovery, and never runs in relay-only or
offline. Switching it off stops it at once, but others may keep your address
for about an hour, and whoever noted it keeps it.

### 5.7 Helping others connect

UmbraVOX has no central servers: people reach each other through computers
that help. Yours can be one of them. It never starts without your answer.

After you have used the app on three days and had a chat, it checks once
whether other computers can reach yours. If they can, it asks you: **Help
everyone** or **Off**. Closing the question is not an answer. You can also
decide at any time under F4, **Connection**, which shows whether your computer
helps and how many chats it helped today.

What others learn when you help: the internet address of your computer, and
when UmbraVOX runs there. A contact might work out that it is yours. Your name
and messages are not shown. If you switch it off, others may still remember
the address.

- Helping starts 10 to 60 minutes after the app and goes on while the app is
  locked. Quit, Offline, **Helping others: turn off** and "Delete everything"
  end it at once.
- Limits (fixed): 1 GB a day in all, 100 MB for one address, 128 KiB a second.
- **Advanced**, **Help only people I give a code**: your computer is not
  announced. **Copy entry code** gives the code. Whoever has it sees your
  address, knows it is yours, and passes it on with their invitations. The
  code stops working when your address changes.
- It works on Linux with an ordinary IPv4 connection, and only where others can
  reach your computer. Behind many home routers and in most mobile networks
  they cannot; then the page says "this computer cannot be reached" and
  nothing else changes for you.

### 5.8 A proxy

You can send everything UmbraVOX does on the internet through a SOCKS5 proxy, for example a Tor
that you run. Press F4, **Advanced**, **Set proxy address**, and type `host:port`: a numeric
address or `localhost`, for example `localhost:9050`. The same can be set at start with
`socks_proxy = localhost:9050` in the options file, or `--socks-proxy`. Open chats are closed and
connected again through the proxy.

While a proxy is set:

- every connection goes through it, and it looks up the names. The status line says "through your
  proxy";
- when it does not answer, UmbraVOX says "Your proxy does not answer." and waits. It does not
  connect without it;
- nobody can connect in to you directly, your computer helps nobody, and Find Nearby is off. This
  includes contacts on your own network;
- your `advertised_endpoint` is not given out. Cards you made before may still carry it.

Your contacts need no proxy. What the proxy, a helper or a contact can still work out depends on
the proxy; UmbraVOX does not promise that nobody can tell who you are.

To go back, choose **Turn proxy off**.

## 6. Invitations and contact cards

The simple way is **Invite someone** (section 3.3). An invitation is a
contact card. The sections below describe the older card screens, which are
still there.

### 6.1 Share your card

Press F3, **Share My Card**. A card is **your public contact information**.
It holds your name, your public keys, a request code, the addresses you set
(none in relay-only, at most 4) and its dates. It holds **no private key**.
**Whoever gets it can send you a contact request**, so give it only to people
you want to hear from. It cannot be taken back from them, except by making a
new card.

Choose how to give it:

- **Show QR**: a full-screen code. **i** inverts colours, **t** shows the
  text, **s** saves. If the terminal is too small, make it bigger; 80x24 is
  the minimum, a long link may need more.
- **Text**: the link alone, for selecting with the mouse (your terminal may
  need Shift). Under it is your full fingerprint on one line, for the person
  who checks it (see 6.2); **f** sends exactly that line to your terminal's
  clipboard. The same limits as for **Copy Link** apply.
- The dialog also shows the link in numbered parts: join all of them.
- **Save**: writes a picture (`.png`) and a text file to
  `~/.umbravox/shared/`, readable only by you. The full path is shown.
- **Copy Link**: sends the link to your terminal's clipboard. Not every
  terminal does this, and other programs can read the clipboard.
- **Lifetime**: 1, 7, 14 (normal), 30 or 90 days. Each time you open the
  screen the card gets a new date. Shortening it does not end copies you
  already gave out.
- **New card**: every earlier copy stops working at once.

**Important:** people can only send you a request with your card when you set
**Requests** to **CARD** (F5, **1**). The normal setting is **NONE**: only
your contacts can connect.

### 6.2 Add someone from their card

1. F4, **Add Contact**.
2. Paste their link (`umbravox://card#...`) and press Enter. Line breaks and
   spaces from a chat or mail are removed. A card **image** cannot be read;
   you need the text.
3. A preview appears. Nothing is stored or sent yet. The name is **claimed**:
   anyone can write any name.
4. Addresses marked "local network" are off. Press **Tick** only if you are
   on the same network as they are. Internet addresses are used anyway, so
   ticking nothing is fine when there are others.
5. Choose **Send Request** (saves them and asks) or **Save only** (saves them
   and sends nothing). Saved people are **pending** until they accept.
   Your display name goes with the request; the preview shows it.

For a request to arrive, they must be running, with Requests set to CARD, and
you must be able to reach them (section 5). After **Send Request** the app
keeps trying and shows **Waiting for ... to be online**; it goes on after you
unlock or restart it. After a few minutes without success it adds that the
card may have been used already. It stops when they accept, when you remove
them, when the card expires, or when the request has reached them three more
times without an answer.

If the person is already your contact, **Update addresses** replaces only where
to reach them (addresses and relays), if the card is newer than what you have.
Their name and your verification stay. Old invitation links (`umbravox://invite#...`) are no
longer used.

### 6.3 Answer requests

F4, **Contact Requests** (or F5, **r**). Requests wait at most **10 minutes**,
at most 16 at once; their messages are held unseen (at most 8). Choose
**View**, then:

- **Accept**: they become your contact, shown as **unverified**. The name on
  the screen is stored with them, unless somebody else has it already.
- **Decline**: the request closes. Nothing is kept, and they can ask again; Block stops that.
- **Block**: it closes and that identity cannot ask or connect again.

Nothing is ever accepted for you.

A request made with your card shows the name the sender **claims**. Anyone can
claim any name: only the fingerprint tells you who it is. You get a warning if
the name is that of another contact, or your own. A request from Find Nearby
or to a typed address says **No name sent**; the name follows after you accept.
If a name arrives only then, the status line says so.

After you accept, the contact shows **Waiting for their app to confirm** until
their app has answered. Nothing is sent before that and your draft is kept. If
this stays, ask them to choose **Send again** (F4, Contact Requests) while you
are online.

## 7. Verify a contact

**Unverified** means: the app knows *which key* you are talking to, but you
have not checked that the key belongs to the person you think. Someone who
gave you a false card could be in between.

To verify:

1. F4, **Manage Contacts**, **View** the contact, **Verify**.
2. You see their fingerprint and a **safety number** that is the same on both
   sides.
3. Compare the number over another channel you trust: in person, or a call
   where you know their voice. Do not use this chat.
4. Same: press **Mark Verified**. Different: press **They differ** and send
   nothing private until you know why.

An unverified conversation shows `[?]` before the name and `[UNVERIFIED]`
above the message box, also after the connection has ended.

## 8. Write messages

1. Open a conversation: Ctrl+N and choose **Chat 1** (the number of the
   contact), or F4, **Manage
   Contacts**, **View**, **Open Chat**. The list on the left holds only the
   conversations of this run. It shows the name you gave the contact, or the
   short fingerprint when there is none. When two contacts have the same name,
   the short fingerprint follows it. **Rename** changes the name; only you see
   it.
2. Type, then press Enter.

- Messages go **live** only. There is no delivery later.
- The message box takes text only in a conversation that is connected and
  accepted. Otherwise the line above it says why.
- **Messages are not saved.** When you quit or do a full lock (section 11),
  they are gone. Covering the screen keeps them.
- Each of your messages shows its state: **waiting** (not sent yet), **sent**
  (their app has not answered), **delivered** (their app added it to the
  conversation; not that it was read), **not sent**, or **delivery unknown**
  (the connection ended first). Nothing is sent again by itself.
- Quitting asks first if there is unsent text, a connected chat, unconfirmed
  messages or written Private Notes. A full lock never asks.
- Text you typed and did not send is kept per conversation until you do a
  full lock or quit.
- A copied message is what the screen shows: line breaks become spaces, and
  hidden control characters are removed. After a full lock, a timed erase and
  **Delete everything**, UmbraVOX clears the clipboard if you copied something
  in it. Not every terminal allows a program to do that.
- A paste into the message box goes in whole or not at all (at most 4096
  characters). Line breaks in it become spaces; nothing is sent until you
  press Enter. On a terminal without bracketed paste a paste arrives as typed
  keys, and a line break in it then acts as Enter.
- Long messages are shown in full, on several rows. Lines that start with
  `***` are written by UmbraVOX itself, never by the other side.
- **Private Notes** (Ctrl+N, **Private Notes**) are notes to yourself. They go
  nowhere and are gone when you quit or do a full lock.
- F2, **Toggle Rich Text** switches text formatting. The buttons below the box
  insert bold, italic, colour, links and emoji.

**A new message** shows as `*` in the title of the terminal window: no name, no
text, no number. In the list of chats the same `*` stands in the row of the chat
it is in. Both go away once you have opened that chat and pressed a key
or clicked. It never shows while the screen is covered or locked, and there is
no bell. Switch the one in the title off in F2, **Settings**, **t** (on by default). Some terminals
ignore it, among them the Linux text console; inside tmux it shows only if tmux
passes titles on (`set-titles on`). If the program is killed, the `*` may stay
until something else sets the title.

## 9. Privacy screens

**Privacy and Connectivity** (F5) shows and changes the settings: **1**
requests NONE or CARD, **2** relay-only, **n** nearby requests, **d** Internet
discovery, **l** Find Nearby, **p** path, **r** waiting requests, **k** your
card, **o** offline, **g** Network Diagnostics, **x** Lock screen.

These stay after a restart, except offline and nearby requests.

**Helping others:** F2, **Settings**, **n** opens the **Connection** page, where
you can change whether this computer helps others connect.

**Network Diagnostics** (F5, **g**, or F2) shows the state of Internet
discovery and Find Nearby, whether a port is open, the number of relays and
conversations, and whether your card is published for requests. It shows no
addresses, keys or names, so you can copy it into a problem report. **Refresh**
reads it again.

## 10. Block, remove, new card

- **Remove** (F4, **Remove Contact**, or Manage Contacts, View): deletes
  their keys, name and verified mark here and closes the chat. Nothing is
  deleted on their side. Choose the contact from the list, or **By
  fingerprint** and type or paste at least 8 of its characters (spaces, colons
  and capitals do not matter). If several contacts match, you choose one. The
  question shows the name and the full fingerprint.
- **Reconnect**: if a full lock closed a chat, a list of your contacts appears
  after you unlock (also F4, **Reconnect Contacts**). Choose one, or
  **Reconnect all**, which is also in the F4 menu. A contact's own page (F4,
  **Manage Contacts**) has **Reconnect** too.
- **A chat that drops** comes back by itself. The chat says
  "[Reconnecting...]", after two minutes "[Waiting for ... to be online]", and
  goes on in the same conversation once it is back. A quiet chat is checked
  about every minute and a quarter, so a connection that has died is noticed.
  Messages are not sent while it is away: your text stays in the box. Nothing is
  tried after a full lock, after you quit, or for a contact you removed or
  blocked, and nothing while you are offline. The chats that were open
  come back when you go online again. A chat closed by a full lock does not:
  use **Reconnect**.
- **Block** (same place, or on a request): removes them and refuses this
  identity until you unblock it. **Unblock**: F4, **Blocked Contacts**. It
  does not bring back the contact.
- **New card** (F3, Share My Card): if your card reached the wrong people,
  this ends all old copies. It does not remove existing contacts.

## 11. Lock screen, offline and quit

**Lock screen** (Ctrl+L, F3 **Lock screen**, or F5 **x**) covers the screen.
Your chats, unsent text and connections stay, and messages still arrive. The
cover shows the word UmbraVOX moving about (you can choose something else,
below), and no name of a person, message, status or count. Pressing a key shows
`Enter: unlock   C C: erase` for a few seconds. Press Enter, type your
passphrase (Ctrl+R shows it, Esc goes back) and press Enter. The buttons
**Show**, **Unlock** and **Back** under the field do the same with the mouse.
After three wrong
entries you wait 1, 2, 4 and so on up to 30 seconds; wrong entries never erase
anything. If you start with a passphrase file, it is the passphrase in that
file. On the cover Q and Ctrl+D do nothing; Ctrl+Q quits at once, without
asking.

The cover is not a lock. Your keys and chats stay in the computer's memory and
the program stays connected.

**Settings** (F2, **Preferences**, the **Security** tab, **v**; only with a saved
identity):

- **Look:** the moving name UmbraVOX (default), a moving sign `* * *` that does
  not name the program, a plain empty screen, or a plain screen that also says
  `There are new messages.` once a message has arrived since you covered. It
  never says from whom or how many. Requests and warnings do not count.
- **Erase by itself after:** off (default), 5, 10, 15, 30 or 60 minutes, or
  your own number from 1 to 1440. When the time has passed since you covered,
  the program does the full lock described below: chats and notes are lost.
  Pressing keys or typing a wrong passphrase does not start the time again,
  and time the computer spent asleep counts.

- **Delete without the passphrase:** off (default). Switching it on asks for
  your passphrase; switching it off does not. While it is on, anyone at your
  keyboard, or a stray key, can delete your identity on the locked screen.
  Reset identity switches it off.

These are kept in your encrypted identity, not in the configuration file.

**Full lock:** on the cover press C, then C again within two seconds, and then
nothing for a moment. Any other key or a paste cancels. This closes every
session, stops all network activity, discards chats, unsent text and Private
Notes, and clears the keys as far as the program can. It also clears the
clipboard if you copied something in UmbraVOX, where your terminal allows it.
Passphrases you typed may stay in the computer's memory until the program
ends. Anyone at your keyboard
can do this. After one second without input, press Enter and give your
passphrase to unlock, or press Ctrl+Q to quit. Pending requests are lost. Your
contacts are kept: Ctrl+N opens a chat again.

**Delete everything:** on the locked screen press **D** (or click **Delete**).
A warning asks `y/N`; anything but Y, Enter included, means no. Then type your
passphrase. A wrong one deletes nothing. If you switched the passphrase off for
this, the files are removed a moment after Y, unless you press another key
first. The window must be at least 80x24. The program then ends and says what it
did.

It removes your identity and contacts, saved messages, the log, the cards saved
in the `shared` folder of the data folder, and the `config` file there. It does
not remove your passphrase file, a configuration file elsewhere, or anything you
saved or exported elsewhere. It cannot remove copies, backups or snapshots, the
terminal's scrollback or swap, and an SSD may keep old blocks, so **this is not a
secure erasure**. A copy of the identity file that survives is protected only by
your passphrase. Your contacts are not told and keep your name and keys.

If the disk is too full to record that a delete was begun, the files are
removed all the same, and the program says that a delete cut off half way would
not have been finished later.

If a file cannot be removed, the program names it and ends with an error. The
file `erasing` in the data folder records that a delete was begun: the next
start finishes it and ends, and the start after that is a new first start. If a
start is set up for a different identity file, nothing is removed and the
program says so. Once your identity file is gone, one put back there (from a
backup, say) is not deleted: the next start stops and tells you to remove
`erasing` to keep it.

**Without a saved identity** there is no passphrase. Before covering, a
question says so; on such a cover the only way on is **C C**, which erases
everything and quits.

- **Offline** (F5, **o**): stops the network only. Your identity stays
  unlocked.
- **Quit** (Ctrl+Q or Ctrl+D, or click **Quit**): ends the program. If it asks,
  choose **Quit anyway** or **Close**; Enter alone does not quit. Below 80x24
  press Q to quit or Esc to stay, and F1 for a short help. Ctrl+Q, Ctrl+D and
  Ctrl+L work in every dialog.

A full lock cannot promise that no copy of a secret is left in memory, swap or your
terminal's scrollback. When you leave the computer, quit, and clear the
scrollback.

## 12. Warnings

**Contact Identity Changed.** Someone answered for a contact with a different
key. The app refused: no session, nothing changed, and nothing of yours was
sent. It may be a mistake or an attacker. A contact who reinstalled usually
just looks unreachable instead, because the new install does not know you.

1. **Do not** add the new identity just because it appeared.
2. Ask your contact over another channel.
3. If they really have a new identity, ask for their new card, add it, and
   verify it. You may **Remove** the old one.

The warning gives no way to accept the other key. While it is open the app
does not dial that contact. If another address of the contact still gives the
saved identity, you get a notice instead.

### Reset your identity

**Reset Identity** (F3) makes a new identity in place of your old one. It asks
for your passphrase first, then for a tick that you understand it cannot be
undone. Your contacts then see a different identity and must add you again.

- **Removed:** all conversations and their messages, Private Notes, unsent
  drafts, requests waiting for your answer, and the starting nodes you entered
  in the app.
- **Kept:** your contacts, your settings and your blocked list.

Your contacts still have your old identity, and nothing tells them of the
change. They can no longer connect to you with it, and your old cards are of
no use. Give each of them a new card (section 6) and set **Requests** to
**CARD**. They add it as a new contact, you both verify again (section 7), and
they may **Remove** the old one.

## 13. Back up

- Quit UmbraVOX.
- Copy `~/.umbravox/identity.store` (and `config`, if you made one) to a safe
  place. It is encrypted with your passphrase; anyone with the copy can try
  to guess it.
- To restore, put the file back into the data folder before you start.
- An old copy does not know contacts or blocks you added later. A newer
  version may change the store's format, and an older version may then refuse
  it.
- There is no export of the identity, no escrow and no second device support.

## 14. Update to a newer package

Your identity, contacts and settings are in the data folder, not in the
program folder.

1. Quit UmbraVOX.
2. Back up (section 13), and keep that copy apart.
3. Get the new package, check it and unpack it (section 2). If it would
   unpack over the old program folder, unpack it somewhere else.
4. Start the new program as before, with the same `--data FOLDER` if you use
   one.

A newer version may change the store's format when it first saves. An older
version then refuses it.

To go back: quit, put the copy from step 2 back into the data folder, and
start the old program. Contacts, blocks and settings changed since the copy
are lost, and a new card or a reset made since is undone. Opening a newer
store with an older version is not supported. There is no automatic update.

## 15. Run a starting node or a relay

This is for people who help others connect. Give either one a data folder of
its own, not your everyday identity. There is no public list: give your entry
to your users yourself, over a channel they trust. An entry is
`host:port#key`; the key in it is public.

Both can write a configuration file with everything off (mode 0600, never
over an existing one):

    bin/umbravox config init --role bootstrap --data FOLDER
    bin/umbravox config init --role relay --data FOLDER

The configuration file must be yours and others must not be able to write it.

### 15.1 Starting node

A starting node is the normal program, left running and unlocked in a
terminal (a terminal multiplexer keeps it open). `umbravox-headless` does not
run one. In `FOLDER/config`:

    dht = on
    dht_bootstrap_node = on
    advertised_endpoint = node.example.org:7853

Then start `bin/umbravox --data FOLDER`. To start without typing, the key
`passphrase_file` names a file of mode 0600 holding the passphrase; whoever
reads that file and the data folder has this identity.

- **Entry:** printed at start as `Network: DHT bootstrap entry: host:port#key`
  and shown in the status line. The host is the first `advertised_endpoint`.
- **Port:** TCP **7854** must be reachable from outside (firewall, and a port
  forward behind NAT). With `advertised_endpoint` set, the chat port (7853, or
  `port`) is opened too.
- **Key:** its own random key, kept in the encrypted identity store, so the
  entry stays the same across restarts.
- **New key:** start a new data folder and give users the new entry. Resetting
  the identity does not change it.
- **Stop:** Ctrl+Q. Locking (Ctrl+L) also stops it.
- **To see that it works:** from another computer, add the entry there and
  turn on Internet discovery. Network Diagnostics there should not stay at
  "Joining: no other node reached yet".

### 15.2 Relay

    bin/umbravox relay --data FOLDER --key-file FOLDER/relay.key --port 7855 --host relay.example.org

It opens no identity store, contacts or chat, and needs no passphrase. The
same settings can be `relay_key_file`, `relay_port` and `relay_host` in the
file.

- **What it prints:** `Relay entry: host:port#key`, then
  `Public relay running (no identity store, no contacts, no chat).` Without
  `--host` the entry says `<host>`: put your host name there.
- **Key:** `relay.key`, created with mode 0600 if missing and never
  overwritten. The relay refuses to start if others can read it. Back it up
  somewhere safe: a lost key means a new entry.
- **Port:** TCP 7855 (or yours) must be reachable from outside.
- **Limits** (fixed): about 1500 open connections, about 250 from one address,
  fewer if the system allows fewer open files; 64 waiting connections per
  client key; a connection waits about an hour; one relayed connection carries
  at most 64 MiB, lasts at most 24 hours and closes after 2 hours of silence.
- **To see that it works:** two users enter the entry (section 5.3), one in
  relay-only, and chat. Network Diagnostics then counts the conversation as
  "through a relay". The relay prints nothing about connections.
- **Stop:** Ctrl+C.
- **Listed or publishing (both off):** `relay_announce = on` publishes the
  entry in the discovery network, where anyone can list it; it needs
  `relay_host` and `dht_bootstrap`. `relay_publish = on` publishes users'
  records without listing the relay; it needs `dht_bootstrap`. With either,
  TCP 7854 (`relay_dht_port`) must be reachable too, and other nodes see the
  relay's address.

### 15.3 A new or a stolen key

- **New relay key:** stop the relay, move `relay.key` away, start it again. It
  prints a new entry. Every user must remove the old entry and add the new one
  by hand; nothing tells them.
- **Stolen key:** someone holding it can pretend to be your relay or node to
  whoever still has the old entry, and then sees addresses and timing, not
  message text. Nothing can revoke it from here. Make a new key and tell your
  users to remove the old entry.
- **If you sign lists** (`bin/umbravox bootstrap keygen --key-file PATH`, then
  `bin/umbravox bootstrap sign --key-file PATH --list PATH`): keep the signer
  key offline. If it is stolen, users have to remove that list themselves.

### 15.4 What is logged

A relay writes no log. It sees each client's address, which connections it
joins and when, and how much they carry, but not the message text. A starting
node sees the addresses of the nodes that talk to it. Its runtime log is off
unless `debug_log = on`; do not share it without reading it. Your system,
firewall or provider may keep records of their own.

## 16. Troubleshooting

| What you see | What it means and what to do |
|---|---|
| "Terminal size ... At least 80x24 is needed." | Make the window bigger or the font smaller. |
| "Wrong passphrase: nothing was changed." | Try again. Check keyboard layout and Caps Lock. |
| "UmbraVOX is already running with this data folder or identity" | Use the one that is running (look in other windows, and for a helper on the same folder), or close it first. |
| "Either passphrase may be the right one" | A change of passphrase failed half way. Keep both until you have opened UmbraVOX once more. |
| "Weak: ..." when you choose a passphrase | It can be guessed from a copy of the store file. Choose **No** and type a longer one, or let the app make one. |
| "WARNING: the passphrase in the passphrase file is weak" | Change it in the app (F2, Settings, Security, **p**) and then in the file. |
| "No conversation: press Ctrl+N" | Choose a conversation first. |
| "Reconnecting: you can send once it is back" | The app is dialling again by itself. Wait; your text stays in the box. |
| "Not connected: F4, Reconnect Contacts" | The app is not dialling this chat. Open it again (F4, Reconnect Contacts). |
| "Request pending: not accepted yet" | They have not accepted you. Wait or send again. |
| "Not confirmed yet by their app. They may be offline." and a half dot | Nothing came back for 30 seconds after your message. Wait, or ask them another way. You can keep writing. |
| "... cannot be reached" (in the empty chat pane, or as a box with **Try again**) | Try again when they are online. Their app may be closed or fully locked, or their address or identity changed. A new card from the same identity offers **Update addresses**; if it does not, check with them by voice or in person. |
| "Refused a connection: no chat (blocked or not allowed)." | Somebody you blocked, or whom your request setting does not allow, tried to connect. There is nothing to do. |
| "You are offline" / "Offline: go online first" | F5, then **o**. |
| "Queued until ...'s first message" | The message waits for the other side's first message. |
| "Card expired on ..." or "Card is dated ..." | Ask for a new card, or set your computer's clock. |
| "Not a valid contact card" | Paste the whole `umbravox://card#...` link. |
| "Invitations are no longer used" | Ask for their contact card. |
| "That is your own link" | You pasted your own card. |
| "... is blocked: nothing was stored or sent" | Unblock first (F4, Blocked Contacts) if you want that. |
| "The contact card has no address to connect to, and Internet discovery is off" | Turn on discovery, or ask them to set a relay or an address. |
| "No current address was found ..." or "Failed: no address answered" | They are not running, not reachable, or published nothing. |
| "No relay connected for a request to ..." | A relay is a computer that passes messages on (see 5.3). Check your relay entry. In relay-only you both need a shared one. |
| "Relay-only needs a relay first" | Add one (section 5.3). |
| "Joining: no other node reached yet" | You have no working starting node. |
| "not published: need 3 other networks" | Too few nodes are known. Contacts need an address or a relay. |
| "not published: the first nodes did not answer" | It is tried again by itself. |
| "That request is gone (it expired or left)" | Ask them to send it again. |
| "Not dialled: close the identity warning first" | Read the warning, then close it. |

If the start fails with a line about the configuration file, check that file:
unknown or repeated keys, and files others can write, are refused.

The runtime log is **off**. It is turned on in Settings, Advanced, **a**, and
records event names and some connection details. Do not share it without
reading it.

## 17. What UmbraVOX does not do

- It has not been independently verified.
- No delivery while the other side is away, and no message history.
- No files, group chats, voice or video.
- No account, no server of the project, no recovery of a lost passphrase.
- No export or import of your identity or chats.
- It does not hide your address from the people you connect to directly, or
  from your relay. It does not hide that you are using it from your network.
- A verified contact's computer can still keep or copy what you send.
