# Simple start: from the first start to the first message

**Status: DRAFT for the owner, 2026-12-27. Nothing here is built. No work on it starts before the owner approves it.**
Decided so far: D25-64 to D25-70 ([owner decisions](OWNER-DECISIONS.md)). Everything else is a proposal.

## 1. Goal

Start, choose a name and a passphrase, press **Invite**, give one link; the friend pastes it; both chat. No setting, no
address, no port, no list to find. Secure and without a central service in normal use.

Today two people behind home routers cannot connect without setting up a relay or a port first, and the way to the first
message is five start dialogs, a request setting, a card, a request and an answer within ten minutes.

**Principle (D25-69): the network hosts and supports itself.** Everything here must pass this lab test, "all servers gone":
start a network from a few first nodes and let it grow; switch the first nodes off for good; restart all clients; everybody
finds their contacts again, and a new user joins with nothing but a friend's link. A built-in list may shorten the way, never be
needed. The program too must spread without a server: passed on by a friend, checked by its signature.

**Direction (D25-70): every reachable app helps by default,** as a meeting point and, when a direct connection and the contacts'
relays both fail, as a relay for strangers: few at once, a daily limit, text-sized, own chats first, different relays for
different contacts, not on mobile data or battery where that can be known. Switch: Help everyone, Contacts only, Off.

**Under discussion:** how addresses and who-talks-with-whom are protected (two relays in a row, an always-relayed mode), and how
many nodes are remembered for how long (section 3, point 4 is not settled; about 20, replaced by fresh ones, is proposed).

## 2. What the user sees

First start, one screen (D25-64):

    +-- Welcome to UmbraVOX ---------------------------------------------+
    |  No outside experts have checked its security yet.                 |
    |                                                                    |
    |  Your name     [ Quiet Heron            ]   friends see this       |
    |  Passphrase    [ ....................... ]  [ Show ]               |
    |  Once more     [ ....................... ]  [ Make one for me ]    |
    |                                                                    |
    |  It cannot be recovered if you lose it.                            |
    |                              [ Start ]   [ Quit ]                  |
    +--------------------------------------------------------------------+

Main screen without a contact:

    |  No chats yet.                                                     |
    |     [ Invite someone ]        [ I have an invitation ]             |

Invite:

    +-- Invite someone --------------------------------------------------+
    |  For      [ Anna                 ]  only you see this              |
    |  (o) One person    ( ) Several people                              |
    |  [ ] Ask me first                                                  |
    |  Valid for 7 days                                                  |
    |        [ Copy link ]  [ Show QR ]  [ Save ]  [ Close ]             |
    +--------------------------------------------------------------------+

I have an invitation: paste the link, "Connect with "Quiet Heron"?", **Connect**. Then "Connecting..." and the chat, with
"Not verified yet: compare the safety number."

Menus: **Invite**, **Chats**, **Settings**, **Help**. Requests, discovery, relays, nodes, lists, relay-only and the rest stay,
under Settings, Advanced. One word, *invitation*, replaces card, request code and share. "My Cards" becomes the list
"Invitations": for whom, open / used by / cancelled, valid until; Show, Cancel, Delete.

## 3. How it connects

1. The link carries: the inviter's keys, a one-time secret, the inviter's addresses, three nodes, the end date, the name.
2. The joiner tries, without asking: same network, the addresses in the link, a direct connection arranged through a node
   (section 4), a relay.
3. When connected, the inviter's app passes up to 16 fresh nodes over the encrypted chat. The joiner's app asks those for
   more. Only nodes whose owners chose to help are passed on, never contacts.
4. Later: contacts first, then up to 8 remembered nodes (encrypted, 14 days, can be switched off, removed by Delete
   everything), then lists the user added. If nobody answers: "None of your contacts can be reached. Use public helpers this
   time?" (yes / no / always). **Open: the owner has not confirmed the memory and this question.** The memory would change
   D22-21; a public list would change D22-17.

One-time link: its first user is connected at once, as an unverified contact; the link is then used. Several people: the user
accepts each one. "Ask me first" on both changes that (D25-67); for several people switching it off warns and needs a
limit. The part built as 10c (contact and used card in one store write) serves both.

Messages to somebody offline stay in the sender's app and go when both are online (D25-66). They are shown as waiting, can be
taken back, and are lost at quit or a full lock, which the quit question says.

## 4. Direct connections (D25-65: in the MVP)

| Step | Work | Note |
|---|---|---|
| Router opens a port | NAT-PMP and PCP, then UPnP with the conditions in the T04 decision | removed at quit; a short lease |
| Hole punching | a UDP transport that gives the present session a reliable stream; a node tells each side its public address and passes the start signal | same handshake, same keys, no new cryptography |
| Relay | present code | last resort; a contact's or a helper's |

Strict routers on both sides still need a relay. Other networks with all these techniques still use relays for a part of
their users, so relays are not removed.

## 5. Risks

| Risk | Answer |
|---|---|
| Someone intercepts a one-time link and is first | marked unverified; the friend is told the link was used; short validity; Ask me first |
| One friend is the only entry and shows a false network | nodes from several sources and at least three networks; contacts are pinned to their keys, so nobody can pose as them |
| Discovery on by default shows the user's address to nodes | said on the Invite screen in one sentence; relay-only stays under Advanced |
| Two connected people see each other's address | the same sentence; relay-only hides it |
| Router port and UDP open new ways in | bounded parsers, fuzzed; no reply larger than the question before the address is proved; own adversarial review |
| Nobody runs reachable nodes | at least three operators in different networks are needed before the release (owner) |

## 6. Order and size

Each part: failing test first, affected suites, fast checks; the full test and the strict profile per group.

| Part | Contents | Working time, rough |
|---|---|---|
| S1 | one-screen start | 2 to 3 h |
| S2 | invitation link with nodes and one-time secret, connect at once, Ask me first, Invitations list (replaces 10d) | 6 to 10 h |
| S3 | simple main screen and menus, Advanced, one vocabulary, help and guide | 4 to 8 h |
| S4 | messages wait for the other person | 3 to 5 h |
| S5 | nodes passed on by contacts, memory, the question about helpers | 6 to 10 h |
| S6 | router port opening, with a router in the lab | 6 to 10 h |
| S7 | UDP transport and hole punching, with router kinds in the lab | 20 to 40 h |
| Then | fixes of the first review (part R), both reviews of the new parts, real terminals, candidate with all checks | 20 to 35 h |

Together about 70 to 120 hours of uninterrupted work. Only the size of the card parts is measured; S7 is the least certain.
A usability run with people who do not know the program should follow S3, before S5 to S7.

## 7. Left out for now

Relays that store messages, Tor, the BitTorrent network as meeting point, a reply code by hand, groups.
