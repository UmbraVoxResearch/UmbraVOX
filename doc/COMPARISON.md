# UmbraVOX and other messengers

As of 2026-12-28. This page helps you decide whether UmbraVOX is right for you. The facts about other programs come from
the sources at the end; programs change, so check their own pages. **"not confirmed" means that we found no source.**

## In short

UmbraVOX is a development version. It carries live text between two people, in a terminal, while both are online. It has
had no outside security review. **If you could be hurt by a failure, use an established and reviewed program such as
Signal.**

Its aim is close to that of Jami, Briar, Tox and SimpleX: no account, no company in the middle, and a network its users
can run themselves.

## Overview

| Program | End-to-end encrypted by default | Needed to sign up | Depends on | Message waits while the other is offline |
|---|---|---|---|---|
| **UmbraVOX** | yes | nothing | a direct connection, or a relay anyone can run | **no** |
| WhatsApp | yes | phone number (a username can hide it) [1] | the operator's servers | yes |
| Messenger | one-to-one chats; groups by choice when introduced in 2023, today not confirmed [2] | account with the operator | the operator's servers | yes |
| iMessage | yes; texts to other phones only where RCS encryption is available [3] | account with the operator | the operator's servers | yes |
| Telegram | **no**: only "secret chats" and calls [4] | phone number | the operator's servers | yes |
| Viber | personal and group chats; not communities, channels or group calls [5] | phone number | the operator's servers | yes |
| Signal | yes | phone number (can be hidden); sign-up without one is in a paid test on Android [6] | the operator's servers | yes |
| Threema | yes | nothing; the app is paid once [7] | the operator's servers | yes, 14 days [7] |
| Wire | yes | email address [8] | the operator's servers, or your own | yes |
| Element (Matrix) | private rooms [9] | account at a server | many linked servers; you can run one | yes |
| Delta Chat | yes, on chatmail relays [10] | an address made at a relay | many mail relays; you can run one | yes |
| Session | yes | nothing | a network of nodes run by others | yes, 14 days [11] |
| SimpleX | yes | nothing; no user identifiers at all [12] | relays; you can run one | yes |
| Briar | yes | nothing | Tor, Wi-Fi or Bluetooth between the devices [13] | only with its Mailbox on a spare device [13] |
| Jami | yes | nothing [14] | direct connections, a distributed directory and a few helper servers, which you can replace [14] | only through another device that is online [14] |
| Tox | yes | nothing | direct connections and a distributed directory | no: the sender's program sends again when both are online [15] |

## What UmbraVOX does not have

All fifteen offer things that this version of UmbraVOX lacks:

- messages that wait until the other person is online,
- groups, files, pictures, voice and video,
- message history: conversations are not kept,
- several devices for one identity,
- an app for phones, or a graphical window.

Not every one of the fifteen has every item; Briar, for example, has no calls. Plans are in
[Plans after the first release](recovery/POST-MVP.md).

## Protection against future quantum computers

Somebody can record encrypted messages today and try to open them with a quantum computer later. There are two levels of
protection: the start of a conversation, and also the keys renewed during it.

| Program | Start of the conversation | Renewed during it |
|---|---|---|
| **UmbraVOX** | yes (X25519 with ML-KEM-768) | yes (ML-KEM-768); not yet reviewed from outside |
| Signal | yes | yes [16] |
| iMessage | yes | yes [17] |
| SimpleX | yes | yes [18] |
| WhatsApp | being introduced since December 2026, one-to-one chats [19] | not confirmed |
| Session | in development, not released [20] | in development |
| Delta Chat | announced, not available [10] | announced |
| The others | not confirmed | not confirmed |

What this means for UmbraVOX: a recorded conversation stays protected, because every key depends on its start, and every
new connection starts afresh. If somebody steals the keys of a running conversation and also has a quantum computer, the
conversation becomes safe again after some messages in both directions, or some time without any. The keys that prove who somebody is are of
the usual kind; that matters only once such a computer exists.

## Who can see what

- **UmbraVOX.** With a direct connection the other person sees your internet address. Through relays they do not. The app
  normally uses two in a row, yours and theirs: yours sees your address, theirs sees theirs, neither alone sees both. With
  only one it sees both, and the chat says so. Relays see when you are connected. They cannot read messages. The [user guide](USER-GUIDE.md) shows each case.
- **Briar** goes over Tor on the Internet, and **Session** sends through three nodes, so that no single machine sees both
  your address and whom you write to [13][11]. **SimpleX** forwards messages through a second relay for the same purpose
  [18]. UmbraVOX's two relays serve the same purpose, but there are few of them yet, and it does not route over Tor by itself.
- **Programs with an operator's servers** can keep the content from the operator, but the operator can still see that you
  use the service, and depending on the program with whom.

## Review and trust

- Many of the encryption functions UmbraVOX uses come from code with mathematical proofs, others are tested only
  ([Verified C](VERIFIED-C.md)). That says nothing about the rest of the program. **Nobody outside the project has reviewed
  it.**
- Signal's protocol has been studied publicly for years. SimpleX, Briar and the encryption library of Matrix have published
  outside reviews [18][13][9]. The Tox project itself lists a professional review as still to be done [15].

## When which program fits

| You want | Look at |
|---|---|
| the safest choice for everyday use with others | Signal |
| no phone number, and messages that wait | SimpleX, Session, Threema |
| to work without the Internet, over Wi-Fi or Bluetooth | Briar |
| calls and groups without a company | Jami |
| to try out a small messenger without an account, in a terminal | UmbraVOX, as a test |

## Sources

Read on 2026-12-28, mostly as search extracts of the named pages.

1. [WhatsApp: usernames](https://www.whatsapp.com/usernames-faq/)
2. [Meta: default encryption on Messenger, 2023](https://about.fb.com/news/2023/12/default-end-to-end-encryption-on-messenger/)
3. [Apple: encrypted RCS, May 2026](https://www.apple.com/newsroom/2026/05/end-to-end-encrypted-rcs-messaging-begins-rolling-out-today-in-beta/)
4. [Telegram FAQ](https://telegram.org/faq)
5. [Viber: end-to-end encryption in chats](https://help.viber.com/hc/en-us/articles/8909167863453-End-to-End-Encryption-in-Chats)
6. Signal: [phone number privacy](https://support.signal.org/hc/en-us/articles/6712070553754-Phone-Number-Privacy-and-Usernames),
   [sign-up without a number](https://support.signal.org/hc/en-us/articles/11197884108826-Phone-Numberless-Registration-for-Android-beta)
7. Threema: [how long messages wait](https://threema.com/en/faq/message-storage), [cost](https://threema.com/en/faq/cost)
8. [Wire: user registration](https://docs.wire.com/latest/developer/reference/user/registration.html)
9. Matrix: [encryption by default](https://matrix.org/blog/2020/05/06/cross-signing-and-end-to-end-encryption-by-default-is-here/),
   [review of vodozemac](https://matrix.org/blog/2022/05/16/independent-public-audit-of-vodozemac-a-native-rust-reference-implementation-of-matrix-end-to-end-encryption/)
10. [Chatmail relay FAQ](https://chatmail.at/doc/relay/faq.html), [Whonix on Delta Chat](https://www.whonix.org/wiki/DeltaChat)
11. Session: [where messages are stored](https://sessionapp.zendesk.com/hc/en-us/articles/4439131088665-Where-are-my-messages-being-stored),
    [FAQ](https://getsession.org/faq)
12. [SimpleX](https://github.com/simplex-chat/simplex-chat)
13. Briar: [how it works](https://briarproject.org/how-it-works/),
    [Mailbox](https://briarproject.org/news/2023-briar-mailbox-released/),
    [references to its reviews](https://en.wikipedia.org/wiki/Briar_(software))
14. Jami: [introduction](https://docs.jami.net/en_US/user/introduction.html), [FAQ](https://docs.jami.net/user/faq.html),
    [which servers it uses](https://jami.net/why-is-jami-truly-distributed/)
15. Tox: [offline messages](https://wiki.tox.chat/users/offline_messaging), [open work](https://github.com/TokTok/toxcore)
16. [Signal: post-quantum ratchet](https://signal.org/blog/spqr/)
17. [Apple: PQ3](https://security.apple.com/blog/imessage-pq3/)
18. SimpleX: [quantum resistance](https://github.com/simplex-chat/simplex-chat/blob/stable/blog/20240314-simplex-chat-v5-6-quantum-resistance-signal-double-ratchet-algorithm.md),
    [security summary by a third party](https://mintlify.wiki/simplex-chat/simplex-chat/security-and-privacy)
19. [WhatsApp post-quantum encryption, December 2026](https://postquantum.com/security-pqc/whatsapp-post-quantum-encryption/)
20. [Session: protocol v2, state](https://getsession.org/blog/session-protocol-v2-update)
