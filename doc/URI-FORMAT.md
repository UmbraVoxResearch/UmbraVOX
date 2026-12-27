# UmbraVOX links

The one written form of every `umbravox://` link. Codec: `src/UmbraVox/Identity/Link.hs`; test suite `uri-link`.

## Syntax

```
link    = "umbravox://" kind "#" payload
kind    = "bootstrap" / "card" / "entry"
payload = 1*( ALPHA / DIGIT / "-" / "_" )
```

The scheme and the kind are lower case. There is no authority, path, query,
padding, percent encoding or second `#`.

`payload` is base64url (RFC 4648 section 5) of the payload bytes:

- no `=` padding;
- the unused bits of the last character are zero;
- a length of 4n+1 characters encodes nothing and is refused.

So every byte string has exactly one link per kind, and a link that decodes
and encodes again is the same text. A reader refuses any other text.

## Kinds and limits

| Kind | Payload | Most bytes | Most payload characters |
|---|---|---|---|
| `bootstrap` | signed bootstrap manifest | 3000 | 4000 |
| `card` | contact card | 854 | 1139 |
| `entry` | signed entry code (relays to start with) | 1600 | 2134 |

The length is checked before decoding. An empty payload is refused.

## Pasted text

A link may arrive wrapped by a mail program or a chat. The input removes
spaces, carriage returns and line feeds from the pasted text, then reads it
strictly (`cleanPastedLink`, then `parseLink`). Nothing else is removed: a
tab, another control character or a non-ASCII space makes the link invalid.
This is a step of the input, not a second written form: links are always
written without any of these.

## Meaning

The link only carries bytes. The payload is untrusted: each kind's parser
checks structure, version and signature, and reading a link stores, trusts
and contacts nothing.

## Status

- `bootstrap`: this form from the start.
- `card`: this form since A7 part 4a; hex card links are refused. The card
  is version 3: one or two relays and, only to invite directly, addresses. A
  version 2 card is refused as made by an older version.
- `entry`: one to four relays, each with its host, port, relay key and
  announce key, a sequence number and an expiry, signed. The signature shows
  that the code is unchanged; it is not a reason to trust the signer.
- `invite`: removed (D22-27). Contact cards replaced invitations. An old
  `umbravox://invite#` link is refused with the advice to ask for a contact
  card, and is not read.
