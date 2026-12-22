# UmbraVOX links

The one written form of every `umbravox://` link (owner decisions D22-03 and
D22-20). Codec: `src/UmbraVox/Identity/Link.hs`; test suite `uri-link`.

## Syntax

```
link    = "umbravox://" kind "#" payload
kind    = "bootstrap" / "card" / "invite"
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
| `card` | contact card | 512 | 683 |
| `invite` | invitation | 1024 | 1366 |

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
- `card`, `invite`: still written and read as lower-case hexadecimal
  (`Identity/Card.hs`, `Identity/Pin.hs`). They change to this form when the
  contact card is moved to the codec (D22-03); hex cards then stop working.
