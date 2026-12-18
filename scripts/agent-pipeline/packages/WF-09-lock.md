# Task for goose: finding WF-09 — explicit lock and exit workflow (UVS-02/08, UAT-23)

First read and obey build/test-tmp/goose/RULES.md (standing rules). Then read
doc/recovery/FINISH-PRODUCTION-MVP.md section 3 (row "Lock/exit"), section 9 (WF-09), section 11
(UAT-23), and the current code for Go offline (src/UmbraVox/TUI/RuntimeReach.hs goOffline/goOnline),
startup/unlock (src/UmbraVox/App/Startup.hs), the identity store (src/UmbraVox/Identity/Store.hs),
SecureBytes (src/UmbraVox/Crypto/SecureBytes.hs) and quit handling in the TUI and
src/UmbraVox/Runtime/Headless.hs.

## Requirement (owner plan, binding)
"Lock or quit: stop listeners, requests, worker/relay sessions, clear mutable secrets best effort;
no identity use unlocked on lock. Unlock required; no memory-only conversation persists; disclose OS
memory limits." UAT-23: "Explicit lock and exit stop networking and release sessions; unlock resumes
remembered preferences under consent." Negatives: late callback after lock, outgoing/pending requests,
memory/file logs, unlocked store no auto-publish, wrong passphrase, core/dump policy, documented
RAM/swap limitations.

## What to build
1. A Lock action in the TUI (a key in the Privacy/Settings panel and a global shortcut that does not
   collide with existing keys; also listed in help) and in the strict profile. Locking:
   - closes every session (pinned and request) and every pending outgoing dial and incoming request;
     stops the listener, the DHT node and its workers, mDNS/LAN, presence publication, relay client
     sessions/parking and relaying for contacts; cancels their threads;
   - drops every in-memory secret it can reach: identity private keys, the unlocked store handle and its
     key, ratchet/session state, knock/capability caches, card secrets, message buffers and chat
     transcripts shown on screen (live-only: nothing persists); zero SecureBytes where the type allows;
   - bumps a lock generation: any late network/worker callback from before the lock is ignored (no state
     change, no UI event, a log line without secrets);
   - shows a locked screen that only offers Unlock (passphrase) and Quit.
2. Unlock with the passphrase re-opens the store through the existing unlock path (wrong passphrase:
   stays locked, same behaviour/limits as at startup), then restarts only what the stored settings
   allow (listener only if a setting permits inbound, DHT/LAN only if their stored switches are on;
   nothing that was off is turned on; no publication before that). Same identity, same contacts.
3. Quit (TUI and headless) runs the same teardown before exit.
4. Go offline stays a separate, weaker action (networking off, identity still unlocked); keep its tests.

## Tests (new suite `lock-workflow`, add to exactly one shard; reuse the TUI sim and TCP helpers)
- after lock: the listener port refuses connections; a peer's session ends; a pending request and an
  outgoing dial are gone; DHT/LAN/relay workers are stopped; the store handle and identity secrets are
  cleared (assert the IORefs/fields are empty or zeroed);
- a late callback (a message or request arriving on a pre-lock thread) after lock changes nothing;
- wrong passphrase keeps it locked; right passphrase restores the same identity and contacts;
- unlock does not enable DHT/LAN/inbound that were off, and re-enables what was on;
- quit runs the teardown (listener closed);
- the runtime log written during lock/unlock holds no passphrase, key or message text.
Also run the affected existing suites (find them with grep: tui-sim-*, privacy-switches, app-startup,
identity-startup, hardening-tcp, live-relay, relay-runtime, reach-mode, mvp-gate, mvp-scope).

## Docs
doc/QUICKSTART.md: how to lock/unlock/quit and the limits (best-effort memory clearing; RAM, swap,
core dumps and terminal scrollback are outside our control; how to reduce them). Threat model: update
the WF-09 related row(s). Plus the standing doc updates.

## Done means
`./uv build` clean (both logs grep-clean, dist PASS), new and affected suites pass, then full
`./uv test` (every shard passed), `./uv test secure-mvp-strict`, `./uv check` — one at a time.
Report: build/test-tmp/goose/lock-report.md. Then stop.
