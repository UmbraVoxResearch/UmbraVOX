# Second-pass critical analysis — 2026-12-03

Status: **research recovery; NO-GO for sensitive use**. Base is the supplied
first recovery archive, ultimately the source ZIP at commit
`a696488480dc8f8df4edf1f44aedf2f912937540`. This is a review and targeted
remediation, not an independent security audit or completed secure MVP.

## Scope update following owner request

This review originally evaluated direct-only/process-lifetime identity scope.
That scope is superseded for the proposed usable MVP by USABLE-MVP.md,
OWNER-DECISIONS.md and EXECUTION-AND-ACCEPTANCE.md. Statements below about
excluding all discovery/identity persistence describe the earlier profile;
selected LAN discovery, protected contact/identity persistence and Internet
connectivity require the newly specified work orders and tests. Source fixes
and toolchain limitations below remain applicable. No new runtime feature was
implemented in this documentation update.

## Findings and candidate corrections

| ID | Priority | Source evidence and disposition |
|---|---|---|
| R2-01 | Blocker | `uv` / `cmd_exec.go`: shared output and cache allowed overlapping commands to interfere. Stateful wrapper invocations now take a nonblocking Linux `flock` on the checkout directory (outside `build/` cleanup). Exec/dev/run rotate the prior output to private history and create a fresh share. Direct binary/script invocations are NOT covered; do not use concurrently. Full run-token/serial correlation and cache isolation still open. |
| R2-02 | Blocker | `disk/source.go` / `vm-init/main.go`: fallback to stale guest binary, ignored source/mount/cache/copy/link errors and stale ready marker. Fresh guest init now cross-compiles from exported snapshot, refuses failed compilation, no shell fallback; required setup errors stop execution; fresh workspace copy; log/status publication checks. Source export excludes known app data/agent state but still contains other untracked files. Use clean dedicated checkouts; tracked-only candidate export is pending. |
| R2-03 | High | `vmctl/verdict.go`: unbounded status read and special/symlink files. Reject nonregular, oversized status and malformed values; guest writes via temporary file/rename after log sync. Not a proof of honest guest execution. |
| R2-04 | Blocker | `cmd_buildtest.go`: multiple extraction failures masked by conditional/semicolon chain; previous runtime could survive failed build; host rename/chmod errors ignored. Strict extraction, missing dependencies fail, old runtime invalidated before build, host checks regular nonempty binary/loader and rejects symlink/special entries before promotion. No full ELF/dependency or source-digest attestation yet. |
| R2-05 | Blocker | `cmd_check.go`, `scripts/release-reproducibility-check.sh`: missing SBOM passed diagnostic helper even in legacy pre-release; failed release builds ignored, stale artifact possible, unequal hashes could exit 0. Legacy release check and reproducibility script now explicitly BLOCKED; former diagnostics retained for reference. Do not re-enable until real independent candidate-bound evidence and isolated signing implemented. |
| R2-06 | Blocker | `cmd_e2e.go` and `cmd_buildtest.go`: E2E checked binary existence, not communication; ephemeral built image then tested in existing guest; empty deferred test counted as success. These commands now return nonzero with reason; Haskell empty suite rejected; missing differential suite dispatch entries added; Go registered suites sorted. `all` means registered development suites, not comprehensive assurance. |
| R2-07 | High | `cmd_run.go`: `--port` bypassed deny-all policy, enabling QEMU user networking and potentially host exposure. Port forwarding now refused; unknown options rejected. Runtime explicitly research-only. Direct endpoint networking in production must be designed and tested separately. |
| R2-08 | High | `cmd_maintenance.go`: `clean` removed all build artifacts despite saying images kept; `--all` deleted user data, ignored errors, host Nix GC. Now build-only cleanup; `--all` includes VM images; errors nonzero; host Nix GC rejected. |
| R2-09 | High | `cmd_image.go` / `download.go`: partial decompression could leave an accepted cache file, download limit could silently truncate, predictable temporary path. Atomic gzip replacement after sync/close, unique download temp and oversize rejection. Downloaded sidecar is NOT independent provenance; cached seed still unverified and may mismatch requested version. Do not accept it as assurance evidence. |
| R2-10 | Medium | `nix/vm-image.nix`: systemd dev-init timeout of 60 min contradicted host 120-min verify. New guest image uses host-owned deadlines; rebuild required. Existing cached image not changed. |
| R2-11 | Blocker | `cmd_release.go`: local application packaging could bypass release acceptance. Normal CLI packaging now blocked pending candidate-bound release gates. Legacy scripts/tools can still run directly; not an adversarial policy enforcement boundary. Hosted research source/seed drafts remain allowed, not secure app releases. |
| R2-12 | High/open | `Handshake.hs` uses reference ML-KEM; generated FFI delegates to Haskell, extended Ed25519 semantics need compatibility review. No crypto patch made without runtime toolchain and protocol review. Fix active execution paths before any secure release. |
| R2-13 | Critical/open | `DoubleRatchet.hs` already contains partial skipped-key zeroization/expiry work; do not blindly replay M40.32 patches. Verify aliases, all exit paths, failed authentication/state rollback, cache lifetime and persistence. Disabling persistence removes a disk exposure, not in-memory key lifecycle risks. |
| R2-14 | High/open | M24.4 transport identity binding still needed for direct messaging, even if DHT-specific follow-on is deferred. Prove verified peer identity is bound through handshake, transport and UI; reject unknown peers before application messages. |
| R2-15 | Medium/open | Old milestones collide (e.g. M41 identity-export vs tiny-core label, M24.4 in multiple sections). Use MVP IDs plus source path and finding title, not milestone number alone. Preserve original ledger. |

## Minimize elapsed time without lowering assurance

1. **MVP-01a (immediate development baseline):** provision exact Go 1.26 and a
   dedicated Linux KVM host; validate the recovery delta, boot a trusted research
   guest, capture actual `true`, `false`, pipeline, missing/malformed status,
   setup-failure, timeout, lock and stale-output behavior. Measure first build,
   cache reuse and peak storage. This is a development prerequisite, not a
   release gate. Do not spend weeks on optional hypervisors or nix-free migration.
2. **In parallel before backend selection:** freeze MVP threat model and precise
   normative wire/identity design, trace real TUI/CLI entrypoints and crypto
   call graph, start excluded-feature containment, write negative tests and
   engage independent reviewer. These tasks do not need a functioning guest
   to begin; execution evidence does. Treat the existing chaste flag as a
   starting point only. No broad framework rewrite.
3. **Decision gate MVP-02:** choose a single approved provider and a compatible
   versioned identity/protocol design. OpenSSL is a candidate, not an approval;
   stock Ed25519 seed APIs are not assumed equivalent to extended private keys.
   Validate exact encodings, private-key representation, KEM semantics, context
   separation, secret lifecycle, supported version, license and known-answer
   vectors. If legacy wire cannot be safely preserved, isolate a new version;
   do not silently interoperate. Owner approval of interim provider exception
   is required before making it a distributable backend, not just at release.
4. **Implementation parallel lanes:** strict runtime containment/UI, verified
   identity binding and handshake, native crypto and FFI, ratchet atomicity and
   secret lifecycle, QA and adversarial integration. Work on disjoint modules
   with explicit interface contracts. Integrate short reviewable changes.
5. **MVP-01b + MVP-09/10:** before candidate acceptance, require trusted seed
   manifest, fixed inputs and exact commit/source snapshot, clean independent
   caches, run-specific artifacts/verdict, actual installed peer integration,
   dependency/ELF inspection, signed candidate digest/SBOM/NOTICE. Never use
   warm dev build as reproducibility evidence. Keep signing key outside build
   guest; no release if any mandatory result missing/skip/unverified.
6. **MVP-11:** qualified independent review starts at design stage and finishes
   on exact candidate; fix and retest all applicable critical/high findings.
   Owner releases only the reviewed digest. Full charter remains a separate
   program; Lean pilot is supplementary, not an MVP critical-path dependency.

## Security acceptance refinements

- User workflow: process-lifetime identity is deliberate. Display canonical
  fingerprint and instructions for independent authenticated verification.
  Restart changes identity; reconnect within process requires new session
  state and fresh key establishment. No TOFU/automatic identity trust, no
  message delivery before verified peer binding and key confirmation. Explicit
  unverified/verified/disconnected UI states. No anonymous/censorship-resistant,
  post-quantum authentication, or life-critical claims.
- Test actual installed binaries, not just pure crypto functions: two endpoints,
  correct/wrong expected identity on both sides, protocol mismatch, malformed
  and oversized input, interrupted handshakes, duplicate/replayed ciphertext,
  reconnect, concurrent receive/send, queue bounds, counter exhaustion, RNG
  error, failed AEAD without committed state, close/cleanup and peer termination.
  Capture test IDs and results with source and artifact digest. Require a
  separate isolated network test LAN; do not undo default deny-all to get tests
  green. Direct endpoint availability and NAT limitation documented.
- Build profile containment: excluded CLI/config/wire paths fail closed;
  audit transitive imports, linker symbols and actual crypto calls; no reference
  crypto operating on secrets, no silent fallback. Test no identity/ratchet/
  message writes, crash dumps/logs, clipboard or history persistence; distinguish
  app behavior from OS swap/core dumps/terminal scrollback. Require host
  hardening guidance and explicit limitations. No promise of complete erasure
  in a garbage-collected language without measured evidence.
- Proofs: Lean models need checked theorems, documented assumptions and a
  concrete conformance mapping; existing F*/Coq proofs preserved. A test,
  assumption count or model proof alone is not a proof of runtime behavior.
- Evidence record per gate: gate ID, commit and tree digest, toolchain/image
  digest, exact invocation, environment, start/end, exit status, test cases
  executed, log digest, artifact digest, reviewer, status (PASS/FAIL/BLOCKED).
  Explicit coverage mapping for excluded features. Sign only approved final
  artifact manifest; a checksum supplied next to an image is not a trust root.

## Validation and residual limitations

See `SECOND-PASS-VALIDATION.md`. No runtime protocol or crypto behavior has been
verified. New shell/Go fixes and Haskell suite dispatch edits are candidates;
require target Go 1.26 + actual guest and Haskell execution before marking any
MVP gate complete. The lock is cooperative, not a security sandbox; do not edit
or run multiple jobs in a worktree while a build is in progress. Output history
can grow and may contain logs; protect it and clean it using `./uv clean`.
Guest write access is still a trust boundary: 9p, guest-origin artifacts,
serial verdict conflicts, timeouts and orphan QEMU after abrupt host kill need
end-to-end failure injection. Existing builder and other legacy VM lanes are
not fully covered. Source snapshots and caches are not yet content-addressed.
