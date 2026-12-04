# Repository recovery update — change and validation record

Base: GitHub source ZIP comment `a696488480dc8f8df4edf1f44aedf2f912937540`.
The supplied archive, not a live branch or Git history, is authoritative for
this patch. SHA-256 recorded in source-manifest.txt. Do not overwrite unrelated
local work or a newer upstream tree without reviewing the differences.

## Changed source behavior (candidate, not release evidence)

- `uv`: always refresh bootstrap from current source using Go's incremental
  cache and atomic rename; no auto toolchain download or stale executable fallback.
- vmctl QEMU/Firecracker and legacy VM boot: clear stale status; configured
  status mandatory; reject invalid/missing/out-of-range value, hypervisor crash,
  and cancellation. Unconfigured interactive runtime retains process result.
- vm-init and fallback shell: propagate pipeline failure, reject empty commands,
  and treat status-write errors as failure. Serial logs remain diagnostic.
- Pre-release Go gate: missing/skip required checks counted as failures; grep
  execution errors and inventory-write failures rejected. Shell gate delegates
  to same implementation. Signing-key separation and guest routing still open.
- Named tests used by CI registered in Go wrapper; missing runtime binary is an
  error, and runtime extraction runs with pipefail/errexit. Bundle freshness,
  complete dependency handling and atomic artifact promotion remain open.
- Preflight noninteractive, verifies usable KVM device and required host tools;
  runtime auto host nix-build and download fallback disabled; explicit host
  build/test flags rejected; malformed builder hash sidecars rejected.
- CI: hosted read-only bootstrap lane replaces persistent self-hosted PR jobs.
  Full VM nightly/pre-release lanes are intentionally BLOCKED, no automatic
  nightly runs until provisioned. Native lanes and manual seed factory remain
  research-only. Manual application release creates research prerelease draft
  from existing version tag; no automatic publish. Existing external action
  pins preserved; setup-go uses pinned v5 commit and Go version from go.mod.
- Version.hs aligned to cabal 0.7.0 (unreleased); source plan and audit in docs.

## Executed checks

- PASS: isolated new Go verdict helper tests, Go 1.23.2, named files only
  (`GO111MODULE=off go test -v tools/pkg/vmctl/verdict.go tools/pkg/vmctl/verdict_test.go`).
  Covered valid zero/nonzero, missing, empty, negative, out-of-range, malformed,
  duplicate/multiline, overflow, cancellation, hypervisor failure and stale clear.
- PASS: temporary compatibility copy of tools only, module Go directives locally
  lowered to 1.23.2 **in scratch only**: `go test ./... -run '^$'` compiled all
  packages; `cd pkg/vmctl && go test ./...` passed. This is a diagnostic, not
  evidence of the required Go 1.26 build. Repository go.mod files unchanged.
- PASS: gofmt on edited Go files; `bash -n uv scripts/pre-release-check.sh`;
  PyYAML parsed workflows (not GitHub workflow execution).
- BLOCKED: actual `./uv help` fails because installed Go is 1.23.2 while repo
  requires 1.26; no GHC, Cabal, QEMU/KVM, Nix, Lean, Coq or F* in this environment.
  No actual guest boot, Haskell compilation, tests, proof, cryptographic or
  application assurance, CI run, packaging run, independent audit or release.
- No generated cryptographic files changed, no oracle sources modified, no
  signing keys generated, no commits/push performed. Lean models illustrative.

## Outstanding risks / next actions

MVP-01 is still open: per-run isolated output/cache and locks, stale runtime
artifacts, guest status/serial correlation and failure injection end-to-end,
validated guest provenance, full VM CI provisioning, strict VM-def parsing,
ext4 migration and reproducible seed factory. Do not run overlapping VM jobs
in one checkout. Host Nix policy is not fully enforced: legacy helper code,
clean --nix-gc, Signal update prefetch, local packaging scripts and native
research lanes still need cleanup; avoid them. SHA sidecar validates integrity
relative to downloaded sidecar, not independently authenticated provenance.
Existing full prerelease gate mixes host/guest checks and signing: redesign as
separate assurance and signing jobs; do not install GPG private keys in guest.
No actual secure profile/backend/protocol change is made yet; no claim that DHT
or other unsafe features are disabled in the current runtime. All MVP gates
must still pass; independent qualified review mandatory. See SECURE-MVP.md.
