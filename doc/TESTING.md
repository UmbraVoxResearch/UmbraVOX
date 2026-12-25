# Testing

All tests run in virtual machines through `./uv`. A test that was skipped,
crashed, timed out or did not run counts as failed.

## Commands

| Command | What it checks |
|---|---|
| `./uv test` | The required suites, split into groups. Each group is its own process with its own time limit. |
| `./uv test required` | The same suites in one process; shows interference between suites. |
| `./uv test NAME` | One suite or group. `./uv test --list` prints the names. |
| `./uv test secure-mvp-strict` | The gate for the release profile, on a release-profile build. |
| `./uv check` | Static checks and build checks (below). |
| `./uv verify` | The F* proofs. Takes hours. |
| `./uv evidence --fast` | The list of assumptions, proof hygiene and the Coq proofs. |
| `./uv coverage --check` | Coverage against the [targets](MCDC-TARGETS.md). |
| `./uv fuzz differential` | Random inputs compared between implementations. |

`test/shards.txt` puts every required suite into exactly one group; the test
program refuses the file otherwise. Groups marked `post-mvp` run and are
reported, but do not count for the first release.

## Checks

`./uv check` runs all of these; `./uv check NAME` runs one.

| Check | Fails when |
|---|---|
| `lint`, `format`, `license` | a file breaks the layout rules or lacks a license header |
| `complexity` | a function is more complex than the limit of 8 |
| `warning-gate` | a compiler warning would not stop the build |
| `isa-baseline` | compiled code needs more than SSE4.2 |
| `generated-headers`, `generated-drift`, `extracted-drift` | generated or extracted code differs from its source. In a full run, `generated-drift` only reports |
| `provenance` | a C file is not registered with its origin and role |
| `workflows` | a CI file is invalid or has a trigger that is not allowed |
| `mvp-reachability` | a released program imports an excluded module |
| `assurance` | the [assurance matrix](assurance-matrix.md) is older than the cryptographic code |
| `oracle-assurance` | a known-bad cryptographic input is accepted, or a test program crashes |
| `sbom` | `build/sbom.cdx.json` is missing or out of date (run `./uv sbom` first) |
| `dist` | `dist/` is not the unchanged output of a build of this checkout (run `./uv build` first) |

## The installed program

`./uv vm testnet SCENARIO` installs the package from `dist/` on virtual
computers, connects them through a virtual network and drives the program
through its terminal. It needs `./uv build` and, once,
`./uv vm build-testnet-image`.

| Scenario | Covers |
|---|---|
| `manual`, `journeys`, `uat` | first start, cards, requests, chat, verification, blocking, settings |
| `lan`, `nearby` | discovery on the local network |
| `dht`, `manifest` | Internet discovery and imported lists |
| `nat`, `uat-relay` | home routers, relays, relay-only |
| `uat-crash`, `uat-power` | the program or the computer stops without warning |

`./uv vm distro` runs the package on an unmodified Debian image. The
[test network](recovery/TESTNET.md) document explains the machines and the
result files.

## Tests of the build tools

The Go tools are the one part tested on the host:

```bash
cd tools && go test ./...
```

## Continuous integration

GitHub runs the Go tests when a release tag is pushed. The full suites need
KVM and run on a developer's machine; the nightly and pre-release workflows
stop at their first step because no such runner is set up.
