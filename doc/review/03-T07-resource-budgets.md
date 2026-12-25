# T07: resource budgets, timeouts and interoperability

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

The budgets, timeouts and limits of the client, the DHT node and the relay (T07: "derive from measurements and
hostile workload tests"). Group budgets are after the first MVP.

## Questions to answer

1. Are latency, memory, CPU and bandwidth budgets defined, and measured on the target hardware?
2. Do the limits hold under hostile load?
3. Is the throughput of the extracted AES-256-GCM acceptable for the use the documents describe?
4. Is accessibility (keyboard, small terminal) acceptable?

## Documents

- `doc/recovery/OWNER-DECISIONS.md` — row T07
- `doc/recovery/LIVE-RELAY.md` — Limits
- `csrc/extracted/README.md` — measured AES-256-GCM rate (about 0.10 MB/s in the 2-vCPU build VM, AGENTS.md)
- `doc/recovery/UX-STUDY.md`

## Source files

- `src/UmbraVox/App/Defaults.hs`
- `src/UmbraVox/Network/RateLimit.hs`
- `src/UmbraVox/Network/LiveRelay/Places.hs`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| Client limits: 64 inbound connections, 16 pending requests, 8 held messages, 10 minutes per request, 65536-byte frames | `App/Defaults.hs`; `dos-mitigation`, `contacts` |
| Abusive input is bounded | `dos-mitigation`, `dht-adversarial`, `fuzz-connection`, `live-relay` |

## Known limits and open points

- The documents show no agreed budget figures for latency, memory, CPU or bandwidth. T07 is open.
- No accessibility evaluation by users has been recorded; the study with people is required before full release (D22-11).

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv exec -- bash scripts/dev/suites.sh dos-mitigation dht-adversarial fuzz-connection live-relay extracted-gcm
./uv test soak
```

## Result (to be filled in by the reviewer)

- Reviewer (name, affiliation, qualification):
- Independent of the authors (state how):
- Date:
- Commit reviewed:
- Package or artifact digest reviewed (if any):
- What was read and run:

| Finding no. | Severity | Where (file, function) | Description | Recommendation |
|---|---|---|---|---|
| | | | | |

- Verdict:
- Conditions and residual risks:
- Signature:
