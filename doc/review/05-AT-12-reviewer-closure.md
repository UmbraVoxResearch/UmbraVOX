# AT-12: independent reviewer closure

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: to be filled in.

## Scope

The acceptance test itself: "independent reviewer closure and owner exact digest acceptance". Any applicable
critical or high finding open, a missing review or a reduced scope means BLOCKED. It gathers the results of the
other packages in this directory. It cannot be done by an AI.

## Questions to answer

1. Has each package here a filled result by a qualified, independent person, on the same candidate?
2. Is every applicable Critical and High finding closed and retested?
3. Are the residual risks and deviations listed for the owner?

## Documents

- `doc/recovery/EXECUTION-AND-ACCEPTANCE.md` — row AT-12
- `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md` — AT-12
- `doc/recovery/FINISH-PRODUCTION-MVP.md` — section C and 'Independent review scope and threats'
- `doc/recovery/OWNER-DECISIONS.md` — D22-48

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| No outside review has been done | MVP-09 register: AT-12 BLOCKED; `UmbraVox/ReviewMark.hs` (`reviewed = Nothing`) |

## Known limits and open points

- Under D22-48 a release may go out with this open; it must then keep the mark.

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv evidence --fast
./uv check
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
