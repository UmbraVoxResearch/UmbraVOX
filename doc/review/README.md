# Packages for outside reviewers

**UmbraVOX has not been independently verified.** No outside experts have checked its security yet. Each file here
is one review that is still open (D22-46, D22-48). The result forms are empty. Only the reviewer fills them in.

| File | Review | Asked by |
|---|---|---|
| [01](01-T01-T03-formats-and-limits.md) | Protocol, formats, labels, limits, DHT (T01, T03) | technical decision register |
| [02](02-T04-relay-and-connectivity.md) | Live relay and connectivity (T04) | technical decision register |
| [03](03-T07-resource-budgets.md) | Budgets, timeouts, interoperability (T07) | technical decision register |
| [04](04-T08-release-evidence.md) | Exact release, digests and statements (T08) | technical decision register |
| [05](05-AT-12-reviewer-closure.md) | Reviewer closure (AT-12) | acceptance register |
| [06](06-WP-15-oracle-assurance.md) | Oracle test assurance (WP-15) | UVX-SEC-001 |
| [07](07-MVP-11-system-audit.md) | System audit (MVP-11) | work orders |
| [08](08-charter-stage-5-crypto.md) | Own cryptographic chains (charter stage 5) | project charter |

Not packaged, because the feature is after the first MVP: group membership (T05), rendezvous service (T06),
scrypt and VRF (T02, T14). The usability study with people (REV-D1, D22-11) is not a security review and has its
own document, `doc/recovery/UX-STUDY.md`.

## Before handing over

1. Fill in the candidate commit in each file, and check each file against that commit.
2. Add the features that are combined after these files were written: the findable node setting (D22-06) and the
   "Bootstrap Peers and Relays" screen, with their suites and threat rows.
<!-- check after combine -->

## Report

A finding is reported to the project owner with its severity and a way to reproduce it. A finding is closed only
after a fix and a retest on a named commit.
