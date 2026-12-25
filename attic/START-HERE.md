# UmbraVOX production MVP completion handoff

**Owner decisions adopted:** 2026-12-18. Source baseline archive revision
`adf73048040f1c9a221e49c955ca58b98d0e58a0`. **Not a production-ready binary
release.** This complete source archive includes an updated engineering and
release contract. It does not implement the remaining product or build code.

## Start your agent

Open [doc/recovery/agent-prompt.md](doc/recovery/agent-prompt.md) and submit its quoted instruction, or use:

> Finish the UmbraVOX production MVP according to AGENTS.md, doc/recovery/HANDOFF.md, doc/recovery/agent-prompt.md and doc/recovery/FINISH-PRODUCTION-MVP.md. Implement the approved decisions, produce all supported-target packages in dist/ on each product build, close all applicable gates with real VM-based evidence, and stop before publication pending independent review and exact owner release authorization.

Read [binding engineering plan](../doc/recovery/FINISH-PRODUCTION-MVP.md), [decision register](../doc/recovery/OWNER-DECISIONS.md), [execution baseline](../doc/SECURE-MVP.md) and [handoff](../doc/recovery/HANDOFF.md).

Use a trusted existing Git checkout at the base revision. This is an updated ZIP source distribution, not a repo with Git history. Apply its changed/new documents into the checkout, review the manifest/diff, preserve modes/symlinks, and commit via AGENTS.md rules. Do not replace a newer source tree without reconciling changes. HANDOFF-PACKAGE-MANIFEST.json lists the changed/new files and original archive SHA-256. No implementation changes or test results are represented by this documentation amendment. Full original source and all unchanged entry bytes are preserved.

Owner approval is product direction only. Release remains NO-GO. No production keys or deployment credentials are included.
