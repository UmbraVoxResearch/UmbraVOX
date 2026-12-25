# Agent execution prompt — finish production MVP

**Owner-approved scope: MVP-S01–MVP-S12 and MVP-BUILD-01 (2026-12-18).**

Copy/paste the following instruction into your engineering agent while in a trusted Git checkout containing this handoff:

> Finish the UmbraVOX production MVP. Read AGENTS.md and doc/recovery/HANDOFF.md first, then doc/SECURE-MVP.md, doc/recovery/OWNER-DECISIONS.md, doc/recovery/FINISH-PRODUCTION-MVP.md and doc/recovery/EXECUTION-AND-ACCEPTANCE.md. Treat the twelve approved MVP decisions and MVP-BUILD-01 as binding. Preserve all other prior decisions, security/crypto assurance policies, the original charter and deferred work. Execute the work orders, implement and test real functionality, and create dist/ native distributables for every qualified supported target on every normal product build. Do not merely produce another plan. Close the static WF findings and prior applicable security work, the full existing AT gates and all UAT-01–33, with VM-based, exact installed candidate evidence. Use only ./uv; no host compiler/Nix shortcuts or gate bypass. Request owner decisions only at specific outstanding technical/release gates; keep working on unblocked tasks. Never claim a skipped/failed/unrun test or AI review is a pass. Prepare complete reproducible release artifacts, signing/evidence manifests and operator/user instructions; require actual independent expert review and owner exact digest authorization before production publication. Update the living handoff, TODO, status, threat model and acceptance register after every change. On a blocker, document exact evidence, next actions and dependencies, then continue other safe work. After R3 continue R3.1+ and the original charter.

## Operating sequence

1. Confirm source archive baseline and apply this documentation update to the real authorized Git checkout. Source archive is not itself a Git checkout. Never create a false revision identity.
2. Read older recovery docs in light of the explicit amendment; consult full plan, AT/UAT gates and preserved decision text. Do not ask the owner to repeat accepted decisions. The full plan is the execution contract.
3. Work from the current handoff, existing MVP TODO and UVS-00–11/UVS-BUILD-01. First trust runner and baseline; design and independent reviewer engagement in parallel; complete product and crypto assurance; exact installed candidate then release.
4. Record actual verification through ./uv only. Required blocked results stay BLOCKED, even if other code is complete. Resolve environment prerequisites, never bypass. Before publication seek real independent reviews and owner authorization, including the precise platform policy if prior browser gate needs clarification.
5. Deliver an owner-reviewable candidate and honest result matrix, not a falsely signed/published release. Preserve all deferred work and continue.

The previous handoff prompt is retained in agent-prompt-pre-mvp-s.md for historical context only.
