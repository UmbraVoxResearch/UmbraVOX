# Closing the partly covered claims (plan of 2026-12-24)

The claims are in [UAT-REGISTER.md](UAT-REGISTER.md). This sorts those marked PARTLY after `manifest` passed. A group is a
work order, not a result: a row changes only when its check exists and passes. No new product features come from this list.
If a new check shows a product fault, the fault is fixed.

| Group | Claims | Work |
|---|---|---|
| 1. The test exists but runs only on the development build, or the row is older than the strict list | UAT-04 1+; UAT-05 3-, 5-, 7-; UAT-07 3-; UAT-10 4-; UAT-11 3+, 6-; UAT-12 4-, 5-; UAT-15 2-, 3-; UAT-22 3-; UAT-25 3-; UAT-27 1+; UAT-28 2-, 3- | Add the missing suites to `secureMVPSuites`; check for each row that the named case decides the whole claim, then correct the row |
| 2. A case in a suite is missing | UAT-01 2+; UAT-05 4-, 6-; UAT-07 2-; UAT-08 3-, 6-; UAT-09 2-; UAT-14 5-; UAT-15 1+; UAT-16 4-; UAT-20 2-; UAT-22 2+; UAT-24 3-; UAT-26 1+, 4- | Write the case, on the strict list |
| 3. A step on the installed app is missing | UAT-02 3+, 7-; UAT-03 1+; UAT-04 6-; UAT-08 2+ (`uat-power`); UAT-12 1+; UAT-13 3-; UAT-14 1+; UAT-17 1+; UAT-18 1+; UAT-19 2-; UAT-20 1+; UAT-23 4-; UAT-32 2+ | Extend the existing scenarios, few runs |
| 4. Build tooling | UAT-33 1+, 2- | Go tests |
| 5. Wording against the approved design, reviewed by three agents | UAT-01 3+; UAT-25 1+; UAT-27 4- | Decided: L22-14 (a small change), L22-15 (a recorded limit), L22-16 (a check on the packaged executables) |

Corrections by the acceptance reviewer (2026-12-24): UAT-07 3- and UAT-15 3- are treated as group 2 (a case is probably
missing); UAT-16 4- and UAT-22 3- also need an installed step (group 3); the "no screen" remarks at UAT-02 7- and
UAT-22 2+ are out of date, since the import screen exists and `manifest` uses it.

**Result of groups 1, 2 and 4 (2026-12-24):** the new cases passed in the strict and development builds; none was tried
against a deliberate product fault. Still PARTLY from these groups: UAT-05 3-, 14 5-, 15 2-, 15 3-, 16 4-, 22 3-, 24 3- and
26 1+; the register says what is missing at each. UAT-08 2+ is closed by `uat-power`. The new
steps on the installed app closed 11 claims of group 3; after a product fault was fixed, `manifest`
closed UAT-17 1+ and 22 3- too. Suite cases then closed
15 2-, 15 3-, 18 1+ and 24 3-. 6 claims are PARTLY: 05 3- (the 10-minute wait, to run on the installed app), 14 5-,
02 1+ and 23 2+ (consent per network, D02-B, a product fault found in the review: L22-17), 26 1+ and 32 2+ (the guide's commands, to run on the installed app). The last two ask
for documents (FINISH-PRODUCTION-MVP.md: "documented rotation/health", "documented install/update/uninstall").
