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
| 5. Wording against the approved design, decided after review by several agents | UAT-01 3+ (no copy action; the full fingerprint is shown and can be selected); UAT-25 1+ (no forward action; a card is a link that can be passed on); UAT-27 4- (decided by gates, not by an installed test) | Decide, record as L22-xx, report to the owner. None is dropped without a record |
