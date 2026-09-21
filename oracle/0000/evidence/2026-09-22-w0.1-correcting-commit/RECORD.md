<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.1 correcting commit record (G1-1..G1-7, G1-2)

Date: 2026-09-22

## Process note (G1-2)

Tips `4292b9b0` and `9c3bda62` were **red** under `make validate` before this
commit: `validate_handoff.py` rejected multiple active goals and incomplete
dependencies. Commit `9c3bda62` relaxed multi-active validation; this correcting
commit keeps multi-active but requires `parallel_with` + `interface_freeze_ref`
when an active goal depends on another active goal (ADR 0014 / D9: never across
an unfrozen interface).

## Empty commit note (G1-7 LOW)

`6fde18e6` is an empty commit whose message claims content; it is a no-op mistake
left in history — do not cite as a content-bearing tip.

## Changes in this commit

- G1-1: `oracle/0010/AC-STATUS.md` voided; AC9 FAIL; voided signing table preserved
- G1-3: `goals/0010` cites remediation/repair2/repair3 evidence paths
- G1-4: `goals/0023` carries Finding ledger + Salvage list from draft r3
- G1-5: `GOAL-0011-INTERFACE-MAP.md` no longer claims 0010 complete at 9060cffe
- G1-6: ADR 0014 expanded; GROK_HANDOFF stale parallel rule removed
- G1-7: W0.4 in work_packages; 0023 liveness AC restored; 0024 depends_on clarified
- G1-2: validate + foundation tests for parallel_with / oracle AC-STATUS

Independent review: `oracle/0000/evidence/2026-09-22-w0.1-independent-review/REVIEW.md`
