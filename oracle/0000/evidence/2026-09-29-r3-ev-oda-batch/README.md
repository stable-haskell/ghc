<!-- SPDX-License-Identifier: Apache-2.0 -->
# R3 + EV OD-A batch record (one tag: review-1930)

Authorities: `coord/verdicts/W1.7-R3-bdef12d9.md` (INTEGRATE per
OD-A; event review = `W1.7-R3-189bff0a-REVIEW.md` + text-delta
review) + `coord/verdicts/EV-GOVERNANCE-69dc895c.md` (ACCEPT, OD-A;
event review = `EV-GOVERNANCE-69dc895c-REVIEW.md`). OD-A:
`OPERATOR-DECISION-ADR-TRIGGER-GOALS-2026-09-29.md` (ADR review =
event review; land + move tests + tag in one batch).

## Batch (master `d3c6a2e6` → tag)

- R3 merge (tip-exact `bdef12d9`, carries accepted `189bff0a`
  code): Thunk/R3 checks/SelfCheck + the ADR 0013 note.
- Note pin `e19c7fa8b124a7bc` (recomputed; freeze 4 OK).
- R3-8: `r3-checks` target (8 harnesses) in `CHECKS` + `check`
  (rc 0, 55 ok; gating 4/4).
- EV merge (tip-exact `69dc895c`; one freeze-pin conflict:
  kept erratum `f304b221` + note pin; all four digests
  recomputed-matching). EG-2 adoption in the merge message.
- EG-9: §6 header pointer + ADR16 re-pin `cce6ae8a5df478c3`
  (recomputed; freeze 4 OK).
- goal-state: 0025 active + 0026 draft entries + `active_goals`
  (goal tests 22 OK; minimal diff).
- Review-state test moves to review-1930 (live literals; waiver
  test renamed with UNCHANGED assertions — no waiver cycled in
  the 1851 interval; see the in-test comment for the convention).
- Hashes refresh; tag `review-1930` on the hashes commit;
  `make check` quoted green after (see the INTEGRATED rows).
- UNSIGNED tag (governor holds no signing key); operator may
  countersign or replace.

## Follow-ups (not in this batch)

- R3: reader-side payload acquire (R3F-4) + R3F-2/3/7
  (dispatched WP); R3F-1 closed by this batch.
- EV F1–F4 LOW (target_defined schema share with TAGTOENUM F6;
  test-seam classpath; AC15 counting + X0 dep; Primops line refs).
