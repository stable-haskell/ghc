<!-- SPDX-License-Identifier: Apache-2.0 -->
# Event-review batch integrate record (waiver + 4 tip-exact WPs)

Authority: `coord/verdicts/OPERATOR-DECISION-REVIEW-EVENT-ADR0016-2026-09-29.md`
(scoped event review in parallel; held tip-exact integrations may land).

## Batch (oldest first, master `6e9f33db` -> `4ae7caf9` + record + hashes)

- `a157ffb8` governor: ADR 0016 event-review waiver
  (`state/review-stop-waiver.json`, event trigger only, expires at
  the next `review-*` tag). `review_status.py` exit 0 (soft).
- `bfe28723` governor: HELLO compile-census evidence record (was
  untracked; 6 files, data only).
- `90244256` XB-1 `3ecf5a8c` tip-exact (verdict `XB-1-3ecf5a8c.md`).
- `bd2a794c` governor: JSTG-V2 re-pin `79d4aca993806d99` ->
  `19286560cd9ea006` (XB1-1; digest recomputed locally, matches
  the verdict).
- `47aee07e` CX-123 `2eac49b8` tip-exact (verdict `CX-123-2eac49b8.md`).
- `1d111e8c` H2A-CSTRING `7e021e3b` tip-exact (verdict
  `H2A-CSTRING-7e021e3b.md`; supersedes `fe25d8e5`).
- `4ae7caf9` TL-9 fix `caf23a18` BY SHA tip-exact (verdict
  `TL-9-caf23a18.md`; supersedes `26bf9c3f`; Codegen.java
  auto-merged, the `:1099`/`:1107` guards).

Every merge was preceded by a clean `merge-tree` vs the then-current
master. No conflicts anywhere in the batch.

## Follow-ups recorded (not in this batch)

- XB1-2/XB1-3 LOW (Admission line citation; lane negative + list
  membership test).
- CX123-1/2/3 (unreachable refusal branches; constructors-check with
  X-cycle; X-cycle/X-statics extend `fillCafs`, no second pass).
- H2A LOWs (stdout hygiene; `H2aCStringCheck.java:21` wording;
  failing-first log to tracked evidence). H2F-1 owned by
  HELLO-PLUSADDR (relayed to the writer before its tip).
- TL9F-1/2 LOW (P11 probe; dataToTag# probes; shared helper).

## Gate quotes

See `coord/REVIEW-QUEUE.md` INTEGRATED rows: `goal0005-negative`
and `e2e` on the merged tree (CX-123 condition), plus `make check`
after the last batch commit (operator rule).
