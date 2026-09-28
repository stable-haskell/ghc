<!-- SPDX-License-Identifier: Apache-2.0 -->
# X0-FRONTEND-PANIC INTEGRATE record

## Verdict

`coord/verdicts/X0-FRONTEND-PANIC-3d3fdb68.md`:
INTEGRATE-WITH-FOLLOW-UPS, tip-exact `3d3fdb68` only.
Merged onto master `f3249542` (HARNESS-UNCAUGHT +
SPEC-GEN-A1 batch) as merge commit `fe196f89` — the two
reviewed commits land bit-for-bit, no re-cut. The reviewed
worktree was not moved. Merge-tree clean (bare hash).

## What landed

| SHA | Subject |
|---|---|
| `a5c3b35d` | X0: derive StgConApp arg_reps from the DataCon |
| `3d3fdb68` | X0: regression tests for strict-constructor export |

Owned files only (`frontend/src/GhcJvm/Frontend/Export.hs`,
`tests/e2e/test_frontend_strictcon.py`,
`tests/e2e/fixtures/x0-strictcon/`). Author exact, trailer
check 2/2 ok. No MANIFEST/SHA256SUMS on the branch
(governor refreshes at integration, this batch).

## Failing-first (governor-confirmed on master)

Base binary panics with `mkSeqs shouldn't use the type arg`
at both levels (logs preserved under
`oracle/0000/evidence/2026-09-28-x0-base-failures/`); tip
exports. Reviewer verified byte-identical JSTG for all
previously-working inputs and 6 previously-panicking probes
now exporting.

## Gates (quoted, master `fe196f89`)

```
make frontend-test          → RC 0
python3 -m unittest tests.e2e.test_frontend_strictcon
Ran 5 tests in 49.724s
OK
```

Note: the first master run failed 4/5 on a stale pre-fix
frontend binary in the main checkout's `.build`; `make
frontend` rebuilt (identical derivation) and the re-run is
5/5 green. Not a tip defect.

## Follow-ups

- X0-1: folded into X0b (`coord/tasks/X0B-OPAPP-REPS.md`).
- X0-2 (governor, this batch): V6.2 wording fixed
  ("derived from the constructor's `DataCon`"), normative
  pin `9cc288de19ecc683` → `79d4aca993806d99`
  (operator-authorized; frozen test green).
- X0-3 (governor, this batch): base-failure logs moved to
  tracked evidence (`2026-09-28-x0-base-failures/`, 28K).
- X0b (new WP, HELLO blocker): StgOpApp result reps
  (`coord/tasks/X0B-OPAPP-REPS.md`), running.
