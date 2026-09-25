<!-- SPDX-License-Identifier: Apache-2.0 -->
# Evidence — R-4 / R-5 STM lock-order + TVar snapshot

**Branch:** `agent/grok/r4-r5-stm`
**Base:** `f533b7c3`
**Authority:** `coord/tasks/R-4-R-5-stm.md`,
`coord/reviews/AUDIT-2026-09-23-VERIFY-RTS-CONC.md`

## Defects

- **R-4 HIGH:** `StmTxn.lockOrder` sorts by `System.identityHashCode` only;
  colliding TVars yield insertion-dependent ABBA deadlock (ProbeLockOrder).
- **R-5 MEDIUM:** `TVar.snapshot` retry branch reads value then version with no
  recheck; ProbeStmHooked (B) commits a stale value under the new version.

## RED (failing-first, pre-fix)

| Probe | Log | Result |
|-------|-----|--------|
| R-4 | `red-r4-lock-order.log` | DEADLOCK AB/BA; exit 1 |
| R-5 | `red-r5-snapshot.log` | serializability VIOLATED; exit 1 |

R-5 uses package-private `TVar.snapshotSeam` + `StmTxn.recordRead` (test seam),
not public production hook fields (R2-9).

## GREEN (post-fix)

| Probe | Log | Result |
|-------|-----|--------|
| R-4 | `green-r4-lock-order.log` | no deadlock; exit 0 |
| R-5 | `green-r5-snapshot.log` | serializability ok (out=C); exit 0 |
| Corpus | `stm-check-green.log` | `stm-cases 202`; exit 0 |

Fixes: unique per-TVar `lockOrderId` sort key; `snapshotSeam` loops until
VALUE is stable around VERSION.
