<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-7 carrier-loop fault then R-6 structural migrate FIFO (re-cut)

**Base tip (RED):** `e4785ea9`
**Branch:** `agent/grok/r7-r6-recut`
**Authority:** `coord/tasks/R-7-R-6-recut.md` /
`coord/verdicts/R-6-R-7-98290052.md` (DNI; split) /
`coord/tasks/R-7-FAULT-ALONE.md`
**Verify:** `coord/reviews/AUDIT-2026-09-23-VERIFY-RTS-CONC.md` (C3) /
`coord/reviews/AUDIT-2026-09-23-VERIFY-RTS-CORE.md` (SchedFaultProbe)

## Order

1. **R-7** alone: `runOne` catch `Exception` (not `Error`); fiber DONE+fault;
   driver status → exit 4; sibling continues; base `ackThrowers` untouched.
2. **R-6** structural FIFO: forward-or-apply in same locked section as pop;
   migrate waits while drain holds a message; no hand-set `draining` (MF-5).

## Defects

- **R-7:** `Scheduler.runOne` has no catch around `Dispatcher.run`; a Java
  exception leaves the fiber `RUNNING` with `fault=null` and no exit-4 status.
- **R-6:** `drainInbox` pop → concurrent `migrate` → forward-to-tail inverts
  per-fiber FIFO to `[M2,M3,M1]`. Prior prepend hint (DNI `98290052`) still
  reorders when dest drains first (MF-1/MF-2).

## RED / GREEN

Filled as commits land.
