<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0009 — freeze

Written before activation. Does not change Goal 0008 or earlier criteria.
Interface map: `docs/architecture/GOAL-0009-INTERFACE-MAP.md`.

## 1. Scope

Deterministic capability scheduler, MVars, synchronous `throwTo` acknowledgement,
mask-aware blocking, cancellation, a global safepoint handshake, and shutdown
that starts no non-daemon thread.

Out of scope: STM, sparks, NIO, bound threads (Goal 0010); blocked-indefinitely
decisions (Goal 0012); Loom as the semantic scheduler; amending JSTG v2.

## 2. Pins

| Pin | Value | Source |
|---|---|---|
| Wakeup | FIFO, one take or put waiter | this freeze |
| Read | does not empty the MVar | this freeze |
| Capability stepping | round-robin, one fiber per `step` | this freeze |
| Case seed | `0x00090012` | this freeze; labels scripts |
| Minimum cases | 150 | goal acceptance criterion |
| Safepoint failure | event `safepoint-incident`, no partial trace used as success | this freeze |
| Threads | scheduler steps on the caller thread; stress must not leave non-daemon threads | this freeze |

Do not retune these after a failing run.

## 3. What a met criterion is

- AC1: two runs of the same seed script produce equal trace lists.
- AC2: put/take/read/try and a blocked put or take match the pins above.
- AC3: `throwTo` returns `delivered` when the mask permits, otherwise `blocked`, and `dead` when the target has faulted.
- AC4: `cancel` removes the waiter; a second cancel does not wake anyone.
- AC5: MVar mutation uses `VarHandle` CAS. No `synchronized` on `MVar`.
- AC6: `handshake` records `safepoint-ok` or `safepoint-incident`.
- AC7: `shutdown` records `shutdown` and the non-daemon thread count is unchanged.
- AC8: `SchedCheck` reports at least 150 cases.
- AC9: no open CRITICAL or HIGH from the review that covers this goal's diff.

## 4. Protected during this goal

ADRs 0002, 0004, 0012, 0013. Goal 0008 async delivery. Earlier oracle expected
results. Acceptance criteria. `Loader` `<clinit>` ban.

## 5. Activation

1. Goal 0008 complete at signing pin `d9158387`.
2. `make ready` green after that completion commit. Evidence:
   `oracle/0009/evidence/2026-09-20-reconciliation-gate/` (`GATE_DONE exit=0`
   at tip `8ba136f6`).
3. This freeze and the interface map pinned in
   `tests/foundation/test_normative_documents_frozen.py`.
4. A dedicated activation commit sets status `active`. No acceptance-criterion
   edit in that commit.

## 6. Normative pin

This file, the interface map, and
`goals/0009-scheduler-capabilities-mvars-throwto.md` are pinned the day they
land. Re-pin on activation and completion with the acceptance-criteria section
byte-identical.
