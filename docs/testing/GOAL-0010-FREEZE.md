<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — freeze

Written before activation. Does not change Goal 0009 or earlier criteria.
Interface map: `docs/architecture/GOAL-0010-INTERFACE-MAP.md`.

## 1. Scope

STM (TVar, transaction log, validate/commit, retry watch sets, `orElse`, async
cleanup), sparks and work-stealing accounting, timer service (virtual + real),
NIO selector/device wait with sandboxed pipe/socketpair fixtures, bound Haskell
threads with a native thread-ID helper, and classified wait-edge metadata for
Goal 0012.

Out of scope: blocked-indefinitely delivery policy (Goal 0012); full Handle/
`base` I/O port (Goal 0013); ordinary C FFI (Goal 0015); private `GHC.Event`
compatibility; performance-first lock-free designs without a reference model.

## 2. Pins

| Pin | Value | Source |
|---|---|---|
| STM publish | `VarHandle` CAS/version; no `synchronized` on `TVar` | this freeze |
| STM commit | validate-then-commit against read versions; abort on conflict | this freeze + ADR 0008 |
| retry | register FIFO watchers on the read set; one wake per write | this freeze |
| orElse | left retries → run right; both retry → parent retry | this freeze |
| async cleanup | cancel removes watches; no stale/double wake | this freeze |
| STM case seed | `0x0010001a` | this freeze |
| Minimum STM/corpus cases | 120 across `StmCheck` (and companions may add more) | this freeze |
| Spark | at-most-once convert; fizzle when thunk already evaluated | this freeze |
| Spark seed | `0x0010002b` | this freeze |
| Timer virtual | deterministic; same seed → equal fire order | this freeze |
| Timer real | declared tolerance ±50 ms; no flaky assertions tighter | this freeze |
| NIO | JDK NIO only; pipe/socketpair fixtures; cancel/close no leak | this freeze |
| Bound thread | stable JVM carrier thread id (`Thread.threadId()`) for the bound scope; helper is test-visible. OS gettid deferred to an FFM route | this freeze (H6 revision 2026-09-21) |
| Reachability | every wait structure exposes `WaitEdge` (map §3) | this freeze |
| Threads | no leftover non-daemon threads after shutdown/leak tests | this freeze |
| Scheduler carrier | Goal 0009 round-robin on caller thread remains default; bound threads are the only dedicated platform carriers this goal adds | this freeze |

Do not retune these after a failing run.

## 3. What a met criterion is

- AC1: reference model and RTS agree on commit/abort/retry/`orElse` traces for the pinned seed scripts.
- AC2: async exception or cancel clears retry watches; a later write does not wake the cancelled fiber.
- AC3: bounded randomized STM schedules preserve invariants and terminate under the test budget.
- AC4: spark create/convert/fizzle and steal preserve at-most-once evaluation.
- AC5: virtual-time timer tests are deterministic; real-timer checks use the ±50 ms tolerance only.
- AC6: NIO wait/unblock/cancel/close leave zero leaked selectors/channels/non-daemon threads.
- AC7: bound actions report a stable JVM carrier thread id for the promised scope via the helper (not OS gettid).
- AC8: every new wait structure exposes a complete `WaitEdge` descriptor.
- AC9: no open CRITICAL or HIGH from the review that covers this goal's diff.

## 4. Protected during this goal

ADRs 0002, 0003, 0004, 0008, 0012, 0013. Goal 0008 async delivery. Goal 0009
scheduler/MVar. Earlier oracle expected results. Acceptance criteria.
`Loader` `<clinit>` ban. SELECTED-SEMANTICS S-4/S-6 (classification delivery
deferred to Goal 0012; metadata only here).

## 5. Activation

1. Goal 0009 complete at signing pin `16f1ebc8`.
2. `make ready` green after that completion tip. Evidence:
   `oracle/0010/evidence/2026-09-20-reconciliation-gate/` (`GATE_DONE exit=0`
   at tip `15aae71e`).
3. This freeze and the interface map pinned in
   `tests/foundation/test_normative_documents_frozen.py`.
4. A dedicated activation commit sets status `active`. No acceptance-criterion
   edit in that commit.

## 6. Normative pin

This file, the interface map, and
`goals/0010-stm-sparks-timers-nio-bound-threads.md` are pinned the day they
land. Re-pin on activation and completion with the acceptance-criteria section
byte-identical.
