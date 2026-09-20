<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0009 — interface and path map

Reconciliation gate step 5. Prerequisite Goal 0008 is complete at signing pin
`d9158387` (`oracle/0008/AC-STATUS.md`). This map changes no acceptance
criterion. `docs/testing/GOAL-0009-FREEZE.md` is the bar.

## 1. Protected

| Surface | Path |
|---|---|
| Goal criteria | `goals/0009-scheduler-capabilities-mvars-throwto.md` |
| This freeze | `docs/testing/GOAL-0009-FREEZE.md` |
| Goal 0008 freeze and async protocol | `docs/testing/GOAL-0008-FREEZE.md`, `jvm/rts/.../AsyncHarness.java` |
| ADRs 0002, 0004, 0012, 0013 | `docs/adr/` |
| Earlier oracles | `oracle/0005/**` through `oracle/0008/**` expected results |

JSTG v2 is not amended. The scheduler, MVars, and synchronous `throwTo` are an
RTS harness. STM, sparks, and NIO are Goal 0010. Blocked-indefinitely policy
is Goal 0012; this goal only records waiter sets the later goal can read.

## 2. Surfaces this goal adds

| Path | Role |
|---|---|
| `Capability` | Id plus a local runnable deque. Not a Loom carrier. |
| `Scheduler` | Round-robin step, migrate, throwTo ack, safepoint handshake, shutdown |
| `MVar` | Empty/full, FIFO take/put, non-consuming read, try*, cancel. VarHandle CAS |
| `SchedCheck` | ≥150 deterministic cases |

`Fiber.yieldToScheduler` makes `YIELD` return to the scheduler. Without the
flag, Goal 0008 behaviour is unchanged.

## 3. Event vocabulary

`spawn`, `run`, `yield`, `block`, `done`, `fault`, `ready`, `migrate`,
`mvar-put`, `mvar-take`, `mvar-read`, `mvar-try-put`, `mvar-try-take`,
`mvar-block-*`, `mvar-wake`, `mvar-cancel`, `throwto-ack`, `throwto-block`,
`safepoint-ok`, `safepoint-incident`, `shutdown`.

## 4. Ownership

Governor owns this map, the freeze, and the event vocabulary. The scheduler
implementation may not treat `synchronized` or Loom as the public MVar or
`throwTo` protocol.
