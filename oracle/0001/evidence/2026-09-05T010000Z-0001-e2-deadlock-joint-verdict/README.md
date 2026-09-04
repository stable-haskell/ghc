<!-- SPDX-License-Identifier: Apache-2.0 -->
# E2 deadlock joint — verdict: UNRESOLVED

`ac6: false`. DEAD-001..008.

## Verdict

**`deadlock` = UNRESOLVED.** `determined_fail=0`, `unresolved=3 of 8`. Verified
in the MAIN checkout: `make -C spikes/deadlock test` exit 0, artifact
`sha256 bfc400f74105cdfacb009745486722eda9cf54183b6ae62ec46592b5db3ef1b7`.

**No case failed on its determined content.** The joint is unresolved for
exactly the reason the E1 review predicted: three rows depend on a semantics
profile that no document in this repository selects.

## Per-case

| ID | spec | status | silent document |
|---|---|---|---|
| DEAD-001 | determined | PASS | — |
| DEAD-002 | **silent** | NOT-FALSIFIED / no confirmation | contract has no blocked-indefinitely profile; matrix says "selected GHC behavior" |
| DEAD-003 | determined | PASS | — |
| DEAD-004 | **silent** | NOT-FALSIFIED / no confirmation | `REACHABILITY-AND-GC.md` §3 "according to the selected semantics"; no ThreadId-root profile pinned |
| DEAD-005 | **silent** | NOT-FALSIFIED / no confirmation | matrix "selected blocked behavior"; no STM profile pinned |
| DEAD-006 | determined | PASS | — |
| DEAD-007 | determined | PASS (winner identity NOT_GRADED) | — |
| DEAD-008 | determined | PASS | — |

Graded under DECISION 2 (`2026-09-05T000000Z-…-review-corrections-and-decisions`):
a row whose required observation is unstateable from frozen text still
discharges its FALSIFICATION duty on its falsifier alone and is recorded
NOT-FALSIFIED, contributing no positive confirmation. The joint needs positive
confirmation from those three rows, so it is UNRESOLVED — but the hybrid is
**not falsified** by them, and that distinction is recorded rather than dissolved.

## The E1 lesson was applied, not repeated

In E1 the same author graded HRP-006 PASS against a resurrection profile IT
CHOSE, and that single act is why the reachability joint is UNRESOLVED. Here,
faced with three rows of the same shape, it declined to grade all three and
**named the silent document for each**. That is the correction landing.

This also CORROBORATES the review's "missing artifact" finding independently and
in a second joint: the reviewer predicted nine such rows across four joints from
the matrix text alone; the deadlock spike then hit three of them in practice
without being told which they would be.

## Both halves of E2 were required, and both were tested

E2's PASS needs correct classification AND continuation survival — classification
achieved by destroying the continuation is a FAIL, not a partial pass.
DEAD-001's observation carries all three: `mvarIndependent=false`,
`blockedDelivered=true`, `continuationSurvived=true`. DEAD-008 likewise records
`continuationSurvived=true continuationReceived=true`.

DEAD-001's frozen falsifier — "continuation's Java reference prevents detection"
— was one of the two most likely genuine falsifications in this joint. It did
not fire, and the negative control proves the detector can see it: with
`continuationJavaRoot` (following ADMIN_ONLY as STRONG) the case reports
`status=FAIL mvarIndependent=true blockedDelivered=false`.

## R7 fully discharged — `r7_unseen=0`

Every assertion has been observed failing with its defect reintroduced. The
runner asserts this mechanically via `r7_unseen=0`, so an unexercised assertion
is itself a failure rather than an oversight.

This is the discipline the reachability tracer lacked. The E1 review found 8 of
14 mutations surviving that tracer's whole suite, with HRP-004 the only assertion
that was genuinely a test. The same author's second joint ships a meta-check that
makes that failure mode impossible.

Selected controls:

| guard | defect | observed |
|---|---|---|
| DEAD-001 MVar not independently live | `continuationJavaRoot` | `status=FAIL mvarIndependent=true blockedDelivered=false` |
| DEAD-003 no false blocked | `ignoreWaitEdge` | `status=FAIL falseBlocked=true` |
| DEAD-006 one valid transition | naive `WaitState` | `status=FAIL bad=32` — `takeDeadlock` and `tryWake` BOTH report success |
| DEAD-008 no premature dead | skip registry | R7 observed FAIL |

## DEAD-006: a real race, on the real pass

`DeadlockPass.takeDeadlock()` competes with `WaitRecord.tryWake()` for the same
`WaitState` via CAS; exactly one can succeed from BLOCKED. N = 32 interleavings
of pass-vs-wake, `bad=0 lost=0 notReceived=0`. Survival and delivery are read
from the registry and the continuation slot, not hardcoded. Under the naive
state both sides report success on all 32 — so the assertion is a test.

N = 32 BOUNDS a per-interleaving failure rate at ~3/32 = 9.4% (95%) and
establishes nothing about zero. The structural claim is the single-CAS
transition; the bound is what the sampling supports.

## What unblocks this joint

Not more engineering. A selected-semantics document covering blocked-indefinitely
classification, thread-handle roots, and STM retry would convert DEAD-002, 004
and 005 into gradeable rows, and with them nine rows across four joints.
Operator-owned.
