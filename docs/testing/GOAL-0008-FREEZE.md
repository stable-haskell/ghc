<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0008 — freeze

Written before activation. Does not change Goal 0007 or earlier criteria.
Interface map: `docs/architecture/GOAL-0008-INTERFACE-MAP.md`.

## 1. Scope

Pending asynchronous exception queues; three-state masking and interruptibility;
delivery only at semantic bounce/safe points with the accelerator quiescent;
explicit-stack UPDATE preservation via `ApStack` / raiseAsync; `noDuplicate#`
non-replay relative to the pinned native oracle; deterministic pre-scheduler
sender/target harness and event records; stack observability already shipped by
Goal 0007 remains the observation surface.

Out of scope: full multi-capability scheduler and synchronous `throwTo`
rendezvous completion (Goal 0009); FFI interruptible foreign calls (Goal 0015);
amending JSTG v2; using Java interruption or `Thread.stop` as delivery.

## 2. Pins

| Pin | Value | Source |
|---|---|---|
| Poll fuel | `65536` | `profiles/initial-profile.json` `poll_fuel` |
| Mask codes | `0` unmasked, `1` masked interruptible, `2` masked uninterruptible | this freeze |
| Delivery bound | at most one async request per safe point | this freeze |
| Queue policy | FIFO; no overwrite; no peek-without-pop in production | this freeze |
| Exception value | `HsException` (not `Throwable`) | Goal 0007 freeze |
| Differential / state-machine minimum | 100 cases | goal acceptance criterion |
| Case seed | `0x00080012` | this freeze; labels harness cases, not a scheduler |
| STACK-006 oracle | `oracle/0001` NodupOnce / contract | Goal 0001; do not edit expectations |

Do not retune these after a failing run. A change is an invalidating revision
of this file, in its own commit, with the reason stated before the new pin.

## 3. What a met criterion is

- AC1: static scan of `jvm/rts` and `jvm/compiler` finds no Haskell-delivery
  use of `Thread.interrupt`, `Thread.interrupted`, `Thread.stop`,
  `suspend`, or `resume`. A planted positive control in the test suite fails
  the scanner. Runtime delivery path never reads `Thread.interrupted()`.
- AC2: every delivery site in SelfCheck / harness asserts accelerator depth
  quiescent (dispatcher between blocks or after `YIELD`) and, when checking,
  passes `liveExtentViolation` before delivery.
- AC3: interrupting at UPDATE / BLACKHOLE / IND transitions leaves no wedged
  waiter; async path packages via `ApStack`, sync path keeps Goal 0007 revert.
- AC4: `noDuplicate`-protected observable-effect cases do not replay relative
  to STACK-006 / harness oracle (effect count stays 1 under explored schedules).
- AC5: mask matrix covers unmasked, interruptible, uninterruptible; blocked
  interruptible may receive; uninterruptible never receives until unmasked.
- AC6: competing requests and target-death produce a deterministic event
  record (ordered enqueue/deliver/death); no double delivery.
- AC7: a non-allocating loop with fuel/poll still delivers under the declared
  `poll_fuel` profile (delivery does not require allocation).
- AC8: `tests/goal0008/` (plus SelfCheck async cases counted in the freeze
  inventory) reports at least 100 cases, all green.
- AC9: no open CRITICAL or HIGH from the review that covers this goal's diff.

## 4. Corpus and harness

State-machine and differential cases live under `tests/goal0008/` and
SelfCheck. Where a native stdout differential is used, programs live in
`oracle/0008/corpus/<name>/` with expected outputs under
`oracle/0008/expected/`, captured from the pinned oracle GHC by a recorded
command. The implementation slice does not edit those outputs to match a
JVM result.

Haskell `throwTo` in the differential corpus is optional for this goal; the
pre-scheduler `AsyncHarness` is the primary driver. Goal 0009 owns concurrent
sender scheduling.

## 5. Protected during this goal

ADRs 0002, 0004, 0012, 0013. Abi status and kind numbers. Profile `poll_fuel`.
JSTG v2. `oracle/0001` STACK-006 expectations. `oracle/0005/**` through
`oracle/0007/**` expected results. Goal acceptance criteria. `Loader`
`<clinit>` ban. Goal 0007 frame ABI.

## 6. Activation

1. Goal 0007 complete in `state/goal-state.json` at signing pin `5d139ba4`.
2. `make doctor`, `make review-status`, `make resources`, `make check`, and
   `make ready` green on clean `master` after that completion commit.
   Evidence: `oracle/0008/evidence/2026-09-19-reconciliation-gate/`
   (`GATE_DONE exit=0` at tip `12c3a7b7`).
3. This freeze and the interface map committed, and both pinned in
   `tests/foundation/test_normative_documents_frozen.py`.
4. A dedicated activation commit sets status `active`. No acceptance-criterion
   edit in that commit.

## 7. Normative pin

This file, the interface map, and
`goals/0008-asynchronous-exceptions-and-stack-observability.md` are pinned in
`tests/foundation/test_normative_documents_frozen.py` the day they land.
Re-pin on activation and completion with the acceptance-criteria section
byte-identical.
