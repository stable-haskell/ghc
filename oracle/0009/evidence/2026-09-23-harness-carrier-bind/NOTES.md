<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0009 harness carrier bind (W1.2-O2T-r3)

**operator decision 2026-09-23: harness carrier bind**

Goal 0009-era harnesses that call `Scheduler.throwTo` (or otherwise assume
sync delivery from the capability loop) bind the calling thread as
capability-0 carrier (`bindCarrier(0)`, `unbindCarrier(0)` in `finally`).

This is a **test-setup only** change. Expected results, AC texts, and frozen
oracle files are unchanged. Rationale: under the ownership model a Haskell
caller always runs on a bound carrier.

Applied to:

- `SchedCheck.throwTos`
- `RtsIfaceCheck.throwToAckTiedToDelivered`

Gate quotes (unchanged expected counts): `RtsIfaceCheck` 89 ok; `SchedCheck`
150 ok (`sched-cases 150`); `SelfCheck` green; `tests/goal0009/test_sched.py`
green.
