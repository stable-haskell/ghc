<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.2-O2T-r3 evidence

**Branch:** `agent/grok/w1.2-o2t-r3`  
**Start tip (r2 cherry-pick onto 197c2bbc):** `3263a1eb`  
**DNI tip (do not integrate):** `943cbebf`

## OU-2 (deferred LOST / BLOCKED drain)

- Failing-first P5 probe in `OwnershipCheck.ou2DeferredLostThrowToNoThrow` — RED on
  parent tip (`ou2-p5-red.log`), GREEN after fix (`ou2-p5-green.log`).
- `Scheduler.throwTo`: skip `ready()` when RAISE leaves the fiber linked
  (`BLOCKED` / live `waitToken`); throw only for unbound/foreign/DONE stranding;
  always run sender ack bookkeeping.

## OU-1 (harness carrier bind)

- **operator decision 2026-09-23: harness carrier bind**
- `SchedCheck.throwTos` and `RtsIfaceCheck.throwToAckTiedToDelivered` bind
  `bindCarrier(0)` / unbind in `finally`. Expected results unchanged.
- Goal-0009 note: `oracle/0009/evidence/2026-09-23-harness-carrier-bind/NOTES.md`
- Quotes (`ou1-harness-bind-gates.log`): RtsIfaceCheck **89 ok**; SchedCheck
  **150 ok** (`sched-cases 150`); SelfCheck green; `tests/goal0009/test_sched.py`
  green.

## OU-5 (OT-1 mutant via named check)

- Mutant `ou-ot1-unbound-throwto-sync` restores unbound-as-owner sync deliver.
- OwnershipCheck P1 catches loud `IllegalStateException` and reports
  `FAIL OT-1 P1: unbound throwTo blocked ack` (not uncaught exception).
- `rts-mutation-check: 7 mutants RED` (6 prior + OU-5).

## Follow-ups (non-blocking)

- OU-4: Makefile `--ot2-stress` target + clean-tree gate evidence
- OU-6: `sender.blockedOn` after post without lock → W1.6
- OU-8: `stepCapability` releasing other caps → W1.1-r3
