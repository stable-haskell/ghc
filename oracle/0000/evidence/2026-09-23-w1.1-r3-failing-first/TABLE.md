<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.1-r3 baseline on tip (regenerable; NOT failing-first / NOT a gate)

Falsifiability: `make w1.1-r3-mutation-check` (M1..M10).

Tip / parent SHA: `d3b3d3f8`

Command: `java … ghcjvm.rts.HarnessSeamDriver --evidence oracle/0000/evidence/2026-09-23-w1.1-r3-failing-first`

| Id | Seed | Signature | InvariantOk | Behaviour | Observed |
|---|---|---|---|---|---|
| O2-3-BLOCKED | 1 | `` | true | blocked-wake-repark-ok | parked=true ready=true took=true repark=true inboxEmpty=true state=BLOCKED |
| O2-3-RUNNING | 2 | `` | true | wake-accounting-ok | posts=3 applied=1 noop_running=1 mismatch=1 eq=true firstNoop=1 |
| lost-wakeup | 3 | `` | true | quiesced | pendingWhileBlocked=true stateAfter=DONE inboxEmpty=true onRunq=false |
| DONE | 4 | `` | true | done-clean | state=DONE onRunq=false inboxEmpty=true noDebt=true |
| CC-11-shutdown | 5 | `` | true | shutdown-readied | state=READY onRunq=true |
| CC-1-conservation | 6 | `` | true | conserved | got=[20, 10] takeBlock=3,3 putSt=0,0 mvTrace=[mvar-block-take, mvar-block-take, mvar-put, mvar-wake, mvar-put, mvar-wake] |
| CC-7-runq-twice | 7 | `` | true | once | r1=true r2=true runqCount=1 |
| CC-2-armed-edge | 8 | `` | true | armed-ok | armedWhileBlocked=true cleared=true edge=AWAKE state=READY |
| MVar-queue-discipline | 9 | `` | true | ghc-queue-ok | r0=true r1=true t0=true readersFirst=true lifoReaders=true leftEmpty=true trace=[mvar-block-read, mvar-block-read, mvar-block-take, mvar-wake-read, mvar-wake-read, mvar-put, mvar-wake, mvar-try-take-fail] |
