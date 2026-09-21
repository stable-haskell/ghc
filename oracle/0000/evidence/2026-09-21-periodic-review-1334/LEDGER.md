<!-- SPDX-License-Identifier: Apache-2.0 -->
# Verified findings ledger — periodic review of `review-1334`

**Reviewed tip (master):** `c108784b` (evidence hygiene on `4b33af2d`).
**Input:** `docs/research/CODEBASE-REVIEW-2026-09-21.md` and `docs/research/review-2026-09-21/`.
**Method:** independently reproduce or refute every CRITICAL and HIGH finding at HEAD.
Raw run outputs under `ledger-runs/`. Labels: REPRODUCED / REFUTED / NOT-YET-CHECKED.

This ledger is evidence (INV-TEST-002). It does not reopen goals or change AC-STATUS.

## Priority start list (governor)

| ID | Verdict | Command / locus | Observed |
|---|---|---|---|
| CG-1 | **REPRODUCED** | `ghc-jvm-frontend --jstg-out … R3RecFun.hs` → `ghcjvm.compiler.Main --jar program.jar R3RecFun.jstg.json` → `ghcjvm.rts.Main program.jar R3RecFun.entry 3` (`docs/research/review-2026-09-21/repro/R3RecFun.hs`) | Frontend exit 0; compiler exit 0 (with Addr# refusals for `$trModule*`); load fails: `fails verification: Bad local variable type in hs/main/R3RecFun::b1(Fiber) @41`. Logs: `ledger-runs/CG-1-*.log`. Codegen shape: `jvm/compiler/.../Codegen.java` `localFunValues` (~774–879) vs two-phase `localThunks`. |
| RC-1 | **REPRODUCED** | `java … ghcjvm.rts.LedgerRepro` (RC-1 arm); `Thunk.publish` `jvm/rts/.../Thunk.java:93-105` | Waiter parks (`status=3`, `blockedOn=true`); after `publish`, `blockedOn=null` but `runqContains=false`, no `ready` trace. `RC-1 VERDICT waiter_not_ready=true`. `ledger-runs/RC-CC-MM.txt`. |
| RC-3 | **REPRODUCED** | same; claim then re-enter own black hole | `status=3 BLOCK=3 state=1 blockedOn==self=true fault=null`. `RC-3 VERDICT self_park_no_loop=true`. No owner field on `Thunk` (`Thunk.java:47`, `enter` `:120-133`). |
| CC-1 | **REPRODUCED** | `LedgerRepro` CC-1; `MVar.java:43-56,141-152` | `take` BLOCK, `put` CONTINUE, second `take` CONTINUE; `taker.r0=V second.r0=V`; `CC-1 VERDICT duplicated=true`. |
| CC-12 | **REPRODUCED** (write order) | code read `MVar.java:45-46`; stress count from review | `STATE.compareAndSet(EMPTY, FULL)` then plain `value = v`. `FULL_published_before_value_write=true`. Cross-thread null takes (2,979/200,000) not re-run here; write-order alone is sufficient for the HIGH. |
| MM-3 | **REPRODUCED** | `LedgerRepro`; `StableTable.java:80` `names.computeIfAbsent(referent, …)` | Distinct `Integer(1000)` objects collapse: `sameName=true ids=1/1`. `equals_collapse=true`. |
| MM-4 | **REPRODUCED** | `LedgerRepro`; `ByteArray.java:113-124` | Frozen array after `migrateFromPin`: `frozen.read=119` (was 17). `frozen_mutated=true`. No `mutate()` on `migrateFromPin`/`unpin`. |
| MM-7 | **REPRODUCED** | `LedgerRepro`; `ByteArray.java:60-77` | API takes caller `ByteOrder`; wrap default `BIG_ENDIAN`, host `LITTLE_ENDIAN`; no GHC-native pin. |
| IN-1 | **REPRODUCED** | `sed -n '277,278p' Makefile`; `ls -l /nix/var/nix/gcroots/auto \| grep -c jvm-ghc/.cache` | `clean` is `rm -rf .cache`. **25** auto roots under `.cache`, **1** under `.gcroots`. **Did not run `make clean`.** `ledger-runs/IN-1.txt`. |
| IN-3 | **REPRODUCED** | `scripts/procgroup.py:23-30` | After `killpg`, `proc.communicate()` with no timeout and no output cap. Hang class confirmed by code; drain-bound test deferred to repair C2. `ledger-runs/IN-3.txt`. |

## Remaining CRITICAL

| ID | Verdict | Evidence |
|---|---|---|
| RC-2 | **REPRODUCED** (code) | `Dispatcher.java:72-81` returns `BLOCK` with no resume snapshot; `Scheduler.java:128-130` only traces `block` and leaves the fiber off-runq. Resume must re-enter the same block top. Design note required before patch (governor). |
| CC-2 | **REPRODUCED** | `Fiber.clearBlockForAsync` (`Fiber.java` ~349–367): Thunk/TVar/NIO/Timer arms only; else → `Stm.cancel`. `MVar.cancel` exists (`MVar.java:126`) and is unused from async clear. `ledger-runs/CC-2.txt`. |
| CC-3 | **REPRODUCED** (code + prior repair2 parent) | `Scheduler.throwTo` acks `delivered` after `tryDeliver` without a CONTINUE-entry RAISE for installed `raised`. Master `Dispatcher` CONTINUE only `pollAsync`s; empty pending → next block runs. Parent-fail on repair2: `oracle/0010/evidence/2026-09-21-repair2-c1/parent-fail.txt`. |
| MM-1 | **REPRODUCED** | `grep` memory primops in `Primops.java` → **0** hits. Goal 0011 Java types unreachable from compiler. `ledger-runs/MM-1.txt`. |
| MM-2 | **REPRODUCED** | `oracle/0011/AC-STATUS.md` marks AC2–5,7 **PASS** while MM-1/MM-4/MM-7 show missing alignment/endian policy and frozen-mutation holes. AC9 still PENDING. |
| TI-1 | **REPRODUCED** | `oracle/0008..0011` each have **0** `expected/` and **0** `corpus/` entries. `git log ee862fe8..HEAD -- jvm/compiler tests/e2e oracle/0022` empty of RTS-goal differential wiring. |
| TI-2 | **REPRODUCED** | `oracle/0008/AC-STATUS.md` AC4 **met** while the same row states there is no `noDuplicate#` lowering and no native differential. |
| TI-3 | **REPRODUCED** | `SchedCheck.java` loops e.g. `for (i < 25) check("cancel "+i, …)` (lines ~66,109,142). Thresholds are loop counts, not distinct behaviours. |
| CC-14 | **REPRODUCED** | DO-NOT-SIGN review on disk; `9060cffe` at `2026-09-21 11:49:26 +0900` completes Goal 0010. Review window ~11:00–11:31. No RTS source between review and sign. |

## Remaining HIGH (selected; full table)

| ID | Verdict | Evidence |
|---|---|---|
| RC-4 | **NOT-YET-CHECKED** | Litmus weakenability claim; needs a controlled plant of plain stores. Scheduled with C5. |
| RC-5 | **NOT-YET-CHECKED** | Deep `stackSummary` under small `-Xss`; not required for C-order repairs. |
| RC-6 | **NOT-YET-CHECKED** | ApStack second-entry path; code has `entered` one-shot (`ApStack.java:48-51`). |
| CC-4 | **REPRODUCED** | `ackThrowers` empty loop (`Scheduler.java` ~183–188 on master). Fixed on `agent/grok/0010-repair2` only — **not integrated**. |
| CC-6 | **REPRODUCED** | `targetDone` = `faultMessage()!=null` only on master. Repair2 parent: `repair2-h1/parent-fail.txt`. |
| CC-7 | **REPRODUCED** | Parked STM still on runq on master. Repair2 parent: `repair2-n2/parent-fail.txt`. |
| CC-9 / RC-8 | **NOT-YET-CHECKED** | CatchFrame mask at handler; design-sensitive. |
| CC-10 | **REPRODUCED** | Master `NioWait.poll` wake-one; repair2 parent `repair2-h3`. |
| CG-2 | **NOT-YET-CHECKED** | Mechanism read; no huge-module run in this ledger pass. |
| MM-5 | **REPRODUCED** | `pin()` allocates a new direct buffer and copies (`ByteArray.java:103-111`); not an alias. |
| MM-6 | **NOT-YET-CHECKED** | `Arena.ofConfined` cross-thread; Repro.java R3 exists in review tree; not re-executed this pass. |
| IN-2 | **REPRODUCED** | `scripts/run_spike_gates.py` ~76–100: `subprocess.run(cmd, … env=os.environ.copy())` — no timeout, no process group. `ledger-runs/IN-2.txt`. |
| IN-4 | **NOT-YET-CHECKED** | Supervise kill scope; out of C-order. |
| TI-4..7 | **NOT-YET-CHECKED** | Corpus clone / provenance ungated counts; READ-R in report, not re-counted here. |

## Notes

- Findings fixed only on `agent/grok/0010-repair2` (`c28383c0`) remain **REPRODUCED on master**. Integration is held until the operator pastes that branch's review verdict.
- No finding in the priority start list was refuted.
- Operator-only decisions (remediation goal, Briefs A–C, bootlib ADR, governance) are not decided here.

## Repair mapping (this cycle)

| Repair | Findings |
|---|---|
| C1 | IN-1 |
| C2 | IN-3 |
| C3 | IN-2 |
| C4 | CG-1 |
| C5 | RC-1, RC-3 (+ RC-4 litmus) |
| C6 | CC-1, CC-2, CC-12 |
| Design stop | RC-2; primop calling-ABI (`Spec` / `Codegen.java:1367`) |
