# Adversarial review — Goal 0010 remediation wave (2026-09-21)

- **Scope:** commits `866932da..7f2b46c4` (HEAD): `90c80b1b` (C1–C3/H1/H4/H6/H8/H11 remediation), `c4c74eac` (H7 retry resume + M3 edge pruning), `061265f0` (H10/M1/M3–M6 closure, AC-STATUS rewrite), `7f2b46c4` (handoff hash refresh). Baseline `866932da` = post-review reopen.
- **Method:** five concurrent read-only `senior-reviewer` agents, disjoint domains, adversarial mandate ("assume broken"), no builds/tests executed by reviewers, FACT/INFERENCE labeling per INV-TEST-002. Per-domain reports are retained verbatim alongside this file (`reviewer-1-stm-jmm.md` … `reviewer-5-process.md`). Prior review: `oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`.
- **Review window:** 2026-09-21 ~11:00–11:31 +09:00.

## Verdict

**DO NOT SIGN. The Goal 0010 gate must remain open.**

The remediation's STM mechanics are real (locked multi-TVar commit with deferred wake, STM-side async cancel, payload-before-version on the primary write path, edge pruning), and the 2026-09-20 evidence-integrity defects (C4) are genuinely corrected: no timestamp fraud recurred, retained run counts reconcile exactly with source, hashes spot-check clean. But the wave **re-broke the async-delivery core in a quieter way**, several closure claims are overstated or false, and AC-STATUS at HEAD asserts 9/9 PASS before any completed gate exists for the final tip. The gate is green because none of the new defect paths has a test.

**Tally: 2 new CRITICAL, 9 new HIGH, 15 MEDIUM, 9 LOW.**

## New findings (consolidated, severity-ranked)

Finding IDs are per-reviewer with lane prefix: STM (reviewer 1), SCHED (2), TEST (3), EV (4), PROC (5).

### CRITICAL

- **[SCHED-NEW-C1] `throwTo` to a blocked target installs the exception but never unwinds it; "delivered" ack is semantically false.** `Scheduler.throwTo` (Scheduler.java:164–175) discards the `Abi.RAISE` that `AsyncHarness.tryDeliver` returns (the only value that drives unwinding elsewhere, `Dispatcher.java:29–35`), readies the target, and the next dispatch enters CONTINUE with an empty pending queue — the async exception is dropped. Aggravator: stale `deliveringAsync=true` misroutes later synchronous RAISEs into `AsyncUnwind.run`. No test steps the target after `throwTo` (`SchedCheck.throwTos` checks only ack strings). Defeats the H4 fix's own premise: re-queueing does not cause an unwind. Violates INV-RTS-002; foundation of AC6. [FACT topology / INFERENCE behavior]
- **[EV-F1] AC-STATUS at HEAD marks AC9 "PASS (pending signing ready)" with no completed signing gate; the re-sign `make ready` was still running during this review.** Committed in `061265f0` at 10:33:38; first re-sign attempt began 10:33:53 and **failed validate** (see EV-F2); second attempt started 10:45–10:46 and was mid-`goal0005` (pids 6576/8295/44288, log growing) at review cutoff 11:31. The reopen-era AC-STATUS itself conditioned PASS on "a fresh signing `make ready`." If the in-flight gate fails (the d9c flake remains live), HEAD carries a committed false PASS. Same defect class as prior C4, one degree softer. [FACT]

### HIGH

- **[STM-N1] `TVar.snapshot()` re-check is not a loop: torn (version, value) pairs still pass validation under two concurrent writers.** TVar.java:57–66 admits one resample; interleaving two committers inside the window yields `Snapshot(v+2, value_x)` that passes version-only validation — a lost update invisible to conflict detection (the exact anomaly class C3/H2 targeted). Fix shape: loop until version stable across the value read. No TVar litmus exists (contrast `Thunk.plantPublishStateBeforePayload`). C3 therefore only PARTIALLY-FIXED.
- **[STM-N2] `Scheduler.step` dispatches still-parked STM fibers to the Dispatcher.** Park never dequeues; `resumeIfPending` returns null for `blockedOn != null` ("still parked", Stm.java:56–58) and control falls through to `Dispatcher.run(f)` (Scheduler.java:123–124) → premature DONE with watches armed → a later wake re-runs the transaction body **post-mortem** and can commit it → next dispatch hits `Stop.run`/`popR()` at `rsp == 0` → `ArrayIndexOutOfBoundsException` — the C1 crash tail reopened. All retained tests avoid it by ordering only.
- **[SCHED-NEW-H1] `throwTo` to a cleanly DONE target re-queues a dead fiber; scheduler crashes.** `targetDone` tests only `faultMessage() != null`, which misses clean completion; the re-queued fiber runs `Stop.run` → `popR()` on an empty stack → AIOOBE out of the scheduler. Reopens the claimed-closed crash tail through the H4 fix itself.
- **[SCHED-NEW-H2] `BoundThread` timeout "detach as daemon" cannot work: `Thread.setDaemon` throws `IllegalThreadStateException` on a live thread** (BoundThread.java:72–77; the carrier is alive by definition in the timeout path). The H1/H5 non-daemon leak persists behind a different exception; path untested.
- **[SCHED-NEW-H3] NIO wakeup drains all bytes but wakes exactly one waiter: permanent lost wakeups (M6 "fix" is a regression).** `NioWait.poll` drains the whole source (count ignored, NioWait.java:168–173) then wakes one registration; N signals ⇒ one wake ever. Second surface: `signal()`'s full-pipe path drains other waiters' wakeup bytes (NioWait.java:99–112). `NOTES.md:15` records the defect as the M6 closure; no test registers two waiters or double-signals.
- **[TEST-N1] The C2 and C3 "failing-first" regressions pass on the parent code.** `remediationPublishOrder` (StmCheck.java:57–70) is sequential — a torn read needs a concurrent reader; parent passes all its checks. `remediationMultiTVarAtomic` (119–146) aborts via the pre-existing pre-commit validation loop that the parent already had. The commit message "failing-first StmCheck regressions" is false for the two criticals it names (true for the c1/h7 cases). A reintroduced C2/C3 is invisible to this corpus.
- **[TEST-N2] `timer-cancel-ready` cannot detect the M4 regression it guards.** Disjunct assertion `runq.contains(g) || g.blockedOn == null` (StmCheck.java:367): delete `TimerService.cancel`'s `ready()` call and the stranded-fiber case still passes on its second arm. Prior M7 class recreated inside the remediation.
- **[TEST-N3] AC1/AC9 signed beyond what tests establish; H1/H4/H8/H11 fixes carry no tests at all.** No `h1-*`/`h4-*`/`h8-*`/`h11-*` cases exist; no test drives `throwTo` at an STM/NIO/timer-blocked fiber; NioWait/TimerService branches of `clearBlockForAsync` are untested (`SchedCheck.throwTos` uses a raw `Object` blockedOn).
- **[PROC-NV-1] Freeze AC7 revision contradicts the frozen goal AC text.** Goal AC (byte-identical freeze→HEAD, verified `fc97eec551bcd1ed` at 71fa7d47/daabe52c/HEAD) still demands "stable native OS-thread identity"; `866932da` rewrote freeze AC7 to "stable JVM carrier thread id" **bundled into the reopen commit**, not a separately-committed goal revision. AC-STATUS signs AC7 PASS against the weaker paraphrase while the protected criterion is unmet. (Prior review authorized honest relabel *with an explicit revision* — the bundling and the divergence are the violation.)

### MEDIUM (condensed; full detail in per-lane reports)

- **[STM-N3]** Multi-threaded regime residuals in the new lock machinery: identity-hash lock order is not total (deadlock possible on ties); concurrent wakes of one fiber race `clearWatchesOnWake`/`Scheduler.ready` (double-add, clobber of a newer park via `wakeDeferred`'s unguarded `blockedOn=null`); trace lists mutated under foreign locks. Only exercised regime is single-caller-thread.
- **[STM-N4]** Racing retry aborts to the caller instead of re-running — GHC `retry` must never terminate without committing; park-revalidation ABORT path untested.
- **[STM-N6 / PROC-NV-3]** INV-RTS-004 documentation duty open: `TVar.commitLock` monitor regime, `stmWatchTokens`, `stmResumeBody`, spark counters absent from ADR 0013 §3 and RTS-SEMANTICS §8; AC-STATUS's "M2 bound" describes model scope, not what M2 found. Wait-edge lifecycle contract (Goal-0012-facing) has no ADR.
- **[STM-N7 / TEST-2.1 / EV-F4] (3-way convergence)** H10 "RTS↔model trace agreement" excludes exactly the traces that matter: two scripts, both commit-first-attempt; no abort/retry/wake/cancel script compared (`stm-trace-dump.out` = 2 lines); `joinStm` filters out resume events; and the protected reference model was **edited by the implementation commit in the same direction as the RTS change** ("Match RTS: apply writes, then stm-commit, then deferred stm-wake") — oracle conformed to implementation inside the slice it evaluates (INV-TEST-001 tension; the model is a listed Protected surface, coordinator-owned). AC1 frozen condition (commit/**abort**/**retry**/orElse) is one-third implemented yet marked PASS.
- **[SCHED — H4 half]** `ackThrowers` still an empty loop; blocked senders stranded off-runq. "H1–H11 closed" is false for H4's sender half.
- **[SCHED — M10]** Double-park clobber NOT fixed; re-badged in AC-STATUS as "Goal 0012 classification concern" though the prior P0 list required single-waiter discipline.
- **[SCHED — M1 half]** Spark ingress "Delivered" by interface-map edit, not code: `Capability.sparks` still read by no one. Timer/NIO ingress only polled while the scheduler is non-idle (`runUntilIdle` exits on empty runq) — a system whose only work is a timer deadlocks; retained tests poll manually.
- **[SCHED-NEW-M1 / M3 residue]** `NioWait.regs` never pruned (unbounded strong fiber retention); `TimerService` cancelled handles retained until due.
- **[SCHED-NEW-M2]** `TimerService.shutdown`/`NioWait.close` clear `blockedOn` but ready no one — silent fiber loss, no Goal-0012-visible edge.
- **[SCHED-NEW-M3]** `Fiber.stmWatchTokens` plain `ArrayList` copy/clear races across committer and async-cancel paths (prior M2 residue, unfixed); `AsyncReq.markDelivered` non-atomic check-then-set.
- **[SCHED-NEW-M4]** SparkPool `pending*` reads and all four counters outside the deque locks.
- **[EV-F2]** The "closing" commit `061265f0` could not pass its own validate: MANIFEST omitted `StmTraceDump.java` and all 6 evidence files it introduced; fixed only by `7f2b46c4`.
- **[EV-F3]** The only committed green gate (INDEX=`90c80b1b`, GATE_DONE exit=0) predates the last two implementation commits; the final tip's only execution evidence is narrow self-run captures plus the untracked in-flight resign log.
- **[EV-F5 / PROC-NV-1]** AC7 criterion change bundled with the status rewrite; audit trail weakened.
- **[EV-F6 / PROC-NV-4]** Frozen interface map edited + re-pinned inside implementation commit `061265f0`; the `NioDevice` promise dissolved to an "(alias)" that exists only in javadoc; new §2a table relabels two undelivered promises as "Bounded".
- **[PROC-NV-2]** Completion-record integrity gaps: AC1–AC8 flat PASS at an ungated tip; the C4 process-defect assessment required by the prior disposition is absent from the goal record; M9 row describes a code fix as a "bound".
- **[PROC-NV-5]** `goal-prompts/GOVERNOR-0010-THROUGH-0015.goal` committed mid-remediation inside a code commit (`c4c74eac`), deviating from untracked-prompt precedent, with a finding list narrower than REVIEW.md's inventory.
- **[PROC-NV-6]** Bundling recurred (`866932da` reopen+park+freeze-revision+re-pin; `061265f0` 18 files / 6 findings) — M8 discipline concern reincarnated inside the remediation that "bounded" M8.

### LOW (condensed)

- [TEST-N4 / SCHED L-b / EV-F7] (3-way convergence) `edge-bound-park-kind-exists` is a tautology (`WaitEdge.Kind.BOUND_PARK != null`) cited as AC8 evidence.
- [STM-N5 note / PROC-NV-9] Evidence artifact overwritten in place: `2026-09-21-remediation-stmcheck/stmcheck.out` (192→195) — `90c80b1b`'s citation no longer resolves at HEAD.
- [SCHED L-a] `timer-real-ingress` tolerance; [TEST-N7] NIO ingress test performs manual runq surgery masking the M10 double-state; [TEST-N8] residual tautologies (`stm-runq-stable` ≥-growth, `spark-at-most-once` empty-deque-only), fabricated spark fizzles, `pollIngress` swallowing IOException; [STM-N8] `clearResume` asymmetry on retry-abort paths; [STM-N9] M9 empty-read-set boundary untested; [PROC-NV-7] 49 absolute host paths in committed gate log; [PROC-NV-8] parked Goal 0011's implementation on master unmentioned in its goal file; [SCHED L-d] YIELD/BLOCK requeue lacks the `contains` guard.
- [EV-F9] AC-STATUS dropped its oracle pins precisely while the pinned documents were being edited. [EV-F10] First failed re-sign attempt's log destroyed by the second attempt (violates the repo's own retain-both-attempts norm).

## Disposition of 2026-09-20 findings

| Prior | Verdict | Basis |
|---|---|---|
| C1 | PARTIALLY-FIXED | STM/Nio/Timer cancel dispatch real and tested for STM only; delivery itself broken (SCHED-NEW-C1); crash tail reopened via STM-N2/SCHED-NEW-H1 |
| C2 | CONFIRMED-FIXED (core), unproven regime | Locked commit + deferred wake correct; single-threaded corpus only; failing-first claim false (TEST-N1) |
| C3 | PARTIALLY-FIXED | Publish order correct on sole path; snapshot loop gap (STM-N1); no litmus; no failing-first test |
| H7 | PARTIALLY-FIXED | Harness-slice resume real (h7 tests do fail on parent); new holes STM-N2/N4; Haskell UPDATE-frame STM honestly deferred |
| H1/H5 | PARTIALLY-FIXED / leak NOT-FIXED | `.interrupt()` fully removed (scanner-clean); replacement timeout path throws (SCHED-NEW-H2) |
| H4 | PARTIALLY-FIXED + new CRITICAL | Re-queue added but does not unwind (SCHED-NEW-C1); DONE-target crash (SCHED-NEW-H1); `ackThrowers` still empty |
| H6 | PARTIALLY-FIXED (honest relabel) | Code/freeze honest; goal AC text now contradicted (PROC-NV-1) |
| H8 | HALF-FIXED | Extraction sync real; accounting/semantics outside locks; at-most-once evaluation still unbacked |
| H10 | PARTIALLY-FIXED | Real differential exists for commit+orElse only; model conformed to RTS in-commit (3-way convergence) |
| M1 | PARTIALLY-FIXED | Timer/NIO ingress real but idle-scheduler gap; spark ingress closed by doc edit |
| M3 | PARTIALLY-FIXED | Pruning consistent, no false-dead; `NioWait.regs` never pruned |
| M4 | PARTIALLY-FIXED | `cancel` readies; `shutdown`/`close` strand silently |
| M5 | **FIXED** | close-on-throw leak genuinely closed |
| M6 | NOT-FIXED — REGRESSED | Over-wake replaced by permanent lost wakeups (SCHED-NEW-H3); defect recorded as the fix |
| M10 | NOT-FIXED | Re-badged as Goal 0012 concern; single-waiter discipline still absent |
| C4 | CORRECTED | Counts derive from runs, match static expansion exactly (192/195/199); no timestamp fraud recurrence; d9c flake neither fixed, waived, nor hidden (EV-F11) |

## Convergence analysis

Findings independently reached by ≥2 reviewers (highest confidence): H10 model-conformance (STM+TEST+EV); failing-first falsity for C2/C3 (STM+TEST); AC7 goal-AC contradiction (EV+PROC); tautological BOUND_PARK check (SCHED+TEST+EV); evidence-overwrite hygiene (STM+PROC); interface-map promise relabel (EV+PROC); bundling (EV+PROC); parked-fiber/done-fiber crash family (STM+SCHED via different paths).

## What held up (verified)

- stm-cases arithmetic exact at every tip (192/195/199 reconcile name-by-name with `StmCheck.java`).
- No recurrence of pre-dated evidence; mtimes precede committing commits; authentic log markers (run-varying SIGSEGV pids, realistic durations); six SHA256SUMS spot-checks match; no self-hashing circularity.
- Goal 0008/0009 frozen surfaces, all ADRs, and the goal's AC section byte-identical across the wave.
- Authorship clean (rule 12); no remotes / no push (rule 13); Goal 0011 park recorded consistently across INDEX/state/goal/interface-map.
- d9c flake honestly flaky: passed in the committed gate and the in-flight one, unchanged and unwaived.

## Required before the gate may sign

1. Fix SCHED-NEW-C1, SCHED-NEW-H1, STM-N2, SCHED-NEW-H3, SCHED-NEW-H2 with **genuinely failing-first** reproducers (stepped-target throwTo; throwTo-at-DONE; concurrent-fiber park dispatch; two-waiter double-signal NIO; stuck bound action).
2. Close STM-N1 (version-stable snapshot loop) and STM-N4 (retry must not surface as abort), or explicitly re-scope with a goal revision.
3. Concurrent TVar publish litmus mirroring `Thunk.plantPublishStateBeforePayload`; repair the vacuous disjunct assertions (`timer-cancel-ready`, BOUND_PARK); add tests for the H4/H8/H11 fixes and the NIO/Timer async-cancel branches; extend the trace-agreement oracle to abort/retry scripts (with a **coordinator-owned**, separately-committed model revision — never model-follows-code in the implementation slice).
4. Gate discipline: let the in-flight resign gate complete at the final tip, commit its evidence under MANIFEST/SHA256SUMS, and reword AC-STATUS so no AC claims PASS before a completed gate exists at HEAD. Run the gate from a clean environment.
5. Goal-record hygiene: separately-committed AC7 goal revision (or meet the original text); record the C4 process-defect assessment; extend ADR-0013/RTS-SEMANTICS §8 for the new monitor regime (or a new ADR for the wait-edge lifecycle); revise the `NioDevice` promise explicitly; never overwrite a dated evidence artifact (name by tip); reserve the 50-commit architecture review now (38/50 elapsed; due at review-1334+50, reserve at 45).

## Uncertainty

All interleaving findings (STM-N1/N2/N3/N4, SCHED-NEW-C1/H1/H3) are static JMM/path arguments — no reviewer executed code; none has a dynamic reproducer yet (that is itself finding TEST-N1). The resign gate's outcome was undecided at review cutoff (11:31 +09:00). Log physical authenticity beyond strong internal-consistency markers could not be established read-only.
