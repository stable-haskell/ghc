# Reviewer 1 — STM/JMM correctness of the Goal 0010 remediation

Domain: StmTxn.java, TVar.java, Stm.java. Read-only. Prior findings assigned: C2, C3, H7 in depth; C1 STM-side slice.

## Verdicts on prior findings

### C2 (commit not atomic across TVars) — CONFIRMED-FIXED (core), with binding caveats

- FACT: `StmTxn.lockRec` (`StmTxn.java:105-131`) acquires all read∪write TVar `commitLock`s (recursive `synchronized`, identity-hash order), validates the entire read set (`:107-112`), then applies all writes (`:113-123`) inside the same critical section. A partial-apply abort is structurally unreachable: `applyWriteLocked` (`TVar.java:72-86`) can only fail on a version change, and under the held `commitLock` no disciplined writer can change it (verified by grep — `TVar.java` lines 77-78 are the sole `setRelease` pair).
- FACT: deferred wake closes the lost-wakeup window. `parkUnderLocks` (`StmTxn.java:157-186`) validates and registers watches under the same per-TVar `commitLock` that serializes version-bump + watcher-drain in `applyWriteLocked`. Either the retryer registers before the committer's drain (woken via `deferred` → `TVar.wakeDeferred`, `TVar.java:138-157`) or it validates after the bump and aborts. Lock hierarchy `commitLock → watchers → WaitEdge monitor` is consistent at every site.
- Caveats are new findings N3/N5 below: the lock order is not a total order (identity-hash ties), all bookkeeping around the locks (`trace` ArrayLists, `Scheduler.ready` on `ArrayDeque`, `clearWatchesOnWake` on a plain `ArrayList`) is unsynchronized, and no retained test ever executes two concurrent committers (`StmCheck.stmRandomized` at `StmCheck.java:256-304` is one caller thread across 1-3 capabilities). The fix is correct as code; its soundness in the multi-threaded regime it was built for is unproven.

### C3 (torn publish: version before value) — PARTIALLY-FIXED

- FACT: the sole mutation path now publishes payload before version — `TVar.java:77-78` (`VALUE.setRelease` then `VERSION.setRelease`), matching `Thunk.publish` (`Thunk.java:93-105`) and ADR 0013 L1. Reader `version()` uses acquire; validation reads only versions.
- FACT: `snapshot()` (`TVar.java:57-66`) re-checks the value but once; it is not a loop.
- INFERENCE (N1 below, severity H): with two concurrent commits to the same TVar interleaving inside one snapshot's re-sample window, the JMM permits a torn `Snapshot(newVersion, oldValue)` that subsequently passes version validation. Single-writer soundness holds; the ≥2-writer case is exactly the regime the C2 lock work targets (`Stm.java:9-10`). No ADR 0013 §5 litmus exists for TVar (contrast `Thunk.plantPublishStateBeforePayload`, `Thunk.java:150-157`).

### C1 (async delivery never cancels waits) — CONFIRMED-FIXED (STM-side slice only)

- FACT: `Fiber.clearBlockForAsync` (`Fiber.java:346-364`) now dispatches `blockedOn instanceof TVar → Stm.cancel(this)` and a fallback `else → Stm.cancel(this)`; both production delivery sites reach it: `Dispatcher.java:126` and `AsyncHarness.java:70`. `Stm.cancel` (`Stm.java:148-151`) cancels watches and clears the resume body. The c1 regression (`StmCheck.java:73-92`) fails on the parent — genuinely failing-first, though it invokes `f.clearBlockForAsync()` manually rather than through a delivery run.

### H7 (retry discards the continuation) — PARTIALLY-FIXED

- FACT: body and trace retained on the fiber (`Fiber.java:75-82`) on RETRY, re-run once per scheduler step via `Stm.resumeIfPending` (`Stm.java:50-61`) from `Scheduler.step` (`Scheduler.java:114-121`); cancel clears it; pruning (`TVar.pruneDeadEdges`, `pruneEdgesLocked` `TVar.java:121-123`) can never hide a live watch (edge transitions BLOCKED→settled occur only after the watch leaves the deque, under the watchers monitor — no false-dead path found). Honest scoping: "Harness-level resume; Haskell UPDATE-frame STM is a later primop goal" (`Fiber.java:77-78`).
- Not fixed: the resumed protocol is unsound when a parked fiber is stepped before its wake (N2, H); a resumed transaction can silently terminate as ABORTED without re-parking or re-running (N4); the INV-STACK-002/ADR 0013 §4 concern (continuation in a Java field) remains open by explicit deferral.

## New findings

### N1 — H [INFERENCE] Snapshot re-check is not a loop: torn (version, value) pair still passes validation under two concurrent writers

`TVar.snapshot()` (`jvm/rts/src/ghcjvm/rts/TVar.java:57-66`) resamples once. Writers X (value_x @ v+1) and Y (value_y @ v+2) serialize on `commitLock`; the reader takes no lock. Interleaving: `val`=old; X completes; `val2`=value_x → resample branch; `val'`=value_x (Y's value store not yet visible); Y completes; `ver'`=v+2. Result `Snapshot(v+2, value_x)`. Validation compares versions only — v+2 matches — so the transaction commits having used value_x as if it were the v+2 value: a lost update invisible to conflict detection. Fix shape: loop until the version is stable across the value read (`ver1=V.getAcquire; val=VAL.getAcquire; ver2=V.getAcquire; while(ver1!=ver2) …`), which admits only the benign old-version/new-value direction. Not dynamically reproduced (no multithreaded harness exists).

### N2 — H [FACT code paths / INFERENCE interleaving] `Scheduler.step` dispatches a still-parked STM fiber to the Dispatcher; the harness leaves parked fibers on the run queue

- FACT: nothing in the park path dequeues the fiber. `Scheduler.newFiber` enqueues (`Scheduler.java:58`); `StmTxn.parkUnderLocks`/`TVar.watch` set `blockedOn` but never touch a run queue; only `wakeDeferred` adds. Every fiber parked by a direct `Stm.atomically` call remains enqueued.
- FACT: `Scheduler.step` polls such a fiber, `Stm.resumeIfPending` returns `null` for `blockedOn != null` ("still parked", `Stm.java:56-58`), and control falls through to `Dispatcher.run(f)` (`Scheduler.java:123-124`) with no blocked check. For a never-dispatched fiber `f.next` is null → set to `Stop.frame` → clean premature DONE — with watches still registered and the resume body still armed (DONE does not cancel STM state; `ackThrowers` at `Scheduler.java:183-188` is an empty loop).
- INFERENCE tail: a later commit to a watched TVar wakes the dead fiber; the next step re-runs the transaction body post-mortem and can commit it; the following dispatch runs `Stop.run` → `f.popR()` at `rsp == 0` (`Stop.java:23-26`) → `ArrayIndexOutOfBoundsException`. Every retained test avoids this purely by ordering. The H7 integration should skip (or re-park) fibers with `blockedOn != null`, and parking should dequeue.

### N3 — M [FACT + INFERENCE] Multi-threaded regime residuals in the new lock machinery

(a) Lock order is not total: `lockOrder` sorts by `System.identityHashCode` (`StmTxn.java:142`); distinct TVars can share an identity hash code → deadlock possible [INFERENCE; textbook hazard]. (b) Concurrent wakes of one fiber: two committers with disjoint lock sets each drain one edge; both call `clearWatchesOnWake` (`StmTxn.java:193-205` — plain ArrayList copy/clear, CME possible) and `Scheduler.ready` (`Scheduler.java:63-69` — `contains` then `addLast`, double-add possible). (c) Unguarded clobber: `wakeDeferred` sets `f.blockedOn = null` guarded only by `!= null` (`TVar.java:144-146`); `blockedOn` remains a plain field read cross-thread. (d) Trace lists [FACT]: `trace.add` in `applyWriteLocked`/`watch`/`wakeDeferred` and `Scheduler.trace`/runq mutation under held `commitLock`s are plain collections. AC-STATUS marks AC2 PASS on a single-caller-thread corpus only. Also `wakeDeferred` runs at full lock depth (`StmTxn.java:124-126`).

### N4 — M [FACT + INFERENCE] A racing retry aborts to the caller instead of re-running; GHC `retry` never terminates without committing

`parkUnderLocks` returns `ABORTED` when revalidation fails (`StmTxn.java:160-165`); `atomically` clears the resume and returns ABORTED (`Stm.java:35-43`); `Scheduler.step` requeues the fiber as if the transaction finished. In Haskell semantics `atomically` either commits or throws — a retry invalidated by a concurrent commit must re-execute. No retained test exercises the park-revalidation abort path.

### N5 — M [FACT] "failing-first StmCheck regressions" (commit 90c80b1b) is false for C2 and vacuous for C3

- `remediationMultiTVarAtomic` (`StmCheck.java:119-146`) drives the conflicting commit before `txn.finish`; the parent (`866932da` `StmTxn.finish`) validated all reads before applying any write, so it aborts identically — passes green on the parent. The original C2 required two concurrent committers; no such reproducer exists.
- `remediationPublishOrder` (`StmCheck.java:57-70`) uses the new `commitLock`/`applyWriteLocked` API (does not compile on the parent) and is fully sequential; `c3-not-torn` compares `Integer 0` vs `Integer 99` — cannot fail under any publish ordering.
- The c1 and h7 cases do fail on the parent. The commit-message claim is therefore partially unsupported (INV-TEST-002).
- Cross-domain: the "retained run" artifact cited by 90c80b1b (`oracle/0010/evidence/2026-09-21-remediation-stmcheck/stmcheck.out`, 192 at that commit) was overwritten in place by c4c74eac to 195; the 192-run is recoverable only from git history.

### N6 — M [FACT] INV-RTS-004 documentation gap: new monitor regime undocumented in the normative table

`TVar.commitLock` three-level monitor hierarchy plus identity-hash lock ordering and the TVar VarHandle publish table appear in no ADR and no normative doc (`RTS-SEMANTICS.md` mentions TVar once generically; no `commitLock` documentation under `docs/`). The freeze's "no `synchronized` on `TVar`" wording now diverges against two monitors. VarHandle modes themselves unchanged (acquire/release retained).

### N7 — M [FACT] H10 "RTS↔model same-script trace agreement" excludes the traces that matter

`StmTraceDump` compares exactly two scripts — `xor-seed` and `orelse-right` (`StmTraceDump.java:20-42`) — both commit on the first attempt. `joinStm` explicitly filters out `stm-resume-armed`/`stm-resume` ("model has no resume", `StmTraceDump.java:51-53`); no retry, abort, wake, or cancel script is compared. AC1's settling condition (commit/**abort/retry**/orElse agreement) is one-third implemented; the commit message overstates it. The un-compared traces are precisely where N1/N4 divergences live.

### N8 — L [FACT] `clearResume` asymmetry on the retry-abort path

`Stm.atomically` clears the resume on any non-RETRY outcome (`Stm.java:40-42`), but the `RetrySignal` catch in `atomicallyValue` (`Stm.java:75-84`) and the both-arms-retry branch of `orElse` (`Stm.java:127-136`) omit the clear. Masked: `resumeIfPending` re-enters through `atomically`; `atomicallyValue` has zero callers. Also `atomicallyValue`'s resumed run discards the computed value.

### N9 — L [FACT] M9 boundary still uncovered

`parkRetry` aborts on an empty read set (`StmTxn.java:147-152`) and AC-STATUS records the choice, but no StmCheck case covers it. GHC blocks forever (`BlockedIndefinitelyOnSTM`, Goal 0012); the divergence needs the adjacent boundary test.

## Could not verify

Nothing was executed (read-only mandate): N1, N3, N2's crash tail are static JMM/interleaving arguments needing dynamic reproducers; no multithreaded STM harness exists. Gate coverage of the final tip `7f2b46c4` is the evidence lane's question. Scheduler-side C1/H4/H11 judgments belong to the scheduler reviewer. Identity-hash collision frequency not measured.

**Bottom line:** C2's core atomicity and C1's STM-side cancel wiring are real fixes; C3 and H7 are partial (N1, N2); the "failing-first regressions" and "trace agreement" claims are overstated for the C2/C3/H10 slices (N5, N7); the multi-threaded regime the lock work targets remains unproven and partly unsound (N3). Do not sign AC1/AC2 as PASS in their current wording until N1, N2, and N5 are addressed or explicitly bounded.
