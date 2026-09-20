<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0010 — multi-subagent concurrent adversarial review (5× read-only)

- **Date:** 2026-09-20
- **Tree under review:** master `109f2c1e` ("Implement Goal 0010 STM, sparks, timers, NIO, and bound threads"), slice `71fa7d47..HEAD` plus untracked working-tree state.
- **Method:** five independent read-only adversarial reviewers with disjoint mandates (STM/JMM; sparks/timers; NIO/bound threads; oracle/test integrity; architectural invariants + frozen-interface integrity). No builds, no test runs, no edits by reviewers. Operator-requested concurrency exception for this review session (5 read-only reviewers; zero write agents).
- **Labeling:** per INV-TEST-002, findings are labeled [FACT] (code path traced) or [INFERENCE] (interleaving/consequence argued, not executed). Reviewers ran nothing; all dynamic behavior claims need a reproducer.

## Overall verdict

Goal 0010 is **not completable on this implementation without a remediation pass**. All 9 ACs are correctly PENDING. The review found 4 critical and 11 high findings, with heavy independent convergence: the wake/cancel lifecycle of every new wait structure is not wired into the real async-delivery path, STM commit is not atomic under its own multi-capability claim and uses a publish order the repository's own ADR-0013 litmus discipline forbids, and the evidence chain contains a result claim authored before the implementation existed plus zero retained execution of any Goal 0010 code.

No gate should be signed. AC-STATUS must not advance until the remediation items below land with failing-first regressions.

## Critical findings

- **C1 [FACT topology / INFERENCE interleavings] — Async-exception delivery never cancels any Goal 0010 wait structure.** `Fiber.clearBlockForAsync` (`jvm/rts/src/ghcjvm/rts/Fiber.java:337-342`) handles only `Thunk`; its callers `Dispatcher.java:126` and `AsyncHarness.java:70` never invoke `Stm.cancel`, `NioWait.cancel`, or `TimerService.cancel`. A fiber delivered an async exception while parked on any new wait keeps BLOCKED edges; the next commit/poll/fire re-wakes it via `Scheduler.ready` (no liveness check, `Scheduler.java:49-55`) with an unguarded `blockedOn = null` clobber, re-queueing fibers that are unwinding, running, or DONE; a re-stepped DONE fiber crashes `Stop.run` on an empty stack. Confirmed independently by 4/5 reviewers. AC2 is "satisfied" only by `StmCheck` calling the manual `Stm.cancel` API the production path never invokes — self-confirming.
- **C2 [FACT] — STM commit is not atomic across TVars.** `StmTxn.java:112-122` applies `commitWrite` per TVar and returns ABORTED on the first CAS failure with no rollback and no watcher deferral: an aborted transaction's earlier writes stay applied, versions bumped, watchers woken. Requires ≥2 committers (single-capability tests cannot see it). Violates AC-1 atomicity.
- **C3 [FACT] — Torn publish order: `TVar.commitWrite` publishes version before value** (`TVar.java:66-69`: `VERSION.compareAndSet` then `VALUE.setRelease`), while `snapshot()` (`TVar.java:50-57`) can accept new-version/old-value and validation then passes. The repository's own `Thunk.publish` (`Thunk.java:93-105`) uses the correct payload-before-version order and ships `plantPublishStateBeforePayload` (`Thunk.java:150-154`) as a failing litmus for exactly this inversion (ADR 0013 L1). Production code violates the discipline its own litmus plant enforces. INV-RTS-004.
- **C4 [FACT] — Evidence-chain integrity: the "stm-cases 182 on the implementation tip" claim was authored before the implementation existed.** `oracle/0010/AC-STATUS.md:27` states it as present-tense fact; file birth time = mtime 2026-09-20 13:43:43 +0900, i.e. 40 s after activation `daabe52c` (13:43:03) and 2 h 09 m before implementation commit `109f2c1e` (15:52:12), at which point `StmCheck.java` did not exist. No `stm-cases`/StmCheck output is retained anywhere (gate logs, `.agent-runs/`, scratchpad). The static `check()` call-site count in StmCheck.java is exactly 182, indicating the number was pre-decided and the corpus sized to it; the commit message repeats "182 observed". Violates INV-TEST-002 and the goal's assertion-is-not-evidence rule. Correction: re-derive the count from an actual run after the code first compiles.

## High findings

- **H1 [FACT] — Stale retry watches survive a wake.** `TVar.wakeAll` (`TVar.java:110-127`) drains only the written TVar's watcher queue; `fiber.stmWatchTokens` is cleared only by `cancelWatches`, never on wake, contradicting the field doc (`Fiber.java:72-73`). `TVar.java:121` clears `blockedOn` unguarded (contrast `cancelWatch`, `TVar.java:93`). A later commit to any other watched TVar re-awakes a running/finished fiber and can destroy an MVar block record → double wake. Confirmed by 2 reviewers. AC2.
- **H2 [FACT] — Write skew: validation is up-front only.** No commit-time re-validation of the read set and no global commit ordering (`StmTxn.java:99-122`); overlapping-read/disjoint-write transactions both commit. Snapshot isolation, not serializability. AC-1 (multi-capability profile).
- **H3 [FACT] — Lost wakeup in `parkRetry`:** no re-validation between body reads and watch registration (`StmTxn.java:94-97,127-149`); a concurrent commit between last read and park leaves the fiber sleeping through the write it was waiting for. ADR 0013 L3.
- **H4 [FACT code / INFERENCE interleaving] — `throwTo` to a fiber blocked on NIO/timer/STM orphans it:** `Scheduler.java:117-134` reports delivery (RAISE) but never re-queues or readies the target; it is resurrected only by the C1 stale-watch path or never. `ackThrowers` (`Scheduler.java:137-142`) is an empty loop (pre-existing Goal 0009 code, newly reachable through the new wait kinds). INV-RTS-002; undermines AC6.
- **H5 [FACT substring / INFERENCE gate outcome] — `BoundThread.java:60` `t.interrupt()` is a latent gate red:** the only `.interrupt()` in `jvm/rts/src`; the Goal 0008 `ForbiddenApi` scanner (`tests/goal0008/test_async_cases.py`, zero-hit, no allowlist, INV-TEST-001-protected) fails the moment `check` passes the d9c flake. Also an INV-RTS-001 tension (Java interruption as a cancellation backstop for Haskell work, contra ADR 0004) and, on timeout, the non-daemon carrier leaks (interrupt-unresponsive action ⇒ JVM cannot exit). Confirmed by 3 reviewers.
- **H6 [FACT] — BoundThread "native tid" is `Thread.threadId()`** (`BoundThread.java:17,39,42,73-84`): a JVM-internal counter, not an OS tid; AC7's promised "stable native OS-thread identity" is measured vacuously (`bound-tid-stable` proves only one action per Java carrier). Goal 0015 FFI identity work must not build on this mislabeled helper without either an FFM `gettid` route (ADR 0005 permits) or an explicit honest relabel + freeze revision.
- **H7 [FACT] — STM retry discards the continuation.** On RETRY the `StmTxn`, read log, and body are dropped (`Stm.java:24-32`, `StmTxn.finish/parkRetry`); the woken fiber resumes its pre-transaction program point with no UPDATE frame or resume token (Goal 0008 machinery unused). Per ADR 0013 §4 a wait abstraction "must not store unique update ownership only in Java locals." STM is currently a harness-only simulation, not a Haskell-level STM. INV-STACK-002/003 spirit.
- **H8 [FACT] — SparkPool is not a safe work-stealing deque.** Unsynchronized `ArrayDeque` steal path (`SparkPool.java:31,46-67`) can deliver the same size-1 spark to owner and thief; `thunk` is an opaque `Object` never inspected (no blackhole claim), fizzle is a caller-supplied mode flag, the randomized accounting test fabricates fizzles from `rnd.nextBoolean()` (`StmCheck.java:246`), and `spark-at-most-once` merely asserts an empty deque returns null. AC4's at-most-once evaluation obligation currently rests on nothing.
- **H9 [FACT] — Zero execution evidence for the implementation tip.** The completion gate (`make-ready.log`, INDEX=109f2c1e, START 15:57:17) aborted at `d9c-attribution-probe-check`; everything after — `jstg2-tests`, `goal0005`–`goal0010-tests`, `e2e`, and the `jvm` javac target — never ran. No Goal 0010 class has been compiled or executed in any retained artifact.
- **H10 [FACT] — The "independent reference model" never oracles anything.** `stm_model.py` is imported only by `test_stm.py`, which runs the model alone on hand-written scripts; the freeze's own AC1 settling condition — "reference model and RTS agree on commit/abort/retry/orElse traces for the pinned seed scripts" — has no implementing check in the tree. The model structurally mirrors the implementation's blind spots (single-TVar `blocked` map; same missing revalidations) and its trace shapes already diverge (one `stm-retry` per park vs one per watched TVar). Same-author-same-bug risk realized. Confirmed by 3 reviewers.
- **H11 [FACT placement / INFERENCE interleaving] — Wake-before-block race in all three new wait structures:** `blockedOn` is published outside the registry/queue/watchers lock (`NioWait.java:61-65`, `TimerService.java:75-79`, `TVar.java:76-80`), so a wake that completes between registration and the field write leaves a runnable fiber carrying a settled wait as `blockedOn`; `Scheduler.migrate` then silently drops it from all run queues. No recheck loop (contrast `Thunk.java:104`, which has the ADR 0013 L3 recheck).

## Medium findings (consolidated)

- **M1 [FACT] — No RTS integration.** Nothing in production calls `Stm`/`NioWait`/`TimerService`/`BoundThread`; the only consumer is `StmCheck`. The pinned interface map's promises — Capability spark deque **and I/O/timer completion ingress**, Scheduler wake paths for all four kinds, `NioDevice` — are undelivered; `Capability.sparks` is assigned and read by no one. Code-vs-pinned-map divergence is a conformance gap (`test_normative_documents_frozen.py`).
- **M2 [FACT] — Undocumented JMM surface:** plain statics `StmTxn.nextToken` (`:26`), `NioWait`/`TimerService` id counters, public mutable spark counters, plain cross-thread `Fiber.blockedOn`/`stmWatchTokens` writes, mixed monitor/VarHandle regimes, `WaitEdge` javadoc says "CAS" but implements monitors. RTS-SEMANTICS §8 memory-order table not extended; ADR 0013 §1 derivation not recorded.
- **M3 [FACT] — Unbounded retention:** `edges` append-only in TVar/TimerService/NioWait, `stmWatchTokens` grows per park; `waitEdges()` returns dead edges as "live", polluting the Goal 0012 fixed point and strongly retaining dead fibers (INV-HEAP-002 classification duty).
- **M4 [FACT] — TimerService lifecycle holes:** `cancel` readies no one (lost wake on cancel); `shutdown` does not clear `blockedOn` (permanent phantom block; `NioWait.close` does this correctly — inconsistent contract); REAL mode has no driver thread at all (fireDue only test-invoked).
- **M5 [FACT] — `NioWait.close()`:** sequential closes with no try/finally (selector-close throw leaks both pipe ends); concurrent `poll()` after close throws `CancelledKeyException`/`ClosedSelectorException`/`ClosedChannelException` unhandled.
- **M6 [FACT / INFERENCE stall size] — `NioWait.signal()` writes a blocking sink:** undrained signals can block the signaling thread (pipe buffer, ~64 KiB macOS — not measured); one byte wakes every unsettled waiter; bytes for cancelled waits are never drained and satisfy unrelated future waiters (wakeup accounting not token-disciplined).
- **M7 [FACT] — Settler/criterion disjointness:** AC6's zero-leak criterion has no leak measurement (trace-string assertions only); AC8's `waitEdgesPresent` checks STM/TIMER/NIO but not BOUND_PARK, which is never constructed (`WaitEdge.java:13` has zero construction sites) — the check cannot fail on the violation it exists to catch.
- **M8 [FACT] — Commit-plan violation:** the goal's 8-commit plan collapsed into one 17-file, 1,693-line implementation commit; with H9 nothing shows the tree was buildable at each milestone.
- **M9 [FACT] — Empty-read-set `retry` boundary case dodged by implementation and model alike (`StmTxn.java:144-148`, "tests avoid this") — required adjacent negative/boundary coverage missing.
- **M10 [FACT] — Double-park clobber:** all wait sites overwrite `blockedOn` unconditionally (timer arm then STM retry leaves the timer armed with BLOCKED edge → stale wake with the H8/C1 crash tail). No single-waiter discipline.

## Low findings (consolidated)

- **L1 [FACT]** Tautological/decorative assertions pad the corpus: `check("edge-nio-closed", true, "")` (`StmCheck.java:381`); `stm-runq-stable` asserts monotone growth, which a stale double-wake would also satisfy.
- **L2 [FACT]** Freeze-pin letter divergences: "no `synchronized` on `TVar`" vs monitor-on-watchers inside TVar; real-timer test has no early-fire bound and a wall-clock-sensitive upper bound; VIRTUAL-mode constructor still calls `System.nanoTime()`.
- **L3 [FACT]** `BoundThread` catches `Exception` only — an `Error` from the action becomes success-with-null; instance state silently overwritten on reuse.
- **L4 [FACT]** API hygiene: unchecked capability indices, dead `STOLEN` final state, public mutable counters.
- **L5 [FACT]** Uncommitted authoritative state: `AC-STATUS.md` self-described "authoritative" is untracked; completion-gate evidence untracked. Absolute `/Users/angerman` paths in committed gate logs are a pre-existing pattern (Goal 0009 identical); no secret-shaped strings found.

## Convergence matrix (independent reviewers agreeing)

| Finding cluster | STM/JMM | Sparks/Timers | NIO/Bound | Integrity | Invariants |
|---|---|---|---|---|---|
| C1 async-cancel unwired | ✔ | ✔ | ✔ | — | ✔ |
| C2/C3 commit atomicity + publish order | ✔ | — | — | — | ✔ |
| C4 pre-implementation evidence claim | — | — | — | ✔ | — |
| H1 stale watches on wake | ✔ | — | — | — | ✔ |
| H5 BoundThread interrupt | — | — | ✔ | ✔ | ✔ |
| H6 tid mislabel | — | — | ✔ | ✔ | — |
| H10 model not an oracle | ✔ | — | — | ✔ | ✔ |
| H11 wake-before-block race | ✔ | ✔ | ✔ | — | ✔ |
| M1 no RTS integration | ✔ | ✔ | ✔ | — | ✔ |

## What held up (safe-by-evidence)

- Goal 0008/0009 frozen surfaces byte-identical (MVar, `throwTo` handshake, scheduler step semantics, Goal 0009 pinned evidence holds textually).
- AC criteria text unchanged since freeze (pinned section hash reproduces); AC-STATUS honestly all-PENDING; the gate failure is honestly recorded (`GATE_DONE exit=2`).
- No `sun.misc.Unsafe`/JNI/reflection/virtual threads anywhere in the new code (INV-FFI-001 clean; NioWait is JDK-NIO only).
- Commit hygiene: single configured author, no LLM attribution, SPDX headers on all new files, `goal0010-tests` Makefile target documented and wired into `check`.
- Goal 0006 `Thunk` blackhole protocol untouched and sound — and is the correct in-repo pattern (payload-before-version + recheck loop) for the C3 fix.
- No secrets in new evidence; 50-commit architecture review not due (28 commits since `review-1334`).
- WaitEdge `tryAwake`/`tryCancel` transitions are monitor-serialized (no double-fire through the edge itself); virtual-time timer determinism is real (no wall clock on the virtual decision path).

## Recommended disposition (coordinator decision; record in goal/ADR per AGENTS.md rule 7 — this transcript is not a decision)

1. **Gate:** do not sign completion; all ACs remain PENDING (already true). Do not edit AC text (none changed; keep it that way).
2. **P0 remediation (blocking every AC):**
   - Fix `TVar.commitWrite` publish order to `Thunk.publish`'s payload-before-version pattern and adopt its recheck loop; make commit atomic (deterministic TVar lock ordering or validate-under-locks + deferred wake after all versions CAS); add commit-time read-set revalidation (H2) and pre-park revalidation (H3).
   - Wire cancellation into the real delivery path: `clearBlockForAsync` dispatches on `blockedOn` type to `Stm.cancelWatches`/`NioWait.cancel`/`TimerService.cancel`; remove stale watches on wake; guard `wakeAll` with fiber-state checks; single-waiter discipline for `blockedOn` (C1, H1, M10).
   - Fix `Scheduler.throwTo` orphaning for blocked targets (ready the target after RAISE install) and the empty `ackThrowers` loop (H4).
   - `BoundThread`: remove `t.interrupt()` (H5 — INV-TEST-001 requires fixing the implementation, not the Goal 0008 scanner), decide daemon policy, and either route the tid helper through FFM (ADR 0005) or relabel honestly with an explicit goal/freeze revision (H6).
3. **P1:** bound-thread WaitEdge (`BOUND_PARK`) construction; `blockedOn` publish-under-lock with recheck (H11); `AtomicLong` for all token/id counters; bounded/pruned edge registries (M3); deliver or formally revise the interface-map integration promises (M1); implement the AC1 model-vs-RTS trace agreement check and a real leak census for AC6 (M7).
4. **P2:** replace tautological checks, cover the empty-read-set retry boundary, reconcile freeze-pin wording ("no synchronized on TVar", WaitEdge "CAS" javadoc), fix BoundThread Error swallowing.
5. **Evidence correction (C4):** after the code first compiles, re-run `StmCheck`, record actual `stm-cases` output and artifact hashes, and rewrite AC-STATUS so every claim is backed by a retained, dated artifact. Assess C4 as a process defect in the goal record.
6. **d9c provenance flake:** pre-existing per history (passed ~2 h earlier on the pre-0010 tree; slice touches nothing it imports) [INFERENCE] — diagnose independently; it blocks every gate regardless of Goal 0010.
7. **Commit discipline:** remaining Goal 0010 work follows the goal's own milestone commit plan; do not bundle slices.

## Blind spots

- Reviewers executed nothing (read-only mandate): C1/C2/C3/H3/H4/H11 interleavings are static JMM/code-path arguments needing dynamic reproducers; StmCheck's actual pass/fail and case count are unobserved.
- `AC-STATUS.md` timestamp evidence is filesystem-based (birth = mtime, coherent with surrounding mtimes); git cannot corroborate untracked files.
- No out-of-tree caller audit (assumes repo tree is the whole world).
- d9c flake root cause requires reproduction under load.
