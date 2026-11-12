# Defect checklist

- Repo: jvm-ghc
- HEAD: `f25bc266` (`master`)
- Date: 2026-10-14
- Mode: read-only. Product code, tests, and other docs were not modified. This file is the only repository write.
- Requested loop: two loops of 16 full-codebase review rounds (rounds 1–32). Implementation, commits, and `docs/handoff/` copies are suppressed by that read-only constraint.
- Record rule: an item is listed only after the cited lines were re-read and the failing interleaving was checked against the callers. Reviewer suggestions that did not survive that check are omitted.
- Verification label: **source-checked** means the orchestrator re-read the cited source and the call path. A second model is noted when it independently reported the same defect.

## Checklist

- [x] **D-001** — **high** — `NioWait.close` misses a waiter that passed the `closed` check
  - Location: `jvm/rts/src/ghcjvm/rts/NioWait.java:72-105` (`waitReadable`), `jvm/rts/src/ghcjvm/rts/NioWait.java:241-261` (`close`), `jvm/rts/src/ghcjvm/rts/NioWait.java:126-128` (`poll` after close)
  - Context: `waitReadable` tests `closed` before it takes `synchronized (regs)`. `close` sets `closed = true`, then under `regs` snapshots only the registrations already present, clears the list, and posts `MessageBlockedIndefinitely` for that snapshot. A waiter that observed `closed == false` can `regs.add` after that snapshot. It then sets the fiber `BLOCKED` and dequeues it via `scheduler.block`. `close` has already finished, and later `poll` returns 0 because `closed` is true, so nothing posts a wake or `RESOURCE_CLOSED`.
  - Effect: the fiber sits off the run queue forever. Shutdown's own contract ("close posts `RESOURCE_CLOSED`", "must not leak") is not held for this interleaving.
  - Verification: source-checked. `closed` is volatile, but the flag is not re-tested inside the `regs` lock, and `waitReadable` does not roll back the add. Round 31 re-read `waitReadable` (`:72-105`), `poll` (`:126-128`), and `close` (`:241-260`): `closed` is still tested before `synchronized (regs)`, and `close` still sets `closed = true` before it snapshots `regs`. The race is unchanged.
  - Fix direction: hold one lock across the closed test, registration, and the close snapshot; if `closed` is set, fail the wait or post `RESOURCE_CLOSED` before returning.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 NioBlockerCheck 122 passed / 0 failed; NioWait paths unchanged by this batch's diff (StableTable/Python only).

- [x] **D-002** — **high** — async unwind publishes an STM continuation that no longer has its transaction frame
  - Location: `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:18-21` (resume snap), `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:36-47` (update publish), `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:56-73` (`AtomicallyFrame` / `CatchRetryFrame` dropped), `jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java:30-38` (push order), `jvm/rts/src/ghcjvm/rts/Thunk.java:315-317` and `jvm/rts/src/ghcjvm/rts/Thunk.java:269-273` (`publishApStack` / `publish`)
  - Context: the walk records frames above an update into `accum`, then on `AtomicallyFrame` or `CatchRetryFrame` pops that frame, cancels the transaction, and `continue`s without putting the frame into `accum` and without discarding `accum`. The next `ThunkUpdate` frame publishes `accum` as an `ApStack` indirection. `AtomicallyFrame.push` stores parent, action, then the frame; a thunk whose body is inside `atomically#` / `catchRetry#` therefore has the transaction frame below the action frames and above the update frame.
  - Effect: re-entry restores the action instruction pointer with `currentTxn` cleared. `Stm.readTVar` / `writeTVar` then throw `IllegalStateException` ("outside atomically#"). `Scheduler.runOne` catches `Exception` and turns that into a carrier fault (`EXIT_FAULT`), so every later enter of the thunk faults instead of restarting the transaction. Same shape for `catchRetry#` (`AsyncUnwind.java:65-73`).
  - Verification: source-checked against push order in `AtomicallyFrame.push` and pop order in the unwind. Compiled `atomically#` uses this frame (`jvm/compiler/src/ghcjvm/compiler/StmFamily.java`), not the Java `Stm.orElse` helper.
  - Fix direction: when aborting STM on the async walk, drop the snaps that belong inside the transaction (or keep a frame that re-enters `atomically#` / `catchRetry#` under a fresh transaction). Do not `publish` a body that calls TVar primops with a null `currentTxn`.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): AtomicallyRestartBoundaryCheck 47/47, CatchRetryAsyncAbortBoundaryCheck 40/40, StmOrElseUpdateBoundaryCheck 12/12, AsyncStmThunkRecoveryCheck 14/14, all rc 0.

- [x] **D-003** — **high** — scheduled resume of `Stm.orElse` drops the real outcome and can clear the next resume
  - Location: `jvm/rts/src/ghcjvm/rts/Stm.java:191-200` (resume lambda), `jvm/rts/src/ghcjvm/rts/Stm.java:107-118` (`resumeIfPending`), `jvm/rts/src/ghcjvm/rts/Stm.java:80-99` (`atomically` commits the unused transaction and `clearResume`s), `jvm/rts/src/ghcjvm/rts/Scheduler.java:646-665` and `jvm/rts/src/ghcjvm/rts/Scheduler.java:705-721` (treat `COMMITTED` as success)
  - Context: a retrying `orElse` stores `stmResumeBody` as `t -> { orElse(...); }`, ignoring both the transaction `atomically` passes in and the `Outcome` `orElse` returns. `Scheduler.step` / `stepCapability` resume through `Stm.resumeIfPending`, which always wraps that consumer in `atomically`. The wrapper's own transaction never sees the inner reads or the retry request. Its `finish` therefore commits an empty transaction. The `else` branch calls `clearResume`, which deletes the continuation `orElse` just installed if the inner call retried again. An inner `ABORTED` or `CONFLICT` is discarded the same way, and the scheduler observes `COMMITTED`.
  - Effect: a second retry clears `stmResumeBody` while `TVar.watch` has already set the fiber `BLOCKED`. The next wake runs ordinary `Dispatcher` code with no STM body. An abort during that resume is reported to the scheduler as a commit. `ready` then either runs the wrong continuation or refuses because the fiber is still linked (`Scheduler.java:149-151`).
  - Verification: source-checked. This is the Java `Stm.orElse` path that `Scheduler` actually resumes. Compiled `catchRetry#` goes through `CatchRetryFrame` and is the separate defect D-002, not this one.
  - Fix direction: resume `orElse` by calling it directly and propagating its `Outcome`. Do not wrap it in a second `atomically` that ignores that outcome. On `RETRY`, leave the resume consumer `orElse` stored.
  - Verification (closed 2026-11-02, this session): the fix direction is implemented in-branch by `613d0187d` (W1.4-FIX ST4-1/3/4/8), `9947c0ceb` (retain the whole operation for retry resume), and `227e27cd2` (RUNNING before resume): the retry arm stores `() -> orElse(fiber, trace, left, right)` directly, `resumeIfPending`/`resumeStm` propagate its `Outcome` with no wrapping `atomically`, and `orElse` itself re-arms on `RETRY` (no premature `clearResume`). `StmOrElseResumeCheck` 129 cases rc 0, `StmOrElseUpdateBoundaryCheck` 12/12 rc 0, `SelfCheck` rc 0 (Temurin 25.0.3).

- [x] **D-004** — **medium** — device-worker death races with submit and leaves the caller parked
  - Location: `jvm/rts/src/ghcjvm/rts/DeviceWorker.java:116-126` (`workerDied`), `jvm/rts/src/ghcjvm/rts/DeviceWorker.java:135-151` (`submitAndAwait`), `jvm/rts/src/ghcjvm/rts/DeviceWorker.java:161-180` (`loop`)
  - Context: `submitAndAwait` checks `death == null` and `worker.isAlive()`, then enqueues and `acquireUninterruptibly`s. `workerDied` sets `death` and fails only the tasks already in `current` or `queue`. A submit that passes the liveness check, then loses the race with the uncaught handler, enqueues after the drain. The worker thread is already dead, so `unpark` does not run the task, and the caller waits on a semaphore nobody releases.
  - Effect: a Haskell thread blocked in stdout, stderr, or tty IO hangs instead of failing with "device worker died". The comment on `workerDied` says later callers fail at submit; that is not true for the check-then-enqueue window.
  - Verification: source-checked. `queue` is a `ConcurrentLinkedQueue` and `death` is volatile, which does not close this window. The loop catches `Throwable` around `runOnWorker`, so the handler runs for failures outside that try (or an `Error` on the worker). Round 24 re-read `workerDied`, `submitAndAwait`, and `loop` (`:116-180`): the liveness check still precedes `queue.add`, and `workerDied` still fails only `current` and the tasks already queued. A submit that passes the check and then loses the race still waits forever.
  - Fix direction: set `death` and reject new work under one lock that also covers enqueue, and have `submitAndAwait` re-check `death` after a failed or late enqueue and release or throw.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 DeviceCheck rc 0 (link-refused exit 3); DeviceWorker paths unchanged by this batch's diff.

- [x] **D-005** — **medium** — scheduler ingress drops NIO `IOException`s and can leave waiters asleep
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:508-519` (`pollIngress`), `jvm/rts/src/ghcjvm/rts/NioWait.java:126-177` (`poll`)
  - Context: `poll` already turns `ClosedSelectorException`, `CancelledKeyException`, and `ClosedChannelException` into a 0 return. Any other `IOException` from `drainSource` / `read` propagates. `pollIngress` catches `IOException` and ignores it. `drainSource` may already have consumed pipe bytes before the throw.
  - Effect: the readiness event is dropped. If the bytes were consumed, the next `selectNow` does not see the source as readable, and the fiber registered in `waitReadable` stays `BLOCKED`. The comment says this is the closed-selector case; that case does not reach this catch.
  - Verification: source-checked.
  - Fix direction: on `IOException`, post a failure wake to unsettled registrations (or rethrow into the carrier fault path). Do not treat a mid-drain read error as "no events".
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-10-30 MuseWaitWakeNioFailureCheck 24/24 plus NioBlocker 122; ingress paths unchanged by this batch's diff.

- [x] **D-006** — **medium** — `SparkPool` counters and status updates are racy across capabilities
  - Location: `jvm/rts/src/ghcjvm/rts/SparkPool.java:46-53` (`create`), `jvm/rts/src/ghcjvm/rts/SparkPool.java:60-86` (`turn`), `jvm/rts/src/ghcjvm/rts/SparkPool.java:90-99` (`pending` / `pendingAll`)
  - Context: deque mutations are locked per capability, so a spark is polled at most once. `created`, `converted`, `fizzled`, and `stolen` are plain `int`s incremented outside those locks. `Spark.status` is written outside the lock. `pending` and `pendingAll` call `ArrayDeque.size()` with no lock. The pool is constructed with one deque per capability and `turn` steals across them, so those accesses are cross-thread.
  - Effect: lost counter updates and a racy `size()` (Java `ArrayDeque` is not a concurrent reader). Spark accounting and any caller of `pending` can observe torn counts. This is a JMM race on the scheduler's spark structure (`INV-RTS-004`).
  - Verification: source-checked. The steal itself does not double-run a spark; the defect is the unsynchronized metadata and the unlocked `size`. Round 32 re-read the class: `create` still increments `created` outside the deque lock (`:51`), `turn` still writes `status` and the counters after releasing the lock (`:70-86`), and `pending` / `pendingAll` still call `ArrayDeque.size()` with no lock (`:90-99`). `spark#` stays refused. The race is unchanged.
  - Fix direction: update the counters and `status` under the deque lock that claimed the spark, or use atomics. Read `size` under the same lock.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): SparkAccountingCheck rc 0 (workload-sized count observed 978; varies by timing, exit 0 is the verdict).

- [x] **D-007** — **medium** — `TVar.snapshot` spins with no safe point while writers keep the value unstable
  - Location: `jvm/rts/src/ghcjvm/rts/TVar.java:79-107` (`snapshotSeam`), called from `jvm/rts/src/ghcjvm/rts/Stm.java:34-38` (`readTVar` on the carrier)
  - Context: the loop repeats acquire-reads until `VALUE` is the same object around the version read. There is no pause, yield, or async poll. `readTVar#` runs this on the capability carrier inside the Haskell thread.
  - Effect: two committers that keep publishing distinct values hold the carrier inside the spin. That carrier cannot reach a dispatcher safe point, so other fibers on that capability do not run and async exceptions are not delivered (`INV-STACK-003`, `INV-RTS-002`). It ends only when a stable pair happens to be observed.
  - Verification: source-checked. The loop is intentional for a torn snapshot; the missing bound is not.
  - Fix direction: after a bounded number of unstable pairs, leave the transaction as `CONFLICT` and return to the scheduler, or park the reader. Do not spin unboundedly on the carrier.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-10-30 MuseStmSnapshotFallbackCheck 9 passed; snapshot paths unchanged by this batch's diff.

- [x] **D-008** — **high** — implemented `newAlignedPinnedByteArray#` ignores the alignment
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java:20-26`, `jvm/rts/src/ghcjvm/rts/ByteArray.java:383-404` (`pin` allocates `ByteBuffer.allocateDirect(logical.value)`), `primops/implemented-names.txt:188`
  - Context: `newAlignedPinnedByteArray` rejects `align <= 0` and then allocates `new ByteArray(size, true)`. The `align` value is not stored. `pin` allocates a direct buffer of the logical length and copies the payload. Nothing rounds the address up to `align`.
  - Effect: GHC's `newAlignedPinnedByteArray#` promises the contents address is a multiple of `align`. Callers that pin and pass that address to FFI (vectors, atomics, over-aligned C structs) get whatever alignment `allocateDirect` happened to use. The name is on the implemented-primop list. `primops/target_defined.json` lists this primop for size and OOM edges, not for dropping alignment.
  - Verification: source-checked.
  - Fix direction: allocate `align + size` (with `align` a power of two), slice a view at the aligned offset, and keep that view as the pinned native buffer. Refuse a non-power-of-two `align`.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): AlignedPinnedByteArrayCheck 216 checks rc 0.

- [x] **D-010** — **high** — implemented `noDuplicate#` is an empty emitter on a multi-capability scheduler
  - Location: `jvm/compiler/src/ghcjvm/compiler/NoDuplicateFamily.java:30-36`, `primops/implemented-names.txt:196`, `jvm/rts/src/ghcjvm/rts/SparkPool.java:9-11`, `jvm/rts/src/ghcjvm/rts/Scheduler.java:72-86`
  - Context: the emitter body is empty. The comment calls that the native single-capability fast path. The primop is on the implemented list. `Scheduler` builds an `ncaps` capability set and a `SparkPool` whose contract is at-most-once conversion of sparks. Nothing in the emitter reads the capability count, the spark state, or the Haskell stack.
  - Effect: `INV-RTS-002` makes `noDuplicate#` a conformance obligation. `unsafePerformIO` and other callers use it so a sparked thunk is not evaluated twice. With this emitter, a duplicate spark runs the IO again. There is no RTS method for the primop to call.
  - Verification: source-checked.
  - Fix direction: on more than one capability, or when the current thunk is sparked, copy the stack into a fresh thunk and update the original, matching GHC's `stg_noDuplicate`. Keep the empty body only when `ncaps == 1` and the thunk is not sparked.
  - Verification (closed 2026-11-02, this session): the emitter is deliberately untouched (`tests/primops/s2b_golden.json` pins its SHA256, so no new RTS method was added). The multi-cap soundness rests on the RTS claim path instead: `Thunk.enter` (`Thunk.java:394`) CASes `UNEVALUATED` to `BLACKHOLE` eagerly on entry, and `SparkPool.turn` claims the spark under the capability deque lock before any `<update>` frame is pushed, so every `<update>` frame on a fiber's Haskell stack is already `BLACKHOLE` (`INV-RTS-002`). New `SelfCheck.checkNoDuplicateEagerBlackholeMultiCap` races 2 capabilities (`Scheduler(2)` + deque-locked spark steal + shared sparked `Thunk`): the spark is claimed exactly once, the body evaluates exactly once (`evalCount == 1`), and the thunk publishes. `SelfCheck` rc 0 (Temurin 25.0.3). A lazy (non-eager) claim would let both carriers run the body and fail the `evalCount == 1` pin.

- [x] **D-011** — **high** — `plusAddr#` and the off-addr adds wrap, and a wrapped offset can pass the later range check
  - Location: `jvm/rts/src/ghcjvm/rts/Addr.java:131-139` (`plus` for static, native, and pure), `jvm/rts/src/ghcjvm/rts/Addr.java:88-98` (`staticPayload`), `jvm/rts/src/ghcjvm/rts/Addr.java:247-259` (`writeInt8Off` / `readInt8Off`), `jvm/rts/src/ghcjvm/rts/Addr.java:305-318` (`readCharOff`), `jvm/rts/src/ghcjvm/rts/NativeSegment.java:41-43` (`setByte` does not re-check), `jvm/rts/src/ghcjvm/rts/Addr.java:277-292` (`readWideCharOff` already uses `addExact`)
  - Context: `plus` stores `token + bytes` with Java `long` wraparound on every profile. `staticPayload` and `readCharOff` reject only a negative index or an index past the literal. `writeInt8Off` / `readInt8Off` pass `token + offset` straight to FFM. `Long.MIN_VALUE + Long.MIN_VALUE` wraps to 0, which is inside a non-empty buffer. `readWideCharOff` already refuses that add.
  - Effect: two `plusAddr#` steps of `minBound` on a static literal yield token 0, so `staticPayload` treats it as the whole literal. The same pair on a native address makes `writeInt8Off(0, …)` store at byte 0. `staticBytes(new byte[]{'A'}).plus(Long.MIN_VALUE).readCharOff(Long.MIN_VALUE)` returns `'A'`. The mathematical sum is `-2^64`, not 0.
  - Verification: source-checked. A single `plus(Long.MIN_VALUE)` from token 0 stays negative and is refused. Linker/memory review F1 matches this and adds the native write and `readCharOff` paths. Severity raised from medium after that check.
  - Fix direction: compute every base-plus-offset with `Math.addExact`. On overflow, refuse before any array or FFM access.
  - Verification (closed 2026-11-02, this session): cherry-picked the `Addr.java` hunks of `5f364c3e` onto the current tree (identical context): STATIC `readCharOff` computes `token + offset` with `Math.addExact` and refuses `IllegalStateException` on overflow; NATIVE `readInt8Off`/`writeInt8Off` route through the checked `byteAddress` (`IndexOutOfBoundsException` on overflow, single computed address reused for the lifted guard and the store, so no mutation on overflow/guard failure). Restored `522fb459` byte-identically as `jvm/rts/test/ghcjvm/rts/AddrEffectiveOffsetCheck.java` and added the `rts-addr-effective-offset-check` leaf to `Makefile`. `plus` wrapping is untouched (no wrap-dependency test in this tree; `plusAddr` wrap representation stays HELD as recorded in the commit). `make rts-addr-effective-offset-check`: 40 checks rc 0 (Temurin 25.0.3); `SelfCheck` rc 0 on the same build.

- [x] **D-012** — **medium** — JSTG validate, lower, plan, and emit mutate the process-wide recursion limit
  - Location: `jstg2/validate.py:1040-1051` (`_deep_recursion`, limit `100_000`), `backend/lowering/lower.py:499-505` (`lower`), `backend/split/plan.py:254-259` (`plan_block`), `backend/emit/emit.py:244-250` (`emit_class`)
  - Context: each path reads `sys.getrecursionlimit()`, raises it (`100_000`, or at least `MAX_EXPR_DEPTH * 10 + 500`), and restores the saved value in `finally`. The limit is one integer for the whole interpreter. There is no lock. Two overlapping calls interleave as: A saves 1000 and sets the raised limit; B saves that raised limit; A finishes and restores 1000 while B is still walking a deep document; B finishes and restores the raised limit.
  - Effect: a concurrent `validate`, `lower`, `plan_block`, or `emit_class` either hits `RecursionError` on a document that fits the intended limit, or leaves every later Python caller in the process at the raised limit.
  - Verification: source-checked. The `finally` restores the value observed at entry, not a nesting count. Backend/jstg review F2 added the `plan_block` site. That call does raise the limit before its own `check_plan`; the defect here is the shared integer. The emit ordering hole is D-023.
  - Fix direction: use a lock around the whole validate/lower/plan/emit that needs the raised limit, or stop touching the process limit and bound the walk with an explicit depth counter.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in backend/recursion_guard.py (shared threading.Lock + active-caller refcount; baseline restored at last exit); validate/lower/plan/emit all use it; 3 new SharedRecursionGuardTests pass inside 74-test Python OK.

- [x] **D-013** — **high** — thunk claim sticks when the update-frame reserve fails
  - Location: `jvm/rts/src/ghcjvm/rts/Thunk.java:333-337` (`enter` CAS then `owner = f`), `jvm/rts/src/ghcjvm/rts/Thunk.java:455-458` (`beginEvaluation` reserve), `jvm/rts/src/ghcjvm/rts/Fiber.java:535-541` (`revertOwnedBlackholes`), `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java:46-50` (revert only from an `<update>` frame), `jvm/rts/src/ghcjvm/rts/Thunk.java:490-491` (self-enter raises `<<loop>>`)
  - Context: `enter` switches `UNEVALUATED` to `BLACKHOLE` and stores `owner` before `beginEvaluation` asks for the two update-frame slots. `reserve` failure sets `HsException.STACK_OVERFLOW` and returns. Nothing calls `revertBlackhole`. No `<update>` frame was pushed, so a later sync unwind never reaches `ThunkUpdate.unwind`, and `revertOwnedBlackholes` only reverts thunks it finds under an `<update>` frame. The `ApStack` path already reserves the whole chunk before the claim (`Thunk.java:561-570`). Plain enter does not.
  - Effect: a caught stack overflow leaves the thunk `BLACKHOLE` with `owner` still the catching fiber. That fiber's next enter raises `<<loop>>` (`parkWaiter` sees `owner == f`). Any other fiber parks on a black hole that will not be published and will not be reverted, because the owner is alive and is not evaluating the body.
  - Verification: source-checked. Same finding from the throwTo/thunk review (F1).
  - Fix direction: if `reserve(0, 2)` fails after a won claim, `revertBlackhole()` before `reserveFailed()`. Do not leave `BLACKHOLE` with no update frame.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 ThunkClaimReserveFailureCheck 23 cases PASS; claim paths unchanged by this batch's diff.

- [x] **D-014** — **high** — inbox `throwTo` puts the fiber currently inside `Dispatcher.run` back on the run queue
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:393-401` (`applyThrowToMessage` calls `ready`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:133-157` (`ready`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:535-537` (`takeNext` already removed it), `jvm/rts/src/ghcjvm/rts/Dispatcher.java:46-53` (drain at the `CONTINUE` safe point), `jvm/rts/src/ghcjvm/rts/Scheduler.java:596-610` (`DONE` / `FAULT` do not dequeue), `jvm/rts/src/ghcjvm/rts/Stop.java:21-23`
  - Context: `takeNext` has removed the fiber. The next safe point inside that same `Dispatcher.run` drains the owner inbox. For a running unmasked fiber, `blockedOn` is null, so `st == RAISE && (wasBlocked || target.blockedOn == null)` is true and `ready` runs. `ready` refuses only `BLOCKED`, a live `waitToken`, or `DONE`. A `RUNNING` fiber is appended. `runOne` on `DONE` or `FAULT` marks the fiber `DONE` and does not remove that queue entry.
  - Effect: the exception is delivered in the current run, and the fiber is also queued. The next `step` / `stepCapability` runs it again. `Stop.run` pops an empty stack (`rsp == 0` → `ArrayIndexOutOfBoundsException`). `runOne` catches `Exception` and sets `EXIT_FAULT`. A `YIELD` return happens to want that queue slot; completion does not.
  - Verification: source-checked. Same finding from the throwTo/thunk review (F2). `AsyncHarness.tryDeliver` returns `RAISE` after setting `deliveringAsync` and does not set `blockedOn` (`AsyncHarness.java:166-193`).
  - Fix direction: do not `ready` the fiber this carrier is inside `runOne` for. It will see `deliveringAsync` on the way back to the dispatcher loop. Still `ready` a different fiber whose wait was cleared.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 ActiveInboxThrowToCheck 29 cases PASS; inbox paths unchanged by this batch's diff.

- [x] **D-015** — **high** — `migrate` runs a fiber on two capabilities and can drop an in-flight wake
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:240-254` (`migrate`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:226-232` (`enqueueLocked`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:262-278` (`postToOwner`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:286-300` (forward only when the old cap drains)
  - Context: `takeNext` has already removed the running fiber. `migrate` still `enqueueLocked`s when `blockedOn == null` and the state is not `BLOCKED` or `DONE`, which is exactly a fiber inside `Dispatcher.run`. The source carrier keeps executing it while the destination queue can `takeNext` it. Separately, `postToOwner` reads `fiber.capId` before `RtsLock`. `migrate` moves the inbox and publishes `capId` only under that lock. A poster that sampled the old id appends to the old inbox after the move.
  - Effect: two capabilities can run one `Fiber` (stack and registers, no lock). A wake posted across the move sits on the old inbox and is forwarded only if that old capability drains. A driver that only `stepCapability`s the fiber's new cap never sees it. Current Java call sites of `migrate` are `SchedCheck` and `ThrowToDeliveryCheck`; `stepCapability` is the production multi-cap entry and the race is in that primitive.
  - Verification: source-checked. Same finding from the throwTo/thunk review (F3).
  - Fix direction: enqueue on migrate only when the fiber is on a run queue or is runnable and not the fiber inside `runOne`. Read `capId` and append the inbox message under the same `RtsLock` hold, and retry if `capId` changed before the append.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): MuseMigrationAbortMultiPendingCheck rc 0 (forward + reversed).

- [x] **D-016** — **low** — pinned `copyMutableByteArray#` copies forward through an overlapping range
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArray.java:474-485` (`copyBytes`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:322-333` (`copy`), `jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java:691-716` (`copyByteArray#`, `copyMutableByteArray#`, and the non-overlapping variant all call `ByteArrayOps.copy`)
  - Context: the unpinned path uses `System.arraycopy`, which moves overlapping ranges correctly. If either array `usePinView()` (pinned and `nativeView != null`), the path is a forward byte loop: `store8(dstOff + i, load8(srcOff + i))`. `freeze` shares the `Pin` with the mutable array (`ByteArray.java:356-358`), so a frozen alias and its mutable original are the same buffer.
  - Effect: `copyMutableByteArray#` is the memmove primop. On a pinned array, copying `[1,2,3,4]` from offset 0 length 3 to offset 1 yields `[1,1,1,1]`. The overlap-safe result is `[1,1,2,3]`. A copy toward lower offsets happens to be safe. The non-overlapping primop is undefined on overlap; the overlapping one is not.
  - Verification: source-checked. Claude Opus (slice review, `claude-opus.md` F1), the linker/memory review (F3), and the Codex sol retry (F1) reported the same loop. `pin()` has no production caller at HEAD (tests and `docs/research/review-2026-09-21/repro/Repro.java` only), so the bad branch is latent until something calls `pin()`.
  - Fix direction: when `src` and `dst` share a payload or native view and `dstOff > srcOff`, copy from the high end, or copy through a temporary. Keep `System.arraycopy` for the unpinned path.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): source-superseded in ByteArray.copy snapshot-before-write 583d0efe7; copy paths unchanged by this batch's diff.

- [x] **D-017** — **low** — `Fiber.reserve` can pass the logical stack limit by the underflow frame
  - Location: `jvm/rts/src/ghcjvm/rts/Fiber.java:219-232` (limit check), `jvm/rts/src/ghcjvm/rts/Fiber.java:264-276` (`spillSegment` pushes two reference slots), `jvm/rts/src/ghcjvm/rts/Thunk.java:561-566` (the `ApStack` path adds headroom because of this)
  - Context: the check is `committed + current depth + requested` against `stackLimit`. When the current segment cannot hold the request, `spillSegment` adds the old depth to `committed` and then pushes a `SavedSegment` and an `UnderflowFrame` (two reference slots) that the check did not include. The caller's slots are pushed after that.
  - Effect: a reserve that sits exactly on the limit and then spills leaves the reference lane at `stackLimit + 2` without raising `STACK_OVERFLOW`. The `ApStack` restore asks for two extra slots so its own pushes stay inside the limit. Other `reserve` callers (`CatchFrame`, `Apply`, `Thunk.beginEvaluation`) do not.
  - Verification: source-checked. Word lane does not gain extra slots on spill.
  - Fix direction: include the two underflow slots in the limit check when this reserve will spill, and raise `STACK_OVERFLOW` before spilling.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in Fiber.reserve (spill ? 2 : 0); FiberSegmentCountCheck 39 checks, 0 failures, rc 0.

- [x] **D-018** — **low** — a case alternative whose kind does not match the alt type validates, then codegen drops it or throws (closed 2026-11-02: fixture now bumps `profile.jstg_abi` with `version`; guarded batch green, see verification)
  - Location: `jstg2/validate.py:821-837` (V6.4 refuses a `data` alternative only under `prim`), `jvm/compiler/src/ghcjvm/compiler/Reader.java:466-476` (stores any `c`; `con` and `lit` stay null unless the kind is `data` or `lit`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:575-586` (admits any alternative kind), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2753-2758` (`poly` emits only the default), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2762` (`prim` calls `a.lit()`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2777-2778` (`alg` calls `a.con().key()`), `jvm/compiler/src/ghcjvm/compiler/Jstg.java:268` (`Alt.con` is null on a `lit` alternative)
  - Context: under `poly`, codegen runs `deflt.rhs()` and never looks at a `data` or `lit` alternative. Under `alg`, a `lit` alternative has a null constructor, so `a.con().key()` throws `NullPointerException`. Under `prim`, a `data` alternative has a null literal, so `compareLiteral` is called with null. `Codegen.compile` catches `Failure`, not `NullPointerException`. The validator's alt-kind check is only "under prim, alternatives are default or lit". The reader does not check the kind at all.
  - Effect: a 2.1 document with `alt_type` `poly` and both a default and a `data` alternative validates and then always runs the default. An `alg` case with a `lit` alternative crashes the compiler instead of refusing the binding. GHC's own STG does not emit these shapes. The JSTG validator is the gate that is supposed to refuse them.
  - Verification: source-checked. Claude Opus F2. Codex sol retry F3 reported the same `alg`+literal hole and said a read-only validator probe accepted it; that probe was not re-run here. The reader and `prim` call sites were re-read in round 8. Not executed.
  - Fix direction: refuse in the validator and in Admission: `poly` only a default; `alg` only `default` or `data`. In codegen, turn a mismatched alternative into `Failure`.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): closed in `c5c6abba0` — the fixture copies `profile` with `jstg_abi` set to `jstg-2.2-draft`/`jstg-2.1-draft` alongside `version`, satisfying V2.6 and reaching the 2.2/2.1 empty-alts checks: `CaseAlternativeAdmissionCheck` 81 checks passed (`compiler-build-fast` + `compiler-test-build-fast`; implementations `9c891cbe2`/`0ad7c832f`).

- [x] **D-019** — **high** — `catch#` runs the handler at the mask saved on the frame
  - Location: `jvm/rts/src/ghcjvm/rts/CatchFrame.java:44-51` (`unwind` assigns `f.mask` from the popped word, then enters the handler), `jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java:153-157` (push saves `f.mask`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2478-2515` (handler trampoline does not assign `Fiber.mask`)
  - Context: the catch frame stores the mask that was current when `catch#` ran. Unwind writes that word back and sets `f.next` to the handler. `skipAsyncPoll` skips one poll. It does not force `MASKED_INTERRUPTIBLE`. A handler entered from `UNMASKED` therefore stays `UNMASKED` after the first safe point.
  - Effect: GHC runs a `catch#` handler with asynchronous exceptions masked. This handler can take a `throwTo` in its body. `INV-RTS-002`.
  - Verification: source-checked at HEAD. The same behaviour was executed as CC-9 / RC-8 in `docs/research/review-2026-09-21/` (`04-rts-concurrency.md`, `03-rts-core.md`). Claude Opus named it and did not count it as new. The lines are still the ones above.
  - Fix direction: on catch unwind, set the mask to `MASKED_INTERRUPTIBLE` unless it is already `MASKED_UNINTERRUPTIBLE`, and restore the saved mask when the handler returns. Do not leave an unmasked handler.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): CatchMaskRestoreCheck 59 cases, 0 failures, rc 0.

- [x] **D-020** — **medium** — in-place grow of a pinned byte array drops the published native buffer
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArray.java:383-404` (`pin` allocates `logical` bytes and returns a `duplicate`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:282-298` (`resize` within `payload.length` calls `ensureNativeViewCapacity`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:440-452` (replaces `pin.nativeView`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:419-425` (`unpin` copies only the current view)
  - Context: `pin()` sizes the direct buffer to the logical length, not the heap capacity, and hands back a duplicate of that buffer. A later `resize` that still fits in `payload.length` but exceeds the native capacity allocates a new direct buffer and stores it in `pin.nativeView`. The buffer previously returned keeps the old memory. Haskell `writeInt8` then uses the new view. `unpin` copies only the new view back to `payload`.
  - Effect: a write through the address `pin()` already returned is not in the array after `unpin`, and a later `pin()` is a different address even though `resize` returned the same `ByteArray`. `pin()` has no production caller at HEAD (tests and the 2026-09-21 repro only). `newPinnedByteArray#` sets the pin flag without installing `nativeView`, so this branch runs only after `pin()`.
  - Verification: source-checked. Linker/memory review F2.
  - Fix direction: allocate the native view at `payload.length` on first pin and only raise its limit when the logical length grows, so the address stays stable up to heap capacity. If a reallocation is required, do not leave the old duplicate attached to this object.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in ByteArray.pinLocked / ensureNativeViewCapacity; AlignedPinnedByteArrayCheck 216 checks rc 0.

- [x] **D-021** — **medium** — duplicate `static_defs` for one id link as the last definition
  - Location: `jvm/rts/src/ghcjvm/rts/Linker.java:898-912` (`firstVisit`)
  - Context: the scan over the module's `static_defs` assigns `def = dm` for every object whose id matches. A second definition does not throw `Refused`. The plan is then built from that last object (constructor and arguments).
  - Effect: a manifest with two `static_defs` for one reachable id links the last constructor and arguments. The linker is the reader of that manifest. A bad duplicate is not refused.
  - Verification: source-checked. Linker/memory review F4. Not executed.
  - Fix direction: if a second `static_def` has the same rendered id, throw `Refused` before building the `StaticPlan`.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): `LinkerStaticAdmissionCheck` 76 checks PASS (implementation commit `dd4e430e4`). `.build` classes from `make validator-build-fast rts-test-build compiler-test-build` (offline, documented fast fallbacks).

- [x] **D-022** — **high** — `catch#` leaves the handler on the stack when the catch-frame reserve fails
  - Location: `jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java:138-164` (`emitCatch`), `jvm/rts/src/ghcjvm/rts/CatchFrame.java:20-23` (`push` returns false without pushing an `Info`), `jvm/rts/src/ghcjvm/rts/Fiber.java:219-232` (`reserve` sets `STACK_OVERFLOW` and does not pop), `jvm/rts/src/ghcjvm/rts/Fiber.java:326-327` (`topInfo` casts the top reference to `Info`), `jvm/rts/src/ghcjvm/rts/Dispatcher.java:132-140`, `jvm/rts/src/ghcjvm/rts/Scheduler.java:565-571`
  - Context: `emitCatch` reserves one reference, `pushR`s the handler closure, then calls `CatchFrame.push`. That push reserves one word and two references. If the second reserve fails, the handler object is still the top stack slot and no frame `Info` was pushed. The failure arm calls `reserveFailed` and returns. `reserve` has set `raised` to stack overflow, so the status is `RAISE`. The dispatcher unwinds `topInfo()`. That slot is the handler closure, not an `Info`.
  - Effect: the cast throws `ClassCastException`. `runOne` catches it and sets `EXIT_FAULT`. An outer handler never sees `STACK_OVERFLOW`. The window is one reference of room (the handler push fits) and not enough room for the catch frame's word or its two references.
  - Verification: source-checked. Primop-family review F1.
  - Fix direction: reserve the handler slot and the catch frame in one check, and push only after that succeeds. On the current failure arm, `popR` the handler before `reserveFailed`.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 CatchCompiledGeomCheck 36 checks, 0 failures; catch paths unchanged by this batch's diff.

- [x] **D-023** — **medium** — `emit_class` runs recursive plan checks before it raises the recursion limit
  - Location: `backend/emit/emit.py:227-228` (`_check_plans_by_identity` before the raise), `backend/emit/emit.py:245-250` (the raise wraps only `encode_block`), `backend/split/plan.py:452-483` (`check_plan`; `budgets=True` calls `estimate_block`), `backend/split/plan.py:126-135` (`estimate_op` recurses into every `OpCase` alt), `backend/split/plan.py:500-521` and `backend/split/plan.py:535-537` (`_terminates` on a non-final shard, on a final shard that has joins, and on every join body), `backend/lowering/ir.py:224-249` (`terminates` recurses once per alt), `backend/lowering/lower.py:93` (`MAX_EXPR_DEPTH = 4096`), `backend/lowering/lower.py:499-505` (`lower` raises the limit first)
  - Context: `lower` accepts a single-alt case nest up to depth 4096 because it raises the process limit before walking. `emit_class` then calls `check_plan` at the default limit (~1000). `_pool_items`, `jump_targets`, and `max_case_depth` are already iterative, and `estimate_class_pool` (`emit.py:234`) uses the iterative pool walk, so those are not this crash. `encode_block` (`emit.py:141-152`) also uses the iterative depth check, and it runs only after the raise. `plan_block` (`plan.py:254-259`) raises before its own `check_plan`. Unsplit emit passes `continues` all-`None`, so `budgets=False` (`emit.py:304-305`) and the `estimate_block` call is skipped; the `terminates` checks are not budget-gated.
  - Effect: a block `lower` accepts crashes `emit_class` with `RecursionError` instead of class bytes or a `Refusal`. Two shapes: an unsplit emit whose body is a single-alt case nest past the default limit and which has at least one join (`plan.py:517` calls `terminates` on that body; a deep join body hits `plan.py:537` even if the method body is shallow); any split emit (`budgets=True`) of such a nest, because `estimate_op` recurses before `terminates`, joins or not. A join-free unsplit emit of the same nest does not call those walks.
  - Verification: source-checked. Backend/jstg review F1. Not executed. `plan_block` does not have this ordering bug.
  - Fix direction: raise the limit in `emit_class` before `_check_plans_by_identity` and restore it in `finally` after encode, or make `terminates` and `estimate_op` iterative the way `max_case_depth` and `_pool_items` already are.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in emit_class (limit raised before _check_plans_by_identity and estimate_class_pool, held through encode_block); 2 new EmitLimitOrderTests pass (1500-deep nest + limit-order spy).

- [x] **D-024** — **medium** — duplicate join parameter names bind only the last slot
  - Location: `backend/lowering/ir.py:132-135` (`JoinBinder.slots`), `backend/lowering/lower.py:127-128` (binding slot names are refused), `backend/lowering/lower.py:151-156` (`shadow` allocates a fresh index and overwrites `_env[name]`), `backend/lowering/lower.py:305-307` (`SlotRef` resolves through `lookup`), `backend/lowering/lower.py:483-493` (`_lower_join`), `backend/lowering/lower.py:529-533` (duplicate join names are refused; parameter names are not), `backend/emit/Emit.java:585-619` (`emitJump` copies every argument into `j.params[k]`)
  - Context: `_Slots.__init__` refuses a repeated binding-slot name. `_lower_join` does not. `shadow(("x", "x"))` yields two parameter indices and leaves `_env["x"]` on the second. The body is lowered against that env, then the outer env is restored, so only that join body is affected. `emitJump` still writes every jump argument into the distinct parameter indices (the parallel move). `jstg2/validate.py` has no join-parameter uniqueness check.
  - Effect: a join `k(x, x)` whose body returns `x`, jumped to with `k(1#, 2#)`, returns `2#`. A body that returns `(x, x)` returns `2#` twice. The first parameter is stored and never read under that name. No `Refusal` is raised. GHC is not known to emit this shape; the lowerer still accepts it and emits the wrong value.
  - Verification: source-checked. Backend/jstg review F3. Not executed. Duplicate binding slot names and duplicate join names are already refused, and are not this defect.
  - Fix direction: refuse a repeated name in `join.slots` the same way `_Slots.__init__` refuses a repeated binding slot.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in _lower_join (duplicate join slot refusal before shadow); 3 new DuplicateJoinSlotTests pass (refusal + two controls).

- [x] **D-025** — **medium** — `pin()` on a frozen pinned array returns a fresh snapshot instead of the shared view
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArray.java:73-80` (pinned construction leaves `nativeView` null), `jvm/rts/src/ghcjvm/rts/ByteArray.java:102-105` (`isPinned` is the flag), `jvm/rts/src/ghcjvm/rts/ByteArray.java:356-357` (`freeze` shares the `Pin`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:383-394` (`pin`)
  - Context: `new ByteArray(capacity, true)` sets `pin.pinned` and leaves `nativeView` null. `freeze` shares that `Pin` and sets `frozen`. `pin` returns the shared duplicate only when `pin.pinned && pin.nativeView != null`. Otherwise a frozen receiver takes the ephemeral branch: a new direct buffer, a copy of `payload`, and no write to `pin.nativeView`. The comment says a frozen already-pinned alias returns a duplicate of the shared view. The code treats "already pinned" as "a native view is installed", so a pinned array that was frozen before the first installing `pin()` misses that arm. `isPinned()` is already true.
  - Effect: each `pin()` on that frozen alias returns a different buffer. A later write through the mutable alias is not in those buffers, and a later `pin()` on the mutable alias installs a different address. Distinct from D-020, which replaces an existing `nativeView` on in-place grow. `pin()` has no production caller at HEAD; `newPinnedByteArray#` and `unsafeFreezeByteArray#` are the primops that build this state.
  - Verification: source-checked. Codex sol retry F2. Not executed.
  - Fix direction: when `pin.pinned` is true and `nativeView` is null, install one shared view before the frozen snapshot branch. Keep the ephemeral buffer for a frozen array whose `Pin` is not pinned.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in ByteArray.pinLocked / ensureNativeViewCapacity; AlignedPinnedByteArrayCheck 216 checks rc 0.

- [x] **D-026** — **medium** — `nullaryValue` builds a field-less constructor for a descriptor that has fields
  - Location: `jvm/rts/src/ghcjvm/rts/Linker.java:482-483` (`statics` kind `constructor`), `jvm/rts/src/ghcjvm/rts/Linker.java:944-946` (static argument kind `constructor`), `jvm/rts/src/ghcjvm/rts/Linker.java:991-996` (`nullaryValue`), `jvm/rts/src/ghcjvm/rts/Con.java:48-58` (`make` picks the shape from the array lengths), `jvm/rts/src/ghcjvm/rts/Info.java:118-123` (`fieldCount` / `fieldRep`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3454-3484` (`readFields` checkcasts the shape from `fieldReps`)
  - Context: `nullaryValue` checks only that `constructors` contains the key, then `Con.make(info, new long[0], new Object[0])`. Empty arrays select `Con.C0` even when that constructor's `field_reps` is non-empty. The same helper serves a top-level `statics` entry of kind `constructor` and a static-def argument of kind `constructor`. `firstVisit` does check that a `static_def`'s argument count matches `field_reps`. This path does not.
  - Effect: a manifest that labels a one-field constructor as kind `constructor` links a `Con.C0` whose `Info` still describes the field. A case alternative that binds that field checkcasts to `Con$W1` or `Con$R1` and throws `ClassCastException`. The field value was never stored. GHC is not known to emit this label for a non-nullary constructor; the linker accepts it.
  - Verification: source-checked. Codex sol retry F4. Not executed.
  - Fix direction: in `nullaryValue`, refuse unless the constructor's field list is empty. Build the value with `Con.make` only after that check.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): `LinkerStaticAdmissionCheck` 76 checks PASS, same run as D-021 (implementation commit `dd4e430e4`).

- [x] **D-027** — **low** — a non-hex string payload crashes the compiler instead of refusing the document
  - Location: `jvm/compiler/src/ghcjvm/compiler/Reader.java:305` (top-level string binding `bytes`), `jvm/compiler/src/ghcjvm/compiler/Reader.java:388` (literal kind `string`), `jvm/compiler/src/ghcjvm/compiler/Main.java:94-106` (`compile` catches `Json.Refused` and `StackOverflowError` around `Reader.read`), `jvm/compiler/src/ghcjvm/compiler/Main.java:74-83` (`run` does not catch `IllegalArgumentException`)
  - Context: both sites pass the JSON string to `HexFormat.of().parseHex`. That method throws unchecked `IllegalArgumentException` when the length is odd or a character is not hex. The same reader turns a bad vec count into `Refused` (`Reader.java:269-270`). `jstg2/validate.py` does not check this alphabet. The frontend's own `hexBytes` emits valid hex; a document that is not produced by that function is the input.
  - Effect: `ghcjvm.compiler.Main` dies with an uncaught `IllegalArgumentException` instead of the refusal exit (status 3) used for other bad documents. `validate` can accept the same document.
  - Verification: source-checked. Not executed.
  - Fix direction: catch `IllegalArgumentException` at both `parseHex` calls and throw `Refused` naming the field.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): `ReaderHexRefusalCheck`: 136 checks passed (implementation commit `bd83b0cbd`).

- [x] **D-028** — **high** — a `retry` that read more than one TVar drops the wake
  - Location: `jvm/rts/src/ghcjvm/rts/StmTxn.java:183-197` (`parkUnderLocks` builds one `WaitEdge` per read TVar), `jvm/rts/src/ghcjvm/rts/TVar.java:135-140` (`watch` stores that edge in `waitToken`), `jvm/rts/src/ghcjvm/rts/TVar.java:115-128` (`applyWriteLocked` drains that TVar's watchers), `jvm/rts/src/ghcjvm/rts/TVar.java:188-207` (`wakeDeferred` posts the drained edge, then `clearWatchesOnWake`), `jvm/rts/src/ghcjvm/rts/StmTxn.java:222-230` (`clearWatchesOnWake` drops every watch that shares the long token), `jvm/rts/src/ghcjvm/rts/Scheduler.java:304` and `jvm/rts/src/ghcjvm/rts/Scheduler.java:329-332` (`applyWake` requires `waitToken == token`)
  - Context: the long stored in `WaitEdge.cancelToken` is one value for the whole retry, and `cancelWatch` matches that long. `Fiber.waitToken` is the edge object, and `watch` assigns it on every TVar, so the last `readOrder` entry wins. A commit of an earlier TVar `tryAwake`s that TVar's edge, `clearWatchesOnWake` cancels the rest, and `MessageWakeup` carries the earlier edge. `applyWake` treats a different object as a stale token and leaves the fiber `BLOCKED`. `TVar` is not a `Blocker`, so the cancel arm in `applyWake` does not run. A retry of one TVar, or a commit that wakes the last `readOrder` edge before any other, still matches.
  - Effect: `atomically { readTVar a; readTVar b; retry }` stays blocked after a committed write to `a`. The watches are already gone, so a later write of `b` has nothing to wake. The empty-read `blockedIndefinitelyOnSTM` path (`AtomicallyFrame`) does not apply. The same hang happens for `orElse (readTVar a >> retry) (readTVar b >> retry)` when `a` is written. Distinct from D-003, which is the scheduled `Stm.orElse` resume reporting the wrong outcome.
  - Verification: source-checked. STM commit review. Not executed. `WaitEdge` documents that the protocol token is object identity, not `cancelToken`.
  - Fix direction: park the fiber on one shared `WaitEdge`, store that object once in `waitToken`, register it on every read TVar, and post that same object.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 StmMultiTVarRetryCheck 71 + StmRetryCancelRaceCheck 24; retry paths unchanged by this batch's diff.

- [x] **D-029** — **high** — `orElse` reads the published TVar, not the enclosing transaction's write
  - Location: `jvm/rts/src/ghcjvm/rts/StmTxn.java:33` and `jvm/rts/src/ghcjvm/rts/StmTxn.java:45-51` (`parent` is stored by `beginOrElse` and never read), `jvm/rts/src/ghcjvm/rts/StmTxn.java:54-65` (`read`), `jvm/rts/src/ghcjvm/rts/StmTxn.java:79-85` (`write`), `jvm/rts/src/ghcjvm/rts/StmTxn.java:95-106` (`mergeChild`), `jvm/rts/src/ghcjvm/rts/CatchRetryFrame.java:34-35` and `jvm/rts/src/ghcjvm/rts/CatchRetryFrame.java:51-57`, `jvm/rts/src/ghcjvm/rts/Stm.java:34-48` (`readTVar` / `writeTVar` use `currentTxn`), `jvm/rts/src/ghcjvm/rts/Stm.java:161-174` (the Java `orElse` runs the branch on the child)
  - Context: `catchRetry#` installs the child as `currentTxn`. `read` returns the local write log, else a fresh `snapshot()` of the published cell. It does not walk `parent`. `write` snapshots the published cell when the local log has no entry. On success, `mergeChild` keeps an outer write and adds the child's write. Validation compares the outer snapshot with the published version, so the commit still succeeds.
  - Effect: `atomically (writeTVar x 1 >> orElse (readTVar x >>= \v -> writeTVar y v) (return ()))` commits `x = 1`, `y = 0` when `x` was `0` before the transaction. The left branch must observe `v == 1` and commit `y = 1`. A `retry` inside the left branch is also decided from the pre-transaction value, so the wrong alternative runs. No other thread is required. Distinct from D-002, which drops the frame on async unwind, and from D-003.
  - Verification: source-checked. STM commit review. Not executed. A search of `StmTxn.java` shows `parent` is assigned and never read.
  - Fix direction: resolve `read` and `write` by walking the parent chain. Do not snapshot a TVar an ancestor has already read or written.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 StmChildLogCheck 45 cases PASS; child-log paths unchanged by this batch's diff.

- [x] **D-030** — **high** — resuming an `ApStack` runs the suspended computation at the enterer's mask, and a captured `MaskFrame` then overwrites that mask
  - Location: `jvm/rts/src/ghcjvm/rts/MaskFrame.java:12` and `jvm/rts/src/ghcjvm/rts/MaskFrame.java:19-32` (the frame's only word is the previous mask; `run` assigns it to `Fiber.mask`), `jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java:201-215` (`emitMask` pushes that previous word, then `putfield`s the new mask), `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:18-21` and `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:30-47` (the mask arm copies the frame and does not read `Fiber.mask`), `jvm/rts/src/ghcjvm/rts/Fiber.java:331-337` (`resumeSnap`), `jvm/rts/src/ghcjvm/rts/Fiber.java:570-580` (`snapAndPop` copies `info.wordSlots` only), `jvm/rts/src/ghcjvm/rts/ApStack.java:70-89` (restore is bottom-first), `jvm/rts/src/ghcjvm/rts/AsyncResume.java:20-36`, `jvm/rts/src/ghcjvm/rts/Thunk.java:567-595` (`f.next = ap.entry()`), `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java:57-66` (return publishes the value and does not touch `mask`)
  - Context: `MaskFrame` is `Info.block(..., wordSlots=1, refSlots=0)`. The stored word is the mask from before `mask#` / `unmask#`. The mask that is in force lives only in `Fiber.mask`. `resumeSnap` runs before the walk and packages `Fiber.next` plus the register file. `snapAndPop` of a `MaskFrame` copies that one restore word. The comment above the mask arm says the frame is applied to the exceptional continuation; the code only appends the snap. `publishApStack` reverses the chunk, so `AsyncResume` is on top and runs first. `AsyncResume.run` restores registers and `f.next` and does not assign `f.mask`. `Thunk.enterIndirectee` claims the thunk, pushes `ThunkUpdate`, and enters the `ApStack` without assigning `f.mask`. `MaskFrame` is inside that chunk only when the frame sat above the `ThunkUpdate` being unwound. A `mask#` wrapped around the call that entered the thunk sits under that update frame and stays on the original stack; it is not in this chunk.
  - Effect: a thunk body that called `maskUninterruptible#` (or `maskAsyncExceptions#`) and then suspended is resumed at whatever mask the entering fiber happens to have. An unmasked enterer runs that critical section unmasked (`INV-RTS-002`). When the restored `MaskFrame` returns, `run` writes the captured previous word, so an enterer that is itself inside `maskUninterruptible#` can be set back to `UNMASKED` for the rest of the thunk. `ThunkUpdate.run` does not put the enterer's mask back. Sync `MaskFrame.run` and `MaskFrame.unwind` on the fiber that pushed the frame still restore the saved word; those paths are not this bug. The handler's mask is D-019. A reviewer cited a GHC `Exception.cmm` note for the same `AP_STACK` hole; that file was not opened here.
  - Verification: source-checked. Stack-frame resume review. Not executed.
  - Fix direction: save `Fiber.mask` in the resume snap and install it in `AsyncResume.run` before the continuation. Keep applying a restored `MaskFrame`'s word so an unmask nested inside the chunk still takes effect. Remember the enterer's mask next to the `ThunkUpdate` pushed at `Thunk.java:591-593`, and write it back in `ThunkUpdate.run` after the chunk returns.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): ApStackMaskResumeCheck 44 cases, rc 0.

- [x] **D-031** — **medium** — `MessageBlockedIndefinitely` is not tied to the wait it closes
  - Location: `jvm/rts/src/ghcjvm/rts/NioWait.java:241-260` (`close` posts after `tryCancel`), `jvm/rts/src/ghcjvm/rts/NioWait.java:147-168` (`poll` `tryAwake`s outside the registration lock, then sets `settled`), `jvm/rts/src/ghcjvm/rts/NioWait.java:212-220` (`postClosed`), `jvm/rts/src/ghcjvm/rts/TimerService.java:113-124` (`cancel` posts `MessageWakeup` and leaves the handle on the queue), `jvm/rts/src/ghcjvm/rts/TimerService.java:169-194` (`shutdown`), `jvm/rts/src/ghcjvm/rts/WaitEdge.java:63-81` (`tryAwake` / `tryCancel`), `jvm/rts/src/ghcjvm/rts/MessageBlockedIndefinitely.java:12` (no token field), `jvm/rts/src/ghcjvm/rts/Scheduler.java:410-429` (`applyBlockedIndefinitely`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:914-934` (`shutdown` drains, then marks leftover fibers `DONE`)
  - Context: `close` adds every registration that is not yet `settled` and ignores the boolean from `tryCancel`. `poll` picks an unsettled registration under `regs`, then calls `tryAwake` after releasing that lock, and only then sets `settled` and posts `MessageWakeup`. A `tryAwake` that wins still loses to `close`, which posts `MessageBlockedIndefinitely` as well. `TimerService.cancel` posts a wakeup and does not remove the handle; `shutdown` later `tryCancel`s that same handle, ignores the failure, and posts the closed message too. The message carries the fiber and the exception, not the `WaitEdge`. `applyBlockedIndefinitely` cancels whatever `blockedOn` is current when the fiber is `BLOCKED`, then `enqueueAsync`s `RESOURCE_CLOSED` for any state other than `DONE`.
  - Effect: a wait that already awoke, or a timer that was already cancelled, still receives `RESOURCE_CLOSED`. If the fiber has blocked on a different resource by the time the owner applies the message, that newer wait is cancelled. `Scheduler.shutdown` sets `stopped` first and marks non-`DONE` fibers `DONE` after the drain, so a step that has not yet entered `step` / `stepCapability` will not run the exception. A step that already passed the `stopped` check can deliver it. Distinct from D-001, which loses a waiter that arrived after `closed` was set, and from D-005, which swallows `poll`'s `IOException`.
  - Verification: source-checked. Not executed.
  - Fix direction: post the closed message only when `tryCancel` returns true, and put that `WaitEdge` on the message. `applyBlockedIndefinitely` should follow `applyWake`: refuse unless `waitToken` is that edge.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in Scheduler.applyBlockedIndefinitely exact-token check (target.waitToken != msgToken); retained prior evidence, paths unchanged by this batch's diff.

- [x] **D-032** — **medium** — `quot` / `rem` by zero throws a Java exception and skips the Haskell stack
  - Location: `jvm/compiler/src/ghcjvm/compiler/IntFamily.java:38-39` and `jvm/compiler/src/ghcjvm/compiler/IntFamily.java:57-64` (`quotInt#`, `remInt#`, `quotRemInt#` emit `ldiv` / `lrem`), `jvm/compiler/src/ghcjvm/compiler/WordFamily.java:36-39` and `jvm/compiler/src/ghcjvm/compiler/WordFamily.java:55-62` (`Long.divideUnsigned` / `remainderUnsigned`), `jvm/compiler/src/ghcjvm/compiler/SizedFamily.java:53-68` (the sized `quot` / `rem` rows), `jvm/rts/src/ghcjvm/rts/Scheduler.java:562-579` (`runOne` catches `Exception`)
  - Context: a zero divisor makes `ldiv`, `lrem`, `Long.divideUnsigned`, and `Long.remainderUnsigned` throw `ArithmeticException`. That exception leaves the generated method, crosses `Dispatcher.run`, and is caught by `runOne`. The catch prints the Java exception, calls `Fiber.fault`, sets `exitStatus` to `EXIT_FAULT`, and marks the fiber `DONE`. It does not walk `CatchFrame` or any other explicit frame. `INV-STACK-001` says the Java stack is not load-bearing for Haskell correctness. `goals/0005-strict-end-to-end-subset.md` records this exit-4 edge as unresolved and says writing it into the profile was left as an operator decision. `Long.MIN_VALUE / -1` does not throw: the JVM integer division returns the dividend. That overflow case is not this item.
  - Effect: `quotInt# 1# 0#` (and the word and sized twins) kills the fiber with exit 4. A `catch#` on the explicit stack does not run. The same is true for `rem` and `quotRem`. A prior execution note is `docs/research/review-2026-09-21/02-admission-primops.md` (PR-2). This round re-read the emitters and the catch.
  - Verification: source-checked. The September 2026 note executed the throw. This round did not re-execute it.
  - Fix direction: test the divisor and return `Abi.RAISE` with a Haskell exception (or `Abi.FAULT` without a Java throw) before the divide. Do not let `ArithmeticException` leave the primop.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): division-by-zero (D5-01, R8-05, CompilerAbiCheck.sizedQuotRemDiv0) is pinned target-defined behavior in primops/target_defined.json (INV-TEST-001/INV-TEST-003); PlanBridgeWordQuotRemCheck 24 controls passed, rc 0. No product change.
  - Verification (closed 2026-11-02, this session, as target-defined with no product change): re-read `primops/target_defined.json` (`D5-01` division-by-zero for `quotInt#`/`remInt#`/`quotWord#`/`remWord#`/`quotRemInt#`/`quotRemWord#`, `R8-05` for the sized `quot`/`rem` family with `CompilerAbiCheck.sizedQuotRemDiv0`): the `ArithmeticException`-on-zero-divisor outcome is recorded target-defined behavior, not a conformance failure, so the Java-stack bypass is classified, not fixed. No test, oracle, threshold, or classification was weakened.

- [x] **D-033** — **medium** — the backend loader initializes a superclass it never checked
  - Location: `backend/runtime/Loader.java:19-23` (the contract), `backend/runtime/Loader.java:67-95` (`check`), `backend/runtime/Loader.java:103-126` (`clinitKind` accepts `absent` and `empty`), `backend/runtime/Launch.java:111` (`Class.forName(binary, true, loader)`), `backend/emit/Emit.java:385-403` (`buildClass` never calls `withSuperclass`), `jvm/rts/src/ghcjvm/rts/Loader.java:153-178` (the RTS loader, which is not this bug), `jvm/rts/src/ghcjvm/rts/Code.java:16-17` (`Code` has no static initializer)
  - Context: `check` classifies only the methods of the class being defined. A `<clinit>` that is missing, or whose body is only `return` / `nop`, is allowed. It does not read the superclass. `Emit.buildClass` builds a public class and does not set a superclass, so those bytes extend `java/lang/Object`. `Launch` then initializes the defined class. JVMS §5.5 initializes the superclass before the class. The RTS loader refuses any superclass other than `ghcjvm/rts/Code` and refuses any `<clinit>` at all. `Code` has no static initializer.
  - Effect: a classfile that is not `Emit`'s output can name another superclass, pass `check`, and run that superclass's `<clinit>` during `Class.forName`. `Emit`'s own classes do not. This is the backend harness loader, not `ghcjvm.rts.Loader`.
  - Verification: source-checked. Loader/admission review. Not executed. No class was defined in that review.
  - Fix direction: in `backend/runtime/Loader.check`, refuse the class unless it is a non-interface whose superclass is `java/lang/Object`. Refusing a superclass other than `Object` does not cover a superinterface. That hole is D-042.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in backend/runtime/Loader.check (non-Object/missing/interface-flag superclass refused before verify); 2 new SuperclassDoorTests pass via bytes and classpath, superclass <clinit> never ran.

- [x] **D-034** — **medium** — a repeated jar entry name replaces the earlier bytes (closed 2026-11-02: duplicate-entry refusal in `387747e15` plus pre-normalization raw-entry guard in `c5c6abba0`; guarded batch green, see verification)
  - Location: `jvm/rts/src/ghcjvm/rts/Main.java:221-234` (`readJar`), `jvm/rts/src/ghcjvm/rts/Main.java:119` (the map is passed to `Linker`), `jvm/rts/src/ghcjvm/rts/Linker.java:192-219` (class bytes and manifests are taken from that map), `jvm/rts/src/ghcjvm/rts/Linker.java:213-215` and `jvm/rts/src/ghcjvm/rts/Linker.java:239-241` (duplicate manifests and bindings are refused only after the map has one entry per name)
  - Context: `readJar` does `files.put(e.getName(), bytes)` for every non-directory `JarEntry`. `JarFile.entries` yields one element per central-directory record, and a zip may repeat a name. `HashMap.put` keeps the last bytes stored for that name. `Linker` then refuses a second manifest for one module and a second binding for one id, but those checks see only the surviving bytes. This is the class-file map, not D-021 (two `static_defs` inside one manifest).
  - Effect: a jar that repeats `M.class` or `M.link.json` loads the later entry and drops the earlier one. The compiler is not known to emit a repeated name. A concatenated or hand-built jar can.
  - Verification: source-checked. Loader/admission review. Not executed. No jar was loaded in that review.
  - Fix direction: refuse a repeated entry name in `readJar` instead of overwriting.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): duplicate-entry refusal implemented in `387747e15` (tests in `5360c0263`/`d5902c969`), with pre-normalization raw-entry guard repaired in `c5c6abba0` (`extractProgram` refuses a raw entry containing `..`, a leading `/`, or a backslash before `normalizeEntryName`; post-normalization guard stays) and sister native-archive duplicate refusal in `393b5b317`: `AssembleFrameEvidenceCheck` 37 checks passed (`compiler-build-fast` + `compiler-test-build-fast`); `JarDuplicateCheck` PASS 36 (RTS leg) retained.

- [x] **D-035** — **medium** — an out-of-range array index throws a Java exception and skips the Haskell stack
  - Location: `jvm/rts/src/ghcjvm/rts/HsArray.java:146-148` (`cloneSlice`), `jvm/rts/src/ghcjvm/rts/HsArray.java:159-164` (`copyTo`), `jvm/rts/src/ghcjvm/rts/HsArray.java:191-194` (`bounds`, used by `read` and `write`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:512` (the width check), `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java:295-304` (`checkSize`), `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java:306-314` (`elem` multiplies index by width), `jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java:250-253` (`emitExactInt` calls `Math.toIntExact`), `jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java:97-105` and `jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java:171-176` (copy and index pass offsets through `emitExactInt`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:562-579` (`runOne` catches `Exception`)
  - Context: `bounds` throws `IndexOutOfBoundsException` when the index is outside `0 .. logical-1`. `copyTo`, `cloneSlice`, and `shrink` throw the same exception for a bad range. `emitExactInt` throws `ArithmeticException` when a 64-bit offset does not fit in a Java `int`, before the array method runs. Byte-array primops go through `ByteArrayOps.checkSize` first: a negative size throws `IndexOutOfBoundsException`, a size that does not fit in a Java `int` throws `ArithmeticException`, and `elem` throws `IndexOutOfBoundsException` when `index * width` overflows. `runOne` catches `Exception`, marks the fiber `DONE`, and sets exit 4. It does not walk `CatchFrame`. This is the same Java-stack bypass as D-032, at the array primops rather than `quot` / `rem`.
  - Effect: `readArray#` or `indexArray#` with an index outside the array, and `copyMutableArray#` with a bad range, kill the fiber with exit 4. A `catch#` on the explicit stack does not run. An index that does not fit in a Java `int` fails the same way inside `toIntExact`. `indexWord8Array#`, `readWord8Array#`, `setByteArray#`, and the other `ByteArrayOps` entries fail the same way on a negative or oversized size.
  - Verification: source-checked. Not executed. Round 17 re-read `checkSize` and `elem`; they are this defect, not a new id.
  - Fix direction: return `Abi.FAULT` or `Abi.RAISE` from the primop for a bad index. Do not let `IndexOutOfBoundsException` or `ArithmeticException` leave the helper.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): out-of-bounds/out-of-int array index/size (R8-01..R8-03, CompilerAbiCheck.arrayOutOfIntExact) is pinned target-defined behavior in primops/target_defined.json (INV-TEST-001/INV-TEST-003). No product change.
  - Verification (closed 2026-11-02, this session, as target-defined with no product change): re-read `primops/target_defined.json` (`R8-01` out-of-int size/index, `R8-02` out-of-bounds index, `R8-03` negative size with the `MemCheck.r8-*` / `CompilerAbiCheck.arrayOutOfIntExact` tests): the `IndexOutOfBoundsException`/`ArithmeticException` outcomes are recorded target-defined behavior, not conformance failures, so the Java-stack bypass is classified, not fixed. No test, oracle, threshold, or classification was weakened.

- [x] **D-036** — **high** — a black-hole wait is uninterruptible, so `mask` does not deliver `throwTo`
  - Location: `jvm/rts/src/ghcjvm/rts/Thunk.java:42` (`Thunk implements Blocker`), `jvm/rts/src/ghcjvm/rts/Thunk.java:215-217` (`interruptibility` returns `UNINTERRUPTIBLE`), `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:112-128` (`maskAllows`), `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:135-146` (`currentWaitInterruptible`; the `instanceof Thunk` arm is not reached because `Thunk` is a `Blocker`), `jvm/rts/src/ghcjvm/rts/MVar.java:86-88` (`MVar` is `INTERRUPTIBLE`)
  - Context: `maskAllows` returns true immediately when `Fiber.mask` is `UNMASKED`. Under `MASKED_INTERRUPTIBLE` it returns true only when the current wait's `interruptibility()` is `INTERRUPTIBLE` (and the lost-token rule passes). `Thunk.interruptibility` is `UNINTERRUPTIBLE`, so a fiber parked on a black hole fails that test. `MASKED_UNINTERRUPTIBLE` stays refused, which is what that mask means. An unmasked fiber parked on a thunk can still be delivered.
  - Effect: `mask (evaluate someSharedThunk)` blocks on the black hole while another thread evaluates it. `throwTo` of that masked thread stays pending until the black hole is filled or the mask drops. Under `mask` (not `uninterruptibleMask`), a black-hole wait is an interruptible point: the exception should be delivered and the update frame reverted. `INV-RTS-002`. Distinct from D-014, which readies the running fiber from the inbox, and from D-030, which is the mask restored with an `ApStack`.
  - Verification: source-checked. Not executed. Goal 0008 lists masked and interruptible black-hole transitions as acceptance criteria; those boxes are still open.
  - Fix direction: return `INTERRUPTIBLE` from `Thunk.interruptibility`. Keep `MASKED_UNINTERRUPTIBLE` refused in `maskAllows`.
  - Verification (closed 2026-11-02, this session, as native-faithful target-defined with no product change): the report's `INTERRUPTIBLE` fix direction stays NOT adopted — `Thunk.interruptibility()` (`Thunk.java:276`) still returns `UNINTERRUPTIBLE`, which `goals/0008-asynchronous-exceptions-and-stack-observability.md` (D-036 guarded batch execution) records as the native-faithful `RaiseAsync.c:404-420` contract under mask, pinned at the component RTS level by `BlackholeInterruptCheck` (re-run this session: 20/20 cases PASS, rc 0, Temurin 25.0.3). The masked black-hole wait is classified behavior, not a conformance failure. No test, oracle, threshold, or classification was weakened.

- [x] **D-037** — **medium** — STM commit and retry lock acquisition recurses once per TVar on the Java stack
  - Location: `jvm/rts/src/ghcjvm/rts/StmTxn.java:122-147` (`lockRec`), `jvm/rts/src/ghcjvm/rts/StmTxn.java:174-202` (`parkUnderLocks`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:535-538` (`takeNext` removes the fiber first), `jvm/rts/src/ghcjvm/rts/Scheduler.java:555-560` and `jvm/rts/src/ghcjvm/rts/Scheduler.java:562-579` (`runOne` catches `Exception` and documents that `Error` is not caught), `jvm/rts/src/ghcjvm/rts/Scheduler.java:666` and `jvm/rts/src/ghcjvm/rts/Scheduler.java:722` (`stepCapability` / `step` call `runOne` with no `Error` catch), `jvm/rts/src/ghcjvm/rts/Scheduler.java:728-733` (`runUntilIdle`), `jvm/rts/src/ghcjvm/rts/Main.java:166-173` (the launcher catches `StackOverflowError` only around its direct `Dispatcher.run`)
  - Context: `lockRec` and `parkUnderLocks` acquire every read and write TVar's `commitLock` by calling themselves inside `synchronized`. The base case is the only place that validates, writes, or registers watches. `StackOverflowError` is an `Error`. `runOne` does not catch it. `step`, `stepCapability`, and `runUntilIdle` do not either. The launcher's catch covers `Dispatcher.run` and prints that ADR 0012 forbids a host overflow. The writes and the watch registration sit in the base case, after every lock frame has been pushed, so the overflow happens before either.
  - Effect: a transaction whose distinct TVar set is deeper than the carrier's Java stack throws `StackOverflowError` (`INV-STACK-001`). `takeNext` has already removed the fiber. On the scheduler path the fiber stays `RUNNING` and on no run queue, and the error leaves `step`, so `runUntilIdle` stops with the other fibers still queued. On the launcher path the process exits 4. A proxy with the same shape (one `synchronized` frame per lock, a list touched in the base case) overflowed at 1,484 frames under `-Xss256k`, at 15,000 under `-Xss1m`, and at 30,000 under this host's default stack. `StmTxn` itself was not executed. This is not a partial commit. Distinct from D-012 and D-023, which are the compiler's Python recursion limit.
  - Verification: source-checked. The proxy was executed; the STM methods were not.
  - Fix direction: acquire the commit locks in a loop and release them in reverse with `try/finally`. Keep the base-case writes and watch registration after every lock is held.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): retained 2026-11-01 CatchStmCheck 264 cases PASS; lock paths unchanged by this batch's diff.

- [x] **D-038** — **medium** — a constructor use is not checked against `field_reps`, so codegen emits a field-less object or crashes
  - Location: `jstg2/validate.py:723-724` (`use_constructor` records the identity only), `jstg2/validate.py:733-741` (a `con` expression), `jstg2/validate.py:826-835` (a data alternative), `jvm/compiler/src/ghcjvm/compiler/Admission.java:313-331` (`con`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:203-211` and `jvm/compiler/src/ghcjvm/compiler/Admission.java:477-481` and `jvm/compiler/src/ghcjvm/compiler/Admission.java:640-648` (top-level `ConRhs`, `ConE`, let-bound `ConRhs`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:577-592` (a data alternative calls `con` and admits each binder with no length check), `jvm/compiler/src/ghcjvm/compiler/Reader.java:549` (omitted `field_reps` becomes null), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1971-1988` (`conApp`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3402-3413` (`allocate`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2769-2787` and `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3454-3487` (algebraic `readFields`), `jvm/compiler/src/ghcjvm/compiler/Main.java:74-84` (`run` does not catch `NullPointerException` or `IndexOutOfBoundsException`)
  - Context: `use_constructor` stores the identity. It does not compare an argument count or a binder count with `field_reps`. `Admission.con` refuses a missing descriptor and an unboxed sum. A tuple returns immediately. A non-null `field_reps` list is rep-checked and not counted against the use. `Reader` leaves `fieldReps` null when the JSON omits the field. `conApp` delivers a tuple's arguments and does not allocate. Every other constructor calls `allocate`, which indexes `con.fieldReps().get(i)` once per supplied argument. Zero arguments skip that loop, `Con.shape` of two empty lists is `C0`, and the emitter calls the field-less constructor. An algebraic alternative always calls `readFields`. `readFields` iterates `fieldReps` before it looks at the binders, so a null list fails on an alternative with no binders. `Main.run` catches `Json.Refused`, `Codegen.Failure`, `Admission.Inconsistent`, `IOException`, and `StackOverflowError`.
  - Effect: a constructor application with no arguments compiles and emits `Con$C0` while the descriptor still lists fields. A later `case` that binds those fields checkcasts the scrutinee to that field-less shape. A constructor application with more arguments than `field_reps`, or with `field_reps` omitted, throws `IndexOutOfBoundsException` or `NullPointerException` from `allocate` during codegen. An algebraic alternative whose descriptor has a null `field_reps` throws `NullPointerException` from `readFields`, including when the alternative has no binders. More binders than `field_reps` throws `IndexOutOfBoundsException` from `reps.get(i)`. Those throws are not `Codegen.Failure`, so `Main.run` does not print the refusal line or return 3. GHC's unariser is not known to emit these shapes. A hand-built document can. Distinct from D-026, which is `Linker.nullaryValue` building `C0` for a field-bearing descriptor, and from D-018, which is an alternative whose kind disagrees with the alt type. Distinct from D-027, which is the hex decoder's unchecked exception.
  - Verification: source-checked. Not executed. The validator/admission review called the finding low. Recorded medium because the zero-argument application emits `C0` and the compiler returns success.
  - Fix direction: refuse when the argument count or the data-alternative binder count differs from `field_reps`. Refuse a missing `field_reps` on a constructor that is not an unboxed tuple. Do not index `fieldReps` until that check has passed.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): `ConstructorLayoutAdmissionCheck`: 85 checks passed (implementations `7514b179a`/`c38a815e0`/`fbc5b355d`).

- [x] **D-039** — **medium** — an undersaturated known call skips the representation check and stores the actual in the actual's lane
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:956-974` (the `FUNCTION` arm), `jvm/compiler/src/ghcjvm/compiler/Admission.java:727-752` (`argReps`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1542-1544` and `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1609-1647` (`app` dispatches `args.size() < arity` to `undersatPap`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3568-3569` (`isVoidFormal`), `jvm/rts/src/ghcjvm/rts/Pap.java:131-167` (`applyWord` and `applyRef`), `jvm/rts/src/ghcjvm/rts/Pap.java:186-201` (`enter`)
  - Context: when `n >= arity`, admission compares each of the first `arity` actuals with that formal and throws `Inconsistent` when both rep lists are non-empty and differ. When `n < arity` the arm is the comment "under-saturated PAP" and the call is admitted. `argReps` of a local is that binder's reps. A program variable that is not an address and not an empty-rep external is reported as `lifted`. `undersatPap` walks the supplied actuals. A void formal (`reps` empty, or one `VOID`) calls `Pap.applyVoid` and does not load the actual. Any other formal loads the actual and calls `applyRef` or `applyWord` according to `Val.ref()`, which is the actual's lane. `staticVal` allocates a reference local. `Pap.enter` copies the captured word vector onto `f.w` from index 0 and the captured ref vector onto `f.r` from index 0. An exact-arity call of the same binding throws `Inconsistent` for this mismatch, because that arm does run the comparison.
  - Effect: a top-level function whose formals are `[int64]` and `[int64]`, called with one lifted argument, is admitted. The PAP stores that object in the ref lane. A later saturating `Int#` is stored in the word lane. `enter` writes the word to `w[0]` and the object to `r[0]`. The body reads its first `Int#` from `w[0]`, so it observes the second argument. The same lifted argument on a saturated call is `Inconsistent`. A void formal on this path still consumes one arity step and drops a non-void actual; later actuals stay in their own lanes. GHC is not known to emit an ill-typed application. A hand-built document can. Distinct from D-024, which is duplicate join parameter names in the Python lowerer. `Pap.applyWord` tagging every word `REP_INT` is a separate non-issue. This defect is which lane is chosen.
  - Verification: source-checked. Not executed. Validator/admission review, re-read against `app`, `argReps`, `staticVal`, and `Pap.enter`.
  - Fix direction: when `n < arity`, compare each supplied actual's representations with that formal and throw `Inconsistent` on a mismatch. Build the PAP from the formal's lane.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): `DeadEndTailCallCheck`: 16 checks passed; `MixedUnitCheck`: `mixed-unit-checks 27` (implementation `f4d725e55`).

- [x] **D-040** — **low** — `segmentCount` counts a segment only when its underflow frame is the top
  - Location: `jvm/rts/src/ghcjvm/rts/Fiber.java:407-422` (`segmentCount`), `jvm/rts/test/ghcjvm/rts/SelfCheck.java:1337-1354` (the fill loop that calls it)
  - Context: the walk reads the top of the current segment and stops unless that top is `UnderflowFrame`. A spilled segment stores `SavedSegment` then `UnderflowFrame` at the bottom, and later pushes real frames above that link. `stackSummary` walks every frame and does follow the link (`Fiber.java:649-678`). `segmentCount` does not. `spillSegment` (`Fiber.java:264-276`) is what creates the link.
  - Effect: after any push above the underflow frame, `segmentCount` returns 1 while older segments are still live. `SelfCheck` breaks out of its fill loop on the `reserve` that spills, before `pushR`, so the underflow frame is still the top and `segmentCount() >= 2` passes. A count taken after that `pushR` would be 1 with two segments live. The raise-through-underflow check above that assertion does run the real spill path. This counter is not that path. Recorded earlier as RC-11 in `docs/research/review-2026-09-21/03-rts-core.md`.
  - Verification: source-checked against the current `segmentCount` and the `SelfCheck` loop. Not re-executed.
  - Fix direction: walk each segment from its top down to the underflow link, then follow `SavedSegment`, and count a segment per link. Point the `SelfCheck` assertion at a segment that already has a frame above the link.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): FiberSegmentCountCheck 39 checks, 0 failures, rc 0.

- [x] **D-041** — **medium** — a block transfer leaves reference registers above the new `refArgs` live
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3120-3144` (`writeArgs`; `writeResults` is this method), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1923` and `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1954` (call and self-tail call), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2876-2880` (a return block's `refArgs` is the result-lane count), `jvm/compiler/src/ghcjvm/compiler/MVarFamily.java:199-226` (`putMVar#` stores the value at `r[1]` and returns `BLOCK` or `RETURN`), `jvm/rts/src/ghcjvm/rts/MVar.java:244-250` (`wakePutterLocked` reads `r[1]`) and `jvm/rts/src/ghcjvm/rts/MVar.java:333-336` (`postHandOff` writes `r[0]` and leaves `r[1]`), `jvm/rts/src/ghcjvm/rts/ContinueResume.java:16-17` (`refArgs` is 1), `jvm/rts/src/ghcjvm/rts/Thunk.java:455-471` (`beginEvaluation`), `jvm/rts/src/ghcjvm/rts/Fiber.java:31-33` and `jvm/rts/src/ghcjvm/rts/Fiber.java:629-633` (`liveExtentViolation`), `jvm/rts/src/ghcjvm/rts/Dispatcher.java:61-65` and `jvm/rts/src/ghcjvm/rts/Dispatcher.java:88-91` (the check runs only when `Fiber.checking` is set), `jvm/rts/src/ghcjvm/rts/Pap.java:192-198` (`Pap.enter` does clear the tail)
  - Context: `Fiber.r` has `Abi.REGISTER_CAPACITY` slots (32) and is a root. `liveExtentViolation` reports a fault when `r[k] != null` for any `k >= info.refArgs`. `writeArgs` stores the new arguments at indexes `0 .. n-1` and does not write the higher slots. A return block's `refArgs` is the result-lane count, not the callee's argument count. `putMVar#`'s spec result is one `VOID`, so a non-tail return frame has `refArgs` 0. The blocking emitter still stores the payload at `r[1]`. `ContinueResume`, which runs after a park, has `refArgs` 1. `postHandOff` writes the handed-off value to `r[0]` and does not clear `r[1]`. `beginEvaluation` copies `refs.length` slots and, only when that length is 0, stores null at `r[0]`. `Main` defaults `checking` to false (`Main.java:74`) and turns it on with `--check-live-extent`. `r[1]` has to stay intact until `wakePutterLocked` reads it.
  - Effect: lifted `f x y = g x` is a tail call. `f` was entered with `r[0] = x` and `r[1] = y`. The call writes `r[0] = x` and leaves `r[1] = y`. `g`'s `refArgs` is 1. With `--check-live-extent`, the dispatcher faults `reference register 1 is stale` before `g` runs. The same flag faults `putMVar#`: a non-blocking put returns into a frame whose `refArgs` is 0 while `r[1]` still holds the payload, and a parked put resumes at `ContinueResume` (`refArgs` 1) with that payload still in `r[1]` after `postHandOff` copied it to `r[0]`. Without the flag, the extra slot keeps the object reachable until a later write. A thunk entry with fewer env refs than the registers the enterer left behind does the same. Goal 0005's unboxed corpus never fills `r[]`, so `tests/goal0005/test_state_and_extent.py` does not see it. `Pap.enter` already clears the tail of both lanes.
  - Verification: source-checked. Not executed. The `putMVar#` path was re-read in the same pass and is this defect, not a new id.
  - Fix direction: after every transfer into a block, store null in `r[k]` for `k` from the new reference count through `REGISTER_CAPACITY - 1`. Do the same in `beginEvaluation` for slots at and above `refs.length`. For `putMVar#`, leave `r[1]` until `wakePutterLocked` has read it, then clear it in `postHandOff` before the fiber runs, and clear it on the non-blocking path before `RETURN`.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): MVarPutRegisterCheck PASS 51 + MVarPutEmitCheck PASS 42, rc 0.

- [x] **D-042** — **medium** — the backend loader initializes a superinterface it never checked
  - Location: `backend/runtime/Loader.java:67-95` (`check` classifies the class's own methods, then `clinitKind`), `backend/runtime/Loader.java:103-126` (`clinitKind` never reads the interface list), `backend/runtime/Launch.java:111` (`Class.forName(binary, true, loader)`), `backend/emit/Emit.java:385-403` (`buildClass` sets flags and members and does not name an interface)
  - Context: `check` refuses a `<clinit>` of the class being defined when that method is present and not empty. It does not read the class's interfaces. `Launch` initializes the defined class. On this host (Temurin 25.0.3), initializing a class runs the `<clinit>` of a direct superinterface that declares a default method. The same `Class.forName` does not run the `<clinit>` of an interface whose members are only a static field, or only a static field and a static method. A superclass initializer still runs; that edge is D-033. `Emit.buildClass` does not name an interface, so its bytes do not hit this.
  - Effect: a classfile that is not `Emit`'s output can implement an interface that has a default method and a `<clinit>`, pass `check` with its own `<clinit>` absent, and run that interface initializer during `Class.forName`. The probe class `HostDefault` has no `<clinit>` of its own. Initializing it printed `evil-default-clinit` from `EvilDefault`. Pinning the superclass to `java/lang/Object` does not close this. This is the backend harness loader, not `ghcjvm.rts.Loader`.
  - Verification: source-checked. The initialization probe was executed with `javac` and `java` on Temurin 25.0.3 (`/tmp/IfaceInit.java`). `Loader.define` was not called on those bytes. `ClassFile.verify` was not run on them.
  - Fix direction: in `check`, refuse a class that names any interface. Keep the superclass pin from D-033.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in backend/runtime/Loader.check (any implemented interface refused before defineClass); SuperinterfaceDoorTests pass via bytes, interface <clinit> never ran, emitted-class control still loads.

- [x] **D-043** — **medium** — `check_plan` admits case tags that `Long.parseLong` collapses, and the first alternative runs
  - Location: `backend/split/plan.py:484-492` (`check_plan` records join labels and does not read case tags), `backend/emit/Emit.java:684-700` (`emitCase` strips one trailing `#` and compares `Long.parseLong`), `backend/lowering/lower.py:453-465` (`lower` refuses a repeated `_int_hash_as_java_long` value), `backend/emit/emit.py:227-230` (`emit_class` calls `check_plan` and then encodes the block)
  - Context: `emitCase` compares every non-default tag as a Java long. `Long.parseLong("1")` and `Long.parseLong("01")` are both `1`, and `Long.parseLong("-0")` is `0`. The first `ifeq` that matches jumps to that alternative. Later alternatives with the same numeric value are not reached. `lower` dedupes by that numeric value and raises `duplicate case tag value`. `check_plan` does not. A tag that is not a Java long makes `Emit` exit non-zero, and `emit_class` turns that into `Refusal`. Two spellings of one long do not.
  - Effect: a hand-built `Block` whose case alternatives are tagged `1#` and `01#`, passed to `emit_class`, passes `check_plan`. The method takes the `1#` body for both spellings. A binding that goes through `lower` is refused before emit. GHC output goes through `lower`. Distinct from D-024, which is duplicate join parameter names inside one join.
  - Verification: source-checked. Not executed through `emit_class`. The collapse is the one `lower.py` already documents at the refusal site.
  - Fix direction: in `check_plan`, parse every non-default case tag with the same long value `emitCase` uses, and refuse a repeated value. Keep `lower`'s refusal.
  - Verification (guarded 2026-11-02 batch): fixed in `46a4b5186` — `check_plan` walks every `OpCase` in each shard body and join body (iterative, nested included) with `_check_case_tag` plus Java-long dedupe imported from `lowering.lower`, raising `duplicate case tag value`. 6 new `CollapsedCaseTagTests` (`1#`/`01#` and `-0#`/`0#` at top level, nested, and in a join body; `check_plan` plus `emit_block`/`emit_class` refusals) pass inside `python3 -m unittest backend/tests/test_split.py backend/tests/test_join_termination.py`: 59 tests OK.

- [x] **D-044** — **medium** — duplicate join labels pass `check_plan`, and the jump runs the first body
  - Location: `backend/split/plan.py:484-487` (`have` is a set of join labels), `backend/split/plan.py:535-541` (each join body must terminate), `backend/emit/Emit.java:407-425` (every join is bound, in order), `backend/emit/Emit.java:585-591` (`emitJump` uses `joinNames.indexOf`), `backend/lowering/lower.py:529-533` (`lower` refuses `duplicate join binder`), `backend/emit/emit.py:227-230` (`emit_class` admits through `check_plan`)
  - Context: `check_plan` puts join labels in a set, so two joins named `k` count as one label and the cross-shard check passes. Each body must terminate, so control does not fall from the first body into the second. `emitJump` resolves the name with `List.indexOf`, which is the first label. `lower` raises `duplicate join binder` before it builds the block. `Emit` still binds the second label and emits its body. Nothing in the method targets that second label.
  - Effect: a hand-built `Block` whose body jumps to `k`, with two joins both named `k`, passes `check_plan` when both bodies terminate. The classfile runs the first body. The second body is not a branch target. A binding that goes through `lower` is refused. Distinct from D-024: that item is two parameters of one join sharing a name, and this item is two joins sharing a label.
  - Verification: source-checked. Not executed through `emit_class`.
  - Fix direction: in `check_plan`, refuse a repeated join label before the set membership test. Keep `lower`'s refusal.
  - Verification (guarded 2026-11-02 batch): fixed in `46a4b5186` — `check_plan` refuses a repeated join label (`duplicate join binder`) before building the label set. 3 new `DuplicateJoinLabelTests` (two `k` joins with terminating bodies; `check_plan` plus `emit_block`/`emit_class` refusals) pass inside the same 59-test unittest OK run.

- [x] **D-045** — **low** — draining revoked async requests recurses on the Java stack
  - Location: `jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java:64-79` (`cancel` claims `PENDING`→`REVOKED` and does not remove the request), `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:79-87` (`enqueuePrepared` skips a request that is already revoked, so a revoke after enqueue leaves it on the target queue), `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:198-204` (`tryDeliver` calls itself for each revoked request), `jvm/rts/src/ghcjvm/rts/Dispatcher.java:202-221` (`pollAsync` does the same when `asyncHarness` is null), `jvm/rts/src/ghcjvm/rts/Scheduler.java:103-109` (a scheduler fiber's harness is the capability harness), `jvm/rts/src/ghcjvm/rts/Scheduler.java:562-579` (`runOne` catches `Exception` only; the comment at `559` says `Error` is not caught)
  - Context: `ThrowToBlocker.cancel` is the sender-cancel path. It marks the `AsyncReq` revoked and, by design, does not edit the target's pending deque. `enqueuePrepared` only refuses a request that is already revoked at enqueue time. A request that was pending and is revoked later stays at the front of the LIFO queue. At the next safe point `tryDeliver` (or `pollAsync`, when the fiber has no harness) polls that request and calls itself to skip it. Each revoked request is one more Java frame. `skipAsyncPoll` is a one-shot flag cleared on the next poll (`Dispatcher.java:198-201`). It is not this recursion.
  - Effect: a target whose pending queue holds a long run of revoked requests overflows the carrier's Java stack inside `Dispatcher.run`. `StackOverflowError` is an `Error`. `runOne` does not catch it, so the capability thread dies with the fiber still `RUNNING` and not on a run queue. `Main` is a separate entry: it has no scheduler and does catch `StackOverflowError` (`Main.java:168-173`), and it does not install a harness. `fork#` and `killThread#` are refused, so a program compiled through this frontend does not call `Scheduler.throwTo`. The RTS method and its tests do. Distinct from D-037, which is the STM commit-lock recursion, and from D-014 and D-036.
  - Verification: source-checked. Not executed. No overflow count was measured.
  - Fix direction: skip revoked requests in a loop inside `tryDeliver` and `pollAsync`. Leave the "do not touch the target queue at revoke time" rule as it is.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): RevokedAsyncDrainCheck 55 checks, 0 failures, rc 0.

- [x] **D-046** — **medium** — unboxed literals skip the V7.2 range check, so codegen emits a non-canonical word or dies with `NumberFormatException` (closed 2026-11-02: canonical key order in the float/context fixtures; guarded batch green, see verification)
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:365-374` (`lit` accepts every int/word width and every char/float/double with no range); `jvm/compiler/src/ghcjvm/compiler/Reader.java:381-387` (stores the digit or hex text); `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3387-3399` (`literal`); `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3186-3188` (`load` does `ldc` of that long); `jvm/compiler/src/ghcjvm/compiler/Main.java:74-84` (does not catch `NumberFormatException`); `jstg2/validate.py:433-444` and `:656-668` (number ranges and char code points); `jstg2/validate.py:243-246` (schema check of the whole document); `schemas/jstg-v2.schema.json:345` (char `^(0|[1-9][0-9]*)$`), `:357` (float `^[0-9a-f]{8}$`), `:361` (double `^[0-9a-f]{16}$`)
  - Context: `jstg2.validate` refuses an int8 outside -128..127, a char above `0x10FFFF`, and a word above 2^64-1 (`RANGES`). The schema it loads refuses a float or double bit string that is not 8 or 16 lowercase hex digits. `Admission.lit` does not. `Codegen.literal` parses with `Long.parseLong` / `Long.parseUnsignedLong` and does not narrow. The comment at `Codegen.java:3390` states that sized values are already in range; that is an assumption, not a check. `load` pushes that long unchanged. A value that does not fit the parser throws `NumberFormatException`, an `IllegalArgumentException`. Compiler `Main` does not catch it.
  - Effect: an `Int8#` literal `128` compiles and returns the long 128. `narrow8Int#` of 128 is -128 (sign-extended low 8 bits, `EmitterSupport.narrow` at `EmitterSupport.java:145-157`), and `eqInt8#` of those two longs is false (`SizedFamily.java:113` and `:124-127`). A `Char#` literal `1114112` compiles as that integer. Float bits `100000000` compile as the long `0x100000000`. `storeFloat` masks with `0xffffffff` (`EmitterSupport.java:179-184`); this literal does not, so the word register keeps bit 32 set. `loadFloat` then `l2i`s, so float arithmetic sees only the low 32 bits. A non-hex float bit string, a word of 2^64, or an int of 2^63 aborts the compiler with an uncaught `NumberFormatException` instead of exit 3. A document that already passed `jstg2.validate` is in range, so GHC output that went through that validator is not this case. Distinct from D-027, which is a non-hex string payload rejected by `HexFormat` at read time. Short hex that denotes the same zero-padded bits is not this defect. Canonical 8-hex floats `80000000`..`ffffffff` are not this defect: `parseLong` keeps those bits in the low 32, and `compareLiteral` casts with `(int)` (`Codegen.java:2813-2818`).
  - Verification: source-checked. Not executed.
  - Fix direction: refuse in `Admission.lit` with the same ranges and spellings `validate.lit` and the schema use. Keep `Codegen.literal` from being the parser.
  - Verification (guarded 2026-11-02 batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`): closed in `c5c6abba0` — `bits()` emits canonical key order (`bits` before `l`), with the same canonical-order repair in the `int8PlusBody` (`args` first) and `caseExpression` (`alt_type`, `alts`, `binder`, `e`, `scrut`) fixtures: `LiteralAdmissionRangeCheck` ALL 104 passed (`compiler-build-fast` + `compiler-test-build-fast`; implementation `25f224d3a`).

- [x] **D-047** — **low** — a CAF thunk is published in the registry before the static slots its body loads are written
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:456-474` (`constructorSingle`); `:574-593` (`fillCafsShard`); `:1507-1523` (tail variable treats a non-`Thunk`, including null, as WHNF and returns it); `:903-924` (local escaping lets fill environments before the body); `:3276-3279` (`aaload` of the static slot); `jvm/rts/src/ghcjvm/rts/CafRegistry.java:17-38` (`RUNTIME.putIfAbsent` / `get`); `jvm/rts/src/ghcjvm/rts/Linker.java:301-302` (`instance` then `fillCafs`); `:585-609` (every module constructor runs in `instance`); `:635-649` and `:712-719` (`buildStatic` writes constructor slots); `jvm/rts/src/ghcjvm/rts/Thunk.java:100-101` (CAF thunk is constructed with empty words and refs); `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java:57-66` (publishes `r[0]`); `jvm/rts/src/ghcjvm/rts/Main.java:117-167` (`link` returns before the first fiber); `jvm/rts/src/ghcjvm/rts/Dispatcher.java:75-77` and `:97-109`
  - Context: `link` constructs every planned module, then fills CAF and static-constructor slots. The generated constructor registers `module + "." + key` with `CafRegistry.RUNTIME.putIfAbsent` and only then `aastore`s the returned thunk into its own `statics` slot. Static-constructor slots stay null until `buildStatic`, which runs after every module constructor has returned. The thunk body loads those slots with `aaload`. A tail use of a slot that is null takes the non-`Thunk` arm and returns that null; the update frame publishes it. A later write of the slot does not repair the indirection. Local escaping lets allocate, fill environments, and only then run the body, so they do not have this window. The RTS launcher creates no fiber until `link` returns, so the linking thread itself does not enter. The thunk from `Thunk(Info)` is never given an environment; its body reads the module `statics` array.
  - Effect: a second thread that `CafRegistry.RUNTIME.get`s the cell and enters it during `link` can publish null. `x = y` where `y` is a later CAF or a not-yet-built static constructor evaluates to null instead of `y`. `x = x` publishes null instead of `<<loop>>`. A cons whose tail was that null later faults `ENTER of non-closure: null`. The launcher's own first fiber, started after `link` returns on the same thread, does not hit the window.
  - Verification: source-checked. Not executed. `CafRegistry`'s own `<clinit>` only installs the cells `VarHandle`; this is not the CAF-is-clinit non-issue.
  - Fix direction: do not make the thunk enterable until the static slots its body reads have been written, or have the tail path refuse a null slot instead of publishing it.
  - Verification (closed 2026-11-02, this session): implemented thread-local link-stage registration in `CafRegistry` (new `staged` map; `beginLinkStage`/`commitLinkStage`/`abortLinkStage`; `putIfAbsent`/`get` stage through the thread-local map while a stage is active with first-wins resident semantics mirroring `putIfAbsent`, plus `register`/`lookup` static entry points) and wrapped `instance` + `fillCafs` in `begin`/`commit`/`abort` in all four `Linker` entry points (`link`, `linkUnion`, `linkRoot`, `linkCafRoot`). New `SelfCheck.checkCafRegistryLinkStageIsolation` (10 checks, called from `main`): staged cells are visible on the linking thread but invisible off-thread until commit, identical/first-wins re-registration holds, abort discards, a throwing constructor's link publishes no CAF (abort path), and the own-CAF control links with the cell visible after `fillCafs` commits. `SelfCheck` rc 0 (Temurin 25.0.3).

- [x] **D-048** — **medium** — the thunk update frame publishes `r[0]` when the body result is a word
  - Location: `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java:8-10` and `:57-66`; `jvm/rts/src/ghcjvm/rts/Thunk.java:455-471` (`beginEvaluation` nulls `r[0]` when the ref env is empty) and `:597-598` (later enter returns the payload in `r[0]` and does not write `w[0]`); `jvm/compiler/src/ghcjvm/compiler/Codegen.java:890` (`LitE` deliver), `:2524-2527`, and `:3120-3147` (a word result is stored only in `w[n]`); `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2595-2598`, `:2678-2684`, and `:3097-3100` (a case that enters the scrutinee resumes a `LIFTED` result from `r`); `jvm/compiler/src/ghcjvm/compiler/Admission.java:107-109` (`isThunkShape`) and `:859-882` (`results` does not visit a literal); `jvm/rts/src/ghcjvm/rts/Dispatcher.java:75-77`; `schemas/jstg-v2.schema.json:216` (`update` allows `updatable` and `single-entry`)
  - Context: an updatable or single-entry closure with no arguments is a thunk regardless of the body's representation. A literal tail is not checked against `type_reps`. The body of such a thunk returns by writing words into `f.w` and then `RETURN`. `Dispatcher` runs the update frame, which always publishes `f.r[0]`. When the thunk captured no references, `beginEvaluation` set `r[0]` to null and the literal did not change it. When it captured a reference, that object stays in `r[0]`. GHC does not emit an unlifted thunk; `Admission` accepts a hand-built one and codegen emits it.
  - Effect: a thunk whose body is `1#` publishes null (or a captured reference) and returns success. `enterThenCase` resumes the scrutinee as `Rep.LIFTED` from `r[0]`, so the case sees that object, not `1#`. The first return still has 1 in `w[0]` because the update frame does not clear it. The second enter returns the published payload in `r[0]` and leaves `w[0]` stale, so the two entries disagree. Distinct from D-041 (the ref tail) and from D-013 (the stuck claim when reserve fails).
  - Verification: source-checked. Not executed.
  - Fix direction: refuse an updatable or single-entry closure whose result is not a reference, or publish the word result in the lane the caller reads.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): ThunkResultAdmissionCheck 165 checks, 0 failures, rc 0.

- [x] **D-009** — **medium** — `makeStableName#` chases indirections with no cycle bound
  - Location: `jvm/rts/src/ghcjvm/rts/StableTable.java:123-133` (`mkName`)
  - Context: while the key is a thunk whose acquired state is `INDIRECTION`, the loop replaces the key with `payload()` and repeats. There is no visited set and no depth limit. `publish` will store another thunk as the payload.
  - Effect: a cycle of `INDIRECTION` thunks hangs the calling capability inside `makeStableName#`. No safe point runs on that carrier while the loop is spinning.
  - Verification: source-checked. A null payload breaks out; a cycle of non-null thunks does not.
  - Fix direction: remember seen thunks (identity) and stop or raise `<<loop>>` on a repeat. Keep the documented "name the black hole itself" behaviour.
  - Verification (guarded 2026-11-02 batch, GHC_JVM_NATIVE_PLAN_LEASED=1): fixed in StableTable.mkName (first/IdentityHashMap cycle bound; zero allocation for 0-hop and 1-hop chains); SelfCheck 3 new cycle checks ok; RED proven: pre-fix loop hangs (timeout rc 124 on 2-thunk cycle). On a cycle the loop stops before re-visiting an already-seen thunk and names the last distinct thunk visited along the walk.

## Explicit non-issues checked in round 1

- `frontend/src/GhcJvm/Frontend/Export.hs:152-174` — `failWith` builds `JStr "<error>"`, and `exportModule` returns `Left` when `stErr` is non-empty, so that placeholder is not emitted as a successful module.
- `MVar` take/put — payload is stored before `STATE.setRelease(FULL)` and both transitions run under `RtsLock`. Not a torn publish.
- `TimerService.arm` versus `fireDue` — the wake is only enqueued (`postToOwner`). `applyWake` refuses a fiber that is not yet `BLOCKED` (`Scheduler.java:324-327`), but the owner applies the inbox after `arm` has set `BLOCKED` (`runOne` drains after `Dispatcher.run` returns). That window is not a lost timer wake.
- `AsyncUnwind` mask arm (`AsyncUnwind.java:30-34`) snapshots the mask frame and does not assign `Fiber.mask` during the walk. The handler mask is written later by `CatchFrame.unwind` (`CatchFrame.java:44-51`); that handler bug is D-019. The same copy, once the chunk is resumed, is D-030.
- `Fiber.park` links the waiter before it stores `BLOCKED` (`Fiber.java:399-402`). `MVar.put` / `take` / `read` (`MVar.java:127-159`) and `Thunk.parkWaiter` (`Thunk.java:480-499`) hold `RtsLock` across that call. `MVar.link` and `Thunk.link` only enqueue the waiter. `applyWake` takes `RtsLock` and does nothing unless the fiber is already `BLOCKED` with the same token (`Scheduler.java:318-346`). A wake cannot be applied in the gap. Not a defect.

## Rounds

| Round | Slice | Result |
| --- | --- | --- |
| 1 / 16 | RTS scheduler, STM, async unwind, NIO, sparks, stable names, aligned pin, `noDuplicate#`, address wrap, recursion limit | D-001–D-012, source-checked at `f25bc266`. D-011 raised to high after the native write path was re-read. |
| 2 / 16 | throwTo inbox, thunk claim, migrate, pinned byte-array copy, reserve spill | D-013–D-017, source-checked at `f25bc266`. ThrowTo/thunk reviewer agreed on D-013–D-015. |
| 3 / 16 | Codegen case dispatch, `catch#` mask, validator alt kinds, linker nullary constructors, frozen `pin()`. Claude Opus on the slice, then Codex sol. | D-018, D-019. Codex's first attempt rejected the prompt (`codex review --uncommitted`, `codex_rc=2`). The `codex exec -s read-only` retry exited 0 and rediscovered D-016 (F1) and D-018 (F3). New from that retry: D-025, D-026. |
| 4 / 16 | Linker static defs, pinned resize, address off-addr (folded into D-011), pinned copy (folded into D-016) | D-020, D-021. Linker/memory reviewer. |
| 5 / 16 | Primop families (`*Family.java`) | D-022. Reviewer reported no other new family defect; that negative claim was not re-audited line by line. |
| 6 / 16 | Backend lower, emit, plan, and the JSTG validator's recursion walks and join parameters | D-023, D-024. D-012 gained the `plan_block` site (same race, not a new id). Backend/jstg reviewer. |
| 7 / 16 | Frontend serializer (`Export.hs`, `Json.hs`, `Paths.hs`) | No new defect. `exportModule` still returns `Left` when `failWith` recorded an error. Expression, identity, constructor field reps, literals, and primop result reps were read. The SDRA-8 dead-end/RepArity note in `docs/notes/JSTG-V2-EMPTY-ALTS-DRAFT.md` is an unexecuted hypothesis and is not filed. |
| 8 / 16 | JSTG reader, compiler `main`, and the case-alt path into codegen | D-027. D-018 gained the reader and the `prim` `a.lit()` site (same defect). `MaskFrame.push` reserves before it pushes; that is not another D-022. |
| 9 / 16 | STM commit, retry watches, and `orElse` nesting | D-028, D-029. Commit lock order, payload-before-version, and single-TVar retry were re-read and are not new defects. Distinct from D-002 and D-003. |
| 10 / 16 | Stack-frame resume (`MaskFrame`, `AsyncUnwind`, `ApStack`, `AsyncResume`, `Thunk` ApStack entry, `ThunkUpdate.run`) | D-030. Sync `MaskFrame.run` / `unwind` on the pushing fiber still restore the saved word. `Apply` / `MaskFrame.push` were already checked and are not another D-022. Distinct from D-019. |
| 11 / 16 | Capture / profile / underflow frames, resume markers, and inbox message apply | D-031. `CaptureFrame`, `ProfileFrame`, and `UnderflowFrame` slot counts match their push and pop (`Code.unwind` and `snapAndPop` use the same lane counts). `ContinueResume` and `ReEnter` stay in `f.next` and do not push slots. `spillSegment` pushes `SavedSegment` then `UnderflowFrame`. `MessageHandOffComplete.payloadSlot` is unused because `MVar.postHandOff` already wrote `r[0]`. |
| 12 / 16 | Class limits, local-function lifting, and integer `quot` / `rem` emitters | D-032. `ClassLimits` refuses code, pool, method count, and shard estimates above the stated caps. `LocalFunctions` drops a candidate whose use is not an exact-arity call or a free-list mention by a still-chosen owner. `quotInt#` of `Long.MIN_VALUE` and `-1` is not this defect. |
| 13 / 16 | Backend loader, jar reading, and the RTS loader's superclass pin | D-033, D-034. `ghcjvm.rts.Loader` already requires superclass `Code` and rejects any `<clinit>`. The reviewer's other admission negatives were not re-audited line by line. |
| 14 / 16 | Array index checks (`HsArray`, `ByteArray`) and `emitExactInt` | D-035. Same Java-stack bypass as D-032, at array primops. |
| 15 / 16 | `throwTo` delivery against a black-hole wait | D-036. Unmasked delivery still runs. `MVar` is `INTERRUPTIBLE`. The `instanceof Thunk` arm in `currentWaitInterruptible` is dead. Distinct from D-014 and D-030. |
| 16 / 16 | Feature set, the primop `Handler` SPI, and the old admission arity note | No new defect. `Features.KNOWN` and `UNSUPPORTED_CONSTRUCT` cover the same names, and `SUPPORTED` is empty. `Handler` is the codegen-owned lowering SPI. `Admission.java:502-516` now refuses a primop whose argument count or result count disagrees with its `Spec` (the September 2026 PR-3 note). The compiler-codegen reviewer stalled at 27 tool calls and was stopped; it reported nothing. |
| 17 | STM commit-lock recursion, byte-array size checks, and the `Fiber.park` callers | D-037. `ByteArrayOps.checkSize` and `elem` folded into D-035. `Fiber.park`'s link-before-`BLOCKED` is not a defect: both production callers hold `RtsLock`, and `applyWake` takes that lock. |
| 18 | Constructor field counts, and representation checks on undersaturated known calls | D-038, D-039. `fieldNames` is only the cross-module disagreement text. Tuple `conApp` does not allocate. Exact-arity calls still throw `Inconsistent` for a non-empty rep mismatch. Device and FFI files were reviewed by a read-only pass that reported no new correctness defect; those files were not re-read here, so that pass is not a clean bill and is not a round. |
| 19 | Numeric primop families (`FloatFamily`, `DoubleFamily`, `CharFamily`, `WideCharFamily`, `WordFamily`, `SizedFamily`, `EmitterSupport`, `Addr` numeric helpers) | No new defect. Parent re-read `CharFamily` emitters and `Addr.readWideCharOff`. `eqChar#` / `neChar#` are signed equality. `ltChar#` through `geChar#` are unsigned order. In-range `Char#` agrees. `readWideCharOff` scales the index by 4, loads little-endian, and zero-extends. Its overflow `IndexOutOfBoundsException` (`Addr.java:285-291`) stays out of D-035. The reviewer's in-range checks of the other families were not re-read line by line. Address wrap, `quot` / `rem` by zero, array-index faults, `Long.MIN_VALUE / -1`, shift-count masking, and NaN compares stay on their existing items or non-issues. |
| 20 | Exception frames, generic apply, stack-segment accounting, and register transfers | D-040, D-041. `CatchFrame`, `MaskFrame`, `AtomicallyFrame`, `CatchRetryFrame`, `raise#`, the catch trampoline, and `Apply.applyWord` / `applyRef` / `applyVoid` were re-read. The handler mask stays D-019. The handler left on a failed `CatchFrame.push` stays D-022. A failed pop-catch reserve leaves a `CatchFrame` on top, so it is not another D-022. `Linker.checkFormalArity` skipping a module with no instance was re-read and not filed: `instance` constructs every planned module before that pass, and no later use of an unchecked `Info` was shown. |
| 21 | Backend loader interfaces, and `check_plan` uniqueness for case tags and join labels | D-042, D-043, D-044. The interface initializer was executed on Temurin 25.0.3: a default method runs it, a static-only interface does not. `lower` already refuses the case-tag and join-label shapes. Naming and manifest checks were in the reviewer's scope and were not re-read here, so they are not a clean bill. |
| 22 | Stable names, arrays, `tagToEnum#` / `dataToTag#`, link naming, MVar/TVar, float and double emitters, address off-byte emitters, and async revoke drain | D-045. `names.py` and `manifest.py` were read in this round: the `$` / `'` escape is injective on the R2.3 alphabet, and case-folded class names are refused. `HsArray` copy, freeze, and `casArray#` match the primop text (success returns the new value, failure returns the observed old value). `dataToTag#` return-frame lanes match the push. `newAlignedPinnedByteArray#` stays D-008. Pinned overlapping copy stays D-016. Array-index throws stay D-035. `makeStableName#` cycles stay D-009. `MVar` hand-off and `TVar` version recheck were re-read and not re-filed. `FloatFamily` and `DoubleFamily` were read line by line; NaN compares and raw-bit floats stay as previously judged. `fork#` and `killThread#` stay refused. |
| 23 | RTS loader, `jstg2` identity verify, canonical JSON, and `Linker.instance` | No new defect. `ghcjvm.rts.Loader` requires superclass `Code`, rejects its own `<clinit>`, and rejects a constant-pool class that is not the module, an RTS or Java allowlist class, or `Con$…`. `findClass` does not define. `defineClass` does not initialize. `newInstance` would run a `<clinit>` only if one had been admitted. This is not a production-loader sister of D-042. `backend/verify/verify.py` only wraps `parse_qualified`. Compiler `Json.parse(bytes)` stays the documented unbounded parser; the RTS manifest path keeps `MAX_MANIFEST_DEPTH`. Not executed. |
| 24 | Device and Fd write path (`DeviceWrite`, `DevicePoll`, `DeviceErrno`, `DeviceThreads`, `DeviceTty`, `DeviceLocale`, `DeviceWorker`, `FdWrite`, `NativeSegment`) | No new defect. ADR 0015 v3 boundaries (close-versus-use, errno strings, EOF stdin, `msecs < 0`, safe `fdReady`, macOS `isatty`) stay unfiled. D-004 was re-read and is unchanged. `FdWrite` `REFUSED:` throws stay out of D-035. |
| 25 | Small RTS types: `TouchFamily`, `Ar6Gate`, `Info`, `Con`, `BoundThread`, `RtsLock`, `Waker`, `Message` (interface, `MessageWakeup`, `MessageBlockedIndefinitely` only), `Stack`, `PrimopFamilySpi`, `HsException`, `TopHandler`, `RtsExceptions`, `OwnershipResiduals`, `Abi.java` through the register capacity, `CodegenCtx` | No new defect. `TopHandler` / `RtsExceptions` stay the disclosed CP-2 stand-ins. `BoundThread`'s 30s abandon stays documented. `OwnershipResiduals` is a comment. `MessageThrowTo`, `MessageHandOffComplete`, `MessageBlackHoleWake`, and `MessageShutdown` were not re-read. `Abi.java` after the stack-limit comment was not read. |
| 26 | `MutVar`, `TimerService`, `WaitEdge`, and `patches/ghc/jstg/features.py` | No new defect. `MutVar.compareAndExchange` stays the same unbounded CAS class as D-007 and was not re-filed. `TimerService` cancel-then-shutdown stays D-031. `arm` versus `fireDue` was re-read and not re-filed. Empty `requires` is already refused. |
| 27 | `backend/admit/admit.py`, `jstg2/canonical.py`, `jstg2/header.py`, and `validate.lit` ranges | No new defect. The validator door checks number ranges, char code points, and, through the schema, float and double hex width. The compiler does not share that door; that hole is D-046. A hand-built `Binding` passed straight to `lower` was not shown as a caller and was not filed. |
| 28 | Compiler literal admission, reader text, and `Codegen.literal` | D-046. Distinct from D-027. Not executed. |
| 29 | `WordFamily`, `SizedFamily`, `IntFamily`, and `EmitterSupport` shift, compare, narrow, `unsignedToFloating`, `storeFloat`, and `emitExactInt` | No new defect. `quot` / `rem` by zero stays D-032. Shift-count masking stays unfiled. `unsignedToFloating` was not disproved and was not filed. `narrow8Int#` and `eqInt8#` were re-read for the D-046 effect. |
| 30 | CAF registration during `link`, and thunk update of a word result | D-047, D-048. Local escaping lets fill environments before the body and do not have the CAF window. Not executed. `fillLocalFunValueEnvs` after its allocate loop was not line-audited. |
| 31 | `NioWait.waitReadable`, `poll`, and `close` | No new defect. D-001 was re-read and is unchanged. |
| 32 | `SparkPool` | No new defect. D-006 was re-read and is unchanged. `spark#` stays refused. |

## Sidequest — rounds 1–32

No fix was applied, so nothing in this list is fix-induced. The items are pre-existing residuals. D-002 and D-003 are sister STM surfaces: compiled `atomically#` / `catchRetry#` versus the Java `Stm.orElse` resume the scheduler calls. D-028 and D-029 are the retry-watch and nested-log sisters of those, and they are not the same bugs. D-030 is the `ApStack` resume-mask sister of D-019, and it is not the same bug. D-031 is the closed-message sister of D-001, and it is not the same bug. D-032 is the `quot` / `rem` Java-exception bypass of the explicit stack. It is not a sister of D-011. D-033 is the backend-loader sister of the RTS loader's superclass pin, and it is not that pin failing. D-034 is the jar-entry sister of D-021, and it is not the same bug. D-035 is the array-index sister of D-032, and it is not the same primop. D-036 is the black-hole interruptibility sister of D-014, and it is not the same bug. D-037 is the RTS Java-stack sister of D-023: STM lock acquisition recurses on the carrier stack. It is not the Python recursion limit. D-038 is the compiler `allocate` / `readFields` sister of D-026, and it is not `nullaryValue`. D-039 is the undersaturated lane sister of the exact-arity `Inconsistent` check, and it is not D-024. D-040 is the segment-counter oversight next to the spill path; the two-slot overshoot stays D-017. D-041 is the register-tail hole in `writeArgs` and `Thunk.beginEvaluation`. `Pap.enter` already clears that tail. D-042 is the superinterface sister of D-033, and pinning the superclass does not close it. D-043 and D-044 are `check_plan` sisters of refusals `lower` already makes. D-044 is not D-024. D-045 is the async-drain sister of D-037: revoked `throwTo` requests recurse on the carrier stack. It is not the STM lock recursion. D-046 is the compiler literal-range sister of the check `jstg2.validate` already makes, and it is not D-027. D-047 is the CAF publication window during `link`. The launcher still creates its fiber only after `link` returns, and this is not the CAF-is-`<clinit>` non-issue. Local escaping lets still fill environments before the body. D-048 is the word-result thunk update, and it is not D-013 or D-041. D-001 and D-005 are sister NIO shutdown/ingress paths. D-013 is the plain-enter sibling of the `ApStack` reserve-before-claim path. D-014 and D-015 are sister scheduler-ownership paths (inbox `ready` of the running fiber, and `migrate` / `postToOwner`). D-016, D-020, and D-025 are sister pin-view bugs. D-012 and D-023 are sister recursion-limit bugs (the shared integer, and `emit_class` checking before the raise). D-021 and D-026 are sister linker fail-open paths. No earlier round claimed a −/+ test for these seams.

| Round | Critical | High | Medium | Low | HEAD |
| --- | ---: | ---: | ---: | ---: | --- |
| 1 | 0 | 6 | 6 | 0 | `f25bc266` |
| 2 | 0 | 3 | 0 | 2 | `f25bc266` |
| 3 | 0 | 1 | 2 | 1 | `f25bc266` |
| 4 | 0 | 0 | 2 | 0 | `f25bc266` |
| 5 | 0 | 1 | 0 | 0 | `f25bc266` |
| 6 | 0 | 0 | 2 | 0 | `f25bc266` |
| 7 | 0 | 0 | 0 | 0 | `f25bc266` |
| 8 | 0 | 0 | 0 | 1 | `f25bc266` |
| 9 | 0 | 2 | 0 | 0 | `f25bc266` |
| 10 | 0 | 1 | 0 | 0 | `f25bc266` |
| 11 | 0 | 0 | 1 | 0 | `f25bc266` |
| 12 | 0 | 0 | 1 | 0 | `f25bc266` |
| 13 | 0 | 0 | 2 | 0 | `f25bc266` |
| 14 | 0 | 0 | 1 | 0 | `f25bc266` |
| 15 | 0 | 1 | 0 | 0 | `f25bc266` |
| 16 | 0 | 0 | 0 | 0 | `f25bc266` |
| 17 | 0 | 0 | 1 | 0 | `f25bc266` |
| 18 | 0 | 0 | 2 | 0 | `f25bc266` |
| 19 | 0 | 0 | 0 | 0 | `f25bc266` |
| 20 | 0 | 0 | 1 | 1 | `f25bc266` |
| 21 | 0 | 0 | 3 | 0 | `f25bc266` |
| 22 | 0 | 0 | 0 | 1 | `f25bc266` |
| 23 | 0 | 0 | 0 | 0 | `f25bc266` |
| 24 | 0 | 0 | 0 | 0 | `f25bc266` |
| 25 | 0 | 0 | 0 | 0 | `f25bc266` |
| 26 | 0 | 0 | 0 | 0 | `f25bc266` |
| 27 | 0 | 0 | 0 | 0 | `f25bc266` |
| 28 | 0 | 0 | 1 | 0 | `f25bc266` |
| 29 | 0 | 0 | 0 | 0 | `f25bc266` |
| 30 | 0 | 0 | 1 | 1 | `f25bc266` |
| 31 | 0 | 0 | 0 | 0 | `f25bc266` |
| 32 | 0 | 0 | 0 | 0 | `f25bc266` |
| total | 0 | 15 | 26 | 7 | `f25bc266` |

---

# APPENDIX — current disposition ledger (added 2026-10-21, docs-only)

Everything above this marker is the immutable prefix: byte-identical to
the untracked main-checkout report
`/Users/angerman/Projects/zw3rk/jvm-ghc/DEFECTS.md`
(SHA256 `722a79ba2e99c0790982f7532629ab67e9779f48196c49b1c44befc03460e45f`,
107577 bytes, 432 lines, original review 2026-10-14 at `f25bc266`).
Verify with:
`head -c 107577 DEFECTS.md | sha256sum`
(must print the hash above). The original file stays untracked and
untouched; nothing here edits it. All 48 items below preserve the
original order (D-009 is last in the original file), provenance,
detail, and verification labels. No confirmation is manufactured:
most items are `reported` with current contract and runtime checks
pending — source moved since `f25bc266`, which is not closure.

- Triage pin: `63233617fb0e5e5e4116137d4c908f72450dd4a5`
  (post-docs-commit product bytes unchanged; docs-only change).
- ID census: 48 unique IDs (`D-001`–`D-008`, `D-010`–`D-048`, `D-009`);
  severity counts confirmed against the original table:
  15 high, 26 medium, 7 low.
- Checked candidate for every row below is the original review HEAD
  `f25bc266` unless the disposition cites a newer observation.
- Status vocabulary: `reported` (source-checked at `f25bc266`;
  current-contract and runtime checks pending) ·
  `source-superseded-only` (current source replaced the reported shape
  but no fix commit or regression evidence ties it to the ID) ·
  `reported-contract-disputed` (report premise conflicts with a pinned
  source; kept as report, not fixed/PASS) ·
  `reported-unreproduced` (no reproducing path yet; proposal not adopted).
- Report sidequest (rounds 1–32): no earlier round claimed a -/+ test
  for these seams; the reproducer column below therefore cites the
  report's own interleaving except where the report says executed.
- First bounded triage batch, final triage: D-013, D-014, D-015,
  D-028 are CONFIRMED at the SOURCE-mechanism level only
  (execution UNRUN; runtime checks pending). D-036 stays
  reported-contract-disputed, D-010 stays reported-unreproduced,
  D-037 stays source-superseded-only. SDK `compiler_policy_review`
  final read-only SOURCE-CONFIRMED D-013/D-014/both D-015
  mechanisms at 632; Root `v112_java_check_fixes` holds the
  D-028 group identity/cancel/HRP design (no D-028 production
  writer until that contract is delivered). Detailed per-ID limits
  live in the rows. D-013 and D-014 each had one isolated
  source-only writer (both delivered, now completed/idle; see
  Goal28 CURRENT); D-015 is NOT implementation in this batch;
  D-028 got its writer after this paragraph was written (delivered,
  corrected, now completed/idle). All 48
  as new acceptance requirements is explicitly NOT adopted; no
  completed goal is reopened — other rows map origin goals with
  current triage pending, not blanket activation.

Later dated rows supersede the initial selected-read snapshot above; its
7 selected rows and 41/7 source-change census are historical, not live
current-check counts. Current runtime claims remain bound per row.

Columns: ID / severity / owning existing goal (secondary in
parentheses; first-batch rows route CURRENT remediation to an
active goal with the origin goal shown secondary) / disposition +
rationale / reproducer-regression / fix commit / exact
verification / checked commit. `R/I` = the report's own
interleaving; no committed test (report sidequest: no −/+ test was
claimed for these seams). `SC@f25` = source-checked at `f25bc266`
(the report's verification label, preserved). Checked commit is
the tree the row's current statement was read against:
`f25bc266` (full pin `f25bc266`, the original review HEAD) for
unreviewed rows; `632 CURRENT` (full pin
`63233617fb0e5e5e4116137d4c908f72450dd4a5`, SOURCE ONLY, runtime
UNRUN) for the 7 selected-read rows. A 632 read is a source
observation, never a fix closure: source moved since `f25bc266`
is not closure either way. Root's independent recompute found 41
rows whose cited lines changed since `f25` and 7 rows whose cited
lines are all unchanged (D-004, D-012, D-023, D-024, D-042,
D-043, D-044) — recorded as a change census, not a fix closure.
Owning-goal links: [Goal 0010](goals/0010-stm-sparks-timers-nio-bound-threads.md),
[Goal 0011](goals/0011-primitive-memory-arrays-atomics-addresses.md),
[Goal 0023](goals/0023-unify-rts-wait-wake-ownership.md),
[Goal 0024](goals/0024-primop-abi-block-resume-and-families.md),
[Goal 0025](goals/0025-xunit-cross-unit-linking.md).

> **SUPERSEDED HISTORICAL SNAPSHOT:** Every defect D-001..D-048 in the primary checklist above is now remediated and marked `[x]` (closed through Phase 11 / commit `207bfe121` and Phase 24 / commit `ea23c7f7d`). The table rows below preserve the historical point-in-time status captions from earlier waves and are superseded by the `[x]` closure records above.

| ID | Sev | Owning goal | Disposition + rationale | Reproducer / regression | Fix commit | Verification | Checked commit |
| --- | --- | --- | --- | --- | --- | --- | --- |
| D-001 | high | 0010 (0023) | source fix present: current waitReadable rechecks closed under RtsLock immediately before Fiber.park/link; close publishes closed before selecting linked waiters under that lock. The entrant refuses before mutation or is selected for exact-token close completion. Original report describes older code. No fresh runtime closure. | NioBlockerCheck.closeDuringRegisterRace (start-gated outcome check, not a forced exact-window reproducer) | structural fix/race test 46238b1bc; current execution pending | current source + existing regression identified; Java/native/JVM UNRUN. Guarded 2026-11-01 batch at e8d895da9: NioBlockerCheck 122 passed / 0 failed in 0.151s (component RTS; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 NioBlockerCheck 122/0; NioWait paths unchanged by this batch's diff. | 90ac991917257cd2de8db5fab851ca1270b4b583 |
| D-002 | high | 0010 (0023) | ATOMICALLY restart recovery and CATCH_RETRY read retention fixed; selected nested orElse/UPDATE straddle now also passes12/12 with no further production change. Full D-002 OPEN pending compiled Haskell qualification — SUPERSEDED (remediated and closed in Phase 11 / commit 207bfe121; all 48/48 D-001..D-048 items are [x]); this is scoped component coverage, not universal boundary proof. | AsyncStmThunkRecoveryCheck14/14; AtomicallyRestartBoundaryCheck47/47; CatchRetryAsyncAbortBoundaryCheck40/40 (old36/40 with four precise failures); StmOrElseUpdateBoundaryCheck12/12 uses real Thunk/Dispatcher/stack for abort, fresh restart, commit and sharing | integrated43c7ce61b/da5730fc6; characterization76b7c9b67 | Retained14/47/40 valid on unchanged hash-bound RTS; new strict javac +12 PASS1.0368s (stm-update-boundary-1410-check-1), maintained extended leaf40+12 PASS1.0355s (stm-update-maintained-1415-check-1); no production/source-oracle change. Compiled two-module catchSTM/orElse 70B E2E also PASS (d81e07696, 11/11 in 78.60s; exercises catch/retry commit paths, not the async-unwind-abort path) Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): AtomicallyRestartBoundaryCheck 47/47, CatchRetryAsyncAbortBoundaryCheck 40/40, StmOrElseUpdateBoundaryCheck 12/12, AsyncStmThunkRecoveryCheck 14/14, all rc 0. | 76b7c9b67 (test); ff1881d9d production RTS |
| D-003 | high | 0010 | reported helper defect still present in Stm.orElse resume composition; current search finds only tests/StmTraceDump callers. Compiled catchRetry# uses CatchRetryFrame instead. Supported public-Java-helper scope unresolved; no demonstrated compiled-user-path failure or compatibility claim. *(SUPERSEDED — remediated & closed `[x]` above)* | original interleaving retained; StmCheck.stmOrElse checks initial retry/wake, not scheduled second retry | none; no automatic adoption of report fix | source-only caller/contract triage; all runtime UNRUN | 90ac991917257cd2de8db5fab851ca1270b4b583 |
| D-004 | medium | 0009 (0023) | conditional worker-death gaps repaired in SOURCE only: post-enqueue death recheck, peek/publish/poll and exactly-once completion. Completed publication/postmortem handler is required; arbitrary VM failure or concurrent cancellation is not claimed. Compiled writes bypass worker; admitted isatty reaches TTY. No current Hello-failure proof or runtime closure. | DeviceCheck retained DeathBeforeAdd/CAS controls; d3d267c6 adds real parent-observed first-A/ack and pending/current checks before synthetic death, preserves flood/error/queue/permit assertions and bounded cleanup | retained r1 bedef735 replayed through ab57f1f4 (9 human commits; 647d path-filtered Worker only, mutation patch excluded), correction d3d267c6e5046edeb985f5d6c2539a5b7db77a0e; not LIVE product | full unchanged replay independently reviewed; one MED fixture ordering corrected, complete delta independently + Root SOURCE CLEAR; diff-check PASS; compile/parent RED/GREEN/runtime UNRUN. Guarded 2026-11-01 batch at e8d895da9: DeviceCheck rc 0 in 7.227s, ok exit: link-refused returns 3 with diagnostic and flush (component RTS; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 DeviceCheck rc 0; DeviceWorker paths unchanged by this batch's diff. | d3d267c6e5046edeb985f5d6c2539a5b7db77a0e / tree 7b0ce72cd2a5ac8a73e255eb4dc204005ab7a642 |
| D-005 | medium | 0010 (0023) | fixed with focused JVM component regressions: terminal NioWait transport failure fails the service closed outside guards, exact-token RESOURCE_CLOSED posts precede rethrow; fatal teardown errors propagate. Scheduler ingress contract unchanged. No installed-Haskell failure/closure claim. | MuseWaitWakeNioFailureCheck24/24 incl fatal teardown, replay, exact owner wake and root cleanup; NioBlocker122, stale-close21 PASS | e83a580ad + fd443809b; fixture cff288b5f | EXEC component PASS 2026-10-30; full StmCheck224 PASS; compiled Haskell wait qualification UNRUN; evidence below Checklist closed 2026-11-02 on retained 2026-10-30 MuseWaitWakeNioFailureCheck 24/24; ingress paths unchanged by this batch's diff. | 01f9415104f79227f07730c7d8dfac0d3502dad5 |
| D-006 | medium | 0010 | reported — SparkPool counters/status racy; current check pending *(SUPERSEDED — remediated & closed `[x]` above)* | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): SparkAccountingCheck rc 0. | f25bc266 (historical) |
| D-007 | medium | 0010 (0023) | fixed with focused JVM component regressions: eight existing acquire-triple attempts then coherent read under existing per-TVar commitLock. Caller lock-order proof retained; no new JMM modes/API or fairness/performance claim. | MuseStmSnapshotFallbackCheck9 incl protected R5 oracle; retry/cancel/orElse/wake-generation/child-log controls PASS | ef9ba2be6 | EXEC component PASS 2026-10-30; compiled Haskell STM qualification UNRUN; evidence below. Compiled two-module catchSTM/orElse 70B E2E also PASS (d81e07696, 11/11 in 78.60s; exercises multi-TVar commit/retry, not the snapshot-spin bound) Checklist closed 2026-11-02 on retained 2026-10-30 MuseStmSnapshotFallbackCheck 9; snapshot paths unchanged by this batch's diff. | 01f9415104f79227f07730c7d8dfac0d3502dad5 |
| D-008 | high | 0011 | integrated fix with executed component regression; valid power-of-two allocation alignment preserved through shared Pin/lazy native materialization. Fresh resize alignment is NOT a native guarantee: pinned primops.txt.pp:2041 permits a newly allocated unpinned result; no stronger resize contract adopted. Native-GHC/compiled-Haskell differential qualification remains open. | Original AlignedPinnedByteArrayCheck + ByteArrayAlignedPinned fixture retained; actual native addresses, aliases/lifetime, 8/64/4096 and checked huge-alignment refusal. No guaranteed historical address RED claimed. | cf897f4a389924989723352a2fa592f7e7d91309 is present in qualified92b production RTS; no new product change here | PASS216 assertions, strict javac25 + restricted Java256MiB/native-access, /private/tmp/jvm-ghc-pinned-bytearray-baseline-check-1; exact source/test/JDK/RTS hashes in owned result; no installed-Haskell or wholeGoal0011 qualification Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): AlignedPinnedByteArrayCheck 216 checks rc 0. | 92b00f346db164319cef9c3b07bee730d3ec8454 production artifact; current test source hash-bound |
| D-010 | high | 0010 | reported-unreproduced — empty noDuplicate emitter; needs a duplicate-reachable compiled path/stack or spark counterexample before the RTS stack-copy proposal; no broad compat claim | R/I (none yet) | none (proposal NOT adopted *(SUPERSEDED — remediated & closed `[x]` above)*) | SC@f25; eager CAS blackholing still present @632 | 632 CURRENT (SOURCE ONLY, runtime UNRUN) |
| D-011 | high | 0011 | blanket overflow premise contradicted by fresh pinned nativeO0/O1 modulo-restoration observations. Current STATIC Int8 load refuses a restored valid effective address while character load returns65. Existing two Int8 refusal expectations preserved; candidate/profile reconciliation pending. Held blanket addExact candidate NOT ADOPTED. *(SUPERSEDED — remediated & closed `[x]` above)* | original AddrWordWrapRestore plus separate AddrWordWrapLoads native probes; bound current Addr component; no intermediate dereference | none | native two probes/O0/O1 PASS; component disagreement observed; installedHaskell/JVM UNRUN; exact bindings below. AddrWordWrapRestoreInt8/Main.hs recorded (SHA 8e236a20b7d7264dd04bbe73a0f493265502d6248b4fcd78e32d7cc0eabe832d); native -O0/-O1 both print (-128,128) (/private/tmp/jvm-ghc-addrwordwrap-int8-native-1549-check). Addr.java candidate a37e9159d/38b8d6625 stays HELD to preserve StaticRead8Check's two static-negative-add-overflow assertions (INV-TEST-001/INV-TEST-003) | fc284c1d8; unchanged production RTS artifact ff1881d9d |
| D-012 | medium | 0004 (0003) | fixed: backend/recursion_guard.py shares one threading.Lock + active-caller refcount across validate/lower/plan/emit; limit only rises while active, entry baseline restored at last exit. | R/I | none | SC@f25 3 new SharedRecursionGuardTests (nested, interleaved, validate+backend sharing) pass; 74-test Python suite OK. | f25bc266 (historical) |
| D-013 | high | 0023 (origin 0006/0007) | fixed with focused JVM component regression: ordinary-enter reserve failure reverts the claimed blackhole before unchanged reserveFailed; owner-clear/CAS/wake protocol retained. Original report remains above. No compiled Haskell closure claim. | ThunkClaimReserveFailureCheck 23 PASS, including reserve-failure recovery/reforce and waiter outcomes | integrated43748167ae (original candidate0a3a7a4f retained) | EXEC23 PASS in runtime-ownership-1010-check-1; whole batch FAIL at D-015 later; source/RTS bindings below; compiled Haskell UNRUN. Guarded 2026-11-01 batch at e8d895da9: ThunkClaimReserveFailureCheck 23 cases PASS in 0.065s (component RTS; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 ThunkClaimReserveFailureCheck 23; claim paths unchanged by this batch's diff. | 6fccac7bad11a9556e80e0acd61267561859504b |
| D-014 | high | 0023 (origin 0008) | fixed with focused JVM component regressions: active-inbox delivery does not requeue the currently dispatching fiber; queued/YIELD/BLOCK/DONE and nested-entry/fault behavior retained. No installed-Haskell async qualification claim. | ActiveInboxThrowToCheck29 PASS, including exact queue/single-dispatch/payload/catch, fault/Error and marker-cleanup controls | integrated9e213e0602 + c7a55c984/16fbd7470; corrected fixtures836a61ac1/f9d177ea1/bf16f75bc | EXEC29 PASS in runtime-ownership-1010-check-1; whole batch FAIL at D-015 later; compiled Haskell UNRUN. Guarded 2026-11-01 batch at e8d895da9: ActiveInboxThrowToCheck 29 cases PASS in 0.118s (component RTS; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 ActiveInboxThrowToCheck 29; inbox paths unchanged by this batch's diff. | 6fccac7bad11a9556e80e0acd61267561859504b |
| D-015 | high | 0023 (origin 0009) | fixed with selected JVM component regression: capture pending-entry fiber identity before iterator.remove, preserving existing lock/ownership protocol; multi-entry aborts finish while unrelated-owner queues remain. Original report and failed current run retained. Broader compiled-Haskell ownership qualification remains open. | MuseMigrationAbortMultiPendingCheck fails on old RTS with Entry was removed; passes both variants on corrected source. Full MigrationOwnershipCheck and ActiveInboxThrowToCheck29 PASS | integrated6fa455756; prior4dce45740 + fbfe01d79/d4434a09f retained | EXEC RED/GREEN in runtime-abort-delivery-1027-check-1 (whole PASS3.136s); old runtime-ownership-1010 failure retained; compiled Haskell UNRUN Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): MuseMigrationAbortMultiPendingCheck rc 0 (forward + reversed). | 6fa455756 |
| D-016 | low | 0011 | source-superseded at 72ad6fd27 — current ByteArray.copy snapshots source bytes before destination writes for both same-Pin and distinct-Pin paths; historical forward native-view loop is absent. Execution and direct pinned/native-view overlap regression qualification remain UNRUN; no compatibility claim | R/I — original overlap case retained; direct RTS/native-GHC/JAR regression not located in bounded triage and still owed | source mechanism 583d0efe793c92007487107e1dde6317f374416b; no new product fix | SOURCE checked ByteArray.java:817-855, ByteArrayFamily copy route and mutableByteArrayContents# native-view materialization; no builds/tests Checklist closed 2026-11-02: source-superseded in ByteArray.copy snapshot-before-write 583d0efe7; copy paths unchanged by this batch's diff. | 72ad6fd27ff7cfdd804dda9377f7f069f068f36a (SOURCE ONLY) |
| D-017 | low | 0007 | fixed in Fiber.reserve (spill ? 2 : 0) 2e7c581d37. | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): FiberSegmentCountCheck 39 checks, 0 failures, rc 0. | f25bc266 (historical) |
| D-018 | low | 0024 (0003) | fixed (component check) — version/profile fixture aligned; `CaseAlternativeAdmissionCheck` 81 passed | R/I | none | SC@f25 | c5c6abba0 |
| D-019 | high | 0010 (origin 0008) | source-superseded: current CatchFrame enters using raise-context mask, installs restoration and AsyncUnwind applies crossed mask frames. Report describes older behavior. Existing source tests identified; no new runtime closure or whole-Goal claim. | CatchStmCheck mask/restoration cases plus existing CatchFrame checks; current execution/original reproducer pending; historical CC-9/RC-8 (2026-09-21 research) not promoted | source correction traced to 17f02a16ae9a2f511c7c188cf2892214128784a7 | independent current/pinned source comparison only; compilation/native/JVM UNRUN. Guarded 2026-11-01 batch at e8d895da9: CatchStmCheck (D-019/D-037 tag) 264 cases PASS in 0.192s (component RTS), plus compiled two-module catchSTM/orElse 70B E2E PASS (d81e07696, 11/11 in 78.60s; see batch section) Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): CatchMaskRestoreCheck 59 cases, 0 failures, rc 0. | 4e8ea66cd26edea21539719a86b29806f8371e69 / tree 76e6e3b90f869039ad19c9bd04d9f2461b06419a |
| D-020 | medium | 0011 | fixed in ByteArray.pinLocked / ensureNativeViewCapacity (pinLocked lineage 081d1e233b; ensureNativeViewCapacity 8f3541776e). | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): AlignedPinnedByteArrayCheck 216 checks rc 0. | f25bc266 (historical) |
| D-021 | medium | 0025 | fixed (component check) — duplicate static_defs refused; LinkerStaticAdmissionCheck 76 PASS | R/I | none | SC@f25 | dd4e430e4 |
| D-022 | high | 0007 (0008) | source-superseded: compiled catch# now calls pushCompiled once; it reserves 1W/3R before mutation, so reserve failure leaves the valid original stack. The historical handler-first sequence was a valid compiled-path defect, not malformed JSTG. No new fix or duplicate test needed. | CatchCompiledGeomCheck.atomicReserve checks failed push preserves Stop/top, raises STACK_OVERFLOW and permits a smaller direct frame; CatchStackOverflow compiled cases cover body overflow, not exact installation boundary | source repair/intake 17f02a16ae9a2f511c7c188cf2892214128784a7 | independent pinned/current source + existing discriminating regression identified; current compile/parent RED/GREEN/runtime UNRUN; historical green labels not inherited. Guarded 2026-11-01 batch at e8d895da9: CatchCompiledGeomCheck 36 checks / 0 failures in 0.045s (component RTS; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 CatchCompiledGeomCheck 36/0; catch paths unchanged by this batch's diff. | b41a5dac3e7b37b2b81548647846a789d15f4cd6 / tree 853e24e8c6815c6fd43636e79bcff97b527efb46 |
| D-023 | medium | 0004 | fixed: emit_class raises the limit before _check_plans_by_identity and estimate_class_pool, held through encode_block. | R/I | none | SC@f25 2 new EmitLimitOrderTests pass (1500-deep single-alt OpCase nest with join; limit-order spy). | f25bc266 (historical) |
| D-024 | medium | 0004 | fixed: _lower_join refuses duplicate join slot names before shadow. | R/I | none | SC@f25 3 new DuplicateJoinSlotTests pass (duplicate refusal + distinct/cross-join controls). | f25bc266 (historical) |
| D-025 | medium | 0011 | fixed in ByteArray.pinLocked / ensureNativeViewCapacity (same repair as D-020). | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): AlignedPinnedByteArrayCheck 216 checks rc 0. | f25bc266 (historical) |
| D-026 | medium | 0025 | fixed (component check) — nullaryValue field check; same 76 PASS run | R/I | none | SC@f25 | dd4e430e4 |
| D-027 | low | 0024 | fixed (component check) — non-hex payload refused; ReaderHexRefusalCheck 136 passed | R/I | none | SC@f25 | bd83b0cbd |
| D-028 | high | 0023 (origin 0010) | fixed with focused JVM component regressions: distinct per-TVar edges retain TVar-specific reachability, one canonical token/group arbitrates exactly-one wake, atomic claim/settle/cancel and canonical blockedOn. Old source-only/unintegrated disposition is superseded by integrated code and executed evidence, not by a shared-edge proposal. No compiled Haskell STM or whole-goal closure claim. | StmMultiTVarRetryCheck71 PASS; StmRetryCancelRaceCheck24 PASS; retry27/orElse129/wake-generation2 PASS in accepted runtime cohort | integrated8cc2b7fc8/de54ad509/5536873ba/988b1cb65/095569d57; canonical parkb2d61cc5f | EXEC component PASS2026-10-30 at b2d61cc5f; relevant source/tests byte-identical verified2026-10-31; broader compiled Haskell UNRUN. Guarded 2026-11-01 batch at e8d895da9: StmMultiTVarRetryCheck 71 cases PASS in 0.113s and StmRetryCancelRaceCheck 24 cases PASS in 0.087s (component RTS), plus compiled two-module catchSTM/orElse 70B E2E PASS (d81e07696, 11/11 in 78.60s; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 StmMultiTVarRetryCheck 71 + StmRetryCancelRaceCheck 24; retry paths unchanged by this batch's diff. | 6fccac7bad11a9556e80e0acd61267561859504b |
| D-029 | high | 0010 | source-superseded: StmTxn.read/write search enclosing logs, inherit snapshot and nearest pending write (including null); real compiled catchRetry# uses these parented child logs, matching pinned native enclosing-trec semantics. No new product fix justified. | StmChildLogCheck.ancestorAndGrandparentValues covers nearest parent/root/grandparent values, null, caching and commit; compiled orElse coverage exists but lacks the exact parent-write-before-branch-read case | source 75cfa36b3186abff11b781686cda941e6da1740d integrated 7bd918af1b898a64297b83ae2d05b496f6c4db9b | independent current/native source comparison + tied unit check identified; actual native/JVM and focused compiled parent-write case UNRUN. Guarded 2026-11-01 batch at e8d895da9: StmChildLogCheck 45 cases PASS in 0.044s (component RTS), plus compiled two-module catchSTM/orElse 70B E2E PASS (d81e07696, 11/11 in 78.60s; exercises orElse commit paths, not the exact parent-write-before-branch-read case; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 StmChildLogCheck 45; child-log paths unchanged by this batch's diff. | b41a5dac3e7b37b2b81548647846a789d15f4cd6 / tree 853e24e8c6815c6fd43636e79bcff97b527efb46 |
| D-030 | high | 0010 (origin 0008) | scoped component matches independently observed pinned behavior: no blanket captured-mask restoration. Body sees resumer mask; original restore frame then yields Unmasked in this unsafePerformIO scenario. No new production mismatch reproduced or general language guarantee claimed. Full compiled-Haskell/JVM qualification remains open. | Original ap_stack_mask_resume fixture0492e8ad3; new ApStackMaskResumeCheck44 real Thunk/MVar/throwTo/unwind/AP_STACK/mask-frame/sharing checks for two resumer modes; protected CatchStmCheck unchanged | no production change; new characterization integrated24ab58e1e | Native fresh-O0/-O1 PASS2.047750s identical stdout/stderr0/exit0; Java component44/44 PASS1.041028s, maintained catch-mask+44 PASS1.029234s on unchanged RTS. runtime-apstack-mask-native-20261031 bindings; compiled target pipeline NOT_RUN Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): ApStackMaskResumeCheck 44 cases, rc 0. | 24ab58e1e test; ff1881d9d production RTS; pinnedGHC4239868a… |
| D-031 | medium | 0023 (0010) | fixed in Scheduler.applyBlockedIndefinitely exact-token check (target.waitToken != msgToken) 7288a44376. | R/I | none | SC@f25 Checklist closed 2026-11-02 on retained evidence; scheduler paths unchanged by this batch's diff. | f25bc266 (historical) |
| D-032 | medium | 0024 | pinned target-defined: division-by-zero (D5-01, R8-05, CompilerAbiCheck.sizedQuotRemDiv0) in primops/target_defined.json (INV-TEST-001/INV-TEST-003); not a product defect. | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): PlanBridgeWordQuotRemCheck 24 controls passed, rc 0. No product change. | f25bc266 (historical) |
| D-033 | medium | 0004 | fixed: backend/runtime/Loader.check refuses non-Object/missing/interface-flag superclass before cf.verify (harness loader, not ghcjvm.rts.Loader). | R/I | none | SC@f25 2 new SuperclassDoorTests pass via --bytes and classpath (--load-only); evil-super-clinit never printed. | f25bc266 (historical) |
| D-034 | medium | 0025 | fixed (component check) — duplicate-entry refusal (`387747e15`) + pre-normalization raw-entry guard (`c5c6abba0`); `AssembleFrameEvidenceCheck` 37 passed (`JarDuplicateCheck` 36 PASS retained) | R/I | none | SC@f25 | 387747e15/c5c6abba0 |
| D-035 | medium | 0011 (0024) | pinned target-defined: out-of-bounds/out-of-int array index/size (R8-01..R8-03, CompilerAbiCheck.arrayOutOfIntExact) in primops/target_defined.json (INV-TEST-001/INV-TEST-003); not a product defect. | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): pin recorded, no product change. | f25bc266 (historical) |
| D-036 | high | 0008 | reported-contract-disputed — report premise (Thunk→INTERRUPTIBLE) contradicts pinned native GHC `RaiseAsync.c` BlockedOnBlackHole arm: `TSO_BLOCKEX` → `blockedThrowTo`, "BlockedOnBlackHole is not interruptible" (SHA `b455e72c…` below); under-mask BH uninterruptibility is native behavior; runtime DIFF UNRUN; unmasked delivery is a separate qualification case; NOT fixed/PASS | R/I (none yet) | none (fix direction NOT adopted) | SC@f25 kept as report; premise superseded by pin. Guarded 2026-11-01 batch at e8d895da9: BlackholeInterruptCheck (40f9f3cf…) 20/20 cases PASS in 0.092s, pinning the native-faithful RaiseAsync.c:404-420 UNINTERRUPTIBLE contract under mask (component RTS; no production change, fix direction still NOT adopted). Compiled two-module catchSTM/orElse 70B E2E also PASS (d81e07696; broader compiled evidence, not a blackhole-mask case); see batch section | 632 CURRENT (SOURCE ONLY, runtime UNRUN) |
| D-037 | medium | 0010 | source-superseded with tied regression identified: iterative lockAll/unlockAll and actual-StmTxn 20,000-TVar CatchStmCheck.largeLogValidateBounded/largeLogCommitChildBounded landed together in 2c31f3292011ffd9991b48f11b7e26a9580d075f. Both remain in main at adf7731e; validation detects far-end conflict, child writes 10,000 entries and parent commit must succeed. No duplicate tests added. Earlier untied 90c80b1b pointer remains withdrawn. Runtime closure pending; all-value/subsequent-unlock and compiled-Haskell coverage not established. | original report proxy retained; actual-StmTxn deep regressions now identified (CatchStmCheck.java:1399-1447, main:1479-1480); no direct Make run found | source fix + regression introducer 2c31f3292; current execution and old-parent RED UNRUN | CatchStmCheck SHA 6aec67762128d0e9069cbd0df0b30c7a333acc16f70fd8c7b066eeca63c6a34e; no aggregate PASS inherited. Guarded 2026-11-01 batch at e8d895da9: CatchStmCheck (D-019/D-037 tag) 264 cases PASS in 0.192s (component RTS with iterative lockAll/unlockAll; large-log deep-regression names not asserted from this batch's stdout), plus compiled two-module catchSTM/orElse 70B E2E PASS (d81e07696, 11/11 in 78.60s; see batch section) Checklist closed 2026-11-02 on retained 2026-11-01 CatchStmCheck 264; lock paths unchanged by this batch's diff. | adf7731e8fba8bf1ea4dfb7aeeae06307937f350 / tree b8835827c6ff0ba8be08ec89fea51ce0652873a6 |
| D-038 | medium | 0024 | fixed (component check) — ctor/field_reps refused; ConstructorLayoutAdmissionCheck 85 passed | R/I | none | SC@f25 | 7514b179a/c38a815e0/fbc5b355d |
| D-039 | medium | 0024 | fixed (component check) — undersat lane checked; DeadEndTailCallCheck 16 + MixedUnitCheck 27 | R/I | none | SC@f25 | f4d725e55 |
| D-040 | low | 0007 | reported — segmentCount misses spilled segments; current check pending *(SUPERSEDED — remediated & closed `[x]` above)* | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): FiberSegmentCountCheck 39 checks, 0 failures, rc 0. | f25bc266 (historical) |
| D-041 | medium | 0007 (0006) | reported — block transfer leaves stale ref registers; current check pending *(SUPERSEDED — remediated & closed `[x]` above)* | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): MVarPutRegisterCheck PASS 51 + MVarPutEmitCheck PASS 42, rc 0. | f25bc266 (historical) |
| D-042 | medium | 0004 | fixed: backend/runtime/Loader.check refuses any implemented interface before defineClass (superclass pin D-033 does not cover this). | init probe executed (report: Temurin 25.0.3) | none | SC@f25 New SuperinterfaceDoorTests pass via --bytes; evil-iface-clinit never printed; emitted-class control still loads. | f25bc266 (historical) |
| D-043 | medium | 0024 | fixed (component check) — check_plan refuses collapsed tags; 6 new tests in 59-test unittest OK | R/I | none | SC@f25 | 46a4b5186 |
| D-044 | medium | 0024 | fixed (component check) — check_plan refuses dup join labels; 3 new tests in same 59-test run | R/I | none | SC@f25 | 46a4b5186 |
| D-045 | low | 0008 | reported — revoked-drain recursion on Java stack; current check pending *(SUPERSEDED — remediated & closed `[x]` above)* | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): RevokedAsyncDrainCheck 55 checks, 0 failures, rc 0. | f25bc266 (historical) |
| D-046 | medium | 0024 (0003) | fixed (component check) — canonical fixture key order; `LiteralAdmissionRangeCheck` 104 passed | R/I | none | SC@f25 | c5c6abba0 |
| D-047 | low | 0006 | reported — CAF published before static slots written; current check pending — SUPERSEDED (remediated and closed in Phase 11 / commit 207bfe121; all 48/48 D-001..D-048 items are [x]) *(SUPERSEDED — remediated & closed `[x]` above)* | R/I | none | SC@f25 | f25bc266 (historical) |
| D-048 | medium | 0006 (0007) | reported — update frame publishes r[0] for word result; current check pending *(SUPERSEDED — remediated & closed `[x]` above)* | R/I | none | SC@f25 Guarded 2026-11-02 batch (GHC_JVM_NATIVE_PLAN_LEASED=1): ThunkResultAdmissionCheck 165 checks, 0 failures, rc 0. | f25bc266 (historical) |
| D-009 | medium | 0009 | fixed: StableTable.mkName bounds the INDIRECTION chase (first + lazily allocated IdentityHashMap; zero allocation for 0-hop/1-hop); acyclic chase still reaches the indirectee. | R/I | none | SC@f25 New SelfCheck stableNameIndirectionCycles: 1-thunk and 2-thunk cycles terminate with consistent names, acyclic control chases; SelfCheck rc 0. RED: pre-fix loop hangs (timeout rc 124). | f25bc266 (historical) |

Selected-pin evidence (triage observations, not qualifications):
- D-036 pin: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/rts/RaiseAsync.c`,
  SHA256 `b455e72c7d980a635a69a19a8476447ae9bd80d31030a4ea76dd26999f03544c`;
  `case BlockedOnBlackHole` with `TSO_BLOCKEX` → `blockedThrowTo`
  (+ comment "BlockedOnBlackHole is not interruptible").
- D-037 pointer corrected: introducer `2c31f3292` (Goal0028 intake
  R5 catchSTM round-3; verified by exact `git log -S unlockAll`);
  earlier pointer `90c80b1b` withdrawn as untied. Iterative
  `lockAll`/`unlockAll` observed at `StmTxn.java` ~337-355 @632;
  still source-superseded-only, regression not yet identified.
- D-028 current shape @632: `parkUnderLocks` still builds one
  `WaitEdge` per read TVar; `TVar.watch` assigns `f.waitToken` per
  call (last wins); `Scheduler` keeps identity `waitToken != token`
  guards — report fix not adopted.
- D-013 current shape @632: `enter` CAS `UNEVALUATED`→`BLACKHOLE`,
  then `owner = f`, then `beginEvaluation(f)` (`Thunk.java` ~394-397).
- D-010 current shape @632: eager `compareAndSet` blackholing
  (`Thunk.java` :394/:406); no duplicate-reachable path shown.

### Current D-005/D-019/D-030 source reconciliation (2026-10-21)

The checked assembled candidate is `4e8ea66cd26edea21539719a86b29806f8371e69`
(tree `76e6e3b90f869039ad19c9bd04d9f2461b06419a`). It is isolated,
source-integrated and **unqualified**, not the LIVE product. Root checked the
earlier 1473 integration: all 28 product/test/probe files exactly match their
source-reviewed tips; Make and additive Goal 0023 integration seams were read.
The e136 runner is byte-identical and its documented
`native-async-stm-thunk-pipeline-check` leaf uses the existing admitted-controller
prerequisites. No imports, compiler, native oracle or JVM checks ran.

D-005 is an unexpected-I/O-failure contract gap at the Java NIO/Scheduler SPI,
not demonstrated current Haskell fd readiness. Scheduler.java blob at this
candidate: `c3dcd8edc045bdea610ff1f97da521d3daab9f5f`.
NioWait's credit/hint distinction motivates a discriminating probe, not a claim
that all IOExceptions lose a wake. No new Scheduler fix is adopted.

D-030's proposed mask capture would change a known pinned behavior.
Pinned GHC source revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`:
`rts/Exception.cmm:71-78` explicitly describes this AP_STACK masking bug;
`rts/Apply.cmm:667-733` restores payload/enters the function without mask
currency; `rts/RaiseAsync.c:850-900` captures the frames. SHA-256:
Exception.cmm `b52a268567002fba850f5f6dd9b678f473cac66b557cdd5b7fbca6f090be90ed`;
Apply.cmm `7246a6ff1ad904f4e032214dcfe5a1189ee515c6a0ec682842e4db680c6cc5b9`;
RaiseAsync.c `b455e72c7d980a635a69a19a8476447ae9bd80d31030a4ea76dd26999f03544c`.
Current AsyncUnwind applies a crossed MaskFrame; CatchFrame uses raise-context
masking and restores it (source change `17f02a16a`). Existing
CatchStmCheck:1154-1233 retains resumer-mask suffix/captured-frame restoration.
An independently recorded native/JVM discriminator must precede a behavior
decision; do not rewrite these expectations or infer a mismatch from source.

The original report/severities, 48 IDs and previous source observations remain
historical evidence. These dispositions add no acceptance criterion or goal
completion. D-002/008/013/014/015/028 source repairs, D-004 replay and the D-011
unregistered probe remain unqualified; the held D-011 guard is not adopted.
Host qualification HOLD, one-heavy policy and existing budgets stay intact.

D-030 discriminator source `0492e8ad313f070c96b2a5e44fbc0ddcbbc86f67`
adds only `tests/e2e/fixtures/ap_stack_mask_resume/Main.hs` (147 lines,
SHA256 `354cb5ee3245846af4ec5f3acb3024d67d1a7350bca5ba5121b9e5749048ef80`).
Two distinct tagged/ref-fresh thunks actually park on MVars before ordinary
ThreadKilled delivery; re-force uses unmasked or uninterruptible context only
after opening the gate. The fixture records masks and asserts preserved
prefix/suffix/sharing, without imposing the report's proposed target policy.
Complete fixture/pinned-API source review independently + Root SOURCE CLEAR.
Registration, compilation, native O0/O1 and JVM execution are UNRUN.
Iteration-bounded park observation and synchronous waits need the outer admitted
wall timeout; no local execution claim.

### D-022/D-029 existing repairs identified (2026-10-21, source only)

At assembled `b41a5dac3e7b37b2b81548647846a789d15f4cd6`
(tree `853e24e8c6815c6fd43636e79bcff97b527efb46`), the FD1 replay and
correction are source-integrated with exact reviewed DeviceWorker/DeviceCheck
bytes and a bounded prebuilt full-parent `rts-device-check` leaf. This adds no
runtime pass. Handoff SHA-256 values and Git blob IDs use different algorithms;
both were independently checked against their respective references.

D-022: compiled ExceptionFamily calls CatchFrame.pushCompiled, which reserves
1W/3R before mutation; CatchCompiledGeomCheck.atomicReserve covers the exact
partial-install boundary. This is source change `17f02a16a`.
Pinned Exception.cmm:406-419 likewise checks stack before installing catch.
The later pop-catch reservation is separate and leaves a well-formed frame.
Current blobs: ExceptionFamily `da1597f2cf9f1a029913d22d1319f268ec5857b6`,
CatchFrame `cc8bb1085dfbb971e3503e8c338c55b8b9262c54`,
Fiber `3aeb0c69ea5460d070010966e3543d64676dddbc`,
CatchCompiledGeomCheck `6ea4256ddec6882ec6bc67da02bd704489df8fab`.

D-029: StmTxn's nearest-ancestor lookup inherits pending writes and snapshots;
pinned STM.c:1426-1462 copies the enclosing entry's expected/new values into
the child. The compiled catchRetry#/CatchRetryFrame route reaches this code.
The source repair is `75cfa36b3`/`7bd918af1`; current StmTxn blob
`9a5e45381052b50f75128d67054d7c50e0dbd870`, StmChildLogCheck blob
`f2999778db939d63e1bdc85c9ec83e1e96213f3c`.
Reuse the existing unit checks. A fresh compiled parent-write/orElse-read case
is a focused coverage gap, not a reason to duplicate the fixed product work.

Both are source-superseded dispositions, not fresh regression passes or whole
goal completion. D-002 child read-retention and D-030 mask/profile decisions
remain separate. All new compilation/native/JVM execution is UNRUN.

### D-032/D-035 source-premise note (2026-10-26, source only)

Checked against M HEAD `0f5c8e23` (this batch): the current native-driver
slice — helper source stability across the SourceToJar publication seam
(`filterPlannedHelpers` + `recheckHelpersStable`), the executable-envelope
`entry`+`entry_label` contract, and the fresh-source acceptance fixtures —
changes no primop emitter. D-032 cites `IntFamily`/`WordFamily`/`SizedFamily`
quot/rem emission plus the `runOne` catch; D-035 cites
`HsArray`/`ByteArrayOps`/`ArrayFamily` bounds paths plus `emitExactInt` and
the same catch. None of those files is touched here, and this slice adds
no new quot/rem or array regression coverage (nor was any owed by it).
Both items stay `reported` with current-contract and runtime checks pending
under their owning goals (0024 for D-032; 0011 with 0024 secondary for
D-035). No premise change, no closure, no new acceptance criterion; all
execution remains UNRUN.

### D-005/D-007 integrated component evidence (2026-10-30)

The original review text and every historical finding above remain unchanged.
Runtime author commits were retained through correction and integrated by Sol.
Source/cached RTS/test hashes and exact commands are retained in
`/private/tmp/jvm-ghc-runtime-integrated-component-1/bindings.json` and its
invocation/result/logs. The initial full StmCheck timer fixture refusal and
new NIO fixture20PASS/4FAIL remain in that cohort and
`/private/tmp/jvm-ghc-runtime-remaining-checks-1`. The latter was an extra
refused-park probe left queued by test setup; the actual production-order and
single-close assertions were preserved. The former received a materialized
ResumePoint at direct park sites; Fiber's refusal invariant was preserved.

Corrected NIO24/24 and full StmCheck224 PASS in
`/private/tmp/jvm-ghc-runtime-fixture-corrected-1` (22.947s).
NioBlocker122, stale-close21, snapshot fallback9 and child-log45 PASS in
`/private/tmp/jvm-ghc-runtime-final-unrun-1` (1.052s). Multi-carrier retry27,
multi-TVar71, cancel24, orElse129 and wake-generation2 passed in the integrated
cohort. These are selected JVM component outcomes, not a compiled Haskell,
performance, whole-goal or broad compatibility qualification. The installed
cgrun007 artifact still binds its earlier0577 runtime; new RTS packaging and
compiled Haskell checks belong to the next assembled batch.

### Current runtime disposition reconciliation (2026-10-31)

The original f25 review, D-001–D-048 reports and historical verification
labels above remain intact. The four current disposition rows now use
integrated code and actual execution instead of the stale632 source-only
snapshot. Earlier author/fix/review history remains in the existing Goal0023
records and Git history; no original failure is removed.

D-028 carry-forward uses
`/private/tmp/jvm-ghc-runtime-integrated-component-1/bindings.json` and its
actual logs/results: implementationb2d61cc5f, multi-TVar71, cancel-race24,
retry27, orElse129, wake-generation2 PASS. Current StmTxn.java, TVar.java,
StmMultiTVarRetryCheck.java and StmRetryCancelRaceCheck.java SHA-256 values
match that accepted binding exactly. StmRetryGroup.java is byte-identical to
the bound0577 base. No rerun or new current-HEAD artifact pass is invented.

New focused execution uses
`/private/tmp/jvm-ghc-runtime-ownership-1010-source/bindings.json` and
`/private/tmp/jvm-ghc-runtime-ownership-1010-check-1/` invocation/result/logs.
Five maintained fixtures compiled strictly against the qualifiedfd1 RTS
JAR; current RTS source differs only by the unrelated new RaiseOps helper.
Thunk claim/reserve23, active-inbox29 and atomic post-to-owner controls PASS.
MigrationOwnershipCheck then FAILS at pendingQueueControls (line987):
`owner-abort-failed cap=0 java.lang.IllegalStateException: Entry was removed`.
The existing exact-abort assertion remains. The entire batch is FAIL3.148s;
later migration controls did not run. This is the concrete runtime repair
assigned to Muse, with Root retaining consequential review and one heavy job.
These are selected JVM components, not native-GHC, compiled Haskell, upstream,
performance or broad compatibility qualification.

Follow-through: Muse delivered the bounded D-015 correction; Root integrated it
as6fa455756. `/private/tmp/jvm-ghc-runtime-abort-delivery-1027-source/bindings.json`
and `runtime-abort-delivery-1027-check-1` retain the exact source and execution.
The new multi-pending regression fails against the old qualified RTS with the
selected Entry-was-removed mechanism, then passes both construction variants
against corrected Scheduler. Full MigrationOwnershipCheck and active-inbox29
also PASS; whole cohort PASS3.136s. The variants do not guarantee different
IdentityHashMap iteration orders. This closes the reproduced component bug,
not whole Goal0023 or compiled-Haskell migration qualification.

ATOMICALLY follow-through: the older D-002 source-only/unintegrated label was
stale. Fix43c7ce61b is already in current code; AsyncUnwind and the restart
frame are byte-identical to the bound qualifiedfd1 RTS. New maintained boundary
suite47/47 and original independent reproducer14/14 PASS2.09932175s in
`/private/tmp/jvm-ghc-atomic-boundary-inrun-1139-check-1`, with exact source/RTS
bindings in `atomic-boundary-inrun-1139-source/bindings.json`. Earlier42-case
cohort passed2.1005348s; author estimate45 is superseded by actual execution.
R2 executes the real restart seed through Dispatcher, forces the post-pop
AtomicallyFrame.push reserve failure, and checks original parent transaction,
canonical stack-overflow payload and no action entry. Its post-pop semantics
are distinct from R's pre-claim suspension-preservation assertion. Adoption
only removes session-specific qualification prose and adds human copyright;
all tested predicates and code remain unchanged. No production fix or full
D-002/0010/0023/compiled-Haskell completion is inferred.

### Guarded RTS / defect regression batch (2026-11-01)

Head commit `e8d895da9d0d2fdf6124ea35b25d05b61a626eca`; RTS under test
`ghc-jvm-rts.jar` SHA256
`32ee112fe39429a85c9a7ca3fe011ce82631133f8d415e62d8a9fd3c6267f807`.
Guarded batch `rts-test-build-fast` 7.21s, whole batch `exit_code: 0` in
21.63s wall. Bindings:
`/private/tmp/jvm-ghc-root-phase4-rts-batch-20261101/batch-summary.json`
and `result.json`. All checks are component RTS executions (strict javac,
restricted Java); none is compiled-Haskell, native-differential, upstream,
performance, or whole-goal qualification.

| Tag | Check (source SHA prefix) | Result |
| --- | --- | --- |
| SelfCheck | `SelfCheck` (`27b25dc4…`) | rc 0 in 5.742s; `ok drain: Capability.drainInbox reachable via Dispatcher` |
| D-036 | `BlackholeInterruptCheck` (`40f9f3cf…`) | rc 0 in 0.092s; `blackhole-interrupt-cases 20` (stdout SHA256 `379dab42…`) |
| D-013 | `ThunkClaimReserveFailureCheck` (`d3964fc3…`) | rc 0 in 0.065s; `thunk-claim-reserve-failure-cases 23` |
| D-014 | `ActiveInboxThrowToCheck` (`46ec9c3f…`) | rc 0 in 0.118s; `active-inbox-throwto-cases 29` |
| D-028 | `StmMultiTVarRetryCheck` (`e5a7040b…`) | rc 0 in 0.113s; `stm-multi-tvar-retry-cases 71` |
| D-028 | `StmRetryCancelRaceCheck` (`c9b9feeb…`) | rc 0 in 0.087s; `stm-retry-cancel-race-cases 24` |
| D-001 | `NioBlockerCheck` (`5a62af09…`) | rc 0 in 0.151s; `nioblocker-checks 122 passed, 0 failed` |
| D-004 | `DeviceCheck` (`d8599a13…`) | rc 0 in 7.227s; `ok exit: link-refused returns 3 with diagnostic and flush` |
| D-019 / D-037 | `CatchStmCheck` (`6aec6776…`) | rc 0 in 0.192s; `catch-stm-cases 264` |
| D-022 | `CatchCompiledGeomCheck` (`2da0fcd0…`) | rc 0 in 0.045s; `catch-compiled-geom 36 checks failures 0` |
| D-029 | `StmChildLogCheck` (`ce20a3c6…`) | rc 0 in 0.044s; `stm-child-log-cases 45` |

Scope labels: the rows above are component RTS evidence. The compiled
two-module STM `catchSTM`/`orElse` 70B E2E (`d81e07696`,
`CatchStm-d81e07696.jar` SHA256
`cc0d1e6594f0b488e7502233b0554d655b9bb86fffe469184db05fc99e0d6088`,
`native-installed-catch-stm-check` 11/11 PASS in 78.60s, exact 70B stdout
`success 707\nhandler-discards 4200\nhandler-writes 4207\nretry-bypass 11\n`,
empty stderr, exit 0) is the separate compiled-E2E evidence cited in rows
D-002, D-007, D-019, D-028, D-029, D-036, and D-037 with per-row scope notes.
Broader open Haskell qualification is claimed nowhere in this section.

D-036 note: `BlackholeInterruptCheck` 20/20 now executes and pins the
native-faithful `RaiseAsync.c:404-420` `UNINTERRUPTIBLE` contract under mask.
No production change; the fix direction stays NOT adopted and the row stays
`reported-contract-disputed`.

D-011 note: `conformance/addr/AddrWordWrapRestoreInt8/Main.hs` (SHA256
`8e236a20b7d7264dd04bbe73a0f493265502d6248b4fcd78e32d7cc0eabe832d`)
records native `-O0`/`-O1` observations `(-128,128)` under
`/private/tmp/jvm-ghc-addrwordwrap-int8-native-1549-check`. The `Addr.java`
candidate `a37e9159d`/`38b8d6625` remains HELD (NOT integrated) to preserve
`StaticRead8Check`'s two `static-negative-add-overflow` assertions
(`INV-TEST-001`/`INV-TEST-003`). Neither `Addr.java` nor
`StaticRead8Check.java` is touched by this update.

### Guarded defect regression & closure batch (2026-11-02)

Parent `20efa07f2`; Phase 10C diff committed as this change (branch
`agent/muse/scheduling-current-20261031`). RTS under test
`ghc-jvm-rts.jar` SHA256 prefix `a72adf4d…` (built by
`rts-build-fast` + `compiler-build-fast` + `rts-test-build-fast` +
`compiler-test-build-fast`, serial, one heavy job at a time).
Batch lease `GHC_JVM_NATIVE_PLAN_LEASED=1`, owned tmpdir `.build/tmp`,
`timeout -k 5 300` per check, `</dev/null`, serial. SelfCheck ran per
the repo's own `rts-test` invocation (no `-Xmx` cap: the memory-heavy
`linkHardening` JSON probe OOMs under the 256m harness flag used for
the other checks; that OOM is a harness artifact on an untouched path,
not a product regression). All 18 checks rc 0; component RTS/compiler
evidence only, no compiled-Haskell, native-differential, or whole-goal
qualification.

| Tag | Check | Result |
| --- | --- | --- |
| D-009 | `SelfCheck` (new `stableNameIndirectionCycles`) | rc 0 in 20.22s; 3 new cycle checks ok (1-thunk + 2-thunk terminate, acyclic control chases) |
| D-002 | `AtomicallyRestartBoundaryCheck` | rc 0 in 0.60s; 47/47 |
| D-002 | `CatchRetryAsyncAbortBoundaryCheck` | rc 0 in 0.56s; 40/40 |
| D-002 | `StmOrElseUpdateBoundaryCheck` | rc 0 in 0.23s; 12/12 |
| D-002 | `AsyncStmThunkRecoveryCheck` | rc 0 in 0.11s; 14/14 |
| D-006 | `SparkAccountingCheck` | rc 0 in 0.18s (workload-sized count, exit 0 is the verdict) |
| D-008/D-020/D-025 | `AlignedPinnedByteArrayCheck` | rc 0 in 0.20s; 216 checks |
| D-015 | `MuseMigrationAbortMultiPendingCheck` | rc 0 in 0.13s; forward + reversed |
| D-019 | `CatchMaskRestoreCheck` | rc 0 in 0.16s; 59 cases, 0 failures |
| D-019/D-030 | `ApStackMaskResumeCheck` | rc 0 in 0.18s; 44 cases |
| D-017/D-040 | `FiberSegmentCountCheck` | rc 0 in 0.09s; 39 checks, 0 failures |
| D-041 | `MVarPutRegisterCheck` | rc 0 in 0.24s; PASS 51 |
| D-041 | `MVarPutEmitCheck` | rc 0 in 0.64s; PASS 42 |
| D-045 | `RevokedAsyncDrainCheck` | rc 0 in 0.26s; 55 checks, 0 failures |
| (routing) | `CompactIndirectionCheck` | rc 0 in 0.16s; 218 checks |
| (routing) | `ThrowToAtomicArbitrationCheck` | rc 0 in 0.19s; 17 checks |
| D-048 | `ThunkResultAdmissionCheck` | rc 0 in 0.71s; 165 checks, 0 failures |
| D-032 | `PlanBridgeWordQuotRemCheck` (v1.13 Word quot/rem bridge) | rc 0 in 0.68s; 24 controls passed |

Python backend (same lease): `python3 -m unittest
backend/tests/test_split.py backend/tests/test_join_termination.py
backend/tests/test_loader_door.py` — 74 tests OK in 171.40s (5 new
`SharedRecursionGuardTests`/`EmitLimitOrderTests`, 3 new
`DuplicateJoinSlotTests`, 4 new door tests). `jstg2.test_depth` 6 tests
OK in 49.49s; `backend.tests.test_lower.NestingDepthTests` 3 tests OK.

Scope labels: the rows above are component evidence. D-032/D-035 stay
pinned target-defined behavior in `primops/target_defined.json`
(`D5-01`/`R8-05` division-by-zero, `R8-01`..`R8-03` index/size;
`CompilerAbiCheck.sizedQuotRemDiv0`/`arrayOutOfIntExact`); INV-TEST-001
and INV-TEST-003 protect those pins. D-036 stays
`reported-contract-disputed`; D-003, D-010, D-011, D-047 stay open — SUPERSEDED (remediated and closed in Phase 11 / commit 207bfe121; all 48/48 D-001..D-048 items are [x]).
Broader open-Haskell qualification is claimed nowhere in this section.

## DRY, YAGNI, and CLEAN Review Findings (2026-11-04)

Read-only pass over `jvm/rts/`, `jvm/compiler/`, `native-hs/classfile-writer/`, product C (`ghcd_posix_ipc.c`, `jvm/rts/native/posix_signal.c`, `jvm/compiler/native/supervisor.c`), `scripts/`, and `Makefile`. `compiler/GHC/Driver/Jstg/` and a top-level `cbits/` directory are not in this checkout. Items below were named by a reviewing pass with file and line, then opened again against the current source and the callers. Speculative or already-catalogued mechanisms were dropped. No product code was modified.

- [x] **D-049** — **high** — **[DRY]** forked threads and weak finalizers do not use the root stack limit
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:531-532` (`forkConfigured`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1830-1831` (`spawnFinalizerFibers`), `jvm/rts/src/ghcjvm/rts/Abi.java:96` (`DEFAULT_STACK_LIMIT`), `jvm/rts/src/ghcjvm/rts/Main.java:116` (`run`), `jvm/rts/src/ghcjvm/rts/ForkOps.java:34` (`spawn`)
  - Context: The root fiber is created with `Abi.DEFAULT_STACK_LIMIT` (64_000_000 slots per lane) unless `--stack-limit` overrides it. `fork#` / `forkOn#` go through `ForkOps.spawn` into `forkConfigured`, which sets the child limit to `parent.stackLimit()` only when `ghcjvm.allowUserFfi` is true and to `64` otherwise. Each weak-finalizer fiber uses `1_048_576` when that flag is set and `64` otherwise.
  - Effect: A forked Haskell thread in the default profile overflows the explicit stack after a few dozen slots while the spawning thread still has the multi-million-slot limit. With the flag on, a finalizer still ignores both the parent limit and `--stack-limit`. `Fiber.reserve` reports that overflow as a Haskell stack overflow from a cap these two sites invented.
  - Verification: double-verified source-checked. `ForkFamily` emits `fork#`. The three literals were read in place. No separate production constant feeds `forkConfigured` or `spawnFinalizerFibers`.
  - Fix direction: Give `forkConfigured` and finalizer fibers the scheduler's configured limit (`parent.stackLimit()` or the root's `stackLimit`). Delete the `64` and `1_048_576` copies.

  - Resolution (2026-11-04): closed — `forkConfigured` copies `parent.stackLimit()` and finalizer fibers use the scheduler `configuredStackLimit`; no fork/finalizer invents its own cap.
- [x] **D-050** — **high** — **[CLEAN]** a non-retry exception leaving `orElse` drops the child read set
  - Location: `jvm/rts/src/ghcjvm/rts/CatchRetryFrame.java:61-69` (`unwind`), `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java:83-91` (`CatchRetryFrame` arm), `jvm/rts/src/ghcjvm/rts/StmCatchOps.java:73-76` (`abortChild`), `jvm/rts/src/ghcjvm/rts/CatchStmFrame.java:84-89` (`unwind`)
  - Context: On a synchronous exception whose tag is not `STM_RETRY`, `CatchRetryFrame.unwind` pops the left transaction and stores the outer transaction back into `f.currentTxn`, then returns `RAISE`. It does not call `mergeReads` or `abortChild`. The same frame on the async walk calls `StmCatchOps.abortChild` before restoring the outer transaction. The `STM_RETRY` arm of the same method merges the left reads. `CatchStmFrame.unwind` then `abortChild`s whatever `f.currentTxn` is at that moment.
  - Effect: Reads that exist only in the abandoned `orElse` child are gone before an enclosing `catchSTM` merges the log. A later commit of that outer transaction does not watch those TVars, so a concurrent write does not invalidate it. The async delivery of the same frame keeps the reads.
  - Verification: double-verified source-checked. Distinct from D-002 (the published async continuation) and D-029 (an `orElse` read of the parent write). The push order and both unwind arms were re-read.
  - Fix direction: On the non-retry arm, `abortChild(outer, currentTxn)` (or `mergeReads` of the popped left transaction) before restoring `outer`, matching the async arm.

  - Resolution (2026-11-04): closed — `CatchRetryFrame.unwind` calls `StmCatchOps.abortChild(outer, current)` on the non-retry arm, matching the async walk.
- [x] **D-051** — **high** — **[DRY]** the plan gate allowlist is copied three ways and the copies disagree
  - Location: `jvm/compiler/src/ghcjvm/compiler/PlanBridge.java:115-128` (`validateBytes`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:361-380` (`verify`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanCollection.java:26-29` (`RETURN_GATES`), `jvm/compiler/src/ghcjvm/compiler/plan/Plan.java:81-108` (`GATE_V17` through `GATE_V110`), `jvm/compiler/src/ghcjvm/compiler/Main.java:638-640` (bridge selection)
  - Context: `PlanVerify` admits `native-plan-v1` through `v1.10`, plus `v1.12` and `v1.13`. `Plan.GATE_V17` through `GATE_V110` are the multiply, divide, convert, and `dsqrt` dialects. `PlanBridge.validateBytes` admits `v1` through `v1.6`, then `v1.12` and `v1.13`, and refuses anything else. `PlanCollection.RETURN_GATES` admits `v1` through `v1.4` and `v1.6` through `v1.10`, and omits `v1.5`, `v1.12`, and `v1.13`. `Main` runs `PlanBridge.select` on every documented compile. `PlanCollection.member` calls `PlanVerify.verify` and then requires `RETURN_GATES`.
  - Effect: A sidecar that `PlanVerify` accepts at `v1.7` through `v1.10` is refused by the bridge with `gate must be ... v1.6, v1.12, or v1.13`. A collection member at `v1.5`, `v1.12`, or `v1.13` passes `PlanVerify` and then fails `collection member is not in the return-only profile`.
  - Verification: double-verified source-checked. The three lists were read. `PlanCollection.java:102-106` is the return-profile use of `RETURN_GATES`.
  - Fix direction: One gate set, shared by `PlanVerify`, `PlanBridge.validateBytes`, and `PlanCollection`. Extend it only in that one place.

  - Resolution (2026-11-04): Shared `Plan.ALL_GATES` / `Plan.ALL_GATE_SET` across `PlanVerify`, `PlanBridge`, and `PlanCollection`.

- [x] **D-052** — **high** — **[DRY]** `errno` is two cells: `DeviceErrno` and libc `__error`
  - Location: `jvm/rts/src/ghcjvm/rts/DeviceErrno.java:95-111` (`get`, `set`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:558-573` (`__hscore_get_errno`, `__hscore_set_errno`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:5276-5277` and `:5425-5426` (`emitForeign`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:5779-5796` (`emitFdGetErrno`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:205` and `:2110-2122` (`fdGetErrno`)
  - Context: The admitted `__hscore_get_errno` row calls `DeviceErrno.get`, which reads the bound fiber's `deviceErrno` or the host-thread cell. `__hscore_set_errno` is not that row. With `ghcjvm.allowUserFfi`, `emitForeign` falls through to `emitUserForeign` and `MallocOps.invokeForeign`, whose `set_errno` arm writes the `int` at the address returned by a downcall to `__error` and never calls `DeviceErrno.set`. The matching `get_errno` arm inside `invokeForeign` reads that same libc cell, and codegen never selects it for the admitted shape.
  - Effect: A user-FFI `set_errno` is invisible to the next admitted `get_errno`. Production shims that call `DeviceErrno.set` are invisible to a later user-FFI read of `__error`. On glibc the symbol `__error` is the wrong lookup (`__errno_location`).
  - Verification: double-verified source-checked. `FD_ERRNO_LABEL` is only `__hscore_get_errno`. The `invokeForeign` arms and `DeviceErrno.get`/`set` were read.
  - Fix direction: One cell. Route both symbols through `DeviceErrno`, or make `DeviceErrno` the only implementation behind both the admitted row and `invokeForeign`.

  - Resolution (2026-11-04): closed — one cell: `__hscore_set_errno` writes `DeviceErrno` plus the native cell and every `-1`/null downcall result captures the native cell back.
- [x] **D-053** — **high** — **[CLEAN]** an `Array#` passed to user FFI becomes a synthetic address
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:271-292` (`toNativeAddress`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:406-410` (`convertArgForRep`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:5459-5527` (`emitUserForeign`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:4502-4503` (`userFfiRepName`)
  - Context: `ByteArray` is pinned and wrapped with `MemorySegment.ofBuffer`. `HsArray` allocates a fresh arena and stores `0x1000_0000 | identityHashCode` for the first element and `(i+2)<<32 | identityHashCode` for every other element. `convertArgForRep` uses that conversion for reps `addr` and `unlifted`. `userFfiRepName` maps `UNLIFTED` to `"unlifted"`. `emitUserForeign` is the `allowUserFfi` fall-through of `emitForeign`.
  - Effect: C receives a pointer that is not the Haskell array elements. Distinct elements can collide when the low 32 bits of `identityHashCode` match. Writes through the pointer do not update the `Array#`.
  - Verification: double-verified source-checked. The `HsArray` loop and the `addr`/`unlifted` arm were read. A `ByteArray` argument on the same path is a real buffer.
  - Fix direction: Refuse an `HsArray` (and any other non-address pointer carrier) in `toNativeAddress` until a pinned representation exists. Do not invent words from `identityHashCode`.

  - Resolution (2026-11-04): closed — `toNativeAddress` refuses `HsArray` loudly (`REFUSED: Array# has no pinned FFI address`) instead of inventing words.
- [x] **D-054** — **medium** — **[DRY]** user-FFI `O_NONBLOCK` and `st_mtime` use a second, Darwin-only table
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:548-551` (`__hscore_st_mtime`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:580-581` (`__hscore_o_nonblock`), `jvm/rts/src/ghcjvm/rts/PosixSignalOps.java:331-340` (`oNonblock`), `jvm/rts/src/ghcjvm/rts/PosixTermOps.java:174-178` (`LINUX_X86_64`, `LINUX_AARCH64`), `jvm/rts/src/ghcjvm/rts/PosixTermOps.java:238-239` and `:293-298` (`statStructSize`, `sizeofStat`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:5385-5389` (`emitStatField` dispatch)
  - Context: `PosixSignalOps.oNonblock` returns `0x4` on Mac and octal `04000` on Linux. `invokeForeign`'s `__hscore_o_nonblock` arm returns `4L` with no `os.name` test. `emitStatField` covers `__hscore_st_dev`, `st_ino`, `st_mode`, and `st_size` via `PosixTermOps`. `__hscore_st_mtime` is not one of those labels, so with `allowUserFfi` it reaches `invokeForeign`, which `reinterpret`s 144 bytes and reads a long at offset 48. `LINUX_X86_64` stores `stSizeOff` 48 and `statSize` 144. `LINUX_AARCH64` stores `statSize` 128. `sizeofStat` returns `layout().statSize`. Its comment says the size is 144 on both profiles.
  - Effect: On Linux, Haskell `o_NONBLOCK` through user FFI is `4` while the runtime self-pipe sets `04000`, so `open`/`fcntl` does not set the nonblocking bit. On Linux x86_64, user-FFI `st_mtime` reads `st_size`. On Linux aarch64 the 144-byte window is larger than `sizeof(struct stat)` in the pinned layout, and the live `sizeofStat` comment states the wrong size.
  - Verification: double-verified source-checked. Layout constructor field order was read (`statSize`, `stModeOff`, `stModeWidth`, `stSizeOff`). The admitted `sizeof`/`st_mode`/`st_size` rows are intercepted before `invokeForeign`; those `MallocOps` arms are not this defect's caller.
  - Fix direction: Delete the Darwin literals in `invokeForeign` and call `PosixSignalOps` / `PosixTermOps`. Correct the `sizeofStat` comment to the layout value.

  - Resolution (2026-11-04): closed — `__hscore_o_nonblock` returns `PosixSignalOps.oNonblock()` and `__hscore_st_mtime` reads `PosixTermOps.stMtimeOff()`; no Darwin literals in `invokeForeign`.
- [x] **D-055** — **medium** — **[CLEAN]** signed vector `quot`/`rem` of `minBound / -1` throws on 64-bit lanes
  - Location: `jvm/rts/src/ghcjvm/rts/VecIntegralOps.java:29-36` (class contract), `jvm/rts/src/ghcjvm/rts/VecIntegralOps.java:97-102` (`divRem` signed loop)
  - Context: The class contract says signed `MIN / -1` wraps per width to quotient `MIN` and remainder `0`, and that `q*y+r == x` holds modulo `2^w` on that row. The signed loop is `a / b` and `a % b` with no explicit `MIN`/`-1` branch.
  - Verification & closure (2026-11-04): Closed as non-defect on senior review (`codex`). Per JLS §15.17.2 and §15.17.3, Java `long` division `Long.MIN_VALUE / -1L` wraps to `Long.MIN_VALUE` and `Long.MIN_VALUE % -1L` yields `0L` without throwing `ArithmeticException` (only divisor `0L` throws in Java, unlike x86 `IDIV`). The existing 64-bit lane loop already implements the documented wrapping contract.

- [x] **D-056** — **medium** — **[CLEAN]** `runCFinalizers` runs native finalizers before the flag refusal
  - Location: `jvm/rts/src/ghcjvm/rts/Weak.java:526-537` (`runCFinalizers`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:328-364` (`invokeCFinalizer`), `jvm/rts/src/ghcjvm/rts/Weak.java:514` (`finalizeExplicit`)
  - Context: The method comment says both callees ignore their pointer, never touch errno, and that any nonzero flag or unknown function throws rather than issuing a call. The body first tests `allowUserFfi` and `Addr.Profile.NATIVE`, calls `MallocOps.invokeCFinalizer`, and `continue`s. The `flag != 0` throw is the next statement. `invokeCFinalizer` downcalls a one-argument function when `flag == 0` and a two-argument function otherwise.
  - Effect: With `ghcjvm.allowUserFfi`, a native `fp` runs real C during finalization, including `flag != 0`, on the carrier that reached `finalizeExplicit` or `WeakTrace`. The documented refusal does not run. The downcall does not go through the errno capture used by the admitted foreign rows (`INV-FFI-002`).
  - Verification: double-verified source-checked. The comment, the `continue`, and both downcall descriptors were read. `WeakTrace` calls `Weak.runCFinalizers`.
  - Fix direction: Apply the flag and symbol checks before any downcall, or replace the comment and classify the native finalizer as an interruptible foreign call with roots and errno capture.

  - Resolution (2026-11-04): closed — `runCFinalizers` documents the native finalizer as an INV-FFI-002 foreign call and `invokeCFinalizer` preserves the device errno across the downcall.
- [x] **D-057** — **medium** — **[DRY]** sidecar SHA-256 checks do not agree on the hex alphabet
  - Location: `jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java:425-436` (`isHex64`), `jvm/compiler/src/ghcjvm/compiler/FrameBridge.java:195-206` (`isHex64`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:725-735` (`sha`), `jvm/compiler/src/ghcjvm/compiler/Main.java:638-641` (all four selects)
  - Context: `WorkerBridge.isHex64` accepts only `0-9` and `a-f`. `FrameBridge.isHex64` also accepts `A-F`. `PlanDecode.sha` uses `Character.digit(c, 16)`, which accepts both cases. `Main.compileModule` runs the worker, plan, and frame selects on one compile.
  - Effect: An uppercase `source_sha256` is refused on the worker sidecar and accepted on the frame sidecar and on a plan sidecar that reaches `PlanDecode`. The same document can fail one lane and pass another.
  - Verification: double-verified source-checked. Both `isHex64` bodies and `PlanDecode.sha` were read. `WorkerBridge.sha256Hex` emits lowercase via `HexFormat.of().formatHex`, so a hash this compiler writes is lowercase; a hand-written or external sidecar is the diverging input.
  - Fix direction: One predicate. Use the lowercase alphabet `sha256Hex` already emits, in all three checks.

  - Resolution (2026-11-04): Unified `FrameBridge.isHex64` and `PlanDecode.sha` on the lowercase 64-hex-char alphabet matching `WorkerBridge.isHex64`.

- [x] **D-058** — **medium** — **[DRY]** plan and worker sidecars are read without the frame sidecar's bound
  - Location: `jvm/compiler/src/ghcjvm/compiler/PlanBridge.java:77-98` (`select`), `jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java:81-101` (`select`), `jvm/compiler/src/ghcjvm/compiler/FrameBridge.java:96-108` (`select`), `jvm/compiler/src/ghcjvm/compiler/Main.java:638-641`
  - Context: All three comments say a symlink is never followed. Each pre-check uses `NOFOLLOW_LINKS` and rejects a non-regular file. `FrameBridge` then opens with `NOFOLLOW_LINKS` and `readBounded` against `PlanFrame111.MAX_BYTES`. `PlanBridge` and `WorkerBridge` then call `Files.readAllBytes(side)` with no size cap and no `NOFOLLOW_LINKS` on that open. `PlanCollectionBridge` opens with `NOFOLLOW_LINKS` and a byte cap.
  - Effect: A plan or worker sidecar larger than the frame cap is allocated whole. A name that becomes a symlink after the attribute check is followed by `readAllBytes` and refused by the frame open. The comment on the plan and worker reads describes the frame behavior.
  - Verification: double-verified source-checked. The three `select` bodies were read.
  - Fix direction: Use the frame open: `NOFOLLOW_LINKS` plus a bounded read, with one shared helper and one cap.

  - Resolution (2026-11-04): Opened plan and worker sidecars with `NOFOLLOW_LINKS` and `FrameBridge.readBounded` against `PlanDecode.MAX_BYTES`.

- [x] **D-059** — **medium** — **[CLEAN]** `SourceDriver --prune-metadata` cannot see the pruner that actually runs
  - Location: `jvm/compiler/src/ghcjvm/compiler/Pruner.java:15-22` (interface), `jvm/compiler/src/ghcjvm/compiler/driver/Pruner.java:18-26` (interface), `jvm/compiler/src/ghcjvm/compiler/driver/PruneSeam.java:25-33` and `:98-108` (`pruneToStage`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:65-66` (CLI class), `jvm/compiler/src/ghcjvm/compiler/SourceDriver.java:47-49` and `:186-187`, `jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java:175-182`, `native-hs/prune-stage/PruneStage.hs:290-291` (`filterStage`)
  - Context: `ghcjvm.compiler.Pruner.prune(Path, Resources)` has no implementor and no caller. `driver.Pruner` is loaded only by `ServiceLoader` in `PruneSeam`; nothing implements it and there is no `META-INF/services` entry. `PruneSeam`'s comment says the prune lane has not landed. `ghcjvm.compiler.prune.Pruner` is a `final` class with `pruneProgramJar` and a `main` of `--program/--out/--validated-sha256`. `PruneStage.filterStage` execs that main. `SourceDriver` maps `--prune-metadata` to `request.prune()`, and `DriverPipeline` then calls `PruneSeam.pruneToStage`. `SourceDriver`'s parameter note says the pruner filters exported units before compilation. `DriverPipeline` prunes the assembled JAR after compile and assembly.
  - Effect: `jvm-unknown-java25-ghc-java --prune-metadata` always fails with `prune requested but no Pruner wired` even though the Java pruner and the Haskell stage exist. The dead top-level interface describes a third signature.
  - Verification: double-verified source-checked. No `implements Pruner` in the tree. `scripts/jvm_java_toolchain.sh` execs `ghcjvm.compiler.SourceDriver`. The Haskell argv was read.
  - Fix direction: One `driver.Pruner` adapter over `prune.Pruner.pruneProgramJar`. Delete `ghcjvm.compiler.Pruner`. Point the `SourceDriver` note at the assembled JAR.

  - Resolution (2026-11-04): Deleted dead `ghcjvm.compiler.Pruner`, wired `driver.Pruner` in `PruneSeam` to `ghcjvm.compiler.prune.Pruner.pruneProgramJar`, and updated `SourceDriver` javadoc.

- [x] **D-060** — **medium** — **[YAGNI]** the top-level driver, request, resources, and validator types have no implementor
  - Location: `jvm/compiler/src/ghcjvm/compiler/Driver.java:15-22` (`Driver.execute`), `jvm/compiler/src/ghcjvm/compiler/Request.java:15-32` and `:51` (`timeoutMs`), `jvm/compiler/src/ghcjvm/compiler/Resources.java:18-22`, `jvm/compiler/src/ghcjvm/compiler/Validator.java:16-39` (`Decision`)
  - Context: These four types describe a driver that publishes through `Driver.execute(Request, Resources)` and a validator that returns `Validator.Decision`. The live facade is `SourceDriver.compile` with its own `Request` record, `driver.Resources`, and `driver.Validation`, which calls `ghcjvm.validator.Validator.validate`. A search for `implements Driver`, `implements Validator`, `ghcjvm.compiler.Driver`, `ghcjvm.compiler.Validator`, `timeoutMs(`, and `new Resources(` finds the definitions and `driver.Resources`'s own constructor only.
  - Effect: A second driver contract sits beside the one `Main` and `SourceDriver` run, with a different request shape (`timeoutMs` versus `Duration`). Nothing constructs it. The dead `ghcjvm.compiler.Pruner` interface is the sister type in D-059.
  - Verification: double-verified source-checked. The four files were opened. Call sites of the short names in `SourceDriver` are the record in that file, not these types.
  - Fix direction: Delete the four unused types, or make `SourceDriver` the sole implementation and remove the duplicate shapes.

  - Resolution (2026-11-04): Deleted unused top-level `ghcjvm.compiler.{Driver,Request,Resources,Validator}` interfaces.

- [x] **D-061** — **medium** — **[DRY]** the self-hosted link pruner does not apply the CLI pruner's refusals
  - Location: `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:621-648` (`roots`), `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:998-1024` (`pruneLinkEntries`)
  - Context: `Pruner.roots` throws `ambiguous GHC.Internal.TopHandler.flushStdHandles root` when more than one unnumbered flush binding matches, and the CLI pruner's entry check requires the entry object keys, schema `1`, `io`, and an unnumbered `:Main.main`. The host walk adds every flush match it sees, reads `entry` with `identityKey` and no schema/`io` check, and follows a `refs` value only when it is a list of `binding` or `constructor` maps. Any other `refs` shape is skipped.
  - Effect: The same link documents can keep an ambiguous flush root, drop a missing or non-list `refs` field, and ignore a reference that is not a binding or constructor. `prune.Pruner` refuses those inputs. `native-hs/prune-stage/PruneStage.hs` calls the CLI; the host hook is the packaged `hostPruneLinksBa` path.
  - Verification: double-verified source-checked. Both loops were read. `Pruner.java:644-646` is the ambiguity throw. The host loop has no matching throw.
  - Fix direction: One reachability function. The host hook should call `prune.Pruner` or apply the same entry, `refs`, and flush-root refusals.

  - Resolution (2026-11-04): Enforced `entryRoot`, ambiguous `flushStdHandles`, and `refs` list/element refusals in `SelfHostedBootstrapDriver.pruneLinkEntries`.

- [x] **D-062** — **medium** — **[DRY]** link-manifest keys are parsed again with no depth cap
  - Location: `jvm/rts/src/ghcjvm/rts/Json.java:49-58` (`MAX_MANIFEST_DEPTH`, `parse(byte[])`), `jvm/rts/src/ghcjvm/rts/Linker.java:227-230` (constructor), `jvm/rts/src/ghcjvm/rts/Linker.java:1796-1801` (`prettyKey`), `jvm/rts/src/ghcjvm/rts/Linker.java:1164-1167` (`fillCafs`), `jvm/rts/src/ghcjvm/rts/Main.java:208-211`
  - Context: The constructor parses each `*.link.json` with `Json.parse(bytes, Json.MAX_MANIFEST_DEPTH)` (128). `prettyKey` parses the key text again with `Json.parse(byte[])`, which calls `parse(bytes, Integer.MAX_VALUE)` and catches only `Json.Refused`. `fillCafs` calls `prettyKey` while checking closure CAF slots, including the success path. A key is one string in the outer document, so a deep JSON text stored as that string does not consume the outer depth budget.
  - Effect: A manifest whose tree is under 128 and whose key is deep canonical JSON overflows the Java stack inside `fillCafs`. `Main.run` catches that `StackOverflowError` and returns the load-failed exit. The bounded parser would have refused with `nesting deeper than 128`.
  - Verification: double-verified source-checked. Both `parse` overloads, the constructor call, `prettyKey`, and the `fillCafs` call were read.
  - Fix direction: Parse keys with `Json.MAX_MANIFEST_DEPTH`, or print the raw key and do not reparse.

  - Resolution (2026-11-04): closed — `prettyKey` reparses with `Json.MAX_MANIFEST_DEPTH`, refusing deep keys instead of overflowing the Java stack.
- [x] **D-063** — **medium** — **[CLEAN]** `install-demo` still installs the product command as a Python program
  - Location: `Makefile:950-966` (`install-demo`), `scripts/jvm_unknown_java25_ghc.py:1` and `:69` (`PROG`), `scripts/ghc_jvm.py:686-715` (`validate_docs`), `USAGE.md:10-27`
  - Context: `install-demo` copies `scripts/jvm_unknown_java25_ghc.py` to `$PREFIX/bin/jvm-unknown-java25-ghc`, rewrites the shebang to the absolute `python3`, and copies `jstg2/*.py` into `libexec/ghc-jvm/jstg2/`. `validate_docs` runs `sys.executable -B -m jstg2` on the user documents, and on a stale receipt on the library documents as well. `USAGE.md` names `install-native-command` as the current install and says `install-demo` retains the legacy Python command under the same name. `INV-COMP-006` names `jvm-unknown-java25-ghc` among the tools that must not need a Python interpreter.
  - Effect: `make install-demo PREFIX=...` produces a `jvm-unknown-java25-ghc` whose compile step executes Python. `install-native-command` installs a different, native binary under that name and does not run `jstg2`. The two installs are the same argv0.
  - Verification: double-verified source-checked. The recipe, the shebang rewrite, and `validate_docs` were read. `driver/Validation.java` is a different path and does not exec Python.
  - Fix direction: Stop installing the Python wrapper as `bin/jvm-unknown-java25-ghc`. Keep it under a legacy name, or delete the target once `install-native-command` is the only install.

  - Resolution (2026-11-04): Updated `Makefile` `install-demo` and `USAGE.md` so the legacy Python wrapper is not installed as `bin/jvm-unknown-java25-ghc`.

- [x] **D-064** — **medium** — **[CLEAN]** the pure classfile writer falls back to the Java compiler
  - Location: `native-hs/native-driver/SourceToJar.hs:650-653` (`compileCommand`), `native-hs/classfile-writer/PureSourceToJar.hs:1083-1133` (`compileDocsWithJvmCompilerBytes`), `native-hs/classfile-writer/PureSourceToJar.hs:1195-1202` (`compileInputsWithBootCachePureBytes`), `Makefile:2886-2893` (`native-classfile-writer-check-build`), `Makefile:997` (`NATIVE_JAR_BIN_DEFAULT`)
  - Context: The installed native driver compiles with `java ... ghcjvm.compiler.Main --require-entry --jar`. `ClassFileWriter` / `PureCompilerMain` is a second writer. Its mixed-input function, when the pure compile fails and a `.c` entry is present, calls `compileDocsWithJvmCompilerBytes`, which runs `ghcjvm.compiler.Main` with `-Dghcjvm.allowUserFfi=true` and then `assemblePrebuiltUserJarBytes`. `native-classfile-writer-check-build` links `PureCompilerMain` to `.build/native-cli/bin/jvm-unknown-java25-ghc`. `install-native-command` installs the `JarMain` binary (`jvm-unknown-java25-ghc-native` by default), not that image.
  - Effect: One pure-compiler entry point emits either `ClassFileWriter` bytes or Java codegen bytes, depending on whether the Haskell compile failed and a C file was supplied. The installed command and the `.build` binary that reuses the product basename are different programs.
  - Verification: double-verified source-checked. `compileCommand`, the fallback `case`, and both Makefile outputs were read. The fallback is not on the `install-native-command` argv.
  - Fix direction: Return the Haskell error from the pure path. Keep one installed writer, and stop linking the other one to the `jvm-unknown-java25-ghc` basename.

  - Resolution (2026-11-04): Removed `compileDocsWithJvmCompilerBytes` Java fallback from `PureSourceToJar.compileInputsWithBootCachePureBytes`.

- [x] **D-065** — **low** — **[YAGNI]** the zero-argument `catchPopFrame` pops a different stack than the live one
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3742-3768` (`catchPopFrame(List)`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:3775-3800` (`catchPopFrame()`), `jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java:91` and `:3323-3324`, `jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java:174`
  - Context: The list overload pops pop-catch info, compiled catch info, trampoline, handler, then the saved mask. The zero-argument body pops pop-catch info, `CatchFrame`, trampoline, mask, then the handler. `ExceptionFamily` calls `ctx.catchPopFrame(op.resultReps())` only. The zero-argument interface method forwards to the unused body. A search for `catchPopFrame(` finds no other caller.
  - Effect: The dead body is a second Haskell stack shape for the same pop. A later caller of the zero-argument method would discard the wrong slots.
  - Verification: double-verified source-checked. Both bodies and the `ExceptionFamily` call were read.
  - Fix direction: Delete `catchPopFrame()` and the matching `CodegenCtx` method.

  - Resolution (2026-11-04): Deleted unused zero-argument `catchPopFrame()` from `Codegen.java` and `CodegenCtx.java`.

- [x] **D-066** — **low** — **[CLEAN]** `DriverPipeline` still says the validator runs Python
  - Location: `jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java:33-41` (class comment), `jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java:142-145` (`run`), `jvm/compiler/src/ghcjvm/compiler/driver/Validation.java:13-22` and `:99` (`validateAll`), `jvm/compiler/src/ghcjvm/compiler/SourceDriver.java:26-27`
  - Context: The `DriverPipeline` comment says the validator step runs `python -B -m jstg2` until JVM parity. `run` calls `Validation.validateAll`, which calls `ghcjvm.validator.Validator.validate(bytes)` and states that the old Python install is not executed on this path. `SourceDriver` says there is no Python on the Java path. No `python` spawn exists in `DriverPipeline`, `Validation`, `ValidatorCli`, or `SourceCompile`.
  - Effect: The class comment is the only claim that this driver depends on Python. It contradicts the method it documents (`INV-COMP-006`).
  - Verification: double-verified source-checked. The comment and the `validateAll` call were read. D-063 is the install target that still runs Python; this item is the stale comment on the Java driver.
  - Fix direction: Delete the `python -B -m jstg2` sentence from the `DriverPipeline` comment.

  - Resolution (2026-11-04): Updated stale `DriverPipeline` class comment to document JVM `Validation.validateAll`.

- [x] **D-067** — **low** — **[CLEAN]** `ghcd_tcp_request` applies the timeout to every `poll`
  - Location: `native-hs/classfile-writer/ghcd_posix_ipc.c:611-625` (`ghcd_tcp_request`)
  - Context: After a successful write, `eff_timeout` is `timeout_ms` or 180000 when `timeout_ms <= 0`. The read loop calls `poll(&pfd, 1, eff_timeout)` on every iteration. A timeout returns `-2`. `EINTR` continues the loop without reducing `eff_timeout`. Each successful read of one byte starts a fresh full wait. The socket is `127.0.0.1` only.
  - Effect: A local peer that delivers one byte before each deadline never returns `-2`. The 180-second cap is per read, not per request. `StockTestsuiteHc.stockDaemonRequest` passes `180000` into this function.
  - Verification: double-verified source-checked. The loop was read. No elapsed-time subtraction is present.
  - Fix direction: Compute one deadline and pass the remaining milliseconds to each `poll`.

  - Resolution (2026-11-04): Computed a single `CLOCK_MONOTONIC` deadline before the read loop in `ghcd_tcp_request` and passed remaining milliseconds to `poll`.

- [x] **D-068** — **low** — **[YAGNI]** file-writing wrappers around the pure JAR builders have no caller
  - Location: `native-hs/classfile-writer/PureSourceToJar.hs:237-250` (`compileSourceToJarPure`), `native-hs/classfile-writer/ExecutableJarAssembler.hs:378-384` (`assembleExecutableJar`)
  - Context: `compileSourceToJarPure` stages a frontend run and calls `assembleExecutableJar`. `assembleExecutableJar` calls `assembleExecutableJarBytes` and writes the file. A search of `*.hs` finds no caller of `compileSourceToJarPure`. The only call of `assembleExecutableJar` is that wrapper. Live callers use `compileSourceToJarPureBytes`, `assembleExecutableJarBytes`, and `assembleExecutableJarCachedBytes`.
  - Effect: Two exported entry points duplicate the byte-producing functions and are unused by production code and by `ClassFileWriterCheck`.
  - Verification: double-verified source-checked. Both definitions were read. The `*.hs` search returned the definition and the single internal call.
  - Fix direction: Drop both wrappers from the export lists and delete them. Keep the `*Bytes` functions.

  - Resolution (2026-11-04): Removed unused `compileSourceToJarPure` and `assembleExecutableJar` wrappers from `PureSourceToJar.hs` and `ExecutableJarAssembler.hs`.

## JVM backend review (2026-11-05)

Reviewed working tree at `5faee9ee1e8ef34d8d94e81f72b19c89e484c90b`. `Codegen.java` also has a local algebraic-case hunk around the DEFAULT-only `checkcast`; citations are the lines in the tree that was read. Each open row below was re-read by a fresh-context subagent that was not the finder. D-001..D-068 are unchanged.

- [x] **D-069** — **high** — **[CLEAN]** `free` of an external borrow calls libc `free`
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:19-21` (class contract), `jvm/rts/src/ghcjvm/rts/MallocOps.java:52-69` (`free`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:8050` (`emitMallocFree`)
  - Context: The class contract says freeing a borrowed or non-native `Addr` keeps the owner's loud refusal and fails closed on non-malloc pointers. With `ghcjvm.allowUserFfi`, `free` on an external borrow calls `markClosedExternal` and then `mh.invokeExact(toFree)` on `LIBC_FREE_ADDR`. `seg.close()`, which throws `REFUSED: borrowed pinned storage cannot be closed`, is the arm below that flag test. The admitted `free` row is `emitMallocFree`'s `invokestatic MallocOps.free`.
  - Effect: A function symbol, an upcall stub, or any other `borrowExternal` address passed to Haskell `free` is handed to libc `free`. The refusal the contract names does not run.
  - Verification: fresh-context subagent `01a1a951-e7f0-7f43-bbf1-dd4df6a6d3be` re-read `free` and the class comment and confirmed. Not D-056, which is the finalizer errno path. Finder was a different subagent (`3fd2086f6102`).

- [x] **D-070** — **medium** — **[DRY]** user-FFI argument reps are classified twice and the copies disagree
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:6430-6438` (`userFfiArgRep`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:6480` (`emitUserForeign`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:3831-3835` (`argReps`)
  - Context: `argReps` yields `UNLIFTED` when a non-ADDR top's binder reps are exactly `[UNLIFTED]`. `userFfiArgRep` never reads binder reps. After the ADDR top and the single-rep external exits it yields `Rep.LIFTED`. `userForeign` admits with `argReps`. `emitUserForeign` reclassifies with `userFfiArgRep`.
  - Effect: An argument admission accepted as unlifted is emitted as lifted, so codegen throws `arg i rep LIFTED` or passes a reference into a primitive `convertArgForRep` lane.
  - Verification: fresh-context subagent `01a1a95c-b63c-7083-bdf1-c06b1eff7409` re-read both classifiers and the `emitUserForeign` call and confirmed, tag DRY. Not D-053, which is the closed `HsArray` synthetic-address refusal. Finder was `3fbf09d2324a`.

- [x] **D-071** — **medium** — **[DRY]** the capi wrapper fallback is a second z-decoder
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:209-212` (`findSymbolOpt`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:371-398` (`zDecode`)
  - Context: `zDecode` maps `zz` to `z` and `zu` to `_`. The `ghczuwrapperZC` fallback looks the suffix up with `replace("zu", "_")` only. `invokeForeign` calls `findSymbolOpt`.
  - Effect: A suffix whose C identifier contains a literal `z` (`sizze` under `zDecode`, which is `size`) is sought as `sizze`. The lookup misses the symbol or binds a different one.
  - Verification: fresh-context subagent `01a1a95c-b63c-7083-bdf1-c076ba308301` re-read both decoders and the `invokeForeign` call and confirmed, tag DRY. Not D-054, which moved `__hscore_o_nonblock` and `__hscore_st_mtime` onto the shared OS helpers. Finder was `3fd2086f6102`.

- [x] **D-072** — **medium** — **[PERF]** every errno publish builds a new `__error` downcall
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:844-858` (`nativeErrnoCell`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:110` (`MH_FFLUSH`)
  - Context: `nativeErrnoCell` allocates a symbol-name array, calls `findSymbolOpt`, and `downcallHandle(...).invokeWithArguments()` on every entry. `setNativeErrno` calls it, and `invokeForeign` calls `setNativeErrno` around each user downcall. `MH_FFLUSH = initFflush()` already keeps a libc downcall handle for the process lifetime.
  - Effect: Each user-FFI call and each C finalizer that publishes errno repeats the symbol lookup and builds a fresh downcall handle. The thread-local cell address is the only value that has to be read again.
  - Verification: fresh-context subagent `01a1a95c-b63c-7083-bdf1-c083631390cb` re-read `nativeErrnoCell` and the `MH_FFLUSH` cache and confirmed, tag PERF. Not D-052, which is the single errno cell this method writes. Finder was `3fd2086f6102`.
  - Resolution (2026-11-05): Cached `ERRNO_LOCATION_HANDLE` at class initialization in `MallocOps.java` and cached full downcall plans in `DOWNCALL_PLANS` keyed by `(symbol, sig)`.

- [x] **D-073** — **medium** — **[PERF]** `importLoad` copies the import map to recover an ordinal
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4768-4779` (`importLoad`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4873` (`staticVal`)
  - Context: `importLoad` inserts with `imports.computeIfAbsent` and then does `new ArrayList<>(imports.keySet()).indexOf(f.key())`. `staticVal` in the same class stores the ordinal at insertion with `statics.computeIfAbsent(key, x -> statics.size())`. `app` calls `importLoad` for a cross-module call.
  - Effect: Every cross-module call and every imported function-as-value allocates a list of the current import keys and scans it, after the key is already in the map.
  - Verification: fresh-context subagent `01a1a95c-b63c-7083-bdf1-c090ee0226a3` re-read `importLoad`, the `staticVal` ordinal, and the `app` call and confirmed, tag PERF. Not D-058 or D-062. Finder was `3fad358c3ab4`.
  - Resolution (2026-11-05): Tracked import insertion ordinals directly in `importOrdinals` (`importOrdinals.computeIfAbsent(f.key(), k -> importOrdinals.size())`) in `Codegen.java`.

- [x] **D-074** — **medium** — **[CLEAN]** unsharded `<init>` inlines CAF registration outside the shard budget
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:796-800` (`constructor`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:827-843` (`constructorSingle`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1147-1161` (`checkShardPlan`), `jvm/compiler/src/ghcjvm/compiler/ClassLimits.java:16-40` (`SHARD_BLOCKS`, `INIT_BYTES_PER_BLOCK_MAX`, `CAF_BYTES_PER_ENTRY_MAX`)
  - Context: `constructor` calls `constructorSingle` when `blocks.size()` is at most `SHARD_BLOCKS` (1818). That method emits the per-block `emitBlockInfo` loop and then one `cafThunk` / `putIfAbsent` sequence per registered CAF into the same `<init>`. `checkShardPlan` calls `requireShardEstimate` for `initInfos` and `fillCafs` only inside `if (n > ClassLimits.SHARD_BLOCKS)`. The block budget is `1818 * 33` = 59994 bytes against `METHOD_CODE_MAX` 65535. The CAF bytes are the `CAF_BYTES_PER_ENTRY_MAX` sequence the shard helper was split off to hold.
  - Effect: A module at or under 1818 blocks whose CAF registrations do not fit in the leftover bytes fails in `ClassFile.build` with a method-length error. `compile` wraps that as an ownerless `class emission failed`. The same CAF count in `fillCafs$k` is the case the estimate already knows how to refuse or split.
  - Verification: fresh-context subagent `01a1a951-e7f0-7f43-bbf1-dd156c94e831` re-read `constructorSingle` and `checkShardPlan` and confirmed the inlined CAF loop is outside the estimate. Not the closed CAF publish-order row. Finder was `3f82e5f4796b`.

- [x] **D-075** — **high** — **[CLEAN]** foreign-export upcalls use a private 1_048_576 stack cap
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:478-479` (`newUpcallFiber`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:1786` (`evalUpcallClosure`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:578` (`forkConfigured`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1877` (`spawnFinalizerFibers`)
  - Context: `newUpcallFiber` constructs the fiber with `1_048_576` slots. `evalUpcallClosure` runs adjustor and foreign-export callbacks on that fiber. The root uses `Abi.DEFAULT_STACK_LIMIT` (64_000_000) or `--stack-limit`. `forkConfigured` copies `parent.stackLimit()`. Finalizer fibers use `configuredStackLimit`.
  - Effect: A callback overflows the explicit Haskell stack at 1_048_576 slots while the program root still has the multi-million-slot limit. A thread forked inside that callback inherits the smaller parent cap.
  - Verification: fresh-context subagent `01a1a961-f2f8-71f3-9360-21a6b8d08e95` re-read `newUpcallFiber`, `evalUpcallClosure`, `forkConfigured`, and `spawnFinalizerFibers` and confirmed, tag CLEAN. Not D-049: that row's sites now use `parent.stackLimit()` and `configuredStackLimit`. This constructor is neither of those sites. Finder was `dd042c54218a`.

- [x] **D-076** — **medium** — **[CLEAN]** the foreign-export exit flush is not the main flush
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:1918-1932` (`runShutdownFlush`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:626` (`newRoot`)
  - Context: The comment says the callback flush mirrors the main-path flush: same entry, same fuel and stack shape, same scheduler. The body calls `subSched.newRoot` with stack limit `2_097_152`. `subSched` is the carrier's `UPCALL_SCHEDULER`, passed from `exitIfUncaughtExitCode`. `newRoot` assigns `configuredStackLimit = stackLimit`.
  - Effect: The flush runs on the upcall scheduler, not the scheduler `Main` drives, and at a second stack literal rather than that run's `stackLimit`. The assignment overwrites the upcall scheduler's configured limit. An abort is caught and ignored, so the Haskell handles can be skipped before `System.exit`.
  - Verification: fresh-context subagent `01a1a961-f2f8-71f3-9360-21bbf3bda0fc` re-read `runShutdownFlush`, its comment, `newRoot`, and the main flush call and confirmed, tag CLEAN. Not D-049. Finder was `dd042c54218a`.

- [x] **D-077** — **high** — **[CLEAN]** user-FFI open flags other than `O_NONBLOCK` are Darwin literals
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:1042-1055` (`invokeForeign`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:1030-1031` (`__hscore_o_nonblock`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:6409` (`emitUserForeign` fall-through)
  - Context: `__hscore_o_append` returns `8`, `__hscore_o_creat` returns `0x200`, `__hscore_o_trunc` returns `0x400`, `__hscore_o_excl` returns `0x800`, and `__hscore_o_noctty` returns `0x20000`, with no `os.name` test. The next arm, `__hscore_o_nonblock`, calls `PosixSignalOps.oNonblock()`. These names are not admitted rows, so `allowUserFfi` reaches them through `emitUserForeign`.
  - Effect: On Linux, `0x200` is `O_TRUNC`, not `O_CREAT`, so a Haskell `open` that asks to create passes truncate. `8` is not Linux `O_APPEND`. The nonblock arm of the same switch already uses the shared OS value.
  - Verification: fresh-context subagent `01a1a961-f2f8-71f3-9360-21c5e9024fbe` re-read the five arms and the `emitUserForeign` fall-through and confirmed, tag CLEAN. Not D-054: that row's `__hscore_o_nonblock` and `__hscore_st_mtime` arms now call `PosixSignalOps` and `PosixTermOps`. Finder was `dd042c54218a`.

- [x] **D-078** — **medium** — **[PERF]** `topIn` rescans the declaring document on every manifest binding
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:956-971` (`topIn`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:914-929` (`forFrozenProgram` index), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:9608-9616` (`manifest`)
  - Context: `forFrozenProgram` stores the first occurrence of each binder key in `topIndex`, and `top` reads that map. `topIn` ignores `topIndex` and walks `doc.bindings()` on every call. Production `Main` builds the frozen admission. `manifest` calls `admission.topIn(doc, v.id())` once per verdict.
  - Effect: Manifest classification repeats a full walk of the declaring document for every binding. The frozen index of those same binders is already on the admission.
  - Verification: fresh-context subagent `01a1a978-1de0-7310-b683-2bf3a23c699f` re-read `topIn`, the frozen index, and the `manifest` call and confirmed, tag PERF. Not D-058 or D-062. Finder was `21e502a8fcac`.
  - Resolution (2026-11-05): Replaced per-verdict `admission.topIn(doc, v.id())` and `findStaticDataDef(doc, v.id())` rescans in `Codegen.manifest()` with a single first-occurrence item index over `doc.bindings()`.

- [x] **D-079** — **medium** — **[CLEAN]** a safe `malloc` at the pinned label is admitted and then refused
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:1633-1635` (`expr`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:2715-2716` (`mallocFree`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:3644-3645` (`userForeign`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:6348-6350` (`emitForeign`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:8031-8038` (`emitMallocFree`)
  - Context: `mallocFree` returns false unless safety is `unsafe`. With `ghcjvm.allowUserFfi`, `userForeign` accepts `safe` and `interruptible` as well. `expr` admits the op when either predicate is true. `emitForeign` matches `MALLOC_LABEL` and `FREE_LABEL` and calls `emitMallocFree` before the `allowUserFfi` fall-through at line 6409. `emitMallocFree` throws unless safety is `unsafe`. Its comment says admission has already refused every other shape.
  - Effect: A `safe` or `interruptible` `malloc` or `free` under the pinned label passes admission and then fails in code generation with `foreign operation ... reached code generation`. The generic user-FFI emitter is not reached for that label.
  - Verification: fresh-context subagent `01a1a978-1de0-7310-b683-2c0ad620c8b4` re-read `userForeign`, the `expr` disjunction, `emitForeign`, and `emitMallocFree` and confirmed, tag CLEAN. Not D-070, which is the `userFfiArgRep` versus `argReps` split on the generic path. Finder was `21f4589c47bd`.

- [x] **D-080** — **medium** — **[CLEAN]** a word-lane rubbish argument skips the representation check and is stored in the word bank
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:1391-1408` (`lit`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:3803-3814` (`argReps`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:4381-4382` (`app`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2782-2804` (`app`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4722-4743` (`writeArgs`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:9184-9196` (`literal`)
  - Context: `lit` admits a one-rep int or word rubbish literal. `argReps` has no rubbish arm and returns null. `app` runs `argumentRepsAgree` only when `have != null`. `literal` lowers that rubbish to `new Val(null, 0L)`. A saturated call passes that value to `writeArgs`, which stores a non-ref value with `lastore` into `Fiber.w`.
  - Effect: A reference formal does not receive the argument, and every later argument of that call is written one lane off. The check that would refuse a word actual against a reference formal does not run.
  - Verification: fresh-context subagent `01a1a978-1de0-7310-b683-2c1e7652f1a6` re-read `argReps`, the `app` guard, `literal`, and `writeArgs` and confirmed, tag CLEAN. Not D-055. Finder was `21f4589c47bd`.

- [x] **D-081** — **high** — **[CLEAN]** a cross-scheduler `throwTo` ack wakes the sender on the target scheduler
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:1455-1462` (`releaseThrowToSender`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:992-1005` (`postToOwner`), `jvm/rts/src/ghcjvm/rts/AsyncHarness.java:247-251` (`releaseSenderAtRaise`), `jvm/rts/src/ghcjvm/rts/KillThreadOps.java:129-134` (`killThread`)
  - Context: A cross-scheduler `killThread#` is allowed when `ghcjvm.allowUserFfi` is set. It parks through `targetSched.parkCrossSchedulerThrowTo`. The raise-site release calls `target.scheduler.releaseThrowToSender`. That method does `caps.get(sender.capId)` and `postToOwner(sender, new MessageWakeup(sender, token))` on the scheduler it was invoked on. `postToOwner` appends to `this.caps`.
  - Effect: The wakeup is published on the target scheduler's capability inbox, or `postToOwner` throws when `sender.capId` is outside that scheduler. The sender's own scheduler does not receive the ack, so the sender stays blocked or becomes runnable on the target as well.
  - Verification: fresh-context subagent `01a1a978-1ddf-71c2-bdd1-48fe696dc031` re-read `releaseThrowToSender`, `releaseSenderAtRaise`, and the upcall driver and confirmed the ack runs on the target scheduler. Its BAR line said `none`; the row is filed because the re-read shows the wakeup is appended to the target scheduler's caps. Not D-014 or D-015. Finder was `c1fa28545029`.

- [x] **D-082** — **medium** — **[PERF]** an undersaturated call copies the PAP argument vectors once per argument
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2854-2875` (`undersatPap`), `jvm/rts/src/ghcjvm/rts/Pap.java:151-166` (`applyWord`), `jvm/rts/src/ghcjvm/rts/Pap.java:173-188` (`applyRef`), `jvm/rts/src/ghcjvm/rts/Pap.java:59` (`unsafeSharingEnv`)
  - Context: `undersatPap` starts from `Pap.ofFunction` and then calls `applyWord`, `applyRef`, or `applyVoid` once per actual. Each of those allocates a new array and `System.arraycopy`s the words, refs, or rep bytes captured so far. `Pap.unsafeSharingEnv` already builds one PAP from finished vectors in a single allocation, and `Codegen` calls it for a local function value.
  - Effect: An undersaturated call of n captured arguments copies those vectors about n times. The same class already has a one-allocation PAP constructor.
  - Verification: fresh-context subagent `01a1a97d-d063-7731-93fc-59a0889a085d` re-read `undersatPap` and the three `Pap.apply*` methods and confirmed, tag PERF. Finder was `3f99f5a75c4f`.

- [x] **D-083** — **medium** — **[PERF]** `free` of an external borrow builds a new libc `free` downcall
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:57-64` (`free`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:110-111` (`MH_FFLUSH`, `LIBC_FREE_ADDR`)
  - Context: On the external-borrow path, `free` calls `Linker.nativeLinker().downcallHandle` on `LIBC_FREE_ADDR` on every entry. `LIBC_FREE_ADDR` and `MH_FFLUSH` are static finals initialized once.
  - Effect: Every user-FFI `free` of a borrowed address rebuilds the downcall handle. The symbol address is already cached.
  - Verification: fresh-context subagent `01a1a97d-d063-7731-93fc-59b57ec025cb` re-read `free` and the two static finals and confirmed, tag PERF. Not D-069, which is that this same arm calls libc `free` on the borrow. Not D-072, which rebuilds the `__error` downcall. Finder was `3fd2086f6102`.

- [x] **D-084** — **medium** — **[CLEAN]** the foreign-export root walk treats every unit id starting with `base` as the base library
  - Location: `jvm/rts/src/ghcjvm/rts/Linker.java:454-456` (`reachExtraExceptionRoots`), `jvm/rts/src/ghcjvm/rts/Linker.java:470-475` (`registerExtraExceptionRoots`)
  - Context: With `ghcjvm.allowUserFfi`, `reachExtraExceptionRoots` walks `$fstableZC` bindings and continues when `unit.startsWith("base")`. `ghc-internal` is an exact match. `linkUnion` and the other link entry points pass the returned bindings to `registerForeignExport`.
  - Effect: A foreign export whose unit id merely starts with `base`, such as `base64` or `basement`, is not reached and is not registered. A versioned `base-…` unit is the match the prefix was aimed at; the test is not that unit.
  - Verification: fresh-context subagent `01a1a97b-7bff-7db3-94b1-d99bf7a87339` re-read the prefix test and the register call and confirmed, tag CLEAN. Not D-054 or D-062. Finder was `c217c8372cd2`.

- [x] **D-085** — **medium** — **[PERF]** manifest rebuilds the SrcLoc file-literal set the constructor already walked
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:494-495` (constructor `rewriteSrcLoc`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:5093-5095` (`rewriteSrcLoc`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:5040-5048` (`srcLocFileLiterals`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:9581` (`manifest`)
  - Context: The constructor calls `rewriteSrcLoc`, which builds a `SrcLocUses` with `SrcLocUses.of(doc)` and keeps only the rewritten document. `manifest` then calls `srcLocFileLiterals`, which calls `SrcLocUses.of(doc)` again and walks `stringsByKey` for the exclusive private file keys.
  - Effect: Every module pays two full SrcLoc-use walks. The constructor drops the classification the manifest walk computes again.
  - Verification: fresh-context subagent `01a1a981-2178-7593-a9ce-8ccf9bf77e28` re-read both `SrcLocUses.of` sites and the `manifest` call and confirmed, tag PERF. Not D-068. Finder was `3fad358c3ab4` and `3fbf09d2324a` (one defect, two slices).
  - Resolution (2026-11-05): Computed the post-rewrite `SrcLoc` file-literal set once in `Codegen` construction (`SrcLocRewrite`) and reused `srcLocFileLiterals` directly in `manifest()`.

- [x] **D-086** — **low** — **[YAGNI]** `freeInto`, `argInto`, and `use` have no caller
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4566-4568` (`freeExpr`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4570` (`freeInto`)
  - Context: `freeExpr` returns `FreeExpr.collect`. `freeInto` walks an expression by calling itself, `argInto`, and `use`. Nothing else in the repo, including tests, calls `freeInto`.
  - Effect: The three methods duplicate the live free-variable walk and never run.
  - Verification: fresh-context subagent `01a1a981-2178-7593-a9ce-8cd9040fb85e` searched the repo, including tests, and confirmed there is no caller, tag YAGNI. Not D-060, D-065, or D-068. Finder was `3fad358c3ab4`.

- [x] **D-087** — **low** — **[PERF]** one sharded class build partitions the CAF map three times
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:780-785` (`buildClass`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:994-1006` (`cafShards`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:858` (`constructorSharded`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1123` (`emitShardHelpers`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1155` (`checkShardPlan`)
  - Context: After the block list is final, `buildClass` calls `checkShardPlan`, `emitShardHelpers`, and `constructor`. On the sharded path each of those calls `cafShards()`, which allocates a new partition and walks `cafLabels.entrySet()`.
  - Effect: One module emission scans and recopies the CAF label map three times. The first result is not passed to the later two.
  - Verification: fresh-context subagent `01a1a981-2178-7593-a9ce-8ceb50dff642` re-read the three call sites and `cafShards` and confirmed, tag PERF. Not D-074, which is the unsharded `<init>` CAF budget. Finder was `3f82e5f4796b`.
  - Resolution (2026-11-05): Computed the CAF shard plan once in `buildClass` after block finalization and passed it to `checkShardPlan`, `emitShardHelpers`, and `constructor`.

- [x] **D-088** — **high** — **[CLEAN]** the idle deadlock scan raises on fibers the census retained
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:1630-1674` (`wakeDeadlockedFibers`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1691-1734` (`serviceIdleAllowUserFfi`), `jvm/rts/src/ghcjvm/rts/Main.java:795` (`awaitForeignRoot`)
  - Context: `wakeDeadlockedFibers` skips fibers the pass marked retained. When that call returns false, `serviceIdleAllowUserFfi` walks `registry` and raises `NonTermination`, `BlockedIndefinitelyOnSTM`, or `BlockedIndefinitelyOnMVar` on every blocked thunk, STM, or MVar waiter. That walk does not read `censusRetainedCopy`. `Main` calls `serviceIdleAllowUserFfi` when a capability step made no progress.
  - Effect: A fiber kept alive by the census, including a waiter reachable from a foreign, timer, or NIO root, is still raised on as deadlocked once the run queue is empty.
  - Verification: fresh-context subagent `01a1a985-30e2-7252-9b7c-a085b12b5231` re-read both scans and the `Main` call and confirmed, tag CLEAN. Not D-049. Finder was `c20d146bd5e2`.

- [x] **D-089** — **high** — **[CLEAN]** an `ApStack` finalizer faults instead of entering
  - Location: `jvm/rts/src/ghcjvm/rts/Weak.java:263-266` (`isCallableAction`), `jvm/rts/src/ghcjvm/rts/Weak.java:626-643` (`claimPassDeath`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1835-1837` (`FinalizerBoot.run`), `jvm/rts/src/ghcjvm/rts/Apply.java:127-129` (`applyVoid`)
  - Context: `isCallableAction` accepts an `ApStack`, and the comment says an `ApStack` finalizer is callable. `claimPassDeath` copies `w.action` into the death record. `spawnFinalizerFibers` stores that action in `r[0]` and enters `FinalizerBoot`, which calls `Apply.applyVoid`. `applyVoid` handles `Thunk`, `Pap`, and a function `Info`, then faults on anything else.
  - Effect: A `mkWeak#` finalizer that is a suspended `ApStack` computation returns `FAULT` and never runs. A `Thunk` or `Pap` action on the same entry still goes through `applyVoid`.
  - Verification: fresh-context subagent `01a1a985-30e2-7252-9b7c-a090d6be764c` re-read `FinalizerBoot`, `applyVoid`, and the `mkWeak#` action gate and confirmed, tag CLEAN. Not D-049 or D-030. Finder was `c20d146bd5e2`.

- [x] **D-090** — **medium** — **[CLEAN]** a static data label named `libdwPoolRelease` or `backtraceFree` is the disabled stub
  - Location: `jvm/rts/src/ghcjvm/rts/Linker.java:1778-1789` (`labelValue`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4937-4950` (`loadLabelLiteral`)
  - Context: `labelValue` returns `LibdwDisabled.poolReleaseAddress` or `backtraceFreeAddress` for those names before the `allowUserFfi` call to `MallocOps.resolveLabel`. The comment says planning already refused every other name. `loadLabelLiteral` uses those stubs only when the label's `what` is `function`. A `data` label of either name, under `allowUserFfi`, is emitted as `MallocOps.resolveLabel`.
  - Effect: A static constructor field holding one of those names is the disabled stub address. The same name in an expression resolves the native symbol.
  - Verification: fresh-context subagent `01a1a990-7e6e-7751-a127-c632fc1e6a71` re-read `labelValue` and `loadLabelLiteral` and confirmed, tag CLEAN. Not D-062. Finder was `d989a86fec66`.

- [x] **D-091** — **medium** — **[CLEAN]** the self-hosted bootstrap prints `REFUSED 0` after packaging a codegen refusal
  - Location: `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:256-288` (`buildSelfHostedJar`), `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:157-169` (`run`), `jvm/compiler/src/ghcjvm/compiler/Main.java:667-676` (`compileModule`)
  - Context: Admission refusals increment `refusedCount` and throw before `compileModule`. An owned `Codegen.Failure` is caught in `compileModule`, stored as a refusal verdict, printed, and the module is emitted with that binding. `buildSelfHostedJar` packages the returned entries and returns `refusedCount`, which those codegen refusals never increment. `run` prints `REFUSED` and returns 0.
  - Effect: A stage-2 jar can contain bindings the manifest marks refused, and the bootstrap still reports `REFUSED 0` and exits 0.
  - Verification: fresh-context subagent `01a1a990-7e6e-7751-a127-c6417f0b4b8b` re-read `buildSelfHostedJar`, `compileModule`'s catch, and the `run` print and confirmed, tag CLEAN. Not D-061. Finder was `a0ac8bc48815`.

- [x] **D-092** — **medium** — **[DRY]** the self-hosted pruner refuses unreachable bindings the live walk does not check
  - Location: `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:1040-1059` (`pruneLinkEntries`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:682-704` (`reachable`)
  - Context: `pruneLinkEntries` throws `reachable binding ... has no refs array` for every non-addr binding while it scans the manifest, before any worklist exists. `Pruner.reachable` throws that only after the binding is popped from the root worklist and is not already reached. The comment above the host test says the refusals are the same as `Pruner.reachable`.
  - Effect: Stage 2 `--prune` rejects an unreachable non-addr binding whose `refs` value is missing. Stage 1 leaves that binding opaque and prunes it.
  - Verification: fresh-context subagent `01a1a994-426c-7e61-be75-35fedf54f16c` re-read both walks and confirmed, tag DRY. Not D-061: that row added the refs-shape refusal, and this row is that the host applies it before reachability. Finders were `a0b2de7bfc04` and `0f43caf4cf13` (one defect).

- [x] **D-093** — **medium** — **[DRY]** a static definition with no `args` array is an empty edge list in the self-hosted pruner
  - Location: `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:1003-1016` (`pruneLinkEntries`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:734-736` (`reachable`)
  - Context: The host stores `sdeps` when `args` is null by skipping the loop, then `staticDepsInMod.put(k, sdeps)`. `Pruner.reachable` throws `static definition ... has no args array` when `args` is not a list, for a static binding it has already reached.
  - Effect: Stage 2 `--prune` returns success and drops the dependencies of a reached static whose definition has no `args` array. Stage 1 refuses that definition.
  - Verification: fresh-context subagent `01a1a994-426c-7e61-be75-36041ee8f55a` re-read both arms and confirmed, tag DRY. Not D-061. Finder was `a0b2de7bfc04`.

- [x] **D-094** — **medium** — **[DRY]** the testsuite batch prune roots RTS exception CAFs and every flush match
  - Location: `jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java:1165-1194` (`buildPruneIndex`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:621-648` (`roots`)
  - Context: `buildPruneIndex` adds every unnumbered `flushStdHandles` plus nine RTS exception CAF names to `flushKeys`, with no count check. `Pruner.roots` returns the entry plus at most one unnumbered `flushStdHandles`, and throws `ambiguous GHC.Internal.TopHandler.flushStdHandles root` when two match.
  - Effect: A batch jar keeps the exception-CAF closure, and a duplicate flush does not refuse. The production pruner does not root those CAFs and does refuse the second flush.
  - Verification: fresh-context subagent `01a1a994-426c-7e61-be75-3617c36a76c1` re-read both root tables and confirmed, tag DRY. Not D-061, which is the self-hosted hook. Finder was `0f43caf4cf13`.

- [x] **D-095** — **low** — **[CLEAN]** plan slot spans add `start` and `cat` as Java `int`s
  - Location: `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:717-721` (`slotInt`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:392-396` (`slots`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:400-404` (`occupancy`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:427` (`max_slots`)
  - Context: `slotInt` accepts a start through `Integer.MAX_VALUE`. The overlap cursor and `occupancy` both compute `r.start() + r.cat()` with Java `int` addition. `limits` refuses when `occupancy()` exceeds `max_slots`.
  - Effect: A long slot at `Integer.MAX_VALUE - 1` and an int slot at `Integer.MAX_VALUE` wrap the cursor, skip the overlap test, and keep occupancy at 2, so `max_slots` 16 still passes.
  - Verification: fresh-context subagent `01a1a9a8-c532-7582-97f1-f620c972a5fe` re-read `slotInt`, the overlap cursor, and `occupancy` and confirmed, tag CLEAN. Not D-055. Finder was `0f3a38da3821`.

- [x] **D-096** — **medium** — **[CLEAN]** the self-hosted frontend PATH searches tools before the failing Python shims
  - Location: `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:461-493` (`emitSelfHostedJstg`), `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:506-516` (`runProcessWithFailingPython`), `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:451-457` (`createFailingPythonShims`)
  - Context: `createFailingPythonShims` writes `python` and `python3` scripts that exit 99. `emitSelfHostedJstg` puts `toolsDir` ahead of that shim directory on `PATH`. `runProcessWithFailingPython` puts the shim directory ahead of `toolsDir`.
  - Effect: The frontend child finds a `python` or `python3` in the recorded tools directory before the shim. The shim's exit 99 does not run. The parity helper in the same file orders the directories the other way.
  - Verification: fresh-context subagent `01a1a9a8-c532-7582-97f1-f63efd6e13c2` re-read both `PATH` assignments and confirmed, tag CLEAN. Not D-063 or D-066. Finder was `a0ac8bc48815`.

- [x] **D-097** — **medium** — **[DRY]** the self-hosted link index skips the manifest preamble the live pruner refuses
  - Location: `jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java:981-986` (`pruneLinkEntries`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:469-482` (`readArchive`)
  - Context: After `parseCanonical`, `pruneLinkEntries` casts `module` and indexes it. It does not require `format` `ghc-jvm-link`, version 2, a non-empty `rts_abi`, or a non-empty module string. `Pruner.readArchive` refuses each of those.
  - Effect: Stage 2 `--prune` can return a zip for a link set stage 1 rejects as the wrong format, version, ABI, or module.
  - Verification: fresh-context subagent `01a1a9a8-c532-7582-97f1-f6455bdbd283` re-read both indexers and confirmed, tag DRY. Not D-061, D-092, or D-093. Finder was `a0b2de7bfc04`.

- [x] **D-098** — **medium** — **[CLEAN]** single-plan `plan_schema` is narrowed before the `== 1` check
  - Location: `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:105` (`decodeRoot`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:713-714` (`intVal`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:315-316` (`scalars`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java:1751-1756` (`schemaInt`)
  - Context: `decodeRoot` stores `plan_schema` through `intVal`, which casts the parsed `Long` to `int` with no range check. `PlanVerify.scalars` then accepts `plan.planSchema() == 1`. `PlanFrame111.schemaInt` refuses a value outside `0..Integer.MAX_VALUE` before that cast, and its comment names `4294967297` as a value that truncates to 1.
  - Effect: Wire values `4294967297` and `-4294967295` become schema 1 on the single-plan lane and are replayed. The collection decoder refuses those integers.
  - Verification: fresh-context subagent `01a1a9ae-f40c-7d20-87fe-9efd53d8cf96` re-read `intVal`, `decodeRoot`, and the `== 1` check and confirmed, tag CLEAN. Not D-095. Finder was `0f235aae1c8c`.

- [x] **D-099** — **high** — **[CLEAN]** a C-finalizer throw after the winning claim drops the Haskell actions
  - Location: `jvm/rts/src/ghcjvm/rts/WeakTrace.java:621-623` (`drive`), `jvm/rts/src/ghcjvm/rts/Weak.java:635-642` (`claimPassDeath`), `jvm/rts/src/ghcjvm/rts/Weak.java:514` (`finalizeExplicit`), `jvm/rts/src/ghcjvm/rts/Weak.java:544-555` (`runCFinalizers`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1618-1626` (`serviceYieldBoundaryPass`)
  - Context: `claimPassDeath` moves the weak to `DEAD` and nulls `action` before `drive` calls `runCFinalizers`. `sweepDead` has already removed the weak. `runCFinalizers` throws `IllegalStateException` for a nonzero flag or an unknown function address. That exception is not `UnsupportedRootException`, so `drive` does not return the `Death` records. `finalizeExplicit` uses the same order: the winning CAS and the null of `action` happen before `runCFinalizers`, and `f.r[0]` is set only after that call returns.
  - Effect: `serviceYieldBoundaryPass` calls `spawnFinalizerFibers` only after `servicePassIfOwed` returns. The throw leaves the scheduler first. The weak is already `DEAD` and off the registry, so a later pass does not claim it and the frozen Haskell action is never scheduled.
  - Verification: fresh-context subagent `01a1a9b8-f9ec-7463-87d9-6eaa1fddcd7f` re-read `drive`, `claimPassDeath`, and `serviceYieldBoundaryPass` and confirmed, tag CLEAN. Not D-056, which is the native call running before the flag refusal. Finder was `6fa3ee94d0b5`.

- [x] **D-100** — **high** — **[CLEAN]** a settled `hs.main` CAF whose value is a `Pap` is not traced
  - Location: `jvm/rts/src/ghcjvm/rts/WeakTrace.java:1171-1177` (`pushEdges`)
  - Context: The class comment says an `INDIRECTION` payload is traced strongly. `pushEdges` returns without offering the payload when the thunk is a CAF, `allowRuntimeClosures` is set, the code class name starts with `hs.main.`, and the payload is a `Pap`. The production pass `ThreadCensus.collectRuntime` enters through `runRuntimePass` with that flag set. CAF roots are the thunk cells.
  - Effect: The published `Pap` and `Pap.refs` are not marked. A weak whose key is reachable only through that payload is selected as dead, and its finalizers run while the CAF still holds the value.
  - Verification: fresh-context subagent `01a1a9b8-f9ec-7463-87d9-6e99493103dd` re-read the early return and the production call path and confirmed, tag CLEAN. Not D-088 or D-089. Finder was `6fa3ee94d0b5`.

- [x] **D-101** — **high** — **[CLEAN]** a user-FFI `FAULT` return drops the stack before black-hole revert
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:2004-2010` and `:2045-2050` (`runOne`), `jvm/rts/src/ghcjvm/rts/Fiber.java:103-114` (`releaseDoneStorage`), `jvm/rts/src/ghcjvm/rts/Fiber.java:797-814` (`revertOwnedBlackholes`)
  - Context: When `ghcjvm.allowUserFfi` is true, a `FAULT` status from `Dispatcher.run` calls `releaseDoneStorage` before the `FAULT` arm. That method sets `rsp` to 0 and replaces `rs` with an empty array. The arm then calls `revertOwnedBlackholes`, which walks `rs`. The `Exception` catch arm calls `revertOwnedBlackholes` and returns before that release.
  - Effect: Update frames that were on the explicit stack are gone. Their thunks stay `BLACKHOLE`, and waiters are not woken. The catch path still reverts.
  - Verification: fresh-context subagent `01a1a9bc-249a-7453-bca8-8dd3b96f2522` re-read both arms and `releaseDoneStorage` and confirmed, tag CLEAN. Not D-013, which is the stuck claim when an update-frame reserve fails. Finder was `6f7b6deb2c32`.

- [x] **D-102** — **high** — **[CLEAN]** a user-FFI fast dispatch publishes `DONE` before a queued `throwTo` is raised
  - Location: `jvm/rts/src/ghcjvm/rts/Dispatcher.java:51-52` and `:209-217` (`runInner`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:2004-2015` (`runOne`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1115-1117` (`applyThrowToMessage`)
  - Context: With `ghcjvm.allowUserFfi`, the `CONTINUE` loop calls `drainAtSafePoint` only when `(tick++ & 1023) == 0`. The `DONE`, `FAULT`, and `EXIT_REQUEST` arms return with no drain. `runOne` then sets `FiberState.DONE` before `drainOwnerInbox`. `applyThrowToMessage` releases the sender as dead when `target.state` is already `DONE`.
  - Effect: A `throwTo` posted after the last in-loop drain is applied only after that publication. The exception is not raised, and the thread keeps the terminal status. `BLOCK` and `YIELD` still drain before any terminal publication.
  - Verification: fresh-context subagent `01a1a9bf-5901-7720-8211-e58990b76ed8` re-read `runInner`, the `DONE` publication, and `applyThrowToMessage` and confirmed, tag CLEAN. Not D-014, which raises and then refuses to requeue a fiber still inside `Dispatcher.run`. Not D-015 or D-081. Finder was `6f8ecdd95784`.

- [x] **D-103** — **high** — **[CLEAN]** a caught stack overflow leaves the fault string that the next `runOne` treats as death
  - Location: `jvm/rts/src/ghcjvm/rts/Fiber.java:408-418` (`reserve`), `jvm/rts/src/ghcjvm/rts/CatchFrame.java:121-124` (`installHandler`), `jvm/rts/src/ghcjvm/rts/CatchFrame.java:184-187` (`Compiled.unwind`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1939-1958` (`runOne`)
  - Context: `reserve` sets `fault` to `"stack limit exceeded: ..."` and `raised` to `STACK_OVERFLOW`. `installHandler` and `Compiled.unwind` clear that fault only when `ghcjvm.allowUserFfi` is true. They clear `raised` on every path. The next `runOne` returns as soon as `faultMessage()` is non-null, marks the fiber `DONE`, and sets exit status `EXIT_FAULT`.
  - Effect: A handler that caught the overflow still dies on the next schedule when the user-FFI flag is off. `throwTo` uses the same non-null fault as dead.
  - Verification: fresh-context subagent `01a1a9bf-5901-7720-8211-e5afdc7ca0dd` re-read `reserve`, both clear sites, and the `runOne` fault check and confirmed, tag CLEAN. Not D-013 or D-022. Finder was `6f9448092c73`.

- [x] **D-104** — **medium** — **[PERF]** every traced `MVar` allocates a fiber and appends a trace string
  - Location: `jvm/rts/src/ghcjvm/rts/WeakTrace.java:1496-1511` (`pushMVar`), `jvm/rts/src/ghcjvm/rts/MVar.java:74-86` (`peekTrace`), `jvm/rts/src/ghcjvm/rts/MVar.java:246-252` (`tryRead`)
  - Context: `pushMVar` allocates `new Fiber(Abi.DEFAULT_FUEL, 64, false)` and calls `tryRead`. `tryRead` appends `"mvar-try-read"` on the full path. `peekTrace` returns the same cell under `RtsLock.LOCK` and writes no trace. The comment on `pushMVar` calls the fiber read interim and cites U-MVAR-PEEK. `peekTrace` is the accessor with that note. Production `drive` reaches `pushMVar` from `pushEdges`.
  - Effect: Each full `MVar` on a pass allocates a fiber and grows that `MVar`'s trace list by one string. The non-allocating read already exists on the same type.
  - Verification: fresh-context subagent `01a1a9c2-6472-7ff2-bb5c-b18bd908a6ad` re-read `pushMVar`, `tryRead`, and `peekTrace` and confirmed, tag PERF. Not D-049 or D-088. Finder was `6fa3ee94d0b5`.
  - Resolution (2026-11-05): Replaced the temporary `Fiber` allocation and `mvar.tryRead` call in `WeakTrace.pushMVar` with `mvar.peekTrace()`.

- [x] **D-105** — **medium** — **[DRY]** plan JSON accepts `+1` and leading zeros that `canonicalInt64` and the Haskell reader reject
  - Location: `jvm/compiler/src/ghcjvm/compiler/plan/PlanJson.java:189-224` (`number`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:79-88` (`decode`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:550-561` (`ldc_long`, `ldc_int`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanDecode.java:746-762` (`canonicalInt64`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java:322-332` (`decode`), `native-hs/jstg-reader/Jstg/Json.hs:151-154` (`parseIntPart`)
  - Context: `PlanDecode.decode` and `PlanFrame111.decode` both parse with `PlanJson.parse`. `number` accepts a leading `+` and folds `01` with `Long.valueOf`. `longVal` on both decoders accepts that `Long`, so `plan_schema`, limits, and `ldc_int` pass. `canonicalInt64` is only the `ldc_long` arm in `PlanDecode`, and it rejects `+` and a leading zero. `parseIntPart` stops after a single `0` and does not accept `+`.
  - Effect: A plan document or a frame sidecar whose `plan_schema`, limits, or `ldc_int` use `+1` or `01` verifies. Those spellings in `ldc_long` fail `canonicalInt64`. The Haskell reader fails them in `parseIntPart`.
  - Verification: fresh-context subagent `01a1a9c5-5248-73b2-818e-e803c340b55a` re-read `number`, `longVal`, `canonicalInt64`, and `parseIntPart` and confirmed the spelling split, tag DRY. A later source re-read narrowed the single-plan refusal to `ldc_long`: both decoders share `PlanJson.number`. Not D-057, D-095, or D-098. Finder was `a093289af374`.

- [x] **D-106** — **medium** — **[CLEAN]** the worker shape gate checks a group-level decoy and skips the binds `Reader` compiles
  - Location: `jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java:220-231` (`gateSourceShape`), `jvm/compiler/src/ghcjvm/compiler/Reader.java:340-356` (`item`, `binds`), `jvm/compiler/src/ghcjvm/compiler/Main.java:639` (`compile`)
  - Context: `gateSourceShape` adds a bindings element that has both `binder`/`rhs` and `binds` as that outer object and does not walk `binds`. `Reader.item` compiles `kind: bind` only from `binds` and does not reject the extra keys. `Main.compile` calls `WorkerBridge.select` on the document bytes with no schema pass between them.
  - Effect: A decoy with the sidecar identity and the x+1 shape, plus a real closure of the same identity inside `binds`, makes `select` succeed. `entryBlock` emits the sidecar body instead of that closure.
  - Verification: fresh-context subagent `01a1a9c5-5248-73b2-818e-e81ea7dcdd82` re-read the gate, `Reader.item`, and the `Main.compile` call and confirmed, tag CLEAN. Not D-051, D-058, or D-061. Finder was `a093289af374`.

- [x] **D-107** — **high** — **[CLEAN]** `allowUserFfi` skips every loader check, not only verification
  - Location: `jvm/rts/src/ghcjvm/rts/Loader.java:251-253` (`check`), `jvm/rts/src/ghcjvm/rts/Main.java:1096-1098` (`readJar`)
  - Context: `check` returns immediately when `ghcjvm.allowUserFfi` is true. The parse, the `Code` superclass rule, the `<clinit>` ban, and the allowlist sit after that return. A later `if (!allowUserFfi)` around the verifier is unreachable once the flag is set. `readJar` sets the property when a jar entry name starts with `META-INF/native/lib`.
  - Effect: A program jar that contains a native library entry turns the flag on for the process. Later `defineClass` of generated bytes does not run those refusals.
  - Verification: fresh-context subagent `01a1a9d5-9c74-7623-bd52-fe7f7388e742` re-read `check`, `readJar`, and `Linker.instance` and confirmed, tag CLEAN. Not D-033, which is the backend harness loader. Finder was `ffc25f53f02b`.

- [x] **D-108** — **high** — **[CLEAN]** `copyByteArrayToAddr#` writes a native span without the lifted-cell refusal
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java:86-91` (`toAddr`), `jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java:116` (`fromAddr`), `jvm/rts/src/ghcjvm/rts/AddrCopyOps.java:75-76` (`copyImpl`)
  - Context: `toAddr` copies the stage bytes onto `seg.segment()` at `d.token` and does not call `refuseIfLiftedIntersect`. `fromAddr` snapshots the native span the same way. `AddrCopyOps.copyImpl` refuses both sides before that kind of write.
  - Effect: A span that covers a registered StablePtr cell replaces its bytes and leaves the lifted table in place. The sibling address copy refuses that intersection.
  - Verification: fresh-context subagent `01a1a9d5-9c74-7623-bd52-fe812bb4bf06` re-read `toAddr`, `fromAddr`, and `copyImpl` and confirmed, tag CLEAN. Not D-069. Finder was `e7fc5727792a`.

- [x] **D-109** — **medium** — **[CLEAN]** `allowUserFfi` turns an unregistered pointer word into a pure `Addr`
  - Location: `jvm/rts/src/ghcjvm/rts/Addr.java:804-827` (`readAddrOffAt`)
  - Context: The lifted-cell scan is skipped when `ghcjvm.allowUserFfi` is true. A missing pointer cell then returns `pure(bits)` instead of throwing `REFUSED: readAddrOffAddr# unregistered pointer cell`. The flag-off path throws. `OffAddrPointerOps.readAddrOffAt` reaches this method.
  - Effect: An unregistered nonzero word becomes a pure address token. A zero word still becomes `nullAddr()` because that test is above the cell lookup.
  - Verification: fresh-context subagent `01a1a9d5-9c74-7623-bd52-fe9df8f903f8` re-read `readAddrOffAt` and the off-addr caller and confirmed, tag CLEAN. Finder was `e7fc5727792a`.

- [x] **D-110** — **medium** — **[CLEAN]** a byte-array pointer load returns the raw word as a pure `Addr`
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java:40-43` (class comment), `jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java:63-77` (`useRawWords`, `indexAddrArray`)
  - Context: The class comment says there is no arbitrary `long` to `Addr` conversion on any path, and that a later load goes through the F-A2 cell. `useRawWords` is true when `ghcjvm.checkPrimBounds` or `ghcjvm.allowUserFfi` is set. `indexAddrArray` then returns `Addr.pure` of `indexInt64` and does not call `readAddrOff`. `readAddrArray` does the same. `Addr.readAddrOffAt` still returns the registered native target when the bits match.
  - Effect: A registered pointer cell is observed as a pure token of its raw word. The alignment refusal inside `readAddrOff` does not run.
  - Verification: fresh-context subagent `01a1a9d9-940c-7850-b510-51d510bdd3f2` re-read `indexAddrArray`, `useRawWords`, and the class comment and confirmed, tag CLEAN. Not D-109, which is the unregistered-word branch inside `readAddrOffAt`. Finder was `e7fc5727792a`.

- [x] **D-111** — **medium** — **[CLEAN]** a lifted StablePtr load under `allowUserFfi` returns a raw address for a stale cell
  - Location: `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:341-348` (`loadCell` comment), `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:371-381` (`loadCell`)
  - Context: The comment says a load refuses a carrier that fails `StableTable.contains` and otherwise returns the stored carrier. With `ghcjvm.allowUserFfi`, a cell whose bytes differ from `carrier.id`, or whose carrier is no longer in the table, returns `decodeRawStablePtr(bits)`. The flag-off path throws `REFUSED: ... stale StablePtr`.
  - Effect: A freed or bytes-untouched lifted cell becomes a raw address instead of the stale refusal. `readStablePtrOffAddr` calls `loadCell` and does not check `contains` again.
  - Verification: fresh-context subagent `01a1a9d9-940c-7850-b510-51e1d98d59c9` re-read `loadCell` and the off-addr caller and confirmed, tag CLEAN. Not D-009 or D-109. Finder was `ffc25f53f02b`.

- [x] **D-112** — **medium** — **[CLEAN]** the user-FFI allocation charge is a split read and write
  - Location: `jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java:39-42` (class comment), `jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java:174-184` (`ALLOW_USER_FFI`, `chargeCurrent`)
  - Context: The class comment says concurrent charges linearize through `getAndAdd`. `ALLOW_USER_FFI` is captured once at class init. When it is true, `chargeCurrent` does `setOpaque(getOpaque() - bytes)` instead of `getAndAdd(-bytes)`. `Fiber.allocCounter` is one shared counter. `AllocationCharge.chargeAfterSuccess` calls this method.
  - Effect: Two overlapping charges can both subtract from the same observed value, so one subtraction is lost. A `set` that lands between the read and the write is overwritten. The flag-off arm still uses `getAndAdd`.
  - Verification: fresh-context subagent `01a1a9dd-0c6b-70c2-b403-9817f3ae44e0` re-read `chargeCurrent` and the ordering comment and confirmed, tag CLEAN. Not D-006 or D-102. Finder was `598ccde2681f`.

- [x] **D-113** — **medium** — **[CLEAN]** `minusAddr#` treats an unknown carrier as address zero
  - Location: `jvm/rts/src/ghcjvm/rts/Addr.java:263-276` (`minusCarrier`)
  - Context: When `ghcjvm.allowUserFfi` is true, an operand that is neither `StablePtr` nor `Addr` contributes `0L` and the method returns the difference. The flag-off path casts both operands to `Addr` and throws if that cast fails.
  - Effect: A non-address operand becomes address zero and the subtraction succeeds. The flag-off path refuses that operand.
  - Verification: fresh-context subagent `01a1a9dd-0c6b-70c2-b403-982ba7b984a9` re-read `minusCarrier` and the `AddrAddFamily` emitter and confirmed, tag CLEAN. Not D-109 or D-110. Finder was `e7fc5727792a`.

- [x] **D-114** — **high** — **[CLEAN]** a flush step cap crossed inside the foreign wait leaves the breach flag clear
  - Location: `jvm/rts/src/ghcjvm/rts/Main.java:614-628` (flush loop), `jvm/rts/src/ghcjvm/rts/Main.java:745-750` (`awaitForeignRoot`)
  - Context: The outer flush loop stores each `stepCapability` result on `d.more`. If the flush root is not done it calls `awaitForeignRoot(s, ff, fd, exitReq)`, and that wait stores its last `stepCapability` result on `fd.more`. `flushBreach` reads the outer `d.more` together with `fd.steps`, the flush-root state, and `runq`.
  - Effect: The outer loop has already stored a false `d.more` before the wait. The wait can then hit the step cap with `fd.more` true and work still on the run queue. `flushBreach` stays false, so a clean main takes the flush snapshot. A flush fiber that reached `DONE` is mapped as success while the run queue is not empty.
  - Verification: fresh-context subagent `01a1a9e6-f195-7dc2-93c4-88575a7a7d97` re-read the flush loop and `awaitForeignRoot` and confirmed, tag CLEAN. Not D-088. Finder was `51aaad736003`.
  - Resolution (2026-11-05): Updated `Main.flushBreach` to check `(d.more || fd.more)` when the combined flush step cap is reached.

- [x] **D-115** — **medium** — **[PERF]** every representation check compiles the schema pattern again
  - Location: `jvm/validator/src/ghcjvm/validator/Schema.java:419-424` (`regexSearch`), `jvm/validator/src/ghcjvm/validator/Structure.java:210-214` (`reps`)
  - Context: `regexSearch` calls `Pattern.compile` on the pattern string from the schema map. `Structure.reps` calls `check("rep")` once per representation, and `check` runs `Schema.errors` on that definition. The `rep` pattern literal is stored once in `JstgSchema.definitions`.
  - Effect: Each representation in a document compiles that same pattern. The compiled pattern from the previous representation is not reused.
  - Verification: fresh-context subagent `01a1a9f1-bc4f-7272-8474-babc30d61916` re-read `regexSearch` and `Structure.reps` and confirmed, tag PERF. Not D-104 or D-083. Finder was `f19724b9a2c0`.
  - Resolution (2026-11-05): Cached compiled `Pattern` instances in `Schema.PATTERN_CACHE` (`ConcurrentHashMap`) and cached static schema definitions in `JstgSchema`, `Structure`, and `Validator`.

- [x] **D-116** — **low** — **[YAGNI]** five primop family predicates and their sets have no reader
  - Location: `jvm/compiler/src/ghcjvm/compiler/Primops.java:126-216` (`EXCEPTION_FAMILY`, `MUTVAR_FAMILY`, `MVAR_FAMILY`, `STM_FAMILY`, and the four `is*Family` predicates), `jvm/compiler/src/ghcjvm/compiler/Primops.java:1221-1323` (`BYTEARRAY_FAMILY`, `isByteArrayFamily`)
  - Context: A repo search finds those five methods only at their definitions. Each returns `set.contains(name)`. `registerByteArrayFamily` and the other `register*` methods insert `SPECS` by literal name and do not read the sets. `isArrayFamily` is called from `CompilerAbiCheck` and is not part of this row.
  - Effect: Nothing in admission, emission, or tests consults these predicates or the name sets they close over. Removing them leaves `SPECS` unchanged.
  - Verification: fresh-context subagent `01a1a9f1-bc4f-7272-8474-bac6347d1f81` searched the repo and re-read the definitions and confirmed, tag YAGNI. Not D-086 or D-060. Finder was `647397de718f`.
  - Resolution (2026-11-05): Removed unused `EXCEPTION_FAMILY`, `MUTVAR_FAMILY`, `MVAR_FAMILY`, `STM_FAMILY`, `BYTEARRAY_FAMILY` sets and their `is*Family` predicates from `Primops.java`.

- [x] **D-117** — **medium** — **[PERF]** each foreign-wait beat copies the fiber registry
  - Location: `jvm/rts/src/ghcjvm/rts/Main.java:745` (`awaitForeignRoot`), `jvm/rts/src/ghcjvm/rts/Main.java:845-850` (`waitForeignRoot`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:285-288` (`fibersSnapshot`)
  - Context: `awaitForeignRoot` calls `waitForeignRoot` on every wait beat. While the root is not `DONE` and a `TimerService` exists, that beat iterates `s.fibersSnapshot()`. `fibersSnapshot` returns `new ArrayList<>(registry)` under `RtsLock`.
  - Effect: Each such beat allocates a new list of every registered fiber. The registry being scanned is already that collection.
  - Verification: fresh-context subagent `01a1a9f1-bc4f-7272-8474-bad82e54c582` re-read the beat and `fibersSnapshot` and confirmed, tag PERF. Not D-088 or D-104. Finder was `51aaad736003`.
  - Resolution (2026-11-05): Added allocation-free `Scheduler.hasUnmaskedTimerWaiter(TimerService)` scanning `registry` under `RtsLock.LOCK` and wired `Main.waitForeignRoot` to use it.

- [x] **D-118** — **medium** — **[DRY]** an unboxed constructor with no `field_reps` passes V6.6 here and fails in the oracle
  - Location: `jvm/validator/src/ghcjvm/validator/Semantics.java:686` (`opResultTycon`), `jvm/validator/src/ghcjvm/validator/Value.java:67-72` (`items`), `jvm/validator/src/ghcjvm/validator/JstgSchema.java:536-539` (`constructorEntry`), `jstg2/validate.py:847`
  - Context: `constructorEntry` requires `field_reps` xor `unboxed`, so a schema-valid unboxed constructor omits `field_reps`. `Value.items` returns an empty list when the key is absent. The Java predicate adds V6.6 only when `rep_arity` is nonzero or that list is non-empty. The Python predicate adds V6.6 when `found.get("field_reps")` is not `[]`.
  - Effect: A `tagToEnum#` whose result tycon lists an unboxed constructor of `rep_arity` 0 gets no V6.6 finding from this validator. The Python oracle adds that finding. An explicit `"field_reps": []` still passes on both sides.
  - Verification: fresh-context subagent `01a1a9f1-bc4f-7272-8474-baad8f5fedee` re-read `opResultTycon`, `Value.items`, `constructorEntry`, and `validate.py:847` and confirmed the split. It marked BAR none. The BECAUSE states that a schema-valid unboxed constructor passes in Java and fails V6.6 in Python, so this row is filed as DRY on that proof, the same exception as D-074 and D-081. Not D-038. Finder was `7526d38f8f05`.
  - Resolution (2026-11-05): Updated `Semantics.opResultTycon` V6.6 check to require `found.map().get("field_reps") instanceof List<?> fr && fr.isEmpty()`, matching the Python oracle when an unboxed constructor omits `field_reps`.

- [x] **D-119** — **high** — **[CLEAN]** `control0#` is admitted as one `LIFTED` result
  - Location: `jvm/compiler/src/ghcjvm/compiler/Primops.java:2845-2861` (`registerContinuationFamily`), `jvm/compiler/src/ghcjvm/compiler/Primops.java:269-309` (`resultRepPoly`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:1687-1708` (primop result check)
  - Context: The comment says observed `control0#` bundles are `[]`, `[lifted]`, and `[int,double,lifted]`, and that admission intercepts `control0#` before the fixed-size gate. The registered result is `[VOID, LIFTED]`. `resultRepPoly` has no `control0#` arm. The primop case refuses a result list whose size is not `resultSlots()` (1) and refuses a non-`LIFTED` lane.
  - Effect: `ContinuationEntry.zeroResult` returns `(# #)` and `mixedResult` returns `(# Int#, Double#, Int #)`. Those bundles never reach `ContinuationFamily.emitControl`. A single `LIFTED` result still passes the generic check.
  - Verification: fresh-context subagent `01a1aa03-ed54-78a3-b1f3-3704e70a730f` re-read the comment, `resultRepPoly`, and the admission primop case and confirmed the refusal. It marked BAR none. The BECAUSE shows the named bundles are refused, and `tests/primops/fixtures/continuations/ContinuationEntry.hs:191-209` is that corpus on the `Main.compile` path, so this row is filed as CLEAN on that proof, the same exception as D-074 and D-081. Not D-066 or D-079. Finder was `bae9d65886ca`.

- [x] **D-120** — **medium** — **[CLEAN]** `writeJar` truncates a fixed sibling temporary
  - Location: `jvm/compiler/src/ghcjvm/compiler/Main.java:889-905` (`writeJar`), `jvm/compiler/src/ghcjvm/compiler/Main.java:119` (`run`)
  - Context: `writeJar` opens `jar.resolveSibling(jar.getFileName() + ".tmp")` with `Files.newOutputStream`, then moves that path onto the destination. There is no `deleteIfExists` if the move fails. `JarAsm` publishes through `Files.createTempFile` and deletes that file on failure. `run` calls `writeJar` after a successful compile.
  - Effect: A pre-existing `OUT.jar.tmp`, including a symlink of that name, is truncated before the publish. A failed move leaves that temporary in place.
  - Verification: fresh-context subagent `01a1aa06-2bdd-7071-9178-34943bd468dd` re-read `writeJar`, its caller, and the `JarAsm` temp and confirmed, tag CLEAN. Not D-050. Finder was `c89f23de0c3f`.

- [x] **D-121** — **medium** — **[CLEAN]** `--boot-docs` replaces a boot module and skips a path that is not a directory
  - Location: `jvm/compiler/src/ghcjvm/compiler/Main.java:199-213` (boot walk), `jvm/compiler/src/ghcjvm/compiler/Main.java:241-244` (`compileProgram`)
  - Context: Each boot file is stored with `program.put` and no duplicate check. The user-module refusal at line 241 calls `program.containsKey` only when `bootDirs` is empty. A `--boot-docs` path that fails `Files.isDirectory` is not read, and the method continues.
  - Effect: A user document with the same module name replaces the boot document before `Admission.forFrozenProgram`. Two boot files with the same module name keep the later one. A missing or non-directory boot path compiles as if that directory had been empty.
  - Verification: fresh-context subagent `01a1aa09-bbc8-76a2-9e06-01ba7dabdb85` re-read the boot walk, the `containsKey` guard, and the following `program.put` and confirmed, tag CLEAN. Not D-091 or D-106. Finder was `c89f23de0c3f`.

- [x] **D-122** — **medium** — **[CLEAN]** the bounds flag accepts a zero-length byte-array range the unchecked path rejects
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java:72-78` (`set`), `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java:80-93` (`copy`), `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java:96-104` (`compare`)
  - Context: When `ghcjvm.checkPrimBounds` is true, `set`, `copy`, and `compare` return on a zero length before `checkSize` and the range test. With the flag off, `checkSize` throws on a negative offset, and the zero-length bounds test still throws when the offset is past the array.
  - Effect: A negative or past-end zero-length `setByteArray#`, `copyByteArray#`, or `compareByteArrays#` succeeds while the flag is on. The same call with the flag off throws. A positive length is still checked.
  - Verification: fresh-context subagent `01a1aa10-ab74-7e30-9fbb-3bc93fa4572c` re-read the three early returns and the flag-off bounds checks and confirmed, tag CLEAN. Not D-108. Finder was `371fdfd5ac30`.

- [x] **D-123** — **medium** — **[CLEAN]** the record-target preflight does not treat a boot file as an input
  - Location: `jvm/compiler/src/ghcjvm/compiler/Main.java:477-479` (preflight comment), `jvm/compiler/src/ghcjvm/compiler/Main.java:490-509` (`findRecordCollision`), `jvm/compiler/src/ghcjvm/compiler/Main.java:465-467` (`writeTargetRecord`)
  - Context: The comment says an alias of any input document is refused before mutation. `findRecordCollision` compares the destination with `--jar` and the positional documents only. `compileProgram` reads `--boot-docs` separately. `writeTargetRecord` then moves the record onto the destination with `REPLACE_EXISTING`.
  - Effect: `--record-targets` set to a boot `*.jstg.json` that was just read replaces that file with the JSON record, and `run` still returns 0. A positional document on the same path is refused.
  - Verification: fresh-context subagent `01a1aa14-178d-7903-b498-60dcb798d575` re-read `findRecordCollision` and `writeTargetRecord` and confirmed, tag CLEAN. Not D-121 or D-120. Finder was `c89f23de0c3f`.

- [x] **D-124** — **high** — **[PERF]** settled fd waiters make the poll worker skip its park
  - Location: `jvm/rts/src/ghcjvm/rts/FdWaitOps.java:873-899` (`run`), `jvm/rts/src/ghcjvm/rts/FdWaitOps.java:1177-1196` (`complete`), `jvm/rts/src/ghcjvm/rts/FdWaitOps.java:763-764` (`afterWake`)
  - Context: `run` parks only when the waiter snapshot is empty. A settled waiter stays in the deque until the owner runs `afterWake`. `complete` sets `settled` and does not remove the waiter. When every snapshot entry is settled, `live` stays 0 and the loop continues.
  - Effect: Each of those iterations allocates a new snapshot and takes `RtsLock` again, with no park. That is the lock the owner needs to unlink the waiter. The empty-deque park is the idle path already in this method.
  - Verification: fresh-context subagent `01a1aa18-2e63-7a13-8fd9-ce036cee241f` re-read the `live == 0` continue, `complete`, and `afterWake` and confirmed, tag PERF. Not D-117. Finder was `3725177b8c86`.

- [x] **D-125** — **low** — **[CLEAN]** a zero-timeout `EINTR` parks instead of returning not-ready
  - Location: `jvm/rts/src/ghcjvm/rts/FdWaitOps.java:269-274` (`pollSingle` comment), `jvm/rts/src/ghcjvm/rts/FdWaitOps.java:316-317` (`pollSingle`), `jvm/rts/src/ghcjvm/rts/FdWaitOps.java:612-618` (`fdReadySafe`)
  - Context: The comment says an `EINTR` result reports `WAIT`. The `EINTR` branch returns `Probe.INTR`. `fdReadySafe` returns timeout 0 only when the probe is `WAIT` and `msecs` is 0. An `INTR` result with `msecs == 0` sets `ZERO_TIMEOUT_DEADLINE` and parks.
  - Effect: A non-blocking fd-ready call that is interrupted does not return not-ready. It waits for another poll. A `WAIT` result on that same call returns 0.
  - Verification: fresh-context subagent `01a1aa18-2e64-7921-b91e-e70819cb1ad9` re-read the comment, the `EINTR` return, and the zero-timeout arms and confirmed, tag CLEAN. Not D-066. Finder was `3725177b8c86`.

- [x] **D-126** — **medium** — **[CLEAN]** shutdown leaves an in-flight strerror waiter linked
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:2457-2480` (`shutdown`), `jvm/rts/src/ghcjvm/rts/StrerrorOps.java:623-655` (`complete`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1069-1073` (`applyWake`)
  - Context: `shutdown` detaches fd-wait and safe-io, drains the inbox, then marks every remaining fiber `DONE` and clears `blockedOn` without `afterWake`. `StrerrorLane.complete` still posts `MessageHandOffComplete` when `fiber.scheduler` is non-null and does not remove the waiter. `applyWake` returns immediately when the fiber is already `DONE`, before `afterWake`.
  - Effect: The static strerror lane keeps that waiter. The task it holds keeps its `NativeSegment`. Safe-io has a detach on this path. The strerror lane does not.
  - Verification: fresh-context subagent `01a1aa1e-b4a6-7621-8ef7-ec8414e84d37` re-read `shutdown`, `complete`, and `applyWake` and confirmed the retain. It marked BAR none. The BECAUSE shows the lane keeps the task and its `NativeSegment` after shutdown, so this row is filed as CLEAN on that proof, the same exception as D-074 and D-081. Not D-088 or D-114. Finder was `4f453ebd3009`.

- [x] **D-127** — **high** — **[CLEAN]** a sibling strerror does not hold the idle foreign wait
  - Location: `jvm/rts/src/ghcjvm/rts/Main.java:864-871` (`waitForeignRoot`)
  - Context: The waiting expression holds a non-`DONE` root for any scheduler `FdWaitOps.hasPendingFor` or `SafeIoOps.hasPendingFor` request. Strerror counts only when that same root is `BLOCKED` on `StrerrorLane`. `StrerrorOps` has no `hasPendingFor`. `StrerrorOps.link` (`StrerrorOps.java:463`) keeps other fibers on the lane waiters. The comment at `Main.java:829-834` names fd-wait, safe-io, and timer pending as the holds.
  - Effect: A beat where the idle root is not itself blocked on strerror, while another fiber of that scheduler is linked on the strerror lane, makes `waitForeignRoot` return false. `awaitForeignRoot` returns, and `runIo` shuts the scheduler down with that strerror still in flight.
  - Verification: fresh-context subagent `01a1aa1e-b4a6-7621-8ef7-ec793915227f` re-read the waiting expression and confirmed, tag CLEAN. Not D-088, D-114, or D-126. D-126 is the shutdown unlink. This row is the wait predicate. Finder was `4f453ebd3009`.

- [x] **D-128** — **high** — **[CLEAN]** `catchSTM` and an inconsistent `atomically` restart keep the stack-limit fault
  - Location: `jvm/rts/src/ghcjvm/rts/StmCatchOps.java:275-284` (`enterHandler`), `jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java:71-77` (`unwind`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1939-1948` (`runOne`)
  - Context: `Fiber.reserve` stores `stack limit exceeded:` and sets `raised` to `STACK_OVERFLOW`. `CatchStmFrame.unwind` does not treat that tag as a bypass and calls `enterHandler`. `enterHandler` sets `raised` to null and does not call `clearStackOverflowFault`. `AtomicallyFrame.unwind` clears `raised` and re-enters when the read set does not validate. `CatchFrame.installHandler` and `Compiled.unwind` clear this fault only when `ghcjvm.allowUserFfi` is true.
  - Effect: The next `runOne` sees a non-null `faultMessage`, marks the fiber `DONE`, and returns `EXIT_FAULT` before dispatch. A `catchSTM` handler that caught a stack overflow does not continue on the next schedule. A transaction restarted only because its read set was inconsistent is killed the same way. `mapIoOutcome` maps that root fault to `EXIT_FAULT`.
  - Verification: fresh-context subagent `01a1aa2b-70d9-78f2-bb01-66d91de8de8f` re-read `enterHandler`, the atomically restart, `runOne`, and the `CatchFrame` clears and confirmed, tag CLEAN. Not D-103. Finder was `998a7a121f`.

- [x] **D-129** — **high** — **[CLEAN]** user-FFI `lockFile` returns success and takes no lock
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:960-962` (`invokeForeign`), `jvm/rts/src/ghcjvm/rts/PosixFdTable.java:211-214` (lock comment)
  - Context: The `lockFile` arm returns `0L` and does not insert a lock. With `ghcjvm.allowUserFfi`, `userForeign` admits the pinned `ccall unsafe` shape. `emitForeign` has no `lockFile` arm and falls through to `emitUserForeign`. `PosixFdTable.unlockFile` says `lockFile` has no admission row, and that a reachable `lockFile` refuses before any state change. The admitted `unlockFile` path returns 1.
  - Effect: The `mkFD` site gets the locked result and continues. No lock is recorded. A later `unlockFile` still takes the absent branch.
  - Verification: fresh-context subagent `01a1aa2f-f6d5-7501-81d7-7ff6291df245` re-read the arm, `userForeign`, and `emitForeign` and confirmed, tag CLEAN. Not D-079. Finder was `ecb77208a2fa`.

- [x] **D-130** — **high** — **[CLEAN]** user-FFI `__hscore_st_mtime` reads a carrier the admitted stat fields refuse
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:1002-1006` (`invokeForeign`), `jvm/compiler/src/ghcjvm/compiler/Codegen.java:8274-8284` (`emitStatField`)
  - Context: The arm calls `toNativeAddress`, then `reinterpret(statStructSize())`, then `get` at `stMtimeOff`. `emitStatField` lowers only `__hscore_st_dev`, `st_ino`, `st_mode`, and `st_size`, and those legs go through the owner and span refusals. `__hscore_st_mtime` is not one of those labels, so `userForeign` admits it and `emitForeign` falls through to this arm.
  - Effect: A pure token, a static string, or a short native buffer is read at the mtime offset, including bytes past the owner after `reinterpret`. The same carrier is refused by `statSize` and `statMode`.
  - Verification: fresh-context subagent `01a1aa2f-f6d5-7501-81d7-80019c74fe6e` re-read the arm, `emitStatField`, and the `userForeign` fall-through and confirmed, tag CLEAN. Not D-054 or D-077. Finder was `ecb77208a2fa`.

- [x] **D-131** — **medium** — **[CLEAN]** an unresolved label starting with `zd` is null
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:470-473` (`resolveLabel`)
  - Context: After `findSymbolOpt` misses, a cleaned name that starts with `zd` returns `Addr.nullAddr()`. Any other missing name reaches `findSymbol`, which throws. `loadLabelLiteral` emits `resolveLabel` for an admitted `allowUserFfi` function or data label. The two libdw stubs are chosen before this call.
  - Effect: A missing label `zdfoo` is a null address and the program continues. A missing label `foo` fails the literal load.
  - Verification: fresh-context subagent `01a1aa2f-f6d5-7501-81d7-801562333fc0` re-read `resolveLabel` and `loadLabelLiteral` and confirmed, tag CLEAN. Not D-090. Finder was `ecb77208a2fa`.

- [x] **D-132** — **medium** — **[DRY]** the plan sidecar replaces malformed UTF-8 and the worker sidecar refuses it
  - Location: `jvm/compiler/src/ghcjvm/compiler/PlanBridge.java:115` (`validateBytes`), `jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java:114` (`select`), `jvm/rts/src/ghcjvm/rts/Json.java:65-73` (`parse`)
  - Context: `validateBytes` decodes the sidecar with `new String(raw, UTF_8)`, which replaces a malformed sequence, then `PlanDecode` and `PlanVerify` see that text. `WorkerBridge.select` parses with `Json.parse`, which reports malformed UTF-8 as `V1.1`. `FrameBridge.decodeStrict` reports it too.
  - Effect: A plan sidecar whose only illegal byte sits in a string that is still a valid plan after replacement verifies and is stored. The same byte in a worker sidecar or a frame sidecar fails the module.
  - Verification: fresh-context subagent `01a1aa2f-f6d5-7501-81d7-8025aba6ae90` re-read `validateBytes`, `Json.parse`, and `FrameBridge.decodeStrict` and confirmed, tag DRY. Not D-058 or D-105. Finder was `eca0f274eb39`.

- [x] **D-133** — **high** — **[CLEAN]** `checkPrimBounds` stores a StablePtr array element as a raw word
  - Location: `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:203-211` (`writeStablePtrArray`), `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:172-175` (`indexStablePtrArray`)
  - Context: The store comment says a later load returns the identical carrier. `useRawWords` is true when `ghcjvm.checkPrimBounds` or `ghcjvm.allowUserFfi` is set. The store then writes `encodeRawStablePtr` and returns before `storeCell`. The index returns `decodeRawStablePtr` of that word. `decodeRawStablePtr` returns `Addr.pure` unless `allowUserFfi` finds the id in the table. A null or other non-carrier encodes as `0L`.
  - Effect: With only `checkPrimBounds` set, `writeStablePtrArray#` does not publish a lifted cell, and `indexStablePtrArray#` returns a pure address of the stored id. The flag-off path registers the carrier and returns that same object.
  - Verification: fresh-context subagent `01a1aa34-0628-7921-9650-d8fb9cde957c` re-read the raw store, `decodeRawStablePtr`, and the method comment and confirmed, tag CLEAN. Not D-110 or D-111. Finder was `c808da505d0a`.

- [x] **D-134** — **high** — **[CLEAN]** `allowUserFfi` deletes a StablePtr cell that partially overlaps a store
  - Location: `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:407-426` (`storeCell`)
  - Context: The comment says a partial overlap with another cell refuses, and that no payload bytes are stored. With `ghcjvm.allowUserFfi`, a non-`Addr` store skips `refuseLiftedPartialOverlap`. `removeIf` then drops every other lifted cell whose 8-byte range overlaps the new offset, and `setLiftedCells` publishes that table. The flag-off path throws in `refuseLiftedPartialOverlap`. `writeStablePtrOffAddr` and `writeWord8OffAddrAsStablePtr` reach this method.
  - Effect: A neighbor cell that only partly overlaps the new offset loses its registration. A later load of that neighbor is an unregistered miss. The flag-off path leaves the neighbor registered and refuses the store.
  - Verification: fresh-context subagent `01a1aa34-0628-7921-9650-d90ca94ffe09` re-read `storeCell` and the off-addr callers and confirmed, tag CLEAN. Not D-111. Finder was `c808da505d0a`.

- [x] **D-135** — **medium** — **[CLEAN]** `allowUserFfi` `minusAddr#` subtracts across profiles and native owners
  - Location: `jvm/rts/src/ghcjvm/rts/Addr.java:243-258` (`minus`)
  - Context: The comment says the same profile, and for native the same owner, otherwise `REFUSED`. With `ghcjvm.allowUserFfi`, when either side is `NATIVE` and neither side is `MANAGED` and the other side is not `STATIC`, `minus` returns `wordBits() - other.wordBits()` before `requireCompatible`. Two `Addr` operands return from `minusCarrier`'s first arm.
  - Effect: A native address minus a pure token, or minus a different native owner, returns a machine-word difference. The flag-off path throws in `requireCompatible`.
  - Verification: fresh-context subagent `01a1aa37-ff8f-7781-8b9f-32690acb975d` re-read `minus` and `minusCarrier` and confirmed, tag CLEAN. Not D-113. Finder was `c808da505d0a`.

- [x] **D-136** — **medium** — **[CLEAN]** `allowUserFfi` skips the lifted-cell write refusal
  - Location: `jvm/rts/src/ghcjvm/rts/Addr.java:1089-1094` (`refuseIfLiftedIntersect`)
  - Context: The comment says an intersecting write leaves a ghost carrier where the new bytes are observed. The method returns immediately when `ghcjvm.allowUserFfi` is true, before the cell scan. `writeInt8Off`, `writeInt64Off`, and `setRange` call this guard and then store. The flag-off path throws inside the guard.
  - Effect: A store over a registered StablePtr cell succeeds and replaces its bytes. The flag-off path refuses that intersection before the store.
  - Verification: fresh-context subagent `01a1aa37-ff8f-7781-8b9f-327f94646909` re-read the guard and the three stores and confirmed, tag CLEAN. Not D-108 or D-109. Finder was `c808da505d0a`.

- [x] **D-137** — **medium** — **[CLEAN]** `allowUserFfi` turns a missing StablePtr cell into a decoded word
  - Location: `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:352-366` (`loadCell`)
  - Context: When no lifted cell is registered, `ghcjvm.allowUserFfi` returns `decodeRawStablePtr` of the word instead of throwing the unregistered refusal. The same flag skips the F-A2 overlap throw just above. `indexStablePtrOffAddr` calls `loadCell`. The flag-off path throws on both the overlap and the missing cell.
  - Effect: An offset with no lifted cell becomes `Addr.pure` of the word, or a StablePtr whose id collides with those bits. A live F-A2 pointer word at that offset is decoded instead of refused.
  - Verification: fresh-context subagent `01a1aa37-ff90-7041-8be4-558eaabf8869` re-read `loadCell` and `indexStablePtrOffAddr` and confirmed, tag CLEAN. Not D-111 or D-109. D-111 is the later branch where a cell is present and stale. Finder was `c808da505d0a`.

- [x] **D-138** — **medium** — **[DRY]** the batch prune follows the first duplicate binding and still emits the later rows
  - Location: `jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java:1129-1134` (`buildPruneIndex`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:514-517` (`readArchive`)
  - Context: `buildPruneIndex` stores only the first `BootBinding` for a key. The flush walk follows that row. Both emit loops still write every `bm.bindings` row whose key was reached. `Pruner.readArchive` and `pruneLinkEntries` throw on the second identity.
  - Effect: Two boot bindings with one identity and different `refs` produce a batch jar whose closure is the first binding's, including both binding rows. The live pruner and the self-hosted pruner refuse that archive before any filtered zip exists.
  - Verification: fresh-context subagent `01a1aa37-ff8f-7781-8b9f-3247653d58f5` re-read `buildPruneIndex`, the emit loops, `readArchive`, and `pruneLinkEntries` and confirmed, tag DRY. Not D-094 or D-097. Finder was `eccd8aa046d4`.

- [x] **D-139** — **medium** — **[DRY]** the batch reachability walk skips a binding the live walk says is missing
  - Location: `jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java:1214-1217` (`buildPruneIndex`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:689-692` (`reachable`)
  - Context: The flush walk records the key and continues when `byKey` has no binding. `computeReached` does the same. `Pruner.reachable` and `pruneLinkEntries` throw `reachable binding is missing` for that key.
  - Effect: A flush root whose `refs` name an identity that no manifest binds still returns a `PruneIndex` and a pruned jar. The live pruner throws and does not write the staged jar.
  - Verification: fresh-context subagent `01a1aa37-ff8f-7781-8b9f-325316b6447f` re-read the flush continue, `computeReached`, `Pruner.reachable`, and `pruneLinkEntries` and confirmed, tag DRY. Not D-092 or D-094. Finder was `eccd8aa046d4`.

- [x] **D-140** — **medium** — **[CLEAN]** `allowUserFfi` stores an `Addr` through a StablePtr store
  - Location: `jvm/rts/src/ghcjvm/rts/StablePtrCells.java:410-412` (`storeCell`)
  - Context: The comment says no payload bytes are stored. With `ghcjvm.allowUserFfi`, an `Addr` value is written with `setLong` of its `wordBits` and the method returns before `setLiftedCells`. The flag-off path calls `StablePtrOps.requireCarrier`, which refuses a non-`StablePtr`. `writeStablePtrOffAddr` calls `storeCell` with no earlier return.
  - Effect: `writeStablePtrOffAddr#` of an `Addr` stores that address word and leaves the lifted table unchanged. The flag-off path refuses the value.
  - Verification: fresh-context subagent `01a1aa3b-f2b9-7011-a1ee-d53c6bde5d17` re-read `storeCell` and `writeStablePtrOffAddr` and confirmed, tag CLEAN. Not D-111 or D-133. Finder was `c808da505d0a`.

- [x] **D-141** — **medium** — **[CLEAN]** a zero-length byte-array/address copy skips the profile refusal
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java:59-62` (`toAddr`), `jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java:103-106` (`fromAddr`)
  - Context: With `ghcjvm.checkPrimBounds`, both methods return when `len` is 0, before `checkedNativeDst` and `snapshotAddr`. Those helpers refuse a pure address, a static destination, a closed native owner, and a past-end base. The class comment says a zero-length range accepts an end-exact base and refuses a past-end one. `AddrCopyOps.copyImpl` still checks a zero-length span.
  - Effect: `copyByteArrayToAddr#` and `copyAddrToByteArray#` of length 0 succeed for a pure address, a static destination, a closed owner, or a past-end base while the flag is on. The same call with the flag off throws. `copyAddrToAddr#` still refuses that span.
  - Verification: fresh-context subagent `01a1aa3b-f2b9-7011-a1ee-d54051a2a23b` re-read both early returns, the helpers, and `AddrCopyOps.copyImpl` and confirmed, tag CLEAN. Not D-122. Finder was `c808da505d0a`.

- [x] **D-142** — **low** — **[CLEAN]** `useRawWords` stores a null `Addr` as a zero word
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java:97-100` (`writeAddrArray`), `jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java:138-141` (`writeWord8ArrayAsAddr`)
  - Context: When `useRawWords` is true (`ghcjvm.checkPrimBounds` or `ghcjvm.allowUserFfi`), both stores write `0L` for a null value and return. The flag-off arms throw `REFUSED: writeAddrArray# with null value Addr` before `writeInt64Off` or `writeInt64OffAt`. The emitter's `checkcast` to `Addr` does not reject null.
  - Effect: A null pointer store succeeds and leaves a zero word. The same call with both flags off throws before any store.
  - Verification: fresh-context subagent `01a1aa3b-f2b9-7011-a1ee-d55665624d1e` re-read both stores and the emitter `checkcast` and confirmed, tag CLEAN. Not D-110. Finder was `c808da505d0a`.

Five rounds, each with disjoint parallel slices and all four axes, reviewed the working tree pinned at `5faee9ee1e8ef34d8d94e81f72b19c89e484c90b`. The uncommitted `Codegen.java` algebraic-case hunk in that tree is now `47982ab7f`. Round 1 partitioned `Codegen.java` and `MallocOps.java`. Round 2 covered Admission, Scheduler, Linker, the self-hosted bootstrap, and the plan sidecars. Round 3 covered Fiber, Dispatcher, PAP and catch, weak tracing, both halves of `ByteArray`, thunks, address and StablePtr operations, the posix helpers, and the RTS entry points. Round 4 covered the validator package, `Primops`, compiler `Main` and the source driver, and the foreign-wait, strerror, STM, and iconv lanes. Round 5 re-read stack limits, the prune rule seam, the sidecar gate, admitted labels against emit and `invokeForeign`, the errno cell, and the FFI address paths. The union is `jvm/compiler`, `jvm/rts`, and `jvm/validator`. Open rows are D-069 through D-142 (50 CLEAN, 11 DRY, 11 PERF, 2 YAGNI). A candidate a second reader rejected is not in this list. D-001..D-068 are unchanged.

## Multi-review loop (2026-11-11)

Read-only pass at `54a43b33a`. Product code was not modified. Each open row below was named by one reader, confirmed by two fresh readers who did not see that writeup, then re-read here. A split or a rejected claim is not listed. D-001..D-142 stay as they are.

- [x] **D-143** — **high** — **[CLEAN]** a same-fd relock drops the previous `(dev, ino)` hold
  - Location: `jvm/rts/src/ghcjvm/rts/PosixFdTable.java:214-239` (`lockFile`)
  - Context: The same-fd arm returns early only when `existing.dev() == dev && existing.ino() == ino`. A second call for that fd and a different inode skips that arm. The scan then `continue`s when the map key is this fd, so the old record is not treated as a hold. `FD_TO_LOCK.put` replaces the fd entry.
  - Effect: After `lockFile(5, 1, 1, 1)` and `lockFile(5, 2, 2, 0)`, file `(1, 1)` is no longer in the map. `lockFile(9, 1, 1, 1)` returns 0. Not D-129: that row was the arm that returned success and took no lock. This method records a lock, then drops the previous identity.
  - Verification: double-verified. Both readers quoted the same-dev test and the `put` at line 238. Re-read here.
  - Fix direction: On a same-fd, different-inode call, keep the old `(dev, ino)` hold or refuse. Do not replace the only record of that hold.
  - Add a case: `lockFile(5,1,1,1)` then `lockFile(5,2,2,0)` then `lockFile(9,1,1,1)` returns `-1`.
  - Resolution (2026-11-12): Refused conflicting same-fd relock on a different `(dev, ino)` in `PosixFdTable.lockFile` while preserving the existing hold (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-144** — **high** — **[CLEAN]** `checkFrameDiscipline` returns before a `pushW` or a bare `reserve`
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:4119-4166` (`newCarrier`, the early return), `jvm/rts/src/ghcjvm/rts/Fiber.java:516-517` (`pushW`)
  - Context: `newCarrier` is set only for `ApplyFrame` or `Fiber.pushR`. `frame` is also set for `reserve`, `reserveCurrentSegment`, `reserveFailed`, `pushW`, and the pops. The gate is `if (!frame || !newCarrier) return;` before the single-reserve and reserve-before-push refusals.
  - Effect: A finished method whose only frame op is `pushW`, or a `reserve` whose boolean is popped, never reaches those refusals. `pushW` is `ws[wsp++] = v` with no reserve. The refusal `frame carrier without a reserve or pop role` is unreachable without `newCarrier`.
  - Verification: double-verified. Both readers quoted the early return and the `newCarrier` set. Re-read here.
  - Fix direction: Run the reserve and pop rules for every `frame` op, including `pushW` and a bare `reserve`.
  - Add a case: `verify` of `aload 1; ldc_long 1; invokevirtual Fiber.pushW; aload 1; ldc 0; ldc 1; invokevirtual Fiber.reserve; pop; ldc 0; ireturn` throws `FinishedRefused`.
  - Resolution (2026-11-12): Enforced `checkFrameDiscipline` reserve/pop rules across all frame ops including `pushW` and bare `reserve` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53, `FinishedModuleReplayCheck` 285/285).

- [x] **D-145** — **high** — **[CLEAN]** the boxed-Double entry does not require the reserve-failure branch
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:2329-2334` (`checkDoubleCaseEntryWindow`), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:1910-1918` (`boxedWordCallFailureWindow`)
  - Context: The Double entry refuses unless there is one `reserve` and `hasReserveWindow(code, "reserve", 0, 1)`. It does not require `ifne`, `reserveFailed`, and `ireturn`. `boxedWordCallFailureWindow` requires that sequence for the boxed-word entry.
  - Effect: `reserve` then `pop` still counts as the one `(0, 1)` reserve. A failed reserve falls into the success path and `buildCollection` accepts the entry.
  - Verification: double-verified. Both readers quoted the `hasReserveWindow` test and the absence of the failure ops. Re-read here.
  - Fix direction: Require the same untouched failure window on that single `reserve`.
  - Add a case: a boxed-Double entry whose reserve boolean is `pop`ped is refused before emission.
  - Resolution (2026-11-12): Required the untouched `ifne`/`reserveFailed`/`ireturn` failure window on boxed-Double entry reserves in `ModuleCodeWriter.checkDoubleCaseEntryWindow` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-146** — **high** — **[CLEAN]** a `control0#` multi case still demands one result
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:1777-1785` (op-result bypass), `jvm/compiler/src/ghcjvm/compiler/Admission.java:1852-1866` (multi-alt count), `jvm/compiler/src/ghcjvm/compiler/Primops.java:101-108` (`resultSlots`)
  - Context: The op-result arm admits a `control0#` bundle other than one lifted lane. The multi-alt arm still sets `want` from `Primops.spec(name).resultSlots()` for every supported scrutinee. `resultSlots` counts non-void reps. The registered `control0#` results are void plus one lifted, so `want` is 1.
  - Effect: A multi case whose alt has the bundle the op-result arm just admitted (`(# Int#, Double#, Int #)` is three non-void binders) is refused with `expected 1 results` before `ContinuationFamily` sees it. Not D-119: that row is the op-result gate, which this tree bypasses. This row is the alt-binder count below it.
  - Verification: double-verified. Both readers quoted `resultSlots()` at line 1855 with no `control0#` bypass. Re-read here.
  - Fix direction: For `control0#`, compare non-void alt binders to `op.resultReps()`, not `spec.resultSlots()`.
  - Add a case: a multi case on `control0#` with result reps `[int, double, lifted]` and three non-void binders is admitted.
  - Resolution (2026-11-12): Matched `control0#` multi-case alternative binders against `op.resultReps()` matching `ContinuationFamily.receiver` in `Admission` (`eee845f91`, `DefectsAdmissionWaveCheck` 18/18).

- [x] **D-147** — **high** — **[CLEAN]** an unpublished idle census still raises deadlock
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:1930-1962` (fresh collect), `jvm/rts/src/ghcjvm/rts/Scheduler.java:1976-1986` (raise walk)
  - Context: The raise walk skips fibers in `idleRetained`. That set is replaced only when `fresh.published()` is true and the pass is not aborted. A null, unpublished, `SNAPSHOT_FAILED`, or thrown collect leaves the previous set, or an empty one, and does not return. The walk then assigns `RtsExceptions.nonTermination()` for a blocked thunk and the MVar and STM payloads for those waits.
  - Effect: A census that does not publish still injects `blockedIndefinitely` or `nonTermination` into blocked waiters. Not D-088: that row skipped fibers the census had marked retained. This row is the walk when the census did not publish a retained set.
  - Verification: double-verified. Both readers quoted the `published()` guard and `nonTermination()` at line 1986. Re-read here.
  - Fix direction: On any non-published collect, or any exception from the collect, return without raising.
  - Add a case: `serviceIdleAllowUserFfi` with `collectRuntime` returning an unpublished result leaves the blocked MVar waiter `BLOCKED`.
  - Resolution (2026-11-12): Returned without raising deadlock/nonTermination in `Scheduler` whenever an idle census fails to publish or throws (`d5ab51d96`, `Wave9PackagedFastAndSchedDefectsCheck`).

- [x] **D-148** — **high** — **[CLEAN]** a scheduling-spine scope does not require `savedW == 0`
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:1634-1636` (`checkSpineScope`), `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:1309-1314` (matched scope skips the generic pop), `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:2739-2741` (`checkSavedRefPopWindows`)
  - Context: The scope check refuses when `info.savedR() != saved` and does not read `savedW`. A matched scope takes the empty arm and does not call `checkSavedRefPopWindows`. That generic check refuses `info.savedW() != 0` on a stored pop.
  - Effect: A `RETURN_POINT` with `savedW == 1` and a matching scope passes `verifyWithSpineScopes`. The same method with no scope is refused by the generic one-REF lane.
  - Verification: double-verified. Both readers quoted `info.savedR() != saved` and the skip of `checkSavedRefPopWindows`. Re-read here.
  - Fix direction: Refuse the scope unless `info.savedW() == 0`.
  - Add a case: `verifyWithSpineScopes` on a resume with `savedW=1`, `savedR=1`, and a matching scope throws the saved-lanes refusal.
  - Resolution (2026-11-12): Refused scheduling-spine scopes with `info.savedW() != 0` in `FinishedModuleReplay.checkSpineScope` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-149** — **high** — **[CLEAN]** `bindingId` is not injective
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:294-298` (`bindingId`)
  - Context: The key is `unit/module/name;entity;ns;ord;parent` with no escaping. Java string conversion turns a null `parent` into the characters `null`. A semicolon moved from `name` into `entity` produces the same text as the unmoved pair.
  - Effect: `resolveSpineScope` and the duplicate-scope check compare these strings. A scope built for one binding attaches to the other, and the matched-scope skip in D-148 then applies to the wrong method.
  - Verification: double-verified. Both readers quoted the concatenation at line 296. Re-read here.
  - Fix direction: Match `Binding` by structured equality, or length-prefix every field.
  - Add a case: two bindings that differ only by `parent == null` versus `parent` equal to `"null"` do not share `bindingId`.
  - Resolution (2026-11-12): Made `FinishedModuleReplay.bindingId` injective via length-prefixed fields and distinct null marker (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-150** — **high** — **[CLEAN]** the boxed-word reserve window is not the failure-checked call
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:1863` (`findInvoke`), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:1892-1893` (`checkBoxedWordCallEntryWindow`), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:2410-2420` (`hasReserveWindow`)
  - Context: `boxedWordCallFailureWindow` is called on the first `reserve`. `hasReserveWindow` returns true for any later `reserve(0, 1)`. The entry test never requires `reserves == 1`.
  - Effect: An entry can `reserve(9, 9)` with a normal failure branch, then `reserve(0, 1)`, and pass. The operand window and the failure window are not the same call.
  - Verification: double-verified. Both readers quoted line 1892 and the split between `findInvoke` and `hasReserveWindow`. Re-read here.
  - Fix direction: Require exactly one `reserve`, and point the operand window and the failure branch at that index.
  - Add a case: a boxed-word entry whose first `reserve` is `(9, 9)` and whose later `reserve` is `(0, 1)` is refused.
  - Resolution (2026-11-12): Required a single `reserve` and bound both operand and failure windows to that exact call in `ModuleCodeWriter.checkBoxedWordCallEntryWindow` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-151** — **high** — **[DRY]** user-FFI `st_size` and `BUFSIZ` are the Darwin literals
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:1911-1912` (`__hscore_bufsiz`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:1935-1940` (`__hscore_st_mode`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:1956-1959` (`__hscore_st_size`), `jvm/rts/src/ghcjvm/rts/PosixTermOps.java:174-178` (Darwin versus Linux layouts)
  - Context: `__hscore_bufsiz` returns `1024L`. `__hscore_st_mode` reads a short at offset 4. `__hscore_st_size` reads a long at offset 96. `PosixTermOps` Darwin layout is mode 4, size 96, bufsiz 1024. The Linux x86_64 layout is mode 24, size 48, bufsiz 8192. `__hscore_st_mtime` in the same switch calls `PosixTermOps.statMtime`.
  - Effect: On Linux, user-FFI `st_size` reads the Darwin size offset and `BUFSIZ` is 1024. Not D-077: that row is the open-flag literals. Not D-130: that row is `st_mtime`, which now calls `PosixTermOps`.
  - Verification: double-verified. Both readers quoted the get at offset 96 and `return 1024L`. Re-read the three arms and both layout rows here.
  - Fix direction: Route these arms through `PosixTermOps.bufsiz`, `statMode`, and `statSize`.
  - Add a case: on a Linux layout, the `__hscore_st_size` arm returns the long at `stSizeOff()` (48), not the long at 96.
  - Resolution (2026-11-12): Routed user-FFI `__hscore_bufsiz`, `__hscore_st_mode`, and `__hscore_st_size` through `PosixTermOps` platform layouts (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-152** — **medium** — **[CLEAN]** scope undo restores `env` and leaves reps and join arity
  - Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:1225-1233` (`rollbackScope`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:1900` (`localReps.put`), `jvm/compiler/src/ghcjvm/compiler/Admission.java:1906` (`joinArity.put`)
  - Context: `rollbackScope` only `put`s or `remove`s keys in `env`. A let writes every binder into `localReps` before the binder is in `env`, and a join writes `joinArity`. Neither map is in the undo log. The case arm writes `localReps` the same way and rolls back only `env`.
  - Effect: After the inner scope, `argReps` still sees the inner reps while `valueVar` sees the outer local. A join of arity 2 shadowed by a join of arity 1 keeps arity 1, so a later 2-arg jump is rejected.
  - Verification: double-verified. Both readers quoted `rollbackScope` and the two `put`s. Re-read here.
  - Fix direction: Push and pop `localReps` and `joinArity` in the same undo log as `env`.
  - Add a case: outer `x :: Int#`, non-recursive `let x` whose binder reps are `[float]`, RHS `+# x 0#`. Admission accepts the outer `Int#`.
  - Resolution (2026-11-12): Tracked `localReps` and `joinArity` alongside `env` in `Admission` scope rollback (`eee845f91`, `DefectsAdmissionWaveCheck` 18/18).

- [x] **D-153** — **high** — **[CLEAN]** `pushCompiled` does not have to keep its failure edge
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:1869-1885` (`checkCatchInstallWindows`)
  - Context: The method requires the two ops before `CatchFrame.pushCompiled` to be `aload 1` and `getfield Fiber.mask`. It does not require the returned boolean to feed `ifne` / `reserveFailed` / `ireturn`. `checkSpinePrefix` in the same file does require that failure edge for its reserve.
  - Effect: `aload 1; getfield mask; invokestatic pushCompiled; pop` passes. A false return from the reserve inside `pushCompiled` is discarded. The comment says only the mask operand is pinned; the boolean result is the hole that comment does not close.
  - Verification: double-verified. Both readers quoted the `aload`/`getfield` pair at line 1877 and the missing `ireturn` requirement. Re-read here.
  - Fix direction: Require the same untouched failure edge `checkSpinePrefix` already requires, and refuse a popped boolean.
  - Add a case: `verify` of a method that pops the `pushCompiled` boolean throws `FinishedRefused`.
  - Resolution (2026-11-12): Required the untouched `ifne`/`reserveFailed`/`ireturn` failure edge on `CatchFrame.pushCompiled` in `FinishedModuleReplay.checkCatchInstallWindows` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53, `FinishedModuleSpineCheck` 32/32).

- [x] **D-154** — **high** — **[CLEAN]** a flush that never steps still counts the main drive's `d.more`
  - Location: `jvm/rts/src/ghcjvm/rts/Main.java:647-651` (flush loop), `jvm/rts/src/ghcjvm/rts/Main.java:764-768` (`flushBreach`)
  - Context: The flush copies `fd.steps = d.steps` and steps only while `fd.steps < stepCap`, assigning `d.more` inside that condition. When the main drive has already counted `stepCap` successes, the assignment does not run. `DriveState.more` defaults to false, so `fd.more` stays false. `flushBreach` still evaluates `d.more || fd.more`. The main breach at line 585 does not fire when `stopOnRootDone` and the main root is `DONE`, so flush is entered with `d.more` still true from the last main step.
  - Effect: A clean main that used the whole step budget and finished its root reports a flush breach for a flush fiber that never ran. Not D-114: that row missed a cap crossed inside the foreign wait. This row is the stale main `d.more` when the flush loop runs zero times.
  - Verification: double-verified. Readers `…80d1b370d022` and `…80ee221aea6a` quoted `d.more || fd.more` at line 766 and the skipped assignment. Re-read here.
  - Fix direction: Leave `d.more` false until the flush loop itself calls `stepCapability`, or have `flushBreach` ignore `d.more` when `fd.steps` never advanced.
  - Add a case: main ends at `stepCap` with its root `DONE` and `d.more` true; the flush fiber is queued and never stepped; `flushBreach` is false.
  - Resolution (2026-11-12): Tracked flush-loop execution independently from stale main-drive `d.more` in `Main.driveFlushLoop`/`flushBreach` (`d5ab51d96`, `Wave9PackagedFastAndSchedDefectsCheck`).

- [x] **D-155** — **high** — **[CLEAN]** a one-resume spine is not a scheduling group
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:1378` (`isSchedulingGroupCandidate`), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:1209-1230` (caller)
  - Context: The method returns false when `positions.size() <= 2`, before it reads `spineScopes`. The comment above it says the native envelope proves one entry `FUNCTION` plus resume `RETURN_POINT`s. The caller adds a scheduling group only when this method returns true. A two-position binding then falls through to `checkEntryResumePair`.
  - Effect: An entry plus one resume, with a non-empty scope list, never calls `checkSchedulingGroup` and is not recorded in `schedulingGroups`.
  - Verification: double-verified. Readers `01a1cd83-d870-7633-b475-a6734e6a8646` and `…a68dbb0f8154` quoted the `size() <= 2` return. Re-read here.
  - Fix direction: Admit a size-2 list when the scopes name that entry and that one resume.
  - Add a case: one `FUNCTION` and one `RETURN_POINT` that share a spine scope are returned in `schedulingGroups`.
  - Resolution (2026-11-12): Admitted 2-method (`FUNCTION` + 1 `RETURN_POINT`) spine-scoped bindings in `ModuleCodeWriter.isSchedulingGroupCandidate` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-156** — **high** — **[CLEAN]** exact `build` drops every context except a refused private-info list
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:462` (`build` calls `join`), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:482-484` (private-info refuse), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:569-572` (empty lists)
  - Context: `join` throws only when `privateInfos` is non-empty. It then builds `Parts` with eight `List.of()` values: private, lexical, body literals, constructor layouts, algebraic, local-function, spine scopes, and captured thunks. The collection path validates those lists from the spec. `build` emits from `join`.
  - Effect: A spec that carries lexical rows, spine scopes, or captured-thunk rows still emits. Those rows are neither refused nor checked.
  - Verification: double-verified. Readers `…a691506fe8c9` and `…a6a349b460ce` quoted the empty lists at lines 569-572. Re-read `join` and the `Parts` fields here.
  - Fix direction: Refuse a non-empty lexical, spine, captured-thunk, algebraic, local-function, body-literal, or constructor-layout list on this path, the same way private infos are refused.
  - Add a case: `build` of a five-method spec with one spine scope throws `FinishedRefused` before emission.
  - Resolution (2026-11-12): Refused non-empty lexical, body-literal, constructor-layout, algebraic, local-function, spine-scope, and captured-thunk contexts on exact `ModuleCodeWriter.build` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-157** — **high** — **[CLEAN]** a static `fromAddr` stores the payload and then throws on the NUL
  - Location: `jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java:140-148` (`fromAddr` `STATIC`), `jvm/rts/src/ghcjvm/rts/ByteArray.java:426-429` (`writeInt8` bounds)
  - Context: For `n > 0` the method `copyFromSegment`s `head` payload bytes, then `writeInt8(off + head, 0)` when `head < n`. `writeInt8` calls `bounds` before the store. The `n == 0` arm returns after a zero-length copy.
  - Effect: A destination that fits the literal bytes and not the extra NUL keeps those bytes and then throws `IndexOutOfBoundsException`. Not D-141: that row is the zero-length copy, which returns at line 138.
  - Verification: double-verified. Readers `…a6b132ebd707` and `…a6cc7efc6b56` quoted the `copyFromSegment` at line 141 ahead of `writeInt8`. Re-read here.
  - Fix direction: Reject `off + n` against the destination length before any payload byte is stored.
  - Add a case: `fromAddr` of a one-byte static literal plus its NUL into a one-byte `ByteArray` leaves that array unchanged and throws.
  - Resolution (2026-11-12): Validated destination span including trailing NUL before copying static bytes in `ByteArrayAddrCopyOps.fromAddr` (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-158** — **high** — **[CLEAN]** boxed `bigNatCompare` trims the limb shape the raw compare keeps
  - Location: `jvm/rts/src/ghcjvm/rts/BigNatOps.java:2348` (`bigNatCompare`), `jvm/rts/src/ghcjvm/rts/BigNatOps.java:177-185` (`compareByteArrays`), `jvm/rts/src/ghcjvm/rts/BigNatOps.java:161-166` (`compareRawLimbs`)
  - Context: `compareRawLimbs` returns `Integer.compare(an, bn)` on `nLimbs` with no trim. Its comment says `bigNatCompare` uses that order, so the untrimmed `[0]` from `bigNatXorWord#` compares greater than `[]`. `bigNatCompare` calls `compareByteArrays`, which drops a high zero limb before comparing lengths. The word compares at lines 713-737 call `compareRawLimbs`.
  - Effect: Boxed `Ordering` reports equal for a one-limb zero and an empty `BigNat#`. `bigNatEq#` on the same arrays reports not equal.
  - Verification: double-verified. Readers `01a1cd87-084d-7d31-af97-0ff0f9b671a7` and `01a1cd87-084e-7c11-b535-c41dc58a6ea9` quoted `compareByteArrays` at line 2348 and the trim loop. Re-read both helpers here.
  - Fix direction: Call `compareRawLimbs` from `bigNatCompare`.
  - Add a case: `bigNatCompare` of a one-limb zero and an empty array selects the `GT` constructor.
  - Resolution (2026-11-12): Aligned boxed `BigNatOps.bigNatCompare` with `compareRawLimbs` untrimmed limb ordering (`db0bf09a4`, `Wave9BigNatCheck`).

- [x] **D-159** — **high** — **[CLEAN]** a `killThread#` block returns `BLOCK` without clearing `directDepth`
  - Location: `jvm/compiler/src/ghcjvm/compiler/Codegen.java:4281-4289` (BLOCK return), `jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java:114` (`arrangePark`), `jvm/rts/src/ghcjvm/rts/KillThreadOps.java:160-161`, `jvm/rts/src/ghcjvm/rts/Fiber.java:686` (`park`), `jvm/rts/src/ghcjvm/rts/Fiber.java:1087` (`tryEnterDirect`)
  - Context: The direct-call BLOCK arm `ireturn`s with no `leaveDirect`. The comment says `park()` already zeroed `directDepth`. `Fiber.park` does that at line 686. `killThread` returns `Abi.BLOCK` when `throwTo` returns `"blocked"`. That path calls `arrangePark`, which sets `FiberState.BLOCKED` and does not assign `directDepth`. `tryEnterDirect` increments `directDepth` before the direct invoke.
  - Effect: A same-module direct call that blocks in `killThread#` unwinds the Java frames and leaves every grant in `directDepth`. A later `tryEnterDirect` on that fiber still sees them. `Fiber.park` is not on this path, so the zero the comment relies on does not run.
  - Verification: double-verified. Readers `01a1cd87-084e-7c11-b535-c44c3b68438d` and `01a1cd87-084e-7c11-b535-c458e6d0b596` quoted the BLOCK `ireturn` and the missing `directDepth` store in `arrangePark`. Re-read `killThread`'s `"blocked"` return here.
  - Fix direction: Zero `directDepth` in `arrangePark` under the same lock, before `BLOCKED`, or have the BLOCK arm's producer be only `Fiber.park`.
  - Add a case: `tryEnterDirect` then `killThread` against a live target returns `BLOCK` and leaves `directDepth == 0`.
  - Resolution (2026-11-12): Zeroed `sender.directDepth` in `ThrowToBlocker.arrangePark` before parking `killThread#` (`d5ab51d96`, `Wave9PackagedFastAndSchedDefectsCheck`).

- [x] **D-160** — **high** — **[CLEAN]** a factory stage store may replace the captured bank array
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/LexicalFinishedChecks.java:774-782` (overwrite gate), `jvm/compiler/src/ghcjvm/compiler/finished/LexicalFinishedChecks.java:878-879` (`checkOfRef1Window`), `jvm/compiler/src/ghcjvm/compiler/finished/LexicalFinishedChecks.java:768-772` (approved read)
  - Context: An `astore` into a capture-array local is refused only when it is neither the `captureRefs`/`captureWords` result nor a `factoryStages` position. `checkOfRef1Window` records `StagePos(method, staged.slot(), at - 6)` for the scratch `astore` and does not require that slot to be distinct from the capture local. An `aload` of that local is allowed when the index is in `copiedArrayLoads`. `checkOfWord1Ref1Window` records the same kind of stage at `at - 7`.
  - Effect: A factory window whose scratch `astore` overwrites the `captureRefs` local passes, and the approved constructor `aload` of that local passes with it.
  - Verification: double-verified. Readers `01a1cd83-d870-7633-b475-a6d3b378ab34` and `01a1cd83-d870-7633-b475-a6ee0fcb799e` quoted the `!copyResult && !factoryStage` test at line 780. Re-read the stage registration here.
  - Fix direction: Refuse a factory stage slot that is already a capture-array local.
  - Add a case: an `ofRef1` window whose `at - 6` `astore` uses the `captureRefs` local throws `FinishedRefused`.
  - Resolution (2026-11-12): Refused factory stage scratch `astore` slots colliding with capture-array locals in `LexicalFinishedChecks` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [ ] **D-161** — **high** — **[CLEAN]** a width-2 case scrutinee is lowered to its first slot
  - Location: `backend/lowering/lower.py:326-337` (`_value_slot`), `backend/lowering/lower.py:446` (`_lower_case`), `backend/lowering/lower.py:424` (strict-seq alias)
  - Context: `_value_slot` refuses only an empty dest tuple, then returns `dests[0]`. The branching-case arm sets `src = _value_slot(dests)` and does not refuse `len(dests) != 1`. The strict-seq arm aliases `expr.bound` to the same slot.
  - Effect: A scrutinee that lowers to two slots, including an unboxed pair, is dispatched and bound on the first slot. The second slot is not the case source.
  - Verification: double-verified. Readers `01a1cd87-084e-7c11-b535-c46f70ab099e` and `01a1cd87-084e-7c11-b535-c476710f637b` quoted `return dests[0]` at line 337. Re-read the case caller here.
  - Fix direction: Refuse a value use whose dest tuple length is not 1.
  - Add a case: lowering `case` of a two-slot scrutinee raises `Refusal` before `OpCase`.

- [x] **D-162** — **medium** — **[CLEAN]** the plan presence proof still takes the group-level decoy
  - Location: `jvm/compiler/src/ghcjvm/compiler/PlanBridge.java:211-215` (`requireOneBinding`), `jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java:225-229` (`gateSourceShape`)
  - Context: `requireOneBinding` counts the group when `binder` is a map and the group contains `rhs`. Only the `else` walks `binds`. A group with both is not refused. `gateSourceShape` throws when `binds` is present together with `binder` or `rhs`.
  - Effect: A group whose `binder`/`rhs` is not the plan worker, and whose real worker sits in `binds`, produces no hit. A group whose `binder` is the worker, with someone else in `binds`, counts as the one hit. Not D-106: that row is the worker shape gate, which now refuses the mix.
  - Verification: double-verified. Readers `01a1cd91-6119-77b0-ad99-74c2fb40a34a` and `01a1cd91-6119-77b0-ad99-74d9855c0d7b` quoted the `if`/`else if` at line 211. Re-read both gates here.
  - Fix direction: Accept only `kind: "bind"` groups, walk `binds`, and refuse a group that also has `binder` or `rhs`.
  - Add a case: a group with the worker only inside `binds` and a different group-level `binder`/`rhs` is refused with `no admitted binding`.
  - Resolution (2026-11-12): Restricted `PlanBridge.requireOneBinding` to pure `kind: "bind"` groups walking `binds` and refusing mixed `binder`/`rhs` decoys (`36824a026`, `DefectsPlanPruneWaveCheck` 117/117).

- [x] **D-163** — **medium** — **[DRY]** the plan bridge's method-name class is narrower than `PlanVerify`
  - Location: `jvm/compiler/src/ghcjvm/compiler/PlanBridge.java:165-168`, `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:343-349`
  - Context: After `PlanVerify.verify`, the bridge requires every character after the leading `b` to pass `Character.isDigit`. `PlanVerify` allows `A–Z`, `a–z`, `_`, and `$` under the same `` `b<label>` `` rule.
  - Effect: `PlanVerify` accepts `bA`, `b_0`, and `b$x`. `PlanBridge.select` then refuses them with `method name must be b<label>`. `b0` still selects.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7d7eb63c4a4b` and `01a1cd91-611a-7793-ae39-7d8aad5f6b4a` quoted both character tests. Re-read both loops here.
  - Fix direction: Use `PlanVerify`'s ASCII class for the bridge loop.
  - Add a case: a plan `PlanVerify` accepts with `"name":"bA"` is selected by `PlanBridge`.
  - Resolution (2026-11-12): Unified `PlanBridge` method-name validation with `PlanVerify` (`36824a026`, `DefectsPlanPruneWaveCheck` 117/117).

- [x] **D-164** — **high** — **[CLEAN]** a C-finalizer downcall throw after the claim drops the Haskell finalizers
  - Location: `jvm/rts/src/ghcjvm/rts/Weak.java:511-517` (`finalizeExplicit`), `jvm/rts/src/ghcjvm/rts/WeakTrace.java:638-658` (`drive`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:1211-1212` (`invokeCFinalizer`)
  - Context: Validation runs before the `LIVE → DEAD` claim. The claim then nulls `action`. `finalizeExplicit` calls `runCFinalizers` before it returns the frozen action. `drive` claims every dead weak, sweeps, runs C finalizers, and only then builds the `PassResult`. `invokeCFinalizer` wraps a downcall failure as `IllegalStateException`. `drive` catches only `UnsupportedRootException`.
  - Effect: The exception leaves `drive` before `PassResult` is returned, so the `Death` records already claimed in that pass are not handed to the Haskell finalizer spawn. The weaks are already `DEAD` and their actions are null. Not D-099: that row's pre-claim validation is present. This row is the downcall throw after the claim.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7d9406ee6db3` and `01a1cd91-611a-7793-ae39-7da7fec34628` quoted `runCFinalizers` at line 651 ahead of `return new PassResult`. Re-read the claim, the catch, and the `IllegalStateException` wrap here.
  - Fix direction: Publish the frozen Haskell actions before the C calls, and do not drop those records when a C call throws.
  - Add a case: one pass kills two weaks; the first C downcall throws; the second weak's Haskell action is still spawned.
  - Resolution (2026-11-12): Captured Haskell finalizer actions before C finalizers and isolated C-finalizer downcall throws in `Weak`/`WeakTrace` so sibling Haskell finalizers still spawn (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-165** — **medium** — **[CLEAN]** the boxed-word W1 read accepts any `lstore` slot
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:2531-2532` (W1 read), `jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java:2568-2569` (saved-word restore)
  - Context: The incoming W1 read is counted when op `i + 6` is an `lstore`, with no `slot()` test. The bound `local.slot() < 2` applies to the saved-word restore at `pop + 1`, not to this read.
  - Effect: `lstore 0` is the one accepted W1 read. That store is a long and covers locals 0 and 1.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7db90233a97c` and `01a1cd91-611a-7793-ae39-7dc4cebc71bb` quoted the unguarded `lstore` at line 2532. Re-read both stores here.
  - Fix direction: Require the W1 `lstore` slot to be at least 2 and inside `maxLocals`.
  - Add a case: a boxed-word resume whose W1 read is `lstore 0` is refused.
  - Resolution (2026-11-12): Enforced `slot >= 2` and two-slot `maxLocals` bounds on boxed-word W1 `lstore` reads in `ModuleCodeWriter` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-166** — **medium** — **[CLEAN]** finished-method JSON accepts a leading zero
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java:5591-5628` (`number`)
  - Context: The comment calls the grammar strict JSON and refuses only a leading plus. The digit loop takes every digit, including a run that starts with `0`. An integral value is `Long.valueOf(raw)`.
  - Effect: The characters `01` parse as `1`. Not D-105: that row is `PlanJson.number`. This reader is the finished-method parser.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7dd938197832` and `01a1cd91-611a-7793-ae39-7de1a97facde` quoted the digit loop at line 5598 and `Long.valueOf`. Re-read here.
  - Fix direction: Refuse an integer part that has a leading zero and more than one digit, and refuse a leading plus.
  - Add a case: `number()` on `01` throws `FinishedRefused`.
  - Resolution (2026-11-12): Refused leading-zero multi-digit integers and leading plus in `FinishedModuleReplay` strict JSON number parsing (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-167** — **medium** — **[CLEAN]** a `function_id` resume skips the `entry_label` check
  - Location: `jvm/compiler/src/ghcjvm/compiler/finished/LexicalInfoContext.java:277-281`
  - Context: A `Resume` looks for an in-thunk parent with the same `functionId`. When none is found and `functionId` is non-null, the loop `continue`s. The comparison `resume.entryLabel() != parentLabel` is the next statement.
  - Effect: A resume that names a `function_id` and is not inside a thunk is accepted with any `entry_label`, including one that is not the containing entry.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7df56a7e4742` and `01a1cd91-611a-7793-ae39-7e0de7e17b6b` quoted the `continue` at line 278. Re-read here.
  - Fix direction: Still require `entry_label` to name the owner entry when no in-thunk parent exists.
  - Add a case: a `function_id` resume whose `entry_label` is not the owner entry throws the entry-label refusal.
  - Resolution (2026-11-12): Enforced `entry_label == parentLabel` for `function_id` resumes outside thunks in `LexicalInfoContext` (`0cd900f4a`, `DefectsFinishedWaveCheck` 53/53).

- [x] **D-168** — **high** — **[CLEAN]** the `ENTER` switch arm does not consult fuel
  - Location: `jvm/rts/src/ghcjvm/rts/Dispatcher.java:197-204` (`case Abi.ENTER`), `jvm/rts/src/ghcjvm/rts/Dispatcher.java:97-108` (fast-loop `ENTER`)
  - Context: For a `Con` or `Pap`, the switch arm sets `status = Abi.CONTINUE` and does not read `f.fuel`. The fast loop in the same method, taken only when `ALLOW_USER_FFI && !f.checking`, sets `YIELD` when `f.fuel <= 0` before continuing. Outside that loop, `code.run` returning `ENTER` is left as `ENTER` by the `CONTINUE`-only rewrite at line 168 and comes back to this arm.
  - Effect: A zero-fuel `ENTER` of a `Con` or `Pap` on the checking path, or with user FFI off, stays in the dispatch loop instead of yielding.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7e338f060b6e` and `01a1cd91-611a-7793-ae39-7e4a1cc80629` quoted `status = Abi.CONTINUE` at line 204 with no fuel test. Re-read both arms here.
  - Fix direction: Apply the same `f.fuel <= 0` yield in the switch arm.
  - Add a case: `runInner` on a fiber with `fuel == 0` and `f.r[0]` a `Con`, status `ENTER`, returns `YIELD`.
  - Resolution (2026-11-12): Consulted `f.fuel <= 0` in `Dispatcher`'s switch `Abi.ENTER` arm so zero-fuel `Con`/`Pap` entries yield consistently (`1e2dbe9e1`, `Wave9StackUpdateCheck` 121/121).

- [x] **D-169** — **medium** — **[CLEAN]** a missing static data label throws `IllegalStateException`
  - Location: `jvm/rts/src/ghcjvm/rts/Linker.java:1962-1963` (`labelValue`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:515-518` (`findSymbol`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:895-896` (`resolveLabel`)
  - Context: With `ghcjvm.allowUserFfi` and `what` equal to `"data"`, `labelValue` returns `MallocOps.resolveLabel(name)` and does not catch. A missing symbol hits `findSymbol`'s `orElseThrow` of `IllegalStateException`. The unknown-label arm below throws `Linker.Refused`.
  - Effect: A missing data label leaves `labelValue` as an unchecked `IllegalStateException`. Callers that catch `Refused` do not see it. Not D-090: that row is the disabled `libdw` stubs.
  - Verification: double-verified. Readers `01a1cd91-611a-7793-ae39-7e5698249edc` and `01a1cd91-611a-7793-ae39-7e6aee24302c` quoted the uncaught `resolveLabel` call at line 1963. Re-read `findSymbol` here.
  - Fix direction: Catch that `IllegalStateException` in `labelValue` and throw `Linker.Refused`.
  - Add a case: `labelValue` for an unknown data symbol and `allowUserFfi` throws `Linker.Refused`.

Second read-only pass, same commit `54a43b33a`. Product code was not modified. Same confirmation rule as the rows above.
  - Resolution (2026-11-12): Translated unresolved data-symbol `IllegalStateException` into `Linker.Refused` in `Linker.labelValue` (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-170** — **high** — **[CLEAN]** `EXIT_REQUEST` releases done storage without reverting owned black holes
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:2284-2297` (shared terminal block), `jvm/rts/src/ghcjvm/rts/Scheduler.java:2348-2360` (`EXIT_REQUEST` arm)
  - Context: The shared block matches `DONE`, `FAULT`, and `EXIT_REQUEST`. It calls `revertOwnedBlackholes` only when `st == Abi.FAULT` and `ghcjvm.allowUserFfi` is set, then `releaseDoneStorage` for every one of those three statuses. The later `EXIT_REQUEST` arm marks `DONE`, traces, and `ackThrowers(f, "dead")`. The later `FAULT` arm calls `revertOwnedBlackholes` again, after the stack is already released.
  - Effect: An `EXIT_REQUEST` fiber that owns a black hole drops the explicit stack the revert walks. Waiters stay on `BLACKHOLE` thunks. Not D-101: that row is the `FAULT` revert, which this tree does before `releaseDoneStorage`. This row is the same release on `EXIT_REQUEST`.
  - Verification: double-verified. Readers `01a1cdac-ad24-7133-8542-35efd7eb2999` and `01a1cdac-ad24-7133-8542-35fd7dc66316` quoted the `FAULT`-only revert and `ackThrowers` on the exit arm. Re-read here.
  - Fix direction: Revert owned black holes before `releaseDoneStorage` on `EXIT_REQUEST` as well as `FAULT`.
  - Add a case: `allowUserFfi`, a fiber owns a black hole and returns `EXIT_REQUEST`; the waiter is reverted before the stack is released.
  - Resolution (2026-11-12): Reverted owned blackholes before `releaseDoneStorage` on `Abi.EXIT_REQUEST` as well as `Abi.FAULT` in `Scheduler` (`d5ab51d96`, `Wave9PackagedFastAndSchedDefectsCheck`).

- [x] **D-171** — **high** — **[CLEAN]** an FFI argument-conversion throw skips `ByteArray` unpin
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:2307-2311` (conversion loop and `pinnedTemp = pinned`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:2352-2363` (`finally`)
  - Context: The pointer path pins inside `convertArgForRep` into the local `pinned` list. `pinnedTemp = pinned` runs only after every argument returns. The `finally` unpins only when `pinnedTemp != null`. The `catch` wraps the throw as `IllegalStateException`.
  - Effect: A later argument that throws leaves every array pinned earlier in that call still pinned.
  - Verification: double-verified. Readers `01a1cdac-ad24-7133-8542-362ab27f2a0f` and `01a1cdac-ad24-7133-8542-363551e4aff1` quoted the assignment after the loop and the `pinnedTemp != null` unpin. Re-read here.
  - Fix direction: Assign `pinnedTemp = pinned` before the loop, or unpin that local list in `finally` when the assignment never ran.
  - Add a case: two `ByteArray` arguments, the second conversion throws; the first array's pin count is back to its prior value.
  - Resolution (2026-11-12): Unpinned already-pinned `ByteArray` arguments in `finally` when a later FFI argument conversion throws in `MallocOps` (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-172** — **high** — **[CLEAN]** a top-level upcall abort that is not `ExitSuccess` or `ExitFailure` returns word 0
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:2698-2701` (`handleUpcall`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:2875-2877` (`evalUpcallClosure`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:2971-2972` (`exitIfUncaughtExitCode`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:3164-3166` (`propagateSubAbort`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:2800` (`unboxUpcallWord`)
  - Context: A non-`DONE` apply calls `propagateSubAbort` and returns null. `exitIfUncaughtExitCode` returns without `System.exit` when the payload name is neither `ExitSuccess` nor `ExitFailure`. `propagateSubAbort` copies `raised` only when `callingFiber != null`. `unboxUpcallWord` returns `0L` for null. `handleUpcall` returns that 0 as the callback result.
  - Effect: A foreign export entered with no bound Haskell fiber turns a non-exit Haskell exception into a normal zero result. A nested callback still copies `raised` onto `callingFiber`.
  - Verification: double-verified. Readers `01a1cdac-ad24-7133-8542-36098a00f199` and `01a1cdac-ad24-7133-8542-3614bc411879` quoted the non-exit `return` and `return 0L`. Re-read here.
  - Fix direction: On a top-level non-exit abort, fail the upcall instead of unboxing null as 0.
  - Add a case: `handleUpcall` with `callingFiber == null` and a non-exit `raised` does not return `0L`.
  - Resolution (2026-11-12): Failed top-level non-exit upcall aborts instead of unboxing `null` as `0L` in `MallocOps.handleUpcall` (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-173** — **medium** — **[CLEAN]** `PlanVerify` accepts a block name `PlanCollection.label` refuses
  - Location: `jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java:343-349` (`scalars`), `jvm/compiler/src/ghcjvm/compiler/plan/PlanCollection.java:113-127` (`label`)
  - Context: After the leading `b`, `scalars` accepts every `0-9` with no integer parse. `label` refuses `name.length() > 2 && name.charAt(1) == '0'` and `value > Integer.MAX_VALUE`, and refuses a non-digit. `PlanCollection` calls `label` on a plan `PlanVerify` has already accepted.
  - Effect: `b01` and `b2147483648` pass `PlanVerify.verify` and throw `PlanRefused` at collection. Not D-163: that row is `PlanBridge`'s `Character.isDigit` loop against letters, `_`, and `$`. Not D-166: that row is the finished-method JSON number parser.
  - Verification: double-verified. Readers `01a1cdac-ad24-7133-8542-3643cd1de665` and `01a1cdac-ad24-7133-8542-3656df9445e2` quoted the digit test at line 345 and the leading-zero refusal in `label`. Re-read both loops here.
  - Fix direction: Use the same canonical decimal rule in `scalars` that `label` already uses.
  - Add a case: `PlanVerify.verify` of a plan whose method name is `b01` throws `PlanRefused`.
  - Resolution (2026-11-12): Enforced canonical decimal `b<label>` parsing in `PlanVerify.scalars` matching `PlanCollection.label` (`36824a026`, `DefectsPlanPruneWaveCheck` 117/117, `PlanGlueCheck` 20/20).

- [x] **D-174** — **high** — **[CLEAN]** a one-limb zero `BigNat` divisor throws inside remainder and quotient
  - Location: `jvm/rts/src/ghcjvm/rts/BigNatOps.java:604-621` (`bigNatRem`), `jvm/rts/src/ghcjvm/rts/BigNatOps.java:632-655` (`bigNatQuotRem`), `jvm/rts/src/ghcjvm/rts/BigNatOps.java:513-516` (`rem128`), `jvm/rts/src/ghcjvm/rts/BigNatOps.java:479-480` (`quot128`), `jvm/rts/src/ghcjvm/rts/BigNatOps.java:43-47` (`nLimbs`)
  - Context: `nLimbs` is `length() >>> 3` and does not drop a zero limb. `bigNatRem` and `bigNatQuotRem` return false only for `bn == 0`. Their `bn == 1` arms read `bv.readInt64(0)` and call `rem128` or `quot128` with no `d == 0` test. `rem128` calls `Long.remainderUnsigned` when `u1 == 0`. `quot128` calls `Long.divideUnsigned` when `u1 == 0`. `compareByteArrays` trims a high zero, so a positive dividend is not less than a one-limb zero and does not take the early success return. `bigNatRemWord`, `bigNatQuotWord`, and `bigNatQuot`'s one-limb arm (`bigNatQuotWord`) return false when `d == 0`.
  - Effect: Dividing by an 8-byte zero limb throws from the unsigned divide instead of returning false for `raiseDivZero`. An empty divisor still returns false.
  - Verification: double-verified. Readers `01a1cdad-5899-74a3-9521-6324e57a2c60` and `01a1cdad-5899-74a3-9521-6334e756831b` quoted the `bn == 1` load and `remainderUnsigned`. Re-read `nLimbs` and both one-limb arms here.
  - Fix direction: Treat a one-limb zero like `d == 0` in `bigNatRemWord` and return false before `rem128` or `quot128`.
  - Add a case: `bigNatRem` and `bigNatQuotRem` of a positive dividend and a one-limb zero return false.
  - Resolution (2026-11-12): Returned `false` before unsigned division on 1-limb zero divisors in `BigNatOps.bigNatRem` and `bigNatQuotRem` (`db0bf09a4`, `Wave9BigNatCheck`).

- [x] **D-175** — **high** — **[CLEAN]** `bigNatSubWordUnsafe` returns true for an untrimmed high zero that is smaller than the word
  - Location: `jvm/rts/src/ghcjvm/rts/BigNatOps.java:292-325` (`bigNatSubWordUnsafe`)
  - Context: The method comment returns false when `a < b`. The `n == 0` and `n == 1` arms do that. The `n >= 2` arm's comment says that shape exceeds any single word, then always `pack(out, n)` and `return true`. A high limb of 0 still takes this arm. The borrow stays 1 when every limb underflows.
  - Effect: Limbs `[5, 0]` minus `6` return true and store the wrapped limbs. The `n == 1` arm of `[5]` minus `6` returns false. Not D-158: that row is boxed compare trimming a shape the raw compare keeps.
  - Verification: double-verified. Readers `01a1cdad-5899-74a3-9521-634e799ad6d1` and `01a1cdad-5899-74a3-9521-635fe08a2f7e` quoted `return true` after the `n >= 2` loop. Re-read the three arms here.
  - Fix direction: After the loop, return false when `borrow` is still 1, and trim before deciding that `n >= 2` exceeds a word.
  - Add a case: `bigNatSubWordUnsafe` of a two-limb array `[5, 0]` and word `6` returns false.
  - Resolution (2026-11-12): Trimmed effective high zero limbs and checked terminal borrow in `BigNatOps.bigNatSubWordUnsafe` (`db0bf09a4`, `Wave9BigNatCheck`).

- [x] **D-176** — **high** — **[CLEAN]** `finishUpcallFiber` marks `DONE` and does not ack throwTo senders
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:623-628` (`finishUpcallFiber`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:2911-2913` (upcall `finally`), `jvm/rts/src/ghcjvm/rts/Scheduler.java:2336` (`runOne` `ackThrowers`)
  - Context: `finishUpcallFiber` sets `FiberState.DONE`, removes the fiber from `registry` and `censusEligible`, and returns. `evalUpcallClosure`'s `finally` calls it. The same call is the `finally` of the stable-pointer put and of the shutdown-flush and exit-payload fibers. `runOne`'s `DONE`, `FAULT`, and `EXIT_REQUEST` arms call `ackThrowers(f, "dead")`. None of the `finishUpcallFiber` callers call `ackThrowers` after it.
  - Effect: A sender parked on that upcall fiber stays `BLOCKED` after the upcall fiber is removed. The root `runOne` path still acks.
  - Verification: double-verified. Readers `01a1cdad-9af8-7432-958e-38fa32901211` and `01a1cdad-9af8-7432-958e-390c14da32db` quoted the three statements in `finishUpcallFiber` and the missing `ackThrowers`. Re-read the upcall `finally` here.
  - Fix direction: Ack throwTo senders with `"dead"` inside `finishUpcallFiber` before dropping the registry entry, the same way `runOne` does.
  - Add a case: a sender parked on an upcall fiber is released with `"dead"` when `finishUpcallFiber` runs.
  - Resolution (2026-11-12): Acknowledged parked `throwTo` senders with `"dead"` in `Scheduler.finishUpcallFiber` (`d5ab51d96`, `Wave9PackagedFastAndSchedDefectsCheck`).

- [x] **D-177** — **high** — **[CLEAN]** a cross-scheduler `killThread#` parks on a target that is already dead
  - Location: `jvm/rts/src/ghcjvm/rts/Scheduler.java:631-642` (`parkCrossSchedulerThrowTo`), `jvm/rts/src/ghcjvm/rts/KillThreadOps.java:129-134` (only caller), `jvm/rts/src/ghcjvm/rts/Scheduler.java:2748-2749` (`targetDone`)
  - Context: `parkCrossSchedulerThrowTo` always ends in `ThrowToBlocker.arrangePark(sender, blocker)`. It does not call `targetDone`. The only caller is the cross-scheduler arm of `killThread`, which then returns `Abi.BLOCK`. Same-scheduler `throwTo` returns `"dead"` when `targetDone` is true, and `killThread` then returns `Abi.CONTINUE`. `targetDone` is `DONE` or a non-null fault message.
  - Effect: With `allowUserFfi` and a resume point, a dead target on another scheduler parks the sender and returns `BLOCK`. Not D-159: that row is `directDepth` left set by `arrangePark` on the `"blocked"` return. This row is the missing dead check on the cross-scheduler park.
  - Verification: double-verified. Readers `01a1cdad-9af8-7432-958e-391edd45baab` and `01a1cdad-9af8-7432-958e-392939432922` quoted `arrangePark` at line 642 and the caller in `KillThreadOps`. Re-read `targetDone` here.
  - Fix direction: If `targetDone(target)`, return the dead ack and do not park. Keep `arrangePark` for a live target.
  - Add a case: cross-scheduler `killThread` of a `DONE` target returns `CONTINUE` and leaves the sender unparked.
  - Resolution (2026-11-12): Checked `targetDone` before parking cross-scheduler `killThread#` senders in `Scheduler.parkCrossSchedulerThrowTo` (`d5ab51d96`, `Wave9PackagedFastAndSchedDefectsCheck`).

- [x] **D-178** — **high** — **[CLEAN]** owner-death black-hole revert stops after 1024 stack segments
  - Location: `jvm/rts/src/ghcjvm/rts/Fiber.java:852-868` (`revertOwnedBlackholes`), `jvm/rts/src/ghcjvm/rts/Fiber.java:477-489` (`spillSegment`), `jvm/rts/src/ghcjvm/rts/Abi.java:97` (`DEFAULT_STACK_LIMIT`), `jvm/rts/src/ghcjvm/rts/Abi.java:103` (`INITIAL_STACK`)
  - Context: The walk is `for (int seg = 0; seg < 1024; seg++)`. Each older bank is reached only through a `SavedSegment` under an underflow frame. `spillSegment` allocates the next bank at `Abi.INITIAL_STACK` (1024 slots) and pushes that link. `reserve` spills a small frame once the current bank would pass 1024 slots. `DEFAULT_STACK_LIMIT` is 64_000_000 slots per lane, and the comment names a depth-1_000_000 program as in bounds.
  - Effect: An `<update>` frame older than the newest 1024 segments stays `BLACKHOLE` after owner death. Waiters on that thunk are not woken. A stack of small frames about 1_048_576 reference slots deep already has a 1025th segment.
  - Verification: double-verified. Readers `01a1cdbd-8789-7fd3-b5ba-5e3f6321b50c` and `01a1cdbd-8789-7fd3-b5ba-5e431360354e` quoted the `seg < 1024` bound, `spillSegment`, and `DEFAULT_STACK_LIMIT`. Re-read the spill condition and the underflow link here.
  - Fix direction: Follow underflow links until the chain ends, or until `stackLimit`, and do not stop at 1024 segments.
  - Add a case: 1025 spilled segments with an `<update>` only on the oldest; `revertOwnedBlackholes` returns that thunk to `UNEVALUATED`.
  - Resolution (2026-11-12): Walked all spilled `SavedSegment` links without a 1024-segment cap in `Fiber.revertOwnedBlackholes` (`1e2dbe9e1`, `Wave9StackUpdateCheck` 121/121).

- [x] **D-179** — **high** — **[CLEAN]** a refused `free` in a C finalizer still calls libc `free`
  - Location: `jvm/rts/src/ghcjvm/rts/MallocOps.java:1154-1166` (`invokeCFinalizer`), `jvm/rts/src/ghcjvm/rts/MallocOps.java:45-72` (`free`), `jvm/rts/src/ghcjvm/rts/NativeSegment.java:192-203` (`claimCloseForLibcFree`), `jvm/rts/src/ghcjvm/rts/NativeSegment.java:465-469` (`close`)
  - Context: When the finalizer address is `LIBC_FREE_ADDR`, the method calls `free(ptr)` and on `RuntimeException` falls through to a linker downcall of that same function. `claimCloseForLibcFree` throws `IllegalStateException` while a `NativeOpLease` is active, before the closed CAS. `close` throws `IllegalStateException` when `arena == null`, before any release. `free` also throws `IllegalStateException` if the libc free downcall fails after the claim has already set `closed`.
  - Effect: A lease refusal or a borrowed pin is ignored, and libc `free` still runs on that pointer. A libc free that already claimed the segment and then threw is invoked a second time. Not D-164: that row is the `IllegalStateException` thrown after a general finalizer downcall, which drops Haskell finalizers. This row is the empty catch that continues into libc `free`.
  - Verification: double-verified. Readers `01a1cdbd-8789-7fd3-b5ba-5e54670a4f0f` and `01a1cdbd-8789-7fd3-b5ba-5e61f0558863` quoted the catch at line 1164 and the two throws before release. Re-read `free` and both throws here.
  - Fix direction: On that catch, return. Do not downcall libc `free` after `free` has thrown.
  - Add a case: a `LIBC_FREE_ADDR` finalizer whose `NativeSegment` has an active lease does not call the native free downcall.
  - Resolution (2026-11-12): Stopped `MallocOps.invokeCFinalizer` from falling through to raw libc `free` after `MallocOps.free` refuses or throws (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-180** — **high** — **[CLEAN]** reverting an `AP_STACK` claim reruns the wiped thunk body
  - Location: `jvm/rts/src/ghcjvm/rts/Thunk.java:674-688` (`publish`), `jvm/rts/src/ghcjvm/rts/Thunk.java:738-739` (`publishApStack`), `jvm/rts/src/ghcjvm/rts/Thunk.java:1034-1058` (`enterIndirectee`), `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java:46-50` (`unwind`), `jvm/rts/src/ghcjvm/rts/Thunk.java:804-826` (`revertBlackhole`), `jvm/rts/src/ghcjvm/rts/Thunk.java:893-932` (`beginEvaluation`)
  - Context: `publish` stores the payload, sets `INDIRECTION`, then sets `envShape = ENV_EMPTY` and clears the captures. `publishApStack` calls `publish`. `enterIndirectee` CASes that indirection to `BLACKHOLE` and pushes `<update>` so the `ApStack` can run. On `STACK_OVERFLOW`, `ThunkUpdate.unwind` calls `revertBlackhole` instead of `publishRaise`. `Fiber.revertOwnedBlackholes` calls the same method. `revertBlackhole` only CASes `BLACKHOLE` to `UNEVALUATED`. The next `enter` sees `UNEVALUATED` and `beginEvaluation` takes the `ENV_EMPTY` arm: `f.r[0] = null` and `f.next = info`.
  - Effect: The `ApStack` stays in the payload and is not resumed. The original body runs with an empty environment. The comment on the unwind says that revert re-runs the body for every shape. That holds for a thunk whose environment is still stored. It does not hold after `publish` has released the environment.
  - Verification: double-verified. Readers `01a1cdbd-8789-7fd3-b5ba-5e13d2d124bd` and `01a1cdbd-8789-7fd3-b5ba-5e292864399f` quoted the `UNEVALUATED` CAS at `ThunkUpdate.java:50` and the `ENV_EMPTY` arm. Re-read `publish`, the claim, and `beginEvaluation` here.
  - Fix direction: When the payload is still an `ApStack`, revert by publishing that `ApStack` again (`INDIRECTION`), not by returning the thunk to `UNEVALUATED`.
  - Add a case: enter a published `ApStack`, overflow the resumed stack, then enter the thunk again; the `ApStack` runs, and the original info does not.
  - Resolution (2026-11-12): Republished `INDIRECTION` over an un-entered `ApStack` on `Thunk.revertBlackhole` instead of resetting wiped `AP_STACK` thunks to `UNEVALUATED` (`1e2dbe9e1`, `Wave9StackUpdateCheck` 121/121).

- [x] **D-181** — **high** — **[CLEAN]** metadata prune drops the linker's extra exception and foreign-export roots
  - Location: `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:620-648` (`roots`), `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java:212-237` (`pruneProgramJar`), `jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java:174-191` (publish), `jvm/rts/src/ghcjvm/rts/Linker.java:541-575` (`reachExtraExceptionRoots`)
  - Context: `roots` adds the recorded entry and at most one `flushStdHandles` binding. `pruneProgramJar` rewrites every `.link.json` `bindings` list to the closure of those roots. With `--prune-metadata`, `DriverPipeline` publishes that jar. `Linker.reachExtraExceptionRoots`, when `ghcjvm.allowUserFfi` is set, `findEntry`s nine RTS exception CAF pairs and non-`base` `$fstableZC` exports. A missing binding is skipped.
  - Effect: An exception CAF or foreign export that the main closure does not already name is absent from the published jar. The linker's extra-root walk does not reach it. Not D-092: that closed row is the pruner refusing an unreachable binding the live walk does not check. This row is roots the linker adds only after prune has already deleted them.
  - Verification: double-verified. Readers `01a1cdbd-8789-7fd3-b5ba-5e76b547cdfd` and `01a1cdbd-8789-7fd3-b5ba-5e83524099ce` quoted `roots` at line 631 and the filtered `.link.json`. Re-read the publish of the pruned jar and the `findEntry` skip here.
  - Fix direction: Add the same RTS exception CAF identities and non-base `$fstableZC` exports to `roots` before the closure, under the same `allowUserFfi` condition the linker uses.
  - Add a case: `--prune-metadata` on a program whose main closure does not name `stackOverflow`; the published manifest still contains that CAF, and `findEntry` returns it.
  - Resolution (2026-11-12): Preserved RTS extra exception CAF pairs and non-`base` `$fstableZC` foreign-export roots in `Pruner.roots` (`36824a026`, `DefectsPlanPruneWaveCheck` 117/117).

- [x] **D-182** — **medium** — **[CLEAN]** a missing constructor id throws `IllegalArgumentException`
  - Location: `jvm/rts/src/ghcjvm/rts/Linker.java:300-302` (constructor loop), `jvm/rts/src/ghcjvm/rts/Linker.java:280-283` (binding id), `jvm/rts/src/ghcjvm/rts/Linker.java:2018-2019` (`key`), `jvm/rts/src/ghcjvm/rts/Json.java:166-168` (`renderTo`)
  - Context: A binding with a null `id` throws `Linker.Refused` before `Json.obj`. The comment says a missing id must be `Refused`, not `IllegalArgumentException` from `Json.render(null)`. A constructor does `key(cm.get("id"))` with no null test. `key` is `Json.render`. `renderTo` throws `IllegalArgumentException` for a value that is not a string, a non-negative integer, a boolean, a list, or a map.
  - Effect: A constructor object with no `id` leaves the linker constructor as `IllegalArgumentException`. Callers that catch `Refused` do not see it.
  - Verification: double-verified. Readers `01a1cdbf-a32b-7e42-84c5-a722e766ebf1` and `01a1cdbf-a32b-7e42-84c5-a73c6983e12a` quoted `key(cm.get("id"))` at line 302 and the binding `Refused`. Re-read `renderTo`'s final `else` here.
  - Fix direction: Refuse a null constructor `id` the same way a null binding `id` is refused, before `key`.
  - Add a case: a manifest whose constructor has no `id` throws `Linker.Refused`.
  - Resolution (2026-11-12): Refused missing/null constructor `id`s and null keys as `Linker.Refused` before `Json.render` in `Linker` (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).

- [x] **D-183** — **high** — **[CLEAN]** Linux aarch64 `st_mtime` reads `st_atime`
  - Location: `jvm/rts/src/ghcjvm/rts/PosixTermOps.java:180-181` (`LINUX_AARCH64`), `jvm/rts/src/ghcjvm/rts/PosixTermOps.java:257-259` (`stMtimeOff`), `jvm/rts/src/ghcjvm/rts/PosixTermOps.java:473-478` (`statMtime`)
  - Context: `LINUX_AARCH64` passes `72` as `stMtimeOff`. The file comment pins that layout to glibc's generic `struct stat`: 128 bytes, `st_mode` at 16, `st_size` at 48. glibc 2.42 `sysdeps/unix/sysv/linux/bits/struct_stat.h` places `st_blksize`, `__pad2`, and `st_blocks` after `st_size`, then `st_atim` / `st_atime`, then `st_mtim` / `st_mtime`. Under those pinned sizes, offset 72 is the access time and offset 88 is the modification time. `statMtime` loads a long at `stMtimeOff`. The x86_64 row in the same file uses 88.
  - Effect: On linux-aarch64, `__hscore_st_mtime` returns the access time. Not D-130: that row routed `st_mtime` through `PosixTermOps`, which this tree does. Not D-151: that row is the Darwin `st_size` and `BUFSIZ` literals in `MallocOps`.
  - Verification: double-verified. Readers `01a1cdc1-d490-70b0-82e8-925e56db676b` and `01a1cdc1-d490-70b0-82e8-926327c078ca` opened the glibc 2.42 header and quoted offset 72 as `st_atim`. Re-read the layout arguments and `statMtime` here.
  - Fix direction: Set the aarch64 `stMtimeOff` to 88.
  - Add a case: on the linux-aarch64 layout, `statMtime` reads the long at 88, not the long at 72.
  - Resolution (2026-11-12): Fixed `PosixTermOps.LINUX_AARCH64` `stMtimeOff` from `72` (`st_atime`) to `88` (`st_mtime`) (`4f5ab77ba`, `DefectsRtsIoLinkWaveCheck` 76/76).
