# Perf Wave 6 Plan — Integer/Natural/Show Intrinsics, Lazy FFI Stdio/Errno, ThreadId/STM/Trace Fast Paths, and Flat Thunk Codegen

**Date:** 2026-11-12  
**Baseline Commit:** `70515bc51` (`docs(perf): ingest Post-Wave-5 benchmark campaign and 114/118 nofib baseline`)  
**Status:** Active (`BUILD` mode — 4 parallel worktrees)

---

## 1. Executive Summary & Motivation

Following **Perf Wave 5** (`70515bc51`, `nofib` `114/118 ok` byte-identical, overall geomean `13.7x`), JFR and JSTG inspection across the remaining high-ratio Tier 1/2/3 benchmarks identified four high-leverage, orthogonal root causes:

1. **Boxed `Integer`, `Natural`, and `Show` STG dispatch overhead (`tier2/bignum-arith-show` `182x`, `tier2/integer-divmod` `163x`, `tier1/tail-sum` `351x`, `tier2/carry-overflow` `166x`):**
   - Although `GHC.Internal.Bignum.BigNat` (`ByteArray` limb arrays) has native fast paths (`BigNatIntrinsic` + `BigNatOps`), boxed `GHC.Internal.Bignum.Integer` (`IS Int# | IP ByteArray# | IN ByteArray#`), `GHC.Internal.Bignum.Natural` (`NS Word# | NB ByteArray#`), and `GHC.Internal.Show` (`$fShowInteger_integerToString'`, `$w$cshowsPrec2`) still execute multi-block STG case trees, carry-overflow multi-return unboxed tuples, and recursive base-$10^{18}$ `integerQuotRem#` splitting (`$fShowInteger_$s$fShowInteger_integerToString1`) for every boxed operation and decimal conversion.
   - In `bignum-arith-show`, `integer-divmod`, `tail-sum`, and `carry-overflow`, callers already evaluate `Integer` arguments before invoking `integerAdd`, `integerSub`, `integerMul`, `integerQuot`, `integerRem`, `integerDiv`, `integerMod`, `integerQuotRem#`, `integerDivMod#`, `$w$cshowsPrec2`, and `$fShowInteger_integerToString'`.
2. **Per-downcall `fflush(NULL)` + FFM `errno` syscalls in `MallocOps` (`tier3/ffi-downcall-upcall:unsafe-downcall` `92.8x`, `foreignptr-finalize` `111x`, `upcall-counter` `15.7x`):**
   - Both `unsafe-downcall` and `foreignptr-finalize` execute 10,000 calls per iteration to `c_transformUnsafe` (`MallocOps.invokeForeignPlan1L`).
   - Every single `invokeForeignPlan1L` / `invokeForeignPlan2L` / `executePlan` downcall currently invokes 3 additional native FFM calls around the user C function: `setNativeErrno` (`__error()`/`__errno_location()`), `flushCStdio()` (`fflush(NULL)` across all open C streams in the process), and `getNativeErrno` (`__error()`/`__errno_location()`).
3. **`ThreadId` enumeration/comparison FFI roundtrips and unconditional trace-list allocations (`tier3/thread-enumerate` `136x`, `tier1/catch-rate` `17.2x`, `tier1/stm-retry` `26.8x`):**
   - In `GHC.Internal.Conc.Sync`, `listThreads1` calls `listThreads#` and then builds a lazy `mapListArrayUnlifted listThreads2 ipv1` chain where `go` is a `Pap` allocating two thunks and bouncing through `Apply` per thread, and `$fEqThreadId_$c==` / `$fOrdThreadId_$ccompare` invoke foreign `rts_getThreadId` + `cmp_thread` instead of comparing `ThreadId.id` directly.
   - `MVar`, `Stm`, `AtomicallyFrame`, `AtomicallyResume`, `Scheduler`, `AsyncHarness`, and `OwnerActivity` format and append trace strings (`"MVar..."`, `"STM_..."`) into `List<String>` trace collections on every operation even when no trace observer is active.
4. **Local `let` / `let rec` `Thunk` allocation in `Codegen.java` (`tier1/thunk-sieve` `55.6x`, `nofib` spectral/real):**
   - `Thunk.java` already defines flat `ENV_EMPTY`, `ENV_R1`, `ENV_R2`, `ENV_W1`, `ENV_W1R1` modes and `of0`/`ofRef1`/`ofRef2`/`ofWord1`/`ofWord1Ref1` factories (added in Wave 5), but `Codegen.allocateLocalThunks` and `Codegen.fillLocalThunkEnvs` still emit `new Thunk(info)` + `new long[n]` / `new Object[m]` + `Thunk.setEnv(long[], Object[])` for every local `let` thunk.

---

## 2. Senior Architectural Review (`gpt-6-astra`) Refinements

Before launching workers, `codex exec -m gpt-6-astra -s read-only` reviewed the Wave 6 design. Every P1/P2 requirement from `gpt-6-astra` is binding:

1. **WT1 (`BigNatIntrinsic` + `BigNatOps`):**
   - **Never force closures on the Java stack (`INV-STACK-001`):** `BigNatOps` must never enter unevaluated `Thunk`, `BlackHole`, or `Pap` closures. Provide `unwrapEvaluatedCon(Object obj)` that follows `Thunk` chains ONLY while `t.stateAcquire() == Thunk.INDIRECTION` (reading `t.payload()`), returning `Con` if evaluated or `null` otherwise. If any lifted argument is not an evaluated `Con` with the expected tag (`IS`=1, `IP`=2, `IN`=3 for `Integer`; `NS`=1, `NB`=2 for `Natural`), return `false` immediately so execution falls through `ifeq fallback` into the normal STG body.
   - **Canonical constructor `Info`s, nullary static reuse, and guest allocation charging:**
     - Never synthesize ad-hoc `Info` descriptors at runtime (which lack `HeapInfo` and break `whereFrom#`, `unpackClosure#`, and `constructorSizeWords`).
     - Load canonical constructor `Info`s from `this.cons[ci]` (`aload 0; getfield thisClass.cons; ldc ci; aaload`) after verifying `doc.constructors().containsKey(conKey)`, and load shared nullaries (`[]`, `LT`, `EQ`, `GT`, `False`, `True`) from `this.statics[si]` (`aload 0; getfield thisClass.statics; ldc si; aaload` with `staticKinds.put(conKey, "constructor")` and `cons` registration, matching `Codegen.allocate`).
     - Every dynamically allocated `Con` in `BigNatOps` (`IS`, `IP`, `IN`, `NS`, `NB`, `:`, `C#`) MUST charge the running fiber via `AllocationCharge.chargeAfterSuccess(f, 8L * HeapClosureOps.constructorSizeWords(info))`. Shared nullaries from `statics[]` are not allocated and not charged.
   - **Exact signed/unsigned and division invariants:**
     - `IS(Int#)` is signed 64-bit (`Long.MIN_VALUE .. Long.MAX_VALUE`, so `-2^63` is `IS(Long.MIN_VALUE)`, while `+2^63` is `IP` of 1-limb `0x8000000000000000L`).
     - `NS(Word#)` is unsigned 64-bit (`0 .. 2^64 - 1`); convert `NS(w)` to `BigInteger` via unsigned `BigNatOps` helper, never `BigInteger.valueOf(w)` when `w < 0`.
     - Preserve `quotRem` (truncate toward zero) vs `divMod` (floor toward $-\infty$), and return `false` on division by zero or `naturalSubThrow`/`naturalSubUnsafe` underflow so the STG body raises the exact GHC exception.
   - **Lazy tail preservation in `Show`:**
     - `$fShowInteger_integerToString'` (`(Integer, String) -> String`) and `$w$cshowsPrec2` (`(Int#, Integer, String) -> String`) must prepend freshly allocated `C#` (`Con.W1`) and `:` (`Con.R2`) cells onto the caller's tail `cs`/`r` WITHOUT inspecting or forcing `cs`/`r`. Bound fast-path `BigInteger.toString(10)` at `<= 256` limbs (`16384` bits) so gigantic integers fall back to STG.

2. **WT2 (`MallocOps` lazy `cStdioMaybeDirty` + platform-thread `errno` segment cache):**
   - **Lazy `cStdioMaybeDirty` instead of symbol blacklists (`P1`):**
     - An arbitrary C function with integer signature `int foo(int)` can call `printf("hello")` without a newline, followed by Haskell stdout output.
     - Maintain `private static volatile boolean cStdioMaybeDirty;` in `MallocOps`. Mark `cStdioMaybeDirty = true` after every native FFI downcall (`invokeForeignPlan1L`, `invokeForeignPlan2L`, `executePlan`, `invokeCFinalizer`), and call `MallocOps.flushCStdioIfNeeded()` before any Haskell fd write/read/seek/dup/close (`DeviceWrite.write`, `FdWrite.write`, `PosixFdOps.{c_read,c_write,c_lseek,c_close,c_dup,c_dup2,c_ftruncate}`, `ErrorBelchOps`), before any FFI upcall/callback entry into Haskell in `MallocOps`, in `Main.flushLauncherOutput`, and in a JVM shutdown hook.
     - In a tight loop of 10,000 `c_transformUnsafe` calls with no intervening I/O, `fflush(NULL)` runs **0 times** instead of **10,000 times**, while any C `printf` without newline is guaranteed to flush before the next Haskell fd operation, upcall, or exit.
   - **Platform-thread `ThreadLocal<MemorySegment>` errno cell cache:**
     - Cache the `MemorySegment` returned by `ERRNO_LOCATION_HANDLE.invokeExact()` in a `ThreadLocal<MemorySegment>` ONLY when `!Thread.currentThread().isVirtual()` (virtual threads continue calling `ERRNO_LOCATION_HANDLE.invokeExact()`). Keep `DeviceErrno` per-Fiber, and use direct `cell.set(ValueLayout.JAVA_INT_UNALIGNED, 0L, ...)` / `cell.get(ValueLayout.JAVA_INT_UNALIGNED, 0L)` memory accesses on platform threads.

3. **WT3 (`ConcSyncIntrinsic` + `ThreadObserveOps` + RTS trace guards):**
   - **Do NOT touch `AllocationCounterOps`, `CatchFrame.skipAsyncPoll`, or dynamic property reads (`ghcjvm.checkPrimBounds`, `ghcjvm.allowUserFfi`) (`P1`/`P2`):**
     - `Dispatcher.java:385` reads `f.allocCounter.get()` across threads, `Wave5RtsPerfCheck` / `CatchStmCheck` assert `CatchFrame.skipAsyncPoll == true`, and `RtsTier2AndDefectsCheck` toggles `ghcjvm.checkPrimBounds` and `ghcjvm.allowUserFfi` at runtime. Leave all three untouched.
   - **Preserve `Stm.resumeIfPending` armed check (`P2`):**
     - `Stm.resumeIfPending` (`Stm.java:109`) checks `if (f.stmResumeTrace == null) return null;` to determine whether an STM resume is armed. Never use `stmResumeTrace == null` to mean "tracing disabled"; keep `stmResumeTrace` non-null when armed and gate only string formatting / `stmResumeTrace.add(...)` on an explicit trace-enabled flag (`TraceSink` or `Stm` trace observer flag), while preserving all continuation snapshots in `StmCatchOps`.

4. **WT4 (`Codegen.java` + `Thunk.java`):**
   - Update `Thunk.setEnv(long[], Object[])` to select `ENV_EMPTY`/`ENV_R1`/`ENV_R2`/`ENV_W1`/`ENV_W1R1` for small shapes, and add `setEnvRef1(Object)`, `setEnvRef2(Object, Object)`, `setEnvWord1(long)`, `setEnvWord1Ref1(long, Object)` preserving the `state != UNEVALUATED` check and clearing unused fields.
   - In `Codegen.allocateLocalThunks` and `Codegen.fillLocalThunkEnvs`:
     - For non-recursive `let` (`!let.rec()`), emit `Thunk.of0`/`ofRef1`/`ofRef2`/`ofWord1`/`ofWord1Ref1` directly in `allocateLocalThunks` for shapes `(0,0)`, `(0,1)`, `(0,2)`, `(1,0)`, `(1,1)` and skip `fillLocalThunkEnvs` for those plans.
     - For recursive `let` (`let.rec()`), keep `new Thunk(info)` in `allocateLocalThunks` so all sibling references exist before capture evaluation, and in `fillLocalThunkEnvs` emit `setEnvRef1`/`setEnvRef2`/`setEnvWord1`/`setEnvWord1Ref1` (or no `setEnv` call for `(0,0)`).

---

## 3. Disjoint Worktree Layout

| Worktree | Branch | Owned Paths |
| :--- | :--- | :--- |
| `/tmp/wt-w6-1` | `wt-w6-integer-show-intrinsics` | `jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java`, `jvm/rts/src/ghcjvm/rts/BigNatOps.java`, `jvm/rts/test/ghcjvm/rts/BigNatBridgePerfCheck.java`, `jvm/compiler/test/ghcjvm/compiler/Wave6IntegerShowIntrinsicCheck.java` |
| `/tmp/wt-w6-2` | `wt-w6-ffi-stdio-errno` | `jvm/rts/src/ghcjvm/rts/MallocOps.java`, `jvm/rts/src/ghcjvm/rts/DeviceWrite.java`, `jvm/rts/src/ghcjvm/rts/FdWrite.java`, `jvm/rts/src/ghcjvm/rts/PosixFdOps.java`, `jvm/rts/src/ghcjvm/rts/ErrorBelchOps.java`, `jvm/rts/src/ghcjvm/rts/Main.java`, `jvm/rts/test/ghcjvm/rts/Wave6FfiThreadPerfCheck.java` |
| `/tmp/wt-w6-3` | `wt-w6-thread-stm-trace` | `jvm/compiler/src/ghcjvm/compiler/ConcSyncIntrinsic.java`, `jvm/rts/src/ghcjvm/rts/ThreadObserveOps.java`, `jvm/rts/src/ghcjvm/rts/MVar.java`, `jvm/rts/src/ghcjvm/rts/Stm.java`, `jvm/rts/src/ghcjvm/rts/StmTxn.java`, `jvm/rts/src/ghcjvm/rts/TVar.java`, `jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java`, `jvm/rts/src/ghcjvm/rts/AtomicallyResume.java`, `jvm/rts/src/ghcjvm/rts/Scheduler.java`, `jvm/rts/src/ghcjvm/rts/AsyncHarness.java`, `jvm/rts/src/ghcjvm/rts/OwnerActivity.java`, `jvm/rts/test/ghcjvm/rts/Wave6RtsCatchStmPerfCheck.java` |
| `/tmp/wt-w6-4` | `wt-w6-codegen-flat-thunks` | `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `jvm/rts/src/ghcjvm/rts/Thunk.java`, `jvm/compiler/test/ghcjvm/compiler/Wave6FlatThunkCodegenCheck.java` |

---

## 4. Verification & Acceptance Criteria

- Every worktree includes dedicated `+` (positive), `-` (negative/refusal/fallback/bounds/underflow/div-by-zero), and regression tests in its owned test suite.
- Every worktree is reviewed by `codex exec -m gpt-6-astra -s read-only` before integration; all P0/P1/P2 findings are fixed and covered by regression tests.
- Full `make jvm-fast` passes on `master` after integration.
- Full `--tier all` (`tier1`, `tier2`, `tier3`, `nofib`) benchmark campaign runs and updates `docs/reports/perf-history.json`, `docs/reports/PERF-DASHBOARD.md`, and `docs/reports/perf-dashboard.html`.
