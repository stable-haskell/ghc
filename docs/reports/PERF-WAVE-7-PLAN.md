# Perf Wave 7 — Empirical JFR Root Causes, Quiet-Host Harness Hardening & Disjoint Execution Plan

**Date:** 2026-11-12  
**Baseline Commit (`master`):** `a92d4580f` (Post-Wave-6)  
**Clean Benchmark Host:** `aarch64-darwin-3.lan` (Apple M1 Mac mini `Macmini9,1`, actively cooled, 8 cores, 16 GB RAM, `107 GiB` free disk, idle `load avg ~1.4`)

---

## 1. Benchmark Reliability & JFR Diagnostic Root-Cause Audit

Before launching Wave 7 optimizations, we audited both historical measurement noise on the fanless local MacBook Air (`load avg 14.8–34.5`) and the JFR diagnostic pipeline:

1. **Launcher Re-Exec Flag Bug (`scripts/run_native_vs_jvm_bench.py:670` & `1478`):**
   - `jvm_runtime_argv` passed `-Dghcjvm.reexec.granted=1`, whereas `ghcjvm.rts.Reexec` checks `MARKER_PROPERTY = "ghcjvm.reexec.xrs"` (`-Dghcjvm.reexec.xrs=true`).
   - Consequently, **every cold and warm benchmark fork** executed a full JVM startup + `execv` into a second JVM image (~50–80 ms wasted per cold fork), and **every `--jfr` rerun** replaced its JVM image before executing Haskell, writing 0-byte `.jfr` files.
2. **JFR Sampling Configuration & JDK 25 JSON Schema (`benchmark.jfc` & `jfr_hotlist.py`):**
   - `benchmark.jfc` set `<setting name="period">everyChunk</setting>` and `<setting name="threshold">20 ms</setting>` on instant sampling events (`jdk.ExecutionSample`, `jdk.NativeMethodSample`), suppressing execution samples on JDK 25 (`0` samples). Setting `period="10 ms"` and removing `threshold` restores full execution sampling.
   - `jfr_hotlist.py` only parsed the flat unit-test JSON layout (`events[].stackTrace.frames[].method.class`), whereas JDK 25 `jfr print --json` nests under `recording.events[].values.stackTrace.frames[].method.type.name`.
3. **Sequential Fork Burst Drift:**
   - Running all `native` forks first and all `temurin`/`graalvm` forks second exposed ratios to transient load/thermal shifts. Switching to **ABBA fork interleaving** (`fork % 2 == 0` forward, `fork % 2 == 1` reverse) while recording per-fork `os.getloadavg()[0]` and CPU times cancels monotonic drift while preserving byte-exact per-fork differential oracle checks.

---

## 2. Empirical Post-Wave-6 JFR Hotspots (JDK 25 `settings=profile`, `-Dghcjvm.reexec.xrs=true`)

Running corrected JFR profiles against Post-Wave-6 JARs (`a92d4580f`) pinpointed the exact remaining bottlenecks:

| Workload | Top Self CPU Hotspots | Top Heap Allocations | Root Cause |
| :--- | :--- | :--- | :--- |
| `thread-enumerate:default` | `Dispatcher.runInner` (20.5%), `GHC.Internal.List.runRange$0` (13.6%), `Fiber.reserve` (12.8%), `unwindThunkUpdates` (7.4%), `Pap.enterFromStack` (4.3%), `GHC.Internal.Classes.run` (2.3%), `HeapClosureOps.constructorSizeWords` (2.3%), `MallocOps.invokeForeignPlan` (3.9% incl.) | `Thunk.ofRef2`, `Thunk.ofWord1Ref1`, `Con$R1`, `Con$R2` | 1) GHC `-O1` inlines `listThreads1` into `Main`, calling `listThreads#` + lazy `mapListArrayUnlifted` (`Thunk` elements), bypassing `ConcSyncIntrinsic.listThreads1`. 2) `ThreadObserveOps.threadIdEq` sees unevaluated `Thunk` on pass 1 and falls back to `MallocOps.invokeForeignPlan("rts_getThreadId")` + `cmp_thread`. 3) `GHC.Internal.Classes` is still pre-Wave-1 stale boot bytecode! |
| `bytearray-compare-copy:eq` | **`ByteArray.heapView` (23.3%)**, `Fiber.reserve` (21.9%), `Fiber.popR` (18.1%), `Dispatcher.runInner` (15.5%) | `long[] @ ByteArray.<init>` | Scalar `readInt8`/`writeInt8` reads `volatile MemorySegment heapView` (`ldar` acquire barrier) + polymorphic `MemorySegment.get/set` on every byte instead of direct `words` access under `synchronized (pin)`. |
| `rb-tree-map:default` | `Fiber.reserve` (19.6%), `Dispatcher.runInner` (16.2%), `Main.run` (9.5%), **`Con.noteConstructed` (6.8%)** | **`Object[3] @ Con$ConN.<init>`**, **`long[2] @ Con$ConN.<init>`** | 1) `Main.T` has `[lifted, lifted, int, int, lifted]` = `W2R3`, falling back to `ConN` (2 array allocations per tree node). 2) `Con.noteConstructed` calls `String.equals` + `String.endsWith(":GHC.Internal.StaticPtr.StaticPtr")` on every `W2`/`ConN` node! |
| `exception-catch-unwind:sync` | `Dispatcher.runInner` (15.7%), `Fiber.reserve` (5.5%), `Arrays.fill` (4.7%), `unwindThunkUpdates` (3.4%), `Pap.enterWithVoid` (2.1%), `GHC.Internal.Exception.Type.run` (1.7%) | **`Info @ Pap.descriptor` (#1: 274 samples)**, **`Pap @ Pap.unsafeSharingEnv` (104 samples)** | 1) `Pap.descriptor()` allocates a fresh `new Info(...)` on every `Pap` creation instead of caching canonical `Pap` descriptors. 2) `Dispatcher` bounces to outer `runInner` loop on every unwound frame. 3) `Exception.Type` is stale pre-Wave-1 boot bytecode. |
| Cold / short runs (`bignum-arith`) | `Main.readJar`, `Json$Parser.value`, `InflaterInputStream` | **`byte[] @ InputStream.readNBytes` (#1: 257 samples)**, `Arrays.copyOfRange` (62) | `Main.readJar` reads every bundled `ghcjvm/rts/*.class` and `org/bouncycastle/*.class` via `readAllBytes()` chunk lists even when only `hs/*` and `META-INF/ghcjvm/*` are needed by `Linker`. |

---

## 3. Disjoint Parallel Worktrees (Perf Wave 7)

All 6 worktrees touch strictly disjoint paths and preserve all architectural invariants (`INV-STACK-001..005`, `INV-RTS-001..004`, `INV-HEAP-001..005`, `D-112` atomic `allocCounter.getAndAdd`, ADR 0013, ADR 0022 `synchronized (pin)`).

| Worktree | Branch | Owned Paths | Key Deliverables |
| :--- | :--- | :--- | :--- |
| **WT 7-0** | `wt-w7-0-bench-harness` | `scripts/run_native_vs_jvm_bench.py`, `benchmarks/harness/jfr/benchmark.jfc`, `benchmarks/harness/jfr_hotlist.py`, `scripts/perf_dashboard.py`, `tests/bench/*` | Fix `-Dghcjvm.reexec.xrs=true` in `jvm_runtime_argv` + `maybe_jfr_rerun`; fix JDK 25 JFR `benchmark.jfc` + `jfr_hotlist.py` dual-schema parser; add ABBA fork interleaving + per-fork `loadavg_1m` / CPU-time + `[NOISY-HOST]` reporting. |
| **WT 7-1** | `wt-w7-1-boot-thread-sync` | `jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java`, `jvm/compiler/src/ghcjvm/compiler/ConcSyncIntrinsic.java`, `jvm/rts/src/ghcjvm/rts/ThreadObserveOps.java`, `Wave7BootAndConcSyncCheck.java` | Recompile all supported `baseDocs` boot modules (`Base`, `Classes`, `Enum`, `Word`, `Int`, `Num`, `Maybe`, `ST`, `Arr`, `Foldable`, `Exception.Type`, etc.) with current `Codegen`; add `ThreadObserveOps.rtsGetThreadId` / `cmpThread` + `mapListArrayUnlifted` fast path. |
| **WT 7-2** | `wt-w7-2-codegen-con-charge` | `jvm/rts/src/ghcjvm/rts/Info.java`, `jvm/rts/src/ghcjvm/rts/Con.java`, `jvm/rts/src/ghcjvm/rts/WeakTrace.java`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `Wave7ConShapesAndCodegenCheck.java` | Precompute `Info.isStaticPtrCon` (eliminates 6.8% `Con.noteConstructed` string check); add flat `Con` shapes `R3`, `R4`, `W1R2`, `W2R1`, `W2R2`, `W2R3`; emit compile-time constant `ldc2_w` byte charges in `Codegen.allocate` (preserving `getAndAdd`); wire 2-arg `Apply.applyRR/RW/WR/WW` in `Codegen.genericApply`; inline `rts_getThreadId` / `cmp_thread` C calls in `Codegen`. |
| **WT 7-3** | `wt-w7-3-bytearray-addr-pap` | `jvm/rts/src/ghcjvm/rts/ByteArray.java`, `jvm/rts/src/ghcjvm/rts/Addr.java`, `jvm/rts/src/ghcjvm/rts/Pap.java`, `jvm/rts/src/ghcjvm/rts/Apply.java`, `jvm/rts/src/ghcjvm/rts/ApStack.java`, `Wave7ByteArrayAddrPapPerfCheck.java` | Direct `long[] words` scalar access inside `synchronized (pin)` when unpinned (eliminates 23.3% `ByteArray.heapView` volatile + `MemorySegment` overhead); fast-path native `Addr` scalar accesses when `liftedCells.isEmpty()`; cache canonical `Pap` `Info` descriptors; eliminate double array cloning in `Pap` / `Apply` / `ApStack.FrameSnap`. |
| **WT 7-4** | `wt-w7-4-stm-mvar` | `jvm/rts/src/ghcjvm/rts/StmTxn.java`, `jvm/rts/src/ghcjvm/rts/MVar.java`, `Wave7StmMVarPerfCheck.java` | Inline 4-entry `StmTxn` read/write logs + direct 2-lock `lockOrderId` ordering + lazy wake-set allocation; lazy `MVar` waiter queues (`null` until contended) + `EMPTY` pre-check in `MVar.tryTake`. |
| **WT 7-5** | `wt-w7-5-unwind-archive` | `jvm/rts/src/ghcjvm/rts/Dispatcher.java`, `jvm/rts/src/ghcjvm/rts/CatchFrame.java`, `jvm/rts/src/ghcjvm/rts/Main.java`, `Wave7UnwindAndJarReadPerfCheck.java` | Tight local frame-unwind loop in `Dispatcher` (`case Abi.RAISE`) preserving exact `Thunk`/`CatchFrame`/`MaskFrame`/`Stm`/`Underflow` semantics; exact-sized single-buffer `ZipFile` reading + guest-entry filtering (`hs/*` & `META-INF/ghcjvm/*`) in `Main.readJar`. |

---

## 4. Preview: Perf Wave 8 (Scalar/Typed Direct Worker Entrypoints)

Once Wave 7 lands and clean Post-Wave-5 / Post-Wave-6 / Post-Wave-7 baselines are recorded on `aarch64-darwin-3.lan`, Wave 8 targets the architectural `Fiber.reserve` + `f.w[]`/`f.r[]` register-file tax:
- Companion typed direct entrypoints (`int b<N>$direct(Fiber f, long w0, ..., Object r0, ...)` for `<= 4` formals) alongside `Info` ABI wrappers, keeping values in JVM locals across known saturated calls and flushing only before safe points / frame pushes (`INV-STACK-001..005`).
- Non-blocking pure primitive worker fast paths (`long b<N>$prim(Fiber f, long w0, ...)`) when fuel/allocation/stack checks cannot suspend.
