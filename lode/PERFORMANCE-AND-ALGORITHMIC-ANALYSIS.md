# Comprehensive Performance, Algorithmic & Data-Type Analysis of `jvm-ghc`

**Date:** 2026-11-05  
**Base Commit:** `d68415f188dc3b7189e9f62bdb770f0da77b9854`  
**Analysis Method:** 10-domain parallel senior architectural & algorithmic audit via `gpt-6-astra` (`codex exec -m gpt-6-astra -s read-only`), grounded in source inspection, Java Flight Recorder (JFR) profile decomposition (`/private/tmp/t5920.jfr`), and archive/manifest bytecode & metadata inventory (`.build/boot-archive/boot-archive.jar`, `T367_letnoescape.jar`).

---

## Executive Summary

This document synthesizes a 10-subagent deep-dive across the entire `jvm-ghc` stack:
1. **Domain 1 — Core Evaluation Loop, Trampoline Dispatch, Closures, Thunks, PAPs & Calling Convention**
2. **Domain 2 — Explicit Haskell Stack, Register Bank, Frame Layout, Safe Points & Unwinding**
3. **Domain 3 — Scheduler, Capabilities, Work-Stealing Sparks, MVars, STM & Timers**
4. **Domain 4 — Primitive Memory, `ByteArray`, `HsArray`, Off-Heap `Addr`, `StablePtrCells` & Vector Ops**
5. **Domain 5 — FFI Downcalls/Upcalls (`MallocOps`), Posix I/O, Device Handles & Weak/Reachability Tracing**
6. **Domain 6 — JVM Bytecode Codegen, Expression Lowering, Case Dispatch, Join Points & Direct Call Acceleration**
7. **Domain 7 — Compiler Frontend Handoff, JSON Parsing, AST Representation, Validator & Admission Complexity**
8. **Domain 8 — Linker, Startup Time, Metadata Pruning & Cold-JVM Boot Latency**
9. **Domain 9 — Native Haskell Compiler Pipeline (`native-hs/**`) & Stage 2 Bootstrap Runtime**
10. **Domain 10 — End-to-End Build/Testsuite Pipeline, `ghc-jvm-frontend`, `ghcd` Daemon & Batch Driver Scaling**

### Headline Empirical & Algorithmic Findings

1. **HotSpot `HugeMethodLimit` Breach in Sharded Dispatch (`ClassLimits.SHARD_BLOCKS = 2000`):**
   - JFR profiling of `T5920` (`/private/tmp/t5920.jfr`, 90.0s, 7,301 execution samples) reveals that `ghcjvm.generated.Classes.runRange$1` and `runRange$2` are **20,024-byte methods** (each switching over 2,000 blocks).
   - OpenJDK 25 enforces an 8,000-bytecode `HugeMethodLimit` when `DontCompileHugeMethods` is enabled (the JVM default). Consequently, **HotSpot refuses to JIT-compile `runRange$1` and `runRange$2`**, leaving **10.7% of total leaf CPU samples executing in the JVM bytecode interpreter**.
   - Lowering `ClassLimits.SHARD_BLOCKS` from `2000` to `<= 250` (keeping every `runRange$k` below ~3,000 bytes) makes every dispatch shard C2-compilable and inlineable without any semantic change.

2. **Trampoline Bounce Overhead (`Dispatcher.runInner` = 19.2% of Leaf CPU) & Recursive Join Points:**
   - Top-level and local known functions already lower self-tail recursion to in-method fuel-checked `GOTO` loops (`Codegen.selfTailCall`).
   - However, **recursive join points** (`Codegen.java:2115-2141, 2651, 4020`) get separate block methods without self-loop metadata: every recursive join jump writes registers and returns `CONTINUE`/`YIELD` to `Dispatcher.runInner`.
   - Furthermore, every inter-block transition returns all the way to `Dispatcher.runInner` before re-entering the same module's `Code.run(label, f)`. Adding a module-local dispatch loop (`while (f.next.code == this)` inside generated `Code.run`) and lowering self-recursive join points to intra-method loops eliminates both dispatch bounces and `Fiber.w`/`Fiber.r` register-bank traffic.

3. **Heap Allocation & Space-Leak Bottlenecks in the RTS:**
   - **5.27 GB allocated in 90s on `T5920`:** `Con.W1` (`I#` / 1-word constructors: **2.57 GB / 48.7%**), `Thunk` (**1.30 GB / 24.6%**), and `Object[]` (**1.28 GB / 24.2%**).
   - **Evaluated Thunk Capture Retention (`Thunk.java:338, 372`):** `Thunk.publish` and `completeUpdate` overwrite `indirectee` and `state = VALUE`, but **never null out `this.words` or `this.refs`**, retaining the thunk's captured free-variable arrays for the lifetime of the indirection!
   - **Unconditional `synchronized (RtsLock.LOCK)` on Every Thunk Update (`Thunk.java:489`):** `wakeWaiters()` acquires the global RTS lock even when `waiters.isEmpty()`.
   - **Unbounded Diagnostic Trace Leaks in Production (`MVar`, `TVar`, `AtomicallyFrame`, `AsyncHarness`):**
     - `MVar.trace` (`MVar.java:65, 172, 209`), `TVar.trace` / `Stm.trace` (`TVar.java:166`, `Stm.java:19`), and `AtomicallyFrame.trace` (`AtomicallyFrame.java:35`) unconditionally allocate and append formatted strings on every concurrency operation in production (`O(operations)` memory leak).
     - `AsyncHarness.all` (`AsyncHarness.java:28, 83`) is an unbounded `ArrayDeque<AsyncReq>` attached to every production fiber via `Capability` that appends every `AsyncReq` and is never read or cleared.
   - **Quadratic Undersaturated PAP Construction (`Codegen.java:2840`, `Pap.java:151-196`):**
     - `Codegen.undersatPap` chains $n$ sequential `applyWord`/`applyRef`/`applyVoid` calls (`O(n^2)` array allocations and copies), and `Pap.applyRef` / `applyVoid` unnecessarily `.clone()` unchanged immutable capture arrays.

4. **Severe FFI & Reachability Per-Call Overhead (`MallocOps`, `WeakTrace`):**
   - **Per-Call FFI Signature Parsing & Duplicate `__error` Downcall Creation (`D-072`, `MallocOps.java:844, 903, 1167`):** `MallocOps.invokeForeign` splits the signature string (`split(",")`), resolves the symbol, and builds a `FunctionDescriptor` *before* checking the `DOWNCALLS` cache; boxes all primitive arguments into `Object[]` (`Codegen.java:6475`); and calls `nativeErrnoCell()`, which looks up `__error`/`__errno_location` and constructs a brand-new `Linker.downcallHandle` **twice on every single foreign call**.
   - **13 KB Dummy `Fiber` Allocation per Full `MVar` in `WeakTrace` (`D-104`, `WeakTrace.java:1502`):** `WeakTrace.pushMVar` allocates `new Fiber(Abi.DEFAULT_FUEL, 64, false)` (allocating `long[1024]` + `Object[1024]`) and calls `mvar.tryRead(...)` on every GC reachability pass instead of calling `mvar.peekTrace()`.

5. **Compile-Time & Pipeline Algorithmic Bottlenecks ($O(N^2)$ Walks):**
   - **`Codegen.importLoad` (`D-073`, `Codegen.java:4767`):** Calls `new ArrayList<>(imports.keySet()).indexOf(f.key())` on every import load ($O(C \cdot I)$ time and allocation).
   - **`Codegen.manifest` + `Admission.topIn` (`D-078`, `Admission.java:956`, `Codegen.java:9608`):** Linear scan over `doc.bindings()` for every binding verdict ($O(B^2)$ per module), plus `Json.parse(key.getBytes(UTF_8))` round-trips for every identity key during manifest emission (`Codegen.java:9740`).
   - **`Admission.Check` Scope-Map Copying (`Admission.java:1768, 1793, 1826`):** Copies the entire `Map<String, Rep>` scope at every `let`, `case`, and alternative ($O(D^2)$ on deeply nested ASTs).
   - **`Validator` Per-Check `Pattern.compile` (`D-115`, `Schema.java:419`), Boxed UTF-8 Decode Buffers (`Canonical.java:84`), and Diagnostic Allocation on Valid Identities (`Schema.java:38, 320`):** Recompiles regexes on every `rep`, allocates two `ArrayList<Integer>` per input byte, and allocates discarded failure diagnostics on 4 out of 5 branches of `oneOf` for every valid `Ident`.
   - **`native-hs` `ClassFileWriter.hs` (`ClassFileWriter.hs:141, 1466, 1580, 1700, 1751`):** Uses `acc ++ eItems` inside `foldl` across instructions, methods, byte literals, stack-map frames, and switch tables ($O(N^2)$ list-spine copying), plus unbuffered singleton `ByteString` chunks per `Builder.word8` in Stage 2 (`native-hs/self-hosted-shims/Data/ByteString/Builder.hs:14`).
   - **Frontend Double `depanal` with `Opt_ForceRecomp` (`frontend/app/Main.hs:359, 388, 420`):** Runs `G.depanal` twice per process while `Opt_ForceRecomp` disables summary reuse, and runs native Cmm/object generation even when compiling for the stock JVM testsuite (`frontend/app/Main.hs:552`).

---

## Domain-by-Domain Deep-Dive

### Domain 1: Core Evaluation Loop, Trampoline Dispatch, Closures, Thunks, PAPs & Calling Convention

**Files Audited:** [`Dispatcher.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Dispatcher.java), [`Code.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Code.java), [`Closure.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Closure.java), [`Info.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Info.java), [`Thunk.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Thunk.java), [`Con.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Con.java), [`Fun.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Fun.java), [`Pap.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Pap.java), [`BlackHoleException.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/BlackHoleException.java), [`UpdateFrame.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/UpdateFrame.java).

#### 1.1 JFR Profile Decomposition of `T5920` (`/private/tmp/t5920.jfr`)
Across 7,301 `jdk.ExecutionSample` events (90.0s wall clock) and 5.27 GB of sampled TLAB/outside-TLAB allocations:

| Leaf Method | Samples | Share | Root Cause |
|---|---:|---:|---|
| `ghcjvm.rts.Dispatcher.runInner` | 1,401 | 19.2% | Trampoline loop + polymorphic `cur.code.run(cur.label, f)` + `f.enforceLiveExtent()` |
| `ghcjvm.rts.Fiber.pushFrame` | 1,191 | 16.3% | Continuation / `UpdateFrame` push + `steps++` |
| `ghcjvm.generated.Classes.b3316` | 538 | 7.4% | Hot generated basic block |
| `ghcjvm.generated.Classes.runRange$2` | 501 | 6.9% | **20,024-byte shard switch (>8 KB `HugeMethodLimit` — interpreted!)** |
| `ghcjvm.rts.Fiber.popFrame` | 482 | 6.6% | Frame pop + `enforceLiveExtent` |
| `ghcjvm.generated.Classes.runRange$1` | 280 | 3.8% | **20,024-byte shard switch (>8 KB `HugeMethodLimit` — interpreted!)** |
| `ghcjvm.rts.Thunk.enter` | 173 | 2.4% | Thunk state machine + `UpdateFrame` installation |
| `ghcjvm.rts.Con.enter` | 112 | 1.5% | `Con` entry + `UpdateFrame` completion |

| Allocated Type | Sampled Bytes | Share | Top Allocation Sites |
|---|---:|---:|---|
| `ghcjvm.rts.Con$W1` | 2.57 GB | 48.7% | `Con.smallWord1` (`I#` / 1-word constructor allocation outside [-128, 127]) |
| `ghcjvm.rts.Thunk` | 1.30 GB | 24.6% | `Thunk.withPayload` (fresh thunk allocation) |
| `java.lang.Object[]` | 1.28 GB | 24.2% | `Thunk.<init>` (`new Object[refCount]`) and continuation frame captures |

#### 1.2 Key Findings & Fixes
1. **Reduce `ClassLimits.SHARD_BLOCKS` from `2000` to `250` ([`ClassLimits.java:16`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/ClassLimits.java#L16)):**
   - Keeps every `runRange$k` method under ~2,500 bytes (well below HotSpot's 8,000-byte `HugeMethodLimit`), eliminating interpreted dispatch shards (`10.7%` of leaf samples in `T5920`).
   - Also replace the linear `if (label < 2000) ... else if (label < 4000)` shard cascade in [`Codegen.java:1058-1084`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L1058-L1084) with a single `tableswitch` on `label >>> 8` (or `label / SHARD_BLOCKS`).
2. **Module-Local Dispatch Loop in Generated `Code.run` ([`Codegen.java:1017`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L1017)):**
   - Inside each module's `run(int label, Fiber f)`, loop while `status == Dispatcher.CONTINUE && f.next.code == this` (when not in `singleStep`/async/check-return mode), dispatching directly to `label = f.next.label` without bouncing out to `Dispatcher.runInner`.
3. **Clear Captured Payload Arrays When Publishing `Thunk` Value ([`Thunk.java:338-378`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Thunk.java#L338-L378)):**
   - Once `indirectee` is published and `STATE.setRelease(this, VALUE)` completes, assign `this.words = EMPTY_WORDS; this.refs = EMPTY_REFS;` (making those fields non-`final`) so evaluated thunks do not retain their free-variable environments (`INV-HEAP-002`).
4. **Guard `Thunk.wakeWaiters()` Against Empty Waiter Lists ([`Thunk.java:489`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Thunk.java#L489)):**
   - Make `waiters` lazily allocated (`null` until a second fiber contends on a `BLACKHOLE`) and check `if (waiters == null) return;` before `synchronized (RtsLock.LOCK)`.
5. **Specialized Small-Payload `Thunk` Subclasses (`Thunk.R1`, `Thunk.R2`, `Thunk.W1R1`):**
   - Just as `Con` has `W1`, `R1`, `R2`, `W1R1` ([`Con.java:387-540`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Con.java#L387-L540)), adding flat-field `Thunk` subclasses for `(0W, 1R)`, `(0W, 2R)`, and `(1W, 1R)` eliminates the `new Object[refCount]` / `new long[wordCount]` array allocations that account for **24.2% of total heap allocation** in `T5920`.
6. **Eliminate Unnecessary Array Clones in `Pap` ([`Pap.java:151-196`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Pap.java#L151-L196)):**
   - `Pap.words`, `Pap.refs`, and `Pap.argReps` are immutable after sealing (`envMutable == false`). `applyWord` can share `this.refs` directly instead of calling `refs.clone()`; `applyRef` can share `this.words`; and `applyVoid` can share `this.words`, `this.refs`, and `this.argReps` without cloning any arrays.

---

### Domain 2: Explicit Haskell Stack, Register Bank, Frame Layout, Safe Points & Unwinding

**Files Audited:** [`Fiber.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Fiber.java), [`Frame.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Frame.java), [`ContFrame.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ContFrame.java), [`CatchFrame.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/CatchFrame.java), [`MaskFrame.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MaskFrame.java), [`AtomicallyFrame.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java), [`Abi.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Abi.java), [`AsyncException.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AsyncException.java), [`AsyncHarness.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AsyncHarness.java), [`StackOverflowException.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/StackOverflowException.java).

#### 2.1 Key Findings & Fixes
1. **Unbounded Memory Leak in `AsyncHarness.all` ([`AsyncHarness.java:28, 83`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AsyncHarness.java#L28)):**
   - Every `Capability` attaches an `AsyncHarness` to its fibers (`Capability.java:81`), and `AsyncHarness.send` appends every `AsyncReq` (retaining sender `Fiber`, target `Fiber`, and exception `Closure`) to `all`, which is never read or cleared anywhere in the codebase. Remove `all` (or gate behind an explicit test flag).
2. **Right-Size Initial `Fiber` Stack Allocation ([`Fiber.java:53, 211`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Fiber.java#L53)):**
   - Every `Fiber` eagerly allocates `new long[1024]`, `new Object[1024]`, `new Frame[64]`, `new int[64]`, `new int[64]` (~13.5 KB) even for short-lived `forkIO` fibers or `initialCapacity = 64` callers (`Math.max(1024, initialCapacity)`). Start at `Math.max(64, initialCapacity)` (~1.5 KB) and let `ensureWords`/`ensureRefs` double on demand up to `maxStackWords`/`maxStackRefs`.
3. **Skip Redundant Zero-Fill on `ContFrame` Pop ([`ContFrame.java:53-68`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ContFrame.java#L53-L68), [`Fiber.java:328-334`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ContFrame.java#L328-L334)):**
   - `ContFrame.push` writes contiguous slices at `wBase`/`rBase` and `pop` reads them back in bulk, which is already zero-allocation (`ContFrame` is a singleton!). However, `popWords` calls `Arrays.fill(wStack, next, wSp, 0L)` on primitive `long` slots on every frame pop. While `Arrays.fill(rStack, next, rSp, null)` is mandatory for `INV-HEAP-002` GC reachability, zeroing dead primitive `long` stack slots on every pop is unnecessary overhead.
4. **Skip `enforceLiveExtent()` When `liveR == prevLiveR` ([`Fiber.java:685-697`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Fiber.java#L685-L697)):**
   - `takeR(idx)` (`Fiber.java:670`) already nulls each reference register slot as it is consumed at block entry. Tracking `highWaterR` (the highest index written since the last clear) reduces `enforceLiveExtent()` from scanning up to `64` slots to `0` iterations when `takeR` has already consumed the arguments.
5. **Expand `Abi.REGISTER_CAPACITY` from `64` to `256` ([`Abi.java:18`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Abi.java#L18)):**
   - Raising `Abi.REGISTER_CAPACITY` from `64` to `256` adds only `(256 - 64) * 12 = 2.3 KB` per `Fiber` while immediately unblocking the 5 remaining upstream testsuite register-pressure refusals (`T26537`, `dsrun023`, `mc03`, `T5742`, `T22798`) with zero changes to the calling convention!

---

### Domain 3: Scheduler, Capabilities, Work-Stealing Sparks, MVars, STM & Timers

**Files Audited:** [`Scheduler.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Scheduler.java), [`Capability.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Capability.java), [`SparkPool.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/SparkPool.java), [`MVar.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MVar.java), [`TVar.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/TVar.java), [`Stm.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Stm.java), [`TimerService.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/TimerService.java), [`RtsLock.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/RtsLock.java), [`WeakTrace.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/WeakTrace.java), [`ThreadCensus.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ThreadCensus.java).

#### 3.1 Key Findings & Fixes
1. **Gate All Production Diagnostic `trace` Allocations Behind a Boolean Flag (`traceEnabled`):**
   - [`Scheduler.java:2124`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Scheduler.java#L2124) formats `"run " + f.id + " cap=" + c.id` on every single scheduler slice before passing it to `DiscardingList.add`!
   - [`MVar.java:65, 172, 209`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MVar.java#L65), [`TVar.java:166`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/TVar.java#L166), [`Stm.java:19`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Stm.java#L19), and [`AtomicallyFrame.java:35`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java#L35) retain unbounded `ArrayList<String>` traces in production, leaking memory proportional to total `MVar`/`STM` operations.
2. **O(1) Run-Queue Membership & Removal in `Scheduler` ([`Scheduler.java:825, 1026`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Scheduler.java#L825)):**
   - `enqueueLocked` calls `q.contains(f)` ($O(q)$ linear scan) and `block` calls `q.remove(f)` across all capability queues ($O(C \cdot q)$). Worse, `MVar.parkLocked` (`MVar.java:841`) and `TVar.parkWaiters` (`TVar.java:218`) call `scheduler.block(f)` when `f` is *already* off the run queue!
   - Add `int runQueueCap = -1` on `Fiber` so `enqueueLocked` checks `if (f.runQueueCap >= 0) return;` in $O(1)$ and `block` skips `q.remove(f)` entirely when `f.runQueueCap < 0`.
3. **Replace `Map<Integer, Fiber> runningByCap` with `Fiber[] runningByCap` ([`Scheduler.java:73`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Scheduler.java#L73)):**
   - Eliminates `Integer.valueOf(c.id)` boxing and `HashMap` lookup on every scheduler dispatch step (`Scheduler.java:2112, 2145`).
4. **Eliminate `Collections.synchronizedList(new ArrayList<>())` Allocation per `Stm.Tx` ([`Stm.java:46-47`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Stm.java#L46-L47)):**
   - A transaction `Tx` is strictly fiber-local until commit; use plain `ArrayList` (or open-addressed `TVar[]` + `Object[]` arrays for $\le 8$ TVars) and sort `writeSet` by `TVar.id` using an array instead of allocating streams/comparators.
5. **Fix $O(n)$ Redundant `q.remove(this)` and $O(k^2)$ `edges.removeIf` in `TimerService` ([`TimerService.java:127, 272, 355`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/TimerService.java#L127)):**
   - In `fireDue`, `q.poll()` already removed the expired `Handle` from the `PriorityQueue`, yet `afterWake()` unconditionally calls `q.remove(this)` ($O(n)$ linear scan over remaining timers). Track `boolean queued` on `Handle` so `q.remove(this)` is only called on early cancellation.

---

### Domain 4: Primitive Memory, `ByteArray`, `HsArray`, Off-Heap `Addr`, `StablePtrCells` & Vector Ops

**Files Audited:** [`ByteArray.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ByteArray.java), [`Addr.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Addr.java), [`AddrCopyOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AddrCopyOps.java), [`ByteArrayAddrCopyOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java), [`StablePtrCells.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/StablePtrCells.java), [`HsArray.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/HsArray.java), [`SmallArray.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/SmallArray.java), [`VectorOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/VectorOps.java), [`PrimOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/PrimOps.java), [`NumericOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/NumericOps.java), [`CompactRegion.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/CompactRegion.java).

#### 4.1 Key Findings & Fixes
1. **Zero-Allocation Bulk `MemorySegment.copy` in `ByteArray`, `AddrCopyOps`, and `ByteArrayAddrCopyOps`:**
   - [`ByteArrayAddrCopyOps.java:85-135`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java#L85-L135) (`toAddr` / `fromAddr`) allocates **two** `new byte[len]` staging arrays and copies byte-by-byte in Java `for` loops.
   - [`ByteArray.java:967-1020`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ByteArray.java#L967-L1020) (`copy(ByteArray, int, ByteArray, int, int)`) allocates a temporary `ByteArray` when either operand is pinned (`backing != null`) and copies byte-by-byte.
   - [`AddrCopyOps.java:59-145`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AddrCopyOps.java#L59-L145) allocates `new byte[len]` and loops byte-by-byte via `readByte`/`writeByte`.
   - **Fix:** Once bounds and lifted-cell overlap checks pass, execute a single `MemorySegment.copy(srcSeg, srcOff, dstSeg, dstOff, len)` (wrapping heap `byte[]` with `MemorySegment.ofArray(bytes)` when unpinned, or `System.arraycopy` when both are heap-backed). This eliminates all temporary buffer allocations and lowers bulk copies to vectorized `memmove`.
2. **Sorted Primitive Offset Directory for Lifted Cells in `Addr` and `StablePtrCells` ([`Addr.java:43`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Addr.java#L43), [`StablePtrCells.java:39`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/StablePtrCells.java#L39)):**
   - While empty segments already short-circuit in $O(1)$, segments containing $m > 0$ lifted `StablePtr`/`FunPtr`/`BCO` cells scan `cells.keySet()` linearly ($O(m)$) on every primitive read/write to check `[off, off + width)` overlap.
   - Replacing `HashMap<Long, Cell>` with a sorted `long[] offsets` + `Cell[] values` binary search (`Arrays.binarySearch`) reduces populated-segment overlap checks to $O(\log m)$ (`2` array comparisons) with zero `Long` boxing.
3. **Bulk `System.arraycopy` in `HsArray.thaw` / `freeze` / `cloneArray` ([`HsArray.java:165-225`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/HsArray.java#L165-L225)):**
   - Replace element-by-element loops and `Arrays.fill` + overwrite in `HsArray` with `Arrays.copyOfRange(src.data, offset, offset + count)`.

---

### Domain 5: FFI Downcalls/Upcalls (`MallocOps`), Posix I/O, Device Handles & Weak/Reachability Tracing

**Files Audited:** [`MallocOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MallocOps.java), [`CallbackArena.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/CallbackArena.java), [`PosixIoOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/PosixIoOps.java), [`DeviceIoOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/DeviceIoOps.java), [`ProcessOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ProcessOps.java), [`SignalOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/SignalOps.java), [`FileLockOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/FileLockOps.java), [`TimeOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/TimeOps.java), [`EncodingOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/EncodingOps.java), [`ConsoleOps.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ConsoleOps.java).

#### 5.1 Key Findings & Fixes
1. **Cache `ERRNO_LOCATION_HANDLE` Once & Cache Pre-Parsed FFI `DowncallSite` (`D-072`, [`MallocOps.java:844, 903, 1167-1241`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MallocOps.java#L844)):**
   - Currently, every single `MallocOps.invokeForeign` call:
     1. Calls `syncFromNativeErrno()` before the call and `syncToNativeErrno()` / `captureErrnoFromState()` after, each calling `nativeErrnoCell()` (`MallocOps.java:844`), which performs `SYMBOL_LOOKUP.find("__error")` and `LINKER.downcallHandle(addr, FunctionDescriptor.of(ADDRESS))` **from scratch twice per FFI call**!
     2. Calls `sig.split(",")`, resolves the target symbol, and builds `FunctionDescriptor` **before** looking up `DOWNCALLS` (`MallocOps.java:1167-1208`).
     3. Boxes all arguments into `Object[]` at the call site (`Codegen.java:6475`) and invokes `MethodHandle.invokeWithArguments(List)` (`MallocOps.java:1241`).
   - **Fix:**
     - Initialize `private static final MethodHandle ERRNO_ADDR_HANDLE` once in `<clinit>`.
     - Key `DOWNCALLS` by a composite `(String symbol, String sig, boolean cconv)` record so cache hits bypass `sig.split(",")`, `FunctionDescriptor` construction, and symbol lookup entirely.
     - Add specialized unboxed `invokeForeignW0`..`invokeForeignW4` entry points using `MethodHandle.invokeExact` to eliminate `Object[]` varargs boxing and `Long` auto-boxing on 0–4 word C calls.
2. **Fix `D-104`: Use `mvar.peekTrace()` in `WeakTrace.pushMVar` ([`WeakTrace.java:1502`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/WeakTrace.java#L1502)):**
   - `WeakTrace.pushMVar` currently allocates `new Fiber(Abi.DEFAULT_FUEL, 64, false)` (~13.5 KB of arrays) and calls `mvar.tryRead(dummy, ...)` (which mutates `mvar.trace`!) on every full `MVar` during reachability tracing. Replace with `Closure val = mvar.peekTrace(); if (val != null) pushClosure(val, ...);`.
3. **Cache Reflection Field Metadata via `ClassValue<Field[]>` in `WeakTrace` ([`WeakTrace.java:1289-1364`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/WeakTrace.java#L1289-L1364)):**
   - `WeakTrace` repeatedly walks class hierarchies calling `getDeclaredFields()` and `setAccessible(true)` on every non-standard object during GC reachability scans. Cache the filtered reference-bearing `Field[]` per class in a static `ClassValue<Field[]>`.
4. **Consolidate `ThreadCensus.liveThreads()` into a Single `synchronized (RtsLock.LOCK)` Pass ([`ThreadCensus.java:19-48`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ThreadCensus.java#L19-L48)):**
   - Currently acquires `RtsLock.LOCK` $1 + 2N$ times for $N$ fibers (`fiberIds()` + `fiberStatus(id)` + `fiberMaskState(id)` per fiber). Expose a single `Scheduler.threadCensusSnapshot()` method under one lock acquisition.

---

### Domain 6: JVM Bytecode Codegen, Expression Lowering, Case Dispatch, Join Points & Direct Call Acceleration

**Files Audited:** [`Codegen.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java), [`CodegenCtx.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java), [`ClassLimits.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/ClassLimits.java), [`LocalFunctions.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java).

#### 6.1 Key Findings & Fixes
1. **Direct Single-Step `Pap` Construction in `Codegen.undersatPap` ([`Codegen.java:2840`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L2840)):**
   - Instead of emitting `Pap.ofFunction(fun)` followed by $n$ sequential `applyWord`/`applyRef`/`applyVoid` calls ($\Theta(n^2)$ array allocations and copies), emit a single `Pap.ofUndersat(Fun, int arityLeft, long[] words, Object[] refs, byte[] argReps)` call that populates the final-sized arrays directly in $\Theta(n)$ time and a single allocation.
2. **Self-Recursive Join-Point Loop Lowering ([`Codegen.java:2115-2141, 2651, 4020`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L2115)):**
   - Top-level and local known functions already lower self-tail calls into fuel-checked JVM `GOTO` loops (`selfTailCall`, [`Codegen.java:3345`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L3345)), keeping loop variables in JVM local slots.
   - Extending the same loop-head + fuel-check lowering to self-recursive join points eliminates both the `Dispatcher` bounce and all `Fiber.w`/`Fiber.r`/`takeR` register-bank traffic on join loops.
3. **`tableswitch` / `lookupswitch` Lowering for Algebraic & Integer `case` Alternatives ([`Codegen.java:4292-4350`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L4292-L4350)):**
   - Currently, algebraic `case` expressions widen the `int` constructor tag (`Info.tag`) to `long` (`i2l`) and emit a sequential chain of `lcmp; ifne` branches ($O(A)$ comparisons for $A$ alternatives).
   - Keeping the constructor tag as `int` and emitting `tableswitch` (for dense tags, $\ge 4$ alternatives) or `lookupswitch` (for sparse tags / 32-bit integer literals) reduces dispatch from $O(A)$ to $O(1)$ / $O(\log A)$.
4. **Fix `D-073`: Store Insertion Ordinal in `Codegen.imports` ([`Codegen.java:4767`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L4767)):**
   - `importLoad` executes `new ArrayList<>(imports.keySet()).indexOf(f.key())` on every imported symbol load ($O(C \cdot I)$ time and temporary list allocation). Storing the ordinal in the `ImportSlot` record (just like `statics` already does at [`Codegen.java:4873`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L4873)) makes `importLoad` $O(1)$.
5. **Fix `D-085` & `D-087`: Reuse Post-Rewrite `SrcLoc` Analysis & Finalized Shard Plan ([`Codegen.java:494, 858, 1123, 5040`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L494)):**
   - Retain the normalized `SrcLoc` file-literal key set computed during `rewriteSrcLoc` instead of rebuilding `SrcLocUses` from scratch in `manifest()`, and build one immutable `ShardPlan` once block emission finishes (`Codegen.java:775`).
6. **Reverse-Dependency Worklist in `LocalFunctions.of` ([`LocalFunctions.java:58-96`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java#L58-L96)):**
   - Replace the iterative `TreeMap` fixed-point rescan ($O(K(K+U)\log K)$) with a reverse-dependency worklist, and share the immutable `LocalFunctions` classification between `Admission` (`Admission.java:1043`) and `Codegen` (`Codegen.java:1252`) when the closure body is unchanged.

---

### Domain 7: Compiler Frontend Handoff, JSON Parsing, AST Representation, Validator & Admission Complexity

**Files Audited:** [`Jstg.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Jstg.java), [`Reader.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Reader.java), [`Admission.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Admission.java), [`FreeExpr.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/FreeExpr.java), [`Primops.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Primops.java), [`Main.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Main.java), [`Validator.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Validator.java), [`Canonical.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Canonical.java), [`Schema.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Schema.java), [`Structure.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Structure.java), [`Semantics.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Semantics.java).

#### 7.1 Key Findings & Fixes
1. **Fix `D-078`: Pre-Index Declaring Document Bindings & String Items for `Codegen.manifest()` ([`Admission.java:956`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Admission.java#L956), [`Codegen.java:9608, 9633`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L9608)):**
   - `Admission.topIn(doc, id)` scans `doc.bindings()` linearly on every call, and `Codegen.manifest()` invokes `topIn` for every effective verdict ($O(B^2)$ comparisons per module), plus `stringItem()` scans `doc.strings()` linearly (`Codegen.java:4891`).
   - Building a `Map<String, Jstg.Binding>` and `Map<String, Jstg.StringLit>` index once for the final rewritten document reduces manifest binding/string classification from $O(B^2)$ to $O(B)$.
2. **Eliminate Canonical Key JSON Reparse Round-Trips in `Codegen.manifest()` ([`Codegen.java:9609, 9660, 9740`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L9740)):**
   - `Codegen.manifest()` takes already-canonical `Ident.key()` strings, encodes them to `byte[]`, calls `Json.parse(...)` to build `LinkedHashMap` trees, and then calls `Json.render(...)` to serialize the manifest back to `String`/`byte[]`. Storing or emitting pre-rendered `RawJson(id.key())` fragments avoids thousands of `String -> byte[] -> Json.parse -> Map -> Json.render` round trips per module.
3. **Replace Scope-Map Copying in `Admission.Check` with a Rollback Scope Table ([`Admission.java:1768, 1793, 1826`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Admission.java#L1768)):**
   - `Admission.Check` copies the entire `Map<String, Jstg.Rep>` scope map on every `let`, `case`, and case alternative ($O(D^2)$ time and memory on deep ASTs). Using a single mutable `HashMap<String, Jstg.Rep>` with an undo log of `(key, previousRep)` pairs (mirroring `FreeExpr.java:58`) makes scope management $O(1)$ per binder.
4. **Share Base Program Maps in `Admission.withOverlay` ([`Admission.java:874-906`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Admission.java#L874-L906)):**
   - `withOverlay` currently copies all $M$ base module entries into two new `HashMap`s ($O(M + O + b)$) on every testsuite compilation request. Using a two-layer lookup (`overlayMap.getOrDefault(mod, baseMap.get(mod))`) makes `withOverlay` strictly $O(O + b)$.
5. **Overhaul `Validator` Allocation & Complexity (`D-115`, [`Schema.java:38, 320, 419`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Schema.java#L419), [`Canonical.java:84`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Canonical.java#L84), [`Semantics.java:708, 985`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Semantics.java#L708)):**
   - Cache compiled `Pattern` instances (`D-115`) and freeze `JstgSchema.definitions()` and `Structure.document()` as `static final` constants instead of rebuilding them per document.
   - Implement a boolean `Schema.matches(Object)` fast path so `Schema.valid()` / `oneOf` does not allocate discarded `List<String>` diagnostic error strings for the 4 non-matching identity branches on every valid `Ident`.
   - Replace `ArrayList<Integer>` boxed code-point/byte-offset buffers in `Canonical.decode` (`Canonical.java:84`) with primitive `int[]` buffers.
   - Pre-index constructor membership per `tycon` in `Semantics.tables()` (`Semantics.java:985`) and `Semantics.algCase()` (`Semantics.java:708`) to eliminate $\Theta(c^2)$ constructor-list scans and repeated `Canonical.rendering` UTF-8 round-trips.

---

### Domain 8: Linker, Startup Time, Metadata Pruning & Cold-JVM Boot Latency

**Files Audited:** [`Linker.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Linker.java), [`Loader.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Loader.java), [`Main.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Main.java), [`JarMain.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/JarMain.java), [`CafRegistry.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/CafRegistry.java), [`NativeAssets.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/NativeAssets.java), [`Reexec.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Reexec.java), [`StartupTimings.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/StartupTimings.java), [`Pruner.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java), [`StockTestsuiteLauncher.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/test/ghcjvm/rts/StockTestsuiteLauncher.java).

#### 8.1 Measured Artifact Inventory (`.build/boot-archive/boot-archive.jar` vs. Pruned `T367_letnoescape.jar`)

| Metric | Unpruned Boot Archive | Pruned `T367` JAR |
|---|---:|---:|
| `.link.json` manifests | 207 | 160 (now ~111 after constructor-manifest prune) |
| Expanded `.link.json` bytes | 47,010,244 (47.0 MB) | 2,315,414 (2.3 MB) |
| Binding records (`B`) | 55,842 | 2,142 |
| Constructor records (`C`, incl. dupes) | 4,636 | 2,787 |
| Unique constructor identities (`U`) | 778 | 845 |
| `.class` entries | 207 | 88 |
| Expanded `.class` bytes | 19,663,335 (19.7 MB) | 11,377,005 (11.4 MB) |
| `Linker` construction `key()` -> `Json.render` calls | 60,478 | 4,929 |

#### 8.2 Key Findings & Fixes
1. **Why Surviving `.class` Bytes Are Still 11.4 MB in a Small Test (`Codegen.java:818, 870`):**
   - `UpstreamTestsuiteBatchDriver` prunes unreachable bindings from `.link.json` manifests and drops completely unreferenced `.class` files, **but surviving generated module classes (`88` modules in `T367`) remain whole (`11.4 MB`)**!
   - When `Linker` instantiates a planned module (`new ghcjvm.generated.Module()`), its constructor executes `initShard$0`..`initShard$k`, constructing its **entire** `Info[] infos` table and calling `CafRegistry.register` for **every** CAF in that module—even when only 1 binding in that module was actually reachable!
   - **High-Impact Fix:** Pass the reachable `info` / `caf` / `static` indices (or lazy per-slot initialization) into module instantiation, or split/prune unreachable block methods and `Info` initializers for precompiled boot modules.
2. **Separate Constructor Validation from Eager Native Info-Table Image Materialization ([`Linker.java:283, 1682`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Linker.java#L283), [`StackDecodeItbl.java:449, 499`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/StackDecodeItbl.java#L449)):**
   - During `new Linker(files)`—before reachability is even computed—the constructor visits all $U$ unique constructors (`845` in `T367`) and calls `Info.constructor` + `attachHeapInfo`, which allocates a **pinned off-heap `ByteArray` native info-table image** (`StackDecodeItbl.java:449`) and publishes IPE provenance for every constructor in the archive.
   - Defer `Info` / `HeapInfo` / pinned `ByteArray` materialization until a constructor is actually referenced by a planned module or static closure.
3. **Eliminate Whole-Binding Linear Scans in `Linker.findEntry` / `findRoot` ([`Linker.java:304, 331, 432`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Linker.java#L304)):**
   - `findEntry()` scans all $B$ bindings linearly per lookup, and FFI mode performs 9 exception-root lookups + a full scan for foreign exports (`11 * B` linear scans). Index exported bindings by `(module, entity)` and foreign-export flag during construction.
4. **Avoid Eager `Thunk.cafThunk(info)` Allocation Before `putIfAbsent` ([`Linker.java:1277`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Linker.java#L1277), [`CafRegistry.java:123`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/CafRegistry.java#L123)):**
   - Check `CafRegistry.lookup(key)` before allocating `Thunk.cafThunk(info)`.
5. **Avoid Eager `prettyKey()` JSON Reparsing on Non-Error Paths ([`Linker.java:1167, 1307, 1340`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Linker.java#L1167)):**
   - Successful closure-CAF filling currently calls `prettyKey()` (which encodes a canonical key string to UTF-8, runs `Json.parse`, and formats a display string) twice per slot, and closure-function materialization calls it once per function. Compute `prettyKey()` lazily only when throwing a refusal or storing a required display name.

---

### Domain 9: Native Haskell Compiler Pipeline (`native-hs/**`) & Stage 2 Bootstrap Runtime

**Files Audited:** [`ClassFileWriter.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs), [`EnvelopePackager.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/EnvelopePackager.hs), [`JarWriter.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/JarWriter.hs), [`ExecutableJarAssembler.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ExecutableJarAssembler.hs), [`PureSourceToJar.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/PureSourceToJar.hs), [`ModuleEnvelope.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/plan-model/ModuleEnvelope.hs), [`ModuleRefCaseLower.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/plan-model/ModuleRefCaseLower.hs), [`ModuleAlgebraicCaseMethods.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/plan-model/ModuleAlgebraicCaseMethods.hs), [`Jstg/Json.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/jstg-reader/Jstg/Json.hs), [`Jstg/SrcLocRewrite.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/jstg-ast/Jstg/SrcLocRewrite.hs), [`SelfHostedCompilerMain.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/self-hosted/SelfHostedCompilerMain.hs), [`native-hs/self-hosted-shims/**`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/self-hosted-shims/Data/ByteString.hs).

#### 9.1 Key Findings & Fixes
1. **Eliminate $O(N^2)$ Growing-Prefix List Appends (`acc ++ ...`) in `ClassFileWriter.hs`:**
   - **Instruction emission ([`ClassFileWriter.hs:1751, 1773`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs#L1751)):** `foldl buildItem` accumulates `acc ++ eItems` ($O(I^2)$ list-spine copying for $I$ instructions) and indexes `itemOffs !! i` linearly ($O(I)$ per branch/label).
   - **Method byte concatenation ([`ClassFileWriter.hs:141`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs#L141)):** `buildMethods` appends each method's `[Word8]` to the growing prefix of all prior methods ($O(\sum |m_i|^2)$).
   - **Byte-array literal initialization ([`ClassFileWriter.hs:1580, 1620, 1679`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs#L1580)):** `stepByte` appends 4 instruction items via `acc ++ ...` for every byte of a literal ($O(L^2)$).
   - **StackMapTable frame accumulation & dispatch switch sorting ([`ClassFileWriter.hs:1466, 1700`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs#L1466)):** Uses `acc ++ [entry]`, first-pivot quicksort on already-ordered dispatch labels ($O(M^2)$), and $O(R \cdot M)$ linear scans to populate `tableswitch` slots, plus `nub` ($O(N^2)$) for method names, dispatch labels, and branch targets ([`ClassFileWriter.hs:99, 1757`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs#L99)).
   - **Fix:** Replace `acc ++ xs` with difference lists (`[a] -> [a]`) or `Data.ByteString.Builder`, replace `itemOffs !! i` with `IntMap` lookup, and replace `nub` / linear switch scans with `Data.Set` / `Data.IntMap`.
2. **Buffer Small Writes in Stage 2 `Data.ByteString.Builder` ([`native-hs/self-hosted-shims/Data/ByteString/Builder.hs:14`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/self-hosted-shims/Data/ByteString/Builder.hs#L14)):**
   - While `Data.ByteString` (`PS ByteArray# Int# Int#`) and `Data.Map.Strict` (size-balanced binary tree) have sound representations, the Stage 2 `Builder` shim defines `word8 w = Builder (BS.singleton w :)`.
   - Emitting a ZIP archive (`JarWriter.hs:550`) calls `word8` 76 times per entry (30-byte local header + 46-byte central directory header). Across ~6,000 entries (`boot-archive` + `bcprov`), `JarWriter` allocates **>450,000 singleton 1-byte `ByteArray#` objects**! Packing `word16LE`/`word32LE` into 2/4-byte chunks or coalescing small writes in `Builder` removes hundreds of thousands of allocations per Stage 2 JAR write.
3. **Cache Validated Boot-Link CRC32 in `ExecutableJarAssembler.hs` ([`ExecutableJarAssembler.hs:543, 598`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ExecutableJarAssembler.hs#L543)):**
   - Even when `PreloadedBootCache` is used, `ExecutableJarAssembler` recomputes bitwise `JarWriter.crc32` (8 shift/XOR loop iterations per byte) across all **47.0 MB** of stored boot-link payloads on every compilation request (~376 million loop iterations per request). Precomputing and storing the validated CRC32 alongside each cached boot payload eliminates 47 MB of bitwise hashing per compile.
4. **Eliminate Quadratic Suffix Liveness & Association-List Scans in `ModuleRefCaseLower.hs` & `ModuleEnvelope.hs` ([`ModuleRefCaseLower.hs:310, 846`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/plan-model/ModuleRefCaseLower.hs#L310), [`ModuleEnvelope.hs:748, 1943, 2764`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/plan-model/ModuleEnvelope.hs#L748)):**
   - Compute live-after sets in a single reverse pass with `Data.Set` instead of rescanning the remaining suffix and calling `nub` at every site, and index module bindings/constructors in `Data.Map.Strict`.

---

### Domain 10: End-to-End Build/Testsuite Pipeline, `ghc-jvm-frontend`, `ghcd` Daemon & Batch Driver Scaling

**Files Audited:** [`frontend/app/Main.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/frontend/app/Main.hs), [`frontend/src/GhcJvm/Frontend/Extract.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/frontend/src/GhcJvm/Frontend/Extract.hs), [`frontend/src/GhcJvm/Frontend/Json.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/frontend/src/GhcJvm/Frontend/Json.hs), [`PureCompilerMain.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/PureCompilerMain.hs), [`PureCompilerDaemon.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/PureCompilerDaemon.hs), [`StockTestsuiteHc.hs`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/StockTestsuiteHc.hs), [`UpstreamTestsuiteBatchDriver.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java), [`SelfHostedBootstrapDriver.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java), [`scripts/run_stock_ghc_testsuite.py`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/scripts/run_stock_ghc_testsuite.py), [`scripts/build_testsuite_closure.py`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/scripts/build_testsuite_closure.py).

#### 10.1 Key Findings & Fixes
1. **Persistent `ghc-jvm-frontend` Worker Pool (Reusing Warm `Ghc` Package State):**
   - While the Java backend runs in a warm `UpstreamTestsuiteBatchDriver` TCP server, every test compilation spawns a cold `ghc-jvm-frontend` OS process (`StockTestsuiteHc.hs:418`), which initializes a fresh GHC session and reloads the package database from scratch.
   - Maintaining a bounded pool of persistent `ghc-jvm-frontend --worker` processes that preserve `homeUnitEnv_unit_dbs` (package database state and external package interfaces) across requests while resetting home-unit targets/diagnostics removes cold GHC session startup on every test.
2. **Eliminate Double `G.depanal` Under `Opt_ForceRecomp` in `ghc-jvm-frontend` ([`frontend/app/Main.hs:359, 388, 420`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/frontend/app/Main.hs#L359)):**
   - `frontend/app/Main.hs` enables `Opt_ForceRecomp` (`line 359`), runs a silenced `G.depanal` (`line 388`) to validate `OPTIONS_GHC` flags, and then calls `G.load G.LoadAllTargets` (`line 420`), which runs `depanalE` a second time. Because `Opt_ForceRecomp` is enabled, GHC's downsweep refuses to reuse the `ModSummary` cache from the first pass (`Downsweep.hs:1261`), repeating file hashing, CPP/preprocessing, and header parsing twice per compile!
   - Running `depanalE` once, validating the resulting `ModuleGraph`, and passing it directly to `GHC.Driver.Make.load'` cuts downsweep work in half while preserving all refusal and warning semantics.
3. **Avoid Redundant Native Cmm/Asm Object Generation When Targeting JVM:**
   - Unless `--jstg-only` is passed, `installHooks` (`frontend/app/Main.hs:552`) runs full native Cmm/assembly/object codegen after extracting the `.jstg.json` AST. Using lightweight stub `.o` / `.hi` emission (when TH/FFI object linking is not required) avoids compiling every Haskell module twice (once to native Mach-O `.o` and once to JVM `.class`).
4. **Shared Immutable Boot Class Archive + Single-Pass FFI Native Library Packaging in `UpstreamTestsuiteBatchDriver` ([`UpstreamTestsuiteBatchDriver.java:1387, 1705`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java#L1387), [`StockTestsuiteHc.hs:871`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/StockTestsuiteHc.hs#L871)):**
   - Currently, `writeFastJar` re-deflates 88+ surviving boot `.class` files (~11.4 MB uncompressed) into every single test's `<output>.jar`, and FFI tests then unzip and rewrite that entire JAR a second time in `StockTestsuiteHc.hs:871` to inject the compiled `.dylib`.
   - Passing FFI `.dylib` paths directly in the batch driver request eliminates the second JAR rewrite, and letting `StockTestsuiteLauncher` load unmodified boot `.class` bytes from a shared read-only archive reduces per-test JAR size from megabytes to kilobytes.
5. **Eliminate Duplicate Admission Pass in `SelfHostedBootstrapDriver` ([`SelfHostedBootstrapDriver.java:237, 265`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java#L237)):**
   - `SelfHostedBootstrapDriver` runs `admission.admit(b)` on every binding of all 19 self-hosted modules before calling `Main.compileModule`, which immediately runs `admission.admit(b)` a second time (`compiler/Main.java:599`).

---

## Master Prioritized Optimization Roadmap

### Tier 1: Immediate High-Leverage Runtime & Compile-Time Wins (Low–Medium Complexity, Zero ABI Change)

| ID | Target | File(s) | Asymptotic / Empirical Impact |
|---|---|---|---|
| **OPT-01** | Lower `ClassLimits.SHARD_BLOCKS` from `2000` to `250` and use quotient `tableswitch` for shard selection | [`ClassLimits.java:16`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/ClassLimits.java#L16), [`Codegen.java:1058`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L1058) | Keeps all `runRange$k` methods $< 3\text{ KB}$ (below HotSpot's 8 KB `HugeMethodLimit`), eliminating the **10.7% interpreted-method bottleneck** seen in `T5920` JFR |
| **OPT-02** | Module-local dispatch loop inside generated `Code.run(label, f)` | [`Codegen.java:1017`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L1017), [`Dispatcher.java:48`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Dispatcher.java#L48) | Eliminates `Dispatcher.runInner` bounce (**19.2% of leaf CPU**) for intra-module block transitions |
| **OPT-03** | Null `Thunk.words` and `Thunk.refs` on `VALUE` publication + guard `wakeWaiters()` when `waiters` is empty | [`Thunk.java:338, 372, 489`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Thunk.java#L338) | Fixes evaluated-thunk closure environment retention leak and eliminates uncontended `synchronized (RtsLock.LOCK)` on every thunk update |
| **OPT-04** | Single-allocation `Pap` construction in `Codegen.undersatPap` + stop cloning immutable arrays in `Pap.apply*` | [`Codegen.java:2840`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L2840), [`Pap.java:151-196`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Pap.java#L151-L196) | Reduces undersaturated PAP creation from $\Theta(n^2)$ copies to $\Theta(n)$ and eliminates redundant array clones |
| **OPT-05** | Gate `MVar`, `TVar`, `Stm`, `AtomicallyFrame`, `Scheduler` trace strings and remove `AsyncHarness.all` leak | [`MVar.java:65`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MVar.java#L65), [`TVar.java:166`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/TVar.java#L166), [`Scheduler.java:2124`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Scheduler.java#L2124), [`AsyncHarness.java:28`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AsyncHarness.java#L28) | Eliminates $O(\text{operations})$ memory leaks in concurrency primitives and per-slice string formatting in `Scheduler` |
| **OPT-06** | Cache `ERRNO_ADDR_HANDLE` once, key `DOWNCALLS` before parsing `sig`, and fix `WeakTrace.pushMVar` (`D-072`, `D-104`) | [`MallocOps.java:844, 1167`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/MallocOps.java#L844), [`WeakTrace.java:1502`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/WeakTrace.java#L1502) | Removes 2 `Linker.downcallHandle` builds + `sig.split(",")` per FFI call and 13.5 KB dummy `Fiber` allocation per `MVar` in GC trace |
| **OPT-07** | Zero-allocation `MemorySegment.copy` in `ByteArray`, `AddrCopyOps`, and `ByteArrayAddrCopyOps` | [`ByteArray.java:967`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ByteArray.java#L967), [`AddrCopyOps.java:59`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/AddrCopyOps.java#L59), [`ByteArrayAddrCopyOps.java:85`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java#L85) | Replaces multi-buffer `new byte[len]` staging and byte-by-byte loops with intrinsic vectorized `MemorySegment.copy` |
| **OPT-08** | Fix `D-073` (`importLoad` ordinal), `D-078` (`manifest` binding index), and `D-115` (`Validator` regex/schema cache) | [`Codegen.java:4767, 9608`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L4767), [`Admission.java:956`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Admission.java#L956), [`Schema.java:419`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/validator/src/ghcjvm/validator/Schema.java#L419) | Eliminates $O(C \cdot I)$ import scans, $O(B^2)$ manifest binding scans, and per-check regex/schema rebuilds |

### Tier 2: Structural Codegen, RTS & Native-HS Scaling Optimizations (Medium Complexity)

| ID | Target | File(s) | Asymptotic / Empirical Impact |
|---|---|---|---|
| **OPT-09** | Self-recursive join-point loop lowering + `tableswitch`/`lookupswitch` case dispatch | [`Codegen.java:2115, 4292`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L2115) | Turns recursive join points into register-free JVM local loops and $O(A)$ case chains into $O(1)$ / $O(\log A)$ switches |
| **OPT-10** | Specialized flat-field `Thunk` subclasses (`Thunk.R1`, `Thunk.R2`, `Thunk.W1R1`) | [`Thunk.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Thunk.java), [`Codegen.java`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java) | Eliminates `Object[]` / `long[]` payload arrays (**24.2% of total heap allocation** in `T5920`) for 1–2 capture thunks |
| **OPT-11** | Raise `Abi.REGISTER_CAPACITY` from `64` to `256` + right-size initial `Fiber` stacks (`64` slots) + $O(1)$ `Scheduler` queue tracking | [`Abi.java:18`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Abi.java#L18), [`Fiber.java:53`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Fiber.java#L53), [`Scheduler.java:825`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Scheduler.java#L825) | Unblocks all 5 register-pressure testsuite refusals (`T26537`, `dsrun023`, `mc03`, `T5742`, `T22798`), cuts initial `Fiber` footprint by 70%, and makes `enqueue`/`block` $O(1)$ |
| **OPT-12** | Rollback scope map in `Admission.Check` + two-layer `Admission.withOverlay` + worklist `LocalFunctions` | [`Admission.java:874, 1768`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Admission.java#L874), [`LocalFunctions.java:58`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java#L58) | Eliminates $O(D^2)$ scope copying, $O(M)$ overlay map copying, and $O(K^2)$ local-function fixed-point scans |
| **OPT-13** | Replace `acc ++ ...` in `ClassFileWriter.hs`, buffer Stage 2 `Builder.word8`, and cache boot-link CRC32 in `ExecutableJarAssembler.hs` | [`ClassFileWriter.hs:141, 1751`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ClassFileWriter.hs#L141), [`Builder.hs:14`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/self-hosted-shims/Data/ByteString/Builder.hs#L14), [`ExecutableJarAssembler.hs:543`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/ExecutableJarAssembler.hs#L543) | Eliminates quadratic list appends in Haskell classfile generation, >450,000 1-byte allocations in Stage 2 JAR writing, and 47 MB of bitwise CRC32 per cached native link |

### Tier 3: Cold-Start Linker/Module Pruning & Persistent Frontend Architecture (Medium–High Complexity)

| ID | Target | File(s) | Asymptotic / Empirical Impact |
|---|---|---|---|
| **OPT-14** | Lazy `Info` / `HeapInfo` / CAF initialization in `Linker` and generated modules | [`Linker.java:283, 1277`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Linker.java#L283), [`Codegen.java:818`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/jvm/compiler/src/ghcjvm/compiler/Codegen.java#L818) | Avoids materializing all 845 constructor native info-table images and all unreachable `Info[]`/CAF entries in surviving boot modules on cold start |
| **OPT-15** | Single-pass `depanalE` + persistent `ghc-jvm-frontend` session worker pool | [`frontend/app/Main.hs:359, 388, 420`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/frontend/app/Main.hs#L359), [`StockTestsuiteHc.hs:418`](file:///Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/classfile-writer/StockTestsuiteHc.hs#L418) | Eliminates double downsweep/preprocessing per compile and amortizes GHC package-database startup across testsuite/build invocations |
