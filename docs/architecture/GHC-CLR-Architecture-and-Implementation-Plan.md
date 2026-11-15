<!-- SPDX-License-Identifier: Apache-2.0 -->
# GHC Haskell on the CLR — Architecture and Implementation Plan (`CLR.plan`)

- **Status:** planned architecture & implementation roadmap (sequenced after `jvm-ghc` Waves 22–26 ABI stabilization)
- **Date:** 2026-11-14
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target profile:** `stable-ghc-9.14`, target triple `clr-unknown-net10`, .NET 10 (`CoreCLR` + `RyuJIT` Dynamic PGO; optional `NativeAOT` link substrate), `clr64`
- **Companion documents:**
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — configure-time `<target>-ghc` driver, phase pipeline, Cabal platform axes, and daemon model
  - [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md) — `JSTG → MSTG` (*Managed STG*) naming decision, semantic charter (`MSTG` vs `NSTG`), and Phase 0 migration plan
  - [`GHC-JVM-Architecture-and-Implementation-Plan.md`](GHC-JVM-Architecture-and-Implementation-Plan.md) — foundational JSTG/MSTG & RTS semantic contract
  - [`../reports/GHC-CLR-TRANSLATION-AND-APPLICABILITY.md`](../reports/GHC-CLR-TRANSLATION-AND-APPLICABILITY.md) — JVM-vs-CLR runtime tradeoff analysis
  - [`../reports/PERF-PARADIGM-SHIFT-TO-SUB-1X-PLAN.md`](../reports/PERF-PARADIGM-SHIFT-TO-SUB-1X-PLAN.md) — 651-module JSTG census & typed-worker lowering architecture
  - [`../reports/AB-EXPERIMENTS-FORENSIC-AUDIT.md`](../reports/AB-EXPERIMENTS-FORENSIC-AUDIT.md) — empirical anti-patterns never to repeat

---

## 1. Purpose & Core Design Thesis

Build `clr-unknown-net10-ghc` — GHC configured for the `.NET 10` Common Language Runtime — sharing **100% of the GHC frontend, `MSTG` (*Managed STG*, `mstg-3.0`, evolved from `jstg-2.3` at Phase 0; see [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md)), and pure-Haskell `GHC.Mstg.Optimize` middle-end** with `jvm-unknown-java25-ghc`, paired with:
1. a **pure-Haskell ECMA-335 PE/CIL `.dll` emitter (`CilDllWriter.hs`)** inside GHC (requiring zero C#, Python, JDK, or `dotnet` SDK on the compilation host to emit `.dll` assemblies; `INV-COMP-006`), and
2. a compact **`~25k` LOC C# runtime (`GhcClr.Rts.dll`)** exploiting CIL's Day-1 systems primitives (`readonly struct` / `ValueTuple`, GC-tracked interior `ref T` pointers, `Span<byte>`, verified `tail.` calls, `DependentHandle` ephemerons, and `[SuppressGCTransition]` unmanaged function pointers).

**Strategic advantage over `jvm-ghc`'s bootstrap history:** `jvm-ghc` spent Waves 1–21 proving functional completeness inside a uniform STG heap-array interpreter (`Fiber.w[]`/`r[]` + `Dispatcher`) and discovering empirically why universal interpreter tweaks plateau at `~12×` native while lowered typed workers (`collatz` `0.62×`, `tak` `1.79×`) match or beat `ghc -O2`. By sequencing `clr-unknown-net10-ghc` right as `jvm-ghc` Waves 22–26 finalize the lowered ABI — and extracting that settled middle-end into pure-Haskell **`MSTG` (`GHC.StgToMstg` + `GHC.Mstg.Optimize`) once** for both targets — the CLR backend **skips the 20-wave interpreter plateau on Day 1**.

---

## 2. Configure-Time Target, Driver, and Products (`UNIFIED-DESIGN.md` Alignment)

Following [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) §1, `clr-unknown-net10-ghc` is a **separate configure-time GHC bindist** built with `cabal-install 3.17` (never Hadrian). Neither `jvm-unknown-java25-ghc` nor `clr-unknown-net10-ghc` switches backends via a runtime `--target=` flag.

### 2.1 Target Triple, Platform Axes, and ABI Bindists

```text
clr-unknown-net10-ghc Main.hs     ≡     ghc Main.hs   (inside the clr-unknown-net10 bindist)
```

| Axis | Value | Cabal / CPP Predicate | Meaning |
|---|---|---|---|
| **Architecture** | `clr` (`ArchCLR`) | Cabal `arch(clr)`, CPP `clr_HOST_ARCH=1` | ECMA-335 CIL bytecode target (host CPU macros `x86_64_HOST_ARCH` / `aarch64_HOST_ARCH` are never defined in guest Haskell) |
| **OS** | `net10` (`OSNet "10"`) | Cabal `os(net10)`, CPP `net10_HOST_OS=1` | Baseline .NET 10 execution environment (host kernel macros `darwin_HOST_OS` / `linux_HOST_OS` / `mingw32_HOST_OS` are rejected in guest code) |
| **Vendor** | `unknown` | *(unused, per GHC convention)* | — |

**Separate bindists for incompatible ABIs / substrates (`UNIFIED-DESIGN.md` §1):**
- `clr-unknown-net10-ghc` (`abi(vanilla)`): standard verifiable/unmanaged-FFI CIL assemblies running on CoreCLR 10 JIT (Dynamic PGO enabled by default; optional `ReadyToRun` pre-JIT cache).
- `clr-unknown-net10-prof-ghc` (`abi(prof)`): cost-centre profiling closure/stack layout (vanilla bindist refuses `-prof`).
- `clr-unknown-net10-aot-ghc` (`os(net10-aot)` / `abi(aot)`): static whole-program `NativeAOT` (`ilc`) substrate producing zero-VM native Mach-O / ELF / PE executables (`<10 ms` cold start).

**Cabal companion sources (`clr-sources`):**
The CLR counterpart to `c-sources` and `jvm-sources`. Entries under `if arch(clr)` accept `.dll` assemblies (bundled as built) and `.cs` sources (compiled via `csc` / `dotnet` targeting `net10.0` when present).

### 2.2 Shared In-Tree GHC Pipeline (`clrPipeline` Beside `jvmPipeline`)

```text
Haskell source (.hs / .lhs)
  parser → renamer → typechecker → plugins → Core (-O1/-O2 + cotune) → STG → unarise
  ↓
MstgCore        GHC.StgToMstg → canonical Mstg.Doc (mstg-3.0; OptFacts: tag_sig, strictness, one_shot, cpr)
  ↓             [100% shared in-tree Haskell phase with jvm-unknown-java25-ghc]
MstgOpt         GHC.Mstg.Optimize → managed-runtime functional IR (ManagedDirectCall, PureRecCall,
  ↓             UnboxedReturn, AllocSingleEntry, AllocSelector, RegionVirtualCon, TmcLoop,
  ↓             ManagedSlice, SimdCountedLoop, InitPlain/PublishRelease memory-order tags, ChargeBytes)
CilEmit         pure-Haskell ECMA-335 PE/CIL module writer (CilDllWriter.hs → <Module>.dll)
  ↓             [replaces ClassFileWriter.hs → <Module>.class; zero dotnet/csc needed]
ClrLink         library .dll assembly OR standalone executable (<prog> + <prog>.dll +
                <prog>.runtimeconfig.json + GhcClr.Rts.dll + content-hashed native C assets)
```

| Flag / Input | `clr-unknown-net10-ghc` Behavior | `jvm-unknown-java25-ghc` Counterpart |
|---|---|---|
| `-E` | Stop after CPP/unlit preprocessing | `-E` |
| `-C`, `-S` | Refused (no Cmm / assembly phase) | Refused |
| `-c` | Stop after per-module `<Module>.dll` + `<Module>.hi` | Stop after `<Module>.class` + `<Module>.hi` |
| `--mstg-out <dir\|->` | Write canonical `.mstg.json` and stop (unless `-o` set) | Identical (`--jstg-out` kept as transition alias) |
| `-ddump-mstg-core` / `-ddump-mstg` | Write `<Module>.mstg.json` (pre/post `MstgOpt`) and continue | Identical (`-ddump-jstg` kept as transition alias) |
| `.mstg` / `.mstg.json` / `-` | Enter pipeline directly at `Mstg` phase (byte-identical `.dll`) | Identical (`.jstg` / `.jstg.json` kept as alias) |
| `--daemon` / `--daemon-serve` | Persistent warm `HscEnv`/boot-cache daemon (`/tmp/ghc-daemon-<uid>/clr-unknown-net10/...`) | Identical (`PureCompilerDaemon.hs`) |
| `-fclr-target=10`, `-fclr-verify`, `-fclr-ref <dll>`, `-optclr <arg>` | Target validation, IL verification gate, assembly refs, runtime launcher args | `-fjvm-target=25`, `-fjvm-verify`, `-fjvm-cp`, `-optjvm` |

---

## 3. Compatibility & Architectural Invariants on the CLR

All `jvm-ghc` invariants carry over with explicit CLR bindings:

```text
source_profile       = ghc-9.14
mstg_abi             = mstg-3.0  (supersedes jstg-2.3 at Phase 0; backwards-compatible reader)
rts_abi              = ghc-clr-rts-1.0
clr_profile          = net-10.0
machine_model        = clr64  (Int#/Word# = int64/uint64, Char# = int32, Float#/Double# = IEEE 754)
platform_profile     = pure | native-<os>-<arch>
```

1. **`INV-COMP-001..006` (Frontend Seam & Zero-Python Pure-Haskell Toolchain):**
   - `CilDllWriter.hs` and `ClrAssembler.hs` are written in **pure Haskell** (`base`, `bytestring`, `containers`). Because GHC itself — including `GHC.StgToMstg`, `GHC.Mstg.Optimize`, and `CilDllWriter.hs` — is pure Haskell, compiling GHC with `clr-unknown-net10-ghc` yields a **self-hosted CLR Stage-2 compiler (`ghc.dll`) automatically** with zero C# compiler code to maintain.
2. **`INV-STACK-001..005` (Explicit Haskell Stack — Strictly Mandatory on CoreCLR):**
   - **Hard CoreCLR constraint:** Hardware `StackOverflowException` on CoreCLR **cannot be caught or recovered** and terminates the OS process immediately.
   - Therefore, all `Update`, `Catch`, `Mask`, `Atomically`, and suspended continuation state lives on an explicit heap `Fiber` stack (`ws[]`, `rs[]`, `frames`), and every non-tail direct CIL call enforces a strict recursion depth cap (`MAX_CLR_DIRECT_DEPTH = 64` → bounce to `Fiber`/`Dispatcher`).
3. **`INV-RTS-001..004` (Green Fibers, Non-`.cctor` CAFs, & ARM64 Memory Ordering):**
   - Haskell `Fiber`s (`TSO`s) and `Capability` carriers are RTS-scheduled; .NET `Task`/`async` and `Thread.Interrupt` are never used for Haskell scheduling or `throwTo`.
   - Generated guest types **never emit `.cctor`** (CLR `TypeInitializationException` is sticky, violating `INV-RTS-003` async-exception CAF retry); only RTS-internal immutable link-descriptor holder classes may use `.cctor`.
   - **Critical ARM64 ECMA-335 Memory-Model Rule (`ADR 0013` Port):** Unlike Java's `JLS §17.5`, ECMA-335 `initonly` (`readonly`) fields **do not** emit an automatic `dmb ishst` `StoreStore` barrier at constructor return for primitive fields (`Con.W1.w0`). Therefore:
     - `Thunk.Publish`, `MVar`, `TVar`, and cross-capability `Fiber` handoffs MUST publish via `Volatile.Write` (`stlr` on ARM64); and
     - When `Capabilities > 1` (`!IsFixedSingleCap`), `writeMutVar#` (`IORef`) and `writeArray#` (`MutableArray#`) MUST use `Volatile.Write` (or `Interlocked.MemoryBarrier()` before store) so newly allocated `Con` payloads are never observed half-initialized on ARM64. Port `LitmusCheck` (`L1–L5`) and `ThunkPayloadLitmusCheck` before enabling `-N > 1`.
4. **`INV-HEAP-001..005` (Ordinary CLR Objects + Native `DependentHandle` Ephemerons):**
   - Closures are ordinary CoreCLR GC objects (`Closure` stays `internal` to `GhcClr.Rts` so raw closures never escape to arbitrary .NET callers).
   - `mkWeak# k v finalizer` uses **`System.Runtime.DependentHandle`** (CoreCLR's native C++ GC ephemeron primitive) + resurrection-safe finalizer queues, restricting custom RTS graph walks strictly to `BlockedIndefinitelyOnMVar` / `BlockedIndefinitelyOnSTM` deadlocked-fiber diagnosis.
5. **`INV-FFI-001..003` (Standard P/Invoke & Unmanaged Function Pointers):**
   - Native C calls use `NativeLibrary.Load` + `delegate* unmanaged[Cdecl]` (with `[SuppressGCTransition]` strictly restricted to verified/non-blocking `ccall unsafe` leaves that do not touch `errno` or invoke Haskell callbacks) and `[UnmanagedCallersOnly]` stubs for `foreign import ccall "wrapper"`.

---

## 4. Dual-Tier CIL Execution & Data Layout Design (Day-1 Post-Wave-25 Architecture)

Rather than starting with a pure `Fiber` interpreter and retrofitting fast paths later, `CilDllWriter.hs` emits the **two-tier architecture** from Day 1, while explicitly banning every losing design caught in [`AB-EXPERIMENTS-FORENSIC-AUDIT.md`](../reports/AB-EXPERIMENTS-FORENSIC-AUDIT.md):

### 4.1 Value Representations (`GhcClr.Rts`)

- **`Closure` (abstract base):** empty header (`16B` on 64-bit CoreCLR).
- **`Con` (sealed flat subclasses + generic value carrier):**
  - Nullary singletons (`True`, `False`, `[]`, `()`, `EQ`/`LT`/`GT`) + `CHARLIKE` (`0..255`) / `INTLIKE` (`-128..255` for escaping boxes only).
  - Fixed flat sealed subclasses: `Con0`, `ConW1`, `ConW2`, `ConW3`, `ConW4`, `ConR1..ConR8`, `ConW1R1..ConW2R3`, `ConN` (direct array ownership, zero double-cloning).
  - Unboxed strict `Double#` fields stored natively as `double` (no `BitConverter` round-trips); under `-funbox-small-strict-fields` (enabled by default at `-O1`/`-O2`), strict scalars unpack directly into `ConW*` lanes.
  - Contiguous unboxed arrays (`ValueTuple<double, double>[]` / `ComplexDouble[]`) for strict unpacked element arrays.
- **`Thunk` (24–32B single-word state machine):**
  - Single `object? _stateOrPayload` (`UNEVAL_SENTINEL` → claiming `Fiber` → `ContendedBlackhole` → settled WHNF value) managed via `Interlocked.CompareExchange` / `Volatile.Write` (`L1–L5`), bypassing atomic CAS via plain read/write only when `RtsConfig.IsFixedSingleCap` is **frozen at startup** (`static readonly bool` under `-N1` with no off-carrier contenders, JIT-folded to **0 instructions** by Tier-1 RyuJIT; on `.NET NativeAOT`, which has no JIT deoptimization, dynamic mid-run capability widening uses a normal branch or atomic CAS).
  - **`SingleEntryThunk` (`ISO-03a` widened):** admits per-control-flow-path one-shot thunks (including diamond `case` arms and word-capturing environments) and clears captured refs immediately on entry.
  - **`SelectorThunk` (`ISO-03b` cleaned):** shortens in-place **only** when the projected field `f_k` is already settled WHNF (`!(ft is Thunk)`) — **zero `ShortenedField` wrapper objects, zero `FORWARD_FRAME` 2-phase forcing, zero GC-trace hooks**.
- **`Pap` (`ISO-05` cleaned):**
  - Flat immutable `PapC0`, `PapR1`, `PapR2`, `PapW1`, `PapW2`, `PapW1R1..W2R2`, `PapN` carrying a `byte ShapeTag`.
  - **`Apply` dispatches via `switch (pap.ShapeTag)` (`CIL switch` jump table)** — never 10-way virtual lane calls (avoiding RyuJIT's 2-class GDV megamorphism cliff!) — and preserves flat shapes on partial growth (`PapR1 + R1 → PapR2`).

### 4.2 Control-Flow & Calling-Convention Tiers

1. **Tier A — `$pure` / `$pureRec` / `$clrDirect` Static Workers (`51%–58%` of all GHC functions):**
   - Signature: `static TResult fn$clrDirect(Capability cap, Fiber f, T1 a1, ..., int depth)` (or `Fiber`-free for pure scalar loops).
   - Admits scalar primitives (`long`, `double`, `int`), `Bool`/enum tag returns (`int`), lambda-lifted local loop closures (`free <= 4`), bang-strict / `tag_sig: "whnf"` ADT scrutiny (inline `Con.Tag` switch + field loads, bouncing to `Fiber` on rare unevaluated `Thunk`), and zero-width `State#` (`Rep.VOID`) array/pointer loops.
   - Guarded by `if (depth >= 64 || --cap.Fuel <= 0) return Bounce(...)` (`INV-STACK-004/005`).
2. **Tier B — Native `ValueTuple` `$unboxed` Multi-Return Workers (`Wave 23` equivalent, `6,004` sites):**
   - Multi-result `$w*` workers (`(# a, b #)` and CPR flat constructors) return **`readonly struct ValueTuple<...>`** directly on the CIL operand stack.
   - RyuJIT Physical Promotion enregisters fields in hardware return registers (`x0/x1`, `rax/rdx`) — **zero `Capability.retW0..3` heap scratch fields and zero polymorphic caller normalization (`ISO-01` banned)**.
3. **Tier C — Bounded CIL `tail.` Calls & `ilverify`-Clean `ConTmcR2` Interior-Pointer `TMC` Loops:**
   - Eligible cross-function exact-arity tail calls (`f → g`, when no unmaterialized shadow `Update`/`Catch`/`Mask` frame or stack-local `Span<byte>` is live) emit **`tail. call`**, **always paired with explicit `tailBudget`/`depth` bounce checks** (`INV-STACK-001..005`, because ECMA-335 `tail.` is advisory on certain RyuJIT ARM64 shapes and drops caller frames immediately).
   - Strict tail-modulo-`(:)` spine builders (`(++)`, `replicate`, `$w*` strict list workers) allocate a dedicated mutable **`ConTmcR2`** cell (because ECMA-335 III.1.8.1.2.2 `ilverify` rejects `ldflda` mutation of an `initonly` field outside `.ctor`, keeping ordinary `ConR2.r1` `initonly`!) and drive **GC-tracked `ref object` (`ldflda ConTmcR2.r1`) destination-passing loops** with a release store (`Volatile.Write`) on shared ARM64 publication.
   - Size-gated immediate-return continuation inline (`AST nodes <= 8` scalar continuations or shared in-method join label, salvaging `ISO-02b`'s `-18%` win with zero `tak` code bloat).
4. **Tier D — Block-Local `Span<byte>` Unified Memory Primops (`ByteArray#` & `Addr#`):**
   - Storable `Addr#` values across closures and `Fiber` stack slots remain `(object? owner, long offset)` (`INV-STACK-003`, since `Span<byte>` is a stack-only `ref struct`), while inside non-suspending `$clrDirect` basic blocks both movable `ByteArray` (`byte[]`) and native/pinned `Addr` (`NativeMemory` / `GCHandle` with explicit `ManagedAnchor` lifetime) materialize `Span<byte>` / `ref byte` (`Unsafe.ReadUnaligned` / `WriteUnaligned` + `Vector128`/`Vector256` bulk compare/copy/scan), eliminating all per-byte volatile/FFM taxes.
5. **Tier E — Cross-Assembly Static Linking & Tier-1 Constant Folding (`Wave 22B` equivalent):**
   - Direct cross-assembly static calls (`call TargetAssembly.Module::fn$clrDirect`) link natively in CoreCLR without `ImportBootstrap` `invokedynamic`.
   - Immutable module link descriptors (`Info`, nullary `Con` singletons) sit in pre-initialized `static readonly` holder fields, which Tier-1 RyuJIT folds to immediate pointer/integer constants (while mutable CAFs remain RTS-managed `CafCell`s).

---

## 5. Pure-Haskell `CilDllWriter.hs` & Codebase Size Budget

Because ECMA-335 CIL stack types are inferred by a single forward pass, **PE/CIL `.dll` files have no `StackMapTable` attribute** — making `CilDllWriter.hs` simpler than our existing `2,093`-LOC [`ClassFileWriter.hs`](../../native-hs/classfile-writer/ClassFileWriter.hs):

| New Component | Language | Estimated Size | Notes & Reuse |
|---|---|---|---|
| **GHC Frontend + `GHC.StgToMstg` + `boot-archive` `.mstg.json` (`207` mods)** | Haskell | **`0` new LOC** | 100% shared with `jvm-unknown-java25-ghc` |
| **Shared `GHC.Mstg.Optimize` Middle-End (`mstg-3.0`)** *(built once for JVM + CLR)* | Haskell | *Shared (`~8k` LOC)* | Ported once from settled `jvm-ghc` Wave 22–26 passes; serves **both** targets |
| **`CilDllWriter.hs` + `ClrAssembler.hs`** | Pure Haskell | **`~4k–5k` LOC** | Deterministic PE32+ headers, ECMA-335 II.22 metadata heaps/tables, CIL opcodes, `.maxstack`, `runtimeconfig.json` + apphost bundler (`0` host `dotnet` dependency) |
| **`clr-unknown-net10-ghc` Driver / Daemon Wiring** | Pure Haskell | **`~1.5k` LOC** | Parameterizes `PureCompilerMain.hs` / `PureCompilerDaemon.hs` / `CabalClrSources.hs` |
| **`GhcClr.Rts.dll` Core (`Closure`/`Con`/`Thunk`/`Pap`/`Fiber`/`Scheduler`/`STM`)** | C# (`.NET 10`) | **`~13k–15k` LOC** | Direct 1:1 port of proven `jvm/rts` state machines + ARM64 `Volatile.Write` rules |
| **`GhcClr.Rts.dll` Primops, `Span<byte>`, `BigNat`, `DependentHandle`, FFI** | C# (`.NET 10`) | **`~9k–12k` LOC** | `3.5×` smaller than `jvm/rts` thanks to `Span<byte>`, `UInt128`/`BigInteger`, `DependentHandle`, and `[SuppressGCTransition]` |
| **Test/Benchmark Harness Adapters (`dotnet` / `NativeAOT`)** | Python / C# | **`~2.5k` LOC** | Plugs into `run_native_vs_jvm_bench.py` (generalized), `run_nofib.py`, and stock `runtests.py` |
| **Total CLR-Specific New Code** | Haskell + C# | **`~30k–36k` LOC** | *(Plus shared `~8k` LOC Haskell `MSTG` optimizer benefiting JVM & CLR alike)* |

---

## 6. Ordered Implementation Phases & Acceptance Gates

> **Sequencing rule:** Finish stabilizing `jvm-ghc` **Waves 22–26** in `Codegen.java` *first* so `jstg-2.3` stays zero-churn across all `3,413` active files/worktrees while the lowered worker ABIs (`$jvmDirect`, `$unboxed`, `OptFacts`, cleaned `ISO-02/03/05/06`) are empirically proven before freezing `mstg-3.0`.

### Phase 0 — `JSTG 2.3 → MSTG 3.0` (*Managed STG*) & Shared Pure-Haskell `GHC.Mstg.Optimize` Extraction (`~1.5 weeks`, benefits JVM & CLR)
- Introduce `GHC.StgToMstg` + `GHC.Mstg.Syntax` (`mstg-3.0`, keeping `-ddump-jstg` / `--jstg-out` / `.jstg` as backwards-compatible driver aliases; see [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md)).
- Extract the proven Wave 22–26 lowering passes (`OptFacts` propagation, `ManagedDirectCall` / `PureRecCall` / `UnboxedReturn` admission, lambda-lifting of read-only loop captures, `AllocSingleEntry`, `AllocSelector`, `RegionVirtualCon`, `TmcLoop`, `ManagedSlice`, `SimdCountedLoop`, `InitPlain`/`PublishRelease` memory-ordering tags, `ChargeBytes`, `SpeculativeEval`) into pure-Haskell `GHC.Mstg.Optimize`, bringing `jvm-unknown-java25-ghc` (`ClassFileWriter.hs`) to 100% general-STG parity with `Codegen.java`.
- **Gate:** `jvm-unknown-java25-ghc` compiles all `207` `boot-archive` modules + `35/35` suite cells in pure Haskell via `MSTG-Opt` with zero `java` calls at compile time.

### Phase 1 — `CilDllWriter.hs` + Minimal `GhcClr.Rts` + Tier-1 Kernel Vertical Slice (`~1.5 weeks`)
- Implement deterministic `CilDllWriter.hs` (PE32+ + ECMA-335 tables + CIL emitter) and `ClrLoader` token verifier.
- Implement core `GhcClr.Rts.dll` (`Closure`, `Con`, `Thunk`, `Pap`, `Fiber`, `Dispatcher`, `Capability`, integer/float ALU primops) with `$clrDirect`, `ValueTuple` `$unboxed`, and `tail.` enabled from Commit 1.
- **Gate:** Verified `.dll` assemblies (`ilverify` clean) pass differential execution against native GHC on `hello`, `collatz`, `fib`, `tak`, `nqueens`, `rb-tree-map`, and `tail-sum:int64` at **`< 3.0×` native** out of the box.

### Phase 2 — Memory/Concurrency/Weak RTS & Full 207-Module `boot-archive` (`~2 weeks`)
- Implement `Span<byte>` `ByteArray#`/`Addr#` primops, `UInt128`/`BigInteger` `BigNatOps`, `MVar`/`TVar`/`StmTxn`, `DependentHandle` `Weak#`, async `throwTo` stack-unwinding + `BLACKHOLE` revert, and POSIX FD I/O shims.
- Run ARM64 memory-ordering litmus suite (`L1–L5` + `MutVar`/`MutableArray` `Con` publication litmus with negative plants).
- Compile all `207` `boot-archive` `.mstg.json` modules into `GhcClr.Boot.dll`.
- **Gate:** `LitmusCheck`, `AsyncCheck`, `StackCheck`, `WeakCheck`, and `207/207` boot modules green.

### Phase 3 — Native C FFI (`[SuppressGCTransition]`), Unified Driver (`clr-unknown-net10-ghc`), & Daemon (`~1.5 weeks`)
- Wire `NativeLibrary` + `delegate* unmanaged[Cdecl, SuppressGCTransition]` leaf downcalls, errno-preserving standard downcalls, `[UnmanagedCallersOnly]` C callbacks, and content-addressed native dylib caching.
- Wire `clr-unknown-net10-ghc` CLI (`-E`, `-c`, `-o`, `--mstg-out`, `-ddump-mstg`, `clr-sources`, `--daemon`).
- **Gate:** Full 35-cell warm & 39-cell cold benchmark suite green (`unsafe-downcall` `< 1.5×` native; zero Python on compile/run path).

### Phase 4 — NoFib-114, Upstream GHC Testsuite, Ecosystem (`cabal-install` / `pandoc`), & `NativeAOT` (`~1.5–2 weeks`)
- Qualify `clr-unknown-net10-ghc` across NoFib-114 (`114/118` byte-identical), upstream GHC `runtests.py`, and multi-hundred-module packages (`cabal-install`, `pandoc`).
- Add `NativeAOT` (`ilc`) link profile (`clr-unknown-net10-aot-ghc`) and benchmark Dynamic-PGO `CoreCLR` (`1×–2×` / `<1×` on vector/struct loops) vs `NativeAOT` (`<10 ms` cold start).
- *(Optional Phase 5, `+1–2 weeks`):* Export Windows-configured `Win32`/`WinIO` `boot-archive` for native `win-x64` / `win-arm64` `.exe` support.
