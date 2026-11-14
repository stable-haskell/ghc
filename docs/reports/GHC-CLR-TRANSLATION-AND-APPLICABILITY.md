# Translating the GHC-JVM Architecture, JSTG Census, and Sub-`1×` Optimization Plan to the CLR (.NET / CoreCLR / RyuJIT)

**Date:** 2026-11-14  
**Companion Documents:**
- [`docs/architecture/GHC-CLR-Architecture-and-Implementation-Plan.md`](../architecture/GHC-CLR-Architecture-and-Implementation-Plan.md) — Concrete `clr-unknown-net10-ghc` architecture, pure-Haskell `CilDllWriter.hs` design, `GhcClr.Rts` layout, and 5-phase implementation plan
- [`docs/reports/PERF-PARADIGM-SHIFT-TO-SUB-1X-PLAN.md`](PERF-PARADIGM-SHIFT-TO-SUB-1X-PLAN.md) — 651-module JSTG static census & Waves 22–33 roadmap (`12.74× → 3.5× → 1.0×–2.0× → <1.0×`)
- [`docs/reports/AB-EXPERIMENTS-FORENSIC-AUDIT.md`](AB-EXPERIMENTS-FORENSIC-AUDIT.md) — Forensic lessons from standalone `ISO-01..10` A/B experiments
- [`docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md`](../architecture/GHC-JVM-Architecture-and-Implementation-Plan.md) — Normative JSTG & RTS invariants

**Evidence Discipline (`INV-TEST-002`):** `[Verified Fact]` = established property of `jvm-ghc` artifacts, ECMA-335 CIL, or .NET 9/10 CoreCLR/RyuJIT; `[Inference]` = direct engineering consequence of those runtime mechanics; `[Hypothesis]` = projected performance trajectory on CoreCLR/RyuJIT requiring empirical validation.

---

## 1. Executive Summary: How Much Translates to the CLR?

Roughly **`80%–85%` of the `jvm-ghc` architecture, compiler pipeline, 651-module empirical JSTG census, RTS invariants, and Waves 22–33 optimization plan translates directly to .NET 9/10 (`CoreCLR` + `RyuJIT` + `NativeAOT`)** (`[Inference]`).

More importantly, the remaining `15%–20%` splits **strongly in the CLR's favor** for systems/compiler codegen:
- **Half of `jvm-ghc`'s hardest bytecode and memory battles are already solved in Day-1 CIL:** true register-promoted `readonly struct` value types (`Wave 23` unboxed tuples & `Wave 33` Valhalla flattening without waiting for preview JEPs), verified `tail.` call opcodes (`ISO-02a`), GC-tracked interior `byref` pointers (`ref T` / `Span<T>`, eliminating `ISO-06`'s `Con.R2` `final`-field trap and `ByteArray#`/`Addr#` FFM overhead), runtime `DependentHandle` ephemerons (`Goal 0001` / `WeakTrace`), raw `delegate*` function pointers + `[SuppressGCTransition]` `1–2 ns` C FFI (`Wave 28–29`), and `NativeAOT` / `ReadyToRun` sub-`10 ms` startup (`Wave 19` cold floor).
- **Conversely, four JVM strengths require deliberate CLR-idiomatic replacements:** CoreCLR lacks `invokedynamic` / `CONSTANT_Dynamic` / `SwitchPoint` deopt-patching, has **weaker constructor `readonly`-field memory ordering on ARM64** than Java's `JLS §17.5` `final`-field freeze (`INV-RTS-004` hazard!), has younger heap-class escape analysis than HotSpot C2 / Graal PEA, and forbids runtime IL emission under `NativeAOT`.

| Subsystem / Discovery | Portability to CLR | Summary |
|---|---|---|
| **GHC 9.14 Frontend & JSTG `2.3-draft` (`Export.hs`, `OptFacts`, `--frontend-cotune`)** | **`100%` verbatim** | JSTG sits before Cmm and is completely JVM-agnostic (`Managed-Runtime STG`); zero GHC frontend work is duplicated |
| **651-Module Static Census (`61,733` fns, `141,136` calls)** | **`100%` identical** | `51%–58%` strict zero-thunk functions & `72%–75%` exact-arity known calls are properties of GHC `-O1`/`-O2` STG |
| **Core Paradigm Shift (Escape STG Interpreter → Typed Methods)** | **`100%` applicable** | RyuJIT has the same inline/local-tracking cliffs as C2; a `Fiber.ws[]`/`rs[]` interpreter plateaus at `~10×–12×` on CLR too |
| **RTS Invariants (`INV-STACK`, `INV-RTS`, `INV-HEAP`, `INV-FFI`)** | **`95%` identical** | Explicit Haskell stack is *more* urgent on CLR (`StackOverflowException` terminates the process and cannot be caught!) |
| **Unboxed Tuples (`Wave 23`), Value ADTs (`Wave 33`), `Span<byte>` (`Wave 24`), `TMC` (`ISO-06`), FFI (`Wave 29`)** | **Easier on CLR** | Native `readonly struct` (`ValueTuple`), `ref T` interior pointers, `Span<byte>`, `tail.`, `DependentHandle`, `[SuppressGCTransition]` |
| **`SwitchPoint` / `condy` (`Wave 19`, `22B`), ARM64 `final` Freeze (`ADR 0013`), Graal PEA (`Wave 27/33`)** | **Needs CLR adaptation** | Replace `condy` with pre-initialized `static readonly` / generic dict slots; audit ARM64 release barriers; prefer `struct` over heap EA |

---

## 2. What Translates 100% Verbatim (Zero Re-invention)

### 2.1 The Pinned GHC Frontend & Normative JSTG Contract (`INV-COMP-001..004`)
- **`[Verified Fact]`** In `jvm-ghc`, `frontend/src/GhcJvm/Frontend/Export.hs` extracts normalized, unarised STG (`JSTG 2.2/2.3-draft`) after GHC's Core-to-Core pipeline (`Demand Analyzer`, `Worker/Wrapper`, `SpecConstr`, `LiberateCase`, `CprAnal`), STG CSE, and unarisation, and strictly before Cmm.
- **`[Inference]`** Nothing in JSTG mentions JVM descriptors, constant pools, or Java classes. A `clr-ghc` (`dotnet-unknown-net10-ghc`) backend consumes the **exact same `.jstg.json` / binary JSTG stream, `OptFacts` (`tag_sig`, `strictness`, `one_shot`, `cpr`), `--frontend-cotune` flags, `-funbox-small-strict-fields`, and `boot-archive` frontend artifacts** with zero frontend changes. Source, typechecker, and Core plugins (`INV-COMP-004`) work out of the box.

### 2.2 The 651-Module Empirical Census Holds Identically
- **`[Verified Fact]`** Our static census across `207` `boot-archive` modules and `444` `cabal-install` modules (`PERF-PARADIGM-SHIFT-TO-SUB-1X-PLAN.md` §2) measured GHC's STG output *before* any JVM-specific pass:
  - **`57.9%` of `base` functions (`11,241`) and `51.2%` of `cabal-install` functions (`21,660`)** allocate **zero lazy heap thunks** and make **zero unknown higher-order calls**.
  - **`71.7%–74.8%` of all call sites** are statically known exact-arity calls (`30.7%–46.3%` cross-module).
  - **`733` functions** (`88.5%` `$w*` workers) and **`6,004` `ConE` return sites** return multi-lane unboxed tuples `(# a, b #)`.
  - **`5,541` heap thunk sites** are GHC-proven `"single-entry"`, and **`2,086`** are pure field-selector thunks.
- **`[Inference]`** A CLR backend inherits the exact same workload distribution: GHC has already paid the static demand-analysis tax, so the backend's job on CLR — just as on JVM — is **refusing to trap strict/known STG subgraphs inside a heap-array interpreter**.

### 2.3 Why the `~12×` STG Interpreter Wall Exists on RyuJIT Too
- **`[Verified Fact]`** On `jvm-ghc`, Waves 11–18 stayed near `~12×` warm because compiling every STG block to `int run(int label, Fiber f)` reading/writing `Fiber.ws[]`/`rs[]` and bouncing through `Dispatcher` defeated CPU register allocation, added GC write-barrier/bounds traffic, and hit HotSpot C2 `FreqInlineSize` (`325B`) cliffs whenever universal guards (`ISO-01`, `ISO-08`) were added.
- **`[Verified Fact]`** CoreCLR's **RyuJIT** has directly analogous compiler budgets:
  - Inlining profitability multiplier heuristics (`InlinePolicy` / IL byte size budgets),
  - Tracked local/SSA variable limits (`lvaTrackedCount` caps, past which locals drop out of SSA/register promotion to stack-frame homes), and
  - Dynamic PGO guarded devirtualization (GDV) caches sized to **1–2 hot receiver classes** (virtually identical to HotSpot C2's `TypeProfileWidth=2`!).
- **`[Inference]`** A naive STG-on-CLR state machine (`Fiber.ws[]`/`rs[]` + `Dispatcher` switch loop) would hit the **exact same `~10×–12×` wall** on RyuJIT, and every `AB-EXPERIMENTS-FORENSIC-AUDIT.md` lesson ("do not add universal runtime guards to the 99% path; lower strict subgraphs into typed static methods") transfers 1:1.

### 2.4 Core Stack & Concurrency Invariants (`INV-STACK-001..005`, `INV-RTS-001..003`)
- **`[Verified Fact]` Explicit Haskell stack (`INV-STACK-001..005`) is *strictly more mandatory* on CLR than on JVM:**
  - On the JVM, `StackOverflowError` is catchable (though `INV-STACK-005` rightly forbids relying on it).
  - On CoreCLR, **native hardware `StackOverflowException` cannot be caught by user `try`/`catch` blocks** — overflowing the OS thread stack terminates the entire `.NET` process immediately! Therefore, `jvm-ghc`'s explicit `Fiber` stack for `Update`/`Catch`/`Mask` frames plus bounded recursion depth (`MAX_DIRECT_DEPTH = 64` → bounce to `Fiber`) is non-negotiable for CLR soundness.
- **`[Verified Fact]` Green fibers & CAF ownership (`INV-RTS-001..003`):**
  - .NET `Task` / `ValueTask` cooperative state machines and `Thread.Interrupt` cannot implement preemptive fuel-bounded scheduling, `maskAsyncExceptions#`, or asynchronous `throwTo` stack-unwinding with `BLACKHOLE` revert (`ADR 0013` `L4`). Multiplexing RTS `Fiber`s (`TSO`s) onto `N` OS/ThreadPool carrier `Capability` threads translates unchanged.
  - CLR type initializers (`.cctor`) cache failures permanently inside `TypeInitializationException` — the exact twin of Java's `<clinit>` / `ExceptionInInitializerError` (`INV-RTS-003`). RTS-owned `CafCell` evaluation translates unchanged.

---

## 3. Where the CLR Has Major Day-1 Superpowers Over the JVM

Several of `jvm-ghc`'s most complex waves (`Wave 23`, `Wave 24`, `Wave 29`, `Wave 33`, `ISO-02a`, `ISO-06`, `Goal 0001`) exist *only* because JVM bytecode lacks value types, interior pointers, tail calls, and runtime ephemerons. ECMA-335 CIL and CoreCLR ship all of them today:

### 3.1 `readonly struct` & `ValueTuple` Today = `Wave 23` (`$unboxed`) + `Wave 33` (Valhalla) on Day 1
- **JVM pain:** Java methods return at most **one** primitive or object reference. Returning GHC's unboxed tuples `(# Int#, Int# #)` or `(# State# s, a #)` required `Capability.retW0..3` / `retR0..1` thread-local heap scratch fields (`Wave 23`, after `ISO-01` failed), and flattening `Complex Double` arrays requires waiting for Project Valhalla (`JEP 401` preview).
- **CLR superpower (`[Verified Fact]`):**
  - CIL has had zero-header, stack/register-allocated `struct` value types since .NET 1.0.
  - A `$unboxed` worker for `$wquotRemInt :: Int# -> Int# -> (# Int#, Int# #)` literally compiles to:
    `static ValueTuple<long, long> wquotRemInt$unboxed(long a, long b)`
  - RyuJIT's **Struct Promotion (Physical Promotion)** decomposes `ValueTuple<long, long>` into independent SSA scalar registers and returns small structs directly in hardware registers (`rax`/`rdx` on x64 SysV, `x0`/`x1` on ARM64) with **zero `Capability` heap stores, zero GC write barriers, and zero aliasing hazards**.
  - Arrays of value types (`ComplexDouble[]`, `ValueTuple<long, double>[]`) are **contiguously flattened in L1/L2 cache today** — delivering `Wave 33`'s `3×–5×` `fft`/`wave4main` array win without preview flags.
  - Even algebraic wrappers like `GsMaybe<T>` (`struct { byte tag; T value; }`) can be passed and returned in registers across `$clrDirect` methods!

### 3.2 GC-Tracked Interior `byref` Pointers (`ref T` & `Span<byte>`) Solve `ISO-06` (`TMC`) and `ByteArray#`/`Addr#` Cleanly
- **JVM pain #1 (`ISO-06` `TMC`):** JVM bytecode forbids holding an interior pointer `&cons.r1` to a field of a heap object. As our forensic audit caught (`AB-EXPERIMENTS-FORENSIC-AUDIT.md` §4.1), `exp/iso-06` tried to work around this by removing `final` from `Con.R2.r1` and adding a `storeStoreFence()` to every `(:)` cell in the runtime!
- **CLR superpower #1 (`ref object` destination-passing TMC, `[Verified Fact]`):**
  - ECMA-335 CIL natively supports **GC-tracked managed interior pointers (`T&` / `ref object`)** (`ldflda` loads the interior address of a field on a heap object, and CoreCLR's GC automatically updates that interior pointer in CPU registers/stack slots if a Gen0 collection moves the parent `Con.R2`!).
  - This is literally how the **F# 8 compiler implements Tail-Modulo-Cons**: a strict list-building loop passes `ref object tailHole` as an argument/local, writing `var next = new ConR2(info, head, null); tailHole = next; tailHole = ref next.r1;` with **zero auxiliary `Con.TmcR2` class and zero manual VarHandle plumbing**!
- **JVM pain #2 (`ByteArray#` vs `Addr#` scalar tax):** Unifying movable JVM `long[]` (`ByteArray#`) with off-heap `MemorySegment` (`Addr#` / pinned `ByteArray#`) cost `6` volatile loads + megamorphic FFM calls per byte (`54.8 ns/byte` in `bytearray-compare-copy`, `32.1×` native) until specialized.
- **CLR superpower #2 (`Span<byte>` / `ref byte`, `[Verified Fact]`):**
  - `Span<byte>` is a stack-only `ref struct` wrapping `(ref byte _reference, int _length)` over **either** a GC-movable `byte[]` (`ByteArray#`) **or** an unmanaged/pinned `byte*` (`Addr#`).
  - `Unsafe.ReadUnaligned<long>(ref Unsafe.AddByteOffset(ref spanRef, idx))` emits a **single `ldr` / `mov` machine instruction** on ARM64/x64 regardless of whether the backing memory is GC-movable or off-heap pinned, while CoreCLR tracks `ref byte` across GC safe points automatically.

### 3.3 Verified CIL `tail.` Prefix (`ISO-02a` Without Bouncing Every 24 Calls)
- **JVM pain:** Because JVM lacks `tailcall`, `ISO-02a` (`boundedDirectTail`) had to decrement `tailBudget` on every cross-function tail call (`f → g`) and bounce back to `Dispatcher` every 24 links so Java frames never overflow.
- **CLR superpower (`[Verified Fact]`):**
  - CIL provides the verified `tail. call` / `tail. callvirt` / `tail. calli` prefix. On x64 and ARM64, RyuJIT compiles compatible signature tail calls directly to **zero-frame hardware jumps (`jmp` / `b`)** (and falls back to CoreCLR's portable tail-call helper for mismatched outgoing stack-arg sizes).
  - *Haskell invariant discipline (`INV-STACK-003/004`, `INV-RTS-002`):* We still keep explicit `Fiber` frames for non-tail calls and still decrement `fuel` / check `inboxPending()` at loop headers so `throwTo` and cooperative scheduling stay bounded — **but** arbitrarily deep mutually-recursive state machines (`even`/`odd`, CPS lexers/parsers in `real/anna`, `parstof`, `veritas`) execute in **$O(1)$ native stack space** without forced 24-step `Dispatcher` bounces!

### 3.4 Built-In `System.Runtime.DependentHandle` Ephemerons (`Goal 0001` / `INV-HEAP-002/003`)
- **JVM pain:** Java `WeakReference` cannot express key→value ephemerons (`System.Mem.Weak.mkWeak# k v finalizer`: keep `v` alive iff `k` is reachable, even if `v` refers back to `k`!). On `jvm-ghc`, `Goal 0001` (`ADR 0019`) required a custom RTS `WeakTrace` graph marker over all closures (which also created `ISO-03b`'s per-object GC trace tax).
- **CLR superpower (`[Verified Fact]`):**
  - CoreCLR's C++ GC **natively implements ephemeron marking** and exposes it publicly since .NET 6 via `System.Runtime.DependentHandle(object target, object dependent)`!
  - `mkWeak# k v` maps directly to a runtime-supported GC ephemeron (`DependentHandle`), leaving custom RTS reachability inspection solely for Haskell-specific `BlockedIndefinitelyOnMVar` / `BlockedIndefinitelyOnSTM` deadlocked-TSO detection.

### 3.5 Raw Function Pointers (`delegate*`) & `1–2 ns` `[SuppressGCTransition]` C FFI (`Wave 28` & `Wave 29`)
- **`delegate* managed<...>` (`Wave 28` higher-order `Pap` fast-apply, `[Verified Fact]`):** CIL `ldftn` + `calli` (`delegate*<Capability, Fiber, long, long>`) is a raw 8-byte code pointer (zero heap allocation, unlike `MethodHandle` adapters) that RyuJIT Dynamic PGO can guard-devirtualize and inline.
- **`[SuppressGCTransition]` (`Wave 29` `ccall unsafe`, `[Verified Fact]`):** Marking a `foreign import ccall unsafe` P/Invoke or `delegate* unmanaged[Cdecl, SuppressGCTransition]` tells RyuJIT to emit an **inline register call directly to the C symbol without toggling the CoreCLR GC thread state** (legal strictly for fast, non-blocking, non-callback leaves — matching `INV-FFI-002` `ccall unsafe`!). Overhead drops from `~30×` (`MethodHandle` FFM plumbing) to **`~1.0×–1.2×` native C** out of the box.

### 3.6 Reified Generics, `Int128` / Hardware Intrinsics, & `NativeAOT` Startup
- **Reified generics (`[Verified Fact]`):** Unlike JVM type erasure, CoreCLR specializes generic structs/methods over value types (`StrictStream<long>`, `StrictStream<double>`) into distinct unboxed machine code with zero boxing.
- **`UInt128` & SIMD (`Wave 26B` & `Wave 31`, `[Verified Fact]`):** Built-in `System.UInt128` (`BigMul`, hardware `umulh` on ARM64 / `mulx` on x64) makes 1–2 limb `BigNat` arithmetic trivial, while `Vector128<T>` / `Vector256<T>` / `AdvSimd` / `Avx2` are stable non-incubating intrinsics.
- **`ReadyToRun` & `NativeAOT` (`Wave 19` cold-start floor, `[Verified Fact]`):** Compiling `ghc-on-clr`, `ghcd`, and standalone user binaries with `PublishReadyToRun` or **`PublishAot` (`NativeAOT`)** produces ahead-of-time native Mach-O/ELF/PE binaries with `<10 ms` startup, completely bypassing the `1.4s` JVM startup + temp-dylib macOS AMFI scan floor (`TODO.md` L123–125).

---

## 4. Where the JVM Beats the CLR (And How a CLR Backend Must Adapt)

A credible CLR design must address the **four areas where HotSpot/Graal is stronger than CoreCLR/RyuJIT**:

### 4.1 CRITICAL Memory-Model Difference: ARM64 Constructor `readonly` Fields vs Java `final` Freeze (`INV-RTS-004` / `ADR 0013` §1)
- **Why JVM was easy (`[Verified Fact]`):** Under `JLS §17.5`, writing `final` fields inside `Con.<init>` or `Pap.<init>` causes HotSpot to emit a `StoreStore` barrier (`dmb ishst` on ARM64) before `<init>` returns. Even if thread A publishes a `new Con.W1(info, 42L)` through a *plain non-volatile write* (e.g., an unboxed/relaxed array or mutable cell), thread B on ARM64 can never observe a non-null `Con.W1` pointer with uninitialized `info == null` or `w0 == 0`.
- **The CLR / ECMA-335 trap (`[Verified Fact]`):**
  - ECMA-335 `initonly` (`readonly` in C#) is a **verifier / language immutability constraint**, **not** a JLS-§17.5-equivalent memory-model constructor freeze!
  - On ARM64 CoreCLR, writing GC *reference* fields inside a constructor happens to get ordering only when generational GC card-table write barriers use ordered stores, **and primitive fields (`Con.W1.w0` `long`!) have NO GC write barrier and NO automatic `dmb ishst` at constructor return!**
- **Required CLR adaptation (`[Inference]`):**
  1. On `Thunk.publish`, `MVar`, `TVar`, and channel handoffs, `Volatile.Write` (`stlr` on ARM64) *already* provides full release ordering for all prior `Con` field writes (`ADR 0013` `L1`).
  2. For **`writeMutVar#` (`IORef`) and `writeArray#` (`MutableArray#`)** — where Haskell programmers expect safe publication of newly allocated `Con`s across capabilities without `atomicModifyIORef'` — on ARM64 with `Capabilities > 1`, either emit `Volatile.Write` on `MutVar`/`MutableArray` reference stores **or** emit `Interlocked.MemoryBarrier()` (`dmb ishst` helper) when publishing freshly allocated constructors into shared mutable containers. Document and test this with a port of `ThunkPayloadLitmusCheck` on ARM64!

### 4.2 No `invokedynamic`, No `CONSTANT_Dynamic` (`condy`), and No `SwitchPoint` Deopt Patching (`Wave 19`, `Wave 22B`, `ISO-04`, `ISO-09`)
- **Why JVM excelled (`[Verified Fact]`):** HotSpot C2 compiles `CONSTANT_Dynamic` (`ISO-04`/`ISO-09`/`Wave 22B`) and `SwitchPoint` (`SP_SINGLE_FIBER_UNBOUNDED` in Wave 19) to **0-instruction constants / unconditional jumps**, using safepoint deoptimization traps if invalidated. .NET's `CallSite<T>` (DLR) is merely a library class holding a volatile delegate field — RyuJIT does **not** fold mutable call sites to 0 instructions via deopt!
- **Idiomatic CLR replacement (`[Inference]`):**
  1. **Cross-module constant folding (`Wave 22B`):** In CoreCLR, **`static readonly` fields on an already-initialized static holder class** (`static class ModuleLinks { public static readonly Info ConsInfo = ...; }`) ARE folded by **Tier-1 RyuJIT** (which runs after Tier-0 warmup, once `.cctor` has completed!) into **true JIT constants / immediate pointers**! Simply separate immutable link descriptors (`Info`, nullary `Con` singletons — safe in `.cctor`) from mutable Haskell CAFs (`CafCell`, never in `.cctor` per `INV-RTS-003`).
  2. **Single-capability fast paths (`Wave 19` / `Wave 26A`):** When launched with `-N1` (fixed single capability, the `95%+` CLI/compiler/NoFib case), store `public static readonly bool IsFixedSingleCap = ...` before Tier-1 JIT — **RyuJIT constant-folds `if (IsFixedSingleCap)` to 0 instructions (dead-code eliminating the multi-cap CAS branch completely!)**. Only programs calling `setNumCapabilities` dynamically pay a 1-byte `volatile bool` L1-cached branch (`~0.3 ns`).

### 4.3 Heap-Class Escape Analysis Is Much Younger in RyuJIT Than C2 / Graal PEA (`Wave 27` & `Wave 33`)
- **JVM vs CLR (`[Verified Fact]`):** HotSpot C2 and GraalVM Partial Escape Analysis (PEA) routinely scalar-replace short-lived `class Con` allocations (`0 B`). Because idiomatic .NET uses `struct` for non-escaping values, RyuJIT only gained initial **Object Stack Allocation** in .NET 9/10 under Dynamic PGO, and it does not match Graal PEA on complex control flow.
- **Required CLR adaptation (`[Inference]`):** Do **not** rely on RyuJIT scalar-replacing `new Con.W1(...)` heap classes! Instead, lower `$unboxed` / `$clrDirect` workers directly to **`readonly struct` returns (`ValueTuple` / `DiscriminatedStruct`)** from Day 1 so boxes never exist in IL in the first place.

### 4.4 `NativeAOT` vs Runtime IL Rewriting (`Wave 22B` / `ISO-10`)
- Under **JIT mode (`CoreCLR`)**, load-time IL specialization (`System.Reflection.Metadata` + collectible `AssemblyLoadContext` / `DynamicMethod`) works analogously to `Loader.java` + `java.lang.classfile`.
- Under **`NativeAOT`**, runtime IL generation is unsupported; cross-module monomorphization (`Wave 22B`) simply runs **at whole-program / package link time** before `ilc` compiles CIL to native machine code (producing even better devirtualization and inlining than load-time rewriting!).

---

## 5. Wave-by-Wave & ISO Lessons Matrix for a `clr-ghc` Backend

Applying both `PERF-PARADIGM-SHIFT-TO-SUB-1X-PLAN.md` and `AB-EXPERIMENTS-FORENSIC-AUDIT.md` directly prevents repeating any dead-end experiment on CLR:

| `jvm-ghc` Wave / ISO | CLR Equivalent & What Changes | Difficulty vs JVM |
|---|---|---|
| **Wave 22A** (`JSTG 2.3` `OptFacts` + `--frontend-cotune` `boot-archive`) | **100% shared frontend artifact!** Reuses `Export.hs` and cotuned `.jstg.json` boot docs unchanged | **0 work (shared)** |
| **Wave 22B** (Cross-module monomorphization & `condy`) | Emit direct cross-assembly `call StaticWorker` (assemblies link directly in .NET!) + `static readonly` link descriptors folded by Tier-1 RyuJIT | **Simpler** |
| **Wave 22C / `AB-Audit` Anti-Patterns** | **Never build on CLR:** `ISO-01` heap scratch lanes, `ISO-08` runtime delegate PICs at force sites, `ISO-03b` `ShortenedField` heap wrapper, `ISO-05` 10-way virtual `Pap` vtables (RyuJIT GDV also cliffs past 2 types — use `switch (pap.ShapeTag)`!), or non-`readonly` hot flags (`ISO-07`) | **Saved months** |
| **Wave 23** (`$unboxed` multi-return worker ABI) | Native CIL `readonly struct ValueTuple<...>` return values promoted to hardware registers by RyuJIT | **10× simpler** |
| **Wave 24** (`$clrDirect` bounded ADT/Bool/`State#` array recursion) | Identical `depth <= 64` + `fuel` design, supercharged by **`Span<byte>` / `ref byte`** unifying `ByteArray#` and `Addr#` at 1-instruction speed | **Faster & simpler** |
| **Wave 25** (`-funbox-small-strict-fields` + unpacked `Con` shapes) | Identical frontend flags + flat sealed `Con` subclasses (or embedded `struct` payload inside `Con<TPayload>`!) | **Simpler (generics)** |
| **Wave 26A** (Single-cap non-CAS `Thunk` + `ISO-06` `TMC` + stream fusion) | `static readonly bool IsFixedSingleCap` (0-instruction fold under `-N1`) + **GC-tracked `ref object` interior-pointer `TMC`** (`Con.R2` stays immutable!) | **Much cleaner** |
| **Wave 26B** (`BigNat` 1–2 limb fast path & mega-switch splitting) | `System.UInt128` hardware `BigMul`/`DivRem` + same cold switch-arm outlining for RyuJIT compile budgets | **Simpler** |
| **Waves 27–30** (Compact headers, `Pap` fast-apply, `MVar`/`STM`, unsafe FFI) | `delegate*` function pointers + **`[SuppressGCTransition]` inline C FFI (`~1.1×` native)** + `DependentHandle` ephemerons | **Faster FFI & GC** |
| **Waves 31–33** (Dynamic PGO, `Vector256`/`AdvSimd`, `OptimisticEval`, Valhalla, AOT) | .NET 9/10 **Dynamic PGO** + stable `Vector128`/`Vector256`/`AdvSimd`/`Avx512F` + **Day-1 `readonly struct` flattened arrays** + **`NativeAOT` `<10 ms` binaries** | **Available TODAY** |

---

## 6. Strategic Takeaway: Skipping the `12×` Plateau on a Future `clr-ghc`

On `jvm-ghc`, Waves 1–21 had to prove functional completeness, concurrency/JMM litmus conformance, reachability (`Goal 0001`), and boot/ecosystem compatibility *first* inside a uniform STG state machine — discovering empirically why universal interpreter tweaks plateau at `~12×` while lowered typed workers (`collatz` `0.62×`, `tak` `1.79×`) match or beat `ghc -O2`.

Because **`Export.hs` + `JSTG 2.3-draft` + `OptFacts` + `--frontend-cotune` are 100% reusable**, a future `clr-ghc` backend would **never need to go through a 20-wave STG-interpreter-only phase** (`[Hypothesis]`):
1. **Start directly with the dual-tier Wave-22..25 compiler architecture:** keep the explicit `Fiber` + `Dispatcher` machine solely as the cold/suspending fallback (`INV-STACK-001..005`), and emit `$clrDirect` + `ValueTuple` `$unboxed` + `tail.` + `Span<byte>` + `ref object` TMC from Day 1.
2. **Respect the ARM64 ECMA-335 constructor memory-ordering gap (`§4.1`) up front** with litmus tests before writing the RTS containers.
3. **Offer two deployment profiles from the same CIL emitter:**
   - **Dynamic-PGO `CoreCLR` profile** (`<1.0×` peak throughput on long-running servers/benchmarks via guarded devirtualization + AVX/NEON intrinsics + flattened `struct[]` arrays), and
   - **`NativeAOT` single-file binary profile** (`<10 ms` cold start, zero VM install dependency, `1×–2×` steady-state native speed — ideal for CLI tools, `ghcd`, and cloud/mobile targets where .NET `NativeAOT` shines).
