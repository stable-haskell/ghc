<!-- SPDX-License-Identifier: Apache-2.0 -->
# `MSTG` (Managed STG): Naming, Semantic Charter, and Migration Rationale

- **Status:** accepted naming & IR architecture rationale (scheduled for Phase 0 pure-Haskell middle-end extraction, strictly after `jvm-ghc` Waves 22–26 settle)
- **Date:** 2026-11-14
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Related documents:**
  - [`../adr/0001-post-unarise-jstg-seam.md`](../adr/0001-post-unarise-jstg-seam.md) — original post-`unarise`, pre-`Cmm` frontend seam (`INV-COMP-001`, `INV-COMP-002`)
  - [`JSTG-V1-DESIGN.md`](JSTG-V1-DESIGN.md) — initial schema & value-representation model
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — configure-time `<target>-ghc` compiler driver & pipeline model
  - [`GHC-CLR-Architecture-and-Implementation-Plan.md`](GHC-CLR-Architecture-and-Implementation-Plan.md) — shared middle-end & `clr-unknown-net10-ghc` backend plan

---

## 1. Why Rename `JSTG`?

`[Verified Fact]` When [`ADR 0001`](../adr/0001-post-unarise-jstg-seam.md) introduced `JSTG` (*JVM-targeted Normalized STG*), `jvm-unknown-java25-ghc` was the only planned backend. Inspection of the `jstg-2.3` representation confirms that **zero constructs in the IR are JVM-specific**:

- **Representation kinds (`Rep`):** opaque GC-traced heap reference (`Ref`), explicit scalar width lanes (`Word64`, `Int64`, `Float32`, `Float64`), zero-width state tokens (`Void`), and logical owner+offset addresses (`Addr`).
- **Compiler seam (`INV-COMP-001/002`):** post-`unarise`, pre-`Cmm` functional control flow (`Let`, `Case`, `App`, `Con`, `PrimOp`, `Lit`, `ForeignCall`) enriched with GHC-independent optimization facts (`tag_sig`, `strictness`, `one_shot`, `cpr`).

With [`clr-unknown-net10-ghc`](GHC-CLR-Architecture-and-Implementation-Plan.md) (`.NET 10` `CoreCLR` / `RyuJIT` / `NativeAOT`) sharing 100% of the GHC frontend and pure-Haskell optimization middle-end — and future managed targets such as `WasmGC` able to consume the exact same seam — keeping the `J` (*JVM*) prefix inside a shared multi-target GHC pipeline (`clr-unknown-net10-ghc -ddump-jstg`) would be an architectural misnomer.

---

## 2. Candidate Comparison: Why `MSTG` (*Managed STG*) Wins

| Candidate | Expansion | Verdict & Tradeoffs |
|---|---|---|
| **`MSTG`** | **Managed STG** | **Selected (`[Decision]`).** Captures the exact architectural fork in GHC after `unarise`: **`GHC.StgToCmm`** lowers STG to *unmanaged* linear memory (raw tagged `StgClosure*` pointers, explicit `Sp`/`Hp` bump nursery, C RTS GC), whereas **`GHC.StgToMstg`** lowers STG to *managed* runtimes (opaque GC-traced `Rep` references, typed scalar registers, host GC/allocator). Remains 100% accurate for **JVM**, **CoreCLR**, **`.NET NativeAOT`** (ahead-of-time native machine code with a managed GC and *no* VM at runtime), and **WasmGC**. Crisp 4-letter flags (`-ddump-mstg`, `--mstg-out`, `.mstg`). |
| `VMSTG` | Virtual Machine STG | **Rejected.** Five-letter prefix (`-ddump-vmstg`), expands redundantly (*"Virtual Machine Spineless Tagless G-Machine"*), and becomes inaccurate for **`.NET NativeAOT`** (`clr-unknown-net10-aot-ghc`), where there is no bytecode VM at runtime — only a managed GC runtime. |
| `NSTG` | Normalized STG | **Rejected.** Clean 4-letter prefix, **but too narrow in semantic charter**: *"Normalized STG"* implies the IR may only clean up and serialize raw GHC STG, philosophically prohibiting mid-level managed-runtime IR transformations and node types (detailed in §3 below). |
| `CSTG` / `USTG` | Common / Unarised STG | **Rejected.** Collides directly with GHC's internal `CgStg` (*CodeGen STG*) and `Unarise` pass names (`USTG` also reads as *Unmanaged STG*, the exact opposite of this backend family). |

---

## 3. The Core Architectural Insight: Why *Managed STG* (`MSTG`) Unlocks IR Capabilities That *Normalized STG* (`NSTG`) Would Forbid

Choosing **`MSTG` (*Managed STG*)** over **`NSTG` (*Normalized STG*)** is not merely cosmetic — it defines the **semantic charter** of the IR:

- Under an **`NSTG` (*Normalized STG*)** charter, the IR is contractually just *"a canonical, versioned serialization of GHC's post-unarise STG."* Any departure from pure STG's uniform execution model (tail calls only, heap-allocated continuations, raw C-oriented primops) looks like an abstraction violation, forcing every target emitter (`ClassFileWriter.hs`, `CilDllWriter.hs`, future `WasmGcWriter.hs`) to re-discover and duplicate complex optimization passes independently.
- Under an **`MSTG` (*Managed STG*)** charter, the IR is explicitly **a target-neutral Managed-Runtime Functional IR** sitting between GHC's `unarise` and target bytecode emitters:

```text
GHC STG (post-unarise)
  ──► GHC.StgToMstg     ──► MSTG  (single closed IR `MstgModule`; canonical `-O0` subset at entry; INV-COMP-001/002)
  ──► GHC.Mstg.Opt      ──► MSTG  (`Mstg2Mstg`: composable `opt :: MstgModule -> MstgModule` `[MstgToDo]` passes + `installMstgToDos` plugins + `-dmstg-lint`)
                              ├──► ClassFileWriter.hs  (jvm-unknown-java25-ghc  → .class / .jar)
                              ├──► CilDllWriter.hs     (clr-unknown-net10-ghc   → .dll / NativeAOT)
                              ├──► MstgToLlvmBitcode   (Phase B native LLVM     → .bc)
                              └──► [future] WasmGcWriter.hs
```

Crucially, **`MSTG` is one unified, closed algebraic IR (`MstgModule`) — not two divergent `MSTG-Core` vs `MSTG-Opt` schemas** — equipped with composable **`Mstg2Mstg` (`opt :: MstgOptEnv -> MstgModule -> MstgModule`)** endomorphisms, directly mirroring GHC's `Core2Core`, `Stg2Stg`, and `Cmm2Cmm` (and LLVM's `opt :: .bc -> .bc`):
- **Any pass count (`0`, `1`, or `N`) is valid input to codegen:** `GHC.StgToMstg` emits the unoptimized subset of `MstgModule` (directly consumable by backends at `-O0`), and each `MstgToDo` pass (`lambda-lift`, `peephole-licm`, `virtual-con`, `stream-fuse`, `array-loop-rewrite`, `tmc`, `single-entry`, `selector-shorten`, `worker-tier`, `simd-tile`, `charge-coalesce`, `cse`) transforms `MstgModule -> MstgModule` under pre/post `-dmstg-lint` (`GHC.Mstg.Verify`).
- **Why `MSTG -> MSTG` catches rewrites that `Core -> Core` and `Codegen` both miss:**
  - In **`Core`**, high-level combinators (`foldl'`, `(++)`, `^`, `show`) are either still wrapped in coercions/types/boxed tuples or get shredded by late `Worker/Wrapper` + `CorePrep` *after* `RULE` firing has finished.
  - In **target bytecode emitters (`Codegen`)**, recognizing patterns inside a 20k-LOC stack-machine emitter prevents **pass-to-pass enabling cascades** and duplicates every rewrite across JVM, CLR, and LLVM.
  - In **`MSTG -> MSTG`**, coercions and nested unboxed tuples are already gone (`unarise` has flattened lanes to `Rep`), so algebraic rewrites compose cleanly in sequence:
    1. `mstgLambdaLift` lifts captured `(ba, len)` free vars on `checksumBA` / `fillBytes` → `mstgArrayLoopRewrite` now sees a closed counted `State#` byte loop and rewrites it into a hoisted `ManagedSlice` + SWAR/`BulkFill` `SimdCountedLoop`!
    2. `mstgVirtualCon` eliminates a local `Maybe`/`(,)` wrapper across a join → exposing a bare tail `Con (:)` constructor that `mstgTmc` immediately rewrites into a `TmcLoop`!
    3. `mstgStreamFuse` fuses `$wfoldl'` over `take`/`iterate`/`integerToString` into a `PureRecCall` register loop → `mstgPeephole` + `mstgLICM` rewrites `integerPow 2 k → BigNatPow2 k` and hoists loop-invariant `modulus = 2^4096 - 159` → `mstgChargeCoalesce` sees `0` heap bytes inside the loop and drops allocation checks completely!
- **In-memory plugin hooks & external pipe transformers:** Both GHC plugins (`installMstgToDos :: [CommandLineOption] -> [MstgToDo] -> IO [MstgToDo]`) and standalone Unix-pipe filters (`ghc --emit-mstg - M.hs | my-mstg-opt | ghc -x mstg -c -`) can catch and rewrite sub-optimal `MSTG` idioms into canonical optimal `MSTG` forms without touching backend emitters.

Specifically, **`MSTG` legitimately admits five classes of mid-level managed-IR constructs** that pure/normalized STG (`NSTG`) has no way to express:

### 3.1 Structured Managed Call/Return & Multi-Result Unboxed Worker Tiers
- **Why `NSTG` forbids it:** Pure STG is a *spineless* tail-call machine: functions never "return" directly to a caller expression; every non-tail computation allocates a `case` continuation frame on the explicit STG stack and enters the scrutinee.
- **What `MSTG` enables:** `GHC.Mstg.Optimize` lowers eligible `51%–58%` of GHC functions directly into **structured managed worker nodes** in the IR:
  - **`ManagedDirectCall` & `PureRecCall`:** Direct typed-register calls with explicit recursion-depth (`maxDepth = 64`) and fuel-quantum (`--fuel <= 0`) bounce edges back to the explicit `Fiber` stack (`INV-STACK-001..005` preserved in the IR semantics itself).
  - **Lambda-lifted loop closures (`free <= 4`):** Rewrites local tail/direct loop closures with read-only free variables into explicit scalar/ref worker parameters in `MSTG-Opt`.
  - **`UnboxedReturn` (`$unboxed` sibling worker tier):** Represents multi-result unboxed-tuple returns (`(# a, b #)` and unpacked CPR constructors across `6,004` sites in `base` + `cabal`) as first-class multi-lane returns — lowered by `CilDllWriter.hs` to zero-allocation `readonly struct ValueTuple<...>` hardware register returns on CLR, by `ClassFileWriter.hs` to `$unboxed` `Capability`-lane / Valhalla `value class` returns on JVM, and to native multi-value returns on WasmGC.

### 3.2 Managed Heap Lifecycle, Region Virtualization, & Tail-Modulo-Cons (`TMC`) Nodes
- **Why `NSTG` forbids it:** Pure STG has only uniform `let` heap allocation and `case` scrutiny; it has no concept of host-JIT escape cliffs, mutable destination cells, or speculative bounded evaluation.
- **What `MSTG` enables:** `MSTG-Opt` replaces undifferentiated `let` bindings with explicit **managed allocation & virtualization primitives**:
  - **`AllocSingleEntry`:** Marks per-control-flow-path one-shot thunks (including mutually exclusive `case` arms) so both JVM and CLR skip atomic blackhole CAS / update-frame pushes and null captured references immediately on entry.
  - **`AllocSelector(fieldIdx)`:** Expresses settled-WHNF selector thunks (`!(field is Thunk)`) directly in `MSTG`, guaranteeing neither backend re-invents `ShortenedField` heap wrappers.
  - **`SpeculativeEval(budget, fastBody, fallbackThunk)`:** Encodes Ennals–Peyton Jones *Optimistic Evaluation* with an explicit fuel budget and lazy fallback thunk directly in `MSTG-Opt`, preserving exact Haskell non-strictness (`const 42 (1 `div` 0) == 42`).
  - **`RegionVirtualCon` (IR-level scalar replacement):** Scalarizes non-escaping `Maybe` / `Either` / `(,)` / numeric boxes into typed local lanes across join points in `MSTG-Opt` *before* bytecode emission — insulating both backends from HotSpot `BCEscapeAnalyzer`'s 150-byte bytecode size cliff and RyuJIT escape limits.
  - **`TmcLoop` (Destination-Passing Tail-Modulo-Cons):** Represents strict list-spine builders (`(++)`, `replicate`, `$w*` accumulators) as explicit destination-hole loops in `MSTG-Opt` — lowered on both CLR (`CilDllWriter.hs`, via `ldflda ConTmcR2.r1` so `ilverify` ECMA-335 III.1.8.1.2.2 keeps ordinary `ConR2.r1` `initonly`!) and JVM (`ClassFileWriter.hs`, via dedicated `Con.TmcR2` keeping `Con.R2.r1` `final`) with explicit release/freeze publication before exposing the completed spine!

### 3.3 Managed Memory Slices, Strip-Mined SIMD Loops, & Native Ephemeron Contracts
- **Why `NSTG` forbids it:** Raw GHC STG primops inherit unmanaged Cmm assumptions (`Addr#` raw pointer arithmetic, `State#` token noise, implicit `ByteArray#` pinning).
- **What `MSTG` enables:**
  - **`ManagedSlice(owner, byteOffset, length)` (strictly block-local, non-suspending view):** Storable `Addr#` values across closures and safe points remain `(ownerRef, byteOffset : Int64)` (`INV-STACK-003`, since CLR `Span<byte>` is a stack-only `ref struct` that cannot live on the heap or cross suspension points), while non-suspending `$jvmDirect`/`$clrDirect` basic blocks materialize `ManagedSlice` directly to `Span<byte>` / `Unsafe.ReadUnaligned` on CLR and hoisted `words[]` / `MemorySegment` lanes on JVM (retaining explicit `ManagedAnchor` lifetimes across native FFI).
  - **`SimdCountedLoop(tile = targetProfile.simdTile)`:** Strip-mines pure/array counted loops in `MSTG-Opt` (parameterized by `TargetProfile` rather than hardcoding a single VM's constant into `MSTG-Core`) so safe-point fuel checks hoist to the outer tile while the inner counted loop vectorizes cleanly under HotSpot C2 `SuperWord`, Graal, RyuJIT `Vector128`/`Vector256`, and LLVM `LoopVectorize`.
  - **Managed Reachability Primitives (`MakeHaskellWeak`, `ManagedAnchor`):** Expresses Haskell `Weak#` key→value reachability + RTS-scheduled finalizers and non-root address-anchor semantics (`INV-HEAP-002/003/005`) at the IR level so CLR backs reachability edges with `System.Runtime.DependentHandle` and JVM backs them with `WeakTrace` / `Anchor` without conflating host ephemeron timing with Haskell finalizer semantics.

### 3.4 Explicit Managed Memory-Model Publication Tags (`JMM` vs `ECMA-335` ARM64)
- **Why `NSTG` forbids it:** Pure STG carries no memory-ordering tags on stores because `StgToCmm` hardcodes native RTS C-- barriers downstream.
- **What `MSTG` enables (`[Verified Fact]`):** Managed runtimes differ in a subtle, correctness-critical way on ARM64:
  - On the **JVM (`JLS §17.5`)**, writing `final` fields in `<init>` automatically emits a constructor-end `StoreStore` freeze barrier, making plain stores of newly constructed `Con` objects into `MutVar#` / `MutableArray#` safe.
  - On **CoreCLR (`ECMA-335`)**, `initonly` (`readonly`) fields **do not** emit an ARM64 `dmb ishst` barrier on constructor return, meaning plain stores into shared `MutVar#` / `MutableArray#` under `-N > 1` can expose uninitialized `Con` payload fields!
  - By tagging `MSTG` writes explicitly as **`InitPlain`**, **`PublishConRef`**, or **`PublishSharedRelease`** (`ADR 0013` `L1–L5`), `ClassFileWriter.hs` elides barriers already guaranteed by `JLS §17.5` `final` freeze, while `CilDllWriter.hs` emits `Volatile.Write` (`stlr`) under `!IsFixedSingleCap` — **one shared IR, zero silent ARM64 weak-memory bugs**.

### 3.5 Coalesced Safe-Point Allocation Accounting (`ChargeBytes`)
- **Why `NSTG` forbids it:** Allocation accounting is not represented in STG AST nodes.
- **What `MSTG` enables:** `GHC.Mstg.Optimize` computes and hoists basic-block-coalesced `ChargeBytes(n)` nodes to safe points (`INV-STACK-003`), keeping `<init>` constructors 100% side-effect-free on both JVM and CLR so host JIT escape analysis never aborts on allocation-counter updates.

---

## 4. Zero-Churn Transition Plan (`jstg-2.3` Today → `mstg-3.0` at Phase 0)

- **`[Verified Fact]` Active codebase footprint:** `3,413` files in the repository (plus active `jvm-ghc` Wave 22–26 optimization worktrees) currently reference `jstg` / `Jstg`.
- **`[Decision]` Sequencing rule:**
  1. **During `jvm-ghc` Waves 22–26:** Keep `jstg-2.3`, `Codegen.java`, `.jstg.json`, and all existing test fixtures **100% untouched**. Do **not** perform a mechanical mid-wave rename.
  2. **At Phase 0 (In-Tree Pure-Haskell Middle-End Extraction):** When extracting the empirically proven Wave 22–26 lowering passes out of `Codegen.java` into pure Haskell inside GHC (serving both `jvm-unknown-java25-ghc` and `clr-unknown-net10-ghc`), create the permanent modules directly under **`MSTG` (`mstg-3.0`)**:
     - `GHC.StgToMstg` (`STG` post-`unarise` → `MstgModule`)
     - `GHC.Mstg.Syntax` / `GHC.Mstg.Binary` / `GHC.Mstg.Json` / `GHC.Mstg.Verify` (`-dmstg-lint`)
     - `GHC.Mstg.Opt` (`Mstg2Mstg`: composable `opt :: MstgOptEnv -> MstgModule -> MstgModule` `[MstgToDo]` passes + `installMstgToDos` plugin hook, shared across JVM, CLR, & LLVM Phase B)
     - Driver flags: `--mstg-out`, `--mstg-opt[=<passes>]`, `-ddump-mstg-raw`, `-ddump-mstg`, `-dmstg-lint`, `.mstg` / `.bmstg` (`-x mstg`)
  3. **Backwards-compatible transition aliases:** `jvm-unknown-java25-ghc` retains `--jstg-out`, `-ddump-jstg`, and `.jstg` / `.jstg.json` input acceptance as aliases while legacy `jstg-2.x` fixtures age out cleanly.
