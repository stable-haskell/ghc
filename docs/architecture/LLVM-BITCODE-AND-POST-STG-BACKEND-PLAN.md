<!-- SPDX-License-Identifier: Apache-2.0 -->
# Nuking GHC's Textual LLVM Codegen: Pure-Haskell Bitcode Emission & Post-STG/MSTG Lowering

- **Status:** planned native-backend R&D & architecture track
- **Date:** 2026-11-14
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Prior art:** `github:angerman/bitcode-*` (`data-bitcode`, `data-bitcode-edsl`, `data-bitcode-llvm`, `llvm-ng` / `-fllvmng`)
- **Related documents:**
  - [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md) — post-`unarise` structured functional IR (`GHC.StgToMstg`, `GHC.Mstg.Optimize`)
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — pure-Haskell in-tree backend philosophy (alongside `ClassFileWriter.hs` & `CilDllWriter.hs`)

---

## 1. Two Distinct Problems in GHC's Existing `-fllvm` (`GHC.CmmToLlvm`)

`[Verified Fact]` GHC's upstream LLVM backend (`GHC.CmmToLlvm`) suffers from **two orthogonal architectural flaws** that are routinely conflated:

1. **A broken serialization format (Textual `.ll` pretty-printing):**
   - `GHC.CmmToLlvm` builds `SDoc` strings and streams out multi-megabyte **human-readable ASCII `.ll` files**, which an external `opt` / `llc` / `clang` subprocess must lex and parse back from text.
   - **Compile-time & I/O tax:** Pretty-printing verbose ASCII LLVM IR in Haskell + writing tens of megabytes of `.ll` text + re-parsing it in C++ dominates `-fllvm`'s notorious `2×–4×` compile-time slowdown vs GHC's NCG.
   - **Constant LLVM version breakage:** LLVM explicitly treats textual `.ll` syntax as an **unstable debugging representation** with zero backwards-compatibility guarantee across releases — whereas **LLVM Bitcode (`.bc` bitstream)** carries LLVM's official forward auto-upgrade contract (`BitcodeReader` upgrades older bitcode encodings across LLVM versions).

2. **The wrong takeoff layer (`Cmm` has already destroyed program structure):**
   - `[Inference]` Simply replacing `.ll` text output with binary `.bc` output *while still lowering from `Cmm`* will dramatically improve **compile times, intermediate artifact size, LLVM version resilience, Mach-O subsection dead-stripping (`-dead_strip`), and ThinLTO/LTO** — **but will NOT by itself produce dramatically better machine code**, because `opt` parses `.ll` and `.bc` into the exact same in-memory `llvm::Module`!
   - To actually generate *substantially better native machine code* than `GHC.CmmToLlvm` (and `ghc -O2` NCG), the LLVM backend must **stop taking off from `Cmm`** and instead lower from **post-`unarise` STG / `MSTG-Opt`** *before* `GHC.StgToCmm` destroys control-flow, calling-convention, and alias structure.

---

## 2. Why `Cmm` Actively Sabotages LLVM's Optimizer

By the time GHC reaches `Cmm`, `GHC.StgToCmm` has irreversibly lowered Haskell into an explicit CPS register-transfer machine tailored for GHC's 1990s NCG:

| Information Needed by LLVM | What `GHC.StgToCmm` Does Before LLVM Ever Sees It (`[Verified Fact]`) | Consequence Inside LLVM (`opt` / `llc`) |
|---|---|---|
| **Structured loops & countable induction variables** | Shreds loops and `case` scrutiny into tiny CPS basic-block functions connected only by indirect `ghccc` tail jumps (`jmp *(%rbp)` / `jmp *0(%rbx)`). | LLVM's **`SCEV` (Scalar Evolution), `LoopVectorize` (NEON/AVX), `LICM`, and `IndVarSimplify` are blind across separate CPS tail-call functions** — leaving tight Haskell loops scalar! |
| **Direct multi-value call/return SSA edges** | Forces every non-tail evaluation to push an explicit continuation info-table frame onto `Sp` (`Base`, `Sp`, `Hp`, `R1..R6` pinned in `ghccc` globals across every jump). | Defeats LLVM's **`Inliner`, `SROA` / `Mem2Reg`, and interprocedural constant propagation** across continuation boundaries; burns memory stores/loads to `Sp[k]`. |
| **Typed pointer provenance, `noalias`, & immutability** | Erases closures, stack slots, `Con` payloads, and `ByteArray#` contents into raw `i64` arithmetic + `inttoptr`/`ptrtoint` tag-bit masking (`p & ~7`) off `Sp` and `Hp`. | Even with GHC's coarse `!tbaa` (`stack`/`heap`/`rx`) metadata band-aid, `inttoptr` casts and `Hp` pointer arithmetic **poison LLVM `BasicAA`**, blocking load hoisting, CSE of immutable `Con` fields (`!invariant.load`), and dead-allocation elimination! |
| **Standard symbol & section layout** | Commits prematurely to Tables-Next-To-Code (`TNTC`) prefix data glued immediately before entry labels. | Requires fragile prefix-data / `.subsections_via_symbols` workarounds and blocks clean function splitting, outlining, and ThinLTO dead-stripping. |

---

## 3. Architectural Solution: Pure-Haskell Bitcode Writer + Post-STG (`USTG` / `MSTG-Opt`) Lowering

Notice the exact symmetry across all three modern backends in our pure-Haskell GHC architecture:

- **JVM (`jvm-unknown-java25-ghc`):** pure-Haskell `ClassFileWriter.hs` emits binary `.class` directly (zero `javac` / ASM dependency).
- **CLR (`clr-unknown-net10-ghc`):** pure-Haskell `CilDllWriter.hs` emits binary ECMA-335 `.dll` directly (zero `dotnet` / `csc` dependency).
- **Native LLVM (`-fbitcode` / native triples):** pure-Haskell **`LlvmBitcodeWriter.hs`** (modernized from `github:angerman/bitcode-*`: `data-bitcode`, `data-bitcode-edsl`, `data-bitcode-llvm`, `llvm-ng`) emits binary **LLVM `.bc` bitcode streams** directly — **zero textual `.ll` pretty-printing and zero C++ `libLLVM` FFI link dependency inside GHC**.

### Phase A — Nuke `GHC.CmmToLlvm` Textual `.ll` in Favor of Pure-Haskell `.bc` Emission (`Cmm → Bitcode`)
1. Port and modernize `github:angerman/bitcode-*` (`data-bitcode` bitstream/abbreviation encoder + `data-bitcode-llvm` typed LLVM 19+ module/record builder, including opaque pointers `ptr` which *simplify* bitcode emission compared to LLVM 3.x–14 typed pointers!).
2. Delete `GHC.CmmToLlvm.Ppr` textual `.ll` generation and emit compact binary `.bc` modules directly (`--bitcode-out`, `-ddump-bitcode`, ThinLTO module summary blocks, proper symbol atoms for Mach-O `-dead_strip`).
3. **Expected outcome (`[Hypothesis]`):** `2×–3×` faster LLVM-backend compile times, `5×–10×` smaller intermediate artifacts on disk, immunity to LLVM textual-IR syntax churn via `BitcodeReader` auto-upgrade, and working whole-program/RTS ThinLTO — with generated runtime code quality roughly matching `-fllvm` (`±5%`) until Phase B removes the `Cmm` bottleneck.

### Phase B — Bypass `Cmm`: Lower Post-`unarise` STG / Shared `MSTG-Opt` Directly to Structured LLVM SSA Bitcode
Reuse the **exact same post-`unarise` pure-Haskell analysis & structuring passes** built for `GHC.Mstg.Optimize` (`51%–58%` structured worker eligibility in our 651-module census!) before `Cmm` ever runs:

1. **Structured SSA Loops & Multi-Return `fastcc` Workers (`$pureRec` / `$unboxed` → LLVM SSA):**
   - Lower pure/strict/array/bounded-depth recursive workers (`PureRecCall`, `ManagedDirectCall`, `UnboxedReturn`) directly to **structured LLVM SSA functions with `phi` loop headers and first-class aggregate returns (`{ i64, i64, double }`)** using `fastcc` — zero `Sp` continuation pushes and zero CPS fragmentation!
   - **Payoff (`[Hypothesis]`):** Unlocks LLVM **`SCEV` + `LoopVectorize` (128-bit NEON / 256–512-bit AVX) + `SLPVectorizer` + `Inliner`** on Haskell numeric, `ByteArray#`, `Addr#`, and strict ADT kernels where both GHC NCG and `Cmm → LLVM` currently emit scalar CPS code.
2. **Typed Pointer Provenance, Sound `noalias` Allocations, & Post-Freeze `!invariant.load` Constructor Reads:**
   - Emit opaque `ptr` SSA values directly from fresh heap-allocation return sites (`noalias nonnull`, plus `Hp` nursery bump non-aliasing against `Sp`) without `ptrtoint`/`inttoptr` round-trips on untagged local paths — **never** placing `noalias` on general Haskell function pointer parameters (since STG call arguments routinely alias, e.g. `f x x`).
   - Annotate immutable `Info` tables and **settled, post-freeze immutable `Con` payload reads** with **`!invariant.load`** so LLVM hoists and CSEs field loads across calls and heap stores — strictly excluding pre-acquire `Thunk` state/payload slots and mutable destination-passing `TmcR2` tails prior to spine publication.
3. **IR-Level Escape Virtualization (`RegionVirtualCon`) & Tail-Modulo-Cons (`TmcLoop`):**
   - Reuse `MSTG-Opt`'s `RegionVirtualCon` and `TmcLoop` directly so short-lived `Maybe` / tuple / `Either` boxes never touch `Hp` and strict list builders compile to tight pointer-chasing loops.
4. **Two-Tier RTS Boundary (Cold-Edge Explicit `Sp`/`Hp` Spill Before `gc.statepoint`):**
   - Just as JVM/CLR keep fast workers in registers and materialize `Fiber` state only at `Hp`/fuel safe points or lazy `Thunk` bounces, Phase B keeps native worker state in `fastcc` LLVM SSA registers and spills live GC pointers to GHC RTS `Sp` (`ghccc` boundary) **strictly along cold allocation-check / lazy-`BOUNCE` slow-path stubs** — avoiding `RewriteStatepointsForGC` (`gc.statepoint`) incompatibilities with GHC's custom `Sp`/`Hp` ABI in the initial Milestone 1 implementation.
