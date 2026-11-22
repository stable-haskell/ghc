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

## 1. Three Distinct Problems in GHC's Existing `-fllvm` (`GHC.CmmToLlvm`)

`[Verified Fact]` GHC's upstream LLVM backend (`GHC.CmmToLlvm`) suffers from **three orthogonal architectural flaws** that are routinely conflated:

1. **A broken serialization format (Textual `.ll` pretty-printing):**
   - `GHC.CmmToLlvm` builds `SDoc` strings and streams out multi-megabyte **human-readable ASCII `.ll` files**, which an external `opt` / `llc` / `clang` subprocess must lex and parse back from text.
   - **Compile-time & I/O tax:** Pretty-printing verbose ASCII LLVM IR in Haskell + writing tens of megabytes of `.ll` text + re-parsing it in C++ dominates `-fllvm`'s notorious `2×–4×` compile-time slowdown vs GHC's NCG.
   - **Constant LLVM version breakage:** LLVM explicitly treats textual `.ll` syntax as an **unstable debugging representation** with zero backwards-compatibility guarantee across releases — whereas **LLVM Bitcode (`.bc` bitstream)** carries LLVM's official forward auto-upgrade contract (`BitcodeReader` upgrades older bitcode encodings across LLVM versions).

2. **Broken prototype resolution & excessive casting (`GHC.CmmToLlvm`'s cast soup):**
   - Upstream `GHC.CmmToLlvm` lowers `Cmm` proc-by-proc in a single streaming pass without resolving a **whole-module + imported-interface canonical prototype table** up front. When it encounters forward/external calls, indirect closure entries, or untyped `b64` register slots, it fails to infer the generalized function prototype and falls back to placeholder declarations plus pervasive **`ptrtoint` / `inttoptr` / `bitcast` casts** across arguments, return values, and static closure tables.
   - **Why this cripples LLVM even with LLVM 15+ opaque `ptr`:** Calling a function through a `CallInst` whose `FunctionType` disagrees with the callee's definition prevents LLVM's interprocedural passes (`Inliner`, `IPSCCP`, `DeadArgElim`, `TailCallElim`, `Attributor`) from optimizing across the call, while laundering heap/closure/code pointers through `i64` (`ptrtoint` → `[N x i64]` → `inttoptr`) destroys pointer provenance and blinds `BasicAA`, `SROA`, and `GVN`.

3. **The wrong takeoff layer (`Cmm` has already destroyed program structure):**
   - `[Inference]` Simply replacing `.ll` text output with binary `.bc` output *while still lowering from `Cmm`* will dramatically improve **compile times, intermediate artifact size, LLVM version resilience, Mach-O subsection dead-stripping (`-dead_strip`), and ThinLTO/LTO** — **but will NOT by itself produce dramatically better machine code**, because `opt` parses `.ll` and `.bc` into the exact same in-memory `llvm::Module`!
   - To actually generate *substantially better native machine code* than `GHC.CmmToLlvm` (and `ghc -O2` NCG), the LLVM backend must **both** resolve exact canonical prototypes with zero `ptr <-> i64` laundering **and** lower from **post-`unarise` STG / `MSTG-Opt`** *before* `GHC.StgToCmm` destroys control-flow, calling-convention, and alias structure.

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

### Phase A — Nuke `GHC.CmmToLlvm` Textual `.ll` in Favor of Pure-Haskell `.bc` Emission (`Cmm → Bitcode`) + Whole-Module Prototype Canonicalization
1. Port and modernize `github:angerman/bitcode-*` (`data-bitcode` bitstream/abbreviation encoder + `data-bitcode-llvm` typed LLVM 19+ module/record builder, including opaque pointers `ptr` which *simplify* bitcode emission compared to LLVM 3.x–14 typed pointers!).
2. Delete `GHC.CmmToLlvm.Ppr` textual `.ll` generation and emit compact binary `.bc` modules directly (`--bitcode-out`, `-ddump-bitcode`, ThinLTO module summary blocks, proper symbol atoms for Mach-O `-dead_strip`).
3. **Whole-module prototype canonicalization & cast cleanup (`LlvmProtoCanonicalize`):** Instead of inheriting upstream `GHC.CmmToLlvm`'s streaming placeholder declarations and `ptrtoint`/`inttoptr`/`bitcast` glue, run a pre-emission whole-module prototype unification pass over every `LlvmFunc` definition, external `LlvmFuncDecl`, static table reference, and `ICall` site so every symbol has **one authoritative generalized prototype** across the module and redundant `ptr <-> i64` / `bitcast` round-trips are eliminated before `.bc` serialization.
4. **Expected outcome (`[Hypothesis]`):** `2×–3×` faster LLVM-backend compile times, `5×–10×` smaller intermediate artifacts on disk, clean IPO/ThinLTO-friendly prototypes, immunity to LLVM textual-IR syntax churn via `BitcodeReader` auto-upgrade, and working whole-program/RTS ThinLTO.

### Phase B — Bypass `Cmm`: Lower Post-`unarise` STG / Shared `MSTG-Opt` Directly to Clean, Cast-Free Structured LLVM SSA Bitcode
Reuse the **exact same post-`unarise` pure-Haskell analysis & structuring passes** built for `GHC.Mstg.Optimize` (`51%–58%` structured worker eligibility in our 651-module census!) before `Cmm` ever runs:

1. **Whole-Module + Interface Generalized Prototype Table & Zero `ptr <-> i64` Cast Discipline:**
   - Pre-compute one authoritative `Map Symbol LlvmFuncSig` across all top-level bindings, imported module interfaces (`.jstg.json` / `.mstg` / `ArtifactABI`), RTS helpers, and foreign imports **before** lowering any expression body. Every direct `ICall` uses the callee's exact `TyFun` signature; closures/thunks/constructors store code and heap pointers as first-class opaque `ptr` fields (`{ i64, ptr, ptr }`, `{ ptr, ptr, ... }`) rather than laundering pointers through `[N x i64]` via `ConstPtrToInt` / `ptrtoint` / `inttoptr`.
   - **Hard IR-quality gate:** Assert `0` `ptrtoint`/`inttoptr` casts in disassembled `.bc` (outside explicit user `addr2Int#`/`int2Addr#` primops) and `100%` call-site `TyFun` prototype agreement with target `LlvmFunc` definitions/declarations.
2. **Structured SSA Loops & Multi-Return `fastcc` Workers (`$pureRec` / `$unboxed` → LLVM SSA):**
   - Lower pure/strict/array/bounded-depth recursive workers (`PureRecCall`, `ManagedDirectCall`, `UnboxedReturn`) directly to **structured LLVM SSA functions with `phi` loop headers and first-class aggregate returns (`{ i64, i64, double }`)** using `fastcc` — zero `Sp` continuation pushes and zero CPS fragmentation!
   - **Payoff (`[Hypothesis]`):** Unlocks LLVM **`SCEV` + `LoopVectorize` (128-bit NEON / 256–512-bit AVX) + `SLPVectorizer` + `Inliner`** on Haskell numeric, `ByteArray#`, `Addr#`, and strict ADT kernels where both GHC NCG and `Cmm → LLVM` currently emit scalar CPS code.
3. **Typed Pointer Provenance, Sound `noalias` Allocations, & Post-Freeze `!invariant.load` Constructor Reads:**
   - Emit opaque `ptr` SSA values directly from fresh heap-allocation return sites (`noalias nonnull`, plus `Hp` nursery bump non-aliasing against `Sp`) without `ptrtoint`/`inttoptr` round-trips on untagged local paths — **never** placing `noalias` on general Haskell function pointer parameters (since STG call arguments routinely alias, e.g. `f x x`).
   - Annotate immutable `Info` tables and **settled, post-freeze immutable `Con` payload reads** with **`!invariant.load`** so LLVM hoists and CSEs field loads across calls and heap stores — strictly excluding pre-acquire `Thunk` state/payload slots and mutable destination-passing `TmcR2` tails prior to spine publication.
4. **IR-Level Escape Virtualization (`RegionVirtualCon`) & Tail-Modulo-Cons (`TmcLoop`):**
   - Reuse `MSTG-Opt`'s `RegionVirtualCon` and `TmcLoop` directly so short-lived `Maybe` / tuple / `Either` boxes never touch `Hp` and strict list builders compile to tight pointer-chasing loops.
5. **Two-Tier RTS Boundary (Cold-Edge Explicit `Sp`/`Hp` Spill Before `gc.statepoint`):**
   - Just as JVM/CLR keep fast workers in registers and materialize `Fiber` state only at `Hp`/fuel safe points or lazy `Thunk` bounces, Phase B keeps native worker state in `fastcc` LLVM SSA registers and spills live GC pointers to GHC RTS `Sp` (`ghccc` boundary) **strictly along cold allocation-check / lazy-`BOUNCE` slow-path stubs** — avoiding `RewriteStatepointsForGC` (`gc.statepoint`) incompatibilities with GHC's custom `Sp`/`Hp` ABI in the initial Milestone 1 implementation.

---

## 4. Abolishing Mandatory Tables-Next-To-Code (`TNTC`): Split Info Descriptors & GOT-Style Lookup Tables

`[Decision]` Across our native backends (**LLVM Bitcode Phase A/B**, **Direct Native `ELF`/`Mach-O`/`PE-COFF` Image Writers**, and **ARMv7-A / Native Code Generation**), **we do NOT need to preserve upstream GHC's Tables-Next-To-Code (`TNTC`) layout**, and are explicitly free to reorganize closure metadata and entry dispatch around **split `.rodata` info tables or GOT-style lookup tables**.

### Why `TNTC` Is Counter-Productive on Modern Hardware & Toolchains
Upstream GHC's `TNTC` glues `StgInfoTable` data words into `.text` immediately before each entry symbol and indexes backwards (`((StgInfoTable *)entry_ptr) - 1`):
1. **L1 `I-cache` pollution:** Cold GC-scavenger layout bitmaps, SRT references, and profiling fields sit inside executable `.text` cache lines right next to hot entry instructions, even though pointer-tagging already avoids touching info tables on evaluated `Con` `case` scrutiny.
2. **Hostile to `W^X`, Execute-Only Memory (`XOM`), ARM64 `PAC`/`BTI`, & Windows `CFG`:** Loading `entry_ptr[-1]` as data prevents mapping `.text` execute-only (`--x`), faults on `PAC`-signed function pointers unless stripped before dereferencing, and complicates indirect-call CFI (`bti c` / `CFG`).
3. **Breaks Thumb-2 (`T32`) interworking:** On 32-bit ARM / Thumb-2, function addresses carry `bit 0 = 1`, misaligning `entry_ptr - sizeof(StgInfoTable)` by `+1` byte.
4. **Poisons LLVM IR & Linker Atomization:** `TNTC` forces LLVM `prefix` data plus negative-offset `ptrtoint`/`sub`/`inttoptr` symbol-difference arithmetic that breaks Mach-O `.subsections_via_symbols` (`-dead_strip`), blocks `GlobalDCE` / `MergeFunctions` / `HotColdSplitting` / `BOLT`, and violates our zero-cast opaque-`ptr` IR contract.

### Preferred Native Info/Dispatch Layouts
1. **GOT-Indexed Compact `InfoId` Header (`u32 infoId | u32 tagAndFlags` in Closure Word 0):**
   - Word 0 of every heap closure/frame packs a dense 32-bit **`InfoId`** alongside inline constructor tag/arity/status bits (zero memory indirections on evaluated constructor `case` dispatch).
   - Indirect closure entry indexes a dense **`__ghc_entry_got[infoId]`** function-pointer table (`__DATA_CONST` for static images, or mutable `__DATA,__got` in `ghcd` — enabling **$O(1)$ 8-byte GOT-slot hot-swapping** of recompiled SCC `CodeAtom`s without touching `.text` or scanning the heap!).
   - Cold GC layout, SRT, and stack-unwind metadata lives in a separate side array **`__ghc_info_table[infoId]`** in `.rodata` / `__DATA_CONST`, keeping `.text` 100% pure machine instructions (`XOM`-, `PAC`/`BTI`-, `CFG`-, Thumb-2-, and `BOLT`-clean).
2. **Split Read-Only `InfoDesc` Struct (`{ ptr @entry_fn, i64 layout, ... }` in `.rodata`):**
   - Where a single pointer header is preferred, closure word 0 points to an immutable `InfoDesc` global in `.rodata` whose first field is a standard `ptr @entry_fn` relocation — zero `prefix` data, zero negative GEPs, zero `ptrtoint`/`inttoptr` casts, and 100% native Mach-O `-dead_strip` & LLVM ThinLTO support.

### Verified Outcome (`00ac685d7`, `make check-got-info-table`)
- `[Verified Outcome]` Delivered in `native-hs/got-info-table/` (`GotInfoLayout.hs`, `GotInfoLlvmEmitter.hs`, `GotInfoMachOPatcher.hs`, `GotSplitInfoTableCheck.hs`, `218/218` checks green on `aarch64-darwin`):
  - Packed 64-bit closure header `(u64(infoId) << 32) | (u64(conTag) << 8) | u64(closureKind)` with zero-indirection `Con` tag extraction, Thumb-2 `bit 0` preservation, and `.text`-free `XOM`/`PAC` bitmap GC traversal over cold 28-byte `.rodata` descriptors.
  - Zero-cast, zero-`prefix` LLVM bitcode module (`@__ghc_entry_got`, `@__ghc_info_table`, `fastcc` uniform entries) passing `LlvmIrQualityAudit` (`0` spurious casts, `100%` prototype agreement), LLVM 21 `opt -passes=verify,default<O2>`, LLVM 16 `llvm-dis`, and `clang -O2 -Wl,-dead_strip` (`nm` dead-atom removal + live exit-code oracle).
  - Direct native ARM64 Mach-O executable (`__TEXT,__text` + `__DATA,__got` + `LC_DYLD_INFO_ONLY` PIE/ASLR rebase opcodes) executing `fib 20 = 6765` live, followed by `< 0.5 ms` 8-byte GOT-slot hot-swap + 4 KiB SHA-256 page re-signing with byte-identical `__TEXT` executing `fib 21 = 10946` live, plus `ELF64` and `PE32+` GOT snapshot emission.
