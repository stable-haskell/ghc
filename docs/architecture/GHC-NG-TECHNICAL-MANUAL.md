<!-- SPDX-License-Identifier: Apache-2.0 -->
# GHC-NG (stable-ghc-ng-9.14) Technical Manual

_Source-grounded architecture, complete modifications registry, multi-target codegen, and verification reference_

> **Generated deterministically** by `scripts/render_ghc_ng_docs.py` from `docs/architecture/ghc-ng-manual/` and live repository registries. Run `python3 scripts/render_ghc_ng_docs.py --check` to verify all cited source paths, chapters, and invariants.

## Table of Contents

- [Chapter 0 — Executive Overview & Canonical Variant Taxonomy](#chapter-0)
- [Chapter 1 — Complete Registry of All Modifications & Added Features](#chapter-1)
- [Chapter 2 — Warm Frontend, Zero-Temp-File Pipeline, NativeHsCpp & mmap .pkg-cas](#chapter-2)
- [Chapter 3 — Declaration-Level SCCs (DeclSCC) & Two-Tier Content-Addressed Compilation](#chapter-3)
- [Chapter 4 — PureTH: Hermetic IO-Free Template Haskell (Zero iserv)](#chapter-4)
- [Chapter 5 — Resumable IRs (Freeze/Thaw) & MSTG 3.0 Optimization Pipeline](#chapter-5)
- [Chapter 6 — Codegen Deep Dive: JVM Bytecode & Explicit-Stack RTS (ghcjvm.rts.*)](#chapter-6)
- [Chapter 7 — Multi-Target Codegen: LLVM .bc, Direct Native NCG/Images, CoreCLR 10 & WasmGC](#chapter-7)
- [Chapter 8 — Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) & Causal Laziness Profiling](#chapter-8)
- [Chapter 9 — Verification, Differential Oracles & Measured Impact](#chapter-9)

<a id="chapter-0"></a>
## Chapter 0 — Executive Overview & Canonical Variant Taxonomy

`stable-ghc-ng-9.14` (shortened to **`ghc-ng`** in canonical variant keys) is a next-generation Haskell compiler and multi-target runtime toolchain built on the GHC 9.14 series. Its design goal is to combine full GHC Haskell language compatibility (`INV-COMP-001`) with a zero-temp-file, declaration-granular, content-addressed architecture targeting both managed runtimes (JVM 25 on Eclipse Temurin and GraalVM, CoreCLR 10 / NativeAOT, WasmGC) and native machine code (pure-Haskell binary LLVM `.bc` bitcode and direct Mach-O / ELF64 / PE32+ / ELF32 image emission).

### 0.1 Source-Tree Lineage & Cross-Compiler Principle

As specified in `docs/architecture/COMPILER-VARIANTS.md` and `scripts/compiler_variants.py`, the 9.14 ecosystem is partitioned into three strictly separated source trees that must never be conflated:

1. **`stock`** — unmodified upstream `ghc-9.14`, serving as the normative differential oracle (`INV-TEST-001`) for language semantics, runtime behavior, and benchmark denominators.
2. **`stock-stable-ghc`** — the `stable-haskell/ghc` `stable-ghc-9.14` maintenance branch, tracking upstream stability fixes without `ghc-ng` architectural divergences.
3. **`stable-ghc-ng-9.14` (`ghc-ng`)** — the next-generation compiler tree documented in this manual, adding `NativeHsCpp`, `PureTH`, `.hs-boot`-free `DeclSCC` parallelism, two-tier `(H_sig, H_sem, H_mstg)` CAS, `mmap` `.pkg-cas` v1/v2 packs, lossless resumable IRs, `MSTG 3.0`, multi-target pure-Haskell codegen, and the resident `ghcd` engine.

> **Figure 0.1 (Nested Source-Tree Lineage — `[[[ghc-9.14] stable-ghc-9.14] stable-ghc-ng-9.14]`):**
> - **Innermost (`stock` / `ghc-9.14`):** Unmodified upstream GHC 9.14 (Frontend, Core, STG, Cmm, NCG/LLVM, Native C RTS; normative differential oracle `INV-TEST-001`).
> - **Middle (`stock-stable-ghc` / `stable-haskell/ghc` `stable-ghc-9.14`):** Curated stability backports, cross-compilation & toolchain hygiene, release reliability without `ghc-ng` architectural divergence.
> - **Outer (`stable-ghc-ng-9.14` / `ghc-ng`):** Resident `ghcd` (`--lsp`/`--dap`/`--mcp`), `NativeHsCpp` + `GreenCst`, `PureTH` (zero `iserv`), `DeclSCC` + two-tier CAS (`H_sig`/`H_sem`/`H_mstg`, `.pkg-cas` v1/v2, `-j1 == -j8`), Resumable IRs + `MSTG 3.0`/`MstgOpt`, JVM `.jar`/Fiber RTS, binary LLVM `.bc`/GOT, Direct Native Mach-O/ELF/PE (6 ISAs), CoreCLR 10 & WasmGC, and CCS+JFR causal profiling.

Every compiler variant is treated as a **cross-compiler** (`host -> target`). Even when `host == target` (for example `aarch64-darwin -> aarch64-darwin`), the canonical `<host>-<backend>` key names the exact source tree, host runtime, and output backend (`-ncg`, `-llvm`, `-jar`). Every compatibility claim additionally binds a full `INV-COMP-003` tuple: GHC source profile, JSTG/MSTG ABI, RTS ABI, JVM/host version, 64-bit machine model, and pure/native FFI profile.

### 0.2 Seven-Axis North Star: `stock` (`ghc-9.14` + HLS) vs `ghc-ng` (`stable-ghc-ng-9.14`)

Every architectural investment in `ghc-ng` maps onto seven overarching engineering axes: **Compile Time**, **Runtime Speed**, **IDE / HLS Latency**, **Versatility**, **Security**, **Build Product Size & DCE**, and **Caching & Reproducibility**. In strict compliance with `INV-TEST-002`, the radar diagram below distinguishes **measured runtime/corpus outcomes**, **verified architectural capabilities**, and **queued head-to-head benchmarks** (such as the head-to-head `ghcd --lsp` vs upstream HLS latency campaign queued in `TODO.md`). Hover any axis or vertex for exact source-grounded evidence and active caveats:

> **Figure 0.0 (Seven-Axis North Star Radar — `stock` + HLS vs `ghc-ng`, `INV-TEST-002` rubric):**
> 1. **Compile Time** `[Verified Arch + Boot-207]`: Zero `/tmp`, in-memory `NativeHsCpp`, binary LLVM `.bc` (zero `.ll` text), lazy `mmap` `.pkg-cas`, `DeclSCC` wave parallelism.
> 2. **Runtime Speed** `[Measured]`: JVM Tier 1–3 warm geomean `1.46×` vs stock native (`0.72×` Tier 1 faster than native; GraalVM `1.47×`); NoFib norm `11.00×` still qualifying (`docs/reports/perf-history.json`); Phase-B `fastcc` LLVM SSA unlocks vectorization.
> 3. **IDE / HLS Latency** `[Arch SLO | Bench Queued]`: Resident `ghcd --lsp` with `GreenCst` incremental chunks, `0 B` `.hie`/`hiedb` disk churn, `H_sig` firewall (P50 `< 2 ms` target); head-to-head `ghcd --lsp` vs upstream HLS latency benchmark queued in `TODO.md`.
> 4. **Versatility** `[Verified Capability]`: Multi-backend `MSTG 3.0` & `CodeAtom` (JVM 25 Temurin/Graal, binary LLVM `.bc`, Direct Native 6 ISAs, CoreCLR 10, WasmGC) + cross-compilation + unified `ghcd` (`--lsp`/`--dap`/`--mcp`).
> 5. **Security** `[Verified Capability]`: Hermetic IO-free `PureTH` (zero `iserv`, `PureThImpurityGate`), `Loader.check` sandbox (`ADR-0012`/`ADR-0031`), post-`TNTC` `XOM`/`PAC`/`BTI`, `.pkg-cas` v2 SLSA + `K`-of-`N` quorum, Nix-flake & `iohk-nix` native libs (`INV-FFI-004`).
> 6. **Build Product Size & DCE** `[Measured + Verified]`: Declaration-level `DeclSCC` / `H_mstg` reachability DCE (`CodeAtom.linkReachable`, linking only reachable SCCs instead of whole modules), `6.06×` smaller `.bc` vs `.ll`, zero `-dynamic-too` 2× bloat, `.pkg-cas` Slice-17 trained-dict LZ77+Huffman compression.
> 7. **Caching & Reproducibility** `[Measured + Verified]`: `DeclSCC` (`H_sig`/`H_sem`/`H_mstg`) incremental reuse on Boot-207 (`207/207` invariance, `0` `.hs-boot`), zero-copy `mmap` `.pkg-cas`, `-j1 == -j8` determinism, 4-layer `ArtifactABI` reuse.

### 0.3 Canonical Variant Registry

The table below is generated directly from `scripts/compiler_variants.py` (`COMPILER_VARIANTS`), ensuring single-source-of-truth parity across all cockpit dashboards, testsuite matrices, and benchmark runners:

| Variant Key | Display Label | Source Tree | Host Runtime | Output Backend |
|---|---|---|---|---|
| `stock` | Stock GHC 9.14 | stock (unmodified upstream ghc-9.14) | native | native binary (-fasm NCG) |
| `stock-stable-ghc` | Stock Stable GHC | stock-stable-ghc (stable-haskell/ghc stable-ghc-9.14) | native | native binary (-fasm NCG) |
| `ghc-ng-ncg` | ghc-ng (NCG) | stable-ghc-ng-9.14 (next generation) | native (aarch64-darwin) | native binary (-fasm NCG) |
| `ghc-ng-llvm` | ghc-ng (LLVM) | stable-ghc-ng-9.14 (next generation) | native (aarch64-darwin) | native binary (LLVM) |
| `temurin-jar` | Temurin (.jar) | stable-ghc-ng-9.14 (next generation) | Eclipse Temurin 25 | JVM bytecode (.jar) |
| `temurin-ncg` | Temurin (NCG) | stable-ghc-ng-9.14 (next generation) | Eclipse Temurin 25 | native binary (-fasm NCG) |
| `temurin-llvm` | Temurin (LLVM) | stable-ghc-ng-9.14 (next generation) | Eclipse Temurin 25 | native binary (LLVM) |
| `graal-jar` | GraalVM (.jar) | stable-ghc-ng-9.14 (next generation) | GraalVM 25 | JVM bytecode (.jar) on GraalVM |

### 0.4 End-to-End Pipeline Comparison: Stock GHC 9.14 vs `ghc-ng`

Stock GHC 9.14 schedules whole `.hs` modules along `ModGraph`, shells out to external `cc -E`, `iserv`, `opt`/`llc`, `as`, and `ld`, serializes eager `.hi`/`.dyn_hi` interface files, and lowers post-`unarise` STG exclusively through unmanaged `Cmm`. By contrast, `ghc-ng` keeps a single warm engine in memory, partitions units into minimal Tarjan `DeclSCC`s, short-circuits unchanged work via `(H_sig, H_sem, H_mstg)` and `mmap` `.pkg-cas` packs, evaluates pure Template Haskell in-process via `PureTH`, and forks cleanly after `unarise` into **`MSTG 3.0`** for managed and structured-SSA targets alongside direct native `CodeAtom` emission:

> **Figure 0.1 (Pipeline Comparison):** Stock GHC 9.14 (`cc -E` -> `ModGraph`/`iserv` -> eager `.hi` -> `Cmm`/`TNTC` -> `.ll`/`.s` -> `opt`/`llc`/`as`/`ld`) vs. `ghc-ng` (`NativeHsCpp` + `GreenCst` -> `DeclSCC` + `PureTH` -> `(H_sig, H_sem, H_mstg)` + `mmap` `.pkg-cas` -> `MSTG 3.0` Hub -> JVM 25 / Binary LLVM `.bc` + GOT / Direct Native Mach-O/ELF/PE / CoreCLR 10 / WasmGC, unified by resident `ghcd`).

### 0.5 Foundational Architectural Invariants

Every subsystem in `ghc-ng` is constrained by mechanically verified invariants documented in `docs/architecture/INVARIANTS.md` and `AGENTS.md`:

- **Compiler & Product Purity (`INV-COMP-001`..`INV-COMP-006`):** Pinned GHC 9.14 frontend handing off normalized, versioned post-`unarise` IR (`ADR-0001`); zero Python in the shipped toolchain (`INV-COMP-006`: Haskell / JVM / C only).
- **Explicit Semantic Stack (`INV-STACK-001`..`INV-STACK-005`):** The host Java/CLR call stack is never load-bearing for Haskell correctness; Update, Catch, Mask, Apply, Prompt/Capture, and Underflow frames live on an explicit `Fiber` stack (`ADR-0002`, `ADR-0012`).
- **RTS-Owned Concurrency & Memory Model (`INV-RTS-001`..`INV-RTS-004`):** `Fiber` scheduling, `throwTo` rendezvous, blackhole ownership, CAF state, and `VarHandle` acquire/release ordering (`ADR-0013`) are owned by the RTS — never delegated to `Thread.interrupt` or `<clinit>`.
- **Host Storage & Native FFI (`INV-HEAP-001`..`INV-HEAP-005`, `INV-FFI-001`..`INV-FFI-004`):** Host GC manages physical allocation while the RTS enforces semantic reachability (`ADR-0019`); ordinary native FFI uses standard JDK 25 FFM (`ADR-0005`) with Nix-flake-only native library provisioning (`INV-FFI-004`, including `iohk-nix` crypto overlays).
- **Evidence & Craftsmanship (`INV-TEST-001`..`INV-TEST-005`, `INV-QUAL-001`..`INV-QUAL-007`):** Read-only differential oracles, SHA-256 same-source `.hs` benchmarking, mandatory `+`/`-`/regression test triads for every defect fix, and periodic skeptical `DONE` audits.

<a id="chapter-1"></a>
## Chapter 1 — Complete Registry of All Modifications & Added Features

This chapter provides an exhaustive, source-verified inventory of every architectural modification and added subsystem in `stable-ghc-ng-9.14` relative to stock upstream `ghc-9.14`. Every entry below is backed by real on-disk source paths mechanically checked by `scripts/render_ghc_ng_docs.py --check`, cites its governing architectural invariants (`INV-*` / `ADR-*`), and reports its honest maturity status:

- **`SHIPPED`** — Implemented, verified by focused/corpus checks, and integrated on `master`.
- **`QUALIFYING`** — End-to-end functional implementation actively burning down large upstream conformance or parity matrices.
- **`IN_PROGRESS`** — Active production cutover or packaging track with explicit remaining milestones (never over-claimed as complete).
- **`ISOLATED`** — Developed off `master` on a dedicated branch to protect core release stability.

Use the interactive search box and subsystem/status filters below to inspect any modification across all 15 subsystems:

| ID | Subsystem | Feature | Summary & Impact | Verified Source Paths | Invariants | Status |
|---|---|---|---|---|---|---|
| `MOD-001` | Frontend & CPP | **NativeHsCpp & NativeUnlit In-Memory Preprocessing** | Pure-Haskell -traditional CPP preprocessor and literate Haskell unlitter eliminating external cc -E / clang -E subprocesses and /tmp/*.hscpp scratch files, with per-chunk macro dependency masks. **Impact:** Zero external CPP process spawns and zero /tmp scratch files on default builds; deterministic HsCppCacheKey hashing. | `native-hs/frontend-tools/NativeHsCpp.hs`, `native-hs/frontend-tools/NativeUnlit.hs`, `native-hs/frontend-tools/HsCppCacheKey.hs` | `INV-COMP-006`, `INV-QUAL-002` | `SHIPPED` |
| `MOD-002` | Frontend & CPP | **Error-Tolerant Layout-Checkpointed Green CST** | Immutable, structurally shared concrete syntax tree with module-root indentation chunking, lexer mode stack (pragmas, nested comments, QuasiQuotes, multiline strings), FlatInfixChain nodes, and typed recovery holes (ExprHole, TypeHole, PatHole, DeclErrorStub). **Impact:** Bounded 1-3 chunk re-lexing per edit without file-wide parse failure; powers sub-millisecond LSP diagnostics. | `native-hs/ghcd/GreenCst.hs`, `docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md` | `INV-QUAL-003`, `INV-QUAL-004` | `SHIPPED` |
| `MOD-003` | Frontend & CPP | **Abolition of -dynamic-too Double Compilation** | Accepts -dynamic-too as a zero-cost compatibility no-op: PureTH removes iserv dlopen dependence, CasHotEvalWorker uses weak hidden classes, and native CodeAtoms use position-independent __ghc_entry_got[infoId] dispatch. **Impact:** Eliminates duplicate backend codegen and .dyn_hi / .dyn_o artifact sprawl on batch builds. | `native-hs/mstg/PkgCasDynamicTooCheck.hs`, `docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md` | `INV-COMP-001`, `INV-COMP-006` | `SHIPPED` |
| `MOD-004` | PureTH | **Hermetic IO-Free Template Haskell (PureTH) on BCOv2** | Evaluates pure Template Haskell splices and deriving macros in-process on a deterministic BCOv2 bytecode interpreter without spawning iserv or loading host .so libraries. **Impact:** Zero iserv subprocesses, deterministic cross-target splicing across JVM/CLR/WasmGC/Native, and CAS caching keyed by (spliceExpr_H_sem, reifiedEnv_H_sem). | `native-hs/mstg/PureThAst.hs`, `native-hs/mstg/PureThBcoV2Eval.hs`, `native-hs/mstg/PureThImpurityGate.hs`, `native-hs/mstg/PureThCasCache.hs`, `native-hs/mstg/PureThCrossTarget.hs`, `native-hs/codegen/BcoV2Interp.hs` | `INV-COMP-006`, `INV-QUAL-003` | `SHIPPED` |
| `MOD-005` | DeclSCC & CAS | **.hs-Boot-Free Declaration-Level SCC Frontend (DeclSCC)** | Replaces file-granular ModGraph scheduling with unit-wide minimal Tarjan DeclSCC partitioning across files, separating Wave-1 sealed type/instance headers from Wave-2 signature-cut-point value typechecking. **Impact:** Eliminates .hs-boot / {-# SOURCE #-} boilerplate for cross-file mutual recursion and unlocks multi-core work-stealing across top-level bindings. | `native-hs/declscc/DeclSccGraph.hs`, `native-hs/declscc/WorkStealingDriver.hs`, `docs/reports/cas-boot207-qualification.json` | `INV-COMP-001`, `INV-QUAL-002` | `SHIPPED` |
| `MOD-006` | DeclSCC & CAS | **Two-Tier Content-Addressed Hashing (H_sig, H_sem, H_mstg)** | Separates stable SymId identity from H_sig (signature/fixity early-cutoff firewall), H_sem (alpha-normalized De Bruijn pre-inlining Core Merkle hash), and H_mstg (post-MstgOpt canonical SCC hash with 1D Weisfeiler-Lehman tie-breaking). **Impact:** Zero downstream SCC recompilation on comment/whitespace/unreferenced-sibling edits; sub-millisecond alpha-equivalent cache hits. | `native-hs/mstg/CoreSemHasher.hs`, `native-hs/mstg/CoreSemCache.hs`, `jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java`, `jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java` | `INV-COMP-001`, `INV-COMP-002` | `SHIPPED` |
| `MOD-007` | DeclSCC & CAS | **Bit-for-Bit -j1 == -j8 Parallel Determinism** | Eliminates UniqSupply scheduling non-determinism via scoped De Bruijn binder numbering and canonical SCC ordering across parallel work-stealing waves. **Impact:** Identical H_sem, H_mstg, and emitted binary artifacts regardless of worker count (-j1 vs -j8). | `native-hs/declscc/DeclSccReproWaves.hs`, `native-hs/declscc/DeclSccAbiCasStore.hs`, `native-hs/declscc/DeclSccTargets.hs` | `INV-COMP-001`, `I-063` | `SHIPPED` |
| `MOD-008` | .pkg-cas v1/v2 | **Zero-Copy mmap Package Interface & Atom Packs (.pkg-cas v1)** | Replaces N x (.hi + .dyn_hi + .o + .dyn_o + .a + .so) with one mmap-able pack per unit: Header (128B) + AuthPrefix (64B) + TOC, SwissTable symbol index, coherence tables, lazy 64B per-DeclSCC interface records, and CodeAtom arena. **Impact:** Eliminates Finder stat/open syscall storms and eager GHC.Iface.Binary heap inflation; O(1) lazy symbol faulting. | `native-hs/mstg/PkgCasFormat.hs`, `native-hs/mstg/PkgCasReader.hs`, `native-hs/mstg/PkgCasWriter.hs`, `docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md` | `INV-COMP-002`, `INV-QUAL-003` | `SHIPPED` |
| `MOD-009` | .pkg-cas v1/v2 | **Distributed CAS, Merkle Sync, SLSA Provenance & Quorum Trust (.pkg-cas v2)** | Extends .pkg-cas with Bloom-assisted remote batch delta negotiation (Slice 15), self-healing streaming mirror repair & SLSA/in-toto attestations (Slice 16), trained Boot-207 dictionary LZ77+Huffman compression (Slice 17), and K-of-N quorum trust with CRL & rollback protection (Slice 18). **Impact:** Enables verified distributed artifact sharing and offline replica synchronization with fail-closed integrity. | `native-hs/mstg/PkgCasSlice15.hs`, `native-hs/mstg/PkgCasSlice16.hs`, `native-hs/mstg/PkgCasSlice17.hs`, `native-hs/mstg/PkgCasSlice18.hs` | `I-063`, `INV-QUAL-003` | `SHIPPED` |
| `MOD-010` | MSTG 3.0 & Resumable IRs | **Losslessly Round-Trippable Resumable IRs (Freeze/Thaw)** | Dual compact binary (.bcore/.bstg/.bmstg) and deterministic textual projections with self-contained module envelopes, satisfying Law 1 (round-trip identity), Law 2 (monolithic == piped byte-identical commutation), and Law 3 (O(N) seam verification). **Impact:** Enables sub-millisecond per-pass unit tests, Unix stdin|stdout pipeline composition, and instant miscompilation bisection. | `native-hs/mstg/MstgCodec.hs`, `native-hs/mstg/MstgLint.hs`, `native-hs/mstg/ResumableIrPipeMain.hs`, `docs/architecture/RESUMABLE-ROUNDTRIPPABLE-IRS.md` | `INV-COMP-001`, `INV-COMP-002`, `INV-QUAL-002` | `SHIPPED` |
| `MOD-011` | MSTG 3.0 & Resumable IRs | **MSTG 3.0 Unified Managed-Runtime IR & General Optimizer** | Post-unarise, pre-Cmm algebraic IR (MstgModule) admitting ManagedDirectCall, PureRecCall, UnboxedReturn ($unboxed), AllocSingleEntry, AllocSelector, RegionVirtualCon, TmcLoop, SimdCountedLoop, ChargeBytes, and explicit JMM/ECMA-335 publication tags. **Impact:** Shared general-purpose optimization hub driving JVM warm geomean from 67.89x (pre-Wave 1) to 1.46x (post-Wave 43, Tier 1 at 0.72x native) and feeding CLR, WasmGC, and Phase-B LLVM. | `native-hs/mstg/MstgAst.hs`, `native-hs/mstg/MstgOpt.hs`, `native-hs/mstg/MstgOptGeneral.hs`, `native-hs/mstg/InTreeMstgPipeline.hs`, `docs/architecture/MSTG-MANAGED-STG-RATIONALE.md` | `INV-COMP-001`, `INV-QUAL-006`, `ADR-0001` | `SHIPPED` |
| `MOD-012` | JVM Codegen & RTS | **Pure-Haskell & JDK 25 ClassFile Bytecode Emitter (.class / .jar)** | Direct binary JVM classfile emission (ClassFileWriter.hs and Codegen.java) and deterministic JAR assembly without javac or external ASM toolchains, gated by HotSpot verifier and Loader.check allowlist. **Impact:** Zero-Python, deterministic .class/.jar generation targeting Eclipse Temurin 25 and GraalVM 25. | `native-hs/codegen/ClassFileWriter.hs`, `native-hs/codegen/ExecutableJarAssembler.hs`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`, `jvm/rts/src/ghcjvm/rts/Loader.java` | `INV-COMP-006`, `INV-QUAL-002`, `ADR-0012` | `SHIPPED` |
| `MOD-013` | JVM Codegen & RTS | **Explicit Semantic Fiber Stack & Bounded Direct-Call Accelerators** | Represents Update, Catch, Mask, Apply, Prompt/Capture, and Underflow frames on an explicit Haskell Fiber stack (INV-STACK-001..005), paired with bounded $direct/$sdirect/$jvmDirect accelerators (MAX_JVM_DIRECT_DEPTH=1024 in JvmDirectSupport, per-kind Fiber bounds 24/256/640, TAIL_BUDGET=24 in Capability). **Impact:** Eliminates host StackOverflowError as Haskell stack overflow, preserves cloneMyStack#/delimited continuations, and delivers near-native C2/Graal JIT throughput. | `jvm/rts/src/ghcjvm/rts/Fiber.java`, `jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java`, `jvm/rts/src/ghcjvm/rts/Dispatcher.java`, `jvm/rts/src/ghcjvm/rts/Capability.java`, `jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`, `docs/adr/0002-explicit-semantic-stack.md`, `docs/adr/0012-dispatcher-execution-abi.md` | `INV-STACK-001`, `INV-STACK-002`, `INV-STACK-003`, `INV-STACK-004`, `INV-STACK-005`, `ADR-0002`, `ADR-0012` | `SHIPPED` |
| `MOD-014` | JVM Codegen & RTS | **VarHandle + RtsLock Thunks, Blackholes, STM & L4 Revert (ADR-0013)** | Sealed Thunk (UNEVALUATED=0 -> BLACKHOLE=1 -> INDIRECTION=2) and generic Con.* carriers using lock-free uncontended VarHandle claim/publish plus RtsLock-serialized contended publish/waiter-link/drain/revert (ADR-0013 L1-L5, L6 optional), deterministic <<loop>>, and L4 token-checked owner-death revert on async throwTo. **Impact:** Full Haskell concurrency/laziness semantics without Java Thread.interrupt or <clinit> CAF failure stickiness. | `jvm/rts/src/ghcjvm/rts/Thunk.java`, `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `jvm/rts/src/ghcjvm/rts/Con.java`, `jvm/rts/src/ghcjvm/rts/Info.java`, `jvm/rts/src/ghcjvm/rts/CafRegistry.java`, `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md` | `INV-RTS-001`, `INV-RTS-002`, `INV-RTS-003`, `INV-RTS-004`, `ADR-0013` | `SHIPPED` |
| `MOD-015` | JVM Codegen & RTS | **Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation (ADR-0031)** | Loads transient candidate SCCs via lookup.defineHiddenClassWithClassData(bytes, casClassData, false) (initialize=false, omitting ClassOption.STRONG) and sandboxed CasLinkBootstrap CONSTANT_Dynamic resolution after Loader.check verification. **Impact:** C2/Graal constant-folds cross-SCC calls during hot evaluation while discarded candidates unload under GC with zero Metaspace growth. | `jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, `jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java`, `docs/adr/0031-cas-condy-hidden-class-linking.md` | `INV-COMP-005`, `INV-HEAP-005`, `ADR-0031` | `SHIPPED` |
| `MOD-016` | JVM Codegen & RTS | **JDK 25 Foreign Function & Memory (FFM) Native Boundary & Nix-Only Provisioning** | Standard JDK 25 FFM downcalls/upcalls with explicit NativeSegment ownership, root registration, and pinned Nix flake library provisioning (including iohk-nix crypto overlay for libsodium/secp256k1/blst). **Impact:** Zero JNI/Unsafe requirement for ordinary C FFI; deterministic lifetime enforcement and reproducible native dependencies. | `jvm/rts/src/ghcjvm/rts/NativeBootstrap.java`, `jvm/rts/src/ghcjvm/rts/NativeSegment.java`, `jvm/rts/native/ghcjvm_launcher.c`, `flake.nix`, `docs/adr/0005-native-ffi-profile-through-standard-ffm.md` | `INV-FFI-001`, `INV-FFI-002`, `INV-FFI-003`, `INV-FFI-004`, `ADR-0005` | `SHIPPED` |
| `MOD-017` | LLVM Bitcode & GOT | **Pure-Haskell Binary LLVM Bitcode Writer (.bc, Zero .ll Text)** | Replaces GHC.CmmToLlvm ASCII .ll pretty-printing with direct binary LLVM bitstream emission, whole-module canonical prototype unification (LlvmProtoTable), cast elimination (zero spurious ptrtoint/inttoptr), and fastcc structured SSA lowering (ADR-0033). **Impact:** Eliminates multi-MB .ll text I/O and LLVM textual-syntax churn; unlocks LLVM SCEV, LoopVectorize, Inliner, and ThinLTO. | `native-hs/llvm/LlvmBitcodeWriter.hs`, `native-hs/llvm/LlvmProtoTable.hs`, `native-hs/llvm/LlvmCastEliminator.hs`, `native-hs/llvm/LlvmIrQualityAudit.hs`, `native-hs/llvm/CmmLlvmToBitcode.hs`, `native-hs/llvm/MstgLlvmDriver.hs`, `docs/adr/0033-llvm-fastcc-without-ghccc.md` | `INV-QUAL-002`, `ADR-0033` | `SHIPPED` |
| `MOD-018` | LLVM Bitcode & GOT | **Post-TNTC Split Info Tables & GOT-Indexed InfoId Dispatch** | Abolishes Tables-Next-To-Code (TNTC) in favor of packed 64-bit closure headers (infoId << 32 | conTag << 8 | kind), pure-instruction .text, __ghc_entry_got[infoId] indirect entry, and cold .rodata __ghc_info_table[infoId]. **Impact:** XOM, ARM64 PAC/BTI, Windows CFG, Thumb-2, and Mach-O -dead_strip clean; enables < 0.5 ms atomic 8-byte GOT hot-swap and DAP breakpoints. | `native-hs/codegen/GotInfoLayout.hs`, `native-hs/codegen/GotInfoLlvmEmitter.hs`, `native-hs/codegen/GotInfoMachOPatcher.hs`, `docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md` | `INV-QUAL-002` | `SHIPPED` |
| `MOD-019` | Direct Native NCG & Images | **Direct Mach-O, ELF64, PE32+ & ELF32 Binary Image Writers (Zero as/ld)** | Pure-Haskell CodeAtom.linkReachable linker and direct executable/object writers emitting Mach-O (with ad-hoc codesign), ELF64, PE32+, ELF32, and DWARFv5 debug/unwind sections without external as or ld subprocesses. **Impact:** Zero temp .s/.o files, built-in reachable-DAG dead-code elimination, and cross-platform native binary emission from any host. | `native-hs/codegen/CodeAtom.hs`, `native-hs/codegen/MachOWriter.hs`, `native-hs/codegen/ElfWriter.hs`, `native-hs/codegen/PeCoffWriter.hs`, `native-hs/codegen/Elf32Writer.hs`, `native-hs/codegen/DirectNativeCasStore.hs`, `native-hs/codegen/ImageWriterDwarfDebug.hs`, `native-hs/codegen/ImageWriterCodesign.hs` | `INV-COMP-006`, `INV-QUAL-002` | `SHIPPED` |
| `MOD-020` | Direct Native NCG & Images | **Multi-ISA Native Codegen Hardening (AArch64, x86_64, RISC-V, ARM32, PPC64, s390x)** | Direct binary instruction encoders and NCG lowering covering AArch64 (PAC/BTI, frame/unwind), x86_64, RISC-V 64, ARM32/Thumb-2, PowerPC64 ELFv2, and s390x with simulator oracles and external readobj/codesign verification. **Impact:** Broad 64-bit and 32-bit ISA coverage under one pure-Haskell CodeAtom pipeline. | `native-hs/codegen/AArch64NcgPacBti.hs`, `native-hs/codegen/AArch64NcgFrame.hs`, `native-hs/codegen/X86_64ImageEmit.hs`, `native-hs/codegen/Rv64ElfEmit.hs`, `native-hs/codegen/Arm32CodeGen.hs`, `native-hs/codegen/Ppc64Elf64Writer.hs`, `native-hs/codegen/S390xElf64Writer.hs` | `INV-QUAL-002`, `INV-QUAL-004` | `SHIPPED` |
| `MOD-021` | CoreCLR 10 & WasmGC | **Pure-Haskell CoreCLR 10 ECMA-335 CIL Emitter & NativeAOT Pipeline** | Lowers MSTG/JSTG directly to verified ECMA-335 .dll assemblies (CilDllWriter.hs, JstgToCil.hs, GhcClrRtsGen.hs) with ARM64 Volatile.Write publication barriers and NativeAOT ilc pipeline integration. **Impact:** Runs Haskell natively on .NET 10 RyuJIT and NativeAOT without dotnet/csc compile-time dependencies. | `native-hs/clr/CilDllWriter.hs`, `native-hs/clr/JstgToCil.hs`, `native-hs/clr/GhcClrRtsGen.hs`, `native-hs/clr/PeCliVerifier.hs`, `native-hs/clr/ClrIlcPipeline.hs` | `INV-COMP-001`, `INV-QUAL-002` | `QUALIFYING` |
| `MOD-022` | CoreCLR 10 & WasmGC | **WasmGC Binary Emitter & Zero-Table externref Host-VM FFI (ADR-0032)** | Emits WasmGC struct/array GC bytecode directly from MSTG with unified managed Host-VM FFI (HostVmFfiAst) and zero-table JavaScript externref interop verified by wasmtime compile. **Impact:** Managed-GC WebAssembly compilation sharing the exact MSTG 3.0 middle-end with JVM and CLR. | `native-hs/wasmgc/MstgToWasmGc.hs`, `native-hs/wasmgc/WasmGcBinaryWriter.hs`, `native-hs/wasmgc/WasmGcJsFfiLower.hs`, `native-hs/wasmgc/WasmGcExnDispatch.hs`, `native-hs/codegen/HostVmFfiAst.hs`, `docs/adr/0032-managed-host-vm-ffi.md` | `INV-QUAL-002`, `ADR-0032` | `QUALIFYING` |
| `MOD-023` | ghcd Daemon (LSP/DAP/MCP) | **Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp)** | One warm process owns the (H_sig, H_sem, H_mstg) store and .pkg-cas mmap, serving batch CLI (ghc --diagnostics=json), LSP 3.17 (zero .hie/hiedb), zero-deopt lazy/time-travel DAP (DapRuntimeGate), and agent-native MCP with speculative zero-disk WorkspaceEpoch overlays. **Impact:** Eliminates multi-GB HLS state duplication, JDWP whole-JVM deoptimization, and stateless agent bash-fork churn. | `native-hs/ghcd/GhcdMain.hs`, `native-hs/ghcd/LspServer.hs`, `native-hs/ghcd/GhcdDapEngine.hs`, `native-hs/ghcd/DapRuntimeGate.hs`, `native-hs/ghcd/GhcdMcpMain.hs`, `native-hs/ghcd/GhcdMcpEpoch.hs`, `native-hs/ghcd/GhcDiagnosticsJson.hs`, `jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java` | `INV-COMP-006`, `INV-HEAP-002`, `ADR-0019` | `SHIPPED` |
| `MOD-024` | CCS & JFR Profiling | **Cost-Centre Stacks (CCS), -prof Ways & Causal Laziness JFR Telemetry** | Stores lexicalCostCenterId on static Info descriptors (0 bytes per heap Thunk/Con), tracks Fiber.currentCostCenterId and activeThunkUpdateDepth across ThunkUpdate/Catch/Prompt frames, and emits C2-folded JFR ThunkForceEvent and SpaceLeakDetectedEvent diagnostics. **Impact:** Attributes laziness leaks to both lexical producer and forcing consumer at < 1% off-path overhead. | `jvm/rts/src/ghcjvm/rts/CostCentreStack.java`, `jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java`, `jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java` | `INV-STACK-002`, `INV-HEAP-001` | `SHIPPED` |
| `MOD-025` | ArtifactABI & Reproducibility | **Four-Layer Self-Describing ArtifactABI Stamps & Cross-Rebuild Reuse** | Splits ABI identity into abiWireSchemaHash, abiCallingAndClosureHash, abiRtsAndPrimopHash, and abiExportedInterfaceHash plus TargetProfileId and non-invalidating BackendPassEpoch (--reuse-abi / --regen-codegen). **Impact:** Eliminates whole-world rebuilds when compiler binaries change without ABI changes; regenerates only CodeAtoms on pass-epoch bumps. | `native-hs/mstg/ArtifactAbi.hs`, `native-hs/mstg/AbiReusePlanner.hs` | `INV-COMP-003`, `I-063` | `SHIPPED` |
| `MOD-026` | Upstream Testsuite & Oracles | **Identical Upstream runtests.py target_wrapper & 10,796-Test Pixel Matrix** | Drives unmodified upstream GHC 9.14 testsuite/ through runtests.py --config target_wrapper across all canonical variants, recording per-test longitudinal pixel status with pinned catalog_sha256. **Impact:** Direct apples-to-apples compatibility measurement against Stock GHC 9.14 across 10,796 tests. | `scripts/run_upstream_runtests.py`, `scripts/testsuite_pixel_matrix.py`, `docs/reports/testsuite-pixel-normal.json` | `INV-TEST-001`, `INV-TEST-003` | `QUALIFYING` |
| `MOD-027` | Upstream Testsuite & Oracles | **INV-TEST-004 Same-Source Benchmark Provenance & Anomaly Auditor (A1-A7)** | Enforces SHA-256 identical .hs source provenance, byte-identical stdout, seeded-input canary checks, and automated anomaly auditing (A1-A7) rejecting hand-coded target benchmark kernels from dashboard ingestion. **Impact:** Guarantees every head-to-head performance ratio compares genuine end-to-end compilation of the same Haskell source. | `scripts/ingest_wave_results.py`, `scripts/audit_perf_dashboard.py`, `scripts/perf_dashboard.py`, `docs/reports/perf-history.json` | `INV-TEST-001`, `INV-TEST-002`, `INV-TEST-004` | `SHIPPED` |
| `MOD-028` | Distribution & Tooling | **Flag-Sprawl Governance & Standalone Toolchain Cleanup** | Tracks all 383 flags/env/sysprops in flag-sprawl-registry.json (46 keep-user, 80 keep-diagnostic, 42 retire-commit-default, 215 retire-dead) and actively progresses multi-platform release packaging (.deb/APT, .rpm/DNF, ghcup, Nix/OCI) and Alpha.1 liblink cleanup. **Impact:** Prevents experimental flag accretion while moving release-distribution (75% prod) and flagship-apps (10% full upstream across 9 apps; 10/10 probes done) toward production. | `docs/reports/flag-sprawl-registry.json`, `docs/reports/flagship-apps-status.json`, `scripts/verify_release_pipeline.py`, `scripts/run_flagship_apps_matrix.py`, `scripts/run_stackage_matrix.py` | `INV-QUAL-006`, `INV-TEST-005` | `IN_PROGRESS` |
| `MOD-029` | Dashboard Cockpit | **Unified 7-Page Self-Contained HTML Cockpit & Fail-Closed Consistency Gate** | Standardized light/dark cockpit chrome (dashboard_chrome.py), canonical variant registry (compiler_variants.py), external node --check JS validation (check_dashboard_js.py), and cross-panel consistency auditing (check_all_dashboards.py). **Impact:** Zero external CDN dependencies, mechanical prevention of template/JS/math regressions, and honest track reporting. | `scripts/dashboard_chrome.py`, `scripts/compiler_variants.py`, `scripts/check_dashboard_js.py`, `scripts/check_all_dashboards.py`, `scripts/refresh_all_dashboards.py`, `scripts/render_project_dashboard.py`, `scripts/render_estimation_dashboard.py`, `scripts/render_flagship_dashboard.py`, `scripts/render_stackage_dashboard.py` | `INV-TEST-005`, `INV-QUAL-002` | `SHIPPED` |
| `MOD-030` | Frontend & CPP | **Dependent Haskell Add-On Track (Isolated Off master)** | Experimental Dependent Haskell branch developed strictly off master to keep core stable-ghc-ng-9.14 compatibility and upstream rebase surface clean. **Impact:** Zero risk to stable-ghc-ng-9.14 release stability while preserving forward research velocity. | `docs/reports/project-tracks.json` | `INV-COMP-003`, `INV-TEST-005` | `ISOLATED` |

<a id="chapter-2"></a>
## Chapter 2 — Warm Frontend, Zero-Temp-File Pipeline, NativeHsCpp & mmap .pkg-cas

Stock `ghc -O2 -c` and `cabal build` spend a substantial share of wall-clock compile time *outside* typechecking, optimization, and codegen. As audited in `docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`, five distinct I/O and subprocess taxes compound on real workspaces — especially on macOS APFS and Nix-store environments with 100+ package-db directories. `ghc-ng` retires all five through one zero-temp-file, zero-subprocess, `mmap`-backed frontend pipeline.

### 2.1 Retiring the Five Stock GHC Compile-Time Taxes

| Stock GHC Cost Center | Asymptotic / Operational Bottleneck | `ghc-ng` Replacement |
|---|---|---|
| **`GHC.Unit.Finder` probing** | `O(N_search_dirs × M_imports)` `stat`/`open` probes for `.hi`, `.dyn_hi`, `.hi-boot`, `.o`, `.dyn_o` across 100+ Nix unit dirs. | Single `UnitId -> .pkg-cas` map held in memory; `O(1)` SwissTable symbol lookup inside one `mmap`ed file per depended-upon unit. |
| **Eager `GHC.Iface.Binary`** | Deserializes entire transitive `.hi` files into boxed heap closures even when a module calls 2 functions from `Data.Map`. | Tiered lazy `.pkg-cas` Section 4: faults only a 64-byte per-`DeclSCC` header + compact `TypeBlobSlice` (40–120 B); decodes `UnfoldingBlobSlice` only when the inliner selects it. |
| **External `cc -E` / `/tmp` sprawl** | Spawns `clang -E -traditional`, writes `/tmp/ghc<pid>_0/*.hscpp`, `*_stub.c`, `.ll`, `.bc`, `.s`, `.o`, `.dyn_o`. | In-memory `NativeHsCpp` + `NativeUnlit` + direct binary writers (`ClassFileWriter`, `LlvmBitcodeWriter`, `MachOWriter`/`ElfWriter`/`PeCoffWriter`) verified under poisoned `PATH=""`. |
| **`-dynamic-too` double pipeline** | Compiles every module twice (`.o` + `.dyn_o`, `.hi` + `.dyn_hi`) solely so `iserv`/`GHCi` can `dlopen` host code for Template Haskell. | `-dynamic-too` accepted as a zero-cost compatibility no-op (`PureTH` + weak hidden classes + PIC `__ghc_entry_got[infoId]`). |
| **Monolithic `.hi` cascades** | Conflates signatures, instances, `IdInfo`, unfoldings, and compiler binary hash into one module-level fingerprint. | Four-layer `ArtifactAbi` + per-`DeclSCC` `(H_sig, H_sem, H_mstg)` early cutoff (`0` downstream recompiles on unreferenced sibling edits). |

### 2.2 In-Memory `NativeHsCpp` & `NativeUnlit`

External C preprocessors introduce platform drift (GNU `cpp` vs Apple `clang -E -traditional`), process-fork latency (8–25 ms per spawn under macOS EndpointSecurity/AMFI), and temporary `.hscpp` files on disk. `ghc-ng` replaces them with pure-Haskell in-memory preprocessing:

- **`native-hs/frontend-tools/NativeHsCpp.hs`** implements Haskell's `-traditional` CPP dialect directly over in-memory byte streams, honoring `{-# LANGUAGE CPP #-}`, macro expansion, `#if`/`#elif`/`#else`/`#endif` conditionals, and `#line` / `{-# LINE #-}` coordinate rewrites without ever touching `/tmp`.
- **`native-hs/frontend-tools/NativeUnlit.hs`** strips Bird-track (`>`) and LaTeX (`\begin{code}`) literate Haskell in memory with exact line-number preservation.
- **`native-hs/frontend-tools/HsCppCacheKey.hs`** computes deterministic preprocessor cache keys incorporating active macro definitions and include digests, while per-chunk macro dependency masks in `native-hs/ghcd/GreenCst.hs` ensure that editing a `#define` invalidates *only* the chunks whose token stream depends on that macro (even when those chunks' raw bytes did not change).

### 2.3 Incremental Layout-Checkpointed Green CST (`GreenCst`)

Haskell's offside rule (`where`/`let`/`do`/`of`), nested block comments (`{- ... -}` vs `{-# INLINE #-}`), multiline strings, `\ ... \` string gaps, and opaque `[qq|...|]` QuasiQuote islands make naive line- or column-0-based chunking unsound. `native-hs/ghcd/GreenCst.hs` solves this with **module-root indentation-aware block chunking**:

1. **Module-root layout anchor:** The scanner recovers the module header first (`module M ... where` or explicit `{ ; }` braces) and anchors chunk boundaries to the module body's top-level layout column (or brace-depth-0 `;` separators).
2. **Normative lexer mode stack:** Tracks nested block comments, pragmas (`{-# LINE #-}` / `{-# COLUMN #-}` recorded as span rewrites), string gaps, and QuasiQuote islands so layout is suspended accurately inside lexical islands.
3. **`FlatInfixChain` green nodes:** Operator expressions, patterns, and types parse into flat unresolved chains; fixity re-association runs post-rename against `(imported ∪ local) FixityEnv` (which is hashed into `H_sig`), so changing an operator's fixity re-associates only affected spines without re-lexing the file.
4. **Typed error recovery:** Incomplete edits produce immutable `ExprHole`, `TypeHole`, `PatHole`, or single-chunk `DeclErrorStub` nodes while 99% of unchanged subtrees stay structurally shared across epochs (`O(1)` clone on edit, 1–3 chunks re-lexed per keystroke).

### 2.4 Abolition of `-dynamic-too` Double Compilation

Upstream GHC's `-dynamic-too` exists almost exclusively because `iserv` and `GHCi` load host code via `dlopen`, forcing batch builds to pay nearly 2× backend CPU and disk I/O for `.dyn_o` and `.dyn_hi`. In `ghc-ng`, verified by `native-hs/mstg/PkgCasDynamicTooCheck.hs`:

- Pure Template Haskell splices run in-process via `PureTH` on `BCOv2` (Chapter 4) — zero `iserv`, zero `dlopen`.
- Hot evaluation and privileged plugins run as weak hidden classes inside `CasHotEvalWorker` (Chapter 6) — never host `.dyn_o`.
- Native `CodeAtom`s dispatch through position-independent `__ghc_entry_got[infoId]` tables (Chapter 7), which are simultaneously valid for static PIE executables and shared libraries.

Consequently, `-dynamic-too` is accepted on the CLI as a zero-cost compatibility no-op, emitting one unified artifact set per compilation.

### 2.5 Zero-Copy `mmap` `.pkg-cas` v1 Layout

Prebuilt units ship as a single `mmap`-able **`.pkg-cas`** (Package Interface & Atom Pack) file implemented in `native-hs/mstg/PkgCasFormat.hs`, `native-hs/mstg/PkgCasReader.hs`, and `native-hs/mstg/PkgCasWriter.hs`. Its normative binary layout (`docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`) consists of:

- **Fixed `Header` (128 B) + `AuthPrefix` (64 B) + `TOC`:** Versioned magic, `ArtifactAbi` stamp, content root digest, and section directory.
- **Section 1 — Interned UTF-8 String, Module & Re-Export Pool:** Deduplicated symbol names and module tables mapped read-only with zero heap allocation.
- **Section 2 — SwissTable Symbol & Module Hash Index:** `O(1)` open-addressed lookup from `(ModIdx, OccName)` to `DeclSCC` slot with zero filesystem probes.
- **Section 3 — Coherence & Rewrite Index:** Compact indexed tables for class instances, type/data family instances, `RULES`, and `COMPLETE` pragmas.
- **Section 4 — Lazy Per-`DeclSCC` Interface Table:** Fixed 64-byte records storing `H_sig`, `H_sem`, `H_mstg`, `TypeBlobSlice`, `UnfoldingBlobSlice` (`.bcore`), and `SrcSpanSlice`. Unreferenced functions cost zero I/O beyond their index slot.
- **Section 5 — Target `CodeAtom` / Bytecode Arena** plus optional cold TOC sections (`"DOCS"` for zero-`.haddock` LSP hover, `"HDRS"`, `"LINK"`, `"BKPK"`).

<a id="chapter-3"></a>
## Chapter 3 — Declaration-Level SCCs (DeclSCC) & Two-Tier Content-Addressed Compilation

Legacy GHC treats `.hs` files as the atomic unit of dependency scheduling, interface fingerprinting, and recompilation. That file-granular coupling is the root cause of `.hs-boot` boilerplate, god-module serial bottlenecks under `-jN`, and whole-module `.hi` invalidation cascades. `ghc-ng` dissolves file boundaries into **minimal Tarjan Declaration-Level Strongly Connected Components (`DeclSCC`)** backed by a **two-tier content-addressed store (CAS)** and **bit-for-bit `-j1 == -j8` determinism**.

### 3.1 Four Disjoint Identifiers: `SymId`, `H_sig`, `H_sem`, and `H_mstg`

A critical architectural invariant documented in `docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md` (§0) and `docs/architecture/CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md` (§4) is that symbol identity and content hashes serve **disjoint roles** and are never conflated:

1. **`SymId = (UnitIdHash, ModSymIdx, NameSpaceTag, OccStrIdx)` — Stable Symbol Identity:** Key for IDE inverted indices (`DefKey` in `SymbolSidecar`). Independent of content hashes so go-to-definition and reference graphs survive edits to a declaration's body or signature.
2. **`H_sig` — Interface Early-Cutoff Firewall (`native-hs/ghcd/IncrementalChecker.hs`, `native-hs/mstg/PkgCasWriter.hs`):** Hashes a declaration's exported signature, fully elaborated kind and `forall` binder visibilities (`Specified` vs `Inferred` — load-bearing for `TypeApplications`), `FixityEnv` entries, and `TyCon`/`Class` headers. When a callee's RHS body changes but its `H_sig` is unchanged, **callers are not re-typechecked**.
3. **`H_sem` — Transitive Pre-Inlining Core Merkle Hash (`native-hs/mstg/CoreSemHasher.hs`):** Computed over α-normalized De Bruijn `Core` SCCs with `SourceNote` ticks stripped into a sidecar `SymbolDictionary`. External references embed callees' `H_sem` transitively (`encVarRef`). Keys `CoreSemCache` (`native-hs/mstg/CoreSemCache.hs`) entries (`OptFacts`, unfoldings, `PropertyReceipt`s) and `PureTH` splice results.
4. **`H_mstg` — Post-`MstgOpt` Backend Codegen Hash (`jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java`, `jvm/compiler/src/ghcjvm/compiler/cas/TyConHasher.java`):** Computed over post-optimization minimal Tarjan SCCs with scoped De Bruijn local binders, `ExtRef(H_dep, projIdx)` cross-SCC edges, and **1D Weisfeiler-Lehman (WL) partition-refinement tie-breaking** (`SelfEdge` sentinel + canonical `MutualRef(0..k-1)` ordering) for symmetric mutual recursion (`evenN`/`oddN`). ADTs hash structurally with opt-in `NominalTag` salts so distinct domain `newtype`s (`Usd` vs `Eur`) never alias.

### 3.2 `.hs-Boot`-Free Mutual Recursion & Signature Cut-Point Parallelism

`native-hs/declscc/DeclSccGraph.hs` and `native-hs/declscc/WorkStealingDriver.hs` lift SCC granularity all the way to top-level surface declarations across an entire unit:

- **Wave 1 (Unit-Wide Header Checking & Sealed `InstanceEnv`):** All `data`/`newtype`/`type`/`class`/type-family headers and `instance` heads across every file in the unit form `TypeDeclSCC`s (`typeSccGraph`). They are checked once per epoch and sealed into a deterministic, immutable `InstanceEnv` so typeclass coherence never depends on worker scheduling order.
- **Wave 1b (Iterative `PureTH` Splice Staging):** Top-level splices evaluate their minimal `spliceCone` in-process via `PureTH` (Chapter 4), materialize synthesized declarations, and re-seal Wave 1 before value checking begins.
- **Wave 2 (Value `DeclSCC` Work-Stealing with Signature Cut-Points):** Value checking runs over `valueGraphCut`, dropping the `caller -> callee` edge whenever the callee carries a valid top-level signature cut-point (zero `PartialTypeSignatures` wildcards and fully elaborated `Specified`/`Inferred` `forall` visibilities). Callers typecheck concurrently with callees' RHS bodies across all CPU cores, joining on `H_sem` unfolding summaries only at `Core2Core` inlining time. Unannotated bindings retain inferred-type DAG edges (`valueGraphFull`).
- **Eliminating `.hs-boot`:** Cross-file type cycles (`A.T <-> B.U`) and cross-file value cycles (`A.f <-> B.g`) simply form ordinary multi-file Tarjan `DeclSCC`s. Legacy `.hs-boot` files and `{-# SOURCE #-}` pragmas degrade to optional signature assertions for unmodified upstream packages.

On the 207-module `native-hs` qualification corpus (`docs/reports/cas-boot207-qualification.json`), `DeclSccGraph` proves acyclic module layering and hashing invariance (`scc_count == module_count == 207`, `cyclic_sccs == []`, max DAG depth 7, 550 intra-slice edges, `0` `.hs-boot` files), passing `207/207` comment-invariance, `207/207` whitespace-invariance, `4/4` α-equivalence invariance, and `4/4` semantic-change sensitivity checks with exact two-pass `H_sem`/`H_mstg` determinism. Cross-file mutual-recursion cycle resolution without `.hs-boot` is verified separately by the `DeclSCC` topological frontend suite (`998/998` checks green across 6 targets, recorded in `docs/reports/project-tracks.json`).

### 3.3 CAS Lookup & Dependency Flow

> **Figure 3.1 (DeclSCC & Two-Tier CAS):** Unit `DeclSCC` Graph (Wave 1 seal / Wave 1b `PureTH` / Wave 2 cut-point parallel) -> `H_sig` firewall (0 caller re-TC) -> `H_sem` Core Merkle (`CoreSemCache`) -> `H_mstg` post-`MstgOpt` (Tarjan + 1D WL) -> `mmap` `.pkg-cas` v1/v2 (`-j1 == -j8` deterministic, Bloom/SLSA/Dict/Quorum sync).

### 3.4 Bit-for-Bit `-j1 == -j8` Determinism & Four-Layer `ArtifactAbi`

Parallel compilation in stock GHC can perturb `Unique` allocation order across worker threads. `ghc-ng` enforces strict `-j1 == -j8` bit-for-bit determinism (`native-hs/declscc/DeclSccReproWaves.hs`, `native-hs/declscc/DeclSccAbiCasStore.hs`) via three mechanisms:

1. **Scoped De Bruijn numbering** replaces ambient `UniqSupply` counters inside canonicalized `H_sem` and `H_mstg` representations.
2. **Deterministic canonical SCC ordering** (UTF-8 binder keys + 1D WL refinement) ensures identical emission order regardless of which thread completes a `DeclSCC` first.
3. **Four-layer `ArtifactAbi` stamps (`native-hs/mstg/ArtifactAbi.hs`, `native-hs/mstg/AbiReusePlanner.hs`):** Separates `abiWireSchemaHash`, `abiCallingAndClosureHash`, `abiRtsAndPrimopHash`, and `abiExportedInterfaceHash` plus `TargetProfileId` and a non-invalidating `BackendPassEpoch`. Rebuilding the compiler binary without changing the four ABI layers reuses cached artifacts (`--reuse-abi`), while bumping only `BackendPassEpoch` regenerates backend `CodeAtom`s directly from cached `H_mstg` (`--regen-codegen`) without re-running the frontend.

### 3.5 `.pkg-cas` v2: Distributed CAS, Merkle Sync, SLSA Provenance & Quorum Trust

Building on `.pkg-cas` v1's local `mmap` format, `.pkg-cas` v2 extends content-addressed compilation across teams, CI farms, and offline replicas through four verified slices:

- **Slice 15 — Bloom Batch Delta Negotiation & Signed GC (`native-hs/mstg/PkgCasSlice15.hs`):** Local caches transmit a compact Bloom pre-screen (`buildLocalFilter`) so remote CAS indexes return the exact missing-object batch delta in one round trip (`negotiateMissingBatch`) with zero false negatives, paired with signed epoch-stamped mark-sweep GC and tombstone compaction.
- **Slice 16 — Self-Healing Mirrors & SLSA/in-toto Provenance (`native-hs/mstg/PkgCasSlice16.hs`):** Corrupt or missing blobs detected by SHA-256 mismatch heal automatically from ordered mirror lists (`healCasStoreFromMirrors`), streaming-verifying each object and its Merkle closure inclusion against the pinned epoch root before atomic commit, accompanied by canonical SLSA/in-toto attestations.
- **Slice 17 — Trained-Dictionary Framed Compression (`native-hs/mstg/PkgCasSlice17.hs`):** Deterministically trains a shared token dictionary over Boot-207 binary snapshots (`trainCanonicalDict`, pinned by `dict_sha256`), applying LZ77 + canonical Huffman framing (`encodeCompressedCas` / `decodeCompressedCas`) while preserving pre-compression MSTG SHA-256 addressing and anti-zip-bomb fuzz hardening.
- **Slice 18 — `K`-of-`N` Quorum Release Trust & Rollback Gate (`native-hs/mstg/PkgCasSlice18.hs`):** Verifies release trust roots over sorted unique signer IDs (failing closed on unsorted order `s18-order`, duplicate replay `s18-dup`, unknown member `s18-member`, bad signature `s18-sig`, or insufficient quorum `s18-quorum`), propagating signed CRLs across offline replicas with a zero-downgrade rollback gate.

<a id="chapter-4"></a>
## Chapter 4 — PureTH: Hermetic IO-Free Template Haskell (Zero iserv)

In stock GHC, Template Haskell (`-XTemplateHaskell`) requires either linking the compiler against dynamic host libraries (`-dynamic-too`) or spawning an external interpreter subprocess (`iserv` / `ghc-iserv`) over a fragile binary serialization pipe tied to exact GHC and `.so`/`.dylib` ABI layouts. Cross-compilation breaks whenever the target cannot execute host `iserv` binaries, incremental builds suffer from opaque `qRunIO` side effects, and sandboxing untrusted packages is nearly impossible.

`ghc-ng` solves this with **`PureTH`** — a hermetic, IO-free, in-process Template Haskell evaluator running on the deterministic `BCOv2` bytecode engine, eliminating `iserv` on all pure splices and deriving macros across every target backend.

### 4.1 In-Process Evaluation on `BCOv2` (Zero `iserv`)

Rather than compiling splice dependencies to native `.dyn_o` and executing them in an external `iserv` process, `PureTH` evaluates splices directly inside the compiler/daemon process:

- **Minimal splice cone extraction:** `native-hs/declscc/DeclSccGraph.hs` (`spliceCone`) computes the exact transitive `DeclSCC` cone required by a top-level `$(...)` or typed `$$(...)` splice — never forcing whole-module compilation of unrelated siblings.
- **Target-independent `BCOv2` execution:** `native-hs/mstg/PureThAst.hs` and `native-hs/mstg/PureThBcoV2Eval.hs` lower the splice cone onto the fuel-bounded (`ecFuel`) deterministic bytecode interpreter `native-hs/codegen/BcoV2Interp.hs`. Because `BCOv2` runs in-process over canonical `MSTG`/Core values, the exact same splice executes identically whether the target backend is `temurin-jar`, `graal-jar`, `ghc-ng-ncg`, `ghc-ng-llvm`, CoreCLR 10, or WasmGC (`native-hs/mstg/PureThCrossTarget.hs`).
- **Wave 1b staging in `ghcd`:** During incremental compilation and LSP editing (`docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md` §3.2), top-level splices evaluate against Wave-1-sealed headers, materialize synthesized `TyCon`/`Instance`/value declarations, and re-seal Wave 1 within a bounded fixpoint limit (`[Design Spec: default 3 rounds]`) before Wave 2 value typechecking starts.

### 4.2 Fail-Closed Hermetic Impurity Gate (`PureThImpurityGate`)

Reproducibility (`I-063`) and speculative agent/IDE evaluation require a strict mathematical boundary between pure metaprogramming and arbitrary host I/O. `native-hs/mstg/PureThImpurityGate.hs` enforces a fail-closed purity contract both **statically** (AST walk over `Exp`/`Dec`/`Pat`/`Type` and quote bodies) and **dynamically** (`checkEvalTrace` over primops and services observed on `BCOv2`):

- **Allowed pure `Q` operations:** AST construction (`Exp`, `Dec`, `Type`, `Pat`), fresh name generation (`newName`, deterministically seeded from the splice's `DeclSCC` address), pure reification (`reify`, `reifyInstances`, `reifyFixity`, `reifyConStrictness`) against the sealed Wave-1 environment, and deterministic deriving helpers (`deriveJSONWith`, `makeLenses`, `makePrisms`, `makeClassy`, verified in `docs/reports/pureth-corpus-qualification.json`).
- **Refused impure categories (15 explicit `ImpurityCategory` constructors, fail-closed):** `CatRunIO`, `CatFileIO`, `CatDirIO`, `CatEnvIO`, `CatClockIO`, `CatNetworkIO`, `CatProcessIO`, `CatForeignPtr`, `CatStorable`, `CatWordSizeProbe`, `CatEndiannessProbe`, `CatSystemInfo`, `CatForeignImport`, `CatIservRpc`, and `CatUnsafePerform`. Any violation fails closed with a structured `ImpurityDiagnosis` carrying `(line, col, category, symbol, remediation)`.
- **Explicit IO-TH boundary:** Legacy packages that genuinely require `runIO` (e.g., `file-embed` reading build assets or git-rev probes) are isolated behind an explicit, auditable IO-TH fallback boundary rather than silently weakening hermetic caching for the majority of splices (`[Design Estimate: 95%+ of ecosystem TH splices, e.g. aeson/lens deriving]`) that are purely syntactic.

### 4.3 Content-Addressed Splice Caching (`PureThCasCache`)

Because `PureTH` splices are pure functions of their AST and reified type environment, `native-hs/mstg/PureThCasCache.hs` caches expanded declarations in `SpliceCache` keyed by a pair of hex SHA-256 digests (`CasKey`, computed via `MstgCasHasher.hashRaw`):

```haskell
data CasKey = CasKey
  { ckExprHash :: String  -- hex SHA-256 of canonical renderExp e
  , ckEnvHash  :: String  -- hex SHA-256 of canonical renderEnv (sliceEnv e env)
  }
```

- **Scoped environment slicing (`sliceEnv`):** `sliceEnv` restricts `ReifyEnv` strictly to `TyCon`s, classes, variables, and data constructors mentioned in the splice expression. Editing comments, formatting, or unrelated declarations outside `spliceCone` leaves both `ckExprHash` and `ckEnvHash` unchanged, serving cached splice output directly (`[Design Target: sub-millisecond cache hit]`).
- **Cross-target sharing:** Because `CasKey` is independent of target ABI, a splice expanded during a `ghc-ng-ncg` build hits the exact same cache entry when cross-compiling to `temurin-jar`, CoreCLR 10, or WasmGC.
- **IDE & Agent safety:** In `ghcd --lsp` and `ghcd --mcp`, speculative agent patches automatically run through `PureThImpurityGate` with zero disk writes (`0 B` overlay policy), guaranteeing an unreviewed splice can never mutate the workspace or exfiltrate credentials.

<a id="chapter-5"></a>
## Chapter 5 — Resumable IRs (Freeze/Thaw) & MSTG 3.0 Optimization Pipeline

In stock GHC, internal intermediate representations (`Core`, `STG`, `Unarised STG`, `Cmm`) are write-only debug dumps: pretty-printed output strips `Unique` namespaces, `IdInfo`, `TyCon`/`DataCon` layouts, and coercions, and GHC cannot parse back its own `-ddump-cmm`. Meanwhile, `Cmm` commits irreversibly to an unmanaged CPS register-transfer machine (`Sp`/`Hp` bump nursery, raw tagged `StgClosure*` pointers, `TNTC`) that actively fights managed VMs and modern LLVM optimizers.

`ghc-ng` introduces two tightly coupled foundations: **Resumable, Losslessly Round-Trippable IRs (`Freeze`/`Thaw`)** and **`MSTG 3.0` (Managed STG)** as the unified multi-target optimization hub.

### 5.1 Resumable IRs (`Freeze`/`Thaw`) & Three Non-Negotiable Laws

As specified in `docs/architecture/RESUMABLE-ROUNDTRIPPABLE-IRS.md` and implemented in `native-hs/mstg/MstgCodec.hs`, `native-hs/mstg/MstgLint.hs`, and `native-hs/mstg/ResumableIrPipeMain.hs`, every major IR seam (`Core`, `STG`, `USTG`, `MSTG`, `Cmm`, `Bitcode`) separates cross-IR lowering morphisms (`IR_k -> IR_{k+1}`) from composable endomorphic `opt :: IR_k -> IR_k` pass pipelines while keeping the monolithic in-memory fast path zero-overhead.

To avoid the drift that doomed GHC 7.8's *External Core*, every seam uses **one canonical AST** with a single derived `Freeze`/`Thaw` codec projecting to both compact binary frames (`.bcore`, `.bstg`, `.bmstg`, `.bcmm`) and deterministic human-readable text/S-expr/JSON for golden tests and delta-debugging (`ghc-reduce`). Every resumable seam obeys three mechanically checked laws:

1. **Law 1 — Round-Trip Identity:** `thaw(freeze(ir)) === ir` and `freeze(thaw(bytes)) === bytes`, preserving every `IdInfo` (`DemandSig`, `CprSig`, `Arity`, `OneShotInfo`, `TagSig`, `CafInfo`), `TyCon`/`DataCon` layout, and foreign stub across all 207 `boot-archive` modules.
2. **Law 2 — Pipeline Commutation:** Monolithic `ghc -O2 -c M.hs` emits **byte-identical** `.class` / `.dll` / `.bc` / `.o` artifacts to breaking the pipeline across `stdin | stdout` Unix pipes (`ghc --emit-mstg - M.hs | ghc -x mstg --opt-mstg=... - | ghc -x mstg -c -`).
3. **Law 3 — `O(N)` Seam Linter:** Every resumable phase opens and closes with a structural + representation verifier (`-dcore-lint`, `-dstg-lint`, `-dmstg-lint` via `native-hs/mstg/MstgLint.hs`) so corrupt or fuzzed IR fails closed with a source-spanned diagnostic rather than panicking codegen (`INV-QUAL-002`, `INV-QUAL-003`).

### 5.2 Why `MSTG 3.0` Replaces `Cmm` as the Managed & Multi-Target Hub

As formalized in `docs/architecture/MSTG-MANAGED-STG-RATIONALE.md` and `docs/adr/0001-post-unarise-jstg-seam.md` (`INV-COMP-001`, `INV-COMP-002`), the compiler forks cleanly after `unarise`:
- **`GHC.StgToCmm`** targets legacy unmanaged linear memory.
- **`GHC.StgToMstg`** (`native-hs/mstg/InTreeMstgPipeline.hs`, `native-hs/mstg/MstgAst.hs`) emits **`MSTG 3.0`**, a single closed algebraic IR (`MstgModule`) whose representation lanes (`Ref`, `Word64`, `Int64`, `Float32`, `Float64`, `Void`, `Addr`) carry zero JVM-specific assumptions.

Choosing **Managed STG (`MSTG`)** over a passive *Normalized STG* lets `native-hs/mstg/MstgOpt.hs` and `native-hs/mstg/MstgOptGeneral.hs` express five mid-level managed-runtime constructs once and share them across JVM, CoreCLR 10, WasmGC, and Phase-B LLVM:

1. **Structured Managed Workers (`ManagedDirectCall`, `PureRecCall`, `UnboxedReturn`):** Lowers the 51%–58% of eligible functions into direct typed-register calls with explicit recursion-depth (`maxDepth = 64`) and fuel-quantum (`--fuel <= 0`) bounce edges back to the `Fiber` stack (`INV-STACK-001..005`), plus first-class multi-lane unboxed returns (`$unboxed`) lowered to `ValueTuple<...>` on CLR, `Capability`-lane/Valhalla carriers on JVM, and multi-value returns on WasmGC/LLVM.
2. **Heap Lifecycle, Virtualization & TMC (`AllocSingleEntry`, `AllocSelector`, `SpeculativeEval`, `RegionVirtualCon`, `TmcLoop`):** Eliminates atomic blackhole overhead on one-shot thunks, scalarizes non-escaping `Maybe`/`Either`/`(,)` boxes across join points before host-JIT escape cliffs (HotSpot `BCEscapeAnalyzer`'s 150-byte limit), and rewrites strict list builders (`(++)`, `replicate`) into destination-passing `TmcLoop`s with release-freeze publication.
3. **Managed Slices & Strip-Mined SIMD (`ManagedSlice`, `SimdCountedLoop`):** Materializes block-local non-suspending slices (`Span<byte>` on CLR, hoisted `words[]`/`MemorySegment` on JVM) and strip-mines counted loops (`tile = targetProfile.simdTile`) so safe-point fuel checks hoist out of the inner loop, unlocking C2 `SuperWord`, Graal, RyuJIT `Vector128`/`Vector256`, and LLVM `LoopVectorize`.
4. **Explicit Memory-Model Publication Tags (`InitPlain`, `PublishConRef`, `PublishSharedRelease`):** Bridges the critical ARM64 difference between JVM (`JLS §17.5` `final` constructor-end `StoreStore` freeze) and CoreCLR (`ECMA-335` `initonly` emits no ARM64 `dmb ishst`), letting `ClassFileWriter.hs` elide redundant barriers while `CilDllWriter.hs` emits `Volatile.Write` (`stlr`) under `-N > 1`.
5. **Coalesced Safe-Point Allocation Accounting (`ChargeBytes`):** Hoists allocation-counter updates out of `<init>` constructors so host JIT escape analysis never aborts on allocation accounting.

### 5.3 General-Purpose Optimization Waves & Measured Trajectory

All optimization passes obey `INV-QUAL-006` (100% general-purpose algebraic rewrites — zero benchmark-name or constant special-casing) and `INV-TEST-004` (SHA-256 identical `.hs` source provenance). The table below is rendered live from `docs/reports/perf-history.json`, comparing the Pre-Wave-1 baseline against the latest measured wave:

| Metric (`INV-TEST-004` Same-Source `.hs`) | Pre-Wave-1 Baseline | Latest Measured Wave |
|---|---|---|
| Snapshot ID | `2026-11-09-pre-wave1` | `2026-11-29-post-wave43-darwin3` |
| Paired Tier 1-3 Cells | 33 | 34 |
| Temurin 25 Warm Geomean (vs Stock Native) | 67.89x | **1.46x** |
| Temurin 25 Tier 1 / Tier 2 / Tier 3 Warm | 32.85x / 68.94x / 144.79x | **0.72x** / 1.80x / 2.25x |
| GraalVM 25 Warm Geomean (Tier 1-3) | not measured | **1.47x** |
| Upstream NoFib Norm Geomean (Temurin / GraalVM) | baseline fast only | 11.00x (101/118) / 13.62x (101/118) |

<a id="chapter-6"></a>
## Chapter 6 — Codegen Deep Dive: JVM Bytecode & Explicit-Stack RTS (ghcjvm.rts.*)

The JVM backend (`temurin-jar` on Eclipse Temurin 25 and `graal-jar` on GraalVM 25) compiles Haskell `.hs` modules directly through `MSTG 3.0` into verified `.class` bytecode and deterministic `.jar` executables (`native-hs/codegen/ClassFileWriter.hs`, `native-hs/codegen/ExecutableJarAssembler.hs`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`) running on the pure-Java/FFM **`ghcjvm.rts.*`** runtime system.

### 6.1 Explicit Semantic `Fiber` Stack & Bounded Accelerators (`INV-STACK-001..005`)

In stock GHC, the RTS manages an explicit heap-allocated STG stack (`Sp`) so threads can suspend on MVars, capture delimited continuations (`cloneMyStack#`), grow stacks dynamically, and unwind cleanly under asynchronous exceptions. A naive JVM compiler that maps Haskell calls onto the Java call stack breaks all of these and turns Haskell recursion into unrecoverable `StackOverflowError`.

Per `docs/adr/0002-explicit-semantic-stack.md` and `docs/adr/0012-dispatcher-execution-abi.md`:

- **Explicit `Fiber` Stack (`jvm/rts/src/ghcjvm/rts/Fiber.java`, `jvm/rts/src/ghcjvm/rts/Dispatcher.java`):** All semantic frames — `ThunkUpdate`, `CatchFrame`, `MaskFrame`, `ApplyFrame`, `AtomicallyFrame`, `PromptFrame`/`CaptureFrame` (`jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`), and underflow frames — live on `Fiber`'s explicit stack arrays. At every semantic safe point, zero unique live Haskell state resides exclusively in Java locals or Java call frames (`INV-STACK-003`).
- **Bounded Direct-Call Accelerators (`INV-STACK-004`):** To achieve near-native JIT performance without sacrificing stack safety, eligible functions emit `$direct`, `$sdirect`, and `$jvmDirect` sibling entry points guarded by explicit per-kind Java-frame depth bounds:
  - `$jvmDirect` speculation: `MAX_JVM_DIRECT_DEPTH = 1024` and `JVM_DIRECT_QUANTUM = 4096` (`jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java`), keeping worker frames under 64 KB on a 1 MB carrier stack.
  - Per-kind `Fiber` direct bounds (`jvm/rts/src/ghcjvm/rts/Fiber.java`): `MAX_DIRECT_DEPTH = 24` (same-module direct calls), `MAX_APPLY_DIRECT_DEPTH = 256` (`Apply` direct-IO saturation chains), and `MAX_THUNK_DIRECT_DEPTH = 640` (inline `Thunk` force chains).
  - Direct tail-call budget: `TAIL_BUDGET = 24` default (`-Dghcjvm.codegen.tailBudget`, clamped to `16..32` in `jvm/rts/src/ghcjvm/rts/Capability.java`).
  - Whenever depth or fuel expires — or on a lazy thunk / allocation slow path / pending async exception — execution materializes its continuation onto `Fiber` and bounces cleanly to `Dispatcher`'s trampoline loop.

### 6.2 Heap Layout, `VarHandle` + `RtsLock` Thunk Protocol & `L4` Revert (`ADR-0013`)

Instead of generating a Java class per Haskell constructor (which explodes Metaspace and kills JIT inlining), `ghcjvm.rts.*` uses compact, sealed generic heap carriers:

- **Generic `Con.*` Carriers (`jvm/rts/src/ghcjvm/rts/Con.java`):** `Con.W1`, `Con.W2`, `Con.R1`, `Con.R2`, `Con.W1R1`, plus array fallback (`[Design Target: 16–24 B under -XX:+UseCompactObjectHeaders]`), paired with a shared static `Info` descriptor (`jvm/rts/src/ghcjvm/rts/Info.java`) carrying constructor tag, layout metadata, and zero-per-object `lexicalCostCenterId`.
- **`ADR-0013` Thunk & Blackhole Protocol (`jvm/rts/src/ghcjvm/rts/Thunk.java`, `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`):** Every multi-entry `Thunk` transitions through three explicit states — **`UNEVALUATED = 0` -> `BLACKHOLE = 1` -> `INDIRECTION = 2`** — governed by **`ADR-0013` laws `L1–L5` (`L6` optional)**:
  - **Lock-free uncontended claim & fast publish:** Entering an `UNEVALUATED` thunk claims it with a single `VarHandle` CAS (installing the owning `Fiber`), and uncontended publish completes via a single `setRelease` CAS while the slot still holds the bare claiming `Fiber` (structurally proving zero waiters exist), clearing captured free variables to prevent space leaks.
  - **`RtsLock`-serialized contended slow path:** On contention, a `ContendedBlackhole` is installed lazily and every waiter-affecting mutation (slow-path publish, waiter link/unlink, waiter drain, and revert) runs under `RtsLock.LOCK` so a publish can never orphan a concurrently parked waiter (`INV-RTS-004`, zero lost wakeups). Contending `Fiber`s park through `Fiber.park` (`WaitEdge.Kind.BLACK_HOLE`), never `LockSupport.park` on carrier threads (`INV-RTS-001`); self-reentry raises deterministic `<<loop>>`.
  - **Token-checked owner-death revert (`L4`):** When an asynchronous `throwTo` unwinds the evaluating `Fiber`, `ADR-0013` `L4` performs a token-checked revert under `RtsLock` back to `UNEVALUATED` and wakes parked waiters to re-enter (`INV-RTS-002`).
- **RTS-Owned CAFs (`jvm/rts/src/ghcjvm/rts/CafRegistry.java`):** Constant Applicative Forms are registered and updated by the RTS (`INV-RTS-003`), never via JVM `<clinit>`, eliminating sticky `ExceptionInInitializerError` poisoning if a CAF throws.

### 6.3 Explicit `Fiber` Stack, `Thunk` JMM & Hidden-Class State Architecture

> **Figure 6.1 (JVM RTS State Architecture):** Explicit `Fiber` Stack (`$jvmDirect` depth<=1024, per-kind `Fiber` bounds 24/256/640, `TAIL_BUDGET=24` -> `ThunkUpdate` / `Catch` / `Prompt` -> `Dispatcher.run()`) + `ADR-0013` (`L1–L5`, `L6` optional) Lock-Free Uncontended Claim + `RtsLock` Contended Thunk Lifecycle (`UNEVALUATED (0)` <-> `BLACKHOLE (1, Fiber)` with `L4` token-checked owner-death revert -> `INDIRECTION (2, WHNF)`) + `ADR-0031` weak hidden classes (`defineHiddenClassWithClassData(..., false)`) & `ADR-0005` JDK 25 FFM.

### 6.4 Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation (`ADR-0031`)

For `ghcd --eval-cas`, REPL/eval lenses, and incremental verification, `jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, and `jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java` implement `docs/adr/0031-cas-condy-hidden-class-linking.md`:

1. Every candidate SCC `.class` passes `jvm/rts/src/ghcjvm/rts/Loader.java` (`Loader.check`) deterministic bytecode verification and sandbox allowlist checks before loading (`ADR-0012 §1a`, `INV-COMP-005`, `INV-HEAP-005`).
2. Verified bytes are defined via `lookup.defineHiddenClassWithClassData(bytes, casClassData, false)` (`initialize = false`, **omitting `ClassOption.STRONG`**).
3. Cross-SCC calls bind through `CONSTANT_Dynamic` (`CasLinkBootstrap`), allowing HotSpot C2 and Graal JIT to constant-fold direct calls across content-addressed SCCs at full compiled speed while discarded candidate classes unload automatically under GC with zero Metaspace growth.

### 6.5 Standard JDK 25 FFM Native Boundary & Nix-Only Provisioning (`INV-FFI-001..004`)

Per `docs/adr/0005-native-ffi-profile-through-standard-ffm.md`, ordinary C FFI uses standard JDK 25 Foreign Function & Memory (`java.lang.foreign`) via `jvm/rts/src/ghcjvm/rts/NativeBootstrap.java` and `jvm/rts/src/ghcjvm/rts/NativeSegment.java` — zero JNI or `sun.misc.Unsafe` on ordinary downcalls/upcalls. Every native pointer carries an explicit owner/lifetime classification (use-after-close fails deterministically), callbacks register semantic roots and bound-thread state (`INV-FFI-002`), and private GHC RTS headers / `foreign import prim` / Cmm are explicitly classified rather than silently treated as ordinary C FFI (`INV-FFI-003`).

Under `INV-FFI-004`, all native C/C++ libraries (`zlib`, `gmp`, `libffi`, `sqlite`, and `cardano-node`'s `blst`, `secp256k1`, and VRF `libsodium` from `input-output-hk/iohk-nix` `iohkNix.overlays.crypto`) are provisioned exclusively via pinned Nix flakes (`flake.nix`), never ad-hoc system/Homebrew installs.

### 6.6 Stock GHC Cmm/RTS vs `ghc-ng` JVM Runtime + Temurin 25 vs GraalVM 25

| Dimension | Stock GHC 9.14 (Native Cmm/RTS) | `ghc-ng` JVM (`temurin-jar` / `graal-jar`) |
|---|---|---|
| **Physical Heap & GC** | Custom generational copying/non-moving C RTS GC (`Hp` bump nursery) | Host JVM GC (G1/ZGC/Generational) + RTS semantic reachability (`ADR-0019`) |
| **Haskell Stack** | Heap-allocated `StgTSO` stack (`Sp`) | Explicit `Fiber` stack + bounded `$jvmDirect` (`1024`) & per-kind `Fiber` bounds (`24/256/640`) |
| **Concurrency** | M:N green threads (`Capability` + `StgTSO`) | M:N RTS `Fiber`s on `Capability`s (`INV-RTS-001`, zero `Thread.interrupt` semantics) |
| **Native Interop** | Direct C ABI / `libffi` | Standard JDK 25 FFM (`Linker`/`MemorySegment`) + Nix-flake libraries (`INV-FFI-004`) |
| **JIT Tier Comparison** | Ahead-of-time NCG (`-fasm`) / LLVM | **Temurin 25 (HotSpot C2):** `1.46x` Tier 1–3 warm geomean (`0.72x` Tier 1), `11.00x` NoFib norm (101/118); **GraalVM 25:** `1.47x` Tier 1–3 warm geomean, `13.62x` NoFib norm (101/118) (live from `docs/reports/perf-history.json`, snapshot `2026-11-29-post-wave43-darwin3`, host `aarch64-darwin-3`) |

<a id="chapter-7"></a>
## Chapter 7 — Multi-Target Codegen: LLVM .bc, Direct Native NCG/Images, CoreCLR 10 & WasmGC

A central payoff of separating `MSTG 3.0` and pure-Haskell binary emitters from stock GHC's `Cmm`/subprocess pipeline is that **one compiler tree** targets native LLVM bitcode, direct native machine code across six ISAs, CoreCLR 10 / NativeAOT, and WasmGC — with zero external `opt`/`llc` text-IR round-trips, zero `as`/`ld` subprocesses on the direct native path, and zero `dotnet`/`csc` compile-time dependencies.

### 7.1 Pure-Haskell Binary LLVM Bitcode (`.bc`, Zero `.ll` Text)

As analyzed in `docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md`, upstream `GHC.CmmToLlvm` suffers from three compounding flaws: (1) streaming tens of megabytes of unstable ASCII `.ll` text via `SDoc` for `opt` to re-parse (`2×–4×` compile-time tax and constant LLVM version churn); (2) single-pass streaming placeholder prototypes producing `ptrtoint`/`inttoptr`/`bitcast` cast soup that blinds LLVM `BasicAA`, `SROA`, and `Inliner`; and (3) lowering from `Cmm` after CPS shredding has destroyed loops and SSA structure.

`ghc-ng` addresses all three in pure Haskell (`native-hs/llvm/LlvmBitcodeWriter.hs`, `native-hs/llvm/CmmLlvmToBitcode.hs`, `native-hs/llvm/MstgLlvmDriver.hs`):

- **Direct binary `.bc` bitstream emission:** Emits LLVM 19+ opaque-pointer (`ptr`) binary bitcode streams directly with zero C++ `libLLVM` FFI link dependency and full `BitcodeReader` forward auto-upgrade compatibility.
- **Whole-module canonical prototype table & zero-cast discipline:** `native-hs/llvm/LlvmProtoTable.hs` and `native-hs/llvm/LlvmCastEliminator.hs` unify every symbol's `TyFun` signature across the module and imported interfaces before emitting bodies, gated by `native-hs/llvm/LlvmIrQualityAudit.hs` (`0` spurious `ptrtoint`/`inttoptr` casts, `100%` call-site prototype agreement) and external `llvm-bcanalyzer` + `opt -passes=verify` (`INV-QUAL-002`).
- **Phase-B structured `fastcc` SSA lowering (`docs/adr/0033-llvm-fastcc-without-ghccc.md`):** Lowers `MSTG-Opt` workers directly to structured LLVM SSA loops with `phi` headers, aggregate returns, `noalias nonnull` fresh allocations, and post-freeze `!invariant.load` constructor field reads, spilling live GC pointers to `Sp` strictly along cold slow-path edges — unlocking LLVM `SCEV`, `LoopVectorize` (NEON/AVX), `SLPVectorizer`, and ThinLTO.

### 7.2 Abolishing `TNTC`: Post-`TNTC` Split Info Tables & GOT Dispatch

Stock GHC's Tables-Next-To-Code (`TNTC`) glues `StgInfoTable` data words inside `.text` immediately before entry labels (`((StgInfoTable*)entry_ptr)[-1]`). On modern hardware this pollutes L1 I-cache, violates Execute-Only Memory (`XOM`), faults on ARM64 `PAC`-signed pointers, misaligns 32-bit Thumb-2 (`bit 0 = 1`) addresses, and breaks Mach-O `-dead_strip` / ThinLTO.

`ghc-ng` replaces `TNTC` with **`GotInfoLayout`** (`native-hs/codegen/GotInfoLayout.hs`, `native-hs/codegen/GotInfoLlvmEmitter.hs`, `native-hs/codegen/GotInfoMachOPatcher.hs`):

- **Packed 64-bit closure header:** `(u64(infoId) << 32) | (u64(conTag) << 8) | u64(closureKind)` — zero memory indirection on evaluated constructor `case` dispatch.
- **Pure-instruction `.text` + `__ghc_entry_got[infoId]`:** Indirect entry indexes a dense GOT table (`__DATA_CONST` in static builds, or mutable `__DATA,__got` in `ghcd`), keeping `.text` 100% `XOM`/`PAC`/`BTI`/`CFG`/Thumb-2 clean and enabling **`< 0.5 ms` atomic 8-byte GOT hot-swap** (`[Verified Outcome: GotSplitInfoTableCheck 218/218 on aarch64-darwin / Design SLO S7]`) and native DAP breakpoints without touching `.text` or scanning the heap.
- **Cold `.rodata` `__ghc_info_table[infoId]`:** GC layout bitmaps, SRTs, and unwind metadata live in cold read-only descriptors outside the instruction stream.

### 7.3 Direct Native NCG & Mach-O / ELF64 / PE32+ / ELF32 Image Writers

Instead of emitting textual `.s` assembly and shelling out to external `as` and `ld`, `ghc-ng`'s direct native backend encodes machine instructions directly into content-addressed `CodeAtom`s (`native-hs/codegen/CodeAtom.hs`, `native-hs/codegen/DirectNativeCasStore.hs`), performs reachable-DAG dead-code elimination (`CodeAtom.linkReachable`), and writes executable/object images directly:

- **Binary image & debug writers:** `native-hs/codegen/MachOWriter.hs` (including ad-hoc codesigning via `native-hs/codegen/ImageWriterCodesign.hs`), `native-hs/codegen/ElfWriter.hs`, `native-hs/codegen/PeCoffWriter.hs`, `native-hs/codegen/Elf32Writer.hs`, and DWARFv5 debug/unwind emission (`native-hs/codegen/ImageWriterDwarfDebug.hs`).
- **Six-ISA native codegen coverage:** AArch64 with PAC/BTI and frame/unwind (`native-hs/codegen/AArch64NcgPacBti.hs`, `native-hs/codegen/AArch64NcgFrame.hs`), x86_64 (`native-hs/codegen/X86_64ImageEmit.hs`), RISC-V 64 (`native-hs/codegen/Rv64ElfEmit.hs`), ARM32/Thumb-2 (`native-hs/codegen/Arm32CodeGen.hs`), PowerPC64 ELFv2 (`native-hs/codegen/Ppc64Elf64Writer.hs`), and s390x (`native-hs/codegen/S390xElf64Writer.hs`).

### 7.4 CoreCLR 10 / NativeAOT & Zero-Table WasmGC (`ADR-0032`)

Both additional managed backends consume the exact same `MSTG 3.0` middle-end:

- **CoreCLR 10 & NativeAOT (`QUALIFYING`):** `native-hs/clr/JstgToCil.hs`, `native-hs/clr/CilDllWriter.hs`, `native-hs/clr/GhcClrRtsGen.hs`, `native-hs/clr/PeCliVerifier.hs`, and `native-hs/clr/ClrIlcPipeline.hs` emit verified ECMA-335 `.dll` assemblies directly from Haskell (zero `dotnet`/`csc` compile-time dependency), honoring `MSTG`'s ARM64 `PublishSharedRelease` -> `Volatile.Write` publication barriers and `ConTmcR2` destination-passing TMC (`ilverify` clean).
- **WasmGC & Unified Host-VM FFI (`QUALIFYING`):** `native-hs/wasmgc/MstgToWasmGc.hs`, `native-hs/wasmgc/WasmGcBinaryWriter.hs`, `native-hs/wasmgc/WasmGcJsFfiLower.hs`, and `native-hs/wasmgc/WasmGcExnDispatch.hs` emit WasmGC struct/array GC bytecode verified by `wasmtime compile`, paired with unified managed Host-VM FFI (`native-hs/codegen/HostVmFfiAst.hs`, `docs/adr/0032-managed-host-vm-ffi.md`) providing zero-table `externref` JavaScript interop.

### 7.5 Backend Architecture Comparison: Stock GHC vs `ghc-ng`

| Backend Dimension | Stock GHC 9.14 | `ghc-ng` (`stable-ghc-ng-9.14`) |
|---|---|---|
| **IR Hub** | `Cmm` only (unmanaged CPS) | `MSTG 3.0` (managed + Phase-B SSA) & `CodeAtom` |
| **LLVM Pipeline** | Textual `.ll` -> `opt` -> `llc` -> `as` -> `ld` | Pure-Haskell binary `.bc` (`0` `.ll`, `0` spurious casts, `fastcc`) |
| **Native Info Tables** | Mandatory `TNTC` inside `.text` | Post-`TNTC` packed `InfoId` + `__ghc_entry_got` + `.rodata` `__ghc_info_table` |
| **Native Object/Link** | Textual `.s` -> external `as` -> external `ld` | Direct `MachOWriter` / `ElfWriter` / `PeCoffWriter` / `Elf32Writer` |
| **Managed Targets** | None upstream (JS/Wasm via Cmm/Stg) | JVM 25 (`.class`/`.jar`), CoreCLR 10 / NativeAOT (`.dll`), WasmGC (`.wasm`) |

<a id="chapter-8"></a>
## Chapter 8 — Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) & Causal Laziness Profiling

In the upstream Haskell ecosystem, developers and tools run four separate, disconnected engines over the same source code: `ghc`/`cabal` for batch builds, Haskell Language Server (HLS) holding 4–16 GB of `.hi`/`.hie`/Shake state, GDB/JDWP/GHCi for debugging (which breaks laziness or forces whole-VM deoptimization), and ad-hoc `bash -> ghc` loops for AI coding agents.

`ghc-ng` unifies all four behind the **Single Resident Engine Principle** (`docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`): one persistent `ghcd` process (`native-hs/ghcd/GhcdMain.hs`) owns the `(H_sig, H_sem, H_mstg)` CAS store and `.pkg-cas` `mmap` pages, exposing four thin protocol adapters with zero duplicated compilation state (`< 512 MB` workspace RSS above shared `mmap` pages) and zero Python (`INV-COMP-006`).

### 8.1 Four Protocol Adapters on One Warm Engine

1. **Batch CLI (`ghc` / `ghc --diagnostics=json`):** Uses the same `DeclSCC` CAS and emits structured machine-readable diagnostics (`native-hs/ghcd/GhcDiagnosticsJson.hs`) with identical `GHC-xxxxx` error codes, source spans, and machine-applicable fixes whether invoked via batch CLI or resident daemon.
2. **Sub-Millisecond LSP 3.17 (`ghcd --lsp`, `native-hs/ghcd/LspServer.hs`):**
   - Uses `GreenCst` (`native-hs/ghcd/GreenCst.hs`) for bounded 1–3 chunk re-lexing per keystroke (`[Design SLO S1: P50 < 2 ms, P99 < 8 ms]`; head-to-head benchmark vs upstream HLS is queued in `TODO.md`).
   - Eliminates `.hie` files and SQLite `hiedb` completely (`0 B` disk churn per keystroke, `[Design SLO S3]`): go-to-definition, hover, and completions query immutable per-SCC `SidecarShard`s keyed by stable `SymId` (`jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java`) and zero-copy `.pkg-cas` Section 4 + `"DOCS"` cold TOC slices (`[Design SLO S2: P50 < 5 ms, P99 < 20 ms]`).
   - Enforces the two-wave `H_sig` firewall: editing a function body behind a valid type signature re-checks only that single `DeclSCC`, with zero caller invalidation.
3. **Zero-Deopt Lazy & Time-Travel DAP (`ghcd --dap`, `native-hs/ghcd/GhcdDapEngine.hs`, `native-hs/ghcd/DapRuntimeGate.hs`, `jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java`):**
   - Unlike JDWP (which forces whole-JVM deoptimization on breakpoint install) or GDB `INT3` (which mutates `.text`, violating `XOM`/ARM64 `PAC`), `ghcd --dap` uses a `SwitchPoint`/`MutableCallSite`-backed C2-folded `DapRuntimeGate` on JVM and an atomic 8-byte `__ghc_entry_got[infoId]` store (`[Design SLO S7: < 0.5 ms]`) on native targets — delivering **`0%` JIT slowdown on untraced `Fiber`s** (`[Design SLO S6]`).
   - **Lazy-safe inspection:** Hovering or watching a variable never mutates live program thunks; speculative watch evaluation executes inside an isolated `ShadowEvalContext` with a `PureFenceAbort` gate, while `DebugStackSnapshot` and `ThunkRevertJournal` enable deterministic `stepBack` / `reverseContinue` (`< 1 ms`).
   - **Zero GC root leaks (`ADR-0019`, `INV-HEAP-002`):** Administrative debug/IDE maps (`SidecarShard`, `DebugStackSnapshot`, `EffectJournal`) are explicitly classified as non-semantic roots and never retain guest closures past episode completion.
4. **Agent-Native MCP Surface (`ghcd --mcp`, `native-hs/ghcd/GhcdMcpMain.hs`, `native-hs/ghcd/GhcdMcpEpoch.hs`):**
   - Exposes an epoch-addressed JSON-RPC 2.0 tool surface over stdio or `127.0.0.1`/UDS (`0600`) for autonomous coding agents.
   - Supports **speculative zero-disk `WorkspaceEpoch` DAG overlays** (`ghcd.speculate_patch`, P50 `< 5 ms`, `0 B` disk writes until `ghcd.commit_overlay`), per-episode isolated `CafRegistry` for concurrent QuickCheck evaluation, and fail-closed `PureThImpurityGate` enforcement on speculative splices.

### 8.2 Cost-Centre Stacks (`CCS`), `-prof` Ways & Causal Laziness JFR Telemetry

Standard CPU/allocation profilers in lazy languages suffer from a classic blind spot: they report *who forced* a thunk (the consumer) or *who allocated* it (the producer), rarely connecting both sides of a space leak.

`ghc-ng` implements **zero-byte-per-thunk causal laziness attribution** (`jvm/rts/src/ghcjvm/rts/CostCentreStack.java`, `jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java`, `jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java`):

- **Zero heap overhead on `Thunk`/`Con`:** Instead of adding an `+8 B` field to every heap thunk, `lexicalCostCenterId` (truncated 64-bit hash of `(H_mstg, bindingOrd)`) lives on the shared static `Info` descriptor (`jvm/rts/src/ghcjvm/rts/Info.java`), costing **`0` bytes per heap closure**.
- **Producer + consumer tracking on `Fiber`:** `Fiber` maintains `long currentCostCenterId` and `int activeThunkUpdateDepth`, saved and restored across `ThunkUpdate`, `CatchFrame`, and `PromptFrame`. Entering a thunk pairs the lexical producer (`thunk.info.lexicalCostCenterId`) with the forcing consumer (`fiber.currentCostCenterId`) in $O(1)$ without touching the Java call stack.
- **C2-folded JFR events & space-leak oracles:** Guarded by `CausalJfrTelemetry.isEnabledFast()` (`MutableCallSite`-backed, `< 1%` overhead when disabled), the RTS emits JDK Flight Recorder `ThunkForceEvent`, chunk-periodic `SymbolDictionaryEvent`, and deterministic `SpaceLeakDetectedEvent(producerCostCenterId, consumerCostCenterId, depth)` whenever `activeThunkUpdateDepth` breaches a configured threshold (e.g., lazy `foldl (+) 0 [1..N]` vs strict `foldl'`), projecting directly into paired producer + consumer LSP diagnostics.

<a id="chapter-9"></a>
## Chapter 9 — Verification, Differential Oracles & Measured Impact

Compiler claims are only as credible as the independent oracles that try to falsify them. `ghc-ng` enforces strict separation between implementation slices and verification oracles (`INV-TEST-001`..`INV-TEST-005`) alongside industrial-compiler craftsmanship rules (`INV-QUAL-001`..`INV-QUAL-007`).

### 9.1 Identical Upstream `runtests.py --config target_wrapper` & Longitudinal Pixel Matrix

Rather than maintaining a cherry-picked private test suite, `ghc-ng` executes the **unmodified upstream GHC 9.14 `testsuite/`** (10,796 tests) through `scripts/run_upstream_runtests.py` using upstream's own `runtests.py --config target_wrapper=...` harness, tracking per-test pass/fail/skip trajectories across canonical variants in `scripts/testsuite_pixel_matrix.py` and `docs/reports/testsuite-pixel-normal.json` (with `catalog_sha256` pinned to prevent silent test exclusion, `INV-TEST-003`).

### 9.2 Cryptographic Same-Source `.hs` Benchmarking (`INV-TEST-004`)

Every head-to-head `(target / native)` ratio ingested by `scripts/ingest_wave_results.py`, audited by `scripts/audit_perf_dashboard.py` (Anomaly Auditor `A1–A7`), and rendered by `scripts/perf_dashboard.py` MUST satisfy `INV-TEST-004`:

1. **SHA-256 identical `.hs` source provenance:** Both native `stock` GHC and the target variant compile the exact same canonical `.hs` source files (`benchmarks/suite/**` or upstream `nofib/**`).
2. **Real end-to-end compilation pipeline:** Hand-emitted target AST/IR/bytecode benchmark corpora and custom "adapted" native `.hs` denominators are mechanically refused at ingestion time.
3. **Byte-identical stdout & seeded-input canary:** Both binaries execute with identical CLI arguments, produce byte-identical output, and pass a seeded-input canary proving genuine execution rather than prebaked constants.

### 9.3 External Verifiers, `+`/`-`/Regression Triads (`INV-QUAL-007`) & Flag-Sprawl Governance

- **External third-party verifiers (`INV-QUAL-002`):** Every emitter is verified by independent tools outside the codebase — HotSpot bytecode verifier + `Loader.check` (JVM), `llvm-bcanalyzer` + `opt -passes=verify` (LLVM `.bc`), `codesign --verify` / `llvm-readobj` (native Mach-O/ELF/PE), `ilverify` (CoreCLR 10), and `wasmtime compile` (WasmGC).
- **Mandatory `+`/`-`/Regression test triad (`INV-QUAL-007`):** Every discovered defect ships in the same commit with (1) an exact failing-first regression reproducer, (2) positive (`+`) valid boundary/real-corpus cases, and (3) negative (`-`) malformed/adversarial refusal cases proving fail-closed behavior.
- **Flag-sprawl governance (`INV-QUAL-006`):** Every compiler flag, environment variable, and JVM system property is audited in `docs/reports/flag-sprawl-registry.json` so superseded experimental switches are retired rather than left to rot:

- **Flag-Sprawl Registry (`docs/reports/flag-sprawl-registry.json`):** `383` audited switches — `46` keep-user, `80` keep-diagnostic, `42` retire-commit-default, `215` retire-dead.

- **Cross-dashboard fail-closed consistency gate:** `scripts/check_all_dashboards.py` and `scripts/check_dashboard_js.py` (`node --check`) validate JSON receipts, zero template/render defects, canonical variant ordering, and cross-panel mathematical consistency across all cockpit dashboards.

### 9.4 Honest Current Program Status (`INV-TEST-005` Skeptical Audit)

In strict compliance with `INV-TEST-002` (fact vs inference separation) and `INV-TEST-005` (periodic skeptical `DONE` audits), `ghc-ng` separates completed engine milestones from active production qualification tracks. In particular:

- **`flagship-probes` is `DONE` (`100/100`; `10/10` kernel & FFM admission probes passing in `docs/reports/flagship-apps-status.json`),** whereas **full upstream `flagship-apps` is `ACTIVE` (`85%` engine / `10%` prod in `docs/reports/project-tracks.json`), tracking the 9 per-app `flagship:*` sub-cards (`alex`, `happy`, `hscolour`, `ShellCheck`, `cabal-install`, `pandoc`, `ghcup`, `simplex-chat`, `cardano-node`) inside its `missing_to_100` array — `PROBES ONLY` / active upstream build burndown, never falsely claimed `Full Upstream DONE`.**
- **`release-distribution` is `ACTIVE` (`75%` prod):** local packaging and verification pipelines exist (`scripts/verify_release_pipeline.py`), while live signed/notarized multi-platform publishing remains in active qualification.
- **`dependent-haskell` is `ISOLATED` off `master`** to protect core `stable-ghc-ng-9.14` stability.

The live status summary below is generated directly from `docs/reports/project-tracks.json`:

**26 Total Tracks** (ACTIVE: 5, DONE: 18, ISOLATED: 1, PROD CUTOVER: 1, QUALIFYING: 1). Open / Non-`DONE` Tracks:

| Track ID | Title | Status | Engine % | Prod % |
|---|---|---|---|---|
| `testsuite-pixel` | Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | `QUALIFYING` | 99% | 99% |
| `mstg-multibackend` | MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | `PROD CUTOVER` | 99% | 96% |
| `stackage-conformance` | Stackage 9.14 Snapshot Build and Differential test-suite Campaign | `ACTIVE` | 99% | 98% |
| `flagship-apps` | Full Upstream Flagship Applications (alex, happy, hscolour, ShellCheck, cabal-install, pandoc, ghcup, simplex-chat, cardano-node) | `ACTIVE` | 85% | 10% |
| `release-distribution` | Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, Windows/macOS, Nix/OCI) | `ACTIVE` | 95% | 75% |
| `dependent-haskell` | Dependent Haskell (Isolated Add-On Branch) | `ISOLATED` | 90% | 90% |
| `closed-loop-remediation` | Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | `ACTIVE` | 70% | 60% |
| `toolchain-liblink-alpha1` | Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | `ACTIVE` | 0% | 0% |
