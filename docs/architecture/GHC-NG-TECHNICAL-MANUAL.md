<!-- SPDX-License-Identifier: Apache-2.0 -->
# Moritz's GHC-NG Technical Manual (MoGGT manual)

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
- [Chapter 7 — Multi-Target Codegen, Runtime Decoupling & Declarative Toolchains](#chapter-7)
- [Chapter 8 — Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) & Causal Laziness Profiling](#chapter-8)
- [Chapter 9 — Verification, Differential Oracles & Measured Impact](#chapter-9)

<a id="chapter-0"></a>
## Chapter 0 — Executive Overview & Canonical Variant Taxonomy

`stable-ghc-ng-9.14` (short: `ghc-ng`) is a next-generation Haskell compiler and multi-target runtime toolchain built on the GHC 9.14 series. It pairs full GHC Haskell language compatibility with a zero-temp-file, declaration-granular, content-addressed architecture targeting managed runtimes (JVM 25 on Eclipse Temurin and GraalVM, CoreCLR 10 / NativeAOT, WasmGC) and native machine code (binary LLVM `.bc` bitcode and direct Mach-O, ELF64, PE32+, and ELF32 image emission).

### 0.1 Source-Tree Lineage & Cross-Compiler Model

The 9.14 compiler family comprises three strictly separated source trees defined in the [canonical variant specification](docs/architecture/COMPILER-VARIANTS.md)[^ch00-1]:

1. **`stock`** — unmodified upstream `ghc-9.14`, serving as the differential oracle for language semantics, runtime behavior, and benchmark denominators.
2. **`stock-stable-ghc`** — the `stable-haskell/ghc` `stable-ghc-9.14` maintenance branch, carrying curated stability backports and cross-compilation hygiene without `ghc-ng` architectural divergences.
3. **`stable-ghc-ng-9.14` (`ghc-ng`)** — the next-generation compiler documented in this manual, adding `NativeHsCpp`, `PureTH`, `.hs-boot`-free `DeclSCC` parallelism, two-tier `(H_sig, H_sem, H_mstg)` CAS, `mmap` `.pkg-cas` packs, lossless resumable IRs, `MSTG 3.0`, direct multi-target codegen, and the resident `ghcd` engine.

> **Figure 0.1 (Nested Source-Tree Lineage):**
> - **Innermost (`stock` / `ghc-9.14`):** Unmodified upstream GHC 9.14 (Frontend, Core, STG, Cmm, NCG/LLVM, Native C RTS; differential oracle).
> - **Middle (`stock-stable-ghc` / `stable-haskell/ghc` `stable-ghc-9.14`):** Curated stability backports, cross-compilation & toolchain hygiene, release reliability without `ghc-ng` architectural divergence.
> - **Outer (`stable-ghc-ng-9.14` / `ghc-ng`):** Resident `ghcd` (`--lsp`/`--dap`/`--mcp`), `NativeHsCpp` + `GreenCst`, `PureTH` (zero `iserv`), `DeclSCC` + two-tier CAS (`H_sig`/`H_sem`/`H_mstg`, `.pkg-cas` v1/v2, `-j1 == -j8`), Resumable IRs + `MSTG 3.0`/`MstgOpt`, JVM `.jar`/Fiber RTS, binary LLVM `.bc`/GOT, Direct Native Mach-O/ELF/PE (6 ISAs), CoreCLR 10 & WasmGC, and CCS+JFR causal profiling.

Every variant operates as a **cross-compiler** (`host -> target`). Even when `host == target` (such as `aarch64-darwin -> aarch64-darwin`), the `<host>-<backend>` key names the source tree, host runtime, and output backend (`-ncg`, `-llvm`, `-jar`). Every compatibility receipt binds the full profile tuple: GHC source profile, JSTG/MSTG ABI, RTS ABI, host runtime version, 64-bit machine model, and pure or native FFI profile.

### 0.2 Seven-Axis Capability & Measured-Evidence Profile

The architectural changes in `ghc-ng` target seven engineering axes: **Compile Time**, **Runtime Speed**, **IDE / HLS Latency**, **Versatility**, **Security**, **Build Product Size & DCE**, and **Caching & Reproducibility**. The radar diagram below distinguishes measured runtime and corpus outcomes from verified architectural capabilities and queued benchmarks (such as the head-to-head `ghcd --lsp` vs. upstream HLS latency campaign tracked in the [project backlog](TODO.md)[^ch00-2]):

> **Figure 0.0 (Seven-Axis Capability & Measured-Evidence Profile — `stock` + HLS vs `ghc-ng`, outward = better):**
> 1. **Compile Time** `[Verified Arch + Boot-207]`: Zero `/tmp`, in-memory `NativeHsCpp`, binary LLVM `.bc` (zero `.ll` text), lazy `mmap` `.pkg-cas`, `DeclSCC` wave parallelism.
> 2. **Runtime Speed** `[Measured]`: JVM Tier 1–3 warm geomean `1.46×` vs stock native (`0.72×` Tier 1 faster than native; GraalVM `1.47×`); NoFib norm `11.00×` still qualifying (`docs/reports/perf-history.json`); Phase-B `fastcc` LLVM SSA unlocks vectorization.
> 3. **IDE / HLS Latency** `[Arch SLO | Bench Queued]`: Resident `ghcd --lsp` with `GreenCst` incremental chunks, `0 B` `.hie`/`hiedb` disk churn, `H_sig` firewall (P50 `< 2 ms` target); head-to-head `ghcd --lsp` vs upstream HLS latency benchmark queued in `TODO.md`.
> 4. **Versatility** `[Verified Capability]`: Multi-backend `MSTG 3.0` & `CodeAtom` (JVM 25 Temurin/Graal, binary LLVM `.bc`, Direct Native 6 ISAs, CoreCLR 10, WasmGC) + cross-compilation + unified `ghcd` (`--lsp`/`--dap`/`--mcp`).
> 5. **Security** `[Verified Capability]`: Hermetic IO-free `PureTH` (zero `iserv`, `PureThImpurityGate`), `Loader.check` sandbox, post-`TNTC` `XOM`/`PAC`/`BTI`, `.pkg-cas` v2 SLSA + `K`-of-`N` quorum, pinned Nix-flake & `iohk-nix` native libraries.
> 6. **Build Product Size & DCE** `[Measured + Verified]`: Declaration-level `DeclSCC` / `H_mstg` reachability DCE (`CodeAtom.linkReachable`, linking only reachable SCCs instead of whole modules), `6.06×` smaller `.bc` vs `.ll`, zero `-dynamic-too` 2× bloat, `.pkg-cas` Slice-17 trained-dict LZ77+Huffman compression.
> 7. **Caching & Reproducibility** `[Measured + Verified]`: `DeclSCC` (`H_sig`/`H_sem`/`H_mstg`) incremental reuse on Boot-207 (`207/207` invariance, `0` `.hs-boot`), zero-copy `mmap` `.pkg-cas`, `-j1 == -j8` determinism, 4-layer `ArtifactABI` reuse.

### 0.3 Canonical Variant Registry

The table below is generated directly from the [compiler variant registry](scripts/compiler_variants.py)[^ch00-1], keeping every dashboard, testsuite matrix, and benchmark runner synchronized:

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
| `ghc-ng-wasmgc` | ghc-ng (WasmGC) | stable-ghc-ng-9.14 (next generation) | native (aarch64-darwin) | WasmGC bytecode (.wasm) |
| `ghc-ng-clr` | ghc-ng (CLR .NET 10) | stable-ghc-ng-9.14 (next generation) | native (aarch64-darwin) | CLR IL assembly (.dll / .NET 10) |

### 0.4 End-to-End Pipeline Comparison: Stock GHC 9.14 vs. `ghc-ng`

Stock GHC 9.14 schedules whole `.hs` modules along `ModGraph`, spawns external `cc -E`, `iserv`, `opt`/`llc`, `as`, and `ld` processes, eagerly deserializes `.hi`/`.dyn_hi` files, and lowers post-`unarise` STG exclusively through unmanaged `Cmm`. `ghc-ng` keeps a single warm engine in memory, partitions units into minimal Tarjan `DeclSCC`s, short-circuits unchanged work via `(H_sig, H_sem, H_mstg)` and `mmap` `.pkg-cas` packs, evaluates pure Template Haskell in-process via `PureTH`, and forks after `unarise` into **`MSTG 3.0`** for managed and structured-SSA targets alongside direct native `CodeAtom` emission:

> **Figure 0.1 (Pipeline Comparison):** Stock GHC 9.14 (`cc -E` -> `ModGraph`/`iserv` -> eager `.hi` -> `Cmm`/`TNTC` -> `.ll`/`.s` -> `opt`/`llc`/`as`/`ld`) vs. `ghc-ng` (`NativeHsCpp` + `GreenCst` -> `DeclSCC` + `PureTH` -> `(H_sig, H_sem, H_mstg)` + `mmap` `.pkg-cas` -> `MSTG 3.0` Hub -> JVM 25 / Binary LLVM `.bc` + GOT / Direct Native Mach-O/ELF/PE / CoreCLR 10 / WasmGC, unified by resident `ghcd`).

### 0.5 Architectural Guarantees

Every subsystem in `ghc-ng` enforces five core engineering contracts documented in the [normative invariants reference](docs/architecture/INVARIANTS.md)[^ch00-3]:

- **Frontend seam & zero Python:** Pinned GHC 9.14 frontend handing off normalized, versioned post-`unarise` IR; the shipped toolchain is pure Haskell, JVM, and C with zero runtime Python dependency.
- **Explicit semantic stack:** The host JVM or CLR call stack is never load-bearing for Haskell correctness; Update, Catch, Mask, Apply, Prompt/Capture, and Underflow frames live on an explicit `Fiber` stack.
- **RTS-owned concurrency & memory model:** `Fiber` scheduling, `throwTo` rendezvous, blackhole ownership, CAF state, and `VarHandle`/`RtsLock` ordering are owned by the RTS rather than `Thread.interrupt` or `<clinit>`.
- **Host GC & standard native FFI:** Host GC handles physical allocation while the RTS enforces semantic reachability; ordinary native FFI uses standard JDK 25 FFM with native C/C++ libraries provisioned exclusively via pinned Nix flakes (including `iohk-nix` crypto overlays).
- **Independent oracles & test triads:** Read-only differential oracles, SHA-256 same-source `.hs` benchmarking, and mandatory positive, negative, and regression test triads for every defect fix.

[^ch00-1]: Canonical variant contract: `docs/architecture/COMPILER-VARIANTS.md` and `scripts/compiler_variants.py`.
[^ch00-2]: Queued head-to-head HLS latency benchmark: `TODO.md`.
[^ch00-3]: Normative architectural invariants and proof obligations: `docs/architecture/INVARIANTS.md` and `AGENTS.md`.

<a id="chapter-1"></a>
## Chapter 1 — Complete Registry of All Modifications & Added Features

This chapter catalogs every architectural modification and added subsystem in `stable-ghc-ng-9.14` relative to stock upstream `ghc-9.14`. Every entry cites verified on-disk source modules checked automatically at build time and carries an explicit maturity status:

- **`SHIPPED`** — Implemented, verified by focused and corpus checks, and integrated on `master`.
- **`QUALIFYING`** — End-to-end functional implementation actively burning down upstream conformance or parity matrices.
- **`IN_PROGRESS`** — Active production cutover or packaging track with explicit remaining milestones.
- **`ISOLATED`** — Developed off `master` on a dedicated branch to protect core release stability.

Filter by keyword, subsystem, or status to inspect all 15 subsystems:

| ID | Subsystem | Feature | Summary & Impact | Source Modules | Status |
|---|---|---|---|---|---|
| `MOD-001` | Frontend & CPP | **NativeHsCpp & NativeUnlit In-Memory Preprocessing** | Pure-Haskell -traditional CPP preprocessor and literate Haskell unlitter eliminating external cc -E / clang -E subprocesses and /tmp/*.hscpp scratch files, with per-chunk macro dependency masks. **Impact:** Zero external CPP process spawns and zero /tmp scratch files on default builds; deterministic HsCppCacheKey hashing. | `native-hs/frontend-tools/NativeHsCpp.hs`, `native-hs/frontend-tools/NativeUnlit.hs`, `native-hs/frontend-tools/HsCppCacheKey.hs` | `SHIPPED` |
| `MOD-002` | Frontend & CPP | **Error-Tolerant Layout-Checkpointed Green CST** | Immutable, structurally shared concrete syntax tree with module-root indentation chunking, lexer mode stack (pragmas, nested comments, QuasiQuotes, multiline strings), FlatInfixChain nodes, and typed recovery holes (ExprHole, TypeHole, PatHole, DeclErrorStub). **Impact:** Bounded 1-3 chunk re-lexing per edit without file-wide parse failure; powers sub-millisecond LSP diagnostics. | `native-hs/ghcd/GreenCst.hs`, `docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md` | `SHIPPED` |
| `MOD-003` | Frontend & CPP | **Abolition of -dynamic-too Double Compilation** | Accepts -dynamic-too as a zero-cost compatibility no-op: PureTH removes iserv dlopen dependence, CasHotEvalWorker uses weak hidden classes, and native CodeAtoms use position-independent __ghc_entry_got[infoId] dispatch. **Impact:** Eliminates duplicate backend codegen and .dyn_hi / .dyn_o artifact sprawl on batch builds. | `native-hs/mstg/PkgCasDynamicTooCheck.hs`, `docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md` | `SHIPPED` |
| `MOD-004` | PureTH | **Hermetic IO-Free Template Haskell (PureTH) on BCOv2** | Evaluates pure Template Haskell splices and deriving macros in-process on a deterministic BCOv2 bytecode interpreter without spawning iserv or loading host .so libraries. **Impact:** Zero iserv subprocesses, deterministic cross-target splicing across JVM/CLR/WasmGC/Native, and CAS caching keyed by (spliceExpr_H_sem, reifiedEnv_H_sem). | `native-hs/mstg/PureThAst.hs`, `native-hs/mstg/PureThBcoV2Eval.hs`, `native-hs/mstg/PureThImpurityGate.hs`, `native-hs/mstg/PureThCasCache.hs`, `native-hs/mstg/PureThCrossTarget.hs`, `native-hs/codegen/BcoV2Interp.hs` | `SHIPPED` |
| `MOD-005` | DeclSCC & CAS | **.hs-Boot-Free Declaration-Level SCC Frontend (DeclSCC)** | Replaces file-granular ModGraph scheduling with unit-wide minimal Tarjan DeclSCC partitioning across files, separating Wave-1 sealed type/instance headers from Wave-2 signature-cut-point value typechecking. **Impact:** Eliminates .hs-boot / {-# SOURCE #-} boilerplate for cross-file mutual recursion and unlocks multi-core work-stealing across top-level bindings. | `native-hs/declscc/DeclSccGraph.hs`, `native-hs/declscc/WorkStealingDriver.hs`, `docs/reports/cas-boot207-qualification.json` | `SHIPPED` |
| `MOD-006` | DeclSCC & CAS | **Two-Tier Content-Addressed Hashing (H_sig, H_sem, H_mstg)** | Separates stable SymId identity from H_sig (signature/fixity early-cutoff firewall), H_sem (alpha-normalized De Bruijn pre-inlining Core Merkle hash), and H_mstg (post-MstgOpt canonical SCC hash with 1D Weisfeiler-Lehman tie-breaking). **Impact:** Zero downstream SCC recompilation on comment/whitespace/unreferenced-sibling edits; sub-millisecond alpha-equivalent cache hits. | `native-hs/mstg/CoreSemHasher.hs`, `native-hs/mstg/CoreSemCache.hs`, `jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java`, `jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java` | `SHIPPED` |
| `MOD-007` | DeclSCC & CAS | **Bit-for-Bit -j1 == -j8 Parallel Determinism** | Eliminates UniqSupply scheduling non-determinism via scoped De Bruijn binder numbering and canonical SCC ordering across parallel work-stealing waves. **Impact:** Identical H_sem, H_mstg, and emitted binary artifacts regardless of worker count (-j1 vs -j8). | `native-hs/declscc/DeclSccReproWaves.hs`, `native-hs/declscc/DeclSccAbiCasStore.hs`, `native-hs/declscc/DeclSccTargets.hs` | `SHIPPED` |
| `MOD-008` | .pkg-cas v1/v2 | **Zero-Copy mmap Package Interface & Atom Packs (.pkg-cas v1)** | Replaces N x (.hi + .dyn_hi + .o + .dyn_o + .a + .so) with one mmap-able pack per unit: Header (128B) + AuthPrefix (64B) + TOC, SwissTable symbol index, coherence tables, lazy 64B per-DeclSCC interface records, and CodeAtom arena. **Impact:** Eliminates Finder stat/open syscall storms and eager GHC.Iface.Binary heap inflation; O(1) lazy symbol faulting. | `native-hs/mstg/PkgCasFormat.hs`, `native-hs/mstg/PkgCasReader.hs`, `native-hs/mstg/PkgCasWriter.hs`, `docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md` | `SHIPPED` |
| `MOD-009` | .pkg-cas v1/v2 | **Distributed CAS, Merkle Sync, SLSA Provenance & Quorum Trust (.pkg-cas v2)** | Extends .pkg-cas with Bloom-assisted remote batch delta negotiation (Slice 15), self-healing streaming mirror repair & SLSA/in-toto attestations (Slice 16), trained Boot-207 dictionary LZ77+Huffman compression (Slice 17), and K-of-N quorum trust with CRL & rollback protection (Slice 18). **Impact:** Enables verified distributed artifact sharing and offline replica synchronization with fail-closed integrity. | `native-hs/mstg/PkgCasSlice15.hs`, `native-hs/mstg/PkgCasSlice16.hs`, `native-hs/mstg/PkgCasSlice17.hs`, `native-hs/mstg/PkgCasSlice18.hs` | `SHIPPED` |
| `MOD-010` | MSTG 3.0 & Resumable IRs | **Losslessly Round-Trippable Resumable IRs (Freeze/Thaw)** | Dual compact binary (.bcore/.bstg/.bmstg) and deterministic textual projections with self-contained module envelopes, satisfying Law 1 (round-trip identity), Law 2 (monolithic == piped byte-identical commutation), and Law 3 (O(N) seam verification). **Impact:** Enables sub-millisecond per-pass unit tests, Unix stdin|stdout pipeline composition, and instant miscompilation bisection. | `native-hs/mstg/MstgCodec.hs`, `native-hs/mstg/MstgLint.hs`, `native-hs/mstg/ResumableIrPipeMain.hs`, `docs/architecture/RESUMABLE-ROUNDTRIPPABLE-IRS.md` | `SHIPPED` |
| `MOD-011` | MSTG 3.0 & Resumable IRs | **MSTG 3.0 Unified Managed-Runtime IR & General Optimizer** | Post-unarise, pre-Cmm algebraic IR (MstgModule) admitting ManagedDirectCall, PureRecCall, UnboxedReturn ($unboxed), AllocSingleEntry, AllocSelector, RegionVirtualCon, TmcLoop, SimdCountedLoop, ChargeBytes, and explicit JMM/ECMA-335 publication tags. **Impact:** Shared general-purpose optimization hub driving JVM warm geomean from 67.89x (pre-Wave 1) to 1.46x (post-Wave 43, Tier 1 at 0.72x native) and feeding CLR, WasmGC, and Phase-B LLVM. | `native-hs/mstg/MstgAst.hs`, `native-hs/mstg/MstgOpt.hs`, `native-hs/mstg/MstgOptGeneral.hs`, `native-hs/mstg/InTreeMstgPipeline.hs`, `docs/architecture/MSTG-MANAGED-STG-RATIONALE.md` | `SHIPPED` |
| `MOD-012` | JVM Codegen & RTS | **Pure-Haskell & JDK 25 ClassFile Bytecode Emitter (.class / .jar)** | Direct binary JVM classfile emission (ClassFileWriter.hs and Codegen.java) and deterministic JAR assembly without javac or external ASM toolchains, gated by HotSpot verifier and Loader.check allowlist. **Impact:** Zero-Python, deterministic .class/.jar generation targeting Eclipse Temurin 25 and GraalVM 25. | `native-hs/codegen/ClassFileWriter.hs`, `native-hs/codegen/ExecutableJarAssembler.hs`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`, `jvm/rts/src/ghcjvm/rts/Loader.java` | `SHIPPED` |
| `MOD-013` | JVM Codegen & RTS | **Explicit Semantic Fiber Stack & Bounded Direct-Call Accelerators** | Represents Update, Catch, Mask, Apply, Prompt/Capture, and Underflow frames on an explicit Haskell Fiber stack, paired with bounded $direct/$sdirect/$jvmDirect accelerators (MAX_JVM_DIRECT_DEPTH=1024 in JvmDirectSupport, per-kind Fiber bounds 24/256/640, TAIL_BUDGET=24 in Capability). **Impact:** Eliminates host StackOverflowError as Haskell stack overflow, preserves cloneMyStack#/delimited continuations, and delivers near-native C2/Graal JIT throughput. | `jvm/rts/src/ghcjvm/rts/Fiber.java`, `jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java`, `jvm/rts/src/ghcjvm/rts/Dispatcher.java`, `jvm/rts/src/ghcjvm/rts/Capability.java`, `jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`, `docs/adr/0002-explicit-semantic-stack.md`, `docs/adr/0012-dispatcher-execution-abi.md` | `SHIPPED` |
| `MOD-014` | JVM Codegen & RTS | **VarHandle + RtsLock Thunks, Blackholes, STM & L4 Revert (ADR-0013)** | Sealed Thunk (UNEVALUATED=0 -> BLACKHOLE=1 -> INDIRECTION=2) and generic Con.* carriers using lock-free uncontended VarHandle claim/publish plus RtsLock-serialized contended publish/waiter-link/drain/revert (ADR-0013 L1-L5, L6 optional), deterministic <<loop>>, and L4 token-checked owner-death revert on async throwTo. **Impact:** Full Haskell concurrency/laziness semantics without Java Thread.interrupt or <clinit> CAF failure stickiness. | `jvm/rts/src/ghcjvm/rts/Thunk.java`, `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `jvm/rts/src/ghcjvm/rts/Con.java`, `jvm/rts/src/ghcjvm/rts/Info.java`, `jvm/rts/src/ghcjvm/rts/CafRegistry.java`, `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md` | `SHIPPED` |
| `MOD-015` | JVM Codegen & RTS | **Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation (ADR-0031)** | Loads transient candidate SCCs via lookup.defineHiddenClassWithClassData(bytes, casClassData, false) (initialize=false, omitting ClassOption.STRONG) and sandboxed CasLinkBootstrap CONSTANT_Dynamic resolution after Loader.check verification. **Impact:** C2/Graal constant-folds cross-SCC calls during hot evaluation while discarded candidates unload under GC with zero Metaspace growth. | `jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, `jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java`, `docs/adr/0031-cas-condy-hidden-class-linking.md` | `SHIPPED` |
| `MOD-016` | JVM Codegen & RTS | **JDK 25 Foreign Function & Memory (FFM) Native Boundary & Nix-Only Provisioning** | Standard JDK 25 FFM downcalls/upcalls with explicit NativeSegment ownership, root registration, and pinned Nix flake library provisioning (including iohk-nix crypto overlay for libsodium/secp256k1/blst). **Impact:** Zero JNI/Unsafe requirement for ordinary C FFI; deterministic lifetime enforcement and reproducible native dependencies. | `jvm/rts/src/ghcjvm/rts/NativeBootstrap.java`, `jvm/rts/src/ghcjvm/rts/NativeSegment.java`, `jvm/rts/native/ghcjvm_launcher.c`, `flake.nix`, `docs/adr/0005-native-ffi-profile-through-standard-ffm.md` | `SHIPPED` |
| `MOD-017` | LLVM Bitcode & GOT | **Pure-Haskell Binary LLVM Bitcode Writer (.bc, Zero .ll Text)** | Replaces GHC.CmmToLlvm ASCII .ll pretty-printing with direct binary LLVM bitstream emission, whole-module canonical prototype unification (LlvmProtoTable), cast elimination (zero spurious ptrtoint/inttoptr), and fastcc structured SSA lowering (ADR-0033). **Impact:** Eliminates multi-MB .ll text I/O and LLVM textual-syntax churn; unlocks LLVM SCEV, LoopVectorize, Inliner, and ThinLTO. | `native-hs/llvm/LlvmBitcodeWriter.hs`, `native-hs/llvm/LlvmProtoTable.hs`, `native-hs/llvm/LlvmCastEliminator.hs`, `native-hs/llvm/LlvmIrQualityAudit.hs`, `native-hs/llvm/CmmLlvmToBitcode.hs`, `native-hs/llvm/MstgLlvmDriver.hs`, `docs/adr/0033-llvm-fastcc-without-ghccc.md` | `SHIPPED` |
| `MOD-018` | LLVM Bitcode & GOT | **Post-TNTC Split Info Tables & GOT-Indexed InfoId Dispatch** | Abolishes Tables-Next-To-Code (TNTC) in favor of packed 64-bit closure headers (infoId << 32 | conTag << 8 | kind), pure-instruction .text, __ghc_entry_got[infoId] indirect entry, and cold .rodata __ghc_info_table[infoId]. **Impact:** XOM, ARM64 PAC/BTI, Windows CFG, Thumb-2, and Mach-O -dead_strip clean; enables < 0.5 ms atomic 8-byte GOT hot-swap and DAP breakpoints. | `native-hs/codegen/GotInfoLayout.hs`, `native-hs/codegen/GotInfoLlvmEmitter.hs`, `native-hs/codegen/GotInfoMachOPatcher.hs`, `docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md` | `SHIPPED` |
| `MOD-019` | Direct Native NCG & Images | **Direct Mach-O, ELF64, PE32+ & ELF32 Binary Image Writers (Zero as/ld)** | Pure-Haskell CodeAtom.linkReachable linker and direct executable/object writers emitting Mach-O (with ad-hoc codesign), ELF64, PE32+, ELF32, and DWARFv5 debug/unwind sections without external as or ld subprocesses. **Impact:** Zero temp .s/.o files, built-in reachable-DAG dead-code elimination, and cross-platform native binary emission from any host. | `native-hs/codegen/CodeAtom.hs`, `native-hs/codegen/MachOWriter.hs`, `native-hs/codegen/ElfWriter.hs`, `native-hs/codegen/PeCoffWriter.hs`, `native-hs/codegen/Elf32Writer.hs`, `native-hs/codegen/DirectNativeCasStore.hs`, `native-hs/codegen/ImageWriterDwarfDebug.hs`, `native-hs/codegen/ImageWriterCodesign.hs` | `SHIPPED` |
| `MOD-020` | Direct Native NCG & Images | **Multi-ISA Native Codegen Hardening (AArch64, x86_64, RISC-V, ARM32, PPC64, s390x)** | Direct binary instruction encoders and NCG lowering covering AArch64 (PAC/BTI, frame/unwind), x86_64, RISC-V 64, ARM32/Thumb-2, PowerPC64 ELFv2, and s390x with simulator oracles and external readobj/codesign verification. **Impact:** Broad 64-bit and 32-bit ISA coverage under one pure-Haskell CodeAtom pipeline. | `native-hs/codegen/AArch64NcgPacBti.hs`, `native-hs/codegen/AArch64NcgFrame.hs`, `native-hs/codegen/X86_64ImageEmit.hs`, `native-hs/codegen/Rv64ElfEmit.hs`, `native-hs/codegen/Arm32CodeGen.hs`, `native-hs/codegen/Ppc64Elf64Writer.hs`, `native-hs/codegen/S390xElf64Writer.hs` | `SHIPPED` |
| `MOD-021` | CoreCLR 10 & WasmGC | **Pure-Haskell CoreCLR 10 ECMA-335 CIL Emitter & NativeAOT Pipeline** | Lowers MSTG/JSTG directly to verified ECMA-335 .dll assemblies (CilDllWriter.hs, JstgToCil.hs, GhcClrRtsGen.hs) with ARM64 Volatile.Write publication barriers and NativeAOT ilc pipeline integration. **Impact:** Runs Haskell natively on .NET 10 RyuJIT and NativeAOT without dotnet/csc compile-time dependencies. | `native-hs/clr/CilDllWriter.hs`, `native-hs/clr/JstgToCil.hs`, `native-hs/clr/GhcClrRtsGen.hs`, `native-hs/clr/PeCliVerifier.hs`, `native-hs/clr/ClrIlcPipeline.hs` | `QUALIFYING` |
| `MOD-022` | CoreCLR 10 & WasmGC | **WasmGC Binary Emitter & Zero-Table externref Host-VM FFI (ADR-0032)** | Emits WasmGC struct/array GC bytecode directly from MSTG with unified managed Host-VM FFI (HostVmFfiAst) and zero-table JavaScript externref interop verified by wasmtime compile. **Impact:** Managed-GC WebAssembly compilation sharing the exact MSTG 3.0 middle-end with JVM and CLR. | `native-hs/wasmgc/MstgToWasmGc.hs`, `native-hs/wasmgc/WasmGcBinaryWriter.hs`, `native-hs/wasmgc/WasmGcJsFfiLower.hs`, `native-hs/wasmgc/WasmGcExnDispatch.hs`, `native-hs/codegen/HostVmFfiAst.hs`, `docs/adr/0032-managed-host-vm-ffi.md` | `QUALIFYING` |
| `MOD-023` | ghcd Daemon (LSP/DAP/MCP) | **Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp)** | One warm process owns the (H_sig, H_sem, H_mstg) store and .pkg-cas mmap, serving batch CLI (ghc --diagnostics=json), LSP 3.17 (zero .hie/hiedb), zero-deopt lazy/time-travel DAP (DapRuntimeGate), and agent-native MCP with speculative zero-disk WorkspaceEpoch overlays. **Impact:** Eliminates multi-GB HLS state duplication, JDWP whole-JVM deoptimization, and stateless agent bash-fork churn. | `native-hs/ghcd/GhcdMain.hs`, `native-hs/ghcd/LspServer.hs`, `native-hs/ghcd/GhcdDapEngine.hs`, `native-hs/ghcd/DapRuntimeGate.hs`, `native-hs/ghcd/GhcdMcpMain.hs`, `native-hs/ghcd/GhcdMcpEpoch.hs`, `native-hs/ghcd/GhcDiagnosticsJson.hs`, `jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java` | `SHIPPED` |
| `MOD-024` | CCS & JFR Profiling | **Cost-Centre Stacks (CCS), -prof Ways & Causal Laziness JFR Telemetry** | Stores lexicalCostCenterId on static Info descriptors (0 bytes per heap Thunk/Con), tracks Fiber.currentCostCenterId and activeThunkUpdateDepth across ThunkUpdate/Catch/Prompt frames, and emits C2-folded JFR ThunkForceEvent and SpaceLeakDetectedEvent diagnostics. **Impact:** Attributes laziness leaks to both lexical producer and forcing consumer at < 1% off-path overhead. | `jvm/rts/src/ghcjvm/rts/CostCentreStack.java`, `jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java`, `jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java` | `SHIPPED` |
| `MOD-025` | ArtifactABI & Reproducibility | **Four-Layer Self-Describing ArtifactABI Stamps & Cross-Rebuild Reuse** | Splits ABI identity into abiWireSchemaHash, abiCallingAndClosureHash, abiRtsAndPrimopHash, and abiExportedInterfaceHash plus TargetProfileId and non-invalidating BackendPassEpoch (--reuse-abi / --regen-codegen). **Impact:** Eliminates whole-world rebuilds when compiler binaries change without ABI changes; regenerates only CodeAtoms on pass-epoch bumps. | `native-hs/mstg/ArtifactAbi.hs`, `native-hs/mstg/AbiReusePlanner.hs` | `SHIPPED` |
| `MOD-026` | Upstream Testsuite & Oracles | **Identical Upstream runtests.py target_wrapper & 10,796-Test Pixel Matrix** | Drives unmodified upstream GHC 9.14 testsuite/ through runtests.py --config target_wrapper across all canonical variants, recording per-test longitudinal pixel status with pinned catalog_sha256. **Impact:** Direct apples-to-apples compatibility measurement against Stock GHC 9.14 across 10,796 tests. | `scripts/run_upstream_runtests.py`, `scripts/testsuite_pixel_matrix.py`, `docs/reports/testsuite-pixel-normal.json` | `QUALIFYING` |
| `MOD-027` | Upstream Testsuite & Oracles | **Same-Source Benchmark Provenance & Anomaly Auditor (A1-A7)** | Enforces SHA-256 identical .hs source provenance, byte-identical stdout, seeded-input canary checks, and automated anomaly auditing (A1-A7) rejecting hand-coded target benchmark kernels from dashboard ingestion. **Impact:** Guarantees every head-to-head performance ratio compares genuine end-to-end compilation of the same Haskell source. | `scripts/ingest_wave_results.py`, `scripts/audit_perf_dashboard.py`, `scripts/perf_dashboard.py`, `docs/reports/perf-history.json` | `SHIPPED` |
| `MOD-028` | Distribution & Tooling | **Flag-Sprawl Governance & Standalone Toolchain Cleanup** | Tracks all 383 flags/env/sysprops in flag-sprawl-registry.json (46 keep-user, 80 keep-diagnostic, 42 retire-commit-default, 215 retire-dead) and actively progresses multi-platform release packaging (.deb/APT, .rpm/DNF, ghcup, Nix/OCI) and Alpha.1 liblink cleanup. **Impact:** Prevents experimental flag accretion while moving release-distribution (75% prod) and flagship-apps (10% full upstream across 9 apps; 10/10 probes done) toward production. | `docs/reports/flag-sprawl-registry.json`, `docs/reports/flagship-apps-status.json`, `scripts/verify_release_pipeline.py`, `scripts/run_flagship_apps_matrix.py`, `scripts/run_stackage_matrix.py` | `IN_PROGRESS` |
| `MOD-029` | Dashboard Cockpit | **Unified 7-Page Self-Contained HTML Cockpit & Fail-Closed Consistency Gate** | Standardized light/dark cockpit chrome (dashboard_chrome.py), canonical variant registry (compiler_variants.py), external node --check JS validation (check_dashboard_js.py), and cross-panel consistency auditing (check_all_dashboards.py). **Impact:** Zero external CDN dependencies, mechanical prevention of template/JS/math regressions, and honest track reporting. | `scripts/dashboard_chrome.py`, `scripts/compiler_variants.py`, `scripts/check_dashboard_js.py`, `scripts/check_all_dashboards.py`, `scripts/refresh_all_dashboards.py`, `scripts/render_project_dashboard.py`, `scripts/render_estimation_dashboard.py`, `scripts/render_flagship_dashboard.py`, `scripts/render_stackage_dashboard.py` | `SHIPPED` |
| `MOD-030` | Frontend & CPP | **Dependent Haskell Add-On Track (Isolated Off master)** | Experimental Dependent Haskell branch developed strictly off master to keep core stable-ghc-ng-9.14 compatibility and upstream rebase surface clean. **Impact:** Zero risk to stable-ghc-ng-9.14 release stability while preserving forward research velocity. | `docs/reports/project-tracks.json` | `ISOLATED` |
| `MOD-031` | Distribution & Tooling | **Standalone liblink & Declarative Toolchain (Abolishing system-cxx-std-lib & ghc-toolchain)** | Extracts host dynamic-object loading into standalone ISO-C liblink (LibLink.h/LibLink.c, zero Rts.h or stgMallocBytes coupling) and replaces configure-time ghc-toolchain probing and the fake system-cxx-std-lib package unit with a fail-closed declarative target-triple plan (PlatformToolchain.hs). **Impact:** Decouples RTS/linker development from the compiler behind a minimal .h contract and eliminates host-probe cross-compilation breakage. | `docs/architecture/ALPHA1-LIBLINK-TIMERMANAGER.md`, `docs/architecture/ALPHA1-ABOLISH-GHC-TOOLCHAIN.md`, `native-hs/driver/liblink/LibLink.h`, `native-hs/driver/liblink/LibLink.c`, `native-hs/driver/toolchain/PlatformToolchain.hs`, `scripts/alpha1_toolchain_plan.py`, `patches/stable-ghc-alpha1/pr202-liblink-standalone.patch`, `patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch`, `tests/foundation/test_alpha1_liblink_timermanager_triad.py`, `tests/foundation/test_alpha1_abolish_ghc_toolchain_triad.py` | `IN_PROGRESS` |

<a id="chapter-2"></a>
## Chapter 2 — Warm Frontend, Zero-Temp-File Pipeline, NativeHsCpp & mmap .pkg-cas

Stock `ghc -O2 -c` and `cabal build` spend a large fraction of compile time outside typechecking, optimization, and codegen. Five distinct I/O and subprocess taxes compound on real workspaces — especially on macOS APFS and Nix-store environments with 100+ package-db directories.[^ch02-1] `ghc-ng` retires all five with a zero-temp-file, zero-subprocess, `mmap`-backed frontend pipeline.

### 2.1 Retiring Stock GHC's Five Compile-Time Taxes

| Stock GHC Cost Center | Operational Bottleneck | `ghc-ng` Replacement |
|---|---|---|
| **`GHC.Unit.Finder` probing** | `O(N_search_dirs × M_imports)` `stat`/`open` probes for `.hi`, `.dyn_hi`, `.hi-boot`, `.o`, `.dyn_o` across 100+ unit directories. | In-memory `UnitId -> .pkg-cas` map; `O(1)` SwissTable symbol lookup inside one `mmap`ed pack per depended-upon unit. |
| **Eager `GHC.Iface.Binary`** | Deserializes entire transitive `.hi` files into boxed heap closures even when importing two functions from `Data.Map`. | Tiered lazy `.pkg-cas` Section 4: faults a 64-byte per-`DeclSCC` header plus a 40–120 B `TypeBlobSlice`; decodes `UnfoldingBlobSlice` only if selected by the inliner. |
| **External `cc -E` & `/tmp` sprawl** | Spawns `clang -E -traditional` and writes `/tmp/ghc<pid>_0/*.hscpp`, `*_stub.c`, `.ll`, `.bc`, `.s`, `.o`, `.dyn_o`. | In-memory `NativeHsCpp`, `NativeUnlit`, and direct binary writers verified under poisoned `PATH=""`. |
| **`-dynamic-too` double pipeline** | Compiles every module twice (`.o` + `.dyn_o`, `.hi` + `.dyn_hi`) solely so `iserv`/`GHCi` can `dlopen` host code for Template Haskell. | `-dynamic-too` accepted as a zero-cost compatibility no-op (`PureTH`, weak hidden classes, and PIC `__ghc_entry_got[infoId]`). |
| **Monolithic `.hi` cascades** | Conflates signatures, instances, `IdInfo`, unfoldings, and compiler binary hash into one module-level fingerprint. | Four-layer `ArtifactAbi` plus per-`DeclSCC` `(H_sig, H_sem, H_mstg)` early cutoff (`0` downstream recompiles on unreferenced sibling edits). |

### 2.2 In-Memory `NativeHsCpp` & `NativeUnlit`

External C preprocessors introduce platform drift (GNU `cpp` vs. Apple `clang -E -traditional`), process-fork latency (8–25 ms per spawn under macOS EndpointSecurity/AMFI), and temporary `.hscpp` files on disk. `ghc-ng` replaces them with pure-Haskell in-memory preprocessing[^ch02-2]:

- **`NativeHsCpp`** implements Haskell's `-traditional` CPP dialect over in-memory byte streams, handling `{-# LANGUAGE CPP #-}`, macro expansion, `#if`/`#elif`/`#else`/`#endif`, and `#line` / `{-# LINE #-}` coordinate rewrites without touching `/tmp`.
- **`NativeUnlit`** strips Bird-track (`>`) and LaTeX (`\begin{code}`) literate Haskell in memory with exact line-number preservation.
- **`HsCppCacheKey`** computes deterministic preprocessor cache keys from active macro definitions and include digests. Combined with per-chunk macro dependency masks in `GreenCst`, editing a `#define` invalidates only the chunks whose token stream depends on that macro.

### 2.3 Incremental Layout-Checkpointed Green CST

Haskell's offside rule (`where`/`let`/`do`/`of`), nested block comments (`{- ... -}` vs. `{-# INLINE #-}`), multiline strings, `\ ... \` string gaps, and opaque `[qq|...|]` QuasiQuotes make naive column-0 chunking unsound. `GreenCst`[^ch02-3] solves this with **module-root indentation-aware block chunking**:

1. **Module-root layout anchor:** Recovers the module header (`module M ... where` or explicit `{ ; }` braces) and anchors chunk boundaries to the module body's top-level layout column (or brace-depth-0 `;` separators).
2. **Normative lexer mode stack:** Tracks nested block comments, pragmas (`{-# LINE #-}` / `{-# COLUMN #-}` recorded as span rewrites), string gaps, and QuasiQuote islands so layout suspends accurately inside lexical islands.
3. **`FlatInfixChain` green nodes:** Operator expressions, patterns, and types parse into flat unresolved chains; fixity re-association runs post-rename against `(imported ∪ local) FixityEnv` (hashed into `H_sig`), so a fixity change re-associates only affected spines without re-lexing.
4. **Typed error recovery:** Incomplete edits produce immutable `ExprHole`, `TypeHole`, `PatHole`, or single-chunk `DeclErrorStub` nodes while 99% of unchanged subtrees stay structurally shared across epochs (`O(1)` clone on edit, 1–3 chunks re-lexed per keystroke).

### 2.4 Abolition of `-dynamic-too` Double Compilation

Upstream `-dynamic-too` exists almost exclusively so `iserv` and `GHCi` can `dlopen` host code, forcing batch builds to pay nearly 2× backend CPU and disk I/O for `.dyn_o` and `.dyn_hi`. In `ghc-ng`[^ch02-4]:

- Pure Template Haskell splices run in-process via `PureTH` on `BCOv2` (Chapter 4) — zero `iserv`, zero `dlopen`.
- Hot evaluation and privileged plugins run as weak hidden classes inside `CasHotEvalWorker` (Chapter 6) — never host `.dyn_o`.
- Native `CodeAtom`s dispatch through position-independent `__ghc_entry_got[infoId]` tables (Chapter 7), valid for both static PIE executables and shared libraries.

`-dynamic-too` is therefore accepted as a zero-cost compatibility no-op emitting one unified artifact set.

### 2.5 Zero-Copy `mmap` `.pkg-cas` v1 Layout

Prebuilt units ship as a single `mmap`-able **`.pkg-cas`** (Package Interface & Atom Pack) file[^ch02-5] with six binary regions:

- **Fixed `Header` (128 B) + `AuthPrefix` (64 B) + `TOC`:** Versioned magic, `ArtifactAbi` stamp, content root digest, and section directory.
- **Section 1 — Interned String, Module & Re-Export Pool:** Deduplicated UTF-8 symbol names and module tables mapped read-only with zero heap allocation.
- **Section 2 — SwissTable Symbol & Module Hash Index:** `O(1)` open-addressed lookup from `(ModIdx, OccName)` to `DeclSCC` slot with zero filesystem probes.
- **Section 3 — Coherence & Rewrite Index:** Compact indexed tables for class instances, type/data family instances, `RULES`, and `COMPLETE` pragmas.
- **Section 4 — Lazy Per-`DeclSCC` Interface Table:** Fixed 64-byte records storing `H_sig`, `H_sem`, `H_mstg`, `TypeBlobSlice`, `UnfoldingBlobSlice` (`.bcore`), and `SrcSpanSlice`. Unreferenced functions cost zero I/O beyond their index slot.
- **Section 5 — Target `CodeAtom` / Bytecode Arena** plus optional cold TOC sections (`"DOCS"` for zero-`.haddock` LSP hover, `"HDRS"`, `"LINK"`, `"BKPK"`).

[^ch02-1]: Zero-I/O pipeline & `.pkg-cas` specification: `docs/architecture/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md`.
[^ch02-2]: Pure-Haskell preprocessing: `native-hs/frontend-tools/NativeHsCpp.hs`, `native-hs/frontend-tools/NativeUnlit.hs`, `native-hs/frontend-tools/HsCppCacheKey.hs`.
[^ch02-3]: Incremental concrete syntax tree: `native-hs/ghcd/GreenCst.hs`.
[^ch02-4]: `-dynamic-too` compatibility check: `native-hs/mstg/PkgCasDynamicTooCheck.hs`.
[^ch02-5]: `.pkg-cas` v1 binary format, reader, and writer: `native-hs/mstg/PkgCasFormat.hs`, `native-hs/mstg/PkgCasReader.hs`, `native-hs/mstg/PkgCasWriter.hs`.

<a id="chapter-3"></a>
## Chapter 3 — Declaration-Level SCCs (DeclSCC) & Two-Tier Content-Addressed Compilation

Legacy GHC treats `.hs` files as the atomic unit of dependency scheduling, interface fingerprinting, and recompilation — causing `.hs-boot` boilerplate, god-module serial bottlenecks under `-jN`, and whole-module `.hi` invalidation cascades. `ghc-ng` dissolves file boundaries into **minimal Tarjan Declaration-Level Strongly Connected Components (`DeclSCC`)** backed by a **two-tier content-addressed store (CAS)** and **bit-for-bit `-j1 == -j8` determinism**.

### 3.1 Four Disjoint Identifiers: `SymId`, `H_sig`, `H_sem`, and `H_mstg`

Symbol identity and content hashes serve strictly disjoint roles[^ch03-1]:

1. **`SymId = (UnitIdHash, ModSymIdx, NameSpaceTag, OccStrIdx)` — Stable Symbol Identity:** Key for IDE inverted indices (`DefKey` in `SymbolSidecar`). Independent of content hashes so go-to-definition and reference graphs survive edits to a declaration's body or signature.
2. **`H_sig` — Interface Early-Cutoff Firewall:** Hashes a declaration's exported signature, elaborated kind and `forall` binder visibilities (`Specified` vs. `Inferred` — load-bearing for `TypeApplications`), `FixityEnv`, and `TyCon`/`Class` headers.[^ch03-2] When a callee's RHS body changes but its `H_sig` is unchanged, callers are not re-typechecked.
3. **`H_sem` — Transitive Pre-Inlining Core Merkle Hash:** Computed over α-normalized De Bruijn `Core` SCCs with `SourceNote` ticks stripped into a sidecar `SymbolDictionary`. External references embed callees' `H_sem` transitively (`encVarRef`), keying `CoreSemCache` entries (`OptFacts`, unfoldings, `PropertyReceipt`s) and `PureTH` splice results.[^ch03-3]
4. **`H_mstg` — Post-`MstgOpt` Backend Codegen Hash:** Computed over post-optimization minimal Tarjan SCCs with scoped De Bruijn local binders, `ExtRef(H_dep, projIdx)` cross-SCC edges, and **1D Weisfeiler-Lehman (WL) partition-refinement tie-breaking** (`SelfEdge` sentinel + canonical `MutualRef(0..k-1)` ordering) for symmetric mutual recursion (`evenN`/`oddN`). ADTs hash structurally with opt-in `NominalTag` salts so distinct domain `newtype`s (`Usd` vs. `Eur`) never alias.[^ch03-4]

### 3.2 `.hs-Boot`-Free Mutual Recursion & Signature Cut-Point Parallelism

`DeclSccGraph` and `WorkStealingDriver` lift SCC granularity to top-level surface declarations across an entire unit[^ch03-5]:

- **Wave 1 (Unit-Wide Header Checking & Sealed `InstanceEnv`):** All `data`/`newtype`/`type`/`class`/type-family headers and `instance` heads across every file form `TypeDeclSCC`s (`typeSccGraph`). They are checked once per epoch and sealed into an immutable, deterministic `InstanceEnv` so typeclass coherence never depends on worker scheduling order.
- **Wave 1b (Iterative `PureTH` Splice Staging):** Top-level splices evaluate their minimal `spliceCone` in-process via `PureTH` (Chapter 4), materialize synthesized declarations, and re-seal Wave 1 before value checking begins.
- **Wave 2 (Value `DeclSCC` Work-Stealing with Signature Cut-Points):** Value checking runs over `valueGraphCut`, dropping the `caller -> callee` edge whenever the callee carries a valid top-level signature cut-point (zero `PartialTypeSignatures` wildcards and fully elaborated `Specified`/`Inferred` `forall` visibilities). Callers typecheck concurrently with callees' RHS bodies across all cores, joining on `H_sem` unfolding summaries at `Core2Core` inlining time. Unannotated bindings retain inferred-type DAG edges (`valueGraphFull`).
- **Eliminating `.hs-boot`:** Cross-file type cycles (`A.T <-> B.U`) and cross-file value cycles (`A.f <-> B.g`) form ordinary multi-file Tarjan `DeclSCC`s. Legacy `.hs-boot` files and `{-# SOURCE #-}` pragmas degrade to optional signature assertions for unmodified upstream packages.

On the 207-module `native-hs` qualification corpus[^ch03-6], `DeclSccGraph` proves acyclic module layering and hashing invariance (`scc_count == module_count == 207`, `cyclic_sccs == []`, max DAG depth 7, 550 intra-slice edges, `0` `.hs-boot` files), passing `207/207` comment-invariance, `207/207` whitespace-invariance, `4/4` α-equivalence invariance, and `4/4` semantic-change sensitivity checks with exact two-pass `H_sem`/`H_mstg` determinism. Cross-file mutual-recursion cycle resolution without `.hs-boot` is verified separately by the `DeclSCC` topological frontend suite (`998/998` checks green across 6 targets).[^ch03-6]

### 3.3 CAS Lookup & Dependency Flow

> **Figure 3.1 (DeclSCC & Two-Tier CAS):** Unit `DeclSCC` Graph (Wave 1 seal / Wave 1b `PureTH` / Wave 2 cut-point parallel) -> `H_sig` firewall (0 caller re-TC) -> `H_sem` Core Merkle (`CoreSemCache`) -> `H_mstg` post-`MstgOpt` (Tarjan + 1D WL) -> `mmap` `.pkg-cas` v1/v2 (`-j1 == -j8` deterministic, Bloom/SLSA/Dict/Quorum sync).

### 3.4 Bit-for-Bit `-j1 == -j8` Determinism & Four-Layer `ArtifactAbi`

Parallel compilation in stock GHC can perturb `Unique` allocation order across worker threads. `ghc-ng` enforces strict `-j1 == -j8` bit-for-bit determinism[^ch03-7] via three mechanisms:

1. **Scoped De Bruijn numbering** replaces ambient `UniqSupply` counters inside canonicalized `H_sem` and `H_mstg` representations.
2. **Deterministic canonical SCC ordering** (UTF-8 binder keys + 1D WL refinement) guarantees identical emission order regardless of which thread completes a `DeclSCC` first.
3. **Four-layer `ArtifactAbi` stamps:** Separates `abiWireSchemaHash`, `abiCallingAndClosureHash`, `abiRtsAndPrimopHash`, and `abiExportedInterfaceHash` plus `TargetProfileId` and a non-invalidating `BackendPassEpoch`. Rebuilding the compiler binary without changing the four ABI layers reuses cached artifacts (`--reuse-abi`), while bumping only `BackendPassEpoch` regenerates backend `CodeAtom`s directly from cached `H_mstg` (`--regen-codegen`) without re-running the frontend.[^ch03-8]

### 3.5 `.pkg-cas` v2: Distributed CAS, Merkle Sync, SLSA Provenance & Quorum Trust

`.pkg-cas` v2 extends local `mmap` packs across teams, CI farms, and offline replicas through four layers[^ch03-9]:

- **Bloom batch delta negotiation & signed GC:** Local caches send a compact Bloom pre-screen (`buildLocalFilter`) so remote CAS indexes return the exact missing-object batch delta in one round trip (`negotiateMissingBatch`) with zero false negatives, paired with signed epoch-stamped mark-sweep GC and tombstone compaction.
- **Self-healing mirrors & SLSA/in-toto provenance:** Corrupt or missing blobs detected by SHA-256 mismatch heal automatically from ordered mirrors (`healCasStoreFromMirrors`), streaming-verifying each object and its Merkle closure inclusion against the pinned epoch root before atomic commit, with canonical SLSA/in-toto attestations.
- **Trained-dictionary framed compression:** Deterministically trains a shared token dictionary over Boot-207 binary snapshots (`trainCanonicalDict`, pinned by `dict_sha256`), applying LZ77 + canonical Huffman framing (`encodeCompressedCas` / `decodeCompressedCas`) while preserving pre-compression MSTG SHA-256 addressing and anti-zip-bomb fuzz hardening.
- **`K`-of-`N` quorum release trust & rollback gate:** Verifies release trust roots over sorted unique signer IDs (failing closed on unsorted order `s18-order`, duplicate replay `s18-dup`, unknown member `s18-member`, bad signature `s18-sig`, or insufficient quorum `s18-quorum`), propagating signed CRLs across offline replicas with a zero-downgrade rollback gate.

[^ch03-1]: Content-addressed compilation & identity separation design: `docs/architecture/CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md` and `docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`.
[^ch03-2]: `H_sig` implementation: `native-hs/ghcd/IncrementalChecker.hs` and `native-hs/mstg/PkgCasWriter.hs`.
[^ch03-3]: Pre-inlining Core `H_sem` hasher & summary cache: `native-hs/mstg/CoreSemHasher.hs` and `native-hs/mstg/CoreSemCache.hs`.
[^ch03-4]: Post-`MstgOpt` `H_mstg` & structural ADT hashing: `jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java` and `jvm/compiler/src/ghcjvm/compiler/cas/TyConHasher.java`.
[^ch03-5]: Unit-wide `DeclSCC` graph & work-stealing driver: `native-hs/declscc/DeclSccGraph.hs` and `native-hs/declscc/WorkStealingDriver.hs`.
[^ch03-6]: Boot-207 qualification receipt & `DeclSCC 998/998` evidence: `docs/reports/cas-boot207-qualification.json` and `docs/reports/project-tracks.json`.
[^ch03-7]: `-j1 == -j8` reproducibility & multi-target CAS store: `native-hs/declscc/DeclSccReproWaves.hs`, `native-hs/declscc/DeclSccAbiCasStore.hs`, `native-hs/declscc/DeclSccTargets.hs`.
[^ch03-8]: Four-layer `ArtifactAbi` & reuse planner: `native-hs/mstg/ArtifactAbi.hs` and `native-hs/mstg/AbiReusePlanner.hs`.
[^ch03-9]: `.pkg-cas` v2 distributed CAS slices: `native-hs/mstg/PkgCasSlice15.hs`, `native-hs/mstg/PkgCasSlice16.hs`, `native-hs/mstg/PkgCasSlice17.hs`, `native-hs/mstg/PkgCasSlice18.hs`.

<a id="chapter-4"></a>
## Chapter 4 — PureTH: Hermetic IO-Free Template Haskell (Zero iserv)

In stock GHC, Template Haskell (`-XTemplateHaskell`) requires either linking dynamic host libraries (`-dynamic-too`) or spawning an external `iserv` subprocess over a binary pipe tied to exact GHC and `.so`/`.dylib` ABI layouts. Cross-compilation breaks when the target cannot run host `iserv`, incremental builds suffer from opaque `qRunIO` side effects, and sandboxing untrusted packages is impractical.

`ghc-ng` replaces `iserv` on all pure splices and deriving macros with **`PureTH`** — a hermetic, IO-free, in-process Template Haskell evaluator running on the deterministic `BCOv2` bytecode engine.

### 4.1 In-Process Evaluation on `BCOv2` (Zero `iserv`)

Instead of compiling splice dependencies to native `.dyn_o` for an external `iserv` process, `PureTH` evaluates splices directly inside the compiler or `ghcd` daemon[^ch04-1]:

- **Minimal splice cone extraction:** `spliceCone` computes the exact transitive `DeclSCC` cone required by a top-level `$(...)` or typed `$$(...)` splice — never forcing whole-module compilation of unrelated siblings.
- **Target-independent `BCOv2` execution:** `PureThAst` and `PureThBcoV2Eval` lower the splice cone onto the fuel-bounded (`ecFuel`) deterministic bytecode interpreter `BCOv2`. Because `BCOv2` runs in-process over canonical IR values, the exact same splice executes identically whether targeting `temurin-jar`, `graal-jar`, `ghc-ng-ncg`, `ghc-ng-llvm`, CoreCLR 10, or WasmGC.
- **Wave 1b staging in `ghcd`:** During incremental compilation and LSP editing, top-level splices evaluate against Wave-1-sealed headers, materialize synthesized `TyCon`/`Instance`/value declarations, and re-seal Wave 1 within a bounded fixpoint limit (`[Design Spec: default 3 rounds]`) before Wave 2 value typechecking begins.[^ch04-2]

### 4.2 Fail-Closed Hermetic Impurity Gate

Reproducibility and speculative IDE/agent evaluation require a strict boundary between pure metaprogramming and arbitrary host I/O. `PureThImpurityGate`[^ch04-3] enforces purity both **statically** (AST walk over `Exp`/`Dec`/`Pat`/`Type` and quote bodies) and **dynamically** (`checkEvalTrace` over primops and services observed on `BCOv2`):

- **Allowed pure `Q` operations:** AST construction (`Exp`, `Dec`, `Type`, `Pat`), deterministic fresh name generation (`newName` seeded from the splice's `DeclSCC` address), pure reification (`reify`, `reifyInstances`, `reifyFixity`, `reifyConStrictness`) against sealed Wave-1 headers, and deterministic deriving macros (`deriveJSONWith`, `makeLenses`, `makePrisms`, `makeClassy`).[^ch04-4]
- **Refused impure categories (15 explicit `ImpurityCategory` constructors, fail-closed):** `CatRunIO`, `CatFileIO`, `CatDirIO`, `CatEnvIO`, `CatClockIO`, `CatNetworkIO`, `CatProcessIO`, `CatForeignPtr`, `CatStorable`, `CatWordSizeProbe`, `CatEndiannessProbe`, `CatSystemInfo`, `CatForeignImport`, `CatIservRpc`, and `CatUnsafePerform`. Any violation fails closed with a structured `ImpurityDiagnosis` carrying `(line, col, category, symbol, remediation)`.
- **Explicit IO-TH boundary:** Legacy packages requiring `runIO` (such as `file-embed` or git-rev probes) are isolated behind an explicit, auditable IO-TH fallback rather than weakening hermetic caching for purely syntactic splices (`[Design Estimate: 95%+ of ecosystem TH splices, e.g. aeson/lens deriving]`).

### 4.3 Content-Addressed Splice Caching

Because `PureTH` splices are pure functions of their AST and reified environment, `PureThCasCache`[^ch04-5] keys `SpliceCache` by a pair of hex SHA-256 digests (`CasKey`, computed via `MstgCasHasher.hashRaw`):

```haskell
data CasKey = CasKey
  { ckExprHash :: String  -- hex SHA-256 of canonical renderExp e
  , ckEnvHash  :: String  -- hex SHA-256 of canonical renderEnv (sliceEnv e env)
  }
```

- **Scoped environment slicing (`sliceEnv`):** Restricts `ReifyEnv` strictly to `TyCon`s, classes, variables, and data constructors mentioned in the splice expression. Editing comments, formatting, or unrelated declarations outside `spliceCone` leaves both `ckExprHash` and `ckEnvHash` unchanged (`[Design Target: sub-millisecond cache hit]`).
- **Cross-target sharing:** Because `CasKey` is independent of target ABI, a splice expanded during a `ghc-ng-ncg` build hits the same cache entry when cross-compiling to `temurin-jar`, CoreCLR 10, or WasmGC.
- **IDE & Agent safety:** In `ghcd --lsp` and `ghcd --mcp`, speculative agent patches run through `PureThImpurityGate` with zero disk writes (`0 B` overlay policy), preventing unreviewed splices from mutating the workspace.

[^ch04-1]: PureTH AST, `BCOv2` evaluator, cross-target driver, and splice cone: `native-hs/mstg/PureThAst.hs`, `native-hs/mstg/PureThBcoV2Eval.hs`, `native-hs/mstg/PureThCrossTarget.hs`, `native-hs/codegen/BcoV2Interp.hs`, `native-hs/declscc/DeclSccGraph.hs`.
[^ch04-2]: Wave 1b staging design specification: `docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`.
[^ch04-3]: Static + dynamic fail-closed impurity gate: `native-hs/mstg/PureThImpurityGate.hs`.
[^ch04-4]: PureTH corpus qualification receipt: `docs/reports/pureth-corpus-qualification.json`.
[^ch04-5]: Content-addressed splice cache: `native-hs/mstg/PureThCasCache.hs`.

<a id="chapter-5"></a>
## Chapter 5 — Resumable IRs (Freeze/Thaw) & MSTG 3.0 Optimization Pipeline

In stock GHC, internal intermediate representations (`Core`, `STG`, `Unarised STG`, `Cmm`) are write-only debug dumps: pretty-printed output strips `Unique` namespaces, `IdInfo`, `TyCon`/`DataCon` layouts, and coercions, and GHC cannot parse back its own `-ddump-cmm`. Meanwhile, `Cmm` commits irreversibly to an unmanaged CPS register-transfer machine (`Sp`/`Hp` bump nursery, raw tagged `StgClosure*` pointers, `TNTC`) that actively fights managed VMs and modern LLVM optimizers.

`ghc-ng` introduces two tightly coupled foundations: **Resumable, Losslessly Round-Trippable IRs (`Freeze`/`Thaw`)** and **`MSTG 3.0` (Managed STG)** as the unified multi-target optimization hub.

### 5.1 Resumable IRs (`Freeze`/`Thaw`) & Three Core Laws

Every major IR seam (`Core`, `STG`, `USTG`, `MSTG`, `Cmm`, `Bitcode`) separates cross-IR lowering morphisms (`IR_k -> IR_{k+1}`) from composable endomorphic `opt :: IR_k -> IR_k` pass pipelines while keeping the monolithic in-memory fast path zero-overhead.[^ch05-1]

To avoid the drift that doomed GHC 7.8's *External Core*, every seam uses **one canonical AST** with a single derived `Freeze`/`Thaw` codec projecting to both compact binary frames (`.bcore`, `.bstg`, `.bmstg`, `.bcmm`) and deterministic human-readable text/S-expr/JSON for golden tests and delta-debugging (`ghc-reduce`). Every resumable seam obeys three mechanically checked laws:

1. **Round-Trip Identity:** `thaw(freeze(ir)) === ir` and `freeze(thaw(bytes)) === bytes`, preserving every `IdInfo` (`DemandSig`, `CprSig`, `Arity`, `OneShotInfo`, `TagSig`, `CafInfo`), `TyCon`/`DataCon` layout, and foreign stub across all 207 `boot-archive` modules.
2. **Pipeline Commutation:** Monolithic `ghc -O2 -c M.hs` emits **byte-identical** `.class` / `.dll` / `.bc` / `.o` artifacts to breaking the pipeline across `stdin | stdout` Unix pipes (`ghc --emit-mstg - M.hs | ghc -x mstg --opt-mstg=... - | ghc -x mstg -c -`).
3. **`O(N)` Seam Linter:** Every resumable phase opens and closes with a structural and representation verifier (`-dcore-lint`, `-dstg-lint`, `-dmstg-lint`) so corrupt or fuzzed IR fails closed with a source-spanned diagnostic rather than panicking codegen.

### 5.2 Why `MSTG 3.0` Replaces `Cmm` as the Managed & Multi-Target Hub

The compiler forks cleanly after `unarise`[^ch05-2]:
- **`GHC.StgToCmm`** targets legacy unmanaged linear memory.
- **`GHC.StgToMstg`** emits **`MSTG 3.0`**, a single closed algebraic IR (`MstgModule`) whose representation lanes (`Ref`, `Word64`, `Int64`, `Float32`, `Float64`, `Void`, `Addr`) carry zero JVM-specific assumptions.[^ch05-3]

Choosing **Managed STG (`MSTG`)** over a passive *Normalized STG* lets `MstgOpt` express five mid-level managed-runtime constructs once and share them across JVM, CoreCLR 10, WasmGC, and Phase-B LLVM:

1. **Structured Managed Workers (`ManagedDirectCall`, `PureRecCall`, `UnboxedReturn`):** Lowers the 51%–58% of eligible functions into direct typed-register calls with explicit recursion-depth and fuel-quantum bounce edges back to the `Fiber` stack, plus first-class multi-lane unboxed returns (`$unboxed`) lowered to `ValueTuple<...>` on CLR, `Capability`-lane/Valhalla carriers on JVM, and multi-value returns on WasmGC/LLVM.
2. **Heap Lifecycle, Virtualization & TMC (`AllocSingleEntry`, `AllocSelector`, `SpeculativeEval`, `RegionVirtualCon`, `TmcLoop`):** Eliminates atomic blackhole overhead on one-shot thunks, scalarizes non-escaping `Maybe`/`Either`/`(,)` boxes across join points before host-JIT escape cliffs (HotSpot `BCEscapeAnalyzer`'s 150-byte limit), and rewrites strict list builders (`(++)`, `replicate`) into destination-passing `TmcLoop`s with release-freeze publication.
3. **Managed Slices & Strip-Mined SIMD (`ManagedSlice`, `SimdCountedLoop`):** Materializes block-local non-suspending slices (`Span<byte>` on CLR, hoisted `words[]`/`MemorySegment` on JVM) and strip-mines counted loops (`tile = targetProfile.simdTile`) so safe-point fuel checks hoist out of the inner loop, unlocking C2 `SuperWord`, Graal, RyuJIT `Vector128`/`Vector256`, and LLVM `LoopVectorize`.
4. **Explicit Memory-Model Publication Tags (`InitPlain`, `PublishConRef`, `PublishSharedRelease`):** Bridges the ARM64 difference between JVM (`JLS §17.5` `final` constructor-end `StoreStore` freeze) and CoreCLR (`ECMA-335` `initonly` emits no ARM64 `dmb ishst`), letting `ClassFileWriter` elide redundant barriers while `CilDllWriter` emits `Volatile.Write` (`stlr`) under `-N > 1`.
5. **Coalesced Safe-Point Allocation Accounting (`ChargeBytes`):** Hoists allocation-counter updates out of `<init>` constructors so host JIT escape analysis never aborts on allocation accounting.

### 5.3 General-Purpose Optimization Waves & Measured Trajectory

All optimization passes are strictly general-purpose algebraic rewrites — zero benchmark-name or constant special-casing — validated by SHA-256 identical `.hs` source benchmarking. The table below is rendered live from the [performance history](docs/reports/perf-history.json)[^ch05-4], comparing the Pre-Wave-1 baseline against the latest measured wave:

| Metric (Same-Source `.hs` Benchmarks) | Pre-Wave-1 Baseline | Latest Measured Wave |
|---|---|---|
| Snapshot ID | `2026-11-09-pre-wave1` | `2026-12-06-post-8468f4175-s66` |
| Paired Tier 1-3 Cells | 33 | 36 |
| Temurin 25 Warm Geomean (vs Stock Native) | 67.89x | **1.42x** |
| Temurin 25 Tier 1 / Tier 2 / Tier 3 Warm | 32.85x / 68.94x / 144.79x | **0.79x** / 1.58x / 2.17x |
| GraalVM 25 Warm Geomean (Tier 1-3) | not measured | **2.19x** |
| Upstream NoFib Norm Geomean (Temurin / GraalVM) | baseline fast only | n/a (0/0) / n/a (0/0) |

[^ch05-1]: Resumable IR architecture, codec, linter, and pipe driver: `docs/architecture/RESUMABLE-ROUNDTRIPPABLE-IRS.md`, `native-hs/mstg/MstgCodec.hs`, `native-hs/mstg/MstgLint.hs`, `native-hs/mstg/ResumableIrPipeMain.hs`.
[^ch05-2]: Managed STG rationale & post-`unarise` seam (ADR-0001): `docs/architecture/MSTG-MANAGED-STG-RATIONALE.md` and `docs/adr/0001-post-unarise-jstg-seam.md`.
[^ch05-3]: `MSTG 3.0` AST, optimizer, and in-tree pipeline: `native-hs/mstg/MstgAst.hs`, `native-hs/mstg/MstgOpt.hs`, `native-hs/mstg/MstgOptGeneral.hs`, `native-hs/mstg/InTreeMstgPipeline.hs`.
[^ch05-4]: Live benchmark history: `docs/reports/perf-history.json`.

<a id="chapter-6"></a>
## Chapter 6 — Codegen Deep Dive: JVM Bytecode & Explicit-Stack RTS (ghcjvm.rts.*)

The JVM backend (`temurin-jar` on Eclipse Temurin 25 and `graal-jar` on GraalVM 25) compiles Haskell `.hs` modules directly through `MSTG 3.0` into verified `.class` bytecode and deterministic `.jar` executables running on the pure-Java/FFM **`ghcjvm.rts.*`** runtime system.[^ch06-1]

### 6.1 Explicit Semantic `Fiber` Stack & Bounded Accelerators

In stock GHC, the RTS manages an explicit heap-allocated STG stack (`Sp`) so threads can suspend on MVars, capture delimited continuations (`cloneMyStack#`), grow stacks dynamically, and unwind cleanly under asynchronous exceptions. Mapping Haskell calls directly onto the Java call stack breaks all of these and turns Haskell recursion into unrecoverable `StackOverflowError`.

Instead, `ghc-ng` separates semantic control flow from host call frames[^ch06-2]:

- **Explicit `Fiber` Stack:** All semantic frames — `ThunkUpdate`, `CatchFrame`, `MaskFrame`, `ApplyFrame`, `AtomicallyFrame`, `PromptFrame`/`CaptureFrame`, and underflow frames — live on `Fiber`'s explicit stack arrays. At every semantic safe point, zero unique live Haskell state resides exclusively in Java locals or Java call frames.
- **Bounded Direct-Call Accelerators:** Eligible functions emit `$direct`, `$sdirect`, and `$jvmDirect` sibling entry points guarded by explicit per-kind Java-frame depth bounds:
  - `$jvmDirect` speculation: `MAX_JVM_DIRECT_DEPTH = 1024` and `JVM_DIRECT_QUANTUM = 4096` (`JvmDirectSupport`), keeping worker frames under 64 KB on a 1 MB carrier stack.
  - Per-kind `Fiber` direct bounds: `MAX_DIRECT_DEPTH = 24` (same-module direct calls), `MAX_APPLY_DIRECT_DEPTH = 256` (`Apply` direct-IO saturation chains), and `MAX_THUNK_DIRECT_DEPTH = 640` (inline `Thunk` force chains).
  - Direct tail-call budget: `TAIL_BUDGET = 24` default (`-Dghcjvm.codegen.tailBudget`, clamped to `16..32` in `Capability`).
  - Whenever depth or fuel expires — or on a lazy thunk, allocation slow path, or pending async exception — execution materializes its continuation onto `Fiber` and bounces cleanly to `Dispatcher`'s trampoline loop.

### 6.2 Heap Layout, `VarHandle` + `RtsLock` Thunk Protocol & `L4` Revert

Instead of generating a Java class per Haskell constructor (which explodes Metaspace and hurts JIT inlining), `ghcjvm.rts.*` uses compact, sealed generic heap carriers[^ch06-3]:

- **Generic `Con.*` Carriers:** `Con.W1`, `Con.W2`, `Con.R1`, `Con.R2`, `Con.W1R1`, plus array fallback (`[Design Target: 16–24 B under -XX:+UseCompactObjectHeaders]`), paired with a shared static `Info` descriptor carrying constructor tag, layout metadata, and zero-per-object `lexicalCostCenterId`.
- **Thunk & Blackhole Protocol (`ADR-0013` laws `L1–L5`, `L6` optional):** Every multi-entry `Thunk` transitions through three explicit states — **`UNEVALUATED = 0` -> `BLACKHOLE = 1` -> `INDIRECTION = 2`**:
  - **Lock-free uncontended claim & fast publish:** Entering an `UNEVALUATED` thunk claims it with a single `VarHandle` CAS (installing the owning `Fiber`), and uncontended publish completes via a single `setRelease` CAS while the slot still holds the bare claiming `Fiber` (structurally proving zero waiters exist), clearing captured free variables to prevent space leaks.
  - **`RtsLock`-serialized contended slow path:** On contention, a `ContendedBlackhole` is installed lazily and every waiter-affecting mutation (slow-path publish, waiter link/unlink, waiter drain, and revert) runs under `RtsLock.LOCK` so a publish can never orphan a concurrently parked waiter (zero lost wakeups). Contending `Fiber`s park through `Fiber.park` (`WaitEdge.Kind.BLACK_HOLE`), never `LockSupport.park` on carrier threads; self-reentry raises deterministic `<<loop>>`.
  - **Token-checked owner-death revert (`L4`):** When an asynchronous `throwTo` unwinds the evaluating `Fiber`, `L4` performs a token-checked revert under `RtsLock` back to `UNEVALUATED` and wakes parked waiters to re-enter.
- **RTS-Owned CAFs:** Constant Applicative Forms are registered and updated by `CafRegistry`, never via JVM `<clinit>`, eliminating sticky `ExceptionInInitializerError` poisoning if a CAF throws.

### 6.3 Explicit `Fiber` Stack, `Thunk` JMM & Hidden-Class State Architecture

> **Figure 6.1 (JVM RTS State Architecture):** Explicit `Fiber` Stack (`$jvmDirect` depth<=1024, per-kind `Fiber` bounds 24/256/640, `TAIL_BUDGET=24` -> `ThunkUpdate` / `Catch` / `Prompt` -> `Dispatcher.run()`) + `ADR-0013` (`L1–L5`, `L6` optional) Lock-Free Uncontended Claim + `RtsLock` Contended Thunk Lifecycle (`UNEVALUATED (0)` <-> `BLACKHOLE (1, Fiber)` with `L4` token-checked owner-death revert -> `INDIRECTION (2, WHNF)`) + `ADR-0031` weak hidden classes (`defineHiddenClassWithClassData(..., false)`) & `ADR-0005` JDK 25 FFM.

### 6.4 Weak Hidden-Class CAS Linking & Zero-Leak Hot Evaluation

For `ghcd --eval-cas`, REPL/eval lenses, and incremental verification, `CasHiddenLoader`, `CasLinkBootstrap`, and `CasHotEvalWorker` load transient SCCs without Metaspace leaks[^ch06-4]:

1. Every candidate SCC `.class` passes `Loader.check` deterministic bytecode verification and sandbox allowlist checks before loading.
2. Verified bytes are defined via `lookup.defineHiddenClassWithClassData(bytes, casClassData, false)` (`initialize = false`, **omitting `ClassOption.STRONG`**).
3. Cross-SCC calls bind through `CONSTANT_Dynamic` (`CasLinkBootstrap`), allowing HotSpot C2 and Graal JIT to constant-fold direct calls across content-addressed SCCs at full compiled speed while discarded candidate classes unload automatically under GC.

### 6.5 Standard JDK 25 FFM Native Boundary & Nix-Only Provisioning

Ordinary C FFI uses standard JDK 25 Foreign Function & Memory (`java.lang.foreign`) via `NativeBootstrap` and `NativeSegment` — zero JNI or `sun.misc.Unsafe` on ordinary downcalls/upcalls.[^ch06-5] Every native pointer carries an explicit owner/lifetime classification (use-after-close fails deterministically), callbacks register semantic roots and bound-thread state, and private GHC RTS headers, `foreign import prim`, and Cmm are classified explicitly rather than treated as ordinary C FFI.

All native C/C++ libraries (`zlib`, `gmp`, `libffi`, `sqlite`, and `cardano-node`'s `blst`, `secp256k1`, and VRF `libsodium` from `input-output-hk/iohk-nix` `iohkNix.overlays.crypto`) are provisioned exclusively via the pinned [Nix flake](flake.nix)[^ch06-5], never ad-hoc system or Homebrew installs.

### 6.6 Stock GHC Cmm/RTS vs. `ghc-ng` JVM Runtime + Temurin 25 vs. GraalVM 25

| Dimension | Stock GHC 9.14 (Native Cmm/RTS) | `ghc-ng` JVM (`temurin-jar` / `graal-jar`) |
|---|---|---|
| **Physical Heap & GC** | Custom generational copying/non-moving C RTS GC (`Hp` bump nursery) | Host JVM GC (G1/ZGC/Generational) + RTS semantic reachability |
| **Haskell Stack** | Heap-allocated `StgTSO` stack (`Sp`) | Explicit `Fiber` stack + bounded `$jvmDirect` (`1024`) & per-kind `Fiber` bounds (`24/256/640`) |
| **Concurrency** | M:N green threads (`Capability` + `StgTSO`) | M:N RTS `Fiber`s on `Capability`s (zero `Thread.interrupt` semantics) |
| **Native Interop** | Direct C ABI / `libffi` | Standard JDK 25 FFM (`Linker`/`MemorySegment`) + pinned Nix-flake libraries |
| **JIT Tier Comparison** | Ahead-of-time NCG (`-fasm`) / LLVM | **Temurin 25 (HotSpot C2):** `1.42x` Tier 1–3 warm geomean (`0.79x` Tier 1), `n/a` NoFib norm (0/0); **GraalVM 25:** `2.19x` Tier 1–3 warm geomean, `n/a` NoFib norm (0/0) (snapshot `2026-12-06-post-8468f4175-s66`, host `aarch64-darwin-3`, `docs/reports/perf-history.json`) |

[^ch06-1]: Pure-Haskell & JDK 25 bytecode emitters: `native-hs/codegen/ClassFileWriter.hs`, `native-hs/codegen/ExecutableJarAssembler.hs`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java`.
[^ch06-2]: Explicit `Fiber` stack, dispatcher ABI, and direct-call bounds (ADR-0002, ADR-0012): `jvm/rts/src/ghcjvm/rts/Fiber.java`, `jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java`, `jvm/rts/src/ghcjvm/rts/Dispatcher.java`, `jvm/rts/src/ghcjvm/rts/Capability.java`, `jvm/rts/src/ghcjvm/rts/ContinuationCapture.java`, `docs/adr/0002-explicit-semantic-stack.md`, `docs/adr/0012-dispatcher-execution-abi.md`.
[^ch06-3]: Generic carriers, `VarHandle`/`RtsLock` thunk protocol, and CAF registry (ADR-0013): `jvm/rts/src/ghcjvm/rts/Con.java`, `jvm/rts/src/ghcjvm/rts/Info.java`, `jvm/rts/src/ghcjvm/rts/Thunk.java`, `jvm/rts/src/ghcjvm/rts/ThunkUpdate.java`, `jvm/rts/src/ghcjvm/rts/CafRegistry.java`, `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`.
[^ch06-4]: Weak hidden-class CAS linking & bytecode verifier (ADR-0031): `jvm/rts/src/ghcjvm/rts/CasHiddenLoader.java`, `jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java`, `jvm/rts/src/ghcjvm/rts/Loader.java`, `jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java`, `docs/adr/0031-cas-condy-hidden-class-linking.md`.
[^ch06-5]: Standard JDK 25 FFM boundary & Nix flake provisioning (ADR-0005): `jvm/rts/src/ghcjvm/rts/NativeBootstrap.java`, `jvm/rts/src/ghcjvm/rts/NativeSegment.java`, `docs/adr/0005-native-ffi-profile-through-standard-ffm.md`, `flake.nix`.

<a id="chapter-7"></a>
## Chapter 7 — Multi-Target Codegen, Runtime Decoupling & Declarative Toolchains

Separating `MSTG 3.0` and pure-Haskell binary emitters from stock GHC's `Cmm`/subprocess pipeline lets **one compiler tree** target native LLVM bitcode, direct native machine code across six ISAs, CoreCLR 10 / NativeAOT, and WasmGC — with zero external `opt`/`llc` text-IR round-trips, zero `as`/`ld` subprocesses on the direct native path, and zero `dotnet`/`csc` compile-time dependencies.

### 7.1 Pure-Haskell Binary LLVM Bitcode (`.bc`, Zero `.ll` Text)

Upstream `GHC.CmmToLlvm` suffers from three compounding flaws[^ch07-1]: (1) streaming tens of megabytes of unstable ASCII `.ll` text via `SDoc` for `opt` to re-parse (`2×–4×` compile-time tax and constant LLVM version churn); (2) single-pass streaming placeholder prototypes producing `ptrtoint`/`inttoptr`/`bitcast` cast soup that blinds LLVM `BasicAA`, `SROA`, and `Inliner`; and (3) lowering from `Cmm` after CPS shredding has destroyed loops and SSA structure.

`ghc-ng` addresses all three in pure Haskell[^ch07-2]:

- **Direct binary `.bc` bitstream emission:** Emits LLVM 19+ opaque-pointer (`ptr`) binary bitcode streams directly with zero C++ `libLLVM` FFI link dependency and full `BitcodeReader` forward auto-upgrade compatibility.
- **Whole-module canonical prototype table & zero-cast discipline:** `LlvmProtoTable` and `LlvmCastEliminator` unify every symbol's `TyFun` signature across the module and imported interfaces before emitting bodies, gated by `LlvmIrQualityAudit` (`0` spurious `ptrtoint`/`inttoptr` casts, `100%` call-site prototype agreement) and external `llvm-bcanalyzer` + `opt -passes=verify`.
- **Phase-B structured `fastcc` SSA lowering:** Lowers `MSTG-Opt` workers directly to structured LLVM SSA loops with `phi` headers, aggregate returns, `noalias nonnull` fresh allocations, and post-freeze `!invariant.load` constructor field reads, spilling live GC pointers to `Sp` strictly along cold slow-path edges — unlocking LLVM `SCEV`, `LoopVectorize` (NEON/AVX), `SLPVectorizer`, and ThinLTO.

### 7.2 Abolishing `TNTC`: Post-`TNTC` Split Info Tables & GOT Dispatch

Stock GHC's Tables-Next-To-Code (`TNTC`) glues `StgInfoTable` data words inside `.text` immediately before entry labels (`((StgInfoTable*)entry_ptr)[-1]`). On modern hardware this pollutes L1 I-cache, violates Execute-Only Memory (`XOM`), faults on ARM64 `PAC`-signed pointers, misaligns 32-bit Thumb-2 (`bit 0 = 1`) addresses, and breaks Mach-O `-dead_strip` and ThinLTO.

`ghc-ng` replaces `TNTC` with **`GotInfoLayout`**[^ch07-3]:

- **Packed 64-bit closure header:** `(u64(infoId) << 32) | (u64(conTag) << 8) | u64(closureKind)` — zero memory indirection on evaluated constructor `case` dispatch.
- **Pure-instruction `.text` + `__ghc_entry_got[infoId]`:** Indirect entry indexes a dense GOT table (`__DATA_CONST` in static builds, or mutable `__DATA,__got` in `ghcd`), keeping `.text` 100% `XOM`/`PAC`/`BTI`/`CFG`/Thumb-2 clean and enabling **`< 0.5 ms` atomic 8-byte GOT hot-swap** (`[Verified Outcome: GotSplitInfoTableCheck 218/218 on aarch64-darwin / Design SLO S7]`) and native DAP breakpoints without touching `.text` or scanning the heap.
- **Cold `.rodata` `__ghc_info_table[infoId]`:** GC layout bitmaps, SRTs, and unwind metadata live in cold read-only descriptors outside the instruction stream.

### 7.3 Direct Native NCG & Mach-O / ELF64 / PE32+ / ELF32 Image Writers

Instead of emitting textual `.s` assembly and shelling out to external `as` and `ld`, `ghc-ng`'s direct native backend encodes machine instructions directly into content-addressed `CodeAtom`s, performs reachable-DAG dead-code elimination (`CodeAtom.linkReachable`), and writes executable and object images directly[^ch07-4]:

- **Binary image & debug writers:** Direct Mach-O (including ad-hoc codesigning), ELF64, PE32+, ELF32, and DWARFv5 debug/unwind emission.
- **Six-ISA native codegen coverage:** AArch64 (with PAC/BTI and frame/unwind), x86_64, RISC-V 64, ARM32/Thumb-2, PowerPC64 ELFv2, and s390x.

### 7.4 CoreCLR 10 / NativeAOT & Zero-Table WasmGC

Both additional managed backends consume the exact same `MSTG 3.0` middle-end:

- **CoreCLR 10 & NativeAOT (`QUALIFYING`):** Emits verified ECMA-335 `.dll` assemblies directly from Haskell (zero `dotnet`/`csc` compile-time dependency), honoring `MSTG`'s ARM64 `PublishSharedRelease` -> `Volatile.Write` publication barriers and `ConTmcR2` destination-passing TMC (`ilverify` clean).[^ch07-5]
- **WasmGC & Unified Host-VM FFI (`QUALIFYING`):** Emits WasmGC struct/array GC bytecode verified by `wasmtime compile`, paired with unified managed Host-VM FFI providing zero-table `externref` JavaScript interop.[^ch07-6]

### 7.5 Backend Architecture Comparison: Stock GHC vs. `ghc-ng`

| Backend Dimension | Stock GHC 9.14 | `ghc-ng` (`stable-ghc-ng-9.14`) |
|---|---|---|
| **IR Hub** | `Cmm` only (unmanaged CPS) | `MSTG 3.0` (managed + Phase-B SSA) & `CodeAtom` |
| **LLVM Pipeline** | Textual `.ll` -> `opt` -> `llc` -> `as` -> `ld` | Pure-Haskell binary `.bc` (`0` `.ll`, `0` spurious casts, `fastcc`) |
| **Native Info Tables** | Mandatory `TNTC` inside `.text` | Post-`TNTC` packed `InfoId` + `__ghc_entry_got` + `.rodata` `__ghc_info_table` |
| **Native Object/Link** | Textual `.s` -> external `as` -> external `ld` | Direct `MachOWriter` / `ElfWriter` / `PeCoffWriter` / `Elf32Writer` |
| **Managed Targets** | None upstream (JS/Wasm via Cmm/Stg) | JVM 25 (`.class`/`.jar`), CoreCLR 10 / NativeAOT (`.dll`), WasmGC (`.wasm`) |

### 7.6 Decoupling the Runtime, Linker & Toolchain (`liblink`, Minimal `.h` Contract & Declarative Toolchains)

Code generation is only half of a clean cross-compiler: the boundary between the compiler, its runtime system (RTS), its dynamic object linker, and the target platform's C/C++ toolchain must also be cleanly factored. Stock GHC entangles all four layers in ways that make independent testing, alternative runtimes, and reliable cross-compilation unnecessarily fragile.

> **Figure 7.1 (Runtime, Linker & Toolchain Decoupling):** Stock GHC 9.14's monolithic compiler/`rts/linker/`/`Rts.h`/`stgMallocBytes` coupling, fake `system-cxx-std-lib` virtual package, and configure-time `ghc-toolchain` subprocess probing vs. `ghc-ng`'s minimal versioned `.h` RTS/linker contract (`LibLink.h`), pluggable RTS implementations, standalone ISO-C `liblink`, and fail-closed declarative target-triple toolchain plan (`PlatformToolchain.hs`).

#### 7.6.1 Why the `liblink` Split Is the Right Approach to a Terrible Architecture — and the Clean RTS ↔ Compiler `.h` Contract

In stock GHC, the runtime linker (`rts/linker/`) is wired directly into the monolithic RTS: it allocates via `stgMallocBytes`, includes `Rts.h`, and reaches into capability, scheduler, and GC internals. That monolithic coupling is a terrible architecture: you cannot compile, unit-test, swap, or reason about the dynamic linker — or the RTS itself — independently of the entire compiler and Haskell heap.

The right target architecture is a **clean, versioned RTS ↔ compiler contract defined by a minimal `.h` header interface**, cleanly decoupling the two sides. Any RTS implementation — the native C RTS, the JVM RTS (`ghcjvm.rts.*`), or a future linear/custom RTS — can then be developed, tested, and evolved in complete isolation and simply **plugged into the compiler** so long as it satisfies the `.h` contract.

Extracting standalone **`liblink`**[^ch07-7] is the first concrete step along this boundary:
- **Minimal C header surface (`LibLink.h`):** Exposes three narrow, plain-ISO-C entry points over an opaque `LibLinkHandle`: `liblink_load(path, errbuf, errlen)` (preserving `dlopen(path, RTLD_NOW | RTLD_LOCAL)` eager relocation and handle-local symbol isolation), `liblink_resolve(handle, symbol)`, and `liblink_unload(handle)`.
- **Zero RTS coupling:** Plain `malloc`/`free` and POSIX `dlfcn.h` only — zero `Rts.h`, zero `stgMallocBytes`, and zero Haskell GC root entanglement. `nm -u` on `LibLink.o` shows only libc/`libdyld` undefined symbols, whereas an RTS-coupled translation unit calling `stgMallocBytes` fails standalone linking immediately.
- **Honest scope boundary:** Host dynamic shared-object loading (`dlopen`) is extracted cleanly, while static `.o` relocation (`Elf.c`/`MachO.c`) and archive loading (`LoadArchive.c`) that genuinely require RTS code-range/GC machinery stay in-tree until replaced by direct image writers and the full `.h` RTS ABI.

#### 7.6.2 Why `system-cxx-std-lib` Is Terrible

Stock GHC smuggles the target's C++ standard library (`-lc++` on Darwin, `-lstdc++` on GNU/Linux) through the Haskell package database as a fake virtual Haskell package called **`system-cxx-std-lib`**. That design is an architectural hack for three compounding reasons:

1. **Wrong abstraction layer:** C++ runtime link flags are a target-platform ABI property, not a Haskell library with modules, interfaces, or package-version semantics.
2. **Breaks relocatable and cross-compilation package databases:** Recording host-probed C++ link flags inside a package-db unit bakes build-machine assumptions into package metadata that must travel across targets and Nix stores.
3. **Pollutes dependency resolution:** Every C++-backed Haskell package has to declare a spurious Cabal dependency on a non-existent Haskell package just to pass one linker flag.

#### 7.6.3 Why `ghc-toolchain` Solves the Wrong Problem at the Wrong Layer

Stock GHC's configure step invokes **`ghc-toolchain`**, a probing executable that spawns C/C++ compiler and linker subprocesses to guess tool paths, `merge-objs` behavior, and C++ standard-library flags, baking those opaque host-probed observations into `settings`. That solves the wrong problem at the wrong layer:

- **Target toolchain capabilities are a declarative platform contract, not a heuristic runtime discovery problem.** Under cross-compilation, the build host's probe compiler and the cross-target linker routinely disagree, producing fragile configure-time failures and leaking host facts into cross-target `settings`.
- **Declarative, fail-closed replacement:** `ghc-ng` replaces both `ghc-toolchain` probing and `system-cxx-std-lib` with a **declarative per-target platform-toolchain plan** (`PlatformToolchain.hs` and `alpha1_toolchain_plan.py`)[^ch07-8]. Every supported target triple (`aarch64-darwin`, `x86_64-darwin`, `aarch64-linux`, `x86_64-linux`, `armv6-linux-gnueabihf`, `s390x-linux-gnu`, `ppc64-linux-gnu`) resolves `CC`/`CXX`/`LD`/`AR`/`NM`/`RANLIB`/`readelf`, `merge-objs` (`YES`/`NO`), and C++ runtime link words from a closed vocabulary (`-lc++`, `-lstdc++`, `-lm`, `-lc`) with **zero subprocess probing**. Unknown triples, conflicting overrides, or abolished `system-cxx-std-lib` / `ghc-toolchain` markers fail closed deterministically.

| Architectural Concern | Stock GHC 9.14 | `ghc-ng` Decoupled Target Design |
|---|---|---|
| **RTS ↔ Compiler Boundary** | Monolithic `Rts.h` + `stgMallocBytes` + `rts/linker/` coupling | Minimal versioned `.h` contract; pluggable RTSs + standalone ISO-C `liblink` |
| **C++ Runtime Linking** | Fake virtual Haskell unit `system-cxx-std-lib` in package DB | Explicit target link words (`-lc++` / `-lstdc++ -lm`) in declarative `settings` |
| **Toolchain Configuration** | Configure-time `ghc-toolchain` subprocess probing | Total, fail-closed target-triple table (`PlatformToolchain.hs`), zero probing |

[^ch07-1]: Binary LLVM bitcode & post-STG lowering plan: `docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md` and `docs/adr/0033-llvm-fastcc-without-ghccc.md`.
[^ch07-2]: Pure-Haskell LLVM bitcode emitter, prototype table, cast eliminator, and drivers: `native-hs/llvm/LlvmBitcodeWriter.hs`, `native-hs/llvm/LlvmProtoTable.hs`, `native-hs/llvm/LlvmCastEliminator.hs`, `native-hs/llvm/LlvmIrQualityAudit.hs`, `native-hs/llvm/CmmLlvmToBitcode.hs`, `native-hs/llvm/MstgLlvmDriver.hs`.
[^ch07-3]: Post-`TNTC` GOT info tables & hot-swap patcher: `native-hs/codegen/GotInfoLayout.hs`, `native-hs/codegen/GotInfoLlvmEmitter.hs`, `native-hs/codegen/GotInfoMachOPatcher.hs`.
[^ch07-4]: Direct native `CodeAtom` linker, image writers, and 6-ISA codegen: `native-hs/codegen/CodeAtom.hs`, `native-hs/codegen/DirectNativeCasStore.hs`, `native-hs/codegen/MachOWriter.hs`, `native-hs/codegen/ImageWriterCodesign.hs`, `native-hs/codegen/ElfWriter.hs`, `native-hs/codegen/PeCoffWriter.hs`, `native-hs/codegen/Elf32Writer.hs`, `native-hs/codegen/ImageWriterDwarfDebug.hs`, `native-hs/codegen/AArch64NcgPacBti.hs`, `native-hs/codegen/AArch64NcgFrame.hs`, `native-hs/codegen/X86_64ImageEmit.hs`, `native-hs/codegen/Rv64ElfEmit.hs`, `native-hs/codegen/Arm32CodeGen.hs`, `native-hs/codegen/Ppc64Elf64Writer.hs`, `native-hs/codegen/S390xElf64Writer.hs`.
[^ch07-5]: CoreCLR 10 & NativeAOT pipeline: `native-hs/clr/JstgToCil.hs`, `native-hs/clr/CilDllWriter.hs`, `native-hs/clr/GhcClrRtsGen.hs`, `native-hs/clr/PeCliVerifier.hs`, `native-hs/clr/ClrIlcPipeline.hs`.
[^ch07-6]: WasmGC & managed Host-VM FFI (ADR-0032): `native-hs/wasmgc/MstgToWasmGc.hs`, `native-hs/wasmgc/WasmGcBinaryWriter.hs`, `native-hs/wasmgc/WasmGcJsFfiLower.hs`, `native-hs/wasmgc/WasmGcExnDispatch.hs`, `native-hs/codegen/HostVmFfiAst.hs`, `docs/adr/0032-managed-host-vm-ffi.md`.
[^ch07-7]: Standalone `liblink` extraction, C contract, upstream patch, and verification triad: `docs/architecture/ALPHA1-LIBLINK-TIMERMANAGER.md`, `native-hs/driver/liblink/LibLink.h`, `native-hs/driver/liblink/LibLink.c`, `patches/stable-ghc-alpha1/pr202-liblink-standalone.patch`, `tests/foundation/test_alpha1_liblink_timermanager_triad.py`.
[^ch07-8]: Declarative platform-toolchain plan, Haskell mirror, upstream patch, and verification triad: `docs/architecture/ALPHA1-ABOLISH-GHC-TOOLCHAIN.md`, `scripts/alpha1_toolchain_plan.py`, `native-hs/driver/toolchain/PlatformToolchain.hs`, `patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch`, `tests/foundation/test_alpha1_abolish_ghc_toolchain_triad.py`.

<a id="chapter-8"></a>
## Chapter 8 — Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) & Causal Laziness Profiling

In the upstream Haskell ecosystem, developers and tools run four disconnected engines over the same source tree: `ghc`/`cabal` for batch builds, Haskell Language Server (HLS) holding 4–16 GB of `.hi`/`.hie`/Shake state, GDB/JDWP/GHCi for debugging (which breaks laziness or forces whole-VM deoptimization), and stateless `bash -> ghc` loops for coding agents.

`ghc-ng` unifies all four behind the **Single Resident Engine Principle**[^ch08-1]: one persistent `ghcd` process owns the `(H_sig, H_sem, H_mstg)` CAS store and `.pkg-cas` `mmap` pages, exposing four thin protocol adapters with zero duplicated compilation state (`< 512 MB` workspace RSS above shared `mmap` pages) and zero Python.

### 8.1 Four Protocol Adapters on One Warm Engine

1. **Batch CLI (`ghc` / `ghc --diagnostics=json`):** Shares the same `DeclSCC` CAS and emits structured machine-readable diagnostics (`GHC-xxxxx` error codes, source spans, and machine-applicable fixes) identical across batch CLI and resident daemon.[^ch08-2]
2. **Sub-Millisecond LSP 3.17 (`ghcd --lsp`):**
   - Uses `GreenCst` for bounded 1–3 chunk re-lexing per keystroke (`[Design SLO S1: P50 < 2 ms, P99 < 8 ms]`; head-to-head benchmark vs. upstream HLS is queued in the [project backlog](TODO.md)).
   - Eliminates `.hie` files and SQLite `hiedb` completely (`0 B` disk churn per keystroke, `[Design SLO S3]`): go-to-definition, hover, and completions query immutable per-SCC `SidecarShard`s keyed by stable `SymId` and zero-copy `.pkg-cas` Section 4 + `"DOCS"` cold TOC slices (`[Design SLO S2: P50 < 5 ms, P99 < 20 ms]`).
   - Enforces the two-wave `H_sig` firewall: editing a function body behind a valid type signature re-checks only that single `DeclSCC`, with zero caller invalidation.
3. **Zero-Deopt Lazy & Time-Travel DAP (`ghcd --dap`):**
   - Unlike JDWP (which forces whole-JVM deoptimization on breakpoint install) or GDB `INT3` (which mutates `.text`, violating `XOM`/ARM64 `PAC`), `ghcd --dap` uses a `SwitchPoint`/`MutableCallSite`-backed C2-folded `DapRuntimeGate` on JVM and an atomic 8-byte `__ghc_entry_got[infoId]` store (`[Design SLO S7: < 0.5 ms]`) on native targets — delivering **`0%` JIT slowdown on untraced `Fiber`s** (`[Design SLO S6]`).
   - **Lazy-safe inspection:** Hovering or watching a variable never mutates live program thunks; speculative watch evaluation runs inside an isolated `ShadowEvalContext` with a `PureFenceAbort` gate, while `DebugStackSnapshot` and `ThunkRevertJournal` enable deterministic `stepBack` / `reverseContinue` (`[Design SLO S8: < 1 ms]`).
   - **Zero GC root leaks:** Administrative debug and IDE maps (`SidecarShard`, `DebugStackSnapshot`, `EffectJournal`) are classified as non-semantic roots and never retain guest closures past episode completion.[^ch08-3]
4. **Agent-Native MCP Surface (`ghcd --mcp`):**
   - Exposes an epoch-addressed JSON-RPC 2.0 tool surface over stdio or `127.0.0.1`/UDS (`0600`).
   - Supports **speculative zero-disk `WorkspaceEpoch` DAG overlays** (`ghcd.speculate_patch`, `[Design SLO S9: P50 < 5 ms]`, `0 B` disk writes until `ghcd.commit_overlay`), per-episode isolated `CafRegistry` for concurrent QuickCheck runs, and fail-closed `PureThImpurityGate` enforcement on speculative splices.

### 8.2 Cost-Centre Stacks (`CCS`), `-prof` Ways & Causal Laziness JFR Telemetry

Standard CPU and allocation profilers in lazy languages suffer from a classic blind spot: they report *who forced* a thunk (the consumer) or *who allocated* it (the producer), rarely connecting both sides of a space leak.

`ghc-ng` implements **zero-byte-per-thunk causal laziness attribution**[^ch08-4]:

- **Zero heap overhead on `Thunk`/`Con`:** Instead of adding an `+8 B` field to every heap thunk, `lexicalCostCenterId` (truncated 64-bit hash of `(H_mstg, bindingOrd)`) lives on the shared static `Info` descriptor, costing **`0` bytes per heap closure**.
- **Producer + consumer tracking on `Fiber`:** `Fiber` maintains `long currentCostCenterId` and `int activeThunkUpdateDepth`, saved and restored across `ThunkUpdate`, `CatchFrame`, and `PromptFrame`. Entering a thunk pairs the lexical producer (`thunk.info.lexicalCostCenterId`) with the forcing consumer (`fiber.currentCostCenterId`) in `O(1)` without touching the Java call stack.
- **C2-folded JFR events & space-leak oracles:** Guarded by `CausalJfrTelemetry.isEnabledFast()` (`MutableCallSite`-backed, `< 1%` overhead when disabled), the RTS emits JDK Flight Recorder `ThunkForceEvent`, chunk-periodic `SymbolDictionaryEvent`, and deterministic `SpaceLeakDetectedEvent(producerCostCenterId, consumerCostCenterId, depth)` whenever `activeThunkUpdateDepth` breaches a configured threshold (e.g. lazy `foldl (+) 0 [1..N]` vs. strict `foldl'`), projecting directly into paired producer + consumer LSP diagnostics.

[^ch08-1]: Resident `ghcd` LSP/DAP/MCP architecture: `docs/architecture/PRD-HIGH-PERFORMANCE-LSP-AND-DAP.md`.
[^ch08-2]: `ghcd` daemon, CLI JSON diagnostics, LSP, DAP, MCP, and `SymbolSidecar`: `native-hs/ghcd/GhcdMain.hs`, `native-hs/ghcd/GhcDiagnosticsJson.hs`, `native-hs/ghcd/GreenCst.hs`, `native-hs/ghcd/LspServer.hs`, `native-hs/ghcd/GhcdDapEngine.hs`, `native-hs/ghcd/DapRuntimeGate.hs`, `jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java`, `native-hs/ghcd/GhcdMcpMain.hs`, `native-hs/ghcd/GhcdMcpEpoch.hs`, `jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java`.
[^ch08-3]: Non-semantic GC root contract (ADR-0019): `docs/adr/0019-goal-0027-reachability-contract.md`.
[^ch08-4]: Cost-Centre Stacks & causal JFR telemetry: `jvm/rts/src/ghcjvm/rts/CostCentreStack.java`, `jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java`, `jvm/rts/src/ghcjvm/rts/Info.java`, `jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java`.

<a id="chapter-9"></a>
## Chapter 9 — Verification, Differential Oracles & Measured Impact

Compiler claims are only as credible as the independent oracles that try to falsify them. `ghc-ng` separates implementation slices from read-only differential oracles, enforces same-source benchmarking provenance, and pairs every defect fix with a full regression triad.

### 9.1 Upstream `runtests.py` & 10,796-Test Longitudinal Pixel Matrix

Rather than maintaining a cherry-picked private test suite, `ghc-ng` executes the **unmodified upstream GHC 9.14 `testsuite/`** (10,796 tests) through upstream's own `runtests.py --config target_wrapper=...` harness, tracking per-test pass/fail/skip trajectories across canonical variants with `catalog_sha256` pinned to prevent silent test exclusion.[^ch09-1]

### 9.2 Same-Source `.hs` Benchmarking & Anomaly Auditing

Every head-to-head `(target / native)` ratio ingested into the [performance history](docs/reports/perf-history.json) and audited by the anomaly detector (`A1–A7`) must satisfy three mechanical provenance rules[^ch09-2]:

1. **SHA-256 identical `.hs` source provenance:** Both native `stock` GHC and the target variant compile the exact same canonical `.hs` source files (`benchmarks/suite/**` or upstream `nofib/**`).
2. **Real end-to-end compilation pipeline:** Hand-emitted target AST/IR/bytecode benchmark corpora and custom "adapted" native `.hs` denominators are mechanically refused at ingestion time.
3. **Byte-identical stdout & seeded-input canary:** Both binaries execute with identical CLI arguments, produce byte-identical output, and pass a seeded-input canary proving genuine execution rather than prebaked constants.

### 9.3 External Verifiers, Test Triads & Flag-Sprawl Governance

- **External third-party verifiers:** Every emitter is verified by independent tools outside the codebase — HotSpot bytecode verifier + `Loader.check` (JVM), `llvm-bcanalyzer` + `opt -passes=verify` (LLVM `.bc`), `codesign --verify` / `llvm-readobj` (native Mach-O/ELF/PE), `ilverify` (CoreCLR 10), and `wasmtime compile` (WasmGC).
- **Mandatory `+`/`-`/Regression test triad:** Every discovered defect ships in the same commit with (1) an exact failing-first regression reproducer, (2) positive valid boundary and real-corpus cases, and (3) negative malformed/adversarial refusal cases proving fail-closed behavior.
- **Flag-sprawl governance:** Every compiler flag, environment variable, and JVM system property is audited in the [flag-sprawl registry](docs/reports/flag-sprawl-registry.json)[^ch09-3] so superseded experimental switches are retired rather than accumulated:

- **Flag-Sprawl Registry (`docs/reports/flag-sprawl-registry.json`):** `427` audited switches — `47` keep-user, `100` keep-diagnostic, `40` retire-commit-default, `240` retire-dead.

- **Cross-dashboard consistency gate:** Automated HTML/JSON and external `node --check` JS validation gates verify JSON receipts, template hygiene, canonical variant ordering, and cross-panel mathematical consistency across all cockpit dashboards.[^ch09-4]

### 9.4 Honest Current Program Status

`ghc-ng` strictly separates completed engine milestones from active production qualification tracks:

- **`flagship-probes` is `DONE`** (`100/100`; `10/10` kernel & FFM admission probes passing in the [flagship probe receipt](docs/reports/flagship-apps-status.json)[^ch09-5]), whereas **full upstream `flagship-apps` is `ACTIVE`** (`85%` engine / `10%` prod in [project tracks](docs/reports/project-tracks.json)[^ch09-5]), tracking the 9 per-app `flagship:*` sub-cards (`alex`, `happy`, `hscolour`, `ShellCheck`, `cabal-install`, `pandoc`, `ghcup`, `simplex-chat`, `cardano-node`) inside its `missing_to_100` array — `PROBES ONLY` / active upstream build burndown, never falsely claimed `Full Upstream DONE`.
- **`release-distribution` is `ACTIVE` (`75%` prod):** Local packaging and verification pipelines exist[^ch09-5], while live signed and notarized multi-platform publishing remains in active qualification.
- **`dependent-haskell` is `ISOLATED` off `master`** to protect core `stable-ghc-ng-9.14` stability.

The live status summary below is generated directly from [project tracks](docs/reports/project-tracks.json)[^ch09-5]:

**28 Total Tracks** (ACTIVE: 11, DONE: 15, ISOLATED: 1, QUALIFYING: 1). Open / Non-`DONE` Tracks:

| Track ID | Title | Status | Engine % | Prod % |
|---|---|---|---|---|
| `ghcd-daemon` | Resident Single-Engine Daemon (ghcd --lsp / --dap / --mcp) | `ACTIVE` | 85% | 60% |
| `qual-consolidation` | native-hs/* Island Consolidation and Flag-Sprawl Retirement | `ACTIVE` | 55% | 40% |
| `jvm-performance` | JVM Runtime and JstgOpt Performance (Waves 1-41 to <2.0x / <1.0x Native) | `ACTIVE` | 60% | 40% |
| `perf-parity-100pct` | Full-Coverage Performance Parity (<2.0x / ~1.0x across Suite-37, NoFib-118, Cold/AOT & Multi-Backend) | `ACTIVE` | 80% | 52% |
| `testsuite-pixel` | Upstream GHC 9.14 10,796-Test Longitudinal Pixel Matrix | `QUALIFYING` | 75% | 60% |
| `mstg-multibackend` | MSTG 3.0 Multi-Target Backends (CoreCLR 10 / WasmGC / LLVM / Direct Native / ARMv7-A / s390x) | `ACTIVE` | 60% | 25% |
| `stackage-conformance` | Stackage 9.14 Snapshot Build and Differential test-suite Campaign | `ACTIVE` | 45% | 5% |
| `flagship-apps` | Full Upstream Flagship Applications (alex, happy, hscolour, pandoc, postgrest, xmonad, aura, agda, cardano-node) | `ACTIVE` | 30% | 5% |
| `release-distribution` | Release & High-Fidelity Multi-Platform Distribution (.deb/APT, .rpm/DNF, ghcup, Prebuilts, flake.nix static+source, curl|sh, Windows/macOS, OCI) | `ACTIVE` | 85% | 55% |
| `dependent-haskell` | Dependent Haskell (Isolated Add-On Branch) | `ISOLATED` | 90% | 90% |
| `closed-loop-remediation` | Closed-Loop P2/P3 Perf & Testsuite Remediation + Deep RTS Stress Suite | `ACTIVE` | 70% | 60% |
| `toolchain-liblink-alpha1` | Alpha.1 Toolchain Cleanup: Standalone liblink + Abolish ghc-toolchain & system-cxx-std-lib | `ACTIVE` | 80% | 50% |
| `unified-ghc-single-binary` | Upstream-GHC-Identical Single-Binary Build (Fold ghcd + Eliminate Frontend/Backend Split) | `ACTIVE` | 10% | 0% |

[^ch09-1]: Upstream `runtests.py` driver & pixel matrix: `scripts/run_upstream_runtests.py`, `scripts/testsuite_pixel_matrix.py`, `docs/reports/testsuite-pixel-normal.json`.
[^ch09-2]: Benchmark ingestion, anomaly auditor, and dashboard renderer: `scripts/ingest_wave_results.py`, `scripts/audit_perf_dashboard.py`, `scripts/perf_dashboard.py`, `docs/reports/perf-history.json`.
[^ch09-3]: Flag-sprawl registry: `docs/reports/flag-sprawl-registry.json`.
[^ch09-4]: Cross-dashboard consistency & JS lint gates: `scripts/check_all_dashboards.py`, `scripts/check_dashboard_js.py`.
[^ch09-5]: Flagship probe receipt, release verifier, and project tracks: `docs/reports/flagship-apps-status.json`, `docs/reports/project-tracks.json`, `scripts/verify_release_pipeline.py`.
