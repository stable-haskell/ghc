`stable-ghc-ng-9.14` (shortened to **`ghc-ng`** in canonical variant keys) is a next-generation Haskell compiler and multi-target runtime toolchain built on the GHC 9.14 series. Its design goal is to combine full GHC Haskell language compatibility (`INV-COMP-001`) with a zero-temp-file, declaration-granular, content-addressed architecture targeting both managed runtimes (JVM 25 on Eclipse Temurin and GraalVM, CoreCLR 10 / NativeAOT, WasmGC) and native machine code (pure-Haskell binary LLVM `.bc` bitcode and direct Mach-O / ELF64 / PE32+ / ELF32 image emission).

### 0.1 Source-Tree Lineage & Cross-Compiler Principle

As specified in `src:docs/architecture/COMPILER-VARIANTS.md` and `src:scripts/compiler_variants.py`, the 9.14 ecosystem is partitioned into three strictly separated source trees that must never be conflated:

1. **`stock`** — unmodified upstream `ghc-9.14`, serving as the normative differential oracle (`INV-TEST-001`) for language semantics, runtime behavior, and benchmark denominators.
2. **`stock-stable-ghc`** — the `stable-haskell/ghc` `stable-ghc-9.14` maintenance branch, tracking upstream stability fixes without `ghc-ng` architectural divergences.
3. **`stable-ghc-ng-9.14` (`ghc-ng`)** — the next-generation compiler tree documented in this manual, adding `NativeHsCpp`, `PureTH`, `.hs-boot`-free `DeclSCC` parallelism, two-tier `(H_sig, H_sem, H_mstg)` CAS, `mmap` `.pkg-cas` v1/v2 packs, lossless resumable IRs, `MSTG 3.0`, multi-target pure-Haskell codegen, and the resident `ghcd` engine.

{{SVG:lineage-concentric}}

Every compiler variant is treated as a **cross-compiler** (`host -> target`). Even when `host == target` (for example `aarch64-darwin -> aarch64-darwin`), the canonical `<host>-<backend>` key names the exact source tree, host runtime, and output backend (`-ncg`, `-llvm`, `-jar`). Every compatibility claim additionally binds a full `INV-COMP-003` tuple: GHC source profile, JSTG/MSTG ABI, RTS ABI, JVM/host version, 64-bit machine model, and pure/native FFI profile.

### 0.2 Seven-Axis North Star: `stock` (`ghc-9.14` + HLS) vs `ghc-ng` (`stable-ghc-ng-9.14`)

Every architectural investment in `ghc-ng` maps onto seven overarching engineering axes: **Compile Time**, **Runtime Speed**, **IDE / HLS Latency**, **Versatility**, **Security**, **Build Product Size & DCE**, and **Caching & Reproducibility**. In strict compliance with `INV-TEST-002`, the radar diagram below distinguishes **measured runtime/corpus outcomes**, **verified architectural capabilities**, and **queued head-to-head benchmarks** (such as the head-to-head `ghcd --lsp` vs upstream HLS latency campaign queued in `src:TODO.md`). Hover any axis or vertex for exact source-grounded evidence and active caveats:

{{SVG:north-star-radar}}

### 0.3 Canonical Variant Registry

The table below is generated directly from `src:scripts/compiler_variants.py` (`COMPILER_VARIANTS`), ensuring single-source-of-truth parity across all cockpit dashboards, testsuite matrices, and benchmark runners:

{{VARIANTS_TABLE}}

### 0.4 End-to-End Pipeline Comparison: Stock GHC 9.14 vs `ghc-ng`

Stock GHC 9.14 schedules whole `.hs` modules along `ModGraph`, shells out to external `cc -E`, `iserv`, `opt`/`llc`, `as`, and `ld`, serializes eager `.hi`/`.dyn_hi` interface files, and lowers post-`unarise` STG exclusively through unmanaged `Cmm`. By contrast, `ghc-ng` keeps a single warm engine in memory, partitions units into minimal Tarjan `DeclSCC`s, short-circuits unchanged work via `(H_sig, H_sem, H_mstg)` and `mmap` `.pkg-cas` packs, evaluates pure Template Haskell in-process via `PureTH`, and forks cleanly after `unarise` into **`MSTG 3.0`** for managed and structured-SSA targets alongside direct native `CodeAtom` emission:

{{SVG:pipeline-comparison}}

### 0.5 Foundational Architectural Invariants

Every subsystem in `ghc-ng` is constrained by mechanically verified invariants documented in `src:docs/architecture/INVARIANTS.md` and `src:AGENTS.md`:

- **Compiler & Product Purity (`INV-COMP-001`..`INV-COMP-006`):** Pinned GHC 9.14 frontend handing off normalized, versioned post-`unarise` IR (`ADR-0001`); zero Python in the shipped toolchain (`INV-COMP-006`: Haskell / JVM / C only).
- **Explicit Semantic Stack (`INV-STACK-001`..`INV-STACK-005`):** The host Java/CLR call stack is never load-bearing for Haskell correctness; Update, Catch, Mask, Apply, Prompt/Capture, and Underflow frames live on an explicit `Fiber` stack (`ADR-0002`, `ADR-0012`).
- **RTS-Owned Concurrency & Memory Model (`INV-RTS-001`..`INV-RTS-004`):** `Fiber` scheduling, `throwTo` rendezvous, blackhole ownership, CAF state, and `VarHandle` acquire/release ordering (`ADR-0013`) are owned by the RTS — never delegated to `Thread.interrupt` or `<clinit>`.
- **Host Storage & Native FFI (`INV-HEAP-001`..`INV-HEAP-005`, `INV-FFI-001`..`INV-FFI-004`):** Host GC manages physical allocation while the RTS enforces semantic reachability (`ADR-0019`); ordinary native FFI uses standard JDK 25 FFM (`ADR-0005`) with Nix-flake-only native library provisioning (`INV-FFI-004`, including `iohk-nix` crypto overlays).
- **Evidence & Craftsmanship (`INV-TEST-001`..`INV-TEST-005`, `INV-QUAL-001`..`INV-QUAL-007`):** Read-only differential oracles, SHA-256 same-source `.hs` benchmarking, mandatory `+`/`-`/regression test triads for every defect fix, and periodic skeptical `DONE` audits.
