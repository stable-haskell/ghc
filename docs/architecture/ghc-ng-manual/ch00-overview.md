`stable-ghc-ng-9.14` (short: `ghc-ng`) is a next-generation Haskell compiler and multi-target runtime toolchain built on the GHC 9.14 series. It pairs full GHC Haskell language compatibility with a zero-temp-file, declaration-granular, content-addressed architecture targeting managed runtimes (JVM 25 on Eclipse Temurin and GraalVM, CoreCLR 10 / NativeAOT, WasmGC) and native machine code (binary LLVM `.bc` bitcode and direct Mach-O, ELF64, PE32+, and ELF32 image emission).

### 0.1 Source-Tree Lineage & Cross-Compiler Model

The 9.14 compiler family comprises three strictly separated source trees defined in the [canonical variant specification](docs/architecture/COMPILER-VARIANTS.md)[^1]:

1. **`stock`** — unmodified upstream `ghc-9.14`, serving as the differential oracle for language semantics, runtime behavior, and benchmark denominators.
2. **`stock-stable-ghc`** — the `stable-haskell/ghc` `stable-ghc-9.14` maintenance branch, carrying curated stability backports and cross-compilation hygiene without `ghc-ng` architectural divergences.
3. **`stable-ghc-ng-9.14` (`ghc-ng`)** — the next-generation compiler documented in this manual, adding `NativeHsCpp`, `PureTH`, `.hs-boot`-free `DeclSCC` parallelism, two-tier `(H_sig, H_sem, H_mstg)` CAS, `mmap` `.pkg-cas` packs, lossless resumable IRs, `MSTG 3.0`, direct multi-target codegen, and the resident `ghcd` engine.

{{SVG:lineage-concentric}}

Every variant operates as a **cross-compiler** (`host -> target`). Even when `host == target` (such as `aarch64-darwin -> aarch64-darwin`), the `<host>-<backend>` key names the source tree, host runtime, and output backend (`-ncg`, `-llvm`, `-jar`). Every compatibility receipt binds the full profile tuple: GHC source profile, JSTG/MSTG ABI, RTS ABI, host runtime version, 64-bit machine model, and pure or native FFI profile.

### 0.2 Seven-Axis Capability & Measured-Evidence Profile

The architectural changes in `ghc-ng` target seven engineering axes: **Compile Time**, **Runtime Speed**, **IDE / HLS Latency**, **Versatility**, **Security**, **Build Product Size & DCE**, and **Caching & Reproducibility**. The radar diagram below distinguishes measured runtime and corpus outcomes from verified architectural capabilities and queued benchmarks (such as the head-to-head `ghcd --lsp` vs. upstream HLS latency campaign tracked in the [project backlog](TODO.md)[^2]):

{{SVG:north-star-radar}}

### 0.3 Canonical Variant Registry

The table below is generated directly from the [compiler variant registry](scripts/compiler_variants.py)[^1], keeping every dashboard, testsuite matrix, and benchmark runner synchronized:

{{VARIANTS_TABLE}}

### 0.4 End-to-End Pipeline Comparison: Stock GHC 9.14 vs. `ghc-ng`

Stock GHC 9.14 schedules whole `.hs` modules along `ModGraph`, spawns external `cc -E`, `iserv`, `opt`/`llc`, `as`, and `ld` processes, eagerly deserializes `.hi`/`.dyn_hi` files, and lowers post-`unarise` STG exclusively through unmanaged `Cmm`. `ghc-ng` keeps a single warm engine in memory, partitions units into minimal Tarjan `DeclSCC`s, short-circuits unchanged work via `(H_sig, H_sem, H_mstg)` and `mmap` `.pkg-cas` packs, evaluates pure Template Haskell in-process via `PureTH`, and forks after `unarise` into **`MSTG 3.0`** for managed and structured-SSA targets alongside direct native `CodeAtom` emission:

{{SVG:pipeline-comparison}}

### 0.5 Architectural Guarantees

Every subsystem in `ghc-ng` enforces five core engineering contracts documented in the [normative invariants reference](docs/architecture/INVARIANTS.md)[^3]:

- **Frontend seam & zero Python:** Pinned GHC 9.14 frontend handing off normalized, versioned post-`unarise` IR; the shipped toolchain is pure Haskell, JVM, and C with zero runtime Python dependency.
- **Explicit semantic stack:** The host JVM or CLR call stack is never load-bearing for Haskell correctness; Update, Catch, Mask, Apply, Prompt/Capture, and Underflow frames live on an explicit `Fiber` stack.
- **RTS-owned concurrency & memory model:** `Fiber` scheduling, `throwTo` rendezvous, blackhole ownership, CAF state, and `VarHandle`/`RtsLock` ordering are owned by the RTS rather than `Thread.interrupt` or `<clinit>`.
- **Host GC & standard native FFI:** Host GC handles physical allocation while the RTS enforces semantic reachability; ordinary native FFI uses standard JDK 25 FFM with native C/C++ libraries provisioned exclusively via pinned Nix flakes (including `iohk-nix` crypto overlays).
- **Independent oracles & test triads:** Read-only differential oracles, SHA-256 same-source `.hs` benchmarking, and mandatory positive, negative, and regression test triads for every defect fix.

[^1]: Canonical variant contract: `src:docs/architecture/COMPILER-VARIANTS.md` and `src:scripts/compiler_variants.py`.
[^2]: Queued head-to-head HLS latency benchmark: `src:TODO.md`.
[^3]: Normative architectural invariants and proof obligations: `src:docs/architecture/INVARIANTS.md` and `src:AGENTS.md`.
