In stock GHC, internal intermediate representations (`Core`, `STG`, `Unarised STG`, `Cmm`) are write-only debug dumps: pretty-printed output strips `Unique` namespaces, `IdInfo`, `TyCon`/`DataCon` layouts, and coercions, and GHC cannot parse back its own `-ddump-cmm`. Meanwhile, `Cmm` commits irreversibly to an unmanaged CPS register-transfer machine (`Sp`/`Hp` bump nursery, raw tagged `StgClosure*` pointers, `TNTC`) that actively fights managed VMs and modern LLVM optimizers.

`ghc-ng` introduces two tightly coupled foundations: **Resumable, Losslessly Round-Trippable IRs (`Freeze`/`Thaw`)** and **`MSTG 3.0` (Managed STG)** as the unified multi-target optimization hub.

### 5.1 Resumable IRs (`Freeze`/`Thaw`) & Three Core Laws

Every major IR seam (`Core`, `STG`, `USTG`, `MSTG`, `Cmm`, `Bitcode`) separates cross-IR lowering morphisms (`IR_k -> IR_{k+1}`) from composable endomorphic `opt :: IR_k -> IR_k` pass pipelines while keeping the monolithic in-memory fast path zero-overhead.[^1]

To avoid the drift that doomed GHC 7.8's *External Core*, every seam uses **one canonical AST** with a single derived `Freeze`/`Thaw` codec projecting to both compact binary frames (`.bcore`, `.bstg`, `.bmstg`, `.bcmm`) and deterministic human-readable text/S-expr/JSON for golden tests and delta-debugging (`ghc-reduce`). Every resumable seam obeys three mechanically checked laws:

1. **Round-Trip Identity:** `thaw(freeze(ir)) === ir` and `freeze(thaw(bytes)) === bytes`, preserving every `IdInfo` (`DemandSig`, `CprSig`, `Arity`, `OneShotInfo`, `TagSig`, `CafInfo`), `TyCon`/`DataCon` layout, and foreign stub across all 207 `boot-archive` modules.
2. **Pipeline Commutation:** Monolithic `ghc -O2 -c M.hs` emits **byte-identical** `.class` / `.dll` / `.bc` / `.o` artifacts to breaking the pipeline across `stdin | stdout` Unix pipes (`ghc --emit-mstg - M.hs | ghc -x mstg --opt-mstg=... - | ghc -x mstg -c -`).
3. **`O(N)` Seam Linter:** Every resumable phase opens and closes with a structural and representation verifier (`-dcore-lint`, `-dstg-lint`, `-dmstg-lint`) so corrupt or fuzzed IR fails closed with a source-spanned diagnostic rather than panicking codegen.

### 5.2 Why `MSTG 3.0` Replaces `Cmm` as the Managed & Multi-Target Hub

The compiler forks cleanly after `unarise`[^2]:
- **`GHC.StgToCmm`** targets legacy unmanaged linear memory.
- **`GHC.StgToMstg`** emits **`MSTG 3.0`**, a single closed algebraic IR (`MstgModule`) whose representation lanes (`Ref`, `Word64`, `Int64`, `Float32`, `Float64`, `Void`, `Addr`) carry zero JVM-specific assumptions.[^3]

Choosing **Managed STG (`MSTG`)** over a passive *Normalized STG* lets `MstgOpt` express five mid-level managed-runtime constructs once and share them across JVM, CoreCLR 10, WasmGC, and Phase-B LLVM:

1. **Structured Managed Workers (`ManagedDirectCall`, `PureRecCall`, `UnboxedReturn`):** Lowers the 51%–58% of eligible functions into direct typed-register calls with explicit recursion-depth and fuel-quantum bounce edges back to the `Fiber` stack, plus first-class multi-lane unboxed returns (`$unboxed`) lowered to `ValueTuple<...>` on CLR, `Capability`-lane/Valhalla carriers on JVM, and multi-value returns on WasmGC/LLVM.
2. **Heap Lifecycle, Virtualization & TMC (`AllocSingleEntry`, `AllocSelector`, `SpeculativeEval`, `RegionVirtualCon`, `TmcLoop`):** Eliminates atomic blackhole overhead on one-shot thunks, scalarizes non-escaping `Maybe`/`Either`/`(,)` boxes across join points before host-JIT escape cliffs (HotSpot `BCEscapeAnalyzer`'s 150-byte limit), and rewrites strict list builders (`(++)`, `replicate`) into destination-passing `TmcLoop`s with release-freeze publication.
3. **Managed Slices & Strip-Mined SIMD (`ManagedSlice`, `SimdCountedLoop`):** Materializes block-local non-suspending slices (`Span<byte>` on CLR, hoisted `words[]`/`MemorySegment` on JVM) and strip-mines counted loops (`tile = targetProfile.simdTile`) so safe-point fuel checks hoist out of the inner loop, unlocking C2 `SuperWord`, Graal, RyuJIT `Vector128`/`Vector256`, and LLVM `LoopVectorize`.
4. **Explicit Memory-Model Publication Tags (`InitPlain`, `PublishConRef`, `PublishSharedRelease`):** Bridges the ARM64 difference between JVM (`JLS §17.5` `final` constructor-end `StoreStore` freeze) and CoreCLR (`ECMA-335` `initonly` emits no ARM64 `dmb ishst`), letting `ClassFileWriter` elide redundant barriers while `CilDllWriter` emits `Volatile.Write` (`stlr`) under `-N > 1`.
5. **Coalesced Safe-Point Allocation Accounting (`ChargeBytes`):** Hoists allocation-counter updates out of `<init>` constructors so host JIT escape analysis never aborts on allocation accounting.

### 5.3 General-Purpose Optimization Waves & Measured Trajectory

All optimization passes are strictly general-purpose algebraic rewrites — zero benchmark-name or constant special-casing — validated by SHA-256 identical `.hs` source benchmarking. The table below is rendered live from the [performance history](docs/reports/perf-history.json)[^4], comparing the Pre-Wave-1 baseline against the latest measured wave:

{{LIVE_PERF_SUMMARY}}

[^1]: Resumable IR architecture, codec, linter, and pipe driver: `src:docs/architecture/RESUMABLE-ROUNDTRIPPABLE-IRS.md`, `src:native-hs/mstg/MstgCodec.hs`, `src:native-hs/mstg/MstgLint.hs`, `src:native-hs/mstg/ResumableIrPipeMain.hs`.
[^2]: Managed STG rationale & post-`unarise` seam (ADR-0001): `src:docs/architecture/MSTG-MANAGED-STG-RATIONALE.md` and `src:docs/adr/0001-post-unarise-jstg-seam.md`.
[^3]: `MSTG 3.0` AST, optimizer, and in-tree pipeline: `src:native-hs/mstg/MstgAst.hs`, `src:native-hs/mstg/MstgOpt.hs`, `src:native-hs/mstg/MstgOptGeneral.hs`, `src:native-hs/mstg/InTreeMstgPipeline.hs`.
[^4]: Live benchmark history: `src:docs/reports/perf-history.json`.
