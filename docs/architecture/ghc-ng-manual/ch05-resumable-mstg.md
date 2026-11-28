In stock GHC, internal intermediate representations (`Core`, `STG`, `Unarised STG`, `Cmm`) are write-only debug dumps: pretty-printed output strips `Unique` namespaces, `IdInfo`, `TyCon`/`DataCon` layouts, and coercions, and GHC cannot parse back its own `-ddump-cmm`. Meanwhile, `Cmm` commits irreversibly to an unmanaged CPS register-transfer machine (`Sp`/`Hp` bump nursery, raw tagged `StgClosure*` pointers, `TNTC`) that actively fights managed VMs and modern LLVM optimizers.

`ghc-ng` introduces two tightly coupled foundations: **Resumable, Losslessly Round-Trippable IRs (`Freeze`/`Thaw`)** and **`MSTG 3.0` (Managed STG)** as the unified multi-target optimization hub.

### 5.1 Resumable IRs (`Freeze`/`Thaw`) & Three Non-Negotiable Laws

As specified in `src:docs/architecture/RESUMABLE-ROUNDTRIPPABLE-IRS.md` and implemented in `src:native-hs/mstg/MstgCodec.hs`, `src:native-hs/mstg/MstgLint.hs`, and `src:native-hs/mstg/ResumableIrPipeMain.hs`, every major IR seam (`Core`, `STG`, `USTG`, `MSTG`, `Cmm`, `Bitcode`) separates cross-IR lowering morphisms (`IR_k -> IR_{k+1}`) from composable endomorphic `opt :: IR_k -> IR_k` pass pipelines while keeping the monolithic in-memory fast path zero-overhead.

To avoid the drift that doomed GHC 7.8's *External Core*, every seam uses **one canonical AST** with a single derived `Freeze`/`Thaw` codec projecting to both compact binary frames (`.bcore`, `.bstg`, `.bmstg`, `.bcmm`) and deterministic human-readable text/S-expr/JSON for golden tests and delta-debugging (`ghc-reduce`). Every resumable seam obeys three mechanically checked laws:

1. **Law 1 — Round-Trip Identity:** `thaw(freeze(ir)) === ir` and `freeze(thaw(bytes)) === bytes`, preserving every `IdInfo` (`DemandSig`, `CprSig`, `Arity`, `OneShotInfo`, `TagSig`, `CafInfo`), `TyCon`/`DataCon` layout, and foreign stub across all 207 `boot-archive` modules.
2. **Law 2 — Pipeline Commutation:** Monolithic `ghc -O2 -c M.hs` emits **byte-identical** `.class` / `.dll` / `.bc` / `.o` artifacts to breaking the pipeline across `stdin | stdout` Unix pipes (`ghc --emit-mstg - M.hs | ghc -x mstg --opt-mstg=... - | ghc -x mstg -c -`).
3. **Law 3 — `O(N)` Seam Linter:** Every resumable phase opens and closes with a structural + representation verifier (`-dcore-lint`, `-dstg-lint`, `-dmstg-lint` via `src:native-hs/mstg/MstgLint.hs`) so corrupt or fuzzed IR fails closed with a source-spanned diagnostic rather than panicking codegen (`INV-QUAL-002`, `INV-QUAL-003`).

### 5.2 Why `MSTG 3.0` Replaces `Cmm` as the Managed & Multi-Target Hub

As formalized in `src:docs/architecture/MSTG-MANAGED-STG-RATIONALE.md` and `src:docs/adr/0001-post-unarise-jstg-seam.md` (`INV-COMP-001`, `INV-COMP-002`), the compiler forks cleanly after `unarise`:
- **`GHC.StgToCmm`** targets legacy unmanaged linear memory.
- **`GHC.StgToMstg`** (`src:native-hs/mstg/InTreeMstgPipeline.hs`, `src:native-hs/mstg/MstgAst.hs`) emits **`MSTG 3.0`**, a single closed algebraic IR (`MstgModule`) whose representation lanes (`Ref`, `Word64`, `Int64`, `Float32`, `Float64`, `Void`, `Addr`) carry zero JVM-specific assumptions.

Choosing **Managed STG (`MSTG`)** over a passive *Normalized STG* lets `src:native-hs/mstg/MstgOpt.hs` and `src:native-hs/mstg/MstgOptGeneral.hs` express five mid-level managed-runtime constructs once and share them across JVM, CoreCLR 10, WasmGC, and Phase-B LLVM:

1. **Structured Managed Workers (`ManagedDirectCall`, `PureRecCall`, `UnboxedReturn`):** Lowers the 51%–58% of eligible functions into direct typed-register calls with explicit recursion-depth (`maxDepth = 64`) and fuel-quantum (`--fuel <= 0`) bounce edges back to the `Fiber` stack (`INV-STACK-001..005`), plus first-class multi-lane unboxed returns (`$unboxed`) lowered to `ValueTuple<...>` on CLR, `Capability`-lane/Valhalla carriers on JVM, and multi-value returns on WasmGC/LLVM.
2. **Heap Lifecycle, Virtualization & TMC (`AllocSingleEntry`, `AllocSelector`, `SpeculativeEval`, `RegionVirtualCon`, `TmcLoop`):** Eliminates atomic blackhole overhead on one-shot thunks, scalarizes non-escaping `Maybe`/`Either`/`(,)` boxes across join points before host-JIT escape cliffs (HotSpot `BCEscapeAnalyzer`'s 150-byte limit), and rewrites strict list builders (`(++)`, `replicate`) into destination-passing `TmcLoop`s with release-freeze publication.
3. **Managed Slices & Strip-Mined SIMD (`ManagedSlice`, `SimdCountedLoop`):** Materializes block-local non-suspending slices (`Span<byte>` on CLR, hoisted `words[]`/`MemorySegment` on JVM) and strip-mines counted loops (`tile = targetProfile.simdTile`) so safe-point fuel checks hoist out of the inner loop, unlocking C2 `SuperWord`, Graal, RyuJIT `Vector128`/`Vector256`, and LLVM `LoopVectorize`.
4. **Explicit Memory-Model Publication Tags (`InitPlain`, `PublishConRef`, `PublishSharedRelease`):** Bridges the critical ARM64 difference between JVM (`JLS §17.5` `final` constructor-end `StoreStore` freeze) and CoreCLR (`ECMA-335` `initonly` emits no ARM64 `dmb ishst`), letting `ClassFileWriter.hs` elide redundant barriers while `CilDllWriter.hs` emits `Volatile.Write` (`stlr`) under `-N > 1`.
5. **Coalesced Safe-Point Allocation Accounting (`ChargeBytes`):** Hoists allocation-counter updates out of `<init>` constructors so host JIT escape analysis never aborts on allocation accounting.

### 5.3 General-Purpose Optimization Waves & Measured Trajectory

All optimization passes obey `INV-QUAL-006` (100% general-purpose algebraic rewrites — zero benchmark-name or constant special-casing) and `INV-TEST-004` (SHA-256 identical `.hs` source provenance). The table below is rendered live from `src:docs/reports/perf-history.json`, comparing the Pre-Wave-1 baseline against the latest measured wave:

{{LIVE_PERF_SUMMARY}}
