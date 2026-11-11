# Performance Wave 5 Execution Plan (`PERF-WAVE-5-PLAN`)

_Authored following `gpt-6-astra` architectural design review (`task-14182`) at `master` commit `f38d81ed6`._

## Context & Baseline (`2026-11-11-post-wave4` @ `f38d81ed6`)

- **JVM Warm Time Geomean (33 paired cells):** **2.15x faster** than Pre-Wave-1 (`67.9x -> 50.3x` warm ratio geomean; `41.5x -> 33.2x` cold-e2e ratio geomean).
- **`nofib` Baseline:** **`112 / 118` (`94.9%`) `ok (byte-identical)`** (up from `101/118` Pre-Wave-1 and `106/118` Post-Wave-3).
- **Highest-Leverage Remaining Bottlenecks & Blockers:**
  1. **`shootout/fasta` (`272.9x`, `60.79s` JVM vs `0.22s` native) & `spectral/dom-lt` (`compile-failed`):**
     - `fasta` is forced onto `_FRONTEND_OPT_OVERRIDES["fasta"] = "-O0"` in `scripts/run_nofib.py` because at `-O1` the closure lacked `Data.ByteString.Lazy.Internal.packChars_$spackChunks`.
     - `dom-lt` fails in `Pruner` with `reachable binding is missing: {"entity":"binding","module":"Main","name":"$lit6120646f2073746174656d656e74","ns":"v","unit":"main"}`.
  2. **`bignum-arith-show:{arith,show}` (`960x` / `379x`), `integer-divmod` (`53.4x`), `tail-sum:integer-tail` (`51.4x`):**
     - `BigNatOps` wide operations still allocate redundant intermediate arrays (`BigInteger -> ByteArray -> long[] -> ByteArray`), and comparison/bitwise/shift/multi-word helper workers in `GHC.Internal.Bignum.BigNat` are not yet intrinsified in `BigNatIntrinsic`.
  3. **`thread-enumerate:default` (`3,473.7 ms`, `357x`) & `exception-catch-unwind:{sync,async,cancel-O0}` (`516.2 ms` / `112x`, `170.7 ms` / `290x`, `244.5 ms` / `219x`):**
     - `ThreadObserveOps` / `Scheduler` thread census and `Code.unwind` / `AsyncUnwind` stack walking dominate absolute runtime in concurrency/exception benchmarks.
  4. **Remaining `nofib` Blockers (`112/118 -> 118/118` target):**
     - `shootout/fannkuch-redux`: `java.lang.IndexOutOfBoundsException: copyAddrToAddr# src range overruns span`
     - `real/maillist`: `golden-mismatch:stdout=9900B:golden=11600B` (both native GHC and `ghc-jvm` emit byte-identical 9,900 bytes)
     - `real/smallpt`, `spectral/secretary`, `real/ben-raytrace`: missing module/package staging (`Data.STRef.Unboxed`, `System.Random`, `System.Random.Stateful`).

---

## Disjoint Parallel Workstreams

### 1. `WT-W5-OPTIMIZED-CLOSURE` (`W5-1`: Restore Optimized Compilation, Complete Library Closures & Fix `dom-lt`)
- **Worktree:** `/tmp/wt-w5-optimized-closure` (branch `perf/w5-optimized-closure`)
- **Owned Files:**
  - `jvm/compiler/src/ghcjvm/compiler/Codegen.java`
  - `jvm/compiler/src/ghcjvm/compiler/Admission.java`
  - `jvm/compiler/src/ghcjvm/compiler/Primops.java`
  - `jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java`
  - `scripts/build_testsuite_closure.py`
  - `jvm/compiler/test/ghcjvm/compiler/StringLiteralPruneCheck.java`
  - `jvm/compiler/test/ghcjvm/compiler/Wave5OptimizedClosureCheck.java` (new)
- **Technical Scope:**
  1. Reproduce and fix `spectral/dom-lt`'s missing synthetic literal binding (`$lit6120646f2073746174656d656e74`) across `Codegen.manifest()` / `Pruner` / `FullBackendDriver` so all reachable synthetic literals survive admission and pruning.
  2. Trace `shootout/fasta` at `-O1` (`Data.ByteString.Lazy.Internal.packChars_$spackChunks` and any related `bytestring` cross-module worker unfoldings) and fix closure generation/admission so `fasta` compiles and executes byte-identically at `-O1`.
  3. Profile generated code on tight loops and apply bounded `Codegen` local-loop / constructor fast-path improvements while preserving `INV-STACK-001..005`.
- **Required Tests (`+`, `-`, regression):**
  - `StringLiteralPruneCheck` and `Wave5OptimizedClosureCheck` covering `+` (`dom-lt` literal retention, `fasta -O1` worker resolution), `-` (genuinely missing bindings still refused), and regressions (`Wave4DirectCallPerfCheck`).

### 2. `WT-W5-BIGNAT-FAST` (`W5-2`: `BigNat` Conversion, Comparison/Bitwise Intrinsics & Zero-Copy `BigInteger` Bridge)
- **Worktree:** `/tmp/wt-w5-bignat-fast` (branch `perf/w5-bignat-fast`)
- **Owned Files:**
  - `jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java`
  - `jvm/rts/src/ghcjvm/rts/BigNatOps.java`
  - `jvm/rts/test/ghcjvm/rts/BigNatBridgePerfCheck.java`
  - `jvm/compiler/test/ghcjvm/compiler/Wave5BigNatIntrinsicCheck.java` (new)
- **Technical Scope:**
  1. Remove redundant `BigInteger -> ByteArray -> long[] -> ByteArray` round-trips in `BigNatOps` (`bigNatMul`, `bigNatSqr`, `bigNatQuot`, `bigNatRem`, `bigNatQuotRem`, `bigNatGcd`, `bigNatPowMod`).
  2. Intrinsify hot `GHC.Internal.Bignum.BigNat` comparison, equality, shift, and bitwise workers (`bigNatCompare`, `bigNatCompareWord#`, `bigNatEq#`, `bigNatEqWord#`, `bigNatShiftL#`, `bigNatShiftR#`, `bigNatOr`, `bigNatAnd`, `bigNatXor`, `bigNatFromWord2#`, `bigNatIsZero`) with exact unit/module/arity/lane matching.
  3. Preserve canonical little-endian normalized limb invariants and register-preserving fallback on `0` divisor/underflow.
- **Required Tests (`+`, `-`, regression):**
  - `BigNatBridgePerfCheck` and `Wave5BigNatIntrinsicCheck` covering `+` (all new intrinsics, `63/64/65`-limb crossover boundaries, carry/borrow chains), `-` (wrong signature/unit/free-var rejection, zero-divisor/underflow fallback register preservation), and differential BigInteger agreement.

### 3. `WT-W5-RTS-CENSUS-UNWIND` (`W5-3`: Thread-Census Index & Exception Unwind/Snapshot Fast Paths)
- **Worktree:** `/tmp/wt-w5-rts-census-unwind` (branch `perf/w5-rts-census-unwind`)
- **Owned Files:**
  - `jvm/rts/src/ghcjvm/rts/Fiber.java`
  - `jvm/rts/src/ghcjvm/rts/Code.java`
  - `jvm/rts/src/ghcjvm/rts/Dispatcher.java`
  - `jvm/rts/src/ghcjvm/rts/Scheduler.java`
  - `jvm/rts/src/ghcjvm/rts/ThreadObserveOps.java`
  - `jvm/rts/src/ghcjvm/rts/AsyncUnwind.java`
  - `jvm/rts/src/ghcjvm/rts/CatchFrame.java`
  - `jvm/rts/test/ghcjvm/rts/Wave5RtsPerfCheck.java` (new)
- **Technical Scope:**
  1. Keep `Fiber` direct-call public signatures (`tryEnterDirect`, `tryDirectReturn`, `MAX_DIRECT_DEPTH`) frozen for compatibility with `W5-1`.
  2. Profile and optimize `ThreadObserveOps` / `Scheduler` thread census (`thread-enumerate:default` at `3,473.7 ms`) so dead/collected historical entries do not cause quadratic scans across repeated `listThreads` calls while strictly preserving weak reachability (`INV-HEAP-002/003`).
  3. Add bulk frame slot discard helpers (`discardWords`, `discardRefs` with nulling) in `Fiber` used by `Code.unwind` and streamline `AsyncUnwind` segment copying while preserving `INV-STACK-001..005` and `INV-RTS-001..004`.
- **Required Tests (`+`, `-`, regression):**
  - `Wave5RtsPerfCheck` covering `+` (thread census snapshot accuracy, GC reclamation of unreferenced completed threads, deep sync/async unwind correctness), `-` (stale census cannot resurrect dead threads, `STM_RETRY` bypasses ordinary catch, masked async exceptions stay pending), and existing RTS regressions.

### 4. `WT-W5-NOFIB-CLOSEOUT` (`W5-4`: Resolve `nofib` Address & Harness Blockers)
- **Worktree:** `/tmp/wt-w5-nofib-closeout` (branch `perf/w5-nofib-closeout`)
- **Owned Files:**
  - `jvm/rts/src/ghcjvm/rts/Addr.java`
  - `jvm/rts/src/ghcjvm/rts/AddrCopyOps.java`
  - `jvm/rts/src/ghcjvm/rts/NativeSegment.java`
  - `jvm/rts/src/ghcjvm/rts/MallocOps.java`
  - `jvm/compiler/src/ghcjvm/compiler/AddrCopyFamily.java`
  - `scripts/run_nofib.py`
  - `tests/bench/test_nofib.py`
  - `jvm/rts/test/ghcjvm/rts/Wave5AddrCopyNofibCheck.java` (new)
- **Technical Scope:**
  1. Diagnose `shootout/fannkuch-redux` (`copyAddrToAddr# src range overruns span`): trace the exact source/destination `Addr` owners, offsets, and length on `fannkuch-redux`, identify why the span check trips (e.g., byte array / address lowering or extent calculation), and fix the underlying defect while keeping strict pre-write bounds validation intact (`INV-TEST-003`).
  2. Diagnose `real/maillist` (`golden-mismatch:stdout=9900B:golden=11600B` where both native and JVM emit identical 9,900B stdout) and check `real/smallpt`, `spectral/secretary`, and `real/ben-raytrace` staging/dependencies in `scripts/run_nofib.py`.
- **Required Tests (`+`, `-`, regression):**
  - `Wave5AddrCopyNofibCheck` and `tests/bench/test_nofib.py` covering `+` (`fannkuch-redux` pattern, exact-end/overlapping copies), `-` (genuine out-of-bounds/negative/closed-segment copies still throw before destination mutation), and existing `AddrCopyOps` tests.
