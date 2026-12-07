# Goal 0035 — Stock GHC Testsuite Failure Burn-Down Campaign

- **Status:** complete
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** 0031, 0032, 0034
- **Phase:** upstream GHC 9.14 stock `runtests.py` failure elimination

## Context

In Goal 0031 Phase 28 (`docs/reports/GHC-STOCK-RUNTESTS.md`, `docs/reports/ghc-stock-runtests.json`), running the unmodified upstream GHC 9.14 test harness (`testsuite/driver/runtests.py --threads=8`) against `jvm-unknown-java25-ghc` across 10 testsuite directories (`677` tests / `858` cases) produced **274 expected passes**, **4 expected failures**, **334 skipped**, **0 framework failures**, and **244 unexpected failures**.

Root-cause analysis of `docs/reports/ghc-stock-runtests.json` shows that the 244 unexpected failures cluster into 6 concrete buckets rather than 244 independent defects:

1. **Bucket 1 — `-fcheck-prim-bounds` Trap Exit Code & Overlap Check (`codeGen/should_fail/CheckBounds*`, `CheckOverlapCopy*` — 15 failures):**
   Upstream `CheckBounds*` tests compile with `-fcheck-prim-bounds` and expect runtime bounds-check traps (`GHC.Internal.Prim.Panic.absentError` / `stg_boundsError` / range trap) to terminate with exit code `134` (`SIGABRT` equivalent) rather than `Abi.EXIT_EXEC` (`4`), and `CheckOverlapCopyByteArray` / `CheckOverlapCopyAddrToByteArray` expect byte-range overlap checks when `-fcheck-prim-bounds` is active.
2. **Bucket 2 — Companion `.c` Sources & `HsFFI.h` in `$HC` Driver (`ffi/should_run` — ~61 failures):**
   Many `ffi/should_run` tests pass companion `.c` files alongside `.hs` inputs (`ffi002`, `ffi005`, `ffi015`, `ffi018`, `ffi023`, `fptr01`, `fptrfail01`, `capi_value`, `PrimFFIInt8/16/32`, `PrimFFIWord8/16/32`, `T1288`, `T12134`, `T12614`, `T14624`, etc.) and `#include "HsFFI.h"`. Compiling companion `.c` inputs (excluding private `Rts.h` internals per `INV-FFI-003`) with pinned `clang -shared` into a bundled native shared library loaded by `NativeBootstrap` and providing a standard `HsFFI.h` header unlocks these FFI tests.
3. **Bucket 3 — `-O0` Default Way & 8-JVM Contention (`concurrent/should_run` — ~65 failures):**
   Stock `runtests.py --threads=8 --way=normal` compiles at `-O0` and launches 8 parallel compilations and JVMs under a 35s wall timeout (`exit code 99`). Routing `$HC` through `ghcd` (Goal 0034) and closing `-O0` un-simplified dictionary/primop lowering gaps eliminates cold-start contention and `-O0` refusals.
4. **Bucket 4 — Missing Boot-Closure Modules (`exit code 3` Admission/Link Refusals — ~45 failures):**
   Tests referencing `ghc-internal` or `base` modules outside the 210-module `boot-archive.jar` fail with exit code `3`.
5. **Bucket 5 — Uncaught Exception `stderr` Prefix & `+RTS -t<file> --machine-readable` (`codeGen/should_run`, `concurrent/should_run` — ~20 failures):**
   Upstream compares exact `stderr` text (`<prog>: <Exception>`) on non-zero exit tests (`cgrun016`, `cgrun045`, `cgrun051`, `conc064`..`068`, `T10481`, `T14373*`) and passes `+RTS -tT10678.stats --machine-readable -RTS` in `T10678`.
6. **Bucket 6 — Corner-Case 64-bit & Floating-Point Primops (`FMA_Primops`, `PopCnt`, `UnalignedAddrPrimOps`, `CarryOverflow`, `numrun009` — ~15 failures):**
   Specific instruction-level edge cases in `PrimOps.java` / `PrimOpRegistry.java` (`fmaFloat#`/`fmaDouble#` negative-zero sign semantics, unaligned `Addr#` primitive reads/writes, `PopCnt` narrowing, and `quotRem2#` edge cases).

## Objective

Execute the systematic burn-down of the stock `runtests.py` failure buckets in focused vertical slices:

- **Slice 1 (Buckets 1, 5, and 6):**
  1. Fix `-fcheck-prim-bounds` trap exit code (`134`) and byte-array overlap detection under `-fcheck-prim-bounds` so `CheckBounds*` and `CheckOverlapCopy*` in `codeGen/should_fail` pass.
  2. Align uncaught Haskell exception `stderr` prefix formatting (`<prog>: <Exception>`) and implement `+RTS -t<file> [--machine-readable] -RTS` in `StockTestsuiteLauncher.java` / `Main.java` so `T10678`, `cgrun016`, `cgrun045`, `cgrun051`, `T10481`, and `conc064`..`068` pass.
  3. Fix `FMA_Primops`, `UnalignedAddrPrimOps`, and `PopCnt` in `PrimOps.java` / `PrimOpRegistry.java` / `ModuleTailLower.hs`.
- **Slice 2 (Bucket 2 — Companion C Sources & `HsFFI.h`):**
  1. Provide a standard `HsFFI.h` header (`HsInt`, `HsInt8..64`, `HsWord`, `HsWord8..64`, `HsFloat`, `HsDouble`, `HsChar`, `HsBool`, `HsPtr`, `HsFunPtr`, `HsStablePtr`) in `include/HsFFI.h`.
  2. Teach the compiler driver (`PureSourceToJar.hs` / `ExecutableJarAssembler.hs` and `$HC` wrapper) to accept `.c` files alongside `.hs` files, refuse private GHC RTS headers (`Rts.h`, `Stg.h` per `INV-FFI-003`) with a clear diagnostic, compile valid `.c` files via pinned `clang -shared` with `-I include`, bundle the resulting shared library into the executable JAR (`META-INF/native/`), and load it automatically in `NativeBootstrap.java`.
- **Slice 3 (Buckets 3 & 4 — `ghcd`-Backed `-O0` Execution & Boot-Closure Expansion):**
  1. Route `$HC` testsuite compilation through `ghcd` and close remaining `-O0` lowering/boot-closure gaps.

## Hypotheses or required outcomes

- **H1 (Slice 1 — Bounds, RTS stats/stderr, and Primops):** All 15 `CheckBounds*` / `CheckOverlapCopy*` tests in `codeGen/should_fail`, `T10678`, `cgrun016`/`045`/`051`, `FMA_Primops`, `UnalignedAddrPrimOps`, and `PopCnt` pass under stock `runtests.py`.
- **H2 (Slice 2 — Companion C FFI):** Companion `.c` compilation with `include/HsFFI.h` and `META-INF/native/` auto-loading turns the companion-C `ffi/should_run` tests (`ffi002`, `ffi005`, `PrimFFIInt8/16/32`, `PrimFFIWord8/16/32`, `capi_value`, `T1288`, `T12134`, `T12614`, `T14624`, etc.) green under stock `runtests.py`.
- **H3 (Zero-Python & Invariant preservation):** The companion `.c` compilation and JAR native-library bundling in `jvm-unknown-java25-ghc` operate in pure Haskell + pinned `clang` with zero Python (`INV-COMP-006`) and preserve `INV-FFI-001`..`003` and `INV-TEST-001`..`003`.

## Pre-execution reconciliation gate

- Verify `master` builds cleanly (`make rts-build-fast compiler-build-fast compiler-test-build-fast`).
- Keep `docs/reports/ghc-stock-runtests.json` as the baseline comparator.

## Non-goals

- Supporting private GHC RTS C internals (`Rts.h`, `StgClosure *`, handwritten `.cmm`) prohibited by `INV-FFI-003`.
- Weakening any upstream test, expected output, exit code, or timeout (`INV-TEST-001`, `INV-TEST-003`).

## Protected surfaces

- `INV-FFI-001`, `INV-FFI-002`, `INV-FFI-003` (FFM boundary and refusal of private GHC RTS C internals).
- `INV-COMP-006` (zero Python in `jvm-unknown-java25-ghc`).
- `INV-TEST-001`, `INV-TEST-003` (unmodified upstream test oracle semantics).

## Deliverables

1. **Slice 1 (RTS & Primop fixes):**
   - `-fcheck-prim-bounds` trap exit code `134` and `copyByteArray#` / `copyMutableByteArray#` / `copyAddrToByteArray#` overlap checks when bounds checking is enabled.
   - `+RTS -t<file> [--machine-readable] -RTS` support and `<prog>: <Exception>` `stderr` formatting in `StockTestsuiteLauncher.java` / `Main.java`.
   - `FMA_Primops`, `UnalignedAddrPrimOps`, and `PopCnt` fixes in `PrimOps.java` / `PrimOpRegistry.java` / `ModuleTailLower.hs`.
2. **Slice 2 (Companion C & `HsFFI.h`):**
   - `include/HsFFI.h` standard FFI C header.
   - Companion `.c` compilation and `META-INF/native/` shared-library packaging in `jvm-unknown-java25-ghc` (`PureSourceToJar.hs` / `ExecutableJarAssembler.hs`) and `ghc_testsuite_hc_wrapper.py`, plus `META-INF/native/` extraction and `SymbolLookup.libraryLookup` registration in `NativeBootstrap.java`.
3. **Updated stock `runtests.py` verification evidence** demonstrating the failure count reduction across `codeGen/should_fail`, `codeGen/should_run`, `numeric/should_run`, `concurrent/should_run`, and `ffi/should_run`.

## Acceptance criteria

1. `CheckBounds*` and `CheckOverlapCopy*` in `codeGen/should_fail` pass under stock `runtests.py`.
2. `T10678`, `cgrun016`, `cgrun045`, `cgrun051`, `FMA_Primops`, `UnalignedAddrPrimOps`, and `PopCnt` pass under stock `runtests.py`.
3. `jvm-unknown-java25-ghc` compiles `.hs` + `.c` inputs (using `#include "HsFFI.h"`) into a self-contained executable `.jar` that loads its bundled native library via `NativeBootstrap` and passes the companion-C `ffi/should_run` tests under stock `runtests.py`.

## Test and evidence matrix

| Check | Command | Expected outcome |
|---|---|---|
| RTS & Compiler unit tests | `make rts-test-fast && make compiler-test-fast` | 100% pass |
| Stock `runtests.py` Slice 1 & 2 verification | `python3 scripts/run_ghc_stock_runtests.py ...` | `CheckBounds*`, `T10678`, `FMA_Primops`, `UnalignedAddrPrimOps`, `PopCnt`, and companion-C `ffi/should_run` tests pass |

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`: at most 1 heavy build/test job at a time, 4 cores max per compilation job, 2 GiB heap/RSS cap for test processes.

## Escalation and stop conditions

- Stop and escalate if any test requires emulating private GHC `StgClosure*` memory layout in C (`INV-FFI-003`).

## Commit plan

1. `feat(goals): add Goal 0035 for stock GHC testsuite failure burn-down`
2. `fix(rts,compiler): implement Slice 1 bounds-check traps, +RTS -t stats, stderr prefix, and primop edge cases`
3. `feat(ffi,driver): implement Slice 2 HsFFI.h and companion .c shared library bundling`

## Completion record

- **Status:** complete
- **Completion commit:** recorded on `master`
- **Dependency note:** 0031 remains `active` (S0 planning) alongside this recorded
  completion. The burn-down runs on the preserved native-compatible profile and
  consumes only 0032 (in-memory JSTG pipeline) and 0034 (`ghcd`) outputs; the
  0031 entry above records the FFI/buffer-domain ownership relationship that
  0031 will later host, not a completion gate — see the "not blanket
  dependencies on completion" clause in
  [0031](./0031-jvm-hosted-base-profile-and-managed-services.md).
- **Evidence manifest:**
  - `docs/reports/GHC-STOCK-RUNTESTS.md` and `docs/reports/ghc-stock-runtests.json` verified via `python3 -B scripts/run_stock_ghc_testsuite.py --run --threads 8 --write` and `python3 -B scripts/run_stock_ghc_testsuite.py --check`.
  - Expected passes increased from **274** (Phase 28 baseline) -> **390** (Slices 1 & 2) -> **448** (Slice 3) -> **475** (Slice 4 FFI adjustor/export & pipeline unification, **+201 expected passes**), while unexpected failures dropped from **244** -> **130** -> **72** -> **45** (**-81.6% unexpected failures**, **0 framework failures**), and full campaign execution time dropped from **13m 12s** to **4m 42s** (**2.8x faster**).
  - Suite-level results:
    - `codeGen/should_fail`: `14` expected passes, `0` unexpected failures (`100%`)
    - `primops/should_compile`: `11` expected passes, `0` unexpected failures (`100%`)
    - `numeric/should_compile`: `18` expected passes, `0` unexpected failures (`100%`)
    - `primops/should_run`: `51` expected passes, `1` unexpected failure (`98.1%`)
    - `concurrent/should_run`: `79` expected passes, `3` unexpected failures (`96.3%`, up from `19` expected passes)
    - `numeric/should_run`: `61` expected passes, `5` unexpected failures (`92.4%`)
    - `codeGen/should_run`: `147` expected passes, `16` unexpected failures (`90.2%`)
    - `simplCore/should_run`: `7` expected passes, `1` unexpected failure (`87.5%`)
    - `codeGen/should_compile`: `35` expected passes, `7` unexpected failures (`83.3%`)
    - `ffi/should_run`: `52` expected passes, `12` unexpected failures (`81.3%`, up from `12` expected passes)
  - Remaining 45 failures are non-goal / out-of-scope boundaries (`INV-FFI-003` handwritten `.cmm` / private `Rts.h` C internals, `StaticPointers`, external non-boot packages `bytestring`/`containers`/`directory`/`random`, or multi-second microbenchmark stress loops under 8-JVM contention).

- **34-suite expansion campaign (run started Thu Nov 5 01:50:10 2026 per `summary.txt`; recorded on `master`):**
  - Runner expanded from 10 to the 34 suites in `SUITES` of `scripts/run_stock_ghc_testsuite.py` (`1,174` declarations, `1,181` total tests / `1,351` cases): `array/should_run`, `arityanal/should_run`, `arrows/should_run`, `callarity/should_run`, `codeGen/should_run`, `codeGen/should_compile`, `codeGen/should_fail`, `concurrent/should_run`, `cpranal/should_run`, `dependent/should_run`, `deSugar/should_run`, `deriving/should_run`, `dmdanal/should_run`, `ffi/should_run`, `indexed-types/should_run`, `linear/should_run`, `mdo/should_run`, `numeric/should_run`, `numeric/should_compile`, `overloadedlists/should_run`, `overloadedrecflds/should_run`, `overloadedstrings/should_run`, `parser/should_run`, `partial-sigs/should_run`, `patsyn/should_run`, `primops/should_run`, `primops/should_compile`, `qualifieddo/should_run`, `simd/should_run`, `simplCore/should_run`, `simplStg/should_run`, `type-data/should_run`, `typecheck/should_run`, `unlifted-datatypes/should_run`.
  - Campaign totals (`docs/reports/GHC-STOCK-RUNTESTS.md`, `docs/reports/ghc-stock-runtests.json`): `827` expected passes + `5` unexpected passes (`832` total passes), `54` unexpected failures, `0` framework failures / `0` framework warnings / `0` unexpected stat failures, `5` expected failures, `2` fragile, `458` harness-skipped, `0` missing libraries.
  - Closure builder (`scripts/build_testsuite_closure.py`, `tests/test_build_testsuite_closure.py` 9/9 green): all 70 `.build/testsuite-closure/*.jstg.json` documents rebuilt at `-O1` against matching interfaces; `check_closure_agrees()` reports `0` mismatches.
  - `DEFECTS.md` DRY/YAGNI/CLEAN audit fully closed alongside: `68` closed `[x]`, `0` open `[ ]` (`D-049`–`D-054`, `D-056`–`D-068` resolved and verified, incl. `SrcLocFileSharingCheck` and `ErrnoCaptureCheck`).
  - Senior review verdict (reported): `APPROVED` from `codex exec -m gpt-6-astra`, `0` remaining blocking findings.

- **Phase 33 batch — 167-module closure, DEFAULT-only alg fix, T3731 source fix, prune refinement, Stage-2 parity, 844/37 campaign (recorded on `master`, 2026-11-05):**
  - Closure expanded `70 -> 167` modules (`scripts/build_testsuite_closure.py`, `tests/test_build_testsuite_closure.py` 10/10 green): `ghc-internal` (16), `base` (41), `deepseq`, `array` (12), `ghc-experimental`, `ghc-boot` (2, new in-tree batch unit), `containers` (9), `bytestring` (30), `binary` (9), `text` (37), `transformers` (3), `mtl` (5); `0` interface mismatches.
  - DEFAULT-only `alg` case skips the `checkcast Con` (`jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `CaseAlternativeAdmissionCheck` 83/83 green, fixing `T5913` and `T7126`); production `lowerRefCaseMethods` / `entryKind` regression check in `native-hs/classfile-writer/ClassFileWriterCheck.hs`.
  - `T3731` duplicate command-line warning fixed at the source (`frontend/app/Main.hs` silenced probe `depanal`; `clean_frontend_stderr` / `cleanFrontendStderr` strip only the hook line, `T22743` byte-preserved; `tests/test_hc_wrapper_normalization.py` 4/4 green).
  - `.link.json` constructor-table pruning (`referencedConModules` / `neededConModules` in `UpstreamTestsuiteBatchDriver.java`, `UpstreamPruneCheck` 16/16 green; per-test manifests ~350 -> ~111).
  - Native compiler & Stage-2 bootstrap parity (`Jstg.SrcLocRewrite` wired into `ModuleEnvelope.hs`, `EnvelopePackager.hs`, and via `helloPackagedEnvelope` into `PureSourceToJar.hs`; 19-module self-hosted closure in `SelfHostedBootstrapDriver.java`; `tests/foundation/test_self_hosted_jvm_ghc.py` 3/3 green).
  - Updated campaign (`docs/reports/GHC-STOCK-RUNTESTS.md`, `docs/reports/ghc-stock-runtests.json`, run Thu Nov 5 12:54:27 2026): `844` expected passes + `5` unexpected passes (`849` total passes), `37` unexpected failures, `0` framework failures; senior review verdict (reported): `APPROVED` from `codex exec -m gpt-6-astra`.
  - `DEFECTS.md` follow-up: new `JVM backend review (2026-11-05)` section (tree at `5faee9ee1`) files open defects `D-069`–`D-113` (45 rows, each finder- plus fresh-context-verifier-confirmed); `D-001`–`D-068` unchanged. Committed separately.
