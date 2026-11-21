# Work Order: Upstream GHC Full Test-Suite Analysis, Curation, & 1px-Per-Test Longitudinal Pixel-Matrix (`commits × tests × ways × targets`)

- **Work Order ID:** `WO-TESTSUITE-PIXEL-MATRIX-001`
- **Target Reference:** `TODO.md` (`Longitudinal Full Test-Suite Pixel-Matrix Visualization (commits × tests × ways × targets)`)
- **Execution Engine:** `muse` (`muse-spark-1.3`, `--parallel-tool-calls`, `--subagent-worktree-isolation`)
- **Integration Branch / Worktree:** `feat/testsuite-pixel-matrix-curation` in `.worktrees/wt-testsuite-pixel`
- **Priority & Resource Contract:** Strictly disjoint, local-only static analysis, catalog curation, and pure-Python visualization/ledger tooling. **JVM Performance Waves hold #1 priority** on CPU, build locks, and all remote benchmark hosts (`aarch64-darwin-3.lan`, `aarch64-darwin-4.lan`, `aarch64-darwin-5.lan`).

---

## 1. Mission & Product Vision

We want longitudinal visibility across the **entire pinned upstream GHC 9.14 testsuite** (`639` `.T` files across `108` `testsuite/tests/*` directories and `16` `libraries/*/tests` directories — ~`10,000+` test declarations) over commit history (`~200+` runs), rendered as crisp 2D status rasters where **1 test = 1 pixel**:

- **X-axis (`width ≈ 10,000 px`):** Every upstream GHC test declaration, deterministically clustered by **compiler pipeline subgroup / component** (`parser` → `rename` → `typecheck` → `deSugar` → `simplCore` → `demand/arity/cpr` → `simplStg/unarise` → `codeGen` → `primops/numeric/simd` → `rts/gc/exceptions` → `concurrent/stm` → `ffi` → `th/ghci/bytecode/plugins` → `backpack/cabal/driver` → `libraries` → `perf/programs`).
- **Y-axis (`height = N_commits`, e.g. `200 px` after 200 runs):** Chronological commit rows (`top = oldest` or configurable `--commit-order chronological|reverse`, default `top-to-bottom = oldest-to-newest` so vertical streaks flow downward over time).
- **Pixel Color Semantics (1 test × 1 commit = 1 RGB pixel):**
  - **Green (`#22c55e`):** `PASS` (expected pass, succeeded)
  - **Red (`#ef4444`):** `FAIL` (unexpected failure / timeout / crash)
  - **Amber (`#f59e0b`):** `EXPECTED_BROKEN` (`expect_broken` / `expect_broken_for` reproduced as expected)
  - **Cyan (`#06b6d4`):** `UNEXPECTED_PASS` (marked `expect_broken` upstream, passed on target)
  - **Violet (`#a855f7`):** `BLOCKED` (explicitly gated on unimplemented capability such as `Goal 0014` TH/GHCi or `INV-FFI-003` private `StgClosure*` C RTS internals)
  - **Dark Slate (`#334155`):** `SKIPPED` / `WAY_NA` (not applicable to this `(target, way)` / OS / arch per `.T` modifiers)
  - **Deep Neutral (`#0f172a`):** `NOT_RUN` (eligible slot not yet executed at that commit)
- **Multi-Dimensional Stratification (`commits × tests × ways × targets`) — Strictly 2D Facets (Never 3D):**
  - Drawing `(commits × tests × ways × targets)` in 3D is visually uninformative and occludes failures.
  - Instead, stratify the hypercube into **separate 2D `(commits × tests)` images**, indexed by `(target, way)` facet — e.g.:
    - **Targets:** `jvm-temurin25`, `jvm-graal25`, `jvm-pure`, `clr-net10`, `clr-nativeaot`, `llvm-bc`, `ncg-x86_64`, `ncg-aarch64`, `ncg-armv7a`, `stock-ghc-oracle`
    - **Ways / Flavours:** `normal`, `optasm` (`-O`), `O2`, `threaded1`, `threaded2`, `profasm`, `ghci`, `hpc`, `sanity`, plus backend-specific runtime modes where recorded.
  - Pair the PNG rasters with a **standalone zero-dependency HTML5 Canvas viewer** (`image-rendering: pixelated`) supporting instant `(target, way)` facet switching, subgroup band rulers, `<1ms` hover/click inspection for `(commit, target, way, band, suite, test_id, outcome, modifiers, blocker)`, and **2D Diff / XOR comparison** between any two `(target, way)` facets or commits.

---

## 2. Mandatory Massively Parallel Multi-Subagent Workflow (Map-Reduce Architecture)

**CRITICAL EXECUTION DIRECTIVE FOR `MUSE`:**
You (`muse-spark-1.3`) are the **Lead Architect & Single Integration Owner**. You **MUST NOT** scan or curate all `639` `.T` files sequentially in a single agent loop. You **MUST** execute a **massively parallel multi-subagent workflow** (`16` corpus-shard subagents + `4` specialist engineering subagents = **`20+` subagents** across coordinated parallel waves).

### Subagent Coordination & Disjoint-Write Rules
1. **Disjoint Output Paths:** Every subagent MUST be assigned an explicit, strictly disjoint output path so parallel writers never collide:
   - Corpus discovery subagents write ONLY to `.build/tmp/testsuite-curation/shards/shard-XX.json` and `.build/tmp/testsuite-curation/shards/shard-XX-notes.md`.
   - Specialist engineering subagents write ONLY to their assigned module/test/doc files (or isolated subagent worktrees reconciled by you).
2. **Shared Read-Only Inputs:**
   - Pinned upstream GHC 9.14 source tree: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`
     - Testsuite root: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests`
     - Testsuite driver & config: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/driver/` (`runtests.py`, `testlib.py`, `testglobals.py`) and `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/config/ghc`
     - Core library tests: `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/*/tests`
   - Existing repository runners & committed evidence (READ-ONLY — never mutate!):
     - `scripts/ghc_testsuite_ledger.py` & `state/ghc-testsuite/ledger.json`
     - `scripts/run_upstream_testsuite_campaign.py` & `docs/reports/ghc-testsuite-campaign.json`
     - `scripts/run_stock_ghc_testsuite.py` & `docs/reports/ghc-stock-runtests.json`
     - `docs/reports/nofib-summary.json` & `docs/testing/CONFORMANCE-PLAN.md`
3. **One Integration Owner:** Only you (the root `muse` session) merge the 16 shard manifests, run final cross-module integration checks, clean `.build/tmp/testsuite-curation/`, and create the git commits on `feat/testsuite-pixel-matrix-curation`.

---

### Wave 1A: 16 Parallel `.T` Corpus Discovery & Curation Subagents (`Shard-01` .. `Shard-16`)

First, build (or delegate to a fast bootstrap helper) a shared, deterministic `.T` AST/DSL extractor module (e.g. `scripts/testsuite_t_parser.py` or a submodule imported by `scripts/testsuite_pixel_matrix.py`) OR provide the exact normalized JSON schema to **16 parallel subagents** launched simultaneously across these **16 strictly disjoint directory shards** of `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`:

| Shard ID | Assigned Upstream Directories (under `testsuite/tests/` unless `libraries/...`) | Primary Pipeline Band(s) |
| :--- | :--- | :--- |
| **`shard-01`** | `parser`, `layout`, `printer`, `diagnostic-codes`, `warnings`, `wcompat-warnings`, `linters` | `01-parser-diagnostics` |
| **`shard-02`** | `rename`, `module`, `iface`, `showIface`, `interface-stability`, `hiefile`, `count-deps`, `stage1` | `02-rename-iface` |
| **`shard-03`** | `typecheck` (all subdirectories: `should_compile`, `should_fail`, `should_run`, `bug1465`, etc.) | `03-typecheck-core` |
| **`shard-04`** | `indexed-types`, `polykinds`, `saks`, `dependent`, `vdq-rta`, `quantified-constraints`, `impredicative`, `unsatisfiable` | `04-types-dependent-families` |
| **`shard-05`** | `gadt`, `patsyn`, `roles`, `rep-poly`, `linear`, `type-data`, `unlifted-datatypes`, `unboxedsums`, `default`, `extendedliterals` | `05-types-data-unlifted` |
| **`shard-06`** | `deriving`, `generics`, `ado`, `mdo`, `arrows`, `monadfail`, `qualifieddo`, `rebindable`, `overloadedlists`, `overloadedrecflds`, `overloadedstrings`, `partial-sigs` | `06-deriving-sugar-extensions` |
| **`shard-07`** | `deSugar`, `pmcheck`, `corelint`, `eyeball` | `07-desugar-pmcheck` |
| **`shard-08`** | `simplCore`, `arityanal`, `callarity`, `cpranal`, `dmdanal` | `08-core-opt-demand` |
| **`shard-09`** | `core-to-stg`, `simplStg`, `cps`, `cmm`, `regalloc`, `llvm` | `09-stg-cmm-codegen-ir` |
| **`shard-10`** | `codeGen` (`should_compile`, `should_fail`, `should_run`, `should_gen_asm`), `determinism`, `cross` | `10-codegen` |
| **`shard-11`** | `primops`, `numeric`, `array`, `simd` | `11-primops-numeric-simd` |
| **`shard-12`** | `rts`, `exceptions`, `hp2ps`, `hpc`, `profiling` | `12-rts-exceptions-profiling` |
| **`shard-13`** | `concurrent`, `process`, `Win32` | `13-concurrent-io-os` |
| **`shard-14`** | `ffi`, `hsc2hs`, `jsffi`, `javascript`, `wasm`, `ghci-wasm` | `14-ffi-foreign-targets` |
| **`shard-15`** | `th`, `quotes`, `quasiquotation`, `splice-imports`, `annotations`, `plugins`, `tcplugins`, `ghci`, `ghci.debugger`, `ghci-browser`, `ghc-e`, `runghc`, `bytecode`, `dynlibs` | `15-th-ghci-plugins-interp` |
| **`shard-16`** | `backpack`, `cabal`, `driver`, `ghc-api`, `haddock`, `lib`, `package`, `perf`, `programs`, `safeHaskell`, `utils`, **PLUS all `libraries/*/tests`** (`libraries/base/tests`, `libraries/ghc-compact/tests`, `libraries/ghc-heap/tests`, `libraries/ghc-internal/tests`, `libraries/template-haskell/tests`) | `16-driver-packages-libraries-perf` |

**Verification Rule for Shards:** Ensure `union(shard-01 .. shard-16)` covers **100% of all `.T` files** under both `testsuite/tests` and `libraries/*/tests` (`639` `.T` files total; if any directory was missed, assign it explicitly so zero `.T` files are left unparsed!).

#### Per-Test Metadata Each Shard Subagent Must Extract & Curate
For every `test(...)` declaration (including loop-generated / helper-wrapped declarations such as `for ...: test(...)` or `backpack_*` helpers, and explicitly flagging commented-out `#test(...)` entries separately so declaration denominators match upstream `.T` ground truth):
1. **`canonical_id`:** `<suite_relpath>:<test_name>` (e.g. `codeGen/should_run:cgrun001` or `libraries/base/tests/Concurrent:conc001`).
2. **`band_id` & `band_order`:** Deterministic compiler-component cluster band (`01` .. `16`, or refined `20`-band canonical taxonomy).
3. **`suite_relpath` & `t_file`:** Relative path from GHC root (`testsuite/tests/.../all.T` or `libraries/.../*.T`) + 1-based line number.
4. **`runner_action`:** Exact test runner (`compile`, `compile_fail`, `compile_and_run`, `multimod_compile`, `multimod_compile_and_run`, `MultiMod...`, `ghci_script`, `makefile_test`, `run_command`, `backpack_compile`, etc.).
5. **`ways_modifier`:** Extracted `only_ways([...])`, `omit_ways([...])`, `extra_ways([...])`, plus inherited `setTestOpts(...)` file-level modifiers!
6. **`feature_gates` & `curated_blockers`:**
   - `req_c` / `.c` extra sources (distinguishing ordinary C FFI `INV-FFI-001` vs `#include "Rts.h"` / `StgClosure*` private GHC RTS internals `INV-FFI-003` — **have each shard subagent actually inspect referenced `.c`/`.cmm` files in its shard to classify `ordinary_c_ffi` vs `ghc_rts_internal_c` vs `handwritten_cmm`!**)
   - `req_th` / `TemplateHaskell` / `QuasiQuotes` (`goal_0014_th`)
   - `req_interp` / `ghci` / `bytecode` (`goal_0014_ghci`)
   - `req_profiling` (`profiling_way`)
   - `req_smp` / `threaded` (`concurrency_smp`)
   - `req_rts_linker` / `dynlibs` / `plugins`
   - `arch_specific` (`x86_64`, `aarch64`, `wasm32`, `javascript`, `arm`) & `os_specific` (`mingw32`/`Win32`, `linux`, `darwin`)
   - `upstream_broken` (`expect_broken(ticket)`, `expect_broken_for(ticket, ways)`, `fragile(ticket)`).
7. **`target_eligibility`:** Curated applicability per backend family (`jvm_pure`, `jvm_native_ffm`, `clr`, `llvm`, `ncg`) as one of `eligible_now`, `gated_goal_0014_th_ghci`, `gated_goal_0016_cabal_pkg`, `inapplicable_ghc_rts_c_cmm`, `inapplicable_foreign_arch_os`, `upstream_perf_stat_only`.
8. **Shard Curation Notes (`shard-XX-notes.md`):** Dynamic Python loops in `.T` files, tricky `Makefile` tests, C/Cmm inspection findings, and high-value conformance cohorts within that shard.

---

### Wave 1B: 4 Parallel Specialist Engineering Subagents

Launch these **4 specialist subagents** in parallel alongside/overlapping Wave 1A:

1. **`Subagent-Ways-And-Config` (Upstream Driver & Ways Matrix):**
   - Inspect `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/config/ghc`, `testsuite/driver/testglobals.py`, `testsuite/driver/testlib.py`, and `testsuite/driver/runtests.py`.
   - Produce the authoritative `ways` taxonomy (exact flags, RTS requirements, default run ways vs `extra_ways` vs `only_ways` resolution rules) and map how `(target, way)` facets stratify tests cleanly without conflating `WAY_NA` (gray/slate) with `NOT_RUN` (dark neutral) or `FAIL` (red).

2. **`Subagent-Evidence-Adapters` (Ledger & Campaign Provenance Ingestion):**
   - Inspect `scripts/ghc_testsuite_ledger.py`, `state/ghc-testsuite/ledger.json`, `scripts/run_upstream_testsuite_campaign.py`, `docs/reports/ghc-testsuite-campaign.json`, `scripts/run_stock_ghc_testsuite.py`, and `docs/reports/ghc-stock-runtests.json`.
   - Implement lossless, read-only ingestion adapters that map every existing recorded test outcome (with exact `implementation_commit`, `way`, `profile`/`target`, `ghc_source_rev`, and outcome classification) into the longitudinal pixel-matrix run store (`INV-COMP-003`, `INV-TEST-001/002/003`).

3. **`Subagent-Pixel-Raster-Core` (`scripts/testsuite_pixel_matrix.py` Core & Pure-Stdlib PNG Encoder):**
   - Implement a zero-external-dependency, pure-Python-3-stdlib (`zlib`, `struct`, `json`, `gzip`, `hashlib`, `pathlib`) longitudinal matrix engine and **true 1-pixel-per-test PNG encoder/decoder**:
     - **Deterministic Pinned Column Allocation:** Sort initial catalog by `(band_order, suite_relpath, test_name)` → `column_index = 0 .. N-1`. Support incremental catalog updates (`--update-catalog`) that **preserve existing `(band_id, canonical_id) -> column_index` bindings within each band** (or append new tests at the end of their subgroup band with explicit band-offset mapping) so historical longitudinal streaks never scramble!
     - **Exact 2D Facet Rasterizer:** Given `(target, way)` and `M` commit rows across `N` catalog tests, emit an exact **`N × M` 8-bit indexed-color (`PLTE`) or 24-bit RGB PNG** where pixel `(x, y)` is strictly `test[x]` at `commit[y]` (`1 test == 1 pixel`!). Also support optional `--band-separators` (off by default in strict `1px == 1 test` mode; available as overlay in HTML viewer so pixel coordinates stay exact `x == column_index`).
     - **2D Diff / XOR Rasterizer (`--diff-facets` / `--diff-commits`):** Generate a 2D comparison PNG highlighting regressions (`PASS → FAIL` bright magenta/red), fixes (`FAIL → PASS` bright emerald), and target/way divergences (`jvm-temurin25` vs `jvm-graal25`, or `normal` vs `threaded2`).

4. **`Subagent-HTML-Canvas-Viewer` (Interactive 2D Facet & Diff Explorer):**
   - Implement the self-contained HTML5 viewer generator (`--render-html <out.html>`):
     - Crisp nearest-neighbor canvas (`image-rendering: pixelated; ctx.imageSmoothingEnabled = false`) capable of smoothly panning and zooming a **`10,000 × 200`** (`2,000,000` pixel) raster at 60 fps!
     - Multi-dimensional **2D Facet Selector Controls** (`Target` selector × `Way` selector + `Compare / XOR Diff against Target/Way` toggle — strictly 2D facets, zero 3D!).
     - Interactive X-axis **Component Band Header Bar** (click a band like `10-codegen` or `13-concurrent-io-os` to zoom directly to its column range; search box to jump to any `T12345` or suite!).
     - Instant `<1ms` **Hover & Click Inspector Panel** showing `(commit, timestamp, target, way, column_index, band, suite_relpath, test_name, runner_action, status, curated_eligibility, blocker_tags, upstream_ticket)`.
     - Summary scorecard ribbon per facet (`Total Catalog`, `Eligible`, `Pass`, `Fail`, `Expected Broken`, `Blocked`, `Skipped/Way-NA`, `Not Run`).

---

### Wave 2: Integration Owner Consolidation, Real-Corpus Execution, & Verification

Once Waves 1A and 1B complete, you (the Integration Owner) must:
1. **Reconcile & Verify Catalog Completeness:**
   - Merge all 16 shards into the canonical curated catalog (`docs/testing/testsuite-catalog.json` — keep JSON compact/minified or neatly structured; verify size is reasonable, e.g., `< 3–4 MB`, or store concise keys with a clear schema header) and verify:
     - Every `.T` file in `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests` and `libraries/*/tests` (`639` files) is accounted for (`missing_t_files == 0`).
     - Compare parsed counts on the 6 suites in `scripts/run_upstream_testsuite_campaign.py` (`563` declarations including `#test('T7319'...)` tracked as commented) and the 34 suites in `scripts/run_stock_ghc_testsuite.py` (`1,174` declarations) and document exact reconciliation!
2. **Author `docs/testing/TESTSUITE-CURATION.md`:**
   - Comprehensive architectural curation report covering:
     - Exact total `.T` files, active test declarations, and commented/disabled declarations across `testsuite/tests` + `libraries/*/tests`.
     - Breakdown table across all **16 compiler-component bands** (test count, `compile` vs `compile_fail` vs `compile_and_run` vs `ghci_script` vs `makefile_test`, ordinary C FFI vs private GHC RTS C/Cmm `INV-FFI-003`, TH/GHCi `Goal 0014`, arch/OS skips).
     - Stratification matrix across upstream `ways` (`normal`, `optasm`, `threaded1`, `threaded2`, `profasm`, `ghci`, ...) and GHC-JVM / CLR / LLVM / NCG `targets`.
     - Exact CLI workflow for appending new campaign runs over the next `~200` commits and regenerating stratified `10,000 × N` PNG rasters + the interactive HTML viewer.
3. **Smoke-Render Real Evidence Into `.build/testsuite-pixel-matrix/`:**
   - Run `python3 scripts/testsuite_pixel_matrix.py` to ingest `state/ghc-testsuite/ledger.json`, `docs/reports/ghc-testsuite-campaign.json`, and `docs/reports/ghc-stock-runtests.json` into `.build/testsuite-pixel-matrix/` and render real stratified `N_tests × N_commits` PNGs + `.build/testsuite-pixel-matrix/index.html`!
   - *(Do NOT commit binary `.png` or `.build/` outputs into git; commit the deterministic catalog, curation report, CLI tool, and unit tests!)*
4. **Comprehensive Unit & Integration Test Suite (`tests/foundation/test_testsuite_pixel_matrix.py`):**
   - Run `python3 -m unittest tests.foundation.test_testsuite_pixel_matrix -v` and verify 100% pass:
     - `.T` parser accuracy on real tricky `.T` patterns (multiline `test(...)`, Python loops/comprehensions, `setTestOpts`, `only_ways`/`omit_ways`/`extra_ways`, `expect_broken_for`, C/Cmm header classification).
     - Catalog schema validation, zero duplicate `canonical_id`s (or explicit disambiguation when a `.T` file declares ways/variants), and deterministic column stability across incremental catalog updates.
     - Pure-stdlib PNG binary verification (parse PNG `IHDR` + `IDAT` via `zlib.decompress`, unfilter scanlines, and assert exact `width == N_tests`, `height == N_commits`, and exact RGB/palette pixel values at known `(x, y)` coordinates!).
     - Stratification across `(target, way)` facets + 2D Diff/XOR raster accuracy.
     - Lossless read-only ingestion of real committed `state/ghc-testsuite/ledger.json`, `docs/reports/ghc-testsuite-campaign.json`, and `docs/reports/ghc-stock-runtests.json`.
     - Standalone HTML viewer generation & JSON payload integrity.

---

## 3. Hard Guardrails & Safety Invariants (NON-NEGOTIABLE)

1. **Zero Contention With JVM Performance Waves:**
   - Do **NOT** execute `ghc-jvm-frontend`, `./gradlew`, `javac`, `nix build`, `make ready`, `runtests.py --run`, or any test compilation campaign. This work-order is strictly static `.T`/source analysis, curation, ledger ingestion, and pure-Python visualization tooling.
   - Do **NOT** SSH into or touch `aarch64-darwin-3.lan`, `aarch64-darwin-4.lan`, or `aarch64-darwin-5.lan`.
   - Do **NOT** signal unrelated host processes. Wrap any subprocess commands in bounded `timeout`.
2. **Strict Disjoint File Scope ( inside `.worktrees/wt-testsuite-pixel` ):**
   - Allowed tracked paths to create/modify:
     - `docs/testing/WORK-ORDER-TESTSUITE-PIXEL-MATRIX.md` (already present; keep intact)
     - `docs/testing/TESTSUITE-CURATION.md`
     - `docs/testing/testsuite-catalog.json`
     - `scripts/testsuite_pixel_matrix.py` (plus optional clean helper `scripts/testsuite_t_parser.py` if modularized)
     - `tests/foundation/test_testsuite_pixel_matrix.py`
   - **NEVER** modify `jvm/`, `frontend/`, `benchmarks/`, `TODO.md`, `state/ghc-testsuite/ledger.json`, `docs/reports/ghc-testsuite-campaign.json`, `docs/reports/ghc-stock-runtests.json`, or `docs/reports/PERF-DASHBOARD.md` (`INV-TEST-001`, `INV-TEST-003`).
3. **Zero Third-Party Python Dependencies (`INV-COMP-006`):**
   - Use Python 3 standard library ONLY (`zlib`, `struct`, `ast`, `tokenize`, `json`, `gzip`, `hashlib`, `html`, `argparse`, `unittest`, `concurrent.futures`, `pathlib`). No `Pillow`, `numpy`, `matplotlib`, or external packages.
4. **Git & Commit Hygiene:**
   - Remove all temporary shard files in `.build/tmp/testsuite-curation/` (or keep strictly under gitignored `.build/`) before committing; verify `git status` shows ONLY your intended tracked files.
   - Commit on branch `feat/testsuite-pixel-matrix-curation` as `Moritz Angermann <moritz@zw3rk.com>` with `SPDX-License-Identifier: Apache-2.0` headers on new Python files, `Goal-0005-Category: none` trailer, and zero AI/model attribution. Never push to `origin`.
