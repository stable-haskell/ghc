# Upstream GHC Testsuite Curation Report (Wave 2)

Covers `docs/testing/testsuite-catalog.json` (schema 1, ~2.2 MiB, 10,820
records), built by merging 16 shard curations over the pinned GHC source
(`testsuite/tests` + `libraries/*/tests`). Parent work order:
[WORK-ORDER-TESTSUITE-PIXEL-MATRIX.md](./WORK-ORDER-TESTSUITE-PIXEL-MATRIX.md)
(Wave 2, item 2). Shard notes/JSONs lived under
`.build/tmp/testsuite-curation/shards/` and were removed after consolidation;
per-shard provenance is summarized in Section 6.

## 1. Corpus totals

| Quantity | Count | Notes |
|---|---|---|
| `.T` files (pinned source) | 641 | `find` count over `testsuite/tests` + `libraries/*/tests` |
| Files with >= 1 declaration | 639 | distinct `f` values in the catalog |
| Files with zero active declarations | 2 | empty stub `libraries/ghc-internal/tests/all.T`; commented-only `testsuite/tests/haddock/should_fail_flag_haddock/all.T` (3 `#test(` lines) |
| Catalog records | 10,820 | columns `0..10819`, band/suite/name sort order |
| Active-form records | 10,813 | runnable, gated, inapplicable, or perf-stat records |
| Commented-out decls tracked as records | 2 | `cmm/should_run:T17516`, `llvm/should_compile:T5486` (runner `(commented out)`) |
| Commented-out `#test(` decls (all shards) | 37 | 35 excluded + 2 tracked above |
| Shard active-form sum | 10,792 | consolidation net is +2 (Section 6) |

Commented-out inventory by band: 01: 7 (`read006/007/012/013/020`,
`Ppr008/010`); 02: 6 (`rn010`, `rn038`, `rnfail037`, `mod28/57/78`);
03: 1 (`tc134`); 04: 1 (`T11311` run variant; the compile variant is
active); 05: 10 (`gadt-dim1..8`, `Arith`, `sum_api_annots`); 06: 1
(`arrowdo3`); 08: 1 (`simpl006`); 09: 2 (both tracked); 10: 1
(`#test('T7319')` group, 4 lines); 14: 1 (`ffi/should_fail` +1);
16: 6 (`haddockE001-3`, `integerGmpInternals`, `rts_so`, `SafeRecomp01`).
Bands 07, 11, 12, 13, 15 have zero commented-out declarations.

## 2. Reconciliation against the runner scripts

### 2.1 Upstream campaign (`scripts/run_upstream_testsuite_campaign.py`, 563)

Denominators count `test(` lines per suite file (live + commented).
Catalog holds logical records, so the two differ exactly where the line
count and the logical count disagree:

| Suite | Live | Commented | Denominator | Catalog | Delta |
|---|---|---|---|---|---|
| `codeGen/should_run` | 174 | 1 (`T7319`) | 175 | 181 | +7 recovered, -1 commented excluded |
| `primops/should_run` | 53 | 0 | 53 | 53 | 0 |
| `numeric/should_run` | 69 | 0 | 69 | 69 | 0 |
| `concurrent/should_run` | 102 | 0 | 102 | 102 | 0 |
| `ffi/should_run` | 74 | 0 | 74 | 74 | 0 |
| `simplCore/should_run` | 90 | 0 | 90 | 91 | +1 recovered |
| Total | 562 | 1 | 563 | 570 | +8 / -1 |

Recovered declarations (missed by the shard line pass, found on
re-parse; each is a distinct `(file, line)` call site): `T20137`,
`T20735`, `T23146`, `T23146_lifted`, `T23146_lifted_unlifted`,
`T23146_liftedeq`, `T25374` (nested per-test `all.T` files at the top of
`codeGen/should_run`), and `T16893` (nested `simplCore/should_run/T16893/`).
The commented `#test('T7319')` block is excluded from the catalog; the
live `T7319` record (line 120) is included. Executable proof:
`test_reconciliation_with_campaign_suites` (every campaign name is in the
catalog; the delta equals exactly the sets above).

### 2.2 Stock oracle (`scripts/run_stock_ghc_testsuite.py`, 1,174)

34 suites, `total_declarations == 1174` (asserted in
`test_reconciliation_with_stock_suites`). Catalog holds 1,181 records
for those suites: `1174 - 1` (commented `T7319`, same line as above;
`codeGen/should_run` is in both scripts) `+ 8` (same recovered set).
Every stock `(suite, test)` pair exists in the catalog (`missing == set()`).

## 3. Sixteen compiler-component bands

Runner abbreviations: `c` compile, `cf` compile_fail, `cr` compile_and_run,
`m` makefile_test, `g` ghci_script, `mm` multimod (`mmc`/`mmcf`/`mmcr`),
`mc` multi_compile, `bp` backpack, `rc` run_command, `ss` static_stats,
`mu` multiunit, `cb` via-helper `check_bounds_test`, `h` via-helper
`cmm_test`, `cg*` grep-dump runners, `o` other
(fragile/tab-prefixed/commented forms).

| Band | Columns | n | Runner mix |
|---|---|---|---|
| 01 parser-diagnostics | 0–729 | 730 | cf245 c203 m194 cr34 mm42 g12 |
| 02 rename-iface | 730–1455 | 726 | cf285 c239 mm135 m39 cr16 g9 o3 |
| 03 typecheck-core | 1456–3215 | 1760 | c827 cf695 cr140 mm62 m27 g6 o3 |
| 04 types-dependent-families | 3216–4285 | 1070 | c576 cf413 m23 g17 mm26 cr15 |
| 05 types-data-unlifted | 4286–4915 | 630 | c255 cf250 cr65 mm35 m8 g8 o9 |
| 06 deriving-sugar-extensions | 4916–5662 | 747 | c322 cf238 cr104 mm68 g9 m6 |
| 07 desugar-pmcheck | 5663–6011 | 349 | c269 cr63 mmc10 m4 cf2 g1 |
| 08 core-opt-demand | 6012–6639 | 628 | c383 cr116 m58 mm60 cf4 g6 o1 |
| 09 stg-cmm-codegen-ir | 6640–6737 | 98 | c62 cr11 m6 mcr6 h4 mm4 cf2 x2 o1 |
| 10 codegen | 6738–7032 | 295 | cr176 c43 m36 cb14 cga7 mcf5 mcr5 cca4 o5 |
| 11 primops-numeric-simd | 7033–7291 | 259 | cr223 c30 m4 cgc1 mmcr1 |
| 12 rts-exceptions-profiling | 7292–7632 | 341 | cr162 m78 rc51 mm31 mcr8 c7 o4 |
| 13 concurrent-io-os | 7633–7763 | 131 | cr129 mmfr1 mmcr1 |
| 14 ffi-foreign-targets | 7764–7927 | 164 | cr98 c27 m18 cf16 mm3 mcr1 wr1 |
| 15 th-ghci-plugins-interp | 7928–9248 | 1321 | g497 c263 m166 cf150 cr110 mm110 gm17 o8 |
| 16 driver-packages-libraries-perf | 9249–10819 | 1571 | cr437 m360 c255 cf78 mm134 bp141 g38 mu28 rc18 ss68 mc9 o5 |

`14` = Goal-0014 TH/GHCi-gated; `arch` = `inapplicable_foreign_arch_os`;
`eb`/`bf`/`fr` = catalog gate tags `expect_broken` / `expect_broken_for` /
`fragile`; `(+perfN)` = `upstream_perf_stat_only` fellow travellers.

| Band | C-FFI ord / RTS-Cmm | TH/GHCi + arch/OS | Upstream markers |
|---|---|---|---|
| 01 | 0 / 0 | 14:25 arch:0 | — (a) |
| 02 | 0 / 0 | 14:23 arch:0 | eb5 (+perf4) |
| 03 | 0 / 0 | 14:10 arch:0 | eb25 bf1 |
| 04 | 0 / 0 | 14:34 arch:0 | eb5 (+perf1) |
| 05 | 0 / 0 | 14:16 arch:0 | fr7 |
| 06 | 0 / 0 | 14:10 arch:0 | — (+perf1) |
| 07 | 0 / 0 | 14:3 arch:0 | — |
| 08 | 0 / 1 | 14:8 arch:0 | — (+perf1) |
| 09 | 0 / 0 | 14:0 arch:2 | — (+perf2) |
| 10 | 23 / 0 | 14:0 arch:15 | fr1 |
| 11 | 1 / 1 | 14:1 arch:82 | eb6 fr3 |
| 12 | 36 / 33 | 14:7 arch:0 | eb25 fr2 (+perf1) |
| 13 | 0 / 0 | 14:0 arch:9 | — |
| 14 | 48 / 0 | 14:4 arch:34 | eb17 fr6 |
| 15 | 20 / 4 | 14:1287 arch:7 | eb9 bf4 fr20 |
| 16 | 10 / 3 | 14:67 arch:0 | — (+perf264) |

C-FFI rule: ordinary C (stdio/stdint only, no RTS headers) is
`INV-FFI-001` and stays runnable/gated normally; any `Rts.h`/`Stg*`/
handwritten-Cmm surface is `INV-FFI-003` and maps to
`inapplicable_ghc_rts_c_cmm` (the JVM backend has no Cmm pipeline).
Totals: 138 ordinary, 42 RTS-Cmm. Goal-0014 total is 1,495 (band 15
alone: 1,287 — every `ghci_script`, `req_th`, `req_interp` record).
Non-exclusive `arch(`/`opsys(` guards that do not force exclusion are
recorded in `g` while the record stays eligible (wordsize-only gates
stay eligible: the 64-bit machine model is supported).

(a) Marker-extraction gap, band 01 — CLOSED: `update-catalog` gate
extraction now covers `ways_modifiers`-style markers, so the shard-01
observations (`expect_broken` on `T10582`,
`ListTuplePunsFamilies[Compat]`; `expect_broken_for` on `Overflow`;
`expect_fail` on `Test11018`, `Test17519`) are extracted to `g`/`xb`.
Catalog-wide distinct records: 217 `expect_broken`/`expect_broken_for`,
113 `fragile`/`fragile_for`, 19 `expect_fail`/`expect_fail_for`.
Execution fields `hc`/`ro`/`ef`/`mm`/`mc`/`ec`/`io`/`go` are populated,
and all 10,820/10,820 columns are preserved contiguous (`0..10819`).

## 4. Stratification design (`commits × tests × ways × targets`)

The 4-D hypercube is never rendered directly. Every view is a strictly 2D
facet indexed by `(target, way)`: raster width is always the test axis
(10,820 columns in catalog order), height is always the commit axis
(oldest at top unless `--commit-order reverse`). One test at one commit is
one pixel.

Targets (11): `jvm`, `jvm-temurin25`, `jvm-graal25`, `jvm-pure`,
`clr-net10`, `clr-nativeaot`, `llvm-bc`, `ncg-x86_64`, `ncg-aarch64`,
`ncg-armv7a`, `stock-ghc-oracle`. Ways are upstream GHC ways (`normal`,
`optasm`, `threaded1/2`, `profasm`, `ghci`, …) plus run-specific ways
(`g1`, `nonmoving*`, …) and the interpreter pair `ghci`/`ghci-opt`;
per-test way modifiers live in `w`/`wl` (`only`/`omit`/`extra`), and a
way the test does not run renders `NOT_RUN`, never `FAIL`.

Status palette (1 px = 1 test × 1 commit): PASS `#22C55E`, FAIL `#EF4444`,
EXPECTED_BROKEN `#F59E0B`, UNEXPECTED_PASS `#06B6D5`, BLOCKED `#A855F7`,
SKIPPED `#334155`, NOT_RUN `#0F172A`. Diff palette: same `#1E293B`,
regression (PASS→FAIL) `#FF2D78`, fix (FAIL→PASS) `#10B981`, other change
`#F59E0B`, involving NOT_RUN `#334155`.

Column assignment is append-stable: `col` follows band/suite/name sort
order today and `update-catalog` preserves every existing column (new
tests append at the end; re-parsed files keep their columns — enforced by
`test_update_catalog_preserves_columns`). The catalog carries no outcomes;
outcomes live in run stores (`runs.json`) keyed by `canonical_id`.

## 5. CLI reference (`scripts/testsuite_pixel_matrix.py`, stdlib only)

Rebuild the catalog from one re-parsed `.T` file (columns preserved):

```bash
python3 scripts/testsuite_pixel_matrix.py update-catalog \
  --catalog docs/testing/testsuite-catalog.json \
  --t-file testsuite/tests/parser/should_compile/all.T \
  --suite parser/should_compile --band-order 1 --band-id 01-parser-diagnostics \
  --source-root /nix/store/<pinned>-source --out docs/testing/testsuite-catalog.json
```

Ingest evidence into a run store (ledger = per-commit JVM runs; campaign
= admission sweep; stock = oracle report; all lossless, source verdicts
kept verbatim except ledger gate application):

```bash
python3 scripts/testsuite_pixel_matrix.py ingest \
  --catalog docs/testing/testsuite-catalog.json \
  --ledger state/ghc-testsuite/ledger.json \
  --campaign docs/reports/ghc-testsuite-campaign.json \
  --stock docs/reports/ghc-stock-runtests.json \
  --out .build/testsuite-pixel-matrix/runs.json
```

Render one stratified facet, diff two facets, diff two commits, scoreboard:

```bash
python3 scripts/testsuite_pixel_matrix.py render --catalog ... --runs ... \
  --target jvm --way normal [--commit-order reverse] --out facet-jvm-normal.png
python3 scripts/testsuite_pixel_matrix.py diff-facets --catalog ... --runs ... \
  --target-a jvm --way-a normal --target-b stock-ghc-oracle --way-b normal \
  --out diff-jvm-vs-stock.png
python3 scripts/testsuite_pixel_matrix.py diff-commits --catalog ... --runs ... \
  --target jvm --way normal --before <sha> --after <sha> --out diff.png
python3 scripts/testsuite_pixel_matrix.py stats --catalog ... --runs ...
```

Standalone viewer (HTML5 canvas, JSON payload integrity-checked):

```bash
python3 scripts/testsuite_pixel_matrix.py render-html --catalog ... --runs ... \
  --out .build/testsuite-pixel-matrix/index.html [--title "..."]
```

Longitudinal workflow over the next ~200 commits: after each campaign
commit, re-run `ingest` (run store appends one run per
`implementation_commit × way`), then `render` the watched facets and
`diff-commits` against the previous head. PNGs and `index.html` stay
under `.build/` and are never committed; the catalog, the two scripts,
and the unit tests are the committed surface. `.T` parsing library:
`scripts/testsuite_t_parser.py` (`parse_t_file`, `classify_opt_item`,
C-source classification) — import-only, no CLI.

Full-matrix execution (`scripts/run_full_testsuite_matrix.py`, stdlib
only): runs every catalog test through compile and (where the runner
demands it) run actions against a stock-GHC oracle or the JVM target,
mirroring upstream `testlib.simple_build` — compiler stdout+stderr are
compared combined against the `.stderr` golden (so `-ddump-*` output on
stdout matches), under the errmsg + whitespace normalizers plus
upstream-style `normalise_version` canonicalization of boot-package
versions (e.g. `base-4.21.0.0` vs the oracle's `base-4.22.0.0`):

```bash
python3 -B scripts/run_full_testsuite_matrix.py \
  --catalog docs/testing/testsuite-catalog.json \
  --ghc-source /path/to/pinned-ghc --target stock-ghc-oracle \
  --compiler /path/to/ghc --way normal --jobs 2 \
  --out-dir .build/tmp/matrix-stock-normal
```

## 6. Consolidation log (shard → catalog)

Shard JSON record total is 10,794 (incl. the 2 tracked commented-out);
catalog total is 10,796 (net +2). Per-band adjustments: 08: 624 → 628 (one record each from nested
per-test files missed by the shard pass — `dmdanal/should_run/T8425`,
`simplCore/should_compile/T16038` (own suite), `T18346`,
`simplCore/should_run/T16893`); 10: 286 → 295 (+7 `codeGen/should_run`
nested files `T20137/T20735/T23146/T25374`, +2 `codeGen/should_compile`
`cg009/cg010`); 15: 1333 → 1321 (−12 degenerate `test('', …)`
placeholder records with empty names/duplicate ids in
`annotations/should_{compile,fail,run}`); 16: 1546 → 1547 (+1
`libraries/base/tests`). File paths were normalized to the
`testsuite/tests/…` / `libraries/…` prefix form. The 639-file count
reconciles as 637 catalogued + the 2 zero-active files (Section 1).
The band-01 marker-extraction gap noted in Section 3(a) is closed
(re-parsed via `update-catalog` with `ways_modifiers`-style gate
extraction); no consolidation adjustment remains open.

## 7. Evidence

- `tests/foundation/test_testsuite_pixel_matrix.py`: 24/24 green —
  parser accuracy on real tricky `.T` patterns, catalog schema/shape,
  zero duplicate ids with contiguous `0..10819` band/suite/name-ordered
  columns, campaign + stock reconciliation, gate policy, pure-stdlib PNG
  round-trip at exact pixels, facet/diff accuracy, lossless ingestion of
  the real ledger/campaign/stock files, viewer payload integrity.
- Smoke renders (uncommitted, `.build/testsuite-pixel-matrix/`):
  `facet-jvm-normal.png`, `facet-jvm-normal-rev.png`, `facet-jvm-g1.png`,
  `facet-stock-normal.png`, `diff-jvm-vs-stock.png`, `diff-commits.png`,
  `index.html`, `runs.json` (3 runs: ledger `g1` + `normal`, campaign
  admission sweep, stock oracle).
- Size gate: catalog is 2,267,438 bytes (< 4 MiB;
  `test_catalog_size_reasonable`).
