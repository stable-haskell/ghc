Compiler claims are only as credible as the independent oracles that try to falsify them. `ghc-ng` separates implementation slices from read-only differential oracles, enforces same-source benchmarking provenance, and pairs every defect fix with a full regression triad.

### 9.1 Upstream `runtests.py` & 10,796-Test Longitudinal Pixel Matrix

Rather than maintaining a cherry-picked private test suite, `ghc-ng` executes the **unmodified upstream GHC 9.14 `testsuite/`** (10,796 tests) through upstream's own `runtests.py --config target_wrapper=...` harness, tracking per-test pass/fail/skip trajectories across canonical variants with `catalog_sha256` pinned to prevent silent test exclusion.[^1]

### 9.2 Same-Source `.hs` Benchmarking & Anomaly Auditing

Every head-to-head `(target / native)` ratio ingested into the [performance history](docs/reports/perf-history.json) and audited by the anomaly detector (`A1–A7`) must satisfy three mechanical provenance rules[^2]:

1. **SHA-256 identical `.hs` source provenance:** Both native `stock` GHC and the target variant compile the exact same canonical `.hs` source files (`benchmarks/suite/**` or upstream `nofib/**`).
2. **Real end-to-end compilation pipeline:** Hand-emitted target AST/IR/bytecode benchmark corpora and custom "adapted" native `.hs` denominators are mechanically refused at ingestion time.
3. **Byte-identical stdout & seeded-input canary:** Both binaries execute with identical CLI arguments, produce byte-identical output, and pass a seeded-input canary proving genuine execution rather than prebaked constants.

### 9.3 External Verifiers, Test Triads & Flag-Sprawl Governance

- **External third-party verifiers:** Every emitter is verified by independent tools outside the codebase — HotSpot bytecode verifier + `Loader.check` (JVM), `llvm-bcanalyzer` + `opt -passes=verify` (LLVM `.bc`), `codesign --verify` / `llvm-readobj` (native Mach-O/ELF/PE), `ilverify` (CoreCLR 10), and `wasmtime compile` (WasmGC).
- **Mandatory `+`/`-`/Regression test triad:** Every discovered defect ships in the same commit with (1) an exact failing-first regression reproducer, (2) positive valid boundary and real-corpus cases, and (3) negative malformed/adversarial refusal cases proving fail-closed behavior.
- **Flag-sprawl governance:** Every compiler flag, environment variable, and JVM system property is audited in the [flag-sprawl registry](docs/reports/flag-sprawl-registry.json)[^3] so superseded experimental switches are retired rather than accumulated:

{{LIVE_FLAG_SPRAWL}}

- **Cross-dashboard consistency gate:** Automated HTML/JSON and external `node --check` JS validation gates verify JSON receipts, template hygiene, canonical variant ordering, and cross-panel mathematical consistency across all cockpit dashboards.[^4]

### 9.4 Honest Current Program Status

`ghc-ng` strictly separates completed engine milestones from active production qualification tracks:

- **`flagship-probes` is `DONE`** (`100/100`; `10/10` kernel & FFM admission probes passing in the [flagship probe receipt](docs/reports/flagship-apps-status.json)[^5]), whereas **full upstream `flagship-apps` is `ACTIVE`** (`85%` engine / `10%` prod in [project tracks](docs/reports/project-tracks.json)[^5]), tracking the 9 per-app `flagship:*` sub-cards (`alex`, `happy`, `hscolour`, `ShellCheck`, `cabal-install`, `pandoc`, `ghcup`, `simplex-chat`, `cardano-node`) inside its `missing_to_100` array — `PROBES ONLY` / active upstream build burndown, never falsely claimed `Full Upstream DONE`.
- **`release-distribution` is `ACTIVE` (`75%` prod):** Local packaging and verification pipelines exist[^5], while live signed and notarized multi-platform publishing remains in active qualification.
- **`dependent-haskell` is `ISOLATED` off `master`** to protect core `stable-ghc-ng-9.14` stability.

The live status summary below is generated directly from [project tracks](docs/reports/project-tracks.json)[^5]:

{{LIVE_TRACKS_STATUS}}

[^1]: Upstream `runtests.py` driver & pixel matrix: `src:scripts/run_upstream_runtests.py`, `src:scripts/testsuite_pixel_matrix.py`, `src:docs/reports/testsuite-pixel-normal.json`.
[^2]: Benchmark ingestion, anomaly auditor, and dashboard renderer: `src:scripts/ingest_wave_results.py`, `src:scripts/audit_perf_dashboard.py`, `src:scripts/perf_dashboard.py`, `src:docs/reports/perf-history.json`.
[^3]: Flag-sprawl registry: `src:docs/reports/flag-sprawl-registry.json`.
[^4]: Cross-dashboard consistency & JS lint gates: `src:scripts/check_all_dashboards.py`, `src:scripts/check_dashboard_js.py`.
[^5]: Flagship probe receipt, release verifier, and project tracks: `src:docs/reports/flagship-apps-status.json`, `src:docs/reports/project-tracks.json`, `src:scripts/verify_release_pipeline.py`.
