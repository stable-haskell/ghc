Compiler claims are only as credible as the independent oracles that try to falsify them. `ghc-ng` enforces strict separation between implementation slices and verification oracles (`INV-TEST-001`..`INV-TEST-005`) alongside industrial-compiler craftsmanship rules (`INV-QUAL-001`..`INV-QUAL-007`).

### 9.1 Identical Upstream `runtests.py --config target_wrapper` & Longitudinal Pixel Matrix

Rather than maintaining a cherry-picked private test suite, `ghc-ng` executes the **unmodified upstream GHC 9.14 `testsuite/`** (10,796 tests) through `src:scripts/run_upstream_runtests.py` using upstream's own `runtests.py --config target_wrapper=...` harness, tracking per-test pass/fail/skip trajectories across canonical variants in `src:scripts/testsuite_pixel_matrix.py` and `src:docs/reports/testsuite-pixel-normal.json` (with `catalog_sha256` pinned to prevent silent test exclusion, `INV-TEST-003`).

### 9.2 Cryptographic Same-Source `.hs` Benchmarking (`INV-TEST-004`)

Every head-to-head `(target / native)` ratio ingested by `src:scripts/ingest_wave_results.py`, audited by `src:scripts/audit_perf_dashboard.py` (Anomaly Auditor `A1–A7`), and rendered by `src:scripts/perf_dashboard.py` MUST satisfy `INV-TEST-004`:

1. **SHA-256 identical `.hs` source provenance:** Both native `stock` GHC and the target variant compile the exact same canonical `.hs` source files (`benchmarks/suite/**` or upstream `nofib/**`).
2. **Real end-to-end compilation pipeline:** Hand-emitted target AST/IR/bytecode benchmark corpora and custom "adapted" native `.hs` denominators are mechanically refused at ingestion time.
3. **Byte-identical stdout & seeded-input canary:** Both binaries execute with identical CLI arguments, produce byte-identical output, and pass a seeded-input canary proving genuine execution rather than prebaked constants.

### 9.3 External Verifiers, `+`/`-`/Regression Triads (`INV-QUAL-007`) & Flag-Sprawl Governance

- **External third-party verifiers (`INV-QUAL-002`):** Every emitter is verified by independent tools outside the codebase — HotSpot bytecode verifier + `Loader.check` (JVM), `llvm-bcanalyzer` + `opt -passes=verify` (LLVM `.bc`), `codesign --verify` / `llvm-readobj` (native Mach-O/ELF/PE), `ilverify` (CoreCLR 10), and `wasmtime compile` (WasmGC).
- **Mandatory `+`/`-`/Regression test triad (`INV-QUAL-007`):** Every discovered defect ships in the same commit with (1) an exact failing-first regression reproducer, (2) positive (`+`) valid boundary/real-corpus cases, and (3) negative (`-`) malformed/adversarial refusal cases proving fail-closed behavior.
- **Flag-sprawl governance (`INV-QUAL-006`):** Every compiler flag, environment variable, and JVM system property is audited in `src:docs/reports/flag-sprawl-registry.json` so superseded experimental switches are retired rather than left to rot:

{{LIVE_FLAG_SPRAWL}}

- **Cross-dashboard fail-closed consistency gate:** `src:scripts/check_all_dashboards.py` and `src:scripts/check_dashboard_js.py` (`node --check`) validate JSON receipts, zero template/render defects, canonical variant ordering, and cross-panel mathematical consistency across all cockpit dashboards.

### 9.4 Honest Current Program Status (`INV-TEST-005` Skeptical Audit)

In strict compliance with `INV-TEST-002` (fact vs inference separation) and `INV-TEST-005` (periodic skeptical `DONE` audits), `ghc-ng` separates completed engine milestones from active production qualification tracks. In particular:

- **`flagship-probes` is `DONE` (`100/100`; `10/10` kernel & FFM admission probes passing in `src:docs/reports/flagship-apps-status.json`),** whereas **full upstream `flagship-apps` is `ACTIVE` (`85%` engine / `10%` prod in `src:docs/reports/project-tracks.json`), tracking the 9 per-app `flagship:*` sub-cards (`alex`, `happy`, `hscolour`, `ShellCheck`, `cabal-install`, `pandoc`, `ghcup`, `simplex-chat`, `cardano-node`) inside its `missing_to_100` array — `PROBES ONLY` / active upstream build burndown, never falsely claimed `Full Upstream DONE`.**
- **`release-distribution` is `ACTIVE` (`75%` prod):** local packaging and verification pipelines exist (`src:scripts/verify_release_pipeline.py`), while live signed/notarized multi-platform publishing remains in active qualification.
- **`dependent-haskell` is `ISOLATED` off `master`** to protect core `stable-ghc-ng-9.14` stability.

The live status summary below is generated directly from `src:docs/reports/project-tracks.json`:

{{LIVE_TRACKS_STATUS}}
