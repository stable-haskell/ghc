# Remediation Backlog (P3 Idle-Slot Filler Queue)

Deterministic closed-loop queue mined from real testsuite and
performance data. `P2` rows are regression alerts; `P3` rows are
idle-slot fillers for Tier 2 dispatcher consumption via
`--next-filler N`.

## Provenance

- testsuite store: `docs/reports/testsuite-pixel-normal.json`
- stock baseline: `runtests:stock-ghc-9.14.1:normal`
- facets: graal-jar/O2, graal-jar/normal, graal-jar/opt, stock-stable-ghc/ghci, stock-stable-ghc/ghci-opt, stock-stable-ghc/normal, stock-stable-ghc/optasm, stock-stable-ghc/threaded1, stock-stable-ghc/threaded2, temurin-jar/normal, temurin-jar/opt
- perf history: `docs/reports/perf-history.json`
- prev wave: `2026-12-01-post-865aa0f49-w94z`
- latest wave: `2026-12-02-post-527db397b-w94z`

## Summary

- total items: 62
- P2 regression alerts: 11
- P3 idle-slot fillers: 51

## Remediation delta (commit-over-commit)

Exact FIXED (non-PASS -> PASS), REGRESSED (PASS -> non-PASS),
UNBLOCKED (BLOCKED -> PASS/FAIL), and TIMEOUT_ELIMINATED
(FAIL:COMPILE_TIMEOUT -> PASS/FAIL) counts between the latest
two runs of every multi-run testsuite facet, with the top
improved/regressed suites. A timeout flipping to
SKIPPED/BLOCKED counts as neither fixed nor eliminated.

| facet | prev -> latest | FIXED | REGRESSED | net | UNBLOCKED | TIMEOUT_ELIMINATED |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `graal-jar/normal` | `runtests:graal-jar:normal:7d09fba6d` -> `runtests:graal-jar:normal:8aec8382272a` | 5780 | 0 | +5780 | 0 | 0 |
| `stock-stable-ghc/ghci` | `runtests:stock-stable-ghc:ghci:5dcc81258` -> `runtests:stock-stable-ghc:ghci:f15f85748` | 49 | 0 | +49 | 0 | 0 |
| `stock-stable-ghc/ghci-opt` | `runtests:stock-stable-ghc:ghci-opt:5dcc81258` -> `runtests:stock-stable-ghc:ghci-opt:f15f85748` | 54 | 0 | +54 | 0 | 0 |
| `stock-stable-ghc/normal` | `runtests:stock-stable-ghc:normal:4a4557d83` -> `runtests:stock-stable-ghc:normal:9dfeef2bf` | 15 | 0 | +15 | 0 | 0 |
| `stock-stable-ghc/optasm` | `runtests:stock-stable-ghc:optasm:12a5cc2a6` -> `runtests:stock-stable-ghc:optasm:f15f85748` | 84 | 0 | +84 | 0 | 0 |
| `stock-stable-ghc/threaded1` | `runtests:stock-stable-ghc:threaded1:5a41bfe24` -> `runtests:stock-stable-ghc:threaded1:f15f85748` | 56 | 0 | +56 | 0 | 0 |
| `stock-stable-ghc/threaded2` | `runtests:stock-stable-ghc:threaded2:501036873` -> `runtests:stock-stable-ghc:threaded2:f15f85748` | 53 | 0 | +53 | 0 | 0 |
| `temurin-jar/normal` | `runtests:temurin-jar:normal:7d09fba6d` -> `runtests:temurin-jar:normal:9b964fb1c` | 2434 | 0 | +2434 | 0 | 0 |
| `temurin-jar/opt` | `runtests:temurin-jar:opt:64daecef3` -> `runtests:temurin-jar:opt:8aec8382272a` | 576 | 2 | +574 | 0 | 0 |

- `graal-jar/normal` top improved suites: typecheck (1629), indexed-types (391), parser (389), rename (369), deriving (235); top regressed suites: (none).

- `stock-stable-ghc/ghci` top improved suites: rts (17), hsc2hs (9), ffi (7), typecheck (3), driver (2); top regressed suites: (none).

- `stock-stable-ghc/ghci-opt` top improved suites: rts (16), hsc2hs (9), ffi (7), ghc-e (4), typecheck (3); top regressed suites: (none).

- `stock-stable-ghc/normal` top improved suites: plugins (4), driver (2), ghc-e (2), simplCore (2), th (2); top regressed suites: (none).

- `stock-stable-ghc/optasm` top improved suites: driver (28), ffi (14), cabal (11), rts (7), typecheck (5); top regressed suites: (none).

- `stock-stable-ghc/threaded1` top improved suites: rts (20), hsc2hs (9), ffi (8), driver (4), typecheck (3); top regressed suites: (none).

- `stock-stable-ghc/threaded2` top improved suites: rts (17), hsc2hs (9), ffi (8), driver (4), typecheck (3); top regressed suites: (none).

- `temurin-jar/normal` top improved suites: typecheck (727), indexed-types (225), simplCore (133), polykinds (125), parser (122); top regressed suites: (none).

- `temurin-jar/opt` top improved suites: typecheck (84), pmcheck (71), rename (60), deSugar (40), partial-sigs (39); top regressed suites: codeGen (1), lib (1).

## Queue (ranked)

| rank | id | priority | source | kind | impact | est_min | title |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | `perf-suite-regression-bignum-arith-show-arith` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: bignum-arith-show:arith (+26.4% vs prev wave) |
| 2 | `perf-suite-regression-bignum-arith-show-show` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: bignum-arith-show:show (+254.1% vs prev wave) |
| 3 | `perf-suite-regression-carry-overflow-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: carry-overflow:default (+28.5% vs prev wave) |
| 4 | `perf-suite-regression-exception-catch-unwind-sync` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: exception-catch-unwind:sync (+79.9% vs prev wave) |
| 5 | `perf-suite-regression-thunk-sieve-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: thunk-sieve:default (+34.6% vs prev wave) |
| 6 | `ts-regression-temurin-jar-opt-codegen-should-run-cgrun056` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: codeGen/should_run:cgrun056 [temurin-jar/opt] |
| 7 | `ts-regression-temurin-jar-opt-lib-integer-gcdinteger` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: lib/integer:gcdInteger [temurin-jar/opt] |
| 8 | `perf-suite-regression-integer-divmod-default` | P2 | perf_suite | regression | 92.88 | 35 | Perf wave regression: integer-divmod:default (+12.9% vs prev wave) |
| 9 | `perf-suite-regression-bytestring-builder-binary-default` | P2 | perf_suite | regression | 91.54 | 35 | Perf wave regression: bytestring-builder-binary:default (+11.5% vs prev wave) |
| 10 | `perf-suite-regression-exception-catch-unwind-async` | P2 | perf_suite | regression | 90.44 | 35 | Perf wave regression: exception-catch-unwind:async (+10.4% vs prev wave) |
| 11 | `perf-suite-regression-rfib-default` | P2 | perf_suite | regression | 85.93 | 35 | Perf wave regression: rfib:default (+5.9% vs prev wave) |
| 12 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 79.99 | 35 | NoFib outlier: simple (62.03x) |
| 13 | `ts-cluster-normal-backpack-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack FAIL (135 tests, temurin-jar/normal) |
| 14 | `ts-cluster-normal-codegen-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL (173 tests, temurin-jar/normal) |
| 15 | `ts-cluster-normal-deriving-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deriving FAIL (155 tests, temurin-jar/normal) |
| 16 | `ts-cluster-normal-desugar-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deSugar FAIL (93 tests, temurin-jar/normal) |
| 17 | `ts-cluster-normal-driver-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: driver FAIL (86 tests, temurin-jar/normal) |
| 18 | `ts-cluster-normal-ffi-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: ffi FAIL (91 tests, temurin-jar/normal) |
| 19 | `ts-cluster-normal-indexed-types-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: indexed-types FAIL (189 tests, temurin-jar/normal) |
| 20 | `ts-cluster-normal-module-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: module FAIL (142 tests, temurin-jar/normal) |
| 21 | `ts-cluster-normal-overloadedrecflds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: overloadedrecflds FAIL (81 tests, temurin-jar/normal) |
| 22 | `ts-cluster-normal-parser-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: parser FAIL (292 tests, temurin-jar/normal) |
| 23 | `ts-cluster-normal-partial-sigs-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: partial-sigs FAIL (151 tests, temurin-jar/normal) |
| 24 | `ts-cluster-normal-polykinds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: polykinds FAIL (108 tests, temurin-jar/normal) |
| 25 | `ts-cluster-normal-rename-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rename FAIL (340 tests, temurin-jar/normal) |
| 26 | `ts-cluster-normal-rep-poly-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rep-poly FAIL (88 tests, temurin-jar/normal) |
| 27 | `ts-cluster-normal-rts-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rts FAIL (82 tests, temurin-jar/normal) |
| 28 | `ts-cluster-normal-safehaskell-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: safeHaskell FAIL (104 tests, temurin-jar/normal) |
| 29 | `ts-cluster-normal-simplcore-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: simplCore FAIL (126 tests, temurin-jar/normal) |
| 30 | `ts-cluster-normal-th-unexpected-pass` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th UNEXPECTED_PASS (119 tests, temurin-jar/normal) |
| 31 | `ts-cluster-normal-typecheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL (966 tests, temurin-jar/normal) |
| 32 | `ts-cluster-normal-warnings-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: warnings FAIL (82 tests, temurin-jar/normal) |
| 33 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 76.79 | 35 | NoFib outlier: fluid (53.58x) |
| 34 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 74.34 | 35 | NoFib outlier: anna (48.69x) |
| 35 | `perf-nofib-outlier-mate` | P3 | perf_nofib | outlier | 70.59 | 35 | NoFib outlier: mate (41.19x) |
| 36 | `perf-nofib-outlier-sphere` | P3 | perf_nofib | outlier | 70.37 | 35 | NoFib outlier: sphere (40.75x) |
| 37 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 70.29 | 35 | NoFib outlier: hidden (40.58x) |
| 38 | `perf-nofib-outlier-cacheprof` | P3 | perf_nofib | outlier | 68.83 | 35 | NoFib outlier: cacheprof (37.65x) |
| 39 | `perf-nofib-outlier-scs` | P3 | perf_nofib | outlier | 68.69 | 35 | NoFib outlier: scs (37.38x) |
| 40 | `perf-nofib-outlier-rewrite` | P3 | perf_nofib | outlier | 68.46 | 35 | NoFib outlier: rewrite (36.92x) |
| 41 | `perf-nofib-outlier-parser` | P3 | perf_nofib | outlier | 68.23 | 35 | NoFib outlier: parser (36.45x) |
| 42 | `perf-nofib-outlier-prolog` | P3 | perf_nofib | outlier | 67.95 | 35 | NoFib outlier: prolog (35.90x) |
| 43 | `perf-nofib-outlier-puzzle` | P3 | perf_nofib | outlier | 67.94 | 35 | NoFib outlier: puzzle (35.88x) |
| 44 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 67.59 | 35 | NoFib outlier: paraffins (35.18x) |
| 45 | `perf-nofib-outlier-hartel-nucleic2` | P3 | perf_nofib | outlier | 67.58 | 35 | NoFib outlier: hartel/nucleic2 (35.15x) |
| 46 | `perf-nofib-outlier-hpg` | P3 | perf_nofib | outlier | 67.58 | 35 | NoFib outlier: hpg (35.16x) |
| 47 | `perf-suite-outlier-exception-catch-unwind-sync` | P3 | perf_suite | outlier | 63.44 | 35 | Slow warm cell: exception-catch-unwind:sync (13.44x) |
| 48 | `perf-suite-outlier-exception-catch-unwind-async` | P3 | perf_suite | outlier | 60.56 | 35 | Slow warm cell: exception-catch-unwind:async (10.56x) |
| 49 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 59.09 | 35 | Slow warm cell: bignum-arith-show:arith (9.09x) |
| 50 | `perf-suite-outlier-bernoulli-default` | P3 | perf_suite | outlier | 57.49 | 35 | Slow warm cell: bernoulli:default (7.49x) |
| 51 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 56.86 | 35 | Slow warm cell: stm-contended-bank:default (6.86x) |
| 52 | `perf-suite-outlier-bignum-arith-show-show` | P3 | perf_suite | outlier | 56.01 | 35 | Slow warm cell: bignum-arith-show:show (6.01x) |
| 53 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 54.86 | 35 | Slow warm cell: mvar-pingpong:default (4.86x) |
| 54 | `perf-suite-outlier-word-bitops-wrapper` | P3 | perf_suite | outlier | 54.42 | 35 | Slow warm cell: word-bitops:wrapper (4.42x) |
| 55 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 53.18 | 35 | Slow warm cell: integer-divmod:default (3.18x) |
| 56 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.06 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.06x) |
| 57 | `perf-suite-outlier-exception-catch-unwind-cancel-o0` | P3 | perf_suite | outlier | 53.04 | 35 | Slow warm cell: exception-catch-unwind:cancel-O0 (3.04x) |
| 58 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 53.03 | 35 | Slow warm cell: thread-ring:default (3.03x) |
| 59 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.57 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.57x) |
| 60 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 52.53 | 35 | Slow warm cell: atomic-primops-cas:default (2.53x) |
| 61 | `perf-suite-outlier-primes-default` | P3 | perf_suite | outlier | 52.46 | 35 | Slow warm cell: primes:default (2.46x) |
| 62 | `perf-suite-outlier-bytestring-builder-binary-default` | P3 | perf_suite | outlier | 52.04 | 35 | Slow warm cell: bytestring-builder-binary:default (2.04x) |

## Evidence notes

- `perf-suite-regression-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 9.093163073771333, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 7.192567011168161, "regression_pct": 26.42}
- `perf-suite-regression-bignum-arith-show-show`: {"cell": "bignum-arith-show:show", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 6.012821599732034, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 1.698074614852074, "regression_pct": 254.1}
- `perf-suite-regression-carry-overflow-default`: {"cell": "carry-overflow:default", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 1.7092128743492745, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 1.33020515685234, "regression_pct": 28.49}
- `perf-suite-regression-exception-catch-unwind-sync`: {"cell": "exception-catch-unwind:sync", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 13.43745420776159, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 7.469187201205317, "regression_pct": 79.91}
- `perf-suite-regression-thunk-sieve-default`: {"cell": "thunk-sieve:default", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 0.9760404609804773, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 0.7251985280416682, "regression_pct": 34.59}
- `ts-regression-temurin-jar-opt-codegen-should-run-cgrun056`: {"detail_note": "unexpected failure: exit code non-0: stderr: ========== Compiling cgrun056.hs Linking cgrun056 source-to-jar refused: envelope failed: ProcExit 1 --- stderr --- ghcjvm.compiler.finished.ModuleEnvelopeMain: finished-method refused: envelope[0] refused: finished-method refused: collection method bindings are not distinct full identities supervisor: tool-terminal si_code si_status 1 1 --- stdout ---", "facet": "temurin-jar/opt", "latest_commit": "8aec8382272ae6b34ede90a3e3aa3dccad394b1f", "latest_run_id": "runtests:temurin-jar:opt:8aec8382272a", "latest_status": "FAIL", "prev_commit": "64daecef3", "prev_run_id": "runtests:temurin-jar:opt:64daecef3", "prev_status": "PASS", "test": "codeGen/should_run:cgrun056"}
- `ts-regression-temurin-jar-opt-lib-integer-gcdinteger`: {"detail_note": "unexpected failure: exit code non-0: stderr: ========== Compiling gcdInteger.hs Linking gcdInteger source-to-jar refused: assembly failed: ProcExit 1 --- stderr --- ghcjvm-assemble: generated class validation failed: hs/main/Main: hs/main/Main: references java/lang/Throwable, outside its module, the runtime allowlist and the java.lang allowlist supervisor: tool-terminal si_code si_status 1 1 --- stdout ---", "facet": "temurin-jar/opt", "latest_commit": "8aec8382272ae6b34ede90a3e3aa3dccad394b1f", "latest_run_id": "runtests:temurin-jar:opt:8aec8382272a", "latest_status": "FAIL", "prev_commit": "64daecef3", "prev_run_id": "runtests:temurin-jar:opt:64daecef3", "prev_status": "PASS", "test": "lib/integer:gcdInteger"}
- `perf-suite-regression-integer-divmod-default`: {"cell": "integer-divmod:default", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 3.178695838495153, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 2.815922565945091, "regression_pct": 12.88}
- `perf-suite-regression-bytestring-builder-binary-default`: {"cell": "bytestring-builder-binary:default", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 2.0377346868412642, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 1.8268564042148023, "regression_pct": 11.54}
- `perf-suite-regression-exception-catch-unwind-async`: {"cell": "exception-catch-unwind:async", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 10.560233256313014, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 9.561872716767827, "regression_pct": 10.44}
- `perf-suite-regression-rfib-default`: {"cell": "rfib:default", "latest_snapshot": "2026-12-02-post-527db397b-w94z", "latest_warm_ratio": 1.416927842922948, "prev_snapshot": "2026-12-01-post-865aa0f49-w94z", "prev_warm_ratio": 1.3375480547078278, "regression_pct": 5.93}
- `perf-nofib-outlier-simple`: {"benchmark": "simple", "category": "spectral", "jvm_ms": 4898.934, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 78.97149999999999, "ratio": 62.034202212190486}
- `ts-cluster-normal-backpack-fail`: {"affected_count": 135, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-fail", "testsuite_subdir": "backpack"}
- `ts-cluster-normal-codegen-fail`: {"affected_count": 173, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["codeGen/should_compile:T10518", "codeGen/should_compile:T10667", "codeGen/should_compile:T14373", "codeGen/should_compile:T14373a", "codeGen/should_compile:T14373b"], "suggested_slice_id": "rem-ts-codegen-fail", "testsuite_subdir": "codeGen"}
- `ts-cluster-normal-deriving-fail`: {"affected_count": 155, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["deriving/should_compile:T10487", "deriving/should_compile:T11068_aggressive", "deriving/should_compile:T13919", "deriving/should_compile:T14094", "deriving/should_compile:T14578"], "suggested_slice_id": "rem-ts-deriving-fail", "testsuite_subdir": "deriving"}
- `ts-cluster-normal-desugar-fail`: {"affected_count": 93, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["deSugar/should_compile:DsStrictWarn", "deSugar/should_compile:GadtOverlap", "deSugar/should_compile:T10251", "deSugar/should_compile:T10662", "deSugar/should_compile:T13257"], "suggested_slice_id": "rem-ts-desugar-fail", "testsuite_subdir": "deSugar"}
- `ts-cluster-normal-driver-fail`: {"affected_count": 86, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["driver/T12062:T12062", "driver/T20030/test1:T20030_test1", "driver/T20030/test2:T20030_test2", "driver/T20030/test3:T20030_test3", "driver/T20030/test4:T20030_test4"], "suggested_slice_id": "rem-ts-driver-fail", "testsuite_subdir": "driver"}
- `ts-cluster-normal-ffi-fail`: {"affected_count": 91, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["ffi/should_compile:ReducingFfiSignature", "ffi/should_compile:T10460", "ffi/should_compile:T11983", "ffi/should_compile:T1357", "ffi/should_compile:T14125"], "suggested_slice_id": "rem-ts-ffi-fail", "testsuite_subdir": "ffi"}
- `ts-cluster-normal-indexed-types-fail`: {"affected_count": 189, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["indexed-types/should_compile:ATLoop", "indexed-types/should_compile:Class3", "indexed-types/should_compile:ClosedFam1", "indexed-types/should_compile:ClosedFam2", "indexed-types/should_compile:ExplicitForAllFams2"], "suggested_slice_id": "rem-ts-indexed-types-fail", "testsuite_subdir": "indexed-types"}
- `ts-cluster-normal-module-fail`: {"affected_count": 142, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["module:MultiExport", "module:T10233", "module:T1074", "module:T11432", "module:T11432a"], "suggested_slice_id": "rem-ts-module-fail", "testsuite_subdir": "module"}
- `ts-cluster-normal-overloadedrecflds-fail`: {"affected_count": 81, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["overloadedrecflds/should_compile:BootFldReexport", "overloadedrecflds/should_compile:NFSImport", "overloadedrecflds/should_compile:NoDRFModuleExport", "overloadedrecflds/should_compile:T11173", "overloadedrecflds/should_compile:T13352"], "suggested_slice_id": "rem-ts-overloadedrecflds-fail", "testsuite_subdir": "overloadedrecflds"}
- `ts-cluster-normal-parser-fail`: {"affected_count": 292, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["parser/prog001:parser.prog001", "parser/should_compile:ColumnPragma", "parser/should_compile:DumpParsedAst", "parser/should_compile:DumpParsedAstComments", "parser/should_compile:DumpRenamedAst"], "suggested_slice_id": "rem-ts-parser-fail", "testsuite_subdir": "parser"}
- `ts-cluster-normal-partial-sigs-fail`: {"affected_count": 151, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["partial-sigs/should_compile:ADT", "partial-sigs/should_compile:AddAndOr1", "partial-sigs/should_compile:AddAndOr2", "partial-sigs/should_compile:AddAndOr3", "partial-sigs/should_compile:AddAndOr4"], "suggested_slice_id": "rem-ts-partial-sigs-fail", "testsuite_subdir": "partial-sigs"}
- `ts-cluster-normal-polykinds-fail`: {"affected_count": 108, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["polykinds:BadKindVar", "polykinds:Freeman", "polykinds:KindVType", "polykinds:MonoidsFD", "polykinds:MonoidsTF"], "suggested_slice_id": "rem-ts-polykinds-fail", "testsuite_subdir": "polykinds"}
- `ts-cluster-normal-rename-fail`: {"affected_count": 340, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["rename/prog001:rename.prog001", "rename/prog002:rename.prog002", "rename/prog003:rename.prog003", "rename/prog004:rename.prog004", "rename/prog005:rename.prog005"], "suggested_slice_id": "rem-ts-rename-fail", "testsuite_subdir": "rename"}
- `ts-cluster-normal-rep-poly-fail`: {"affected_count": 88, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["rep-poly:EtaExpandStupid2", "rep-poly:LevPolyDataToTag2", "rep-poly:LevPolyLet", "rep-poly:RepPolyApp", "rep-poly:RepPolyArgument"], "suggested_slice_id": "rem-ts-rep-poly-fail", "testsuite_subdir": "rep-poly"}
- `ts-cluster-normal-rts-fail`: {"affected_count": 82, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["rts/T25198:T25198", "rts/continuations:T23513", "rts/continuations:cont_exn_masking", "rts/continuations:cont_missing_prompt_err", "rts/continuations:cont_nondet_handler"], "suggested_slice_id": "rem-ts-rts-fail", "testsuite_subdir": "rts"}
- `ts-cluster-normal-safehaskell-fail`: {"affected_count": 104, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["safeHaskell/check/pkg01:ImpSafe01", "safeHaskell/check/pkg01:ImpSafe02", "safeHaskell/check/pkg01:ImpSafe03", "safeHaskell/check/pkg01:ImpSafe04", "safeHaskell/check:Check01"], "suggested_slice_id": "rem-ts-safehaskell-fail", "testsuite_subdir": "safeHaskell"}
- `ts-cluster-normal-simplcore-fail`: {"affected_count": 126, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["simplCore/T9646:T9646", "simplCore/prog001:simplCore.prog001", "simplCore/prog002:simplCore.prog002", "simplCore/should_compile:DataToTagFamilyScrut", "simplCore/should_compile:DsSpecPragmas"], "suggested_slice_id": "rem-ts-simplcore-fail", "testsuite_subdir": "simplCore"}
- `ts-cluster-normal-th-unexpected-pass`: {"affected_count": 119, "facet": "temurin-jar/normal", "failure_status": "UNEXPECTED_PASS", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["th/overloaded:TH_overloaded_constraints", "th:ClosedFam2TH", "th:CodeQ_HKD", "th:FunNameTH", "th:QQInQuote"], "suggested_slice_id": "rem-ts-th-unexpected-pass", "testsuite_subdir": "th"}
- `ts-cluster-normal-typecheck-fail`: {"affected_count": 966, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["typecheck/T12441:T12441", "typecheck/T16127:T16127", "typecheck/T20524:T20524", "typecheck/T24026:T24026a", "typecheck/T24026:T24026b"], "suggested_slice_id": "rem-ts-typecheck-fail", "testsuite_subdir": "typecheck"}
- `ts-cluster-normal-warnings-fail`: {"affected_count": 82, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:9b964fb1c", "sample_tests": ["warnings/minimal:WarnMinimal", "warnings/minimal:WarnMinimalFail1", "warnings/minimal:WarnMinimalFail2", "warnings/minimal:WarnMinimalFail3", "warnings/should_compile/T10637:T10637"], "suggested_slice_id": "rem-ts-warnings-fail", "testsuite_subdir": "warnings"}
- `perf-nofib-outlier-fluid`: {"benchmark": "fluid", "category": "real", "jvm_ms": 3439.5195, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 64.19200000000001, "ratio": 53.58174694666001}
- `perf-nofib-outlier-anna`: {"benchmark": "anna", "category": "real", "jvm_ms": 4559.611999999999, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 93.6505, "ratio": 48.68753503718613}
- `perf-nofib-outlier-mate`: {"benchmark": "mate", "category": "spectral", "jvm_ms": 2007.1415, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 48.7315, "ratio": 41.18776356155669}
- `perf-nofib-outlier-sphere`: {"benchmark": "sphere", "category": "spectral", "jvm_ms": 3825.049, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 93.8775, "ratio": 40.74510931799419}
- `perf-nofib-outlier-hidden`: {"benchmark": "hidden", "category": "real", "jvm_ms": 3217.938, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 79.303, "ratio": 40.577758722873035}
- `perf-nofib-outlier-cacheprof`: {"benchmark": "cacheprof", "category": "real", "jvm_ms": 2984.9995, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 79.275, "ratio": 37.65373068432671}
- `perf-nofib-outlier-scs`: {"benchmark": "scs", "category": "real", "jvm_ms": 2969.566, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 79.4485, "ratio": 37.37724437843383}
- `perf-nofib-outlier-rewrite`: {"benchmark": "rewrite", "category": "spectral", "jvm_ms": 2344.12, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 63.484, "ratio": 36.924579421586536}
- `perf-nofib-outlier-parser`: {"benchmark": "parser", "category": "real", "jvm_ms": 2332.1355, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 63.9785, "ratio": 36.45186273513759}
- `perf-nofib-outlier-prolog`: {"benchmark": "prolog", "category": "real", "jvm_ms": 2300.28, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 64.075, "ratio": 35.89980491611393}
- `perf-nofib-outlier-puzzle`: {"benchmark": "puzzle", "category": "spectral", "jvm_ms": 4360.441, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 121.51650000000001, "ratio": 35.88353022017586}
- `perf-nofib-outlier-paraffins`: {"benchmark": "paraffins", "category": "imaginary", "jvm_ms": 2233.9309999999996, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 63.507999999999996, "ratio": 35.175584178371224}
- `perf-nofib-outlier-hartel-nucleic2`: {"benchmark": "hartel/nucleic2", "category": "spectral", "jvm_ms": 2768.9925000000003, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 78.7705, "ratio": 35.15265867298037}
- `perf-nofib-outlier-hpg`: {"benchmark": "hpg", "category": "real", "jvm_ms": 2779.8805, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_ms": 79.0685, "ratio": 35.15787576594978}
- `perf-suite-outlier-exception-catch-unwind-sync`: {"cell": "exception-catch-unwind:sync", "jvm_warm_ms": 75.08244790555555, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 5.585772222222222, "warm_ratio": 13.43745420776159}
- `perf-suite-outlier-exception-catch-unwind-async`: {"cell": "exception-catch-unwind:async", "jvm_warm_ms": 6.393709916666667, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.6373055555555556, "warm_ratio": 10.560233256313014}
- `perf-suite-outlier-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "jvm_warm_ms": 0.06592662222222223, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.007822222222222223, "warm_ratio": 9.093163073771333}
- `perf-suite-outlier-bernoulli-default`: {"cell": "bernoulli:default", "jvm_warm_ms": 42.884561850000004, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 5.725883333333333, "warm_ratio": 7.487005442952922}
- `perf-suite-outlier-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "jvm_warm_ms": 2.949675988888889, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.45377222222222224, "warm_ratio": 6.858160986700716}
- `perf-suite-outlier-bignum-arith-show-show`: {"cell": "bignum-arith-show:show", "jvm_warm_ms": 0.09856481111111112, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.018222222222222223, "warm_ratio": 6.012821599732034}
- `perf-suite-outlier-mvar-pingpong-default`: {"cell": "mvar-pingpong:default", "jvm_warm_ms": 3.5352219499999995, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.7595555555555555, "warm_ratio": 4.859742938887651}
- `perf-suite-outlier-word-bitops-wrapper`: {"cell": "word-bitops:wrapper", "jvm_warm_ms": 134.02543125555556, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 30.32923333333333, "warm_ratio": 4.4182690597730225}
- `perf-suite-outlier-integer-divmod-default`: {"cell": "integer-divmod:default", "jvm_warm_ms": 4.130964344444444, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 1.2964555555555555, "warm_ratio": 3.178695838495153}
- `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize`: {"cell": "ffi-downcall-upcall:foreignptr-finalize", "jvm_warm_ms": 0.14092270555555556, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.050105555555555556, "warm_ratio": 3.060295688246147}
- `perf-suite-outlier-exception-catch-unwind-cancel-o0`: {"cell": "exception-catch-unwind:cancel-O0", "jvm_warm_ms": 3.6122201333333335, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 1.2054111111111112, "warm_ratio": 3.0435498584417844}
- `perf-suite-outlier-thread-ring-default`: {"cell": "thread-ring:default", "jvm_warm_ms": 8.294092838888888, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 2.7507777777777775, "warm_ratio": 3.0270270651614664}
- `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "jvm_warm_ms": 0.11751250555555556, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.04892777777777778, "warm_ratio": 2.5681883990215115}
- `perf-suite-outlier-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "jvm_warm_ms": 2.741516461111111, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 1.1191222222222224, "warm_ratio": 2.531005045052503}
- `perf-suite-outlier-primes-default`: {"cell": "primes:default", "jvm_warm_ms": 1.2151594722222223, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 0.5175555555555555, "warm_ratio": 2.461031556497539}
- `perf-suite-outlier-bytestring-builder-binary-default`: {"cell": "bytestring-builder-binary:default", "jvm_warm_ms": 16.067784, "latest_snapshot": "2026-12-02-post-527db397b-w94z", "native_warm_ms": 7.863477777777777, "warm_ratio": 2.0377346868412642}
