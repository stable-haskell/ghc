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
- prev wave: `2026-12-02-post-527db397b-w94z`
- latest wave: `2026-12-06-post-9ed229a39-s65`

## Summary

- total items: 55
- P2 regression alerts: 8
- P3 idle-slot fillers: 47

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
| 1 | `perf-suite-regression-atomic-primops-cas-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: atomic-primops-cas:default (+47.9% vs prev wave) |
| 2 | `perf-suite-regression-primes-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: primes:default (+77.6% vs prev wave) |
| 3 | `perf-suite-regression-tail-sum-integer-tail` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: tail-sum:integer-tail (+37.7% vs prev wave) |
| 4 | `perf-suite-regression-word-bitops-direct` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: word-bitops:direct (+15.0% vs prev wave) |
| 5 | `ts-regression-temurin-jar-opt-codegen-should-run-cgrun056` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: codeGen/should_run:cgrun056 [temurin-jar/opt] |
| 6 | `ts-regression-temurin-jar-opt-lib-integer-gcdinteger` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: lib/integer:gcdInteger [temurin-jar/opt] |
| 7 | `perf-suite-regression-rb-tree-map-default` | P2 | perf_suite | regression | 89.36 | 35 | Perf wave regression: rb-tree-map:default (+9.4% vs prev wave) |
| 8 | `perf-suite-regression-bignum-arith-show-arith` | P2 | perf_suite | regression | 89.11 | 35 | Perf wave regression: bignum-arith-show:arith (+9.1% vs prev wave) |
| 9 | `ts-cluster-normal-backpack-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack FAIL (135 tests, temurin-jar/normal) |
| 10 | `ts-cluster-normal-codegen-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL (173 tests, temurin-jar/normal) |
| 11 | `ts-cluster-normal-deriving-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deriving FAIL (155 tests, temurin-jar/normal) |
| 12 | `ts-cluster-normal-desugar-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deSugar FAIL (93 tests, temurin-jar/normal) |
| 13 | `ts-cluster-normal-driver-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: driver FAIL (86 tests, temurin-jar/normal) |
| 14 | `ts-cluster-normal-ffi-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: ffi FAIL (91 tests, temurin-jar/normal) |
| 15 | `ts-cluster-normal-indexed-types-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: indexed-types FAIL (189 tests, temurin-jar/normal) |
| 16 | `ts-cluster-normal-module-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: module FAIL (142 tests, temurin-jar/normal) |
| 17 | `ts-cluster-normal-overloadedrecflds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: overloadedrecflds FAIL (81 tests, temurin-jar/normal) |
| 18 | `ts-cluster-normal-parser-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: parser FAIL (292 tests, temurin-jar/normal) |
| 19 | `ts-cluster-normal-partial-sigs-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: partial-sigs FAIL (151 tests, temurin-jar/normal) |
| 20 | `ts-cluster-normal-polykinds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: polykinds FAIL (108 tests, temurin-jar/normal) |
| 21 | `ts-cluster-normal-rename-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rename FAIL (340 tests, temurin-jar/normal) |
| 22 | `ts-cluster-normal-rep-poly-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rep-poly FAIL (88 tests, temurin-jar/normal) |
| 23 | `ts-cluster-normal-rts-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rts FAIL (82 tests, temurin-jar/normal) |
| 24 | `ts-cluster-normal-safehaskell-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: safeHaskell FAIL (104 tests, temurin-jar/normal) |
| 25 | `ts-cluster-normal-simplcore-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: simplCore FAIL (126 tests, temurin-jar/normal) |
| 26 | `ts-cluster-normal-th-unexpected-pass` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th UNEXPECTED_PASS (119 tests, temurin-jar/normal) |
| 27 | `ts-cluster-normal-typecheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL (966 tests, temurin-jar/normal) |
| 28 | `ts-cluster-normal-warnings-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: warnings FAIL (82 tests, temurin-jar/normal) |
| 29 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 79.37 | 35 | NoFib outlier: simple (58.75x) |
| 30 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 76.72 | 35 | NoFib outlier: fluid (53.45x) |
| 31 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 74.52 | 35 | NoFib outlier: anna (49.03x) |
| 32 | `perf-nofib-outlier-sphere` | P3 | perf_nofib | outlier | 70.43 | 35 | NoFib outlier: sphere (40.85x) |
| 33 | `perf-nofib-outlier-rewrite` | P3 | perf_nofib | outlier | 70.1 | 35 | NoFib outlier: rewrite (40.19x) |
| 34 | `perf-nofib-outlier-mate` | P3 | perf_nofib | outlier | 69.86 | 35 | NoFib outlier: mate (39.72x) |
| 35 | `perf-nofib-outlier-scs` | P3 | perf_nofib | outlier | 68.88 | 35 | NoFib outlier: scs (37.77x) |
| 36 | `perf-nofib-outlier-cacheprof` | P3 | perf_nofib | outlier | 68.37 | 35 | NoFib outlier: cacheprof (36.74x) |
| 37 | `perf-nofib-outlier-parser` | P3 | perf_nofib | outlier | 68.25 | 35 | NoFib outlier: parser (36.49x) |
| 38 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 68.14 | 35 | NoFib outlier: paraffins (36.27x) |
| 39 | `perf-nofib-outlier-prolog` | P3 | perf_nofib | outlier | 68.09 | 35 | NoFib outlier: prolog (36.17x) |
| 40 | `perf-nofib-outlier-exact-reals` | P3 | perf_nofib | outlier | 68.02 | 35 | NoFib outlier: exact-reals (36.04x) |
| 41 | `perf-nofib-outlier-puzzle` | P3 | perf_nofib | outlier | 67.87 | 35 | NoFib outlier: puzzle (35.74x) |
| 42 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 67.75 | 35 | NoFib outlier: hidden (35.49x) |
| 43 | `perf-nofib-outlier-hpg` | P3 | perf_nofib | outlier | 67.75 | 35 | NoFib outlier: hpg (35.50x) |
| 44 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 59.92 | 35 | Slow warm cell: bignum-arith-show:arith (9.92x) |
| 45 | `perf-suite-outlier-bernoulli-default` | P3 | perf_suite | outlier | 57.18 | 35 | Slow warm cell: bernoulli:default (7.18x) |
| 46 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 57.18 | 35 | Slow warm cell: stm-contended-bank:default (7.18x) |
| 47 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 54.59 | 35 | Slow warm cell: mvar-pingpong:default (4.59x) |
| 48 | `perf-suite-outlier-bignum-arith-show-show` | P3 | perf_suite | outlier | 54.57 | 35 | Slow warm cell: bignum-arith-show:show (4.57x) |
| 49 | `perf-suite-outlier-primes-default` | P3 | perf_suite | outlier | 54.37 | 35 | Slow warm cell: primes:default (4.37x) |
| 50 | `perf-suite-outlier-word-bitops-wrapper` | P3 | perf_suite | outlier | 54.37 | 35 | Slow warm cell: word-bitops:wrapper (4.37x) |
| 51 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 53.74 | 35 | Slow warm cell: atomic-primops-cas:default (3.74x) |
| 52 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 53.23 | 35 | Slow warm cell: integer-divmod:default (3.23x) |
| 53 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.07 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.07x) |
| 54 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 52.91 | 35 | Slow warm cell: thread-ring:default (2.91x) |
| 55 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.47 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.47x) |

## Evidence notes

- `perf-suite-regression-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 3.7440436079940986, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 2.531005045052503, "regression_pct": 47.93}
- `perf-suite-regression-primes-default`: {"cell": "primes:default", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 4.371768604857361, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 2.461031556497539, "regression_pct": 77.64}
- `perf-suite-regression-tail-sum-integer-tail`: {"cell": "tail-sum:integer-tail", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 0.1256529552860761, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 0.09124007622183641, "regression_pct": 37.72}
- `perf-suite-regression-word-bitops-direct`: {"cell": "word-bitops:direct", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 0.14759682615438321, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 0.1283159235810329, "regression_pct": 15.03}
- `ts-regression-temurin-jar-opt-codegen-should-run-cgrun056`: {"detail_note": "unexpected failure: exit code non-0: stderr: ========== Compiling cgrun056.hs Linking cgrun056 source-to-jar refused: envelope failed: ProcExit 1 --- stderr --- ghcjvm.compiler.finished.ModuleEnvelopeMain: finished-method refused: envelope[0] refused: finished-method refused: collection method bindings are not distinct full identities supervisor: tool-terminal si_code si_status 1 1 --- stdout ---", "facet": "temurin-jar/opt", "latest_commit": "8aec8382272ae6b34ede90a3e3aa3dccad394b1f", "latest_run_id": "runtests:temurin-jar:opt:8aec8382272a", "latest_status": "FAIL", "prev_commit": "64daecef3", "prev_run_id": "runtests:temurin-jar:opt:64daecef3", "prev_status": "PASS", "test": "codeGen/should_run:cgrun056"}
- `ts-regression-temurin-jar-opt-lib-integer-gcdinteger`: {"detail_note": "unexpected failure: exit code non-0: stderr: ========== Compiling gcdInteger.hs Linking gcdInteger source-to-jar refused: assembly failed: ProcExit 1 --- stderr --- ghcjvm-assemble: generated class validation failed: hs/main/Main: hs/main/Main: references java/lang/Throwable, outside its module, the runtime allowlist and the java.lang allowlist supervisor: tool-terminal si_code si_status 1 1 --- stdout ---", "facet": "temurin-jar/opt", "latest_commit": "8aec8382272ae6b34ede90a3e3aa3dccad394b1f", "latest_run_id": "runtests:temurin-jar:opt:8aec8382272a", "latest_status": "FAIL", "prev_commit": "64daecef3", "prev_run_id": "runtests:temurin-jar:opt:64daecef3", "prev_status": "PASS", "test": "lib/integer:gcdInteger"}
- `perf-suite-regression-rb-tree-map-default`: {"cell": "rb-tree-map:default", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 1.9831948659059573, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 1.8134292282819697, "regression_pct": 9.36}
- `perf-suite-regression-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 9.921174284837821, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 9.093163073771333, "regression_pct": 9.11}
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
- `perf-nofib-outlier-simple`: {"benchmark": "simple", "category": "spectral", "jvm_ms": 4645.354, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 79.076, "ratio": 58.745434771612125}
- `perf-nofib-outlier-fluid`: {"benchmark": "fluid", "category": "real", "jvm_ms": 3417.554, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 63.941, "ratio": 53.44855413584398}
- `perf-nofib-outlier-anna`: {"benchmark": "anna", "category": "real", "jvm_ms": 4618.093, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 94.184, "ratio": 49.03267009258473}
- `perf-nofib-outlier-sphere`: {"benchmark": "sphere", "category": "spectral", "jvm_ms": 3715.114, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 90.936, "ratio": 40.85416116829418}
- `perf-nofib-outlier-rewrite`: {"benchmark": "rewrite", "category": "spectral", "jvm_ms": 2442.043, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 60.761, "ratio": 40.19096130741759}
- `perf-nofib-outlier-mate`: {"benchmark": "mate", "category": "spectral", "jvm_ms": 1931.282, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 48.622, "ratio": 39.72033235983711}
- `perf-nofib-outlier-scs`: {"benchmark": "scs", "category": "real", "jvm_ms": 2971.371, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 78.674, "ratio": 37.7681444950047}
- `perf-nofib-outlier-cacheprof`: {"benchmark": "cacheprof", "category": "real", "jvm_ms": 2895.871, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 78.816, "ratio": 36.742171640276084}
- `perf-nofib-outlier-parser`: {"benchmark": "parser", "category": "real", "jvm_ms": 2331.147, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 63.879, "ratio": 36.493166768421545}
- `perf-nofib-outlier-paraffins`: {"benchmark": "paraffins", "category": "imaginary", "jvm_ms": 2214.969, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 61.064, "ratio": 36.27291038909996}
- `perf-nofib-outlier-prolog`: {"benchmark": "prolog", "category": "real", "jvm_ms": 2307.671, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 63.798, "ratio": 36.171525753158406}
- `perf-nofib-outlier-exact-reals`: {"benchmark": "exact-reals", "category": "spectral", "jvm_ms": 2192.507, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 60.827, "ratio": 36.044963585249974}
- `perf-nofib-outlier-puzzle`: {"benchmark": "puzzle", "category": "spectral", "jvm_ms": 4330.614, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 121.185, "ratio": 35.735561331848}
- `perf-nofib-outlier-hidden`: {"benchmark": "hidden", "category": "real", "jvm_ms": 3205.42, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 90.318, "ratio": 35.490378440620916}
- `perf-nofib-outlier-hpg`: {"benchmark": "hpg", "category": "real", "jvm_ms": 2797.544, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 78.798, "ratio": 35.5027284956471}
- `perf-suite-outlier-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "jvm_warm_ms": 0.12057333888888888, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.007905555555555556, "warm_ratio": 9.921174284837821}
- `perf-suite-outlier-bernoulli-default`: {"cell": "bernoulli:default", "jvm_warm_ms": 40.96417865555556, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 5.701161111111111, "warm_ratio": 7.1814188121526925}
- `perf-suite-outlier-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "jvm_warm_ms": 3.0720041666666664, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.45192777777777776, "warm_ratio": 7.180854549001468}
- `perf-suite-outlier-mvar-pingpong-default`: {"cell": "mvar-pingpong:default", "jvm_warm_ms": 3.3405068944444447, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.7592611111111112, "warm_ratio": 4.593904449862338}
- `perf-suite-outlier-bignum-arith-show-show`: {"cell": "bignum-arith-show:show", "jvm_warm_ms": 0.07288800555555557, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.01757777777777778, "warm_ratio": 4.570718483934092}
- `perf-suite-outlier-primes-default`: {"cell": "primes:default", "jvm_warm_ms": 2.1584196777777778, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.5215833333333333, "warm_ratio": 4.371768604857361}
- `perf-suite-outlier-word-bitops-wrapper`: {"cell": "word-bitops:wrapper", "jvm_warm_ms": 132.44949095, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 30.302194444444446, "warm_ratio": 4.370662159242349}
- `perf-suite-outlier-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "jvm_warm_ms": 2.807073455555556, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.7902555555555555, "warm_ratio": 3.7440436079940986}
- `perf-suite-outlier-integer-divmod-default`: {"cell": "integer-divmod:default", "jvm_warm_ms": 4.320575016666667, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 1.3606833333333332, "warm_ratio": 3.2258036928209592}
- `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize`: {"cell": "ffi-downcall-upcall:foreignptr-finalize", "jvm_warm_ms": 0.14009861666666668, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.04883333333333333, "warm_ratio": 3.0694855052389984}
- `perf-suite-outlier-thread-ring-default`: {"cell": "thread-ring:default", "jvm_warm_ms": 7.902639161111112, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 2.7250777777777775, "warm_ratio": 2.912062689571288}
- `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "jvm_warm_ms": 0.11232957777777779, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_warm_ms": 0.04872777777777778, "warm_ratio": 2.466379061216662}
