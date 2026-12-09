# Remediation Backlog (P3 Idle-Slot Filler Queue)

Deterministic closed-loop queue mined from real testsuite and
performance data. `P2` rows are regression alerts; `P3` rows are
idle-slot fillers for Tier 2 dispatcher consumption via
`--next-filler N`.

## Provenance

- testsuite store: `docs/reports/testsuite-pixel-normal.json`
- stock baseline: `runtests:stock-ghc-9.14.1:normal`
- facets: graal-jar/O2, graal-jar/normal, graal-jar/opt, stock-stable-ghc/ghci, stock-stable-ghc/ghci-opt, stock-stable-ghc/normal, stock-stable-ghc/optasm, stock-stable-ghc/threaded1, stock-stable-ghc/threaded2, temurin-jar/O2, temurin-jar/normal, temurin-jar/opt
- perf history: `docs/reports/perf-history.json`
- prev wave: `2026-12-02-post-527db397b-w94z`
- latest wave: `2026-12-06-post-9ed229a39-s65`

## Summary

- total items: 54
- P2 regression alerts: 7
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
| `graal-jar/normal` | `runtests:graal-jar:normal:884c2d332` -> `runtests:graal-jar:normal:5d4954f05` | 823 | 0 | +823 | 0 | 0 |
| `graal-jar/opt` | `runtests:graal-jar:opt:172ec458d` -> `runtests:graal-jar:opt:884c2d332` | 5377 | 0 | +5377 | 0 | 0 |
| `stock-stable-ghc/ghci` | `runtests:stock-stable-ghc:ghci:5dcc81258` -> `runtests:stock-stable-ghc:ghci:f15f85748` | 49 | 0 | +49 | 0 | 0 |
| `stock-stable-ghc/ghci-opt` | `runtests:stock-stable-ghc:ghci-opt:5dcc81258` -> `runtests:stock-stable-ghc:ghci-opt:f15f85748` | 54 | 0 | +54 | 0 | 0 |
| `stock-stable-ghc/normal` | `runtests:stock-stable-ghc:normal:4a4557d83` -> `runtests:stock-stable-ghc:normal:9dfeef2bf` | 15 | 0 | +15 | 0 | 0 |
| `stock-stable-ghc/optasm` | `runtests:stock-stable-ghc:optasm:12a5cc2a6` -> `runtests:stock-stable-ghc:optasm:f15f85748` | 84 | 0 | +84 | 0 | 0 |
| `stock-stable-ghc/threaded1` | `runtests:stock-stable-ghc:threaded1:5a41bfe24` -> `runtests:stock-stable-ghc:threaded1:f15f85748` | 56 | 0 | +56 | 0 | 0 |
| `stock-stable-ghc/threaded2` | `runtests:stock-stable-ghc:threaded2:501036873` -> `runtests:stock-stable-ghc:threaded2:f15f85748` | 53 | 0 | +53 | 0 | 0 |
| `temurin-jar/normal` | `runtests:temurin-jar:normal:0bb194330` -> `runtests:temurin-jar:normal:477d92864` | 196 | 1 | +195 | 0 | 0 |
| `temurin-jar/opt` | `runtests:temurin-jar:opt:6a30cb2fc` -> `runtests:temurin-jar:opt:0b032d521` | 5285 | 0 | +5285 | 0 | 0 |

- `graal-jar/normal` top improved suites: typecheck (132), codeGen (116), libraries (94), concurrent (54), deSugar (53); top regressed suites: (none).

- `graal-jar/opt` top improved suites: typecheck (1511), indexed-types (393), parser (373), rename (367), polykinds (224); top regressed suites: (none).

- `stock-stable-ghc/ghci` top improved suites: rts (17), hsc2hs (9), ffi (7), typecheck (3), driver (2); top regressed suites: (none).

- `stock-stable-ghc/ghci-opt` top improved suites: rts (16), hsc2hs (9), ffi (7), ghc-e (4), typecheck (3); top regressed suites: (none).

- `stock-stable-ghc/normal` top improved suites: plugins (4), driver (2), ghc-e (2), simplCore (2), th (2); top regressed suites: (none).

- `stock-stable-ghc/optasm` top improved suites: driver (28), ffi (14), cabal (11), rts (7), typecheck (5); top regressed suites: (none).

- `stock-stable-ghc/threaded1` top improved suites: rts (20), hsc2hs (9), ffi (8), driver (4), typecheck (3); top regressed suites: (none).

- `stock-stable-ghc/threaded2` top improved suites: rts (17), hsc2hs (9), ffi (8), driver (4), typecheck (3); top regressed suites: (none).

- `temurin-jar/normal` top improved suites: rename (44), typecheck (25), simplCore (22), module (21), overloadedrecflds (14); top regressed suites: splice-imports (1).

- `temurin-jar/opt` top improved suites: typecheck (1509), indexed-types (393), parser (370), rename (367), polykinds (224); top regressed suites: (none).

## Queue (ranked)

| rank | id | priority | source | kind | impact | est_min | title |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | `perf-suite-regression-atomic-primops-cas-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: atomic-primops-cas:default (+47.9% vs prev wave) |
| 2 | `perf-suite-regression-primes-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: primes:default (+77.6% vs prev wave) |
| 3 | `perf-suite-regression-tail-sum-integer-tail` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: tail-sum:integer-tail (+37.7% vs prev wave) |
| 4 | `perf-suite-regression-word-bitops-direct` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: word-bitops:direct (+15.0% vs prev wave) |
| 5 | `ts-regression-temurin-jar-normal-splice-imports-si34` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: splice-imports:SI34 [temurin-jar/normal] |
| 6 | `perf-suite-regression-rb-tree-map-default` | P2 | perf_suite | regression | 89.36 | 35 | Perf wave regression: rb-tree-map:default (+9.4% vs prev wave) |
| 7 | `perf-suite-regression-bignum-arith-show-arith` | P2 | perf_suite | regression | 89.11 | 35 | Perf wave regression: bignum-arith-show:arith (+9.1% vs prev wave) |
| 8 | `ts-cluster-normal-backpack-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack FAIL (135 tests, temurin-jar/normal) |
| 9 | `ts-cluster-normal-codegen-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL (71 tests, temurin-jar/normal) |
| 10 | `ts-cluster-normal-driver-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: driver FAIL (61 tests, temurin-jar/normal) |
| 11 | `ts-cluster-normal-ffi-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: ffi FAIL (49 tests, temurin-jar/normal) |
| 12 | `ts-cluster-normal-rts-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rts FAIL (68 tests, temurin-jar/normal) |
| 13 | `ts-cluster-normal-safehaskell-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: safeHaskell FAIL (35 tests, temurin-jar/normal) |
| 14 | `ts-cluster-normal-th-unexpected-pass` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th UNEXPECTED_PASS (374 tests, temurin-jar/normal) |
| 15 | `ts-cluster-o2-backpack-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack FAIL (135 tests, temurin-jar/O2) |
| 16 | `ts-cluster-o2-codegen-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL (67 tests, temurin-jar/O2) |
| 17 | `ts-cluster-o2-driver-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: driver FAIL (66 tests, temurin-jar/O2) |
| 18 | `ts-cluster-o2-ffi-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: ffi FAIL (48 tests, temurin-jar/O2) |
| 19 | `ts-cluster-o2-rename-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rename FAIL (58 tests, temurin-jar/O2) |
| 20 | `ts-cluster-o2-rts-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rts FAIL (35 tests, temurin-jar/O2) |
| 21 | `ts-cluster-o2-safehaskell-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: safeHaskell FAIL (41 tests, temurin-jar/O2) |
| 22 | `ts-cluster-o2-simplcore-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: simplCore FAIL (41 tests, temurin-jar/O2) |
| 23 | `ts-cluster-o2-th-unexpected-pass` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th UNEXPECTED_PASS (360 tests, temurin-jar/O2) |
| 24 | `ts-cluster-o2-typecheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL (60 tests, temurin-jar/O2) |
| 25 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 79.37 | 35 | NoFib outlier: simple (58.75x) |
| 26 | `ts-cluster-normal-typecheck-fail` | P3 | testsuite | cluster | 78.0 | 30 | Gap cluster: typecheck FAIL (28 tests, temurin-jar/normal) |
| 27 | `ts-cluster-o2-warnings-fail` | P3 | testsuite | cluster | 78.0 | 30 | Gap cluster: warnings FAIL (28 tests, temurin-jar/O2) |
| 28 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 76.72 | 35 | NoFib outlier: fluid (53.45x) |
| 29 | `ts-cluster-o2-overloadedrecflds-fail` | P3 | testsuite | cluster | 75.0 | 30 | Gap cluster: overloadedrecflds FAIL (25 tests, temurin-jar/O2) |
| 30 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 74.52 | 35 | NoFib outlier: anna (49.03x) |
| 31 | `perf-nofib-outlier-sphere` | P3 | perf_nofib | outlier | 70.43 | 35 | NoFib outlier: sphere (40.85x) |
| 32 | `perf-nofib-outlier-rewrite` | P3 | perf_nofib | outlier | 70.1 | 35 | NoFib outlier: rewrite (40.19x) |
| 33 | `perf-nofib-outlier-mate` | P3 | perf_nofib | outlier | 69.86 | 35 | NoFib outlier: mate (39.72x) |
| 34 | `perf-nofib-outlier-scs` | P3 | perf_nofib | outlier | 68.88 | 35 | NoFib outlier: scs (37.77x) |
| 35 | `perf-nofib-outlier-cacheprof` | P3 | perf_nofib | outlier | 68.37 | 35 | NoFib outlier: cacheprof (36.74x) |
| 36 | `perf-nofib-outlier-parser` | P3 | perf_nofib | outlier | 68.25 | 35 | NoFib outlier: parser (36.49x) |
| 37 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 68.14 | 35 | NoFib outlier: paraffins (36.27x) |
| 38 | `perf-nofib-outlier-prolog` | P3 | perf_nofib | outlier | 68.09 | 35 | NoFib outlier: prolog (36.17x) |
| 39 | `perf-nofib-outlier-exact-reals` | P3 | perf_nofib | outlier | 68.02 | 35 | NoFib outlier: exact-reals (36.04x) |
| 40 | `perf-nofib-outlier-puzzle` | P3 | perf_nofib | outlier | 67.87 | 35 | NoFib outlier: puzzle (35.74x) |
| 41 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 67.75 | 35 | NoFib outlier: hidden (35.49x) |
| 42 | `perf-nofib-outlier-hpg` | P3 | perf_nofib | outlier | 67.75 | 35 | NoFib outlier: hpg (35.50x) |
| 43 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 59.92 | 35 | Slow warm cell: bignum-arith-show:arith (9.92x) |
| 44 | `perf-suite-outlier-bernoulli-default` | P3 | perf_suite | outlier | 57.18 | 35 | Slow warm cell: bernoulli:default (7.18x) |
| 45 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 57.18 | 35 | Slow warm cell: stm-contended-bank:default (7.18x) |
| 46 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 54.59 | 35 | Slow warm cell: mvar-pingpong:default (4.59x) |
| 47 | `perf-suite-outlier-bignum-arith-show-show` | P3 | perf_suite | outlier | 54.57 | 35 | Slow warm cell: bignum-arith-show:show (4.57x) |
| 48 | `perf-suite-outlier-primes-default` | P3 | perf_suite | outlier | 54.37 | 35 | Slow warm cell: primes:default (4.37x) |
| 49 | `perf-suite-outlier-word-bitops-wrapper` | P3 | perf_suite | outlier | 54.37 | 35 | Slow warm cell: word-bitops:wrapper (4.37x) |
| 50 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 53.74 | 35 | Slow warm cell: atomic-primops-cas:default (3.74x) |
| 51 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 53.23 | 35 | Slow warm cell: integer-divmod:default (3.23x) |
| 52 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.07 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.07x) |
| 53 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 52.91 | 35 | Slow warm cell: thread-ring:default (2.91x) |
| 54 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.47 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.47x) |

## Evidence notes

- `perf-suite-regression-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 3.7440436079940986, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 2.531005045052503, "regression_pct": 47.93}
- `perf-suite-regression-primes-default`: {"cell": "primes:default", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 4.371768604857361, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 2.461031556497539, "regression_pct": 77.64}
- `perf-suite-regression-tail-sum-integer-tail`: {"cell": "tail-sum:integer-tail", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 0.1256529552860761, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 0.09124007622183641, "regression_pct": 37.72}
- `perf-suite-regression-word-bitops-direct`: {"cell": "word-bitops:direct", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 0.14759682615438321, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 0.1283159235810329, "regression_pct": 15.03}
- `ts-regression-temurin-jar-normal-splice-imports-si34`: {"detail_note": "unexpected failure: stderr mismatch: stderr: ========== --- /tmp/nix-shell.QEJSle/jvm-ghc-runtests-top-nb47l_6p/testsuite/tests/splice-imports/SI34.run/SI34.stderr.normalised 2026-12-08 16:35:44.760355299 -0800 +++ /tmp/nix-shell.QEJSle/jvm-ghc-runtests-top-nb47l_6p/testsuite/tests/splice-imports/SI34.run/SI34.comp.stderr.normalised 2026-12-08 16:35:44.760416176 -0800 @@ -1,3 +0,0 @@ -[1 of 3] Compiling SI34M1 ( SI34M1.hs, nothing ) -[2 of 3] Compiling SI34M2 ( SI34M2.hs, nothing ) -[3 of 3] Com", "facet": "temurin-jar/normal", "latest_commit": "477d92864", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "latest_status": "FAIL", "prev_commit": "0bb194330", "prev_run_id": "runtests:temurin-jar:normal:0bb194330", "prev_status": "PASS", "test": "splice-imports:SI34"}
- `perf-suite-regression-rb-tree-map-default`: {"cell": "rb-tree-map:default", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 1.9831948659059573, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 1.8134292282819697, "regression_pct": 9.36}
- `perf-suite-regression-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "latest_warm_ratio": 9.921174284837821, "prev_snapshot": "2026-12-02-post-527db397b-w94z", "prev_warm_ratio": 9.093163073771333, "regression_pct": 9.11}
- `ts-cluster-normal-backpack-fail`: {"affected_count": 135, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-fail-normal", "testsuite_subdir": "backpack"}
- `ts-cluster-normal-codegen-fail`: {"affected_count": 71, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["codeGen/should_compile:T10518", "codeGen/should_compile:T10667", "codeGen/should_compile:T14373", "codeGen/should_compile:T14373a", "codeGen/should_compile:T14373b"], "suggested_slice_id": "rem-ts-codegen-fail", "testsuite_subdir": "codeGen"}
- `ts-cluster-normal-driver-fail`: {"affected_count": 61, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["driver/T12062:T12062", "driver/T20030/test1:T20030_test1", "driver/T20030/test2:T20030_test2", "driver/T20030/test3:T20030_test3", "driver/T20030/test4:T20030_test4"], "suggested_slice_id": "rem-ts-driver-fail-normal", "testsuite_subdir": "driver"}
- `ts-cluster-normal-ffi-fail`: {"affected_count": 49, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["ffi/should_compile:T11983", "ffi/should_fail:UnsafeReenter", "ffi/should_run:PrimFFIInt16", "ffi/should_run:PrimFFIInt32", "ffi/should_run:PrimFFIInt8"], "suggested_slice_id": "rem-ts-ffi-fail", "testsuite_subdir": "ffi"}
- `ts-cluster-normal-rts-fail`: {"affected_count": 68, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["rts/T25198:T25198", "rts/continuations:T23513", "rts/continuations:cont_missing_prompt_err", "rts/continuations:cont_stack_overflow", "rts/flags/T17720:T17720a"], "suggested_slice_id": "rem-ts-rts-fail", "testsuite_subdir": "rts"}
- `ts-cluster-normal-safehaskell-fail`: {"affected_count": 35, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["safeHaskell/check/pkg01:ImpSafe01", "safeHaskell/check/pkg01:ImpSafe02", "safeHaskell/check/pkg01:ImpSafe03", "safeHaskell/check/pkg01:ImpSafe04", "safeHaskell/check:Check01"], "suggested_slice_id": "rem-ts-safehaskell-fail-normal", "testsuite_subdir": "safeHaskell"}
- `ts-cluster-normal-th-unexpected-pass`: {"affected_count": 374, "facet": "temurin-jar/normal", "failure_status": "UNEXPECTED_PASS", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["th/overloaded:TH_overloaded_constraints", "th/overloaded:TH_overloaded_constraints_fail", "th/overloaded:TH_overloaded_no_instance", "th/should_compile/T13949:T13949", "th/should_compile/T24081:T24081"], "suggested_slice_id": "rem-ts-th-unexpected-pass", "testsuite_subdir": "th"}
- `ts-cluster-o2-backpack-fail`: {"affected_count": 135, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-fail", "testsuite_subdir": "backpack"}
- `ts-cluster-o2-codegen-fail`: {"affected_count": 67, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["codeGen/should_compile:T10518", "codeGen/should_compile:T10667", "codeGen/should_compile:T14373", "codeGen/should_compile:T14373a", "codeGen/should_compile:T14373b"], "suggested_slice_id": "rem-ts-codegen-fail-o2", "testsuite_subdir": "codeGen"}
- `ts-cluster-o2-driver-fail`: {"affected_count": 66, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["driver/T12062:T12062", "driver/T20030/test1:T20030_test1", "driver/T20030/test2:T20030_test2", "driver/T20030/test3:T20030_test3", "driver/T20030/test4:T20030_test4"], "suggested_slice_id": "rem-ts-driver-fail", "testsuite_subdir": "driver"}
- `ts-cluster-o2-ffi-fail`: {"affected_count": 48, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["ffi/should_compile:T11983", "ffi/should_fail:UnsafeReenter", "ffi/should_run:PrimFFIInt16", "ffi/should_run:PrimFFIInt32", "ffi/should_run:PrimFFIInt8"], "suggested_slice_id": "rem-ts-ffi-fail-o2", "testsuite_subdir": "ffi"}
- `ts-cluster-o2-rename-fail`: {"affected_count": 58, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["rename/prog001:rename.prog001", "rename/prog004:rename.prog004", "rename/prog005:rename.prog005", "rename/should_compile:ExportWarnings1", "rename/should_compile:ExportWarnings2"], "suggested_slice_id": "rem-ts-rename-fail", "testsuite_subdir": "rename"}
- `ts-cluster-o2-rts-fail`: {"affected_count": 35, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["rts/T25198:T25198", "rts/continuations:cont_missing_prompt_err", "rts/flags:T20006", "rts/ipe/T24005:t24005", "rts/ipe:ipeMap"], "suggested_slice_id": "rem-ts-rts-fail-o2", "testsuite_subdir": "rts"}
- `ts-cluster-o2-safehaskell-fail`: {"affected_count": 41, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["safeHaskell/check/pkg01:ImpSafe01", "safeHaskell/check/pkg01:ImpSafe02", "safeHaskell/check/pkg01:ImpSafe03", "safeHaskell/check/pkg01:ImpSafe04", "safeHaskell/check:Check01"], "suggested_slice_id": "rem-ts-safehaskell-fail", "testsuite_subdir": "safeHaskell"}
- `ts-cluster-o2-simplcore-fail`: {"affected_count": 41, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["simplCore/T9646:T9646", "simplCore/prog001:simplCore.prog001", "simplCore/prog002:simplCore.prog002", "simplCore/should_compile:T12076", "simplCore/should_compile:T15186"], "suggested_slice_id": "rem-ts-simplcore-fail", "testsuite_subdir": "simplCore"}
- `ts-cluster-o2-th-unexpected-pass`: {"affected_count": 360, "facet": "temurin-jar/O2", "failure_status": "UNEXPECTED_PASS", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["th/overloaded:TH_overloaded_constraints", "th/overloaded:TH_overloaded_constraints_fail", "th/overloaded:TH_overloaded_no_instance", "th:ClosedFam1TH", "th:ClosedFam2TH"], "suggested_slice_id": "rem-ts-th-unexpected-pass-o2", "testsuite_subdir": "th"}
- `ts-cluster-o2-typecheck-fail`: {"affected_count": 60, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["typecheck/T12441:T12441", "typecheck/T16127:T16127", "typecheck/T20524:T20524", "typecheck/no_skolem_info:T20232", "typecheck/prog001:typecheck.prog001"], "suggested_slice_id": "rem-ts-typecheck-fail", "testsuite_subdir": "typecheck"}
- `perf-nofib-outlier-simple`: {"benchmark": "simple", "category": "spectral", "jvm_ms": 4645.354, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 79.076, "ratio": 58.745434771612125}
- `ts-cluster-normal-typecheck-fail`: {"affected_count": 28, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:477d92864", "sample_tests": ["typecheck/T12441:T12441", "typecheck/T16127:T16127", "typecheck/no_skolem_info:T20232", "typecheck/should_compile:InstanceWarnings", "typecheck/should_compile:T13943"], "suggested_slice_id": "rem-ts-typecheck-fail-normal", "testsuite_subdir": "typecheck"}
- `ts-cluster-o2-warnings-fail`: {"affected_count": 28, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["warnings/should_compile/T10637:T10637", "warnings/should_compile/T10890:T10890", "warnings/should_compile/T10890:T10890_1", "warnings/should_compile/T10890:T10890_2", "warnings/should_compile/T13727:T13727a"], "suggested_slice_id": "rem-ts-warnings-fail", "testsuite_subdir": "warnings"}
- `perf-nofib-outlier-fluid`: {"benchmark": "fluid", "category": "real", "jvm_ms": 3417.554, "latest_snapshot": "2026-12-06-post-9ed229a39-s65", "native_ms": 63.941, "ratio": 53.44855413584398}
- `ts-cluster-o2-overloadedrecflds-fail`: {"affected_count": 25, "facet": "temurin-jar/O2", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:O2:5d4954f05", "sample_tests": ["overloadedrecflds/should_compile:NFSImport", "overloadedrecflds/should_compile:NoDRFModuleExport", "overloadedrecflds/should_compile:T11173", "overloadedrecflds/should_compile:T13352", "overloadedrecflds/should_compile:T16597"], "suggested_slice_id": "rem-ts-overloadedrecflds-fail", "testsuite_subdir": "overloadedrecflds"}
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
