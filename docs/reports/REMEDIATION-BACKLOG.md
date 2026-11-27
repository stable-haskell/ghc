# Remediation Backlog (P3 Idle-Slot Filler Queue)

Deterministic closed-loop queue mined from real testsuite and
performance data. `P2` rows are regression alerts; `P3` rows are
idle-slot fillers for Tier 2 dispatcher consumption via
`--next-filler N`.

## Provenance

- testsuite store: `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/wt-cas-s4/docs/reports/testsuite-pixel-normal.json`
- stock baseline: `runtests:stock-ghc-9.14.1:normal`
- facets: jvm-graal/normal, jvm-temurin/O2, jvm-temurin/normal, jvm-temurin/optasm
- perf history: `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/wt-cas-s4/docs/reports/perf-history.json`
- prev wave: `2026-11-24-post-wave39-darwin4`
- latest wave: `2026-11-25-post-wave40-darwin4`

## Summary

- total items: 89
- P2 regression alerts: 37
- P3 idle-slot fillers: 52

## Remediation delta (commit-over-commit)

Exact FIXED (non-PASS -> PASS), REGRESSED (PASS -> non-PASS),
UNBLOCKED (BLOCKED -> PASS/FAIL), and TIMEOUT_ELIMINATED
(FAIL:COMPILE_TIMEOUT -> PASS/FAIL) counts between the latest
two runs of every multi-run testsuite facet, with the top
improved/regressed suites. A timeout flipping to
SKIPPED/BLOCKED counts as neither fixed nor eliminated.

| facet | prev -> latest | FIXED | REGRESSED | net | UNBLOCKED | TIMEOUT_ELIMINATED |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `jvm-temurin/O2` | `matrix:ca79117dd2:jvm-temurin:O2` -> `matrix:f57e700085:jvm-temurin:O2` | 158 | 2 | +156 | 0 | 1 |
| `jvm-temurin/normal` | `matrix:eb61c3980:jvm-temurin:normal` -> `matrix:18550f0b55:jvm-temurin:normal` | 323 | 10 | +313 | 0 | 0 |
| `jvm-temurin/optasm` | `matrix:64e2d170f:jvm-temurin:optasm` -> `matrix:5bcaed6c36:jvm-temurin:optasm` | 351 | 2 | +349 | 0 | 0 |

- `jvm-temurin/O2` top improved suites: safeHaskell (62), haddock (46), perf (35), simplCore (7), lib (4); top regressed suites: libraries (2).

- `jvm-temurin/normal` top improved suites: simplCore (97), haddock (59), perf (31), driver (17), hiefile (16); top regressed suites: libraries (7), perf (2), dmdanal (1).

- `jvm-temurin/optasm` top improved suites: simplCore (113), haddock (59), perf (22), driver (17), hiefile (15); top regressed suites: dmdanal (2).

## Queue (ranked)

| rank | id | priority | source | kind | impact | est_min | title |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | `perf-suite-regression-addr-scan-copy-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: addr-scan-copy:default (+17.8% vs prev wave) |
| 2 | `perf-suite-regression-atomic-primops-cas-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: atomic-primops-cas:default (+38.9% vs prev wave) |
| 3 | `perf-suite-regression-bignum-arith-show-arith` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: bignum-arith-show:arith (+49.8% vs prev wave) |
| 4 | `perf-suite-regression-bignum-arith-show-show` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: bignum-arith-show:show (+69.9% vs prev wave) |
| 5 | `perf-suite-regression-exception-catch-unwind-async` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: exception-catch-unwind:async (+25.4% vs prev wave) |
| 6 | `perf-suite-regression-exception-catch-unwind-cancel-o0` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: exception-catch-unwind:cancel-O0 (+25.4% vs prev wave) |
| 7 | `perf-suite-regression-ffi-downcall-upcall-foreignptr-finalize` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: ffi-downcall-upcall:foreignptr-finalize (+42.3% vs prev wave) |
| 8 | `perf-suite-regression-ffi-downcall-upcall-safe-downcall` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: ffi-downcall-upcall:safe-downcall (+33.1% vs prev wave) |
| 9 | `perf-suite-regression-ffi-downcall-upcall-unsafe-downcall` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: ffi-downcall-upcall:unsafe-downcall (+34.7% vs prev wave) |
| 10 | `perf-suite-regression-fib-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: fib:default (+38.4% vs prev wave) |
| 11 | `perf-suite-regression-higher-order-pap-fusion` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: higher-order-pap:fusion (+82.1% vs prev wave) |
| 12 | `perf-suite-regression-higher-order-pap-opaque-pap` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: higher-order-pap:opaque-pap (+75.4% vs prev wave) |
| 13 | `perf-suite-regression-integer-divmod-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: integer-divmod:default (+554.0% vs prev wave) |
| 14 | `perf-suite-regression-mvar-pingpong-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: mvar-pingpong:default (+55.0% vs prev wave) |
| 15 | `perf-suite-regression-nqueens-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: nqueens:default (+18.0% vs prev wave) |
| 16 | `perf-suite-regression-rb-tree-map-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: rb-tree-map:default (+286.6% vs prev wave) |
| 17 | `perf-suite-regression-stm-contended-bank-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: stm-contended-bank:default (+85.4% vs prev wave) |
| 18 | `perf-suite-regression-tak-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: tak:default (+31.9% vs prev wave) |
| 19 | `perf-suite-regression-thread-ring-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: thread-ring:default (+22.1% vs prev wave) |
| 20 | `ts-regression-jvm-temurin-normal-dmdanal-should-compile-t9208` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: dmdanal/should_compile:T9208 [jvm-temurin/normal] |
| 21 | `ts-regression-jvm-temurin-normal-libraries-base-tests-catentail` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:CatEntail [jvm-temurin/normal] |
| 22 | `ts-regression-jvm-temurin-normal-libraries-base-tests-catpairs` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:CatPairs [jvm-temurin/normal] |
| 23 | `ts-regression-jvm-temurin-normal-libraries-base-tests-clc149` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:CLC149 [jvm-temurin/normal] |
| 24 | `ts-regression-jvm-temurin-normal-libraries-base-tests-t23454` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:T23454 [jvm-temurin/normal] |
| 25 | `ts-regression-jvm-temurin-normal-libraries-base-tests-t9111` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:T9111 [jvm-temurin/normal] |
| 26 | `ts-regression-jvm-temurin-normal-libraries-base-tests-t9586` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:T9586 [jvm-temurin/normal] |
| 27 | `ts-regression-jvm-temurin-normal-libraries-base-tests-t9681` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:T9681 [jvm-temurin/normal] |
| 28 | `ts-regression-jvm-temurin-normal-perf-compiler-t13379` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: perf/compiler:T13379 [jvm-temurin/normal] |
| 29 | `ts-regression-jvm-temurin-normal-perf-compiler-t14683` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: perf/compiler:T14683 [jvm-temurin/normal] |
| 30 | `ts-regression-jvm-temurin-o2-libraries-base-tests-t23454` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:T23454 [jvm-temurin/O2] |
| 31 | `ts-regression-jvm-temurin-o2-libraries-base-tests-t9681` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: libraries/base/tests:T9681 [jvm-temurin/O2] |
| 32 | `ts-regression-jvm-temurin-optasm-dmdanal-should-compile-t25196` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: dmdanal/should_compile:T25196 [jvm-temurin/optasm] |
| 33 | `ts-regression-jvm-temurin-optasm-dmdanal-should-compile-t9208` | P2 | testsuite | regression | 95.0 | 30 | Testsuite regression: dmdanal/should_compile:T9208 [jvm-temurin/optasm] |
| 34 | `perf-suite-regression-bytestring-builder-binary-default` | P2 | perf_suite | regression | 92.99 | 35 | Perf wave regression: bytestring-builder-binary:default (+13.0% vs prev wave) |
| 35 | `perf-suite-regression-tail-sum-int64` | P2 | perf_suite | regression | 85.93 | 35 | Perf wave regression: tail-sum:int64 (+5.9% vs prev wave) |
| 36 | `perf-suite-regression-carry-overflow-default` | P2 | perf_suite | regression | 85.54 | 35 | Perf wave regression: carry-overflow:default (+5.5% vs prev wave) |
| 37 | `perf-suite-regression-bytearray-compare-copy-copy` | P2 | perf_suite | regression | 85.51 | 35 | Perf wave regression: bytearray-compare-copy:copy (+5.5% vs prev wave) |
| 38 | `ts-cluster-normal-backpack-blocked` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack BLOCKED (135 tests, jvm-temurin/normal) |
| 39 | `ts-cluster-normal-codegen-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL:COMPILE_TIMEOUT (164 tests, jvm-temurin/normal) |
| 40 | `ts-cluster-normal-concurrent-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: concurrent FAIL:COMPILE_TIMEOUT (55 tests, jvm-temurin/normal) |
| 41 | `ts-cluster-normal-numeric-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: numeric FAIL:COMPILE_TIMEOUT (66 tests, jvm-temurin/normal) |
| 42 | `ts-cluster-normal-rts-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rts FAIL:COMPILE_TIMEOUT (74 tests, jvm-temurin/normal) |
| 43 | `ts-cluster-normal-th-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th FAIL:COMPILE_TIMEOUT (70 tests, jvm-temurin/normal) |
| 44 | `ts-cluster-normal-typecheck-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL:COMPILE_TIMEOUT (135 tests, jvm-temurin/normal) |
| 45 | `ts-cluster-o2-backpack-blocked` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack BLOCKED (135 tests, jvm-temurin/O2) |
| 46 | `ts-cluster-o2-codegen-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL:COMPILE_TIMEOUT (161 tests, jvm-temurin/O2) |
| 47 | `ts-cluster-o2-concurrent-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: concurrent FAIL:COMPILE_TIMEOUT (55 tests, jvm-temurin/O2) |
| 48 | `ts-cluster-o2-module-skipped` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: module SKIPPED (200 tests, jvm-temurin/O2) |
| 49 | `ts-cluster-o2-numeric-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: numeric FAIL:COMPILE_TIMEOUT (66 tests, jvm-temurin/O2) |
| 50 | `ts-cluster-o2-th-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th FAIL:COMPILE_TIMEOUT (70 tests, jvm-temurin/O2) |
| 51 | `ts-cluster-o2-typecheck-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL:COMPILE_TIMEOUT (135 tests, jvm-temurin/O2) |
| 52 | `ts-cluster-optasm-backpack-blocked` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack BLOCKED (135 tests, jvm-temurin/optasm) |
| 53 | `ts-cluster-optasm-codegen-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL:COMPILE_TIMEOUT (161 tests, jvm-temurin/optasm) |
| 54 | `ts-cluster-optasm-module-skipped` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: module SKIPPED (200 tests, jvm-temurin/optasm) |
| 55 | `ts-cluster-optasm-numeric-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: numeric FAIL:COMPILE_TIMEOUT (66 tests, jvm-temurin/optasm) |
| 56 | `ts-cluster-optasm-th-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: th FAIL:COMPILE_TIMEOUT (70 tests, jvm-temurin/optasm) |
| 57 | `ts-cluster-optasm-typecheck-fail-compile-timeout` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL:COMPILE_TIMEOUT (136 tests, jvm-temurin/optasm) |
| 58 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 78.49 | 35 | NoFib outlier: simple (56.97x) |
| 59 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 77.56 | 35 | NoFib outlier: fluid (55.11x) |
| 60 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 75.46 | 35 | NoFib outlier: anna (50.92x) |
| 61 | `perf-nofib-outlier-puzzle` | P3 | perf_nofib | outlier | 69.61 | 35 | NoFib outlier: puzzle (39.23x) |
| 62 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 69.48 | 35 | NoFib outlier: hidden (38.96x) |
| 63 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 68.4 | 35 | NoFib outlier: paraffins (36.80x) |
| 64 | `perf-nofib-outlier-hartel-nucleic2` | P3 | perf_nofib | outlier | 68.26 | 35 | NoFib outlier: hartel/nucleic2 (36.52x) |
| 65 | `perf-nofib-outlier-gg` | P3 | perf_nofib | outlier | 66.94 | 35 | NoFib outlier: gg (33.89x) |
| 66 | `perf-nofib-outlier-rewrite` | P3 | perf_nofib | outlier | 66.94 | 35 | NoFib outlier: rewrite (33.88x) |
| 67 | `perf-nofib-outlier-mandel2` | P3 | perf_nofib | outlier | 66.39 | 35 | NoFib outlier: mandel2 (32.78x) |
| 68 | `perf-nofib-outlier-pic` | P3 | perf_nofib | outlier | 66.1 | 35 | NoFib outlier: pic (32.21x) |
| 69 | `perf-nofib-outlier-life` | P3 | perf_nofib | outlier | 65.55 | 35 | NoFib outlier: life (31.09x) |
| 70 | `perf-nofib-outlier-hartel-sched` | P3 | perf_nofib | outlier | 65.46 | 35 | NoFib outlier: hartel/sched (30.91x) |
| 71 | `perf-nofib-outlier-dom-lt` | P3 | perf_nofib | outlier | 65.42 | 35 | NoFib outlier: dom-lt (30.84x) |
| 72 | `perf-nofib-outlier-infer` | P3 | perf_nofib | outlier | 65.35 | 35 | NoFib outlier: infer (30.70x) |
| 73 | `perf-suite-outlier-exception-catch-unwind-sync` | P3 | perf_suite | outlier | 63.59 | 35 | Slow warm cell: exception-catch-unwind:sync (13.59x) |
| 74 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 62.38 | 35 | Slow warm cell: integer-divmod:default (12.38x) |
| 75 | `perf-suite-outlier-exception-catch-unwind-async` | P3 | perf_suite | outlier | 61.57 | 35 | Slow warm cell: exception-catch-unwind:async (11.57x) |
| 76 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 60.45 | 35 | Slow warm cell: bignum-arith-show:arith (10.45x) |
| 77 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 57.57 | 35 | Slow warm cell: stm-contended-bank:default (7.57x) |
| 78 | `perf-suite-outlier-bignum-arith-show-show` | P3 | perf_suite | outlier | 56.99 | 35 | Slow warm cell: bignum-arith-show:show (6.99x) |
| 79 | `perf-suite-outlier-rb-tree-map-default` | P3 | perf_suite | outlier | 56.53 | 35 | Slow warm cell: rb-tree-map:default (6.53x) |
| 80 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 56.09 | 35 | Slow warm cell: mvar-pingpong:default (6.09x) |
| 81 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 54.45 | 35 | Slow warm cell: atomic-primops-cas:default (4.45x) |
| 82 | `perf-suite-outlier-exception-catch-unwind-cancel-o0` | P3 | perf_suite | outlier | 54.07 | 35 | Slow warm cell: exception-catch-unwind:cancel-O0 (4.07x) |
| 83 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 53.39 | 35 | Slow warm cell: thread-ring:default (3.39x) |
| 84 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.29 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.29x) |
| 85 | `perf-suite-outlier-higher-order-pap-opaque-pap` | P3 | perf_suite | outlier | 52.58 | 35 | Slow warm cell: higher-order-pap:opaque-pap (2.58x) |
| 86 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.49 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.49x) |
| 87 | `perf-suite-outlier-tak-default` | P3 | perf_suite | outlier | 52.42 | 35 | Slow warm cell: tak:default (2.42x) |
| 88 | `perf-suite-outlier-bytestring-builder-binary-default` | P3 | perf_suite | outlier | 52.23 | 35 | Slow warm cell: bytestring-builder-binary:default (2.23x) |
| 89 | `perf-suite-outlier-higher-order-pap-fusion` | P3 | perf_suite | outlier | 52.13 | 35 | Slow warm cell: higher-order-pap:fusion (2.13x) |

## Evidence notes

- `perf-suite-regression-addr-scan-copy-default`: {"cell": "addr-scan-copy:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 0.32533572401612815, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 0.27606437672444484, "regression_pct": 17.85}
- `perf-suite-regression-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 4.4473056342814274, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 3.2010667031443156, "regression_pct": 38.93}
- `perf-suite-regression-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 10.447711357215843, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 6.974479553364999, "regression_pct": 49.8}
- `perf-suite-regression-bignum-arith-show-show`: {"cell": "bignum-arith-show:show", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 6.994777501337341, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 4.116176429414446, "regression_pct": 69.93}
- `perf-suite-regression-exception-catch-unwind-async`: {"cell": "exception-catch-unwind:async", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 11.56986886451751, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 9.229611831685785, "regression_pct": 25.36}
- `perf-suite-regression-exception-catch-unwind-cancel-o0`: {"cell": "exception-catch-unwind:cancel-O0", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 4.065530255548704, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 3.242013518769374, "regression_pct": 25.4}
- `perf-suite-regression-ffi-downcall-upcall-foreignptr-finalize`: {"cell": "ffi-downcall-upcall:foreignptr-finalize", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 3.2857424793201986, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 2.3086751014020854, "regression_pct": 42.32}
- `perf-suite-regression-ffi-downcall-upcall-safe-downcall`: {"cell": "ffi-downcall-upcall:safe-downcall", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 0.3032165606282539, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 0.22778281320714563, "regression_pct": 33.12}
- `perf-suite-regression-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 2.488402676453753, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.846934275284251, "regression_pct": 34.73}
- `perf-suite-regression-fib-default`: {"cell": "fib:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 0.6695035876672883, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 0.4836413024456094, "regression_pct": 38.43}
- `perf-suite-regression-higher-order-pap-fusion`: {"cell": "higher-order-pap:fusion", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 2.127522201661987, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.1683170433909955, "regression_pct": 82.1}
- `perf-suite-regression-higher-order-pap-opaque-pap`: {"cell": "higher-order-pap:opaque-pap", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 2.5776548371503174, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.4692269151718762, "regression_pct": 75.44}
- `perf-suite-regression-integer-divmod-default`: {"cell": "integer-divmod:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 12.3766715907417, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.8925898709483497, "regression_pct": 553.95}
- `perf-suite-regression-mvar-pingpong-default`: {"cell": "mvar-pingpong:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 6.088049994712798, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 3.926767975599291, "regression_pct": 55.04}
- `perf-suite-regression-nqueens-default`: {"cell": "nqueens:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 1.60945722524087, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.3642412278275984, "regression_pct": 17.97}
- `perf-suite-regression-rb-tree-map-default`: {"cell": "rb-tree-map:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 6.533068257902829, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.6898482381916033, "regression_pct": 286.61}
- `perf-suite-regression-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 7.5720449471964875, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 4.085109315694171, "regression_pct": 85.36}
- `perf-suite-regression-tak-default`: {"cell": "tak:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 2.42081749443394, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.8351093989033502, "regression_pct": 31.92}
- `perf-suite-regression-thread-ring-default`: {"cell": "thread-ring:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 3.3934099078105424, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 2.7792645314241673, "regression_pct": 22.1}
- `ts-regression-jvm-temurin-normal-dmdanal-should-compile-t9208`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "FAIL", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "dmdanal/should_compile:T9208"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-catentail`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:CatEntail"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-catpairs`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:CatPairs"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-clc149`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:CLC149"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-t23454`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:T23454"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-t9111`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:T9111"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-t9586`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:T9586"}
- `ts-regression-jvm-temurin-normal-libraries-base-tests-t9681`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "SKIPPED", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "libraries/base/tests:T9681"}
- `ts-regression-jvm-temurin-normal-perf-compiler-t13379`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "FAIL:COMPILE_TIMEOUT", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "perf/compiler:T13379"}
- `ts-regression-jvm-temurin-normal-perf-compiler-t14683`: {"facet": "jvm-temurin/normal", "latest_commit": "18550f0b55", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "latest_status": "FAIL:COMPILE_TIMEOUT", "prev_commit": "eb61c3980", "prev_run_id": "matrix:eb61c3980:jvm-temurin:normal", "prev_status": "PASS", "test": "perf/compiler:T14683"}
- `ts-regression-jvm-temurin-o2-libraries-base-tests-t23454`: {"facet": "jvm-temurin/O2", "latest_commit": "f57e700085", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "latest_status": "SKIPPED", "prev_commit": "ca79117dd2", "prev_run_id": "matrix:ca79117dd2:jvm-temurin:O2", "prev_status": "PASS", "test": "libraries/base/tests:T23454"}
- `ts-regression-jvm-temurin-o2-libraries-base-tests-t9681`: {"facet": "jvm-temurin/O2", "latest_commit": "f57e700085", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "latest_status": "SKIPPED", "prev_commit": "ca79117dd2", "prev_run_id": "matrix:ca79117dd2:jvm-temurin:O2", "prev_status": "PASS", "test": "libraries/base/tests:T9681"}
- `ts-regression-jvm-temurin-optasm-dmdanal-should-compile-t25196`: {"facet": "jvm-temurin/optasm", "latest_commit": "5bcaed6c36", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "latest_status": "FAIL:COMPILE_TIMEOUT", "prev_commit": "64e2d170f", "prev_run_id": "matrix:64e2d170f:jvm-temurin:optasm", "prev_status": "PASS", "test": "dmdanal/should_compile:T25196"}
- `ts-regression-jvm-temurin-optasm-dmdanal-should-compile-t9208`: {"facet": "jvm-temurin/optasm", "latest_commit": "5bcaed6c36", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "latest_status": "FAIL", "prev_commit": "64e2d170f", "prev_run_id": "matrix:64e2d170f:jvm-temurin:optasm", "prev_status": "PASS", "test": "dmdanal/should_compile:T9208"}
- `perf-suite-regression-bytestring-builder-binary-default`: {"cell": "bytestring-builder-binary:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 2.2346081745344044, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.9776871472916369, "regression_pct": 12.99}
- `perf-suite-regression-tail-sum-int64`: {"cell": "tail-sum:int64", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 0.1566570357453338, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 0.14788305632392523, "regression_pct": 5.93}
- `perf-suite-regression-carry-overflow-default`: {"cell": "carry-overflow:default", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 1.8754136149637255, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 1.7770146477644018, "regression_pct": 5.54}
- `perf-suite-regression-bytearray-compare-copy-copy`: {"cell": "bytearray-compare-copy:copy", "latest_snapshot": "2026-11-25-post-wave40-darwin4", "latest_warm_ratio": 0.449495155799302, "prev_snapshot": "2026-11-24-post-wave39-darwin4", "prev_warm_ratio": 0.4260154190326521, "regression_pct": 5.51}
- `ts-cluster-normal-backpack-blocked`: {"affected_count": 135, "facet": "jvm-temurin/normal", "failure_status": "BLOCKED", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-blocked-normal", "testsuite_subdir": "backpack"}
- `ts-cluster-normal-codegen-fail-compile-timeout`: {"affected_count": 164, "facet": "jvm-temurin/normal", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["codeGen/should_compile:T23002", "codeGen/should_compile:massive_array", "codeGen/should_run:CCallConv", "codeGen/should_run:CallConv", "codeGen/should_run:CgStaticPointers"], "suggested_slice_id": "rem-ts-codegen-fail-compile-timeout", "testsuite_subdir": "codeGen"}
- `ts-cluster-normal-concurrent-fail-compile-timeout`: {"affected_count": 55, "facet": "jvm-temurin/normal", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["concurrent/should_run:AtomicPrimops", "concurrent/should_run:T13330", "concurrent/should_run:T1980", "concurrent/should_run:T2910", "concurrent/should_run:T2910a"], "suggested_slice_id": "rem-ts-concurrent-fail-compile-timeout-normal", "testsuite_subdir": "concurrent"}
- `ts-cluster-normal-numeric-fail-compile-timeout`: {"affected_count": 66, "facet": "jvm-temurin/normal", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["numeric/should_run:CarryOverflow", "numeric/should_run:FloatFnInverses", "numeric/should_run:IntegerToFloat", "numeric/should_run:NumDecimals", "numeric/should_run:T10011"], "suggested_slice_id": "rem-ts-numeric-fail-compile-timeout-normal", "testsuite_subdir": "numeric"}
- `ts-cluster-normal-rts-fail-compile-timeout`: {"affected_count": 74, "facet": "jvm-temurin/normal", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["rts/T13287:T13287", "rts/continuations:T23513", "rts/continuations:cont_exn_masking", "rts/continuations:cont_missing_prompt_err", "rts/continuations:cont_nondet_handler"], "suggested_slice_id": "rem-ts-rts-fail-compile-timeout", "testsuite_subdir": "rts"}
- `ts-cluster-normal-th-fail-compile-timeout`: {"affected_count": 70, "facet": "jvm-temurin/normal", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["th/overloaded:TH_overloaded_csp", "th/overloaded:TH_overloaded_extract", "th:Lift_ByteArray", "th:T10620", "th:T10697_decided_1"], "suggested_slice_id": "rem-ts-th-fail-compile-timeout-normal", "testsuite_subdir": "th"}
- `ts-cluster-normal-typecheck-fail-compile-timeout`: {"affected_count": 135, "facet": "jvm-temurin/normal", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:18550f0b55:jvm-temurin:normal", "sample_tests": ["typecheck/should_compile:T17343", "typecheck/should_compile:tc159", "typecheck/should_fail:tcfail149", "typecheck/should_run:DefaultExceptionContext", "typecheck/should_run:Defer01"], "suggested_slice_id": "rem-ts-typecheck-fail-compile-timeout-normal", "testsuite_subdir": "typecheck"}
- `ts-cluster-o2-backpack-blocked`: {"affected_count": 135, "facet": "jvm-temurin/O2", "failure_status": "BLOCKED", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-blocked", "testsuite_subdir": "backpack"}
- `ts-cluster-o2-codegen-fail-compile-timeout`: {"affected_count": 161, "facet": "jvm-temurin/O2", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["codeGen/should_run:CCallConv", "codeGen/should_run:CallConv", "codeGen/should_run:CgStaticPointers", "codeGen/should_run:CgStaticPointersNoFullLazyness", "codeGen/should_run:CheckBoundsOK"], "suggested_slice_id": "rem-ts-codegen-fail-compile-timeout-o2", "testsuite_subdir": "codeGen"}
- `ts-cluster-o2-concurrent-fail-compile-timeout`: {"affected_count": 55, "facet": "jvm-temurin/O2", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["concurrent/should_run:AtomicPrimops", "concurrent/should_run:T13330", "concurrent/should_run:T1980", "concurrent/should_run:T2910", "concurrent/should_run:T2910a"], "suggested_slice_id": "rem-ts-concurrent-fail-compile-timeout", "testsuite_subdir": "concurrent"}
- `ts-cluster-o2-module-skipped`: {"affected_count": 200, "facet": "jvm-temurin/O2", "failure_status": "SKIPPED", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["module:MultiExport", "module:T10233", "module:T1074", "module:T1074a", "module:T11432"], "suggested_slice_id": "rem-ts-module-skipped", "testsuite_subdir": "module"}
- `ts-cluster-o2-numeric-fail-compile-timeout`: {"affected_count": 66, "facet": "jvm-temurin/O2", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["numeric/should_run:CarryOverflow", "numeric/should_run:FloatFnInverses", "numeric/should_run:IntegerToFloat", "numeric/should_run:NumDecimals", "numeric/should_run:T10011"], "suggested_slice_id": "rem-ts-numeric-fail-compile-timeout", "testsuite_subdir": "numeric"}
- `ts-cluster-o2-th-fail-compile-timeout`: {"affected_count": 70, "facet": "jvm-temurin/O2", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["th/overloaded:TH_overloaded_csp", "th/overloaded:TH_overloaded_extract", "th:Lift_ByteArray", "th:T10620", "th:T10697_decided_1"], "suggested_slice_id": "rem-ts-th-fail-compile-timeout", "testsuite_subdir": "th"}
- `ts-cluster-o2-typecheck-fail-compile-timeout`: {"affected_count": 135, "facet": "jvm-temurin/O2", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:f57e700085:jvm-temurin:O2", "sample_tests": ["typecheck/should_compile:T17343", "typecheck/should_compile:tc159", "typecheck/should_fail:tcfail149", "typecheck/should_run:DefaultExceptionContext", "typecheck/should_run:Defer01"], "suggested_slice_id": "rem-ts-typecheck-fail-compile-timeout-o2", "testsuite_subdir": "typecheck"}
- `ts-cluster-optasm-backpack-blocked`: {"affected_count": 135, "facet": "jvm-temurin/optasm", "failure_status": "BLOCKED", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-blocked-optasm", "testsuite_subdir": "backpack"}
- `ts-cluster-optasm-codegen-fail-compile-timeout`: {"affected_count": 161, "facet": "jvm-temurin/optasm", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "sample_tests": ["codeGen/should_run:CCallConv", "codeGen/should_run:CallConv", "codeGen/should_run:CgStaticPointers", "codeGen/should_run:CgStaticPointersNoFullLazyness", "codeGen/should_run:CheckBoundsOK"], "suggested_slice_id": "rem-ts-codegen-fail-compile-timeout-optasm", "testsuite_subdir": "codeGen"}
- `ts-cluster-optasm-module-skipped`: {"affected_count": 200, "facet": "jvm-temurin/optasm", "failure_status": "SKIPPED", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "sample_tests": ["module:MultiExport", "module:T10233", "module:T1074", "module:T1074a", "module:T11432"], "suggested_slice_id": "rem-ts-module-skipped-optasm", "testsuite_subdir": "module"}
- `ts-cluster-optasm-numeric-fail-compile-timeout`: {"affected_count": 66, "facet": "jvm-temurin/optasm", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "sample_tests": ["numeric/should_run:CarryOverflow", "numeric/should_run:FloatFnInverses", "numeric/should_run:IntegerToFloat", "numeric/should_run:NumDecimals", "numeric/should_run:T10011"], "suggested_slice_id": "rem-ts-numeric-fail-compile-timeout-optasm", "testsuite_subdir": "numeric"}
- `ts-cluster-optasm-th-fail-compile-timeout`: {"affected_count": 70, "facet": "jvm-temurin/optasm", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "sample_tests": ["th/overloaded:TH_overloaded_csp", "th/overloaded:TH_overloaded_extract", "th:Lift_ByteArray", "th:T10620", "th:T10697_decided_1"], "suggested_slice_id": "rem-ts-th-fail-compile-timeout-optasm", "testsuite_subdir": "th"}
- `ts-cluster-optasm-typecheck-fail-compile-timeout`: {"affected_count": 136, "facet": "jvm-temurin/optasm", "failure_status": "FAIL:COMPILE_TIMEOUT", "latest_run_id": "matrix:5bcaed6c36:jvm-temurin:optasm", "sample_tests": ["typecheck/should_compile:T17343", "typecheck/should_compile:tc159", "typecheck/should_fail:tcfail149", "typecheck/should_run:DefaultExceptionContext", "typecheck/should_run:Defer01"], "suggested_slice_id": "rem-ts-typecheck-fail-compile-timeout", "testsuite_subdir": "typecheck"}
- `perf-nofib-outlier-simple`: {"benchmark": "simple", "category": "spectral", "jvm_ms": 5026.421, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 88.223, "ratio": 56.9740430499983}
- `perf-nofib-outlier-fluid`: {"benchmark": "fluid", "category": "real", "jvm_ms": 3976.177, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 72.148, "ratio": 55.11139601929368}
- `perf-nofib-outlier-anna`: {"benchmark": "anna", "category": "real", "jvm_ms": 4961.507, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 97.439, "ratio": 50.91910836523363}
- `perf-nofib-outlier-puzzle`: {"benchmark": "puzzle", "category": "spectral", "jvm_ms": 4664.678, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 118.912, "ratio": 39.227983719052745}
- `perf-nofib-outlier-hidden`: {"benchmark": "hidden", "category": "real", "jvm_ms": 3550.319, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 91.127, "ratio": 38.96012158855224}
- `perf-nofib-outlier-paraffins`: {"benchmark": "paraffins", "category": "imaginary", "jvm_ms": 2565.139, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 69.707, "ratio": 36.79887242314259}
- `perf-nofib-outlier-hartel-nucleic2`: {"benchmark": "hartel/nucleic2", "category": "spectral", "jvm_ms": 3458.16, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 94.687, "ratio": 36.522014637701055}
- `perf-nofib-outlier-gg`: {"benchmark": "gg", "category": "real", "jvm_ms": 2403.258, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 70.918, "ratio": 33.88784229673707}
- `perf-nofib-outlier-rewrite`: {"benchmark": "rewrite", "category": "spectral", "jvm_ms": 2549.454, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 75.243, "ratio": 33.88293927674336}
- `perf-nofib-outlier-mandel2`: {"benchmark": "mandel2", "category": "spectral", "jvm_ms": 983.463, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 30.001, "ratio": 32.78100729975667}
- `perf-nofib-outlier-pic`: {"benchmark": "pic", "category": "real", "jvm_ms": 3070.1, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 95.317, "ratio": 32.209364541477385}
- `perf-nofib-outlier-life`: {"benchmark": "life", "category": "spectral", "jvm_ms": 2011.052, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 64.676, "ratio": 31.094254437503864}
- `perf-nofib-outlier-hartel-sched`: {"benchmark": "hartel/sched", "category": "spectral", "jvm_ms": 2456.712, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 79.479, "ratio": 30.910202695051524}
- `perf-nofib-outlier-dom-lt`: {"benchmark": "dom-lt", "category": "spectral", "jvm_ms": 4525.225, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 146.737, "ratio": 30.839018107225858}
- `perf-nofib-outlier-infer`: {"benchmark": "infer", "category": "real", "jvm_ms": 2440.914, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_ms": 79.498, "ratio": 30.70409318473421}
- `perf-suite-outlier-exception-catch-unwind-sync`: {"cell": "exception-catch-unwind:sync", "jvm_warm_ms": 82.41605388333333, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 6.089533333333333, "warm_ratio": 13.593479512639686}
- `perf-suite-outlier-integer-divmod-default`: {"cell": "integer-divmod:default", "jvm_warm_ms": 16.956122900000004, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 1.3617111111111113, "warm_ratio": 12.3766715907417}
- `perf-suite-outlier-exception-catch-unwind-async`: {"cell": "exception-catch-unwind:async", "jvm_warm_ms": 7.288937505555555, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.6366333333333334, "warm_ratio": 11.56986886451751}
- `perf-suite-outlier-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "jvm_warm_ms": 0.07678912222222223, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.007727777777777778, "warm_ratio": 10.447711357215843}
- `perf-suite-outlier-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "jvm_warm_ms": 3.120451822222222, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.4108888888888889, "warm_ratio": 7.5720449471964875}
- `perf-suite-outlier-bignum-arith-show-show`: {"cell": "bignum-arith-show:show", "jvm_warm_ms": 0.10681409444444445, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.015233333333333333, "warm_ratio": 6.994777501337341}
- `perf-suite-outlier-rb-tree-map-default`: {"cell": "rb-tree-map:default", "jvm_warm_ms": 23.456721605555554, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 3.6103833333333335, "warm_ratio": 6.533068257902829}
- `perf-suite-outlier-mvar-pingpong-default`: {"cell": "mvar-pingpong:default", "jvm_warm_ms": 4.405348355555556, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.7187055555555555, "warm_ratio": 6.088049994712798}
- `perf-suite-outlier-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "jvm_warm_ms": 2.9109819055555555, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.6630777777777778, "warm_ratio": 4.4473056342814274}
- `perf-suite-outlier-exception-catch-unwind-cancel-o0`: {"cell": "exception-catch-unwind:cancel-O0", "jvm_warm_ms": 4.6900513777777775, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 1.1477166666666667, "warm_ratio": 4.065530255548704}
- `perf-suite-outlier-thread-ring-default`: {"cell": "thread-ring:default", "jvm_warm_ms": 9.701981705555557, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 2.8432666666666666, "warm_ratio": 3.3934099078105424}
- `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize`: {"cell": "ffi-downcall-upcall:foreignptr-finalize", "jvm_warm_ms": 0.15860813888888892, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.051666666666666666, "warm_ratio": 3.2857424793201986}
- `perf-suite-outlier-higher-order-pap-opaque-pap`: {"cell": "higher-order-pap:opaque-pap", "jvm_warm_ms": 0.8280937888888888, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.32095555555555555, "warm_ratio": 2.5776548371503174}
- `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "jvm_warm_ms": 0.11784093888888889, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.0507, "warm_ratio": 2.488402676453753}
- `perf-suite-outlier-tak-default`: {"cell": "tak:default", "jvm_warm_ms": 0.26244881666666664, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.11495, "warm_ratio": 2.42081749443394}
- `perf-suite-outlier-bytestring-builder-binary-default`: {"cell": "bytestring-builder-binary:default", "jvm_warm_ms": 18.746355372222222, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 8.318772222222224, "warm_ratio": 2.2346081745344044}
- `perf-suite-outlier-higher-order-pap-fusion`: {"cell": "higher-order-pap:fusion", "jvm_warm_ms": 0.7654211, "latest_snapshot": "2026-11-25-post-wave40-darwin4", "native_warm_ms": 0.3485611111111111, "warm_ratio": 2.127522201661987}
