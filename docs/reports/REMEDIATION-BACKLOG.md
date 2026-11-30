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
- prev wave: `2026-11-29-post-wave43-darwin3`
- latest wave: `2026-11-30-post-wave44-darwin4`

## Summary

- total items: 56
- P2 regression alerts: 9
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

## Queue (ranked)

| rank | id | priority | source | kind | impact | est_min | title |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | `perf-suite-regression-collatz-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: collatz:default (+53.7% vs prev wave) |
| 2 | `perf-suite-regression-ffi-downcall-upcall-safe-downcall` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: ffi-downcall-upcall:safe-downcall (+93.2% vs prev wave) |
| 3 | `perf-suite-regression-primes-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: primes:default (+22.7% vs prev wave) |
| 4 | `perf-suite-regression-stm-contended-bank-default` | P2 | perf_suite | regression | 95.0 | 35 | Perf wave regression: stm-contended-bank:default (+17.4% vs prev wave) |
| 5 | `perf-suite-regression-higher-order-pap-fusion` | P2 | perf_suite | regression | 93.01 | 35 | Perf wave regression: higher-order-pap:fusion (+13.0% vs prev wave) |
| 6 | `perf-suite-regression-integer-divmod-default` | P2 | perf_suite | regression | 90.8 | 35 | Perf wave regression: integer-divmod:default (+10.8% vs prev wave) |
| 7 | `perf-suite-regression-atomic-primops-cas-default` | P2 | perf_suite | regression | 89.58 | 35 | Perf wave regression: atomic-primops-cas:default (+9.6% vs prev wave) |
| 8 | `perf-suite-regression-ffi-downcall-upcall-callback` | P2 | perf_suite | regression | 88.86 | 35 | Perf wave regression: ffi-downcall-upcall:callback (+8.9% vs prev wave) |
| 9 | `perf-suite-regression-addr-scan-copy-default` | P2 | perf_suite | regression | 87.96 | 35 | Perf wave regression: addr-scan-copy:default (+8.0% vs prev wave) |
| 10 | `ts-cluster-normal-backpack-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: backpack FAIL (135 tests, temurin-jar/normal) |
| 11 | `ts-cluster-normal-codegen-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: codeGen FAIL (215 tests, temurin-jar/normal) |
| 12 | `ts-cluster-normal-dependent-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: dependent FAIL (147 tests, temurin-jar/normal) |
| 13 | `ts-cluster-normal-deriving-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deriving FAIL (260 tests, temurin-jar/normal) |
| 14 | `ts-cluster-normal-desugar-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: deSugar FAIL (157 tests, temurin-jar/normal) |
| 15 | `ts-cluster-normal-haddock-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: haddock FAIL (101 tests, temurin-jar/normal) |
| 16 | `ts-cluster-normal-indexed-types-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: indexed-types FAIL (413 tests, temurin-jar/normal) |
| 17 | `ts-cluster-normal-linear-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: linear FAIL (108 tests, temurin-jar/normal) |
| 18 | `ts-cluster-normal-module-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: module FAIL (200 tests, temurin-jar/normal) |
| 19 | `ts-cluster-normal-overloadedrecflds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: overloadedrecflds FAIL (96 tests, temurin-jar/normal) |
| 20 | `ts-cluster-normal-parser-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: parser FAIL (414 tests, temurin-jar/normal) |
| 21 | `ts-cluster-normal-partial-sigs-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: partial-sigs FAIL (155 tests, temurin-jar/normal) |
| 22 | `ts-cluster-normal-patsyn-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: patsyn FAIL (146 tests, temurin-jar/normal) |
| 23 | `ts-cluster-normal-pmcheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: pmcheck FAIL (149 tests, temurin-jar/normal) |
| 24 | `ts-cluster-normal-polykinds-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: polykinds FAIL (233 tests, temurin-jar/normal) |
| 25 | `ts-cluster-normal-rename-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rename FAIL (427 tests, temurin-jar/normal) |
| 26 | `ts-cluster-normal-rep-poly-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: rep-poly FAIL (116 tests, temurin-jar/normal) |
| 27 | `ts-cluster-normal-safehaskell-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: safeHaskell FAIL (129 tests, temurin-jar/normal) |
| 28 | `ts-cluster-normal-simplcore-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: simplCore FAIL (257 tests, temurin-jar/normal) |
| 29 | `ts-cluster-normal-typecheck-fail` | P3 | testsuite | cluster | 79.99 | 30 | Gap cluster: typecheck FAIL (1692 tests, temurin-jar/normal) |
| 30 | `perf-nofib-outlier-simple` | P3 | perf_nofib | outlier | 75.06 | 35 | NoFib outlier: simple (50.13x) |
| 31 | `perf-nofib-outlier-anna` | P3 | perf_nofib | outlier | 74.11 | 35 | NoFib outlier: anna (48.22x) |
| 32 | `perf-nofib-outlier-puzzle` | P3 | perf_nofib | outlier | 73.63 | 35 | NoFib outlier: puzzle (47.26x) |
| 33 | `perf-nofib-outlier-fluid` | P3 | perf_nofib | outlier | 71.61 | 35 | NoFib outlier: fluid (43.22x) |
| 34 | `perf-nofib-outlier-mate` | P3 | perf_nofib | outlier | 69.69 | 35 | NoFib outlier: mate (39.38x) |
| 35 | `perf-nofib-outlier-sphere` | P3 | perf_nofib | outlier | 69.34 | 35 | NoFib outlier: sphere (38.67x) |
| 36 | `perf-nofib-outlier-rewrite` | P3 | perf_nofib | outlier | 68.59 | 35 | NoFib outlier: rewrite (37.18x) |
| 37 | `perf-nofib-outlier-parser` | P3 | perf_nofib | outlier | 67.93 | 35 | NoFib outlier: parser (35.86x) |
| 38 | `perf-nofib-outlier-hpg` | P3 | perf_nofib | outlier | 67.21 | 35 | NoFib outlier: hpg (34.41x) |
| 39 | `perf-nofib-outlier-paraffins` | P3 | perf_nofib | outlier | 67.21 | 35 | NoFib outlier: paraffins (34.41x) |
| 40 | `perf-nofib-outlier-hartel-nucleic2` | P3 | perf_nofib | outlier | 67.17 | 35 | NoFib outlier: hartel/nucleic2 (34.34x) |
| 41 | `perf-nofib-outlier-hidden` | P3 | perf_nofib | outlier | 66.54 | 35 | NoFib outlier: hidden (33.08x) |
| 42 | `perf-nofib-outlier-veritas` | P3 | perf_nofib | outlier | 65.85 | 35 | NoFib outlier: veritas (31.69x) |
| 43 | `perf-nofib-outlier-hartel-fft` | P3 | perf_nofib | outlier | 65.59 | 35 | NoFib outlier: hartel/fft (31.17x) |
| 44 | `perf-nofib-outlier-cacheprof` | P3 | perf_nofib | outlier | 65.49 | 35 | NoFib outlier: cacheprof (30.97x) |
| 45 | `perf-suite-outlier-integer-divmod-default` | P3 | perf_suite | outlier | 64.69 | 35 | Slow warm cell: integer-divmod:default (14.69x) |
| 46 | `perf-suite-outlier-exception-catch-unwind-async` | P3 | perf_suite | outlier | 58.94 | 35 | Slow warm cell: exception-catch-unwind:async (8.94x) |
| 47 | `perf-suite-outlier-exception-catch-unwind-sync` | P3 | perf_suite | outlier | 57.66 | 35 | Slow warm cell: exception-catch-unwind:sync (7.66x) |
| 48 | `perf-suite-outlier-bignum-arith-show-arith` | P3 | perf_suite | outlier | 57.63 | 35 | Slow warm cell: bignum-arith-show:arith (7.63x) |
| 49 | `perf-suite-outlier-stm-contended-bank-default` | P3 | perf_suite | outlier | 57.54 | 35 | Slow warm cell: stm-contended-bank:default (7.54x) |
| 50 | `perf-suite-outlier-mvar-pingpong-default` | P3 | perf_suite | outlier | 55.11 | 35 | Slow warm cell: mvar-pingpong:default (5.11x) |
| 51 | `perf-suite-outlier-atomic-primops-cas-default` | P3 | perf_suite | outlier | 54.88 | 35 | Slow warm cell: atomic-primops-cas:default (4.88x) |
| 52 | `perf-suite-outlier-thread-ring-default` | P3 | perf_suite | outlier | 53.16 | 35 | Slow warm cell: thread-ring:default (3.16x) |
| 53 | `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize` | P3 | perf_suite | outlier | 53.12 | 35 | Slow warm cell: ffi-downcall-upcall:foreignptr-finalize (3.12x) |
| 54 | `perf-suite-outlier-exception-catch-unwind-cancel-o0` | P3 | perf_suite | outlier | 52.87 | 35 | Slow warm cell: exception-catch-unwind:cancel-O0 (2.87x) |
| 55 | `perf-suite-outlier-primes-default` | P3 | perf_suite | outlier | 52.86 | 35 | Slow warm cell: primes:default (2.86x) |
| 56 | `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall` | P3 | perf_suite | outlier | 52.69 | 35 | Slow warm cell: ffi-downcall-upcall:unsafe-downcall (2.69x) |

## Evidence notes

- `perf-suite-regression-collatz-default`: {"cell": "collatz:default", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 0.8617080650400222, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 0.5605316513927526, "regression_pct": 53.73}
- `perf-suite-regression-ffi-downcall-upcall-safe-downcall`: {"cell": "ffi-downcall-upcall:safe-downcall", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 0.5410241974959511, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 0.27998990565017395, "regression_pct": 93.23}
- `perf-suite-regression-primes-default`: {"cell": "primes:default", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 2.8629238750030934, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 2.3340752265362985, "regression_pct": 22.66}
- `perf-suite-regression-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 7.543105460606899, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 6.427153087320804, "regression_pct": 17.36}
- `perf-suite-regression-higher-order-pap-fusion`: {"cell": "higher-order-pap:fusion", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 1.7392945723781166, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 1.5391005634540262, "regression_pct": 13.01}
- `perf-suite-regression-integer-divmod-default`: {"cell": "integer-divmod:default", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 14.689739418756508, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 13.258221489038629, "regression_pct": 10.8}
- `perf-suite-regression-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 4.880056965027441, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 4.453481678931444, "regression_pct": 9.58}
- `perf-suite-regression-ffi-downcall-upcall-callback`: {"cell": "ffi-downcall-upcall:callback", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 1.6718908743115264, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 1.5358674496039397, "regression_pct": 8.86}
- `perf-suite-regression-addr-scan-copy-default`: {"cell": "addr-scan-copy:default", "latest_snapshot": "2026-11-30-post-wave44-darwin4", "latest_warm_ratio": 0.3111972844492569, "prev_snapshot": "2026-11-29-post-wave43-darwin3", "prev_warm_ratio": 0.28826489492484153, "regression_pct": 7.96}
- `ts-cluster-normal-backpack-fail`: {"affected_count": 135, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["backpack/reexport:bkpreex01", "backpack/reexport:bkpreex02", "backpack/reexport:bkpreex06", "backpack/reexport:bkpreex07", "backpack/reexport:bkpreex08"], "suggested_slice_id": "rem-ts-backpack-fail", "testsuite_subdir": "backpack"}
- `ts-cluster-normal-codegen-fail`: {"affected_count": 215, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["codeGen/should_compile:T10518", "codeGen/should_compile:T10667", "codeGen/should_compile:T12115", "codeGen/should_compile:T12355", "codeGen/should_compile:T14373"], "suggested_slice_id": "rem-ts-codegen-fail", "testsuite_subdir": "codeGen"}
- `ts-cluster-normal-dependent-fail`: {"affected_count": 147, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["dependent/should_compile:Dep1", "dependent/should_compile:Dep2", "dependent/should_compile:DkNameRes", "dependent/should_compile:GADTSingletons", "dependent/should_compile:InferDependency"], "suggested_slice_id": "rem-ts-dependent-fail", "testsuite_subdir": "dependent"}
- `ts-cluster-normal-deriving-fail`: {"affected_count": 260, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["deriving/should_compile:AutoDeriveTypeable", "deriving/should_compile:T10487", "deriving/should_compile:T10524", "deriving/should_compile:T10561", "deriving/should_compile:T11068_aggressive"], "suggested_slice_id": "rem-ts-deriving-fail", "testsuite_subdir": "deriving"}
- `ts-cluster-normal-desugar-fail`: {"affected_count": 157, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["deSugar/should_compile:DsStrictWarn", "deSugar/should_compile:GadtOverlap", "deSugar/should_compile:T10251", "deSugar/should_compile:T10662", "deSugar/should_compile:T10767"], "suggested_slice_id": "rem-ts-desugar-fail", "testsuite_subdir": "deSugar"}
- `ts-cluster-normal-haddock-fail`: {"affected_count": 101, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["haddock/haddock_examples:haddock.Test", "haddock/should_compile_flag_haddock:T10398", "haddock/should_compile_flag_haddock:T11768", "haddock/should_compile_flag_haddock:T15206", "haddock/should_compile_flag_haddock:T16585"], "suggested_slice_id": "rem-ts-haddock-fail", "testsuite_subdir": "haddock"}
- `ts-cluster-normal-indexed-types-fail`: {"affected_count": 413, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["indexed-types/should_compile:ATLoop", "indexed-types/should_compile:CEqCanOccursCheck", "indexed-types/should_compile:Class1", "indexed-types/should_compile:Class2", "indexed-types/should_compile:Class3"], "suggested_slice_id": "rem-ts-indexed-types-fail", "testsuite_subdir": "indexed-types"}
- `ts-cluster-normal-linear-fail`: {"affected_count": 108, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["linear/should_compile:Arity2", "linear/should_compile:Branches", "linear/should_compile:CSETest", "linear/should_compile:Dollar2", "linear/should_compile:DollarDefault"], "suggested_slice_id": "rem-ts-linear-fail", "testsuite_subdir": "linear"}
- `ts-cluster-normal-module-fail`: {"affected_count": 200, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["module:MultiExport", "module:T10233", "module:T1074", "module:T1074a", "module:T11432"], "suggested_slice_id": "rem-ts-module-fail", "testsuite_subdir": "module"}
- `ts-cluster-normal-overloadedrecflds-fail`: {"affected_count": 96, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["overloadedrecflds/should_compile:BootFldReexport", "overloadedrecflds/should_compile:DupFldFixity1", "overloadedrecflds/should_compile:DupFldFixity2", "overloadedrecflds/should_compile:DupFldFixity3", "overloadedrecflds/should_compile:NFSDRF"], "suggested_slice_id": "rem-ts-overloadedrecflds-fail", "testsuite_subdir": "overloadedrecflds"}
- `ts-cluster-normal-parser-fail`: {"affected_count": 414, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["parser/prog001:parser.prog001", "parser/should_compile:BlockArguments", "parser/should_compile:BlockArgumentsArrowCmds", "parser/should_compile:BlockArgumentsLambdaCase", "parser/should_compile:ColumnPragma"], "suggested_slice_id": "rem-ts-parser-fail", "testsuite_subdir": "parser"}
- `ts-cluster-normal-partial-sigs-fail`: {"affected_count": 155, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["partial-sigs/should_compile:ADT", "partial-sigs/should_compile:AddAndOr1", "partial-sigs/should_compile:AddAndOr2", "partial-sigs/should_compile:AddAndOr3", "partial-sigs/should_compile:AddAndOr4"], "suggested_slice_id": "rem-ts-partial-sigs-fail", "testsuite_subdir": "partial-sigs"}
- `ts-cluster-normal-patsyn-fail`: {"affected_count": 146, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["patsyn/should_compile:ExportSyntaxImport", "patsyn/should_compile:ImpExp_Imp", "patsyn/should_compile:MoreEx", "patsyn/should_compile:T10747", "patsyn/should_compile:T10897"], "suggested_slice_id": "rem-ts-patsyn-fail", "testsuite_subdir": "patsyn"}
- `ts-cluster-normal-pmcheck-fail`: {"affected_count": 149, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["pmcheck/complete_sigs:Completesig03", "pmcheck/complete_sigs:T13021", "pmcheck/complete_sigs:T13363a", "pmcheck/complete_sigs:T13363b", "pmcheck/complete_sigs:T13717"], "suggested_slice_id": "rem-ts-pmcheck-fail", "testsuite_subdir": "pmcheck"}
- `ts-cluster-normal-polykinds-fail`: {"affected_count": 233, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["polykinds:BadKindVar", "polykinds:CuskFam", "polykinds:Freeman", "polykinds:KindVType", "polykinds:MonoidsFD"], "suggested_slice_id": "rem-ts-polykinds-fail", "testsuite_subdir": "polykinds"}
- `ts-cluster-normal-rename-fail`: {"affected_count": 427, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["rename/prog001:rename.prog001", "rename/prog002:rename.prog002", "rename/prog003:rename.prog003", "rename/prog004:rename.prog004", "rename/prog005:rename.prog005"], "suggested_slice_id": "rem-ts-rename-fail", "testsuite_subdir": "rename"}
- `ts-cluster-normal-rep-poly-fail`: {"affected_count": 116, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["rep-poly:EtaExpandDataCon", "rep-poly:EtaExpandStupid1", "rep-poly:EtaExpandStupid2", "rep-poly:LevPolyDataToTag1", "rep-poly:LevPolyDataToTag2"], "suggested_slice_id": "rem-ts-rep-poly-fail", "testsuite_subdir": "rep-poly"}
- `ts-cluster-normal-safehaskell-fail`: {"affected_count": 129, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["safeHaskell/check/pkg01:ImpSafe01", "safeHaskell/check/pkg01:ImpSafe02", "safeHaskell/check/pkg01:ImpSafe03", "safeHaskell/check/pkg01:ImpSafe04", "safeHaskell/check:Check01"], "suggested_slice_id": "rem-ts-safehaskell-fail", "testsuite_subdir": "safeHaskell"}
- `ts-cluster-normal-simplcore-fail`: {"affected_count": 257, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["simplCore/T9646:T9646", "simplCore/prog001:simplCore.prog001", "simplCore/prog002:simplCore.prog002", "simplCore/should_compile:DataToTagFamilyScrut", "simplCore/should_compile:DsSpecPragmas"], "suggested_slice_id": "rem-ts-simplcore-fail", "testsuite_subdir": "simplCore"}
- `ts-cluster-normal-typecheck-fail`: {"affected_count": 1692, "facet": "temurin-jar/normal", "failure_status": "FAIL", "latest_run_id": "runtests:temurin-jar:normal:7d09fba6d", "sample_tests": ["typecheck/T11342:T11342a", "typecheck/T11342:T11342c", "typecheck/T11342:T11342d", "typecheck/T11342:T11342e", "typecheck/T11342:T11342f"], "suggested_slice_id": "rem-ts-typecheck-fail", "testsuite_subdir": "typecheck"}
- `perf-nofib-outlier-simple`: {"benchmark": "simple", "category": "spectral", "jvm_ms": 4518.194, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 90.132, "ratio": 50.128633559668046}
- `perf-nofib-outlier-anna`: {"benchmark": "anna", "category": "real", "jvm_ms": 4591.59, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 95.213, "ratio": 48.22440212996125}
- `perf-nofib-outlier-puzzle`: {"benchmark": "puzzle", "category": "spectral", "jvm_ms": 5186.363, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 109.736, "ratio": 47.262183786542245}
- `perf-nofib-outlier-fluid`: {"benchmark": "fluid", "category": "real", "jvm_ms": 3456.24, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 79.974, "ratio": 43.21704553980043}
- `perf-nofib-outlier-mate`: {"benchmark": "mate", "category": "spectral", "jvm_ms": 1951.007, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 49.546, "ratio": 39.37768941993299}
- `perf-nofib-outlier-sphere`: {"benchmark": "sphere", "category": "spectral", "jvm_ms": 3668.744, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 94.872, "ratio": 38.67046125305675}
- `perf-nofib-outlier-rewrite`: {"benchmark": "rewrite", "category": "spectral", "jvm_ms": 2401.912, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 64.6, "ratio": 37.181300309597525}
- `perf-nofib-outlier-parser`: {"benchmark": "parser", "category": "real", "jvm_ms": 2328.634, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 64.941, "ratio": 35.85768620748063}
- `perf-nofib-outlier-hpg`: {"benchmark": "hpg", "category": "real", "jvm_ms": 2747.577, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 79.843, "ratio": 34.412246533822625}
- `perf-nofib-outlier-paraffins`: {"benchmark": "paraffins", "category": "imaginary", "jvm_ms": 2221.175, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 64.545, "ratio": 34.41281276628709}
- `perf-nofib-outlier-hartel-nucleic2`: {"benchmark": "hartel/nucleic2", "category": "spectral", "jvm_ms": 2735.235, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 79.654, "ratio": 34.338953473774076}
- `perf-nofib-outlier-hidden`: {"benchmark": "hidden", "category": "real", "jvm_ms": 3154.193, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 95.355, "ratio": 33.07842273609145}
- `perf-nofib-outlier-veritas`: {"benchmark": "veritas", "category": "real", "jvm_ms": 2536.206, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 80.031, "ratio": 31.69029501068336}
- `perf-nofib-outlier-hartel-fft`: {"benchmark": "hartel/fft", "category": "spectral", "jvm_ms": 2014.451, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 64.618, "ratio": 31.174765545204124}
- `perf-nofib-outlier-cacheprof`: {"benchmark": "cacheprof", "category": "real", "jvm_ms": 2951.11, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_ms": 95.283, "ratio": 30.972051677633996}
- `perf-suite-outlier-integer-divmod-default`: {"cell": "integer-divmod:default", "jvm_warm_ms": 19.684836994444446, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 1.3547, "warm_ratio": 14.689739418756508}
- `perf-suite-outlier-exception-catch-unwind-async`: {"cell": "exception-catch-unwind:async", "jvm_warm_ms": 5.5282328666666665, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.6384666666666666, "warm_ratio": 8.93628716906919}
- `perf-suite-outlier-exception-catch-unwind-sync`: {"cell": "exception-catch-unwind:sync", "jvm_warm_ms": 77.92414022777778, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 10.168083333333334, "warm_ratio": 7.661109490734115}
- `perf-suite-outlier-bignum-arith-show-arith`: {"cell": "bignum-arith-show:arith", "jvm_warm_ms": 0.06405438333333333, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.008794444444444443, "warm_ratio": 7.633132039270253}
- `perf-suite-outlier-stm-contended-bank-default`: {"cell": "stm-contended-bank:default", "jvm_warm_ms": 2.7061004833333335, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.3832388888888889, "warm_ratio": 7.543105460606899}
- `perf-suite-outlier-mvar-pingpong-default`: {"cell": "mvar-pingpong:default", "jvm_warm_ms": 3.8286308333333334, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.7804777777777778, "warm_ratio": 5.111308400213186}
- `perf-suite-outlier-atomic-primops-cas-default`: {"cell": "atomic-primops-cas:default", "jvm_warm_ms": 2.988699505555555, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.6416, "warm_ratio": 4.880056965027441}
- `perf-suite-outlier-thread-ring-default`: {"cell": "thread-ring:default", "jvm_warm_ms": 8.64986225, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 2.7452666666666663, "warm_ratio": 3.1579500158552913}
- `perf-suite-outlier-ffi-downcall-upcall-foreignptr-finalize`: {"cell": "ffi-downcall-upcall:foreignptr-finalize", "jvm_warm_ms": 0.14558497222222222, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.05144444444444444, "warm_ratio": 3.1208026989908255}
- `perf-suite-outlier-exception-catch-unwind-cancel-o0`: {"cell": "exception-catch-unwind:cancel-O0", "jvm_warm_ms": 3.5503900388888887, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 1.25275, "warm_ratio": 2.8719185563109946}
- `perf-suite-outlier-primes-default`: {"cell": "primes:default", "jvm_warm_ms": 1.3029504777777778, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.47706111111111105, "warm_ratio": 2.8629238750030934}
- `perf-suite-outlier-ffi-downcall-upcall-unsafe-downcall`: {"cell": "ffi-downcall-upcall:unsafe-downcall", "jvm_warm_ms": 0.12343984999999999, "latest_snapshot": "2026-11-30-post-wave44-darwin4", "native_warm_ms": 0.04915, "warm_ratio": 2.6888721196715193}
