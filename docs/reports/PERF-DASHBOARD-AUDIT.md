# Performance Dashboard Audit (every 100 commits)

_Periodic anomaly & parity pass over `docs/reports/perf-history.json`: flags anything that sticks out or is off. Advisory: counts never fail ingestion; `--enforce-cadence` and `--fail-on-critical` opt into hard gates._

Audited at 2026-11-24T14:36:53Z (HEAD `db98142179080879deb40c1644751b28603899bf`). Snapshots: `51` (latest `2026-11-24-post-wave39-darwin4`).

## Cadence

| Probe | Commits | Status |
| --- | --- | --- |
| Since snapshot `2026-11-24-post-wave39-darwin4` (`1f13cecec`) | 2 | `FRESH` |
| Since last audit (`dc2e210fb147c2e5b37950a74eb989caec456f84`) | 33 | `FRESH` |

Cadence gate: `100` commits (`FRESH` = `< 100` commits since last audit/snapshot, `DUE` = `>= 100`). `--enforce-cadence` exits non-zero when the audit is `DUE`.

## Anomaly counts

| Detector | Findings |
| --- | --- |
| `A1` | 3 |
| `A2` | 101 |
| `A3` | 12 |
| `A4` | 1 |
| `A5` | 19 |
| `A6` | 16 |
| Total | 152 |

| Severity | Findings |
| --- | --- |
| `CRITICAL` | 68 |
| `WARNING` | 76 |
| `INFO` | 8 |

## Findings


### A1

- [`CRITICAL`] nqueens:default llvm_phaseb warm ratio 0.032150x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 warm ratio 0.046856x < 0.05x: possible handicapped-oracle or DCE artifact
- [`CRITICAL`] thunk-sieve:default llvm_phaseb warm ratio 0.022915x < 0.05x: possible handicapped-oracle or DCE artifact

### A2

- [`CRITICAL`] addr-scan-copy:default llvm_phaseb cold paired native 29.0755 ms vs canonical 441.0591 ms (drift 0.066x)
- [`CRITICAL`] addr-scan-copy:default llvm_phaseb warm paired native 0.1685 ms vs canonical 14.8235 ms (drift 0.011x)
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 cold paired native 22.1684 ms vs canonical 441.0591 ms (drift 0.050x)
- [`CRITICAL`] addr-scan-copy:default wasmgc_wasmtime47 warm paired native 0.0394 ms vs canonical 14.8235 ms (drift 0.003x)
- [`CRITICAL`] atomic-primops-cas:default wasmgc_wasmtime47 warm paired native 0.0830 ms vs canonical 0.8552 ms (drift 0.097x)
- [`CRITICAL`] bignum-arith-show:arith llvm_phaseb warm paired native 7.9461 ms vs canonical 0.0093 ms (drift 849.938x)
- [`CRITICAL`] bignum-arith-show:arith wasmgc_wasmtime47 warm paired native 0.3262 ms vs canonical 0.0093 ms (drift 34.891x)
- [`CRITICAL`] bignum-arith-show:show llvm_phaseb warm paired native 7.6113 ms vs canonical 0.0219 ms (drift 346.764x)
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb cold paired native 33.2382 ms vs canonical 550.8594 ms (drift 0.060x)
- [`CRITICAL`] bytearray-compare-copy:copy llvm_phaseb warm paired native 0.0852 ms vs canonical 21.8706 ms (drift 0.004x)
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 cold paired native 23.1604 ms vs canonical 550.8594 ms (drift 0.042x)
- [`CRITICAL`] bytearray-compare-copy:copy wasmgc_wasmtime47 warm paired native 0.0234 ms vs canonical 21.8706 ms (drift 0.001x)
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb cold paired native 30.6533 ms vs canonical 590.0578 ms (drift 0.052x)
- [`CRITICAL`] bytearray-compare-copy:eq llvm_phaseb warm paired native 0.2127 ms vs canonical 21.9044 ms (drift 0.010x)
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 cold paired native 23.2368 ms vs canonical 590.0578 ms (drift 0.039x)
- [`CRITICAL`] bytearray-compare-copy:eq wasmgc_wasmtime47 warm paired native 0.0142 ms vs canonical 21.9044 ms (drift 0.001x)
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb cold paired native 30.6965 ms vs canonical 551.0275 ms (drift 0.056x)
- [`CRITICAL`] bytearray-compare-copy:first-diff llvm_phaseb warm paired native 0.4814 ms vs canonical 21.7868 ms (drift 0.022x)
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 cold paired native 23.5952 ms vs canonical 551.0275 ms (drift 0.043x)
- [`CRITICAL`] bytearray-compare-copy:first-diff wasmgc_wasmtime47 warm paired native 0.0660 ms vs canonical 21.7868 ms (drift 0.003x)
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb cold paired native 30.5595 ms vs canonical 558.3867 ms (drift 0.055x)
- [`CRITICAL`] bytearray-compare-copy:last-diff llvm_phaseb warm paired native 0.1197 ms vs canonical 21.9113 ms (drift 0.005x)
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 cold paired native 24.1868 ms vs canonical 558.3867 ms (drift 0.043x)
- [`CRITICAL`] bytearray-compare-copy:last-diff wasmgc_wasmtime47 warm paired native 0.0660 ms vs canonical 21.9113 ms (drift 0.003x)
- [`CRITICAL`] bytestring-builder-binary:default wasmgc_wasmtime47 cold paired native 20.9850 ms vs canonical 279.7226 ms (drift 0.075x)
- [`CRITICAL`] carry-overflow:default clr_net10 cold paired native 34.1600 ms vs canonical 343.6612 ms (drift 0.099x)
- [`CRITICAL`] carry-overflow:default wasmgc_wasmtime47 cold paired native 21.8176 ms vs canonical 343.6612 ms (drift 0.063x)
- [`CRITICAL`] exception-catch-unwind:async wasmgc_wasmtime47 warm paired native 0.0036 ms vs canonical 0.7505 ms (drift 0.005x)
- [`CRITICAL`] exception-catch-unwind:cancel-O0 wasmgc_wasmtime47 warm paired native 0.0166 ms vs canonical 1.4152 ms (drift 0.012x)
- [`CRITICAL`] exception-catch-unwind:sync clr_net10 cold paired native 20.1740 ms vs canonical 216.7504 ms (drift 0.093x)
- [`CRITICAL`] exception-catch-unwind:sync clr_net10 warm paired native 0.4091 ms vs canonical 5.6368 ms (drift 0.073x)
- [`CRITICAL`] exception-catch-unwind:sync llvm_phaseb warm paired native 0.0288 ms vs canonical 5.6368 ms (drift 0.005x)
- [`CRITICAL`] exception-catch-unwind:sync wasmgc_wasmtime47 cold paired native 21.3408 ms vs canonical 216.7504 ms (drift 0.098x)
- [`CRITICAL`] exception-catch-unwind:sync wasmgc_wasmtime47 warm paired native 0.3662 ms vs canonical 5.6368 ms (drift 0.065x)
- [`CRITICAL`] ffi-downcall-upcall:callback llvm_phaseb warm paired native 0.0156 ms vs canonical 1.7178 ms (drift 0.009x)
- [`CRITICAL`] ffi-downcall-upcall:callback wasmgc_wasmtime47 warm paired native 0.0192 ms vs canonical 1.7178 ms (drift 0.011x)
- [`CRITICAL`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm paired native 0.0001 ms vs canonical 0.0617 ms (drift 0.001x)
- [`CRITICAL`] ffi-downcall-upcall:safe-downcall wasmgc_wasmtime47 warm paired native 0.0234 ms vs canonical 0.7821 ms (drift 0.030x)
- [`CRITICAL`] ffi-downcall-upcall:unsafe-downcall llvm_phaseb warm paired native 2.6196 ms vs canonical 0.0614 ms (drift 42.662x)
- [`CRITICAL`] higher-order-pap:fusion clr_net10 warm paired native 0.0323 ms vs canonical 0.4472 ms (drift 0.072x)
- [`CRITICAL`] higher-order-pap:fusion llvm_phaseb warm paired native 12.9451 ms vs canonical 0.4472 ms (drift 28.946x)
- [`CRITICAL`] higher-order-pap:opaque-pap clr_net10 warm paired native 0.0323 ms vs canonical 0.4109 ms (drift 0.079x)
- [`CRITICAL`] integer-divmod:default llvm_phaseb warm paired native 15.8507 ms vs canonical 1.5752 ms (drift 10.063x)
- [`CRITICAL`] json-parse-render:default clr_net10 cold paired native 336.3535 ms vs canonical 6762.5982 ms (drift 0.050x)
- [`CRITICAL`] json-parse-render:default clr_net10 warm paired native 28.0908 ms vs canonical 322.8305 ms (drift 0.087x)
- [`CRITICAL`] json-parse-render:default llvm_phaseb cold paired native 32.2045 ms vs canonical 6762.5982 ms (drift 0.005x)
- [`CRITICAL`] json-parse-render:default llvm_phaseb warm paired native 0.0159 ms vs canonical 322.8305 ms (drift 0.000x)
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 cold paired native 20.3400 ms vs canonical 6762.5982 ms (drift 0.003x)
- [`CRITICAL`] json-parse-render:default wasmgc_wasmtime47 warm paired native 0.6162 ms vs canonical 322.8305 ms (drift 0.002x)
- [`CRITICAL`] mvar-pingpong:default wasmgc_wasmtime47 warm paired native 0.0178 ms vs canonical 0.9225 ms (drift 0.019x)
- [`CRITICAL`] tail-sum:int64 llvm_phaseb warm paired native 129.4580 ms vs canonical 3.6073 ms (drift 35.888x)
- [`CRITICAL`] tail-sum:integer-tail wasmgc_wasmtime47 cold paired native 19.6744 ms vs canonical 284.9297 ms (drift 0.069x)
- [`CRITICAL`] tak:default llvm_phaseb warm paired native 2.0255 ms vs canonical 0.1402 ms (drift 14.447x)
- [`CRITICAL`] thread-enumerate:default llvm_phaseb cold paired native 31.4656 ms vs canonical 468.3188 ms (drift 0.067x)
- [`CRITICAL`] thread-enumerate:default llvm_phaseb warm paired native 0.2444 ms vs canonical 17.3887 ms (drift 0.014x)
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 cold paired native 18.5396 ms vs canonical 468.3188 ms (drift 0.040x)
- [`CRITICAL`] thread-enumerate:default wasmgc_wasmtime47 warm paired native 0.6166 ms vs canonical 17.3887 ms (drift 0.035x)
- [`CRITICAL`] thread-ring:default llvm_phaseb warm paired native 0.2378 ms vs canonical 2.9361 ms (drift 0.081x)
- [`CRITICAL`] thread-ring:default wasmgc_wasmtime47 warm paired native 0.2314 ms vs canonical 2.9361 ms (drift 0.079x)
- [`CRITICAL`] thunk-sieve:default llvm_phaseb warm paired native 22.9524 ms vs canonical 1.5528 ms (drift 14.781x)
- [`CRITICAL`] thunk-sieve:default wasmgc_wasmtime47 warm paired native 29.8958 ms vs canonical 1.5528 ms (drift 19.253x)
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 cold paired native 19.7484 ms vs canonical 500.4962 ms (drift 0.039x)
- [`CRITICAL`] word-bitops:direct wasmgc_wasmtime47 warm paired native 0.9880 ms vs canonical 17.8692 ms (drift 0.055x)
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 cold paired native 18.4472 ms vs canonical 721.3002 ms (drift 0.026x)
- [`CRITICAL`] word-bitops:wrapper wasmgc_wasmtime47 warm paired native 0.9824 ms vs canonical 29.9232 ms (drift 0.033x)
- [`WARNING`] atomic-primops-cas:default wasmgc_wasmtime47 cold paired native 20.4712 ms vs canonical 90.6453 ms (drift 0.226x)
- [`WARNING`] bignum-arith-show:sentinel-t22671 clr_net10 cold paired native 20.1350 ms vs canonical 81.2113 ms (drift 0.248x)
- [`WARNING`] bignum-arith-show:sentinel-t22671 wasmgc_wasmtime47 cold paired native 18.8840 ms vs canonical 81.2113 ms (drift 0.233x)
- [`WARNING`] bignum-arith-show:show wasmgc_wasmtime47 warm paired native 0.1734 ms vs canonical 0.0219 ms (drift 7.900x)
- [`WARNING`] bytestring-builder-binary:default clr_net10 cold paired native 60.6130 ms vs canonical 279.7226 ms (drift 0.217x)
- [`WARNING`] bytestring-builder-binary:default llvm_phaseb cold paired native 34.1021 ms vs canonical 279.7226 ms (drift 0.122x)
- [`WARNING`] bytestring-builder-binary:default wasmgc_wasmtime47 warm paired native 0.7872 ms vs canonical 7.6984 ms (drift 0.102x)
- [`WARNING`] carry-overflow:default clr_net10 warm paired native 1.1356 ms vs canonical 10.2805 ms (drift 0.110x)
- [`WARNING`] carry-overflow:default llvm_phaseb cold paired native 39.8045 ms vs canonical 343.6612 ms (drift 0.116x)
- [`WARNING`] carry-overflow:default wasmgc_wasmtime47 warm paired native 1.2140 ms vs canonical 10.2805 ms (drift 0.118x)
- [`WARNING`] collatz:default clr_net10 cold paired native 35.1075 ms vs canonical 221.5076 ms (drift 0.158x)
- [`WARNING`] collatz:default llvm_phaseb cold paired native 32.4145 ms vs canonical 221.5076 ms (drift 0.146x)
- [`WARNING`] collatz:default wasmgc_wasmtime47 cold paired native 34.7652 ms vs canonical 221.5076 ms (drift 0.157x)
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 cold paired native 19.1795 ms vs canonical 81.1648 ms (drift 0.236x)
- [`WARNING`] exception-catch-unwind:sync llvm_phaseb cold paired native 35.1019 ms vs canonical 216.7504 ms (drift 0.162x)
- [`WARNING`] ffi-downcall-upcall:callback wasmgc_wasmtime47 cold paired native 23.6344 ms vs canonical 104.6299 ms (drift 0.226x)
- [`WARNING`] ffi-downcall-upcall:safe-downcall clr_net10 cold paired native 20.2120 ms vs canonical 82.1617 ms (drift 0.246x)
- [`WARNING`] fib:default wasmgc_wasmtime47 cold paired native 20.4942 ms vs canonical 101.9627 ms (drift 0.201x)
- [`WARNING`] higher-order-pap:opaque-pap llvm_phaseb warm paired native 3.2336 ms vs canonical 0.4109 ms (drift 7.869x)
- [`WARNING`] higher-order-pap:opaque-pap wasmgc_wasmtime47 warm paired native 0.0972 ms vs canonical 0.4109 ms (drift 0.237x)
- [`WARNING`] integer-divmod:default wasmgc_wasmtime47 cold paired native 19.7408 ms vs canonical 115.6122 ms (drift 0.171x)
- [`WARNING`] mvar-pingpong:default clr_net10 cold paired native 17.4130 ms vs canonical 91.5132 ms (drift 0.190x)
- [`WARNING`] nqueens:default wasmgc_wasmtime47 cold paired native 64.9654 ms vs canonical 279.8454 ms (drift 0.232x)
- [`WARNING`] rb-tree-map:default llvm_phaseb warm paired native 15.1658 ms vs canonical 3.3271 ms (drift 4.558x)
- [`WARNING`] rb-tree-map:default wasmgc_wasmtime47 cold paired native 20.5764 ms vs canonical 160.5713 ms (drift 0.128x)
- [`WARNING`] stm-contended-bank:default llvm_phaseb warm paired native 0.0878 ms vs canonical 0.5665 ms (drift 0.155x)
- [`WARNING`] stm-contended-bank:default wasmgc_wasmtime47 warm paired native 0.0988 ms vs canonical 0.5665 ms (drift 0.174x)
- [`WARNING`] tail-sum:int64 clr_net10 cold paired native 20.0540 ms vs canonical 179.0827 ms (drift 0.112x)
- [`WARNING`] tail-sum:int64 clr_net10 warm paired native 0.6494 ms vs canonical 3.6073 ms (drift 0.180x)
- [`WARNING`] tail-sum:int64 wasmgc_wasmtime47 cold paired native 18.8148 ms vs canonical 179.0827 ms (drift 0.105x)
- [`WARNING`] tail-sum:int64 wasmgc_wasmtime47 warm paired native 0.6460 ms vs canonical 3.6073 ms (drift 0.179x)
- [`WARNING`] tail-sum:integer-tail llvm_phaseb warm paired native 48.4887 ms vs canonical 8.7292 ms (drift 5.555x)
- [`WARNING`] tail-sum:integer-tail wasmgc_wasmtime47 warm paired native 1.0784 ms vs canonical 8.7292 ms (drift 0.124x)
- [`WARNING`] thread-ring:default llvm_phaseb cold paired native 31.5686 ms vs canonical 139.3469 ms (drift 0.227x)
- [`WARNING`] thread-ring:default wasmgc_wasmtime47 cold paired native 21.1538 ms vs canonical 139.3469 ms (drift 0.152x)
- [`WARNING`] word-bitops:wrapper llvm_phaseb cold paired native 165.0708 ms vs canonical 721.3002 ms (drift 0.229x)

### A3

- [`WARNING`] bignum-arith-show:sentinel-t22671 wasmgc_wasmtime47 warm laggard 11.82x (backend warm geomean 0.46x over 39 cells; -> 0.44x at 2.0x, 0.44x at 1.0x)
- [`WARNING`] bignum-arith-show:show graalvm warm laggard 11.70x (backend warm geomean 1.23x over 35 cells; -> 1.16x at 2.0x, 1.14x at 1.0x)
- [`WARNING`] exception-catch-unwind:async clr_net10 warm laggard 164.92x (backend warm geomean 1.12x over 39 cells; -> 1.00x at 2.0x, 0.98x at 1.0x)
- [`WARNING`] exception-catch-unwind:async graalvm warm laggard 12.24x (backend warm geomean 1.23x over 35 cells; -> 1.16x at 2.0x, 1.14x at 1.0x)
- [`WARNING`] exception-catch-unwind:async llvm_phaseb warm laggard 18.03x (backend warm geomean 0.79x over 35 cells; -> 0.74x at 2.0x, 0.73x at 1.0x)
- [`WARNING`] exception-catch-unwind:cancel-O0 clr_net10 warm laggard 107.08x (backend warm geomean 1.12x over 39 cells; -> 1.01x at 2.0x, 1.00x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync graalvm warm laggard 13.20x (backend warm geomean 1.23x over 35 cells; -> 1.16x at 2.0x, 1.14x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync temurin warm laggard 13.34x (backend warm geomean 1.18x over 35 cells; -> 1.12x at 2.0x, 1.09x at 1.0x)
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm laggard 1037.50x (backend warm geomean 0.79x over 35 cells; -> 0.66x at 2.0x, 0.65x at 1.0x)
- [`WARNING`] mvar-pingpong:default clr_net10 warm laggard 49.80x (backend warm geomean 1.12x over 39 cells; -> 1.03x at 2.0x, 1.02x at 1.0x)
- [`WARNING`] thread-ring:default clr_net10 warm laggard 21.44x (backend warm geomean 1.12x over 39 cells; -> 1.06x at 2.0x, 1.04x at 1.0x)
- [`WARNING`] thread-ring:default llvm_phaseb warm laggard 51.90x (backend warm geomean 0.79x over 35 cells; -> 0.72x at 2.0x, 0.70x at 1.0x)

### A4

- [`WARNING`] bignum-arith-show:show GraalVM 11.70x vs Temurin 4.12x (divergence 2.84x)

### A5

- [`WARNING`] bignum-arith-show:arith llvm_phaseb warm regressed 0.00x -> 0.99x (+20030.4%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] bignum-arith-show:show llvm_phaseb warm regressed 0.00x -> 0.54x (+41625.2%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] carry-overflow:default llvm_phaseb warm regressed 0.00x -> 0.84x (+1204639955.2%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] exception-catch-unwind:sync llvm_phaseb warm regressed 0.00x -> 0.09x (+6200.0%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize llvm_phaseb warm regressed 804.67x -> 1037.50x (+28.9%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] fib:default llvm_phaseb warm regressed 0.00x -> 0.46x (+2865297.6%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] higher-order-pap:fusion llvm_phaseb warm regressed 0.00x -> 0.26x (+4131393.0%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] higher-order-pap:opaque-pap llvm_phaseb warm regressed 0.00x -> 0.36x (+1443967.2%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] integer-divmod:default llvm_phaseb warm regressed 0.00x -> 0.21x (+9095.2%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] nqueens:default llvm_phaseb warm regressed 0.00x -> 0.03x (+2657754.4%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] tail-sum:int64 llvm_phaseb warm regressed 0.00x -> 0.19x (+31351779.2%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] tak:default graalvm warm regressed 1.25x -> 1.62x (+30.3%) vs 2026-11-24-post-wave38-darwin4
- [`WARNING`] tak:default llvm_phaseb warm regressed 0.00x -> 0.60x (+2751721.2%) vs 2026-11-24-post-wave38-darwin4

### A6

- [`WARNING`] bignum-arith-show:sentinel-t22671 has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no temurin warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] compile-module-graph:default has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] compile-module-graph:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] compile-module-graph:default has no temurin warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] nofib_norm_summary is null on latest snapshot 2026-11-24-post-wave39-darwin4; last: 7.228x @ 2026-11-24-post-wave38-darwin4
- [`WARNING`] nofib_slow_summary is null on latest snapshot 2026-11-24-post-wave39-darwin4; last: 7.218x @ 2026-11-24-post-wave38-darwin4
- [`WARNING`] self-compile-hello:backend has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] self-compile-hello:backend has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] self-compile-hello:backend has no temurin warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] self-compile-hello:source_composite has no graalvm warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] self-compile-hello:source_composite has no llvm_phaseb warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4
- [`WARNING`] self-compile-hello:source_composite has no temurin warm ratio on latest snapshot 2026-11-24-post-wave39-darwin4

### A5

- [`INFO`] bignum-arith-show:show temurin warm dropped 8.78x -> 4.12x (-53.1%) vs 2026-11-24-post-wave38-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:copy llvm_phaseb warm dropped 16.26x -> 1.30x (-92.0%) vs 2026-11-24-post-wave38-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:eq llvm_phaseb warm dropped 7.43x -> 0.69x (-90.7%) vs 2026-11-24-post-wave38-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] bytearray-compare-copy:first-diff llvm_phaseb warm dropped 2.64x -> 0.29x (-89.2%) vs 2026-11-24-post-wave38-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:cancel-O0 graalvm warm dropped 12.13x -> 3.23x (-73.4%) vs 2026-11-24-post-wave38-darwin4: confirm a real improvement, not an accidental simplification
- [`INFO`] exception-catch-unwind:cancel-O0 temurin warm dropped 11.47x -> 3.24x (-71.7%) vs 2026-11-24-post-wave38-darwin4: confirm a real improvement, not an accidental simplification

### A6

- [`INFO`] graal_nofib_norm_summary is null on latest snapshot 2026-11-24-post-wave39-darwin4 and was never populated
- [`INFO`] graal_nofib_slow_summary is null on latest snapshot 2026-11-24-post-wave39-darwin4 and was never populated

## Method

- `A1` flags any warm/cold ratio `< 0.05x` on any backend (handicapped-oracle / DCE suspect).
- `A2` compares each backend's paired `*_warm_native_ms` / `*_cold_native_ms` against Temurin's canonical `native_warm_ms` / `native_cold_ms` on the same cell (`> 4.0x` / `< 0.25x`; `CRITICAL` at `>= 10x` / `<= 0.1x`).
- `A3` lists warm `> 10x` / cold `> 25x` laggards per backend with exact geomean leverage at `2.0x` / `1.0x`.
- `A4` flags GraalVM / Temurin warm divergence `> 1.75x` / `< 0.55x` (`WARNING` at `>= 2.0x` / `<= 0.5x`, else `INFO`).
- `A5` flags wave-over-wave jumps vs the previous snapshot (`>= +25%` regression `WARNING`; `<= -50%` drop `INFO`).
- `A6` flags missing warm ratios on active backends and NoFib speed slots that are `null` on the latest snapshot but populated on an earlier one (with the last-seen value).
