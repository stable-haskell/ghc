# Performance Dashboard Audit (every 100 commits)

_Periodic anomaly & parity pass over `docs/reports/perf-history.json`: flags anything that sticks out or is off. Advisory: counts never fail ingestion; `--enforce-cadence` and `--fail-on-critical` opt into hard gates._

Audited at 2026-11-25T15:14:18Z (HEAD `ddae5bc5567a56f7cb28901138cefbc1341f4061`). Snapshots: `52` (latest `2026-11-25-post-wave40-darwin4`).

## Cadence

| Probe | Commits | Status |
| --- | --- | --- |
| Since snapshot `2026-11-25-post-wave40-darwin4` (`41f279802`) | 44 | `FRESH` |
| Since last audit (`f8fa6eabb832b2de4ea70b8633af81e2d2de3e40`) | 73 | `FRESH` |

Cadence gate: `100` commits (`FRESH` = `< 100` commits since last audit/snapshot, `DUE` = `>= 100`). `--enforce-cadence` exits non-zero when the audit is `DUE`.

## Anomaly counts

| Detector | Findings |
| --- | --- |
| `A1` | 0 |
| `A2` | 0 |
| `A3` | 26 |
| `A4` | 0 |
| `A5` | 63 |
| `A6` | 130 |
| `A7` | 0 |
| `A8` | 3 |
| Total | 222 |

| Severity | Findings |
| --- | --- |
| `CRITICAL` | 0 |
| `WARNING` | 222 |
| `INFO` | 0 |

## Findings


### A3

- [`WARNING`] atomic-primops-cas:default graalvm cold laggard 27.00x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] atomic-primops-cas:default temurin cold laggard 26.78x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] bignum-arith-show:arith graalvm warm laggard 10.47x (backend warm geomean 1.53x over 34 cells; -> 1.46x at 2.0x, 1.43x at 1.0x)
- [`WARNING`] bignum-arith-show:arith temurin warm laggard 10.45x (backend warm geomean 1.54x over 34 cells; -> 1.46x at 2.0x, 1.44x at 1.0x)
- [`WARNING`] bignum-arith-show:show graalvm cold laggard 30.73x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] bignum-arith-show:show temurin cold laggard 30.16x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] exception-catch-unwind:async graalvm warm laggard 11.14x (backend warm geomean 1.53x over 34 cells; -> 1.46x at 2.0x, 1.43x at 1.0x)
- [`WARNING`] exception-catch-unwind:async temurin warm laggard 11.57x (backend warm geomean 1.54x over 34 cells; -> 1.46x at 2.0x, 1.43x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync graalvm warm laggard 13.90x (backend warm geomean 1.53x over 34 cells; -> 1.45x at 2.0x, 1.42x at 1.0x)
- [`WARNING`] exception-catch-unwind:sync temurin warm laggard 13.59x (backend warm geomean 1.54x over 34 cells; -> 1.45x at 2.0x, 1.42x at 1.0x)
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize graalvm cold laggard 34.73x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize temurin cold laggard 35.14x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] ffi-downcall-upcall:safe-downcall graalvm cold laggard 26.03x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] ffi-downcall-upcall:safe-downcall temurin cold laggard 26.57x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall graalvm cold laggard 34.73x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall temurin cold laggard 34.71x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] higher-order-pap:fusion graalvm cold laggard 31.50x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] higher-order-pap:fusion temurin cold laggard 31.58x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] higher-order-pap:opaque-pap graalvm cold laggard 33.25x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] higher-order-pap:opaque-pap temurin cold laggard 32.76x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] integer-divmod:default graalvm warm laggard 12.00x (backend warm geomean 1.53x over 34 cells; -> 1.45x at 2.0x, 1.43x at 1.0x)
- [`WARNING`] integer-divmod:default temurin warm laggard 12.38x (backend warm geomean 1.54x over 34 cells; -> 1.46x at 2.0x, 1.43x at 1.0x)
- [`WARNING`] stm-contended-bank:default graalvm cold laggard 31.40x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] stm-contended-bank:default temurin cold laggard 31.42x (backend warm geomean 1.54x over 34 cells)
- [`WARNING`] tak:default graalvm cold laggard 28.59x (backend warm geomean 1.53x over 34 cells)
- [`WARNING`] tak:default temurin cold laggard 28.75x (backend warm geomean 1.54x over 34 cells)

### A5

- [`WARNING`] addr-scan-copy:default temurin cold regressed 2.05x -> 3.12x (+52.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] atomic-primops-cas:default graalvm warm regressed 3.20x -> 4.43x (+38.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] atomic-primops-cas:default temurin cold regressed 9.52x -> 26.78x (+181.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] atomic-primops-cas:default temurin warm regressed 3.20x -> 4.45x (+38.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:arith temurin cold regressed 11.77x -> 31.27x (+165.6%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:arith temurin warm regressed 6.97x -> 10.45x (+49.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 temurin cold regressed 12.50x -> 23.96x (+91.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:show temurin cold regressed 13.65x -> 30.16x (+120.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bignum-arith-show:show temurin warm regressed 4.12x -> 6.99x (+69.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bytearray-compare-copy:eq temurin cold regressed 1.80x -> 2.33x (+29.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bytearray-compare-copy:last-diff temurin cold regressed 2.07x -> 2.77x (+33.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] bytestring-builder-binary:default temurin cold regressed 4.35x -> 6.87x (+57.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] carry-overflow:default graalvm warm regressed 1.48x -> 1.93x (+29.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] carry-overflow:default temurin cold regressed 4.68x -> 6.80x (+45.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] collatz:default temurin cold regressed 3.76x -> 5.86x (+56.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:async temurin cold regressed 15.80x -> 30.68x (+94.2%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:async temurin warm regressed 9.23x -> 11.57x (+25.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 graalvm warm regressed 3.23x -> 4.21x (+30.5%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 temurin cold regressed 11.33x -> 20.50x (+80.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 temurin warm regressed 3.24x -> 4.07x (+25.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] exception-catch-unwind:sync temurin cold regressed 11.81x -> 20.34x (+72.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:callback temurin cold regressed 8.19x -> 14.98x (+82.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize graalvm warm regressed 2.21x -> 3.41x (+54.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize temurin cold regressed 13.57x -> 35.14x (+159.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize temurin warm regressed 2.31x -> 3.29x (+42.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall graalvm warm regressed 0.21x -> 0.30x (+40.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall temurin cold regressed 9.22x -> 26.57x (+188.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall temurin warm regressed 0.23x -> 0.30x (+33.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall graalvm warm regressed 1.82x -> 2.53x (+39.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall temurin cold regressed 11.79x -> 34.71x (+194.5%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall temurin warm regressed 1.85x -> 2.49x (+34.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] fib:default graalvm warm regressed 0.50x -> 0.65x (+29.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] fib:default temurin cold regressed 7.38x -> 19.90x (+169.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] fib:default temurin warm regressed 0.48x -> 0.67x (+38.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:fusion graalvm warm regressed 1.08x -> 2.16x (+100.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:fusion temurin cold regressed 14.03x -> 31.58x (+125.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:fusion temurin warm regressed 1.17x -> 2.13x (+82.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:opaque-pap graalvm warm regressed 1.73x -> 2.53x (+46.2%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:opaque-pap temurin cold regressed 12.53x -> 32.76x (+161.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] higher-order-pap:opaque-pap temurin warm regressed 1.47x -> 2.58x (+75.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] integer-divmod:default graalvm warm regressed 2.05x -> 12.00x (+485.1%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] integer-divmod:default temurin cold regressed 7.86x -> 22.07x (+180.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] integer-divmod:default temurin warm regressed 1.89x -> 12.38x (+554.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] mvar-pingpong:default graalvm warm regressed 4.31x -> 6.34x (+47.2%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] mvar-pingpong:default temurin cold regressed 9.78x -> 23.53x (+140.6%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] mvar-pingpong:default temurin warm regressed 3.93x -> 6.09x (+55.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] nqueens:default graalvm warm regressed 1.18x -> 1.63x (+38.3%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] nqueens:default temurin cold regressed 3.51x -> 5.78x (+64.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] rb-tree-map:default graalvm warm regressed 1.73x -> 6.49x (+274.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] rb-tree-map:default temurin cold regressed 5.92x -> 15.07x (+154.5%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] rb-tree-map:default temurin warm regressed 1.69x -> 6.53x (+286.6%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] stm-contended-bank:default graalvm warm regressed 5.49x -> 7.43x (+35.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] stm-contended-bank:default temurin cold regressed 12.98x -> 31.42x (+142.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] stm-contended-bank:default temurin warm regressed 4.09x -> 7.57x (+85.4%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tail-sum:int64 temurin cold regressed 4.25x -> 8.18x (+92.6%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tail-sum:integer-tail temurin cold regressed 2.71x -> 3.98x (+46.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tak:default graalvm warm regressed 1.62x -> 2.41x (+48.6%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tak:default temurin cold regressed 11.78x -> 28.75x (+144.0%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] tak:default temurin warm regressed 1.84x -> 2.42x (+31.9%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] thread-enumerate:default temurin cold regressed 2.23x -> 3.00x (+34.8%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] thread-ring:default temurin cold regressed 7.30x -> 13.35x (+82.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] thunk-sieve:default temurin cold regressed 6.68x -> 16.88x (+152.7%) vs 2026-11-24-post-wave39-darwin4
- [`WARNING`] word-bitops:direct temurin cold regressed 1.62x -> 2.12x (+30.6%) vs 2026-11-24-post-wave39-darwin4

### A6

- [`WARNING`] addr-scan-copy:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] addr-scan-copy:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] addr-scan-copy:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] atomic-primops-cas:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] atomic-primops-cas:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] atomic-primops-cas:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:arith has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:arith has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:arith has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no graalvm warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no temurin warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:sentinel-t22671 has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:show has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:show has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bignum-arith-show:show has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:copy has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:copy has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:copy has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:eq has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:eq has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:eq has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:first-diff has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:first-diff has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:first-diff has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:last-diff has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:last-diff has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytearray-compare-copy:last-diff has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytestring-builder-binary:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytestring-builder-binary:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] bytestring-builder-binary:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] carry-overflow:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] carry-overflow:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] carry-overflow:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] clr_nofib_summary is null on latest snapshot 2026-11-25-post-wave40-darwin4; last: 1.529x @ 2026-11-24-post-wave39-darwin4
- [`WARNING`] collatz:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] collatz:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] collatz:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] compile-module-graph:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] compile-module-graph:default has no graalvm warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] compile-module-graph:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] compile-module-graph:default has no temurin warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] compile-module-graph:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:async has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:async has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:async has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:cancel-O0 has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:sync has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:sync has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] exception-catch-unwind:sync has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:callback has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:callback has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:callback has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:foreignptr-finalize has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:safe-downcall has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] ffi-downcall-upcall:unsafe-downcall has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] fib:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] fib:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] fib:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] higher-order-pap:fusion has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] higher-order-pap:fusion has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] higher-order-pap:fusion has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] higher-order-pap:opaque-pap has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] higher-order-pap:opaque-pap has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] higher-order-pap:opaque-pap has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] integer-divmod:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] integer-divmod:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] integer-divmod:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] json-parse-render:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] json-parse-render:default has no graalvm warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] json-parse-render:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] json-parse-render:default has no temurin warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] json-parse-render:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] llvm_phaseb_nofib_summary is null on latest snapshot 2026-11-25-post-wave40-darwin4; last: 0.382x @ 2026-11-24-post-wave39-darwin4
- [`WARNING`] mvar-pingpong:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] mvar-pingpong:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] mvar-pingpong:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] nqueens:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] nqueens:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] nqueens:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] rb-tree-map:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] rb-tree-map:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] rb-tree-map:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:backend has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:backend has no graalvm warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:backend has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:backend has no temurin warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:backend has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:source_composite has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:source_composite has no graalvm warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:source_composite has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:source_composite has no temurin warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] self-compile-hello:source_composite has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] stm-contended-bank:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] stm-contended-bank:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] stm-contended-bank:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tail-sum:int64 has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tail-sum:int64 has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tail-sum:int64 has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tail-sum:integer-tail has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tail-sum:integer-tail has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tail-sum:integer-tail has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tak:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tak:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] tak:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thread-enumerate:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thread-enumerate:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thread-enumerate:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thread-ring:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thread-ring:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thread-ring:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thunk-sieve:default has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thunk-sieve:default has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] thunk-sieve:default has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] wasmgc_nofib_summary is null on latest snapshot 2026-11-25-post-wave40-darwin4; last: 0.154x @ 2026-11-24-post-wave39-darwin4
- [`WARNING`] word-bitops:direct has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] word-bitops:direct has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] word-bitops:direct has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] word-bitops:wrapper has no clr_net10 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] word-bitops:wrapper has no llvm_phaseb warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4
- [`WARNING`] word-bitops:wrapper has no wasmgc_wasmtime47 warm ratio on latest snapshot 2026-11-25-post-wave40-darwin4

### A8

- [`WARNING`] A8: ab_experiment iso-02b-immediate-return-cont (verdict opt-in) is stale-needs-reeval: watched epoch component(s) advanced past its compiler_epoch (triggers: jstg-opt, codegen; last_eval_commit 5fa39064d); re-run the paired ABBA via scripts/run_ab_reeval.py
- [`WARNING`] A8: ab_experiment iso-06-tmc (verdict opt-in) is stale-needs-reeval: watched epoch component(s) advanced past its compiler_epoch (triggers: jstg-opt, mstg-opt-general; last_eval_commit 2592a5cad); re-run the paired ABBA via scripts/run_ab_reeval.py
- [`WARNING`] A8: ab_experiment iso-07c-generational-zgc (verdict opt-in) is stale-needs-reeval: watched epoch component(s) advanced past its compiler_epoch (triggers: fusion-scalar-boxing-strip, codegen; last_eval_commit d53e080c0); re-run the paired ABBA via scripts/run_ab_reeval.py

## Method

- `A1` flags any warm/cold ratio `< 0.05x` on any backend (handicapped-oracle / DCE suspect).
- `A2` compares each backend's paired `*_warm_native_ms` / `*_cold_native_ms` against Temurin's canonical `native_warm_ms` / `native_cold_ms` on the same cell (`> 4.0x` / `< 0.25x`; `CRITICAL` at `>= 10x` / `<= 0.1x`).
- `A3` lists warm `> 10x` / cold `> 25x` laggards per backend with exact geomean leverage at `2.0x` / `1.0x`.
- `A4` flags GraalVM / Temurin warm divergence `> 1.75x` / `< 0.55x` (`WARNING` at `>= 2.0x` / `<= 0.5x`, else `INFO`).
- `A5` flags wave-over-wave jumps vs the previous snapshot (`>= +25%` regression `WARNING`; `<= -50%` drop `INFO`).
- `A6` flags missing warm ratios on active backends and NoFib speed slots that are `null` on the latest snapshot but populated on an earlier one (with the last-seen value).
- `A7` flags unquarantined hand-emitted kernel ratios (`INV-TEST-004` `CRITICAL`): canonical head-to-head cells or backend summaries carrying synthetic-corpus fingerprints (`*LiveWasiEmitter*`, `*LiveKernels*`, `*ExpandedCorpus*`, `*LiveBenchCorpus*`) without a matching `synthetic_kernel_archive` quarantine entry.
- `A8` flags `ab_experiments[]` entries whose watched CompilerEpoch components advanced past their recorded `compiler_epoch` (`stale-needs-reeval`, `WARNING`; re-run via `scripts/run_ab_reeval.py`), plus entries with malformed additive epoch metadata (hard refusal lives in `perf_dashboard` load/ingest).
