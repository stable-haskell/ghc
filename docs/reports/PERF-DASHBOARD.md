# JVM/Native Performance Dashboard (log10 scale)

_All ratio axes are `log10(JVM/Native)`: parity `1x` is `0.0`, `10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay legible on the same chart._

## Snapshots

| Snapshot | Timestamp (UTC) | Commit | Label | Paired warm cells | Warm geomean | log10 | Cold geomean |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | 2026-11-09T00:00:00Z | `d860ad7db` | Pre-Wave-1/2 baseline (feat/bench-full-jvm-campaign) | 33 | 67.9x | 1.832 | 40.1x |
| `2026-11-10-post-wave2` | 2026-11-10T00:46:07Z | `000ccf3c7` | Post-Wave-1+2 master (WT-1A/1B/1C/2/LOCAL-LOOPS/6) | 33 | 56.8x | 1.754 | 26.8x |
| `2026-11-10-post-wave3` | 2026-11-11T03:39:35Z | `a8f18c6ca` | Post-Wave-3 master (W3-1..W3-7) | 33 | 48.3x | 1.684 | 37.4x |

## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684]
    line [1.603, 1.428, 1.572]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 48.3x (1.40x ratio improvement, log10 Δ -0.147). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-10-post-wave3` @ `a8f18c6ca`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:show             ||-----------------------------------○----------●--------|     145x →     651x (ratio gain 0.22x, JVM time 0.76x)
bignum-arith-show:arith            ||--------------------------------------------○-●--------|     526x →     618x (ratio gain 0.85x, JVM time 0.89x)
thread-enumerate:default           ||------------------------------------------●-----○------|     862x →     359x (ratio gain 2.40x, JVM time 1.90x)
exception-catch-unwind:async       ||----------------------------------------●-○------------|     399x →     306x (ratio gain 1.30x, JVM time 1.59x)
exception-catch-unwind:cancel-O0   ||---------------------------------------●-----○---------|     604x →     262x (ratio gain 2.30x, JVM time 3.17x)
exception-catch-unwind:sync        ||-----------------------------○---●---------------------|    60.9x →     112x (ratio gain 0.54x, JVM time 1.70x)
ffi-downcall-upcall:unsafe-downcall ||--------------------------------●---------○------------|     373x →    99.4x (ratio gain 3.76x, JVM time 6.72x)
ffi-downcall-upcall:foreignptr-finalize ||--------------------------------●----------○-----------|     413x →    98.0x (ratio gain 4.21x, JVM time 4.30x)
stm-contended-bank:default         ||-----------------------------○-●-----------------------|    63.6x →    83.1x (ratio gain 0.77x, JVM time 1.08x)
integer-divmod:default             ||-------------------------------◉-----------------------|    79.9x →    78.0x (ratio gain 1.02x, JVM time 1.93x)
carry-overflow:default             ||---------------------------○●--------------------------|    48.0x →    55.3x (ratio gain 0.87x, JVM time 2.74x)
bytearray-compare-copy:copy        ||--------------------------○●---------------------------|    43.2x →    45.8x (ratio gain 0.95x, JVM time 1.87x)
bytearray-compare-copy:first-diff  ||-------------------------○●----------------------------|    34.6x →    43.1x (ratio gain 0.80x, JVM time 3.47x)
tail-sum:integer-tail              ||------------------------○-●----------------------------|    33.4x →    42.8x (ratio gain 0.78x, JVM time 2.15x)
bytearray-compare-copy:eq          ||--------------------------●-------○--------------------|     123x →    40.4x (ratio gain 3.05x, JVM time 4.36x)
word-bitops:wrapper                ||--------------------------●-○--------------------------|    53.9x →    39.1x (ratio gain 1.38x, JVM time 2.47x)
bytearray-compare-copy:last-diff   ||-------------------------●○----------------------------|    40.1x →    38.0x (ratio gain 1.06x, JVM time 2.58x)
thunk-sieve:default                ||-------------------------●----○------------------------|    70.5x →    35.9x (ratio gain 1.96x, JVM time 1.60x)
higher-order-pap:fusion            ||-------------------------●○----------------------------|    41.2x →    34.8x (ratio gain 1.18x, JVM time 1.72x)
tak:default                        ||------------------------●----○-------------------------|    60.7x →    33.9x (ratio gain 1.79x, JVM time 1.64x)
json-parse-render:default          ||------------------------●-○----------------------------|    41.2x →    32.1x (ratio gain 1.28x, JVM time 1.92x)
word-bitops:direct                 ||-----------------------●--○----------------------------|    39.3x →    29.1x (ratio gain 1.35x, JVM time 1.87x)
fib:default                        ||----------------------◉--------------------------------|    25.3x →    24.9x (ratio gain 1.02x, JVM time 1.26x)
addr-scan-copy:default             ||----------------------●---○----------------------------|    41.1x →    24.2x (ratio gain 1.70x, JVM time 2.00x)
bytestring-builder-binary:default  ||----------------------●------○-------------------------|    61.4x →    23.9x (ratio gain 2.57x, JVM time 2.74x)
atomic-primops-cas:default         ||----------------------●○-------------------------------|    29.4x →    23.2x (ratio gain 1.27x, JVM time 1.49x)
higher-order-pap:opaque-pap        ||---------------------●---------○-----------------------|    79.3x →    22.2x (ratio gain 3.57x, JVM time 1.82x)
tail-sum:int64                     ||---------------------●--○------------------------------|    29.9x →    20.8x (ratio gain 1.44x, JVM time 3.02x)
rb-tree-map:default                ||--------------------●○---------------------------------|    20.0x →    18.3x (ratio gain 1.10x, JVM time 2.18x)
ffi-downcall-upcall:safe-downcall  ||------------------●------------○-----------------------|    85.4x →    14.4x (ratio gain 5.94x, JVM time 9.17x)
ffi-downcall-upcall:callback       ||-----------------●○------------------------------------|    13.0x →    12.7x (ratio gain 1.03x, JVM time 1.65x)
nqueens:default                    ||-----------------●----○--------------------------------|    22.8x →    12.6x (ratio gain 1.80x, JVM time 3.79x)
collatz:default                    ||-------------●-○---------------------------------------|    9.10x →    6.50x (ratio gain 1.40x, JVM time 1.27x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-10-post-wave3"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" 0 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.383, 1.365, 2.791, 2.814, 1.660, 1.607, 1.634, 1.580, 1.378, 1.743, 0.813, 2.486, 2.419, 2.050, 1.104, 1.991, 1.158, 1.997, 1.396, 1.541, 1.346, 1.892, 1.506, 1.101, 1.262, 1.920, 1.318, 1.631, 1.530, 2.555, 1.555, 1.464, 1.592]
```

_Unpaired/unresolved cells excluded from the chart (4): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.178 | 2.56 | 14.4x | 5.94x | 9.17x | -0.774 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.036 | 3.52 | 98.0x | 4.21x | 4.30x | -0.625 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.036 | 3.65 | 99.4x | 3.76x | 6.72x | -0.575 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.721 | 14.99 | 22.2x | 3.57x | 1.82x | -0.553 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 13.98 | 565.5 | 40.4x | 3.05x | 4.36x | -0.484 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 8.79 | 208.3 | 23.9x | 2.57x | 2.74x | -0.409 |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 7.90 | 2,844.3 | 359x | 2.40x | 1.90x | -0.381 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.06 | 279.2 | 262x | 2.30x | 3.17x | -0.362 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.27 | 45.18 | 35.9x | 1.96x | 1.60x | -0.293 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 5.23 | 65.61 | 12.6x | 1.80x | 3.79x | -0.256 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.082 | 2.77 | 33.9x | 1.79x | 1.64x | -0.253 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 12.22 | 295.2 | 24.2x | 1.70x | 2.00x | -0.230 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 1.99 | 41.35 | 20.8x | 1.44x | 3.02x | -0.157 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 3.38 | 21.62 | 6.50x | 1.40x | 1.27x | -0.146 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 19.55 | 764.4 | 39.1x | 1.38x | 2.47x | -0.139 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 14.53 | 423.0 | 29.1x | 1.35x | 1.87x | -0.130 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.578 | 171.3 | 306x | 1.30x | 1.59x | -0.115 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 251.9 | 8,082.1 | 32.1x | 1.28x | 1.92x | -0.109 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.783 | 18.00 | 23.2x | 1.27x | 1.49x | -0.103 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.176 | 6.10 | 34.8x | 1.18x | 1.72x | -0.073 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 2.81 | 50.30 | 18.3x | 1.10x | 2.18x | -0.040 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 16.09 | 610.4 | 38.0x | 1.06x | 2.58x | -0.024 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.24 | 15.53 | 12.7x | 1.03x | 1.65x | -0.011 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 0.904 | 70.36 | 78.0x | 1.02x | 1.93x | -0.011 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 0.563 | 14.02 | 24.9x | 1.02x | 1.26x | -0.008 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 15.53 | 714.6 | 45.8x | 0.95x | 1.87x | +0.024 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 6.44 | 355.5 | 55.3x | 0.87x | 2.74x | +0.061 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.007 | 4.04 | 618x | 0.85x | 0.89x | +0.071 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 13.81 | 594.8 | 43.1x | 0.80x | 3.47x | +0.095 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 5.21 | 222.2 | 42.8x | 0.78x | 2.15x | +0.108 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.269 | 22.36 | 83.1x | 0.77x | 1.08x | +0.116 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 3.29 | 370.1 | 112x | 0.54x | 1.70x | +0.266 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.012 | 7.69 | 651x | 0.22x | 0.76x | +0.653 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |

## nofib log-scale summary (`2026-11-09-pre-wave1`)

101/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **12.7x** (log10 1.105); p10 7.85x, p50 13.4x, p90 19.4x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 13.5x |
| shootout | 12.3x |
| spectral | 12.9x |

Slowest: `eff/VS` (real) at 42.3x; fastest: `eff/S` (real) at 4.25x.

## nofib log-scale summary (`2026-11-10-post-wave3`)

106/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **13.1x** (log10 1.119); p10 7.86x, p50 13.5x, p90 20.6x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 14.4x |
| shootout | 14.2x |
| spectral | 13.0x |

Slowest: `eff/VS` (real) at 42.3x; fastest: `eff/S` (real) at 4.25x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
