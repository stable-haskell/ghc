# JVM/Native Performance Dashboard (log10 scale)

_All ratio axes are `log10(JVM/Native)`: parity `1x` is `0.0`, `10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay legible on the same chart._

## Snapshots

| Snapshot | Timestamp (UTC) | Commit | Label | Paired warm cells | Warm geomean | log10 | Cold geomean |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | 2026-11-09T00:00:00Z | `d860ad7db` | Pre-Wave-1/2 baseline (feat/bench-full-jvm-campaign) | 33 | 67.9x | 1.832 | 40.1x |
| `2026-11-10-post-wave2` | 2026-11-10T00:46:07Z | `000ccf3c7` | Post-Wave-1+2 master (WT-1A/1B/1C/2/LOCAL-LOOPS/6) | 33 | 56.8x | 1.754 | 26.8x |

## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754]
    line [1.603, 1.428]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 56.8x (1.20x ratio improvement, log10 Δ -0.078). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-10-post-wave2` @ `000ccf3c7`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||--------------------------------------------○-----●----|     526x →    1201x (ratio gain 0.44x, JVM time 0.58x)
thread-enumerate:default           ||--------------------------------------------●---○------|     862x →     530x (ratio gain 1.62x, JVM time 1.36x)
exception-catch-unwind:cancel-O0   ||----------------------------------------●----○---------|     604x →     285x (ratio gain 2.12x, JVM time 2.85x)
exception-catch-unwind:async       ||--------------------------------------●---○------------|     399x →     227x (ratio gain 1.76x, JVM time 1.28x)
bignum-arith-show:show             ||-----------------------------------○-●-----------------|     145x →     183x (ratio gain 0.79x, JVM time 0.79x)
integer-divmod:default             ||-------------------------------○---●-------------------|    79.9x →     151x (ratio gain 0.53x, JVM time 0.43x)
ffi-downcall-upcall:unsafe-downcall ||-------------------------------●----------○------------|     373x →    89.2x (ratio gain 4.19x, JVM time 6.42x)
stm-contended-bank:default         ||-----------------------------○-●-----------------------|    63.6x →    87.0x (ratio gain 0.73x, JVM time 1.20x)
ffi-downcall-upcall:foreignptr-finalize ||-------------------------------●-----------○-----------|     413x →    81.7x (ratio gain 5.06x, JVM time 4.50x)
exception-catch-unwind:sync        ||----------------------------●○-------------------------|    60.9x →    55.5x (ratio gain 1.10x, JVM time 0.91x)
thunk-sieve:default                ||----------------------------●-○------------------------|    70.5x →    54.6x (ratio gain 1.29x, JVM time 1.42x)
word-bitops:wrapper                ||----------------------------◉--------------------------|    53.9x →    54.6x (ratio gain 0.99x, JVM time 1.50x)
bytearray-compare-copy:copy        ||--------------------------○-●--------------------------|    43.2x →    53.9x (ratio gain 0.80x, JVM time 1.34x)
bytearray-compare-copy:last-diff   ||--------------------------○-●--------------------------|    40.1x →    53.2x (ratio gain 0.76x, JVM time 1.59x)
bytestring-builder-binary:default  ||----------------------------●○-------------------------|    61.4x →    52.5x (ratio gain 1.17x, JVM time 1.79x)
higher-order-pap:fusion            ||--------------------------○●---------------------------|    41.2x →    50.9x (ratio gain 0.81x, JVM time 1.31x)
tak:default                        ||---------------------------●-○-------------------------|    60.7x →    47.3x (ratio gain 1.28x, JVM time 1.73x)
bytearray-compare-copy:first-diff  ||-------------------------○-●---------------------------|    34.6x →    45.1x (ratio gain 0.77x, JVM time 3.00x)
carry-overflow:default             ||--------------------------●○---------------------------|    48.0x →    43.4x (ratio gain 1.10x, JVM time 1.78x)
atomic-primops-cas:default         ||-----------------------○--●----------------------------|    29.4x →    42.8x (ratio gain 0.69x, JVM time 0.96x)
tail-sum:integer-tail              ||------------------------○-●----------------------------|    33.4x →    41.5x (ratio gain 0.80x, JVM time 1.77x)
higher-order-pap:opaque-pap        ||--------------------------●----○-----------------------|    79.3x →    39.6x (ratio gain 2.00x, JVM time 1.30x)
json-parse-render:default          ||-------------------------●○----------------------------|    41.2x →    34.5x (ratio gain 1.19x, JVM time 1.30x)
bytearray-compare-copy:eq          ||------------------------●---------○--------------------|     123x →    33.4x (ratio gain 3.70x, JVM time 3.03x)
addr-scan-copy:default             ||------------------------●-○----------------------------|    41.1x →    31.6x (ratio gain 1.30x, JVM time 1.33x)
nqueens:default                    ||----------------------◉--------------------------------|    22.8x →    25.2x (ratio gain 0.90x, JVM time 1.67x)
rb-tree-map:default                ||---------------------○●--------------------------------|    20.0x →    24.9x (ratio gain 0.80x, JVM time 1.75x)
tail-sum:int64                     ||----------------------●-○------------------------------|    29.9x →    24.6x (ratio gain 1.21x, JVM time 2.35x)
word-bitops:direct                 ||----------------------●---○----------------------------|    39.3x →    23.6x (ratio gain 1.66x, JVM time 0.59x)
fib:default                        ||---------------------●○--------------------------------|    25.3x →    21.8x (ratio gain 1.16x, JVM time 1.07x)
ffi-downcall-upcall:safe-downcall  ||--------------------●----------○-----------------------|    85.4x →    19.0x (ratio gain 4.50x, JVM time 6.17x)
ffi-downcall-upcall:callback       ||------------------○-●----------------------------------|    13.0x →    18.8x (ratio gain 0.69x, JVM time 1.36x)
collatz:default                    ||---------------○-●-------------------------------------|    9.10x →    12.6x (ratio gain 0.72x, JVM time 0.32x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-10-post-wave2"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" 0 --> 4
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.500, 1.632, 3.080, 2.262, 1.732, 1.523, 1.654, 1.726, 1.720, 1.638, 1.100, 2.356, 2.454, 1.744, 1.274, 1.912, 1.278, 1.950, 1.339, 1.706, 1.597, 2.178, 1.538, 1.402, 1.397, 1.940, 1.391, 1.618, 1.675, 2.725, 1.737, 1.373, 1.737]
```

_Unpaired/unresolved cells excluded from the chart (4): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.041 | 3.36 | 81.7x | 5.06x | 4.50x | -0.704 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.197 | 3.81 | 19.0x | 4.50x | 6.17x | -0.653 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.043 | 3.82 | 89.2x | 4.19x | 6.42x | -0.622 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 24.42 | 813.4 | 33.4x | 3.70x | 3.03x | -0.568 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.09 | 310.5 | 285x | 2.12x | 2.85x | -0.327 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.534 | 20.93 | 39.6x | 2.00x | 1.30x | -0.302 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.914 | 214.1 | 227x | 1.76x | 1.28x | -0.245 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 56.50 | 1,346.0 | 23.6x | 1.66x | 0.59x | -0.221 |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 7.47 | 3,972.7 | 530x | 1.62x | 1.36x | -0.211 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 14.07 | 444.7 | 31.6x | 1.30x | 1.33x | -0.114 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 0.933 | 50.93 | 54.6x | 1.29x | 1.42x | -0.110 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.056 | 2.64 | 47.3x | 1.28x | 1.73x | -0.108 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 2.17 | 53.23 | 24.6x | 1.21x | 2.35x | -0.084 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 344.8 | 11,887.1 | 34.5x | 1.19x | 1.30x | -0.077 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 6.05 | 318.3 | 52.5x | 1.17x | 1.79x | -0.068 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 0.751 | 16.43 | 21.8x | 1.16x | 1.07x | -0.065 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 12.51 | 545.9 | 43.4x | 1.10x | 1.78x | -0.043 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 12.50 | 693.7 | 55.5x | 1.10x | 0.91x | -0.040 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 23.07 | 1,260.3 | 54.6x | 0.99x | 1.50x | +0.006 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 5.88 | 148.4 | 25.2x | 0.90x | 1.67x | +0.045 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.157 | 8.01 | 50.9x | 0.81x | 1.31x | +0.092 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 6.48 | 269.2 | 41.5x | 0.80x | 1.77x | +0.095 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 2.50 | 62.39 | 24.9x | 0.80x | 1.75x | +0.095 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 18.38 | 994.9 | 53.9x | 0.80x | 1.34x | +0.096 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.040 | 7.39 | 183x | 0.79x | 0.79x | +0.101 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 15.26 | 687.7 | 45.1x | 0.77x | 3.00x | +0.115 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 17.98 | 988.5 | 53.2x | 0.76x | 1.59x | +0.122 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.229 | 20.23 | 87.0x | 0.73x | 1.20x | +0.136 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 6.88 | 86.57 | 12.6x | 0.72x | 0.32x | +0.141 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 0.998 | 18.79 | 18.8x | 0.69x | 1.36x | +0.159 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.651 | 27.93 | 42.8x | 0.69x | 0.96x | +0.163 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 2.08 | 314.1 | 151x | 0.53x | 0.43x | +0.275 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.005 | 6.23 | 1201x | 0.44x | 0.58x | +0.359 |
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

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
