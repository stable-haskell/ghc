# JVM/Native Performance Dashboard (log10 scale)

_All ratio axes are `log10(JVM/Native)`: parity `1x` is `0.0`, `10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay legible on the same chart._

## Snapshots

| Snapshot | Timestamp (UTC) | Commit | Label | Paired warm cells | Warm geomean | log10 | Cold geomean |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `2026-11-09-pre-wave1` | 2026-11-09T00:00:00Z | `d860ad7db` | Pre-Wave-1/2 baseline (feat/bench-full-jvm-campaign) | 33 | 67.9x | 1.832 | 40.1x |
| `2026-11-10-post-wave2` | 2026-11-10T00:46:07Z | `000ccf3c7` | Post-Wave-1+2 master (WT-1A/1B/1C/2/LOCAL-LOOPS/6) | 33 | 56.8x | 1.754 | 26.8x |
| `2026-11-10-post-wave3` | 2026-11-11T03:39:35Z | `a8f18c6ca` | Post-Wave-3 master (W3-1..W3-7) | 33 | 48.3x | 1.684 | 37.4x |
| `2026-11-11-post-wave4` | 2026-11-11T07:40:14Z | `7d2f20860` | Post-Wave-4 (W4-1 direct call + W4-2b BigNat + W4-3 ByteArray + W4-6 MVar/Scheduler + nofib 112/118) | 33 | 50.3x | 1.702 | 33.2x |
| `2026-11-11-post-wave5` | 2026-11-11T15:29:01Z | `9ab3a14d0` | Post-Wave-5 (W5-1 -O2 closures + W5-2 44 BigNat intrinsics + W5-3 census/unwind + W5-4 nofib 114/118) | 33 | 51.0x | 1.708 | 35.4x |
| `2026-11-12-post-wave5-darwin3` | 2026-11-12T06:00:00Z | `9ab3a14d0` | Post-Wave-5 silent host (darwin-3: baseline re-measure @ 9ab3a14d0) | 35 | 24.7x | 1.393 | 19.2x |
| `2026-11-12-post-wave6-darwin3` | 2026-11-12T06:30:00Z | `a92d4580f` | Post-Wave-6 silent host (darwin-3: flat thunks + BigNat/Show + FFI/STM) | 35 | 24.7x | 1.393 | 20.0x |
| `2026-11-12-post-wave7-darwin3` | 2026-11-12T07:00:00Z | `54a43b33a` | Post-Wave-7 silent host (darwin-3: boot refresh + Con1/Con2 + STM/MVar + ByteArray/Addr) | 35 | 18.6x | 1.269 | 17.7x |
| `2026-11-12-post-wave8-darwin3` | 2026-11-12T08:00:00Z | `123316378` | Post-Wave-8 silent host (darwin-3: O(1) ThrowToWaitIndex + unboxed IS/NS + proven-WHNF/Thunk + FFI DowncallPlan) | 35 | 16.5x | 1.217 | 18.0x |
| `2026-11-12-post-wave9-darwin3` | 2026-11-12T16:14:44Z | `b096ae270` | Post-Wave-9 (darwin-3 contended load ~9: limb BigNat + List/ThreadId intrinsics + join/case regions + PAP/Stack fast paths + packaged fastRuntime) | 35 | 17.5x | 1.243 | 19.8x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-12-post-wave9-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=12.72, **[NOISY-HOST]**


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3", "2026-11-11-post-wave4", "2026-11-11-post-wave5", "2026-11-12-post-wave5-darwin3", "2026-11-12-post-wave6-darwin3", "2026-11-12-post-wave7-darwin3", "2026-11-12-post-wave8-darwin3", "2026-11-12-post-wave9-darwin3"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 17.5x (3.88x ratio improvement, log10 Δ -0.589). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-12-post-wave9-darwin3` @ `b096ae270`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||----------------------------------●---------○----------|     526x →     120x (ratio gain 4.38x, JVM time 2.60x)
mvar-pingpong:default              ||--------------------------------●----------------------|      n/a →    91.2x (ratio gain n/a, JVM time n/a)
bignum-arith-show:show             ||------------------------------●----○-------------------|     145x →    71.8x (ratio gain 2.02x, JVM time 5.31x)
exception-catch-unwind:async       ||---------------------------●--------------○------------|     399x →    47.9x (ratio gain 8.32x, JVM time 5.09x)
higher-order-pap:opaque-pap        ||--------------------------●----○-----------------------|    79.3x →    39.4x (ratio gain 2.01x, JVM time 2.11x)
bytearray-compare-copy:first-diff  ||-------------------------◉-----------------------------|    34.6x →    35.7x (ratio gain 0.97x, JVM time 2.45x)
bytearray-compare-copy:eq          ||-------------------------●--------○--------------------|     123x →    35.1x (ratio gain 3.52x, JVM time 2.89x)
bytearray-compare-copy:last-diff   ||------------------------●-○----------------------------|    40.1x →    32.7x (ratio gain 1.23x, JVM time 2.07x)
bytearray-compare-copy:copy        ||------------------------●-○----------------------------|    43.2x →    32.3x (ratio gain 1.34x, JVM time 1.68x)
ffi-downcall-upcall:unsafe-downcall ||------------------------●-----------------○------------|     373x →    32.2x (ratio gain 11.58x, JVM time 15.36x)
exception-catch-unwind:cancel-O0   ||-----------------------●---------------------○---------|     604x →    29.2x (ratio gain 20.66x, JVM time 17.20x)
addr-scan-copy:default             ||-----------------------●--○----------------------------|    41.1x →    28.6x (ratio gain 1.43x, JVM time 1.30x)
tak:default                        ||-----------------------●-----○-------------------------|    60.7x →    28.0x (ratio gain 2.17x, JVM time 1.57x)
exception-catch-unwind:sync        ||----------------------●------○-------------------------|    60.9x →    22.9x (ratio gain 2.66x, JVM time 2.59x)
ffi-downcall-upcall:foreignptr-finalize ||--------------------●----------------------○-----------|     413x →    19.5x (ratio gain 21.21x, JVM time 11.04x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    19.2x (ratio gain 3.20x, JVM time 3.38x)
integer-divmod:default             ||--------------------●----------○-----------------------|    79.9x →    18.6x (ratio gain 4.29x, JVM time 3.97x)
thunk-sieve:default                ||--------------------●---------○------------------------|    70.5x →    18.0x (ratio gain 3.92x, JVM time 3.02x)
rb-tree-map:default                ||-------------------●-○---------------------------------|    20.0x →    15.6x (ratio gain 1.28x, JVM time 1.81x)
tail-sum:integer-tail              ||-------------------●----○------------------------------|    33.4x →    15.5x (ratio gain 2.15x, JVM time 2.89x)
word-bitops:direct                 ||-------------------●------○----------------------------|    39.3x →    15.4x (ratio gain 2.55x, JVM time 2.58x)
tail-sum:int64                     ||-------------------●----○------------------------------|    29.9x →    14.9x (ratio gain 2.01x, JVM time 2.14x)
carry-overflow:default             ||-------------------●-------○---------------------------|    48.0x →    14.9x (ratio gain 3.23x, JVM time 5.50x)
word-bitops:wrapper                ||------------------●---------○--------------------------|    53.9x →    14.8x (ratio gain 3.65x, JVM time 3.70x)
thread-ring:default                ||------------------●------------------------------------|      n/a →    14.7x (ratio gain n/a, JVM time n/a)
higher-order-pap:fusion            ||----------------●---------○----------------------------|    41.2x →    10.3x (ratio gain 3.99x, JVM time 1.81x)
nqueens:default                    ||----------------●-----○--------------------------------|    22.8x →    9.94x (ratio gain 2.29x, JVM time 2.73x)
stm-contended-bank:default         ||---------------●-------------○-------------------------|    63.6x →    9.08x (ratio gain 7.01x, JVM time 4.05x)
atomic-primops-cas:default         ||---------------●-------○-------------------------------|    29.4x →    8.69x (ratio gain 3.38x, JVM time 1.89x)
json-parse-render:default          ||---------------●----------○----------------------------|    41.2x →    8.64x (ratio gain 4.77x, JVM time 3.09x)
thread-enumerate:default           ||--------------●---------------------------------○------|     862x →    7.58x (ratio gain 113.62x, JVM time 26.11x)
fib:default                        ||-------------●--------○--------------------------------|    25.3x →    6.71x (ratio gain 3.78x, JVM time 2.42x)
ffi-downcall-upcall:callback       ||------------●-----○------------------------------------|    13.0x →    6.18x (ratio gain 2.11x, JVM time 2.27x)
ffi-downcall-upcall:safe-downcall  ||-------●-----------------------○-----------------------|    85.4x →    2.89x (ratio gain 29.59x, JVM time 12.82x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.64x (ratio gain 14.13x, JVM time 6.93x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-12-post-wave9-darwin3"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.457, 0.939, 2.079, 1.856, 1.510, 1.545, 1.552, 1.515, 1.283, 1.172, -0.191, 1.680, 1.466, 1.360, 0.791, 1.289, 0.460, 1.508, 0.827, 1.014, 1.595, 1.270, 0.936, 0.997, 1.193, 0.958, 1.173, 1.191, 1.447, 0.880, 1.255, 1.188, 1.169]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 27.31 | 207.2 | 7.58x | 113.62x | 26.11x | -2.055 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.627 | 1.83 | 2.89x | 29.59x | 12.82x | -1.471 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.079 | 1.37 | 19.5x | 21.21x | 11.04x | -1.326 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.75 | 51.53 | 29.2x | 20.66x | 17.20x | -1.315 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 6.17 | 3.97 | 0.64x | 14.13x | 6.93x | -1.150 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.049 | 1.60 | 32.2x | 11.58x | 15.36x | -1.064 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 1.10 | 53.69 | 47.9x | 8.32x | 5.09x | -0.920 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.663 | 5.98 | 9.08x | 7.01x | 4.05x | -0.846 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 598.8 | 5,016.7 | 8.64x | 4.77x | 3.09x | -0.679 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.012 | 1.38 | 120x | 4.38x | 2.60x | -0.642 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.88 | 34.22 | 18.6x | 4.29x | 3.97x | -0.632 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.600 | 5.81 | 10.3x | 3.99x | 1.81x | -0.601 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.33 | 23.88 | 18.0x | 3.92x | 3.02x | -0.593 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.09 | 7.29 | 6.71x | 3.78x | 2.42x | -0.577 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 34.71 | 511.0 | 14.8x | 3.65x | 3.70x | -0.562 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 24.35 | 854.1 | 35.1x | 3.52x | 2.89x | -0.546 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 1.62 | 14.13 | 8.69x | 3.38x | 1.89x | -0.529 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 11.77 | 177.1 | 14.9x | 3.23x | 5.50x | -0.509 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 8.81 | 168.9 | 19.2x | 3.20x | 3.38x | -0.505 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 10.62 | 243.4 | 22.9x | 2.66x | 2.59x | -0.424 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 19.84 | 306.3 | 15.4x | 2.55x | 2.58x | -0.406 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 9.21 | 91.03 | 9.94x | 2.29x | 2.73x | -0.360 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.101 | 2.91 | 28.0x | 2.17x | 1.57x | -0.336 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 10.66 | 165.2 | 15.5x | 2.15x | 2.89x | -0.332 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.82 | 11.28 | 6.18x | 2.11x | 2.27x | -0.324 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.015 | 1.11 | 71.8x | 2.02x | 5.31x | -0.304 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.328 | 12.92 | 39.4x | 2.01x | 2.11x | -0.304 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.92 | 58.27 | 14.9x | 2.01x | 2.14x | -0.302 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 15.86 | 454.2 | 28.6x | 1.43x | 1.30x | -0.156 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 24.53 | 793.3 | 32.3x | 1.34x | 1.68x | -0.126 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.91 | 60.60 | 15.6x | 1.28x | 1.81x | -0.108 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 23.20 | 759.1 | 32.7x | 1.23x | 2.07x | -0.089 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 23.59 | 841.9 | 35.7x | 0.97x | 2.45x | +0.013 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.968 | 87.69 | 91.2x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 3.06 | 53.71 | 14.7x | n/a | n/a | n/a |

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

## nofib log-scale summary (`2026-11-11-post-wave4`)

112/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **14.3x** (log10 1.154); p10 7.88x, p50 13.6x, p90 27.6x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 17.2x |
| shootout | 21.6x |
| spectral | 13.0x |

Slowest: `fasta` (shootout) at 273x; fastest: `eff/S` (real) at 4.25x.

## nofib log-scale summary (`2026-11-11-post-wave5`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **13.7x** (log10 1.137); p10 7.86x, p50 13.6x, p90 27.5x.

| Category | Geomean |
| --- | --- |
| imaginary | 11.1x |
| real | 15.9x |
| shootout | 14.1x |
| spectral | 13.3x |

Slowest: `symalg` (real) at 80.4x; fastest: `maillist` (real) at 1.22x.

## nofib log-scale summary (`2026-11-12-post-wave5-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **7.56x** (log10 0.878); p10 5.41x, p50 7.50x, p90 10.2x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.95x |
| real | 8.23x |
| shootout | 9.36x |
| spectral | 7.47x |

Slowest: `k-nucleotide` (shootout) at 35.1x; fastest: `eff/S` (real) at 2.96x.

## nofib log-scale summary (`2026-11-12-post-wave6-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **7.15x** (log10 0.855); p10 5.02x, p50 6.92x, p90 10.5x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.72x |
| real | 8.16x |
| shootout | 9.22x |
| spectral | 6.82x |

Slowest: `k-nucleotide` (shootout) at 34.4x; fastest: `eff/S` (real) at 2.57x.

## nofib log-scale summary (`2026-11-12-post-wave7-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **5.84x** (log10 0.766); p10 4.22x, p50 5.75x, p90 8.08x.

| Category | Geomean |
| --- | --- |
| imaginary | 4.36x |
| real | 6.35x |
| shootout | 7.52x |
| spectral | 5.82x |

Slowest: `k-nucleotide` (shootout) at 26.1x; fastest: `eff/S` (real) at 2.50x.

## nofib log-scale summary (`2026-11-12-post-wave8-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **5.83x** (log10 0.766); p10 4.24x, p50 5.74x, p90 7.98x.

| Category | Geomean |
| --- | --- |
| imaginary | 4.69x |
| real | 6.20x |
| shootout | 8.00x |
| spectral | 5.73x |

Slowest: `k-nucleotide` (shootout) at 27.5x; fastest: `eff/VSD` (real) at 2.52x.

## nofib log-scale summary (`2026-11-12-post-wave9-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **8.71x** (log10 0.940); p10 5.96x, p50 8.75x, p90 11.9x.

| Category | Geomean |
| --- | --- |
| imaginary | 7.83x |
| real | 9.51x |
| shootout | 11.7x |
| spectral | 8.22x |

Slowest: `k-nucleotide` (shootout) at 42.5x; fastest: `eff/S` (real) at 3.29x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
