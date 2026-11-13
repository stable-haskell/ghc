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
| `2026-11-13-post-wave10-darwin3` | 2026-11-13T04:01:37Z | `fd8a256c0` | Post-Wave-10 silent host (darwin-3: owner-inbox ingress + 511-rep PAP/Apply + BigNat Knuth-D/10^19 show + hoisted PAP/Addr scalarization + 1-downcall FFI + inline MVar) | 35 | 12.5x | 1.097 | 14.6x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-12-post-wave9-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=12.72, **[NOISY-HOST]**
- `2026-11-13-post-wave10-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=7.90


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3", "2026-11-11-post-wave4", "2026-11-11-post-wave5", "2026-11-12-post-wave5-darwin3", "2026-11-12-post-wave6-darwin3", "2026-11-12-post-wave7-darwin3", "2026-11-12-post-wave8-darwin3", "2026-11-12-post-wave9-darwin3", "2026-11-13-post-wave10-darwin3"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 12.5x (5.43x ratio improvement, log10 Δ -0.735). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-13-post-wave10-darwin3` @ `fd8a256c0`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||------------------------------●-------------○----------|     526x →    68.1x (ratio gain 7.71x, JVM time 4.47x)
bignum-arith-show:show             ||---------------------------●-------○-------------------|     145x →    46.3x (ratio gain 3.12x, JVM time 8.64x)
bytearray-compare-copy:eq          ||-------------------------●--------○--------------------|     123x →    38.8x (ratio gain 3.18x, JVM time 2.59x)
bytearray-compare-copy:copy        ||-------------------------●○----------------------------|    43.2x →    34.9x (ratio gain 1.24x, JVM time 1.48x)
higher-order-pap:opaque-pap        ||------------------------●------○-----------------------|    79.3x →    31.2x (ratio gain 2.54x, JVM time 2.76x)
bytearray-compare-copy:last-diff   ||------------------------●-○----------------------------|    40.1x →    31.2x (ratio gain 1.29x, JVM time 2.25x)
bytearray-compare-copy:first-diff  ||------------------------●○-----------------------------|    34.6x →    30.7x (ratio gain 1.13x, JVM time 2.96x)
addr-scan-copy:default             ||----------------------●---○----------------------------|    41.1x →    23.1x (ratio gain 1.78x, JVM time 1.61x)
ffi-downcall-upcall:foreignptr-finalize ||--------------------●----------------------○-----------|     413x →    19.4x (ratio gain 21.24x, JVM time 9.60x)
ffi-downcall-upcall:unsafe-downcall ||--------------------●---------------------○------------|     373x →    18.6x (ratio gain 20.06x, JVM time 17.45x)
exception-catch-unwind:sync        ||--------------------●--------○-------------------------|    60.9x →    18.4x (ratio gain 3.30x, JVM time 5.97x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    18.0x (ratio gain 3.41x, JVM time 4.14x)
exception-catch-unwind:async       ||--------------------●---------------------○------------|     399x →    17.2x (ratio gain 23.18x, JVM time 18.29x)
tak:default                        ||-------------------●---------○-------------------------|    60.7x →    16.3x (ratio gain 3.73x, JVM time 1.69x)
thunk-sieve:default                ||-------------------●----------○------------------------|    70.5x →    16.2x (ratio gain 4.34x, JVM time 3.49x)
word-bitops:wrapper                ||-------------------●--------○--------------------------|    53.9x →    15.8x (ratio gain 3.41x, JVM time 3.95x)
higher-order-pap:fusion            ||-------------------●------○----------------------------|    41.2x →    15.5x (ratio gain 2.66x, JVM time 1.90x)
integer-divmod:default             ||-------------------●-----------○-----------------------|    79.9x →    14.9x (ratio gain 5.37x, JVM time 7.14x)
exception-catch-unwind:cancel-O0   ||------------------●--------------------------○---------|     604x →    14.5x (ratio gain 41.77x, JVM time 39.56x)
tail-sum:integer-tail              ||------------------●-----○------------------------------|    33.4x →    14.4x (ratio gain 2.31x, JVM time 3.63x)
word-bitops:direct                 ||-----------------●--------○----------------------------|    39.3x →    12.7x (ratio gain 3.09x, JVM time 3.46x)
tail-sum:int64                     ||-----------------●------○------------------------------|    29.9x →    12.5x (ratio gain 2.39x, JVM time 2.80x)
json-parse-render:default          ||-----------------●--------○----------------------------|    41.2x →    11.6x (ratio gain 3.55x, JVM time 4.15x)
rb-tree-map:default                ||-----------------●---○---------------------------------|    20.0x →    11.3x (ratio gain 1.77x, JVM time 2.73x)
carry-overflow:default             ||----------------●----------○---------------------------|    48.0x →    10.8x (ratio gain 4.43x, JVM time 8.72x)
nqueens:default                    ||----------------●-----○--------------------------------|    22.8x →    9.97x (ratio gain 2.28x, JVM time 3.08x)
thread-enumerate:default           ||-------------●----------------------------------○------|     862x →    7.24x (ratio gain 119.03x, JVM time 43.01x)
fib:default                        ||------------●---------○--------------------------------|    25.3x →    6.14x (ratio gain 4.13x, JVM time 2.46x)
mvar-pingpong:default              ||------------●------------------------------------------|      n/a →    5.76x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:callback       ||-----------●------○------------------------------------|    13.0x →    5.02x (ratio gain 2.60x, JVM time 2.78x)
atomic-primops-cas:default         ||----------●------------○-------------------------------|    29.4x →    4.46x (ratio gain 6.59x, JVM time 6.23x)
thread-ring:default                ||---------●---------------------------------------------|      n/a →    4.04x (ratio gain n/a, JVM time n/a)
stm-contended-bank:default         ||---------●-------------------○-------------------------|    63.6x →    3.88x (ratio gain 16.40x, JVM time 9.80x)
ffi-downcall-upcall:safe-downcall  ||---●---------------------------○-----------------------|    85.4x →    1.63x (ratio gain 52.39x, JVM time 13.73x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.62x (ratio gain 14.70x, JVM time 7.35x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-13-post-wave10-darwin3"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.363, 0.649, 1.833, 1.666, 1.543, 1.589, 1.487, 1.494, 1.255, 1.034, -0.208, 1.235, 1.160, 1.266, 0.700, 1.289, 0.212, 1.270, 0.788, 1.190, 1.495, 1.172, 1.064, 0.998, 1.054, 0.589, 1.097, 1.159, 1.211, 0.860, 1.211, 1.104, 1.199]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 17.38 | 125.8 | 7.24x | 119.03x | 43.01x | -2.076 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 1.15 | 1.71 | 1.63x | 52.39x | 13.73x | -1.719 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.63 | 22.41 | 14.5x | 41.77x | 39.56x | -1.621 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.956 | 14.93 | 17.2x | 23.18x | 18.29x | -1.365 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.097 | 1.58 | 19.4x | 21.24x | 9.60x | -1.327 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.088 | 1.41 | 18.6x | 20.06x | 17.45x | -1.302 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.719 | 2.47 | 3.88x | 16.40x | 9.80x | -1.215 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 6.05 | 3.75 | 0.62x | 14.70x | 7.35x | -1.167 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.014 | 0.802 | 68.1x | 7.71x | 4.47x | -0.887 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 1.01 | 4.30 | 4.46x | 6.59x | 6.23x | -0.819 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.28 | 19.02 | 14.9x | 5.37x | 7.14x | -0.730 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 10.32 | 111.7 | 10.8x | 4.43x | 8.72x | -0.647 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.27 | 20.66 | 16.2x | 4.34x | 3.49x | -0.637 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 1.17 | 7.15 | 6.14x | 4.13x | 2.46x | -0.616 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.194 | 2.69 | 16.3x | 3.73x | 1.69x | -0.571 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 321.7 | 3,733.8 | 11.6x | 3.55x | 4.15x | -0.550 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 7.67 | 137.9 | 18.0x | 3.41x | 4.14x | -0.533 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 30.32 | 478.9 | 15.8x | 3.41x | 3.95x | -0.533 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 5.72 | 105.5 | 18.4x | 3.30x | 5.97x | -0.519 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 24.63 | 953.7 | 38.8x | 3.18x | 2.59x | -0.502 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.015 | 0.679 | 46.3x | 3.12x | 8.64x | -0.495 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 17.97 | 228.5 | 12.7x | 3.09x | 3.46x | -0.490 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.358 | 5.53 | 15.5x | 2.66x | 1.90x | -0.425 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.83 | 9.19 | 5.02x | 2.60x | 2.78x | -0.414 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.316 | 9.88 | 31.2x | 2.54x | 2.76x | -0.405 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.57 | 44.62 | 12.5x | 2.39x | 2.80x | -0.378 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 9.13 | 131.4 | 14.4x | 2.31x | 3.63x | -0.364 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 8.10 | 80.69 | 9.97x | 2.28x | 3.08x | -0.358 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 15.95 | 367.4 | 23.1x | 1.78x | 1.61x | -0.251 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.56 | 40.15 | 11.3x | 1.77x | 2.73x | -0.248 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 22.44 | 699.4 | 31.2x | 1.29x | 2.25x | -0.110 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 25.20 | 900.8 | 34.9x | 1.24x | 1.48x | -0.093 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 22.75 | 698.0 | 30.7x | 1.13x | 2.96x | -0.052 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 1.15 | 6.04 | 5.76x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 3.02 | 12.11 | 4.04x | n/a | n/a | n/a |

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

## nofib log-scale summary (`2026-11-13-post-wave10-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **7.03x** (log10 0.847); p10 5.03x, p50 6.87x, p90 9.68x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.47x |
| real | 7.06x |
| shootout | 10.0x |
| spectral | 7.17x |

Slowest: `k-nucleotide` (shootout) at 31.4x; fastest: `eff/S` (real) at 2.68x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
