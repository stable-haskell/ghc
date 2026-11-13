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
| `2026-11-13-post-wave11-darwin3` | 2026-11-13T08:56:32Z | `33d78098a` | Post-Wave-11 silent host (darwin-3: scalar $direct + tableswitch/lookupswitch + single-cast readFields + Base Int intrinsics + zero-box BigNat/Stein GCD/D&C show + FFM critical(false) + flat ContinuationCapture + flat 1-2 Pap/Apply + CompactObjectHeaders) | 35 | 11.7x | 1.067 | 15.2x |
| `2026-11-13-post-wave12-darwin3` | 2026-11-13T11:57:55Z | `549703040` | Post-Wave-12 (darwin-3: ParallelGC/ZGC/Graal25 matrix + FFM critical(true) heap ByteArray + alloc-charge coalescing/nursery + local fuel/cold outlining/multi-join/Info directEntry + slim Con/CHARLIKE/INTLIKE + BigNat Montgomery powMod + thin native launcher) | 35 | 15.0x | 1.175 | 11.9x |
## Host provenance

- `2026-11-12-post-wave5-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=8.64, **[NOISY-HOST]**
- `2026-11-12-post-wave6-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.34, **[NOISY-HOST]**
- `2026-11-12-post-wave7-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=2.97
- `2026-11-12-post-wave8-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=9.00, **[NOISY-HOST]**
- `2026-11-12-post-wave9-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=12.72, **[NOISY-HOST]**
- `2026-11-13-post-wave10-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=7.90
- `2026-11-13-post-wave11-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=6.38
- `2026-11-13-post-wave12-darwin3`: host `aarch64-darwin-3`, ncpu=8, max_loadavg_1m=5.77


## Longitudinal trend (log10 geomean)

```mermaid
xychart-beta
    title "JVM/Native geomean ratio trend (log10; parity = 0.0)"
    x-axis ["2026-11-09-pre-wave1", "2026-11-10-post-wave2", "2026-11-10-post-wave3", "2026-11-11-post-wave4", "2026-11-11-post-wave5", "2026-11-12-post-wave5-darwin3", "2026-11-12-post-wave6-darwin3", "2026-11-12-post-wave7-darwin3", "2026-11-12-post-wave8-darwin3", "2026-11-12-post-wave9-darwin3", "2026-11-13-post-wave10-darwin3", "2026-11-13-post-wave11-darwin3", "2026-11-13-post-wave12-darwin3"]
    y-axis "log10(JVM/Native)" 1.0 --> 2.5
    line [1.832, 1.754, 1.684, 1.702, 1.708, 1.393, 1.393, 1.269, 1.217, 1.243, 1.097, 1.067, 1.175]
    line [1.603, 1.428, 1.572, 1.521, 1.548, 1.284, 1.302, 1.248, 1.255, 1.296, 1.165, 1.181, 1.077]
```
_Lines in order: 1=warm-jit, 2=cold-e2e._

## Executive summary

Warm-jit JVM/Native geomean ratio: 67.9x → 15.0x (4.54x ratio improvement, log10 Δ -0.657). (`2026-11-09-pre-wave1` @ `d860ad7db` → `2026-11-13-post-wave12-darwin3` @ `549703040`). Ratio gain (×) = `pre_ratio / post_ratio`; JVM time speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell table; the two differ when the native baseline shifts).

## Log-scale cell chart (warm ratios; ○ pre, ● post)

```
parity 1x at `|`; ticks: 1.00x 2.00x 5.00x 10.0x 20.0x 50.0x 100x 500x 1000x 2000x
                                  |1.00x2.00x5.00x10.0x20.0x50.0x100x500x1000x
bignum-arith-show:arith            ||-----------------------------------●--------○----------|     526x →     137x (ratio gain 3.85x, JVM time 4.02x)
bignum-arith-show:show             ||--------------------------●--------○-------------------|     145x →    44.6x (ratio gain 3.25x, JVM time 7.63x)
higher-order-pap:opaque-pap        ||-------------------------●-----○-----------------------|    79.3x →    34.3x (ratio gain 2.31x, JVM time 2.38x)
bytearray-compare-copy:last-diff   ||------------------------●-○----------------------------|    40.1x →    33.0x (ratio gain 1.21x, JVM time 1.99x)
bytearray-compare-copy:first-diff  ||------------------------●○-----------------------------|    34.6x →    32.4x (ratio gain 1.07x, JVM time 2.86x)
bytearray-compare-copy:eq          ||------------------------●---------○--------------------|     123x →    32.3x (ratio gain 3.82x, JVM time 3.41x)
exception-catch-unwind:async       ||------------------------●-----------------○------------|     399x →    32.2x (ratio gain 12.37x, JVM time 13.81x)
bytearray-compare-copy:copy        ||------------------------●-○----------------------------|    43.2x →    30.6x (ratio gain 1.42x, JVM time 1.85x)
exception-catch-unwind:cancel-O0   ||-----------------------●---------------------○---------|     604x →    26.2x (ratio gain 23.00x, JVM time 27.98x)
exception-catch-unwind:sync        ||----------------------●------○-------------------------|    60.9x →    24.4x (ratio gain 2.50x, JVM time 4.36x)
addr-scan-copy:default             ||----------------------●---○----------------------------|    41.1x →    24.1x (ratio gain 1.71x, JVM time 1.58x)
higher-order-pap:fusion            ||---------------------●----○----------------------------|    41.2x →    21.4x (ratio gain 1.93x, JVM time 1.19x)
thunk-sieve:default                ||---------------------●--------○------------------------|    70.5x →    20.3x (ratio gain 3.47x, JVM time 2.66x)
tak:default                        ||---------------------●-------○-------------------------|    60.7x →    19.6x (ratio gain 3.09x, JVM time 1.45x)
bytestring-builder-binary:default  ||--------------------●--------○-------------------------|    61.4x →    19.3x (ratio gain 3.18x, JVM time 3.37x)
ffi-downcall-upcall:foreignptr-finalize ||--------------------●----------------------○-----------|     413x →    18.6x (ratio gain 22.18x, JVM time 9.32x)
tail-sum:integer-tail              ||--------------------●---○------------------------------|    33.4x →    17.8x (ratio gain 1.87x, JVM time 2.95x)
word-bitops:wrapper                ||-------------------●--------○--------------------------|    53.9x →    16.4x (ratio gain 3.28x, JVM time 3.53x)
ffi-downcall-upcall:unsafe-downcall ||-------------------●----------------------○------------|     373x →    16.1x (ratio gain 23.22x, JVM time 18.17x)
integer-divmod:default             ||-------------------●-----------○-----------------------|    79.9x →    15.1x (ratio gain 5.29x, JVM time 6.61x)
word-bitops:direct                 ||------------------●-------○----------------------------|    39.3x →    14.5x (ratio gain 2.72x, JVM time 2.76x)
rb-tree-map:default                ||------------------●--○---------------------------------|    20.0x →    13.2x (ratio gain 1.52x, JVM time 2.43x)
tail-sum:int64                     ||-----------------●------○------------------------------|    29.9x →    12.7x (ratio gain 2.36x, JVM time 2.72x)
carry-overflow:default             ||-----------------●---------○---------------------------|    48.0x →    12.4x (ratio gain 3.86x, JVM time 7.02x)
atomic-primops-cas:default         ||-----------------●-----○-------------------------------|    29.4x →    12.2x (ratio gain 2.42x, JVM time 2.90x)
json-parse-render:default          ||-----------------●--------○----------------------------|    41.2x →    11.4x (ratio gain 3.61x, JVM time 4.02x)
mvar-pingpong:default              ||---------------●---------------------------------------|      n/a →    9.18x (ratio gain n/a, JVM time n/a)
nqueens:default                    ||---------------●------○--------------------------------|    22.8x →    9.00x (ratio gain 2.53x, JVM time 3.35x)
stm-contended-bank:default         ||---------------●-------------○-------------------------|    63.6x →    8.63x (ratio gain 7.37x, JVM time 6.68x)
ffi-downcall-upcall:callback       ||-------------●----○------------------------------------|    13.0x →    6.87x (ratio gain 1.90x, JVM time 2.03x)
thread-enumerate:default           ||-------------●----------------------------------○------|     862x →    6.75x (ratio gain 127.62x, JVM time 43.29x)
fib:default                        ||------------●---------○--------------------------------|    25.3x →    5.75x (ratio gain 4.40x, JVM time 3.13x)
thread-ring:default                ||----------●--------------------------------------------|      n/a →    4.78x (ratio gain n/a, JVM time n/a)
ffi-downcall-upcall:safe-downcall  ||-----●-------------------------○-----------------------|    85.4x →    2.34x (ratio gain 36.51x, JVM time 16.29x)
collatz:default                    |●---------------○---------------------------------------|    9.10x →    0.63x (ratio gain 14.45x, JVM time 7.76x)
bignum-arith-show:sentinel-t22671  ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
compile-module-graph:default       ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:backend         ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
self-compile-hello:source_composite ||-------------------------------------------------------|      n/a →      n/a (ratio gain n/a, JVM time n/a)
```

## Per-cell log10 comparison (mermaid)

```mermaid
xychart-beta
    title "Per-cell log10(JVM/Native) warm: 2026-11-09-pre-wave1 vs 2026-11-13-post-wave12-darwin3"
    x-axis ["addr-scan-copy", "atomic-primops-cas", "bignum-arith-show:arith", "bignum-arith-show:show", "bytearray-compare-copy:copy", "bytearray-compare-copy:eq", "bytearray-compare-copy:first-diff", "bytearray-compare-copy:last-diff", "bytestring-builder-binary", "carry-overflow", "collatz", "exception-catch-unwind:async", "exception-catch-unwind:cancel-O0", "exception-catch-unwind:sync", "ffi-downcall-upcall:callback", "ffi-downcall-upcall:foreignptr-finalize", "ffi-downcall-upcall:safe-downcall", "ffi-downcall-upcall:unsafe-downcall", "fib", "higher-order-pap:fusion", "higher-order-pap:opaque-pap", "integer-divmod", "json-parse-render", "nqueens", "rb-tree-map", "stm-contended-bank", "tail-sum:int64", "tail-sum:integer-tail", "tak", "thread-enumerate", "thunk-sieve", "word-bitops:direct", "word-bitops:wrapper"]
    y-axis "log10 ratio" -1 --> 3
    bar [1.613, 1.468, 2.721, 2.161, 1.636, 2.091, 1.539, 1.604, 1.788, 1.681, 0.959, 2.600, 2.781, 1.784, 1.115, 2.616, 1.932, 2.572, 1.404, 1.615, 1.899, 1.903, 1.615, 1.357, 1.302, 1.804, 1.475, 1.523, 1.783, 2.935, 1.848, 1.595, 1.731]
    bar [1.381, 1.085, 2.135, 1.649, 1.485, 1.509, 1.510, 1.519, 1.285, 1.094, -0.201, 1.508, 1.419, 1.387, 0.837, 1.270, 0.369, 1.206, 0.760, 1.330, 1.535, 1.179, 1.057, 0.954, 1.121, 0.936, 1.103, 1.250, 1.293, 0.829, 1.308, 1.160, 1.215]
```

_Unpaired/unresolved cells excluded from the chart (6): `bignum-arith-show:sentinel-t22671`, `compile-module-graph:default`, `mvar-pingpong:default`, `self-compile-hello:backend`, `self-compile-hello:source_composite`, `thread-ring:default`._

## Per-cell comparison (pre → post)

| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) | log10 Δ |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `thread-enumerate:default` | 6.86 | 5,411.2 | 862x | 18.51 | 125.0 | 6.75x | 127.62x | 43.29x | -2.106 |
| `ffi-downcall-upcall:safe-downcall` | 0.260 | 23.50 | 85.4x | 0.616 | 1.44 | 2.34x | 36.51x | 16.29x | -1.562 |
| `ffi-downcall-upcall:unsafe-downcall` | 0.062 | 24.55 | 373x | 0.103 | 1.35 | 16.1x | 23.22x | 18.17x | -1.366 |
| `exception-catch-unwind:cancel-O0` | 1.34 | 886.3 | 604x | 1.21 | 31.67 | 26.2x | 23.00x | 27.98x | -1.362 |
| `ffi-downcall-upcall:foreignptr-finalize` | 0.038 | 15.14 | 413x | 0.109 | 1.62 | 18.6x | 22.18x | 9.32x | -1.346 |
| `collatz:default` | 3.12 | 27.52 | 9.10x | 5.63 | 3.55 | 0.63x | 14.45x | 7.76x | -1.160 |
| `exception-catch-unwind:async` | 0.805 | 273.1 | 399x | 0.614 | 19.77 | 32.2x | 12.37x | 13.81x | -1.092 |
| `stm-contended-bank:default` | 0.339 | 24.21 | 63.6x | 0.420 | 3.62 | 8.63x | 7.37x | 6.68x | -0.868 |
| `integer-divmod:default` | 1.73 | 135.8 | 79.9x | 1.36 | 20.54 | 15.1x | 5.29x | 6.61x | -0.724 |
| `fib:default` | 0.723 | 17.63 | 25.3x | 0.969 | 5.63 | 5.75x | 4.40x | 3.13x | -0.644 |
| `carry-overflow:default` | 21.75 | 973.7 | 48.0x | 11.17 | 138.7 | 12.4x | 3.86x | 7.02x | -0.587 |
| `bignum-arith-show:arith` | 0.006 | 3.58 | 526x | 0.007 | 0.893 | 137x | 3.85x | 4.02x | -0.585 |
| `bytearray-compare-copy:eq` | 22.50 | 2,465.9 | 123x | 22.38 | 723.0 | 32.3x | 3.82x | 3.41x | -0.582 |
| `json-parse-render:default` | 337.2 | 15,490.2 | 41.2x | 337.6 | 3,850.8 | 11.4x | 3.61x | 4.02x | -0.558 |
| `thunk-sieve:default` | 0.973 | 72.14 | 70.5x | 1.34 | 27.14 | 20.3x | 3.47x | 2.66x | -0.540 |
| `word-bitops:wrapper` | 33.19 | 1,889.5 | 53.9x | 32.62 | 535.5 | 16.4x | 3.28x | 3.53x | -0.516 |
| `bignum-arith-show:show` | 0.036 | 5.87 | 145x | 0.017 | 0.769 | 44.6x | 3.25x | 7.63x | -0.512 |
| `bytestring-builder-binary:default` | 9.59 | 570.6 | 61.4x | 8.78 | 169.3 | 19.3x | 3.18x | 3.37x | -0.503 |
| `tak:default` | 0.081 | 4.55 | 60.7x | 0.170 | 3.15 | 19.6x | 3.09x | 1.45x | -0.490 |
| `word-bitops:direct` | 18.32 | 791.4 | 39.3x | 19.80 | 286.4 | 14.5x | 2.72x | 2.76x | -0.434 |
| `nqueens:default` | 10.50 | 248.6 | 22.8x | 8.25 | 74.27 | 9.00x | 2.53x | 3.35x | -0.403 |
| `exception-catch-unwind:sync` | 10.27 | 630.1 | 60.9x | 5.93 | 144.6 | 24.4x | 2.50x | 4.36x | -0.397 |
| `atomic-primops-cas:default` | 0.985 | 26.75 | 29.4x | 0.758 | 9.23 | 12.2x | 2.42x | 2.90x | -0.383 |
| `tail-sum:int64` | 4.21 | 125.0 | 29.9x | 3.62 | 45.87 | 12.7x | 2.36x | 2.72x | -0.372 |
| `higher-order-pap:opaque-pap` | 0.322 | 27.29 | 79.3x | 0.335 | 11.46 | 34.3x | 2.31x | 2.38x | -0.364 |
| `higher-order-pap:fusion` | 0.254 | 10.51 | 41.2x | 0.379 | 8.87 | 21.4x | 1.93x | 1.19x | -0.285 |
| `ffi-downcall-upcall:callback` | 1.82 | 25.57 | 13.0x | 1.83 | 12.61 | 6.87x | 1.90x | 2.03x | -0.278 |
| `tail-sum:integer-tail` | 12.46 | 476.7 | 33.4x | 9.07 | 161.4 | 17.8x | 1.87x | 2.95x | -0.273 |
| `addr-scan-copy:default` | 15.41 | 591.0 | 41.1x | 15.59 | 374.9 | 24.1x | 1.71x | 1.58x | -0.232 |
| `rb-tree-map:default` | 5.74 | 109.4 | 20.0x | 3.40 | 44.95 | 13.2x | 1.52x | 2.43x | -0.181 |
| `bytearray-compare-copy:copy` | 33.31 | 1,334.3 | 43.2x | 23.56 | 720.1 | 30.6x | 1.42x | 1.85x | -0.151 |
| `bytearray-compare-copy:last-diff` | 37.74 | 1,574.4 | 40.1x | 23.97 | 792.3 | 33.0x | 1.21x | 1.99x | -0.085 |
| `bytearray-compare-copy:first-diff` | 53.44 | 2,063.8 | 34.6x | 22.34 | 722.8 | 32.4x | 1.07x | 2.86x | -0.029 |
| `bignum-arith-show:sentinel-t22671` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `compile-module-graph:default` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `mvar-pingpong:default` | n/a | n/a | n/a | 0.754 | 6.93 | 9.18x | n/a | n/a | n/a |
| `self-compile-hello:backend` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `self-compile-hello:source_composite` | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a | n/a |
| `thread-ring:default` | n/a | n/a | n/a | 2.74 | 13.11 | 4.78x | n/a | n/a | n/a |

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

## nofib log-scale summary (`2026-11-13-post-wave11-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **6.81x** (log10 0.833); p10 4.89x, p50 6.80x, p90 9.12x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.68x |
| real | 7.16x |
| shootout | 9.13x |
| spectral | 6.69x |

Slowest: `k-nucleotide` (shootout) at 33.2x; fastest: `eff/S` (real) at 2.80x.

## nofib log-scale summary (`2026-11-13-post-wave12-darwin3`)

114/118 benchmarks `ok (byte-identical)`; failed/oracle-mismatched benchmarks are excluded, never averaged in.

Geomean JVM/Native: **6.81x** (log10 0.833); p10 4.38x, p50 6.86x, p90 9.70x.

| Category | Geomean |
| --- | --- |
| imaginary | 5.61x |
| real | 7.81x |
| shootout | 9.07x |
| spectral | 6.40x |

Slowest: `k-nucleotide` (shootout) at 25.9x; fastest: `eff/S` (real) at 2.51x.

## Method

- Warm cells: paired geometric mean `JVM ms / native ms` with block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: fresh-process medians.
- `Ratio gain (×)` = `pre_ratio / post_ratio`; `JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ when the native baseline shifts between runs.
- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells are excluded from every mean and log computation.
- Chart scale is `log10` (`docs/reports/perf-history.json`, `schema_version=1`).
