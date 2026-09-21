# I2-13 — observed spike-gate elapsed

`DEFAULT_SPIKE_TIMEOUT` is 1200 seconds (`scripts/run_spike_gates.py`).
Each row is one `nix develop --offline --command python3 scripts/run_spike_gates.py --only <spike>`
on infra3, 2026-09-21, warm host. `elapsed` is the monotonic interval around
that spike's `make`, not the nix startup.

| spike | elapsed | result |
| --- | --- | --- |
| classfile | 4.9s | pass |
| deadlock | 1.9s | pass |
| reachability | 46.7s | pass |
| stack | 6.3s | pass |
| storage | 37.3s | pass |
| ffi | 29.7s | make completed; artifact compare failed (below) |

FACT. The slowest gate in this run is reachability at 46.7s. 1200s is about
twenty-five times that. A correct spike finished in under a minute here, so
the constant still kills a hung make, and it is wide enough that this host's
cold-compiler variance (ffi's make was 23.7s wall on the first attempt and
29.7s on the second) does not make a correct spike red. The number was
unvalidated; it is now measured. Changing it is a separate decision.

FACT. The ffi compare failure is not a timeout. `sanitize_env` does not keep
`CC`. GNU make's built-in `CC` is `cc`, and `spikes/ffi/Makefile` sets
`CC ?= clang`, which does not override a `CC` make already defined. The fresh
toolchain line is `.../bin/cc`. The frozen `results/toolchain.txt` records
`.../bin/clang`, which is what `nix develop` exports (`CC=clang`) when the
child is not sanitized. The only differing lines are those three `cc`/`clang`
paths in `ffi-cases.txt` and `toolchain.txt`. Frozen artifacts were not edited.
`make check-report` does not run `spikes-build-check`.

The mismatch path used to return without printing `elapsed`. It now prints
`SPIKE ARTIFACT MISMATCH: ffi (elapsed=29.7s)`.
