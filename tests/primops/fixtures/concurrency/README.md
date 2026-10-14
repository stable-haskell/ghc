<!-- SPDX-License-Identifier: Apache-2.0 -->
# Concurrency (yield#) fixtures

`YieldPositive.hs` runs `yield#` in a bounded loop with an observable
counter: N iterations, one yield each, threading the count through the
yielded state token. The counter proves the continuation resumes with
live vars intact across every yield. `YieldPositiveMain.hs` drives it
with N = 1000; expected output is:

```text
1000
```

`YieldNegative.hs` records the boundary legs (`yieldZero`, `yieldOne`):
yield# is total, so there are no value-level failures — a zero-trip
loop yields nothing and returns 0, a one-trip loop yields once and
returns 1. `YieldNegativeMain.hs` drives both; expected output is:

```text
0
1
```

The fail-closed negatives for yield# (wrong arity, non-void state
lane) live in `ConcurrencyCheck` family mode, not here. The companion
mains are intended for native/JVM differential runs; the acceptance
values above are the native-oracle fingerprints (1000 / 0+1).

These fixtures were added as source only. They have not been compiled
or run here (BUILD policy: no GHC/FE runs in-slice).
