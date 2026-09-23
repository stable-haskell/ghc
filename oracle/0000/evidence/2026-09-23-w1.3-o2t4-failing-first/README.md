<!-- SPDX-License-Identifier: Apache-2.0 -->
# O2T-4 / CC-1 — MVar under RtsLock (W1.3)

**WP:** W1.3 MVar (RTS) / fix tip  
**Base tip (before):** `88714cfa`  
**Defect (O2T-4):** unlocked `tryPut`/`put` published `FULL` then wrote `value`; a
racing `tryTake` could CONTINUE with `r[0]==null`.

## O2T-4 — failing-first (unfixed at `88714cfa`)

```
O2T-4 nullContinues=2301/200000 elapsed_ms=218417
```

See `before.log`. After fix under `RtsLock`: `0/200000` (see `after.log` /
`after2.log`). Fix tip gate uses **N=20000** with progress prints (MR-6); under
the lock, in-lock value-before-FULL store order is **unobservable** to concurrent
tryTake (same monitor) — the permanent gate is **null-CONTINUE=0**, not a
store-order litmus (MR-5).

## CC-1 — failing-first (MR-7)

N-putter × N-taker value conservation was red at base (reviewer probe / R3-1:
put to a blocked taker left FULL). Tip + fix tip: permanent
`nxnTwoCapValueConservation` in `MVarCheck` (two capabilities, real threads).

## Driver

`O2T4Drive.java` + `MVarCheck.o2t4NullTakes`. Rebuild RTS before measuring:
`make rts-build-fast rts-test-build-fast`.
