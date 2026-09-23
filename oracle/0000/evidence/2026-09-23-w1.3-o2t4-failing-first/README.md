# O2T-4 — MVar value published before FULL

**WP:** W1.3 MVar (RTS)  
**Base tip (before):** `88714cfa`  
**Defect:** `tryPut`/`put` published `FULL` via CAS then wrote `value`. A racing
`tryTake`/`take` could `CAS(FULL→EMPTY)` and CONTINUE with `r[0]==null`.

## Stated sample

`N=200000` (W1.2 verdict band ~3–13/200000 on a milder probe). This probe
uses concurrent `tryPut` + spinning `tryTake` and is more sensitive.

FN note: historical ≥3/200000 ⇒ P(miss in one N) ≤ e^{−3} ≈ 0.05; tip requires 0.

## Failing-first (unfixed `MVar` at `88714cfa`)

```
O2T-4 nullContinues=2301/200000 elapsed_ms=218417
```

See `before.log`.

## After fix (value then `STATE.setRelease(FULL)` under `RtsLock`)

```
O2T-4 nullContinues=0/200000 elapsed_ms=432267
O2T-4 nullContinues=0/200000 elapsed_ms=264491   # second run
```

See `after.log` / `after2.log`.

## Driver

`O2T4Drive.java` + `MVarCheck.o2t4NullTakes`. Rebuild RTS before measuring:
`make rts-build-fast rts-test-build-fast`.
