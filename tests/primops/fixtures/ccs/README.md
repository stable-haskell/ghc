# SPDX-License-Identifier: Apache-2.0
# CCS fixtures (Goal 0024 P5, C6 implementable: getCCSOf# + clearCCS#)

## Files

- `CcsOfSlice.hs`: `getCCSOf#` raw call + null check. Applying to `error`
  and observing `1` proves null + nonforcing (forcing would explode).
- `CcsOfNativeMain.hs`: prints `1` for the null token (`1\n` at O0/O1).
- `CcsOfExec.hs`: JVM-leg `entry :: Int# -> Int#` over a self-loop bottom
  (forcing hangs, never `1`).
- `CcsClearSlice.hs`: `clearCCS#` transparent apply + `42` value case.
- `CcsClearNativeMain.hs`: prints `42` (`42\n` at O0/O1).
- `CcsClearExec.hs`: JVM-leg `entry` unboxing `42#` through the edge.
- This README.

## Native differential (non-profiling GHC oracle)

- `getCCSOf x == nullPtr` for every `x` (bottom, thunk, `error`, unlifted
  dummy): value observable is the null `Addr#` token; downstream
  `whoCreated`/`ccsToStrings` yield `[]`. No profiling stack fabricated.
- `clearCCS m == m` (value + exception observables): entering `m`,
  delivering its single lifted result unchanged, propagating its
  exceptions/divergence/blocking/async unchanged; no CCS state touched.
  Value case prints `42`; exception case (`error`) throws identically on
  both legs (proven by `CcsClearCheck` raised-identity exec, not by the
  printing driver, which would crash on either leg).

## Status (this slice)

- Haskell fixtures: delivered for future differential runs; NOT compiled
  here (no GHC per slice evidence policy).
- Runnable proof now: `CcsOfCheck`/`CcsClearCheck` family modes (narrow
  `javac` + `java` against parent jars + worktree family sources).
  Registered modes are the failing-first reds (unsupported primop
  pre-wiring).
