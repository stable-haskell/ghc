# scheduling fixture (Goal 0028, prep-only)

`Main.hs` (module Main) is a high-level deterministic scheduling demo:
`forkIO` + two-`MVar` gating (the parent blocks in `takeMVar` until
the child hands off), printing exactly
`sched:start\nsched:child\nsched:parent\nsched:done\n` (48B).

Every print boundary is MVar-gated, so the marker order is
construction-guaranteed: the child signals `printed` after printing
`sched:child`, and the parent takeMVars that signal before printing
`sched:parent`; the parent takeMVars `done` before the strictly-last
`sched:done`. No scheduling margin is load-bearing.

## Why public `Control.Concurrent` imports

Re-export modules need no snapshot document of their own: GHC
elaborates them to defining-module Ids before JSTG export (the
`Prelude` precedent -- no `Prelude` doc, Hello still links). The
fixture therefore uses the public API, which resolves identically to
present defining docs: `forkIO` is defined in
`GHC.Internal.Conc.Sync`, `MVar` + ops in `GHC.Internal.MVar`
(`Control.Concurrent` re-exports them via `GHC.Conc` /
`GHC.Internal.Control.Concurrent.MVar`). No narrowed source API.

No `threadDelay`: high-level delay is unlinkable in the current
backend (`TimerManager` needs the refused foreign op
`getMonotonicNSec`, a recorded genuine gap) -- timer support is a
separate product slice. Nothing timing is asserted.

## Status

Source-complete, qualification-owed: packaged build, `java -jar`
run, and native differential all run in the integrator's leased
window (`tests/e2e/test_packaged_haskell_scheduling.py`).
