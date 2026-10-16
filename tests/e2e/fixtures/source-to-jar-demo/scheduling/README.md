# scheduling fixture (Goal 0028, prep-only)

`Main.hs` (module Main) is a high-level deterministic scheduling demo:
`forkIO` + two-`MVar` gating + `threadDelay` on both threads, printing
exactly `sched:start\nsched:child\nsched:parent\nsched:done\n` (48B).

Every print boundary is MVar-gated, so the marker order is
construction-guaranteed: the child signals `printed` after printing
`sched:child`, and the parent takeMVars that signal before printing
`sched:parent`; the parent takeMVars `done` before the strictly-last
`sched:done`. No scheduling margin is load-bearing.

## Why `GHC.Internal` imports

The 207-doc bootlib snapshot has no `Control.Concurrent` / `GHC.Conc`
document, so a user `Main` (exported fresh and linked against the
snapshot only) cannot import them. The fixture imports the proven
providers instead: `forkIO` from `GHC.Internal.Conc.Sync`,
`threadDelay` from `GHC.Internal.Conc.IO`, `MVar` ops from
`GHC.Internal.MVar`. Same semantics, snapshot-resolvable.

## Status

Source-complete, qualification-owed: packaged build, `java -jar`
run, and native differential all run in the integrator's leased
window (`tests/e2e/test_packaged_haskell_scheduling.py`). The delays
only exercise `threadDelay` on both threads; nothing timing is asserted.
