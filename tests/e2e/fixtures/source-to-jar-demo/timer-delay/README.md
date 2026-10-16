# timer-delay fixture (Goal 0028, prep-only)

`Main.hs` (module Main) is a high-level deterministic timer demo:
`forkIO` + two-`MVar` gating plus `threadDelay` on both threads,
printing exactly
`timer:start\ntimer:child\ntimer:parent\ntimer:done\n` (48B).

Every print boundary is MVar-gated, so the marker order is
construction-guaranteed: the child signals `printed` after printing
`timer:child`, and the parent takeMVars that signal before printing
`timer:parent`; the parent takeMVars `done` before the strictly-last
`timer:done`. The `threadDelay 1000` calls (1ms each, parent and
child) exercise the timer path but gate nothing -- no timing
assumption is load-bearing anywhere.

Public `Control.Concurrent` imports only (`threadDelay ::
Int -> IO ()`, microseconds), same re-export precedent as the
scheduling fixture.

## KNOWN-CURRENT-STATUS (do NOT weaken the test)

High-level `threadDelay` is unlinkable in the current backend:
`TimerManager` needs the refused foreign op `getMonotonicNSec` (a
recorded genuine gap). This fixture and
`tests/e2e/test_packaged_haskell_timer.py` are the true acceptance
and stay as written; they link and pass once the runtime slice
lands. No xfail, no skip encodes this status.

## Status

Source-complete, qualification-owed: packaged build, `java -jar`
run, and native differential all run in the integrator's leased
window (`tests/e2e/test_packaged_haskell_timer.py`).
