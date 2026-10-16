# timer-delay fixture (Goal 0028; packaged JVM leg qualified 2026-10-16)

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

## QUALIFIED (packaged JVM leg, 2026-10-16; do NOT weaken the test)

High-level `threadDelay` links and runs via the flag-0 raw-delay
route (`rtsSupportsBoundThreads` lowers to 0; the retained
TimerManager arm links but never runs): SAME-jar outer run, exact
48B markers, empty stderr, exit 0, 17.2 s, stable inputs. NOT a full
TimerManager startup claim. Executed source `ffffa808` (pre-comment
bytes); code unchanged by qualification.

## Status

Packaged JVM leg qualified (`tests/e2e/test_packaged_haskell_timer.py`
installed leg, SAME-jar outer run). Native differential leg qualified
2026-10-16: 1/1, 1.54 s, exact 48B/empty/0 on the 170bd04a source
(comments-only delta vs JVM-executed ffffa808; code identical).
