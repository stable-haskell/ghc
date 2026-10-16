# lone-delay fixture (Goal 0028; prep-only, OWED)

`Main.hs` (module Main) is a single-threaded `threadDelay` probe:
the ONLY thread blocks in one `threadDelay 50000` (50 ms), then
prints exactly `lone-delay:ok\n` (14B). By construction there is
NO `forkIO`, NO `MVar`, and NO clock read anywhere. Public
`Control.Concurrent` import only (`threadDelay :: Int -> IO ()`,
microseconds), same re-export precedent as the timer fixture.

There are no timing assertions (no lower/upper bounds, no clock
reads) and hence no predicates and no error labels: the ONLY
signal is completes-with-exact-bytes vs timeout.

## Question

The two-thread `timer-delay` fixture passes via scheduler-ingress
wakeups: while one thread sits in `threadDelay`, the other thread's
activity gives the scheduler a reason to run and deliver the timer
wakeup. A program whose ONLY thread blocks in `threadDelay` has no
such ingress. This probe decides whether that program still
completes -- i.e. whether the `Main.runIo` idle pump delivers the
lone delay wakeup on its own.

## Decision procedure

Run `tests/e2e/test_packaged_haskell_lone_delay.py` in a leased
qualification window (native legs plus the installed packaged JVM
leg). Native is expected to pass trivially; the JVM leg is the
experiment. Each leg requires exit 0, exactly 14 stdout bytes,
and empty stderr; the run wall limit is 120 s.

- PASS (JVM leg completes with the exact 14 bytes, empty stderr,
  exit 0): proves the lone delay wakeup is delivered without any
  scheduler-ingress help -- the `Main.runIo` idle pump question is
  answered "exists/sufficient" for this case. No lone-delay wakeup
  fix is owed; the next event-manager dependency is the already
  scoped fuller work (TimerManager startup claim, concurrent-timer
  and FD integration), not a pump.
- TIMEOUT (JVM leg hits the 120 s run wall with no marker): proves
  the current path cannot wake a thread whose only activity is a
  pending delay -- the scheduler-ingress wakeups that save the
  two-thread timer do not cover the lone case. The concrete next
  event-manager dependency is the `Main.runIo` idle pump:
  `runMainIO` must pump/wait for the pending delay instead of
  parking forever.

Any other outcome (wrong bytes, nonempty stderr, nonzero exit,
compile failure) proves NEITHER branch: it is a new defect to
triage on its own evidence, not a pump verdict.

## Status

QUALIFIED 4/4 2026-10-16 (native `-O0`/`-O1`, installed JVM
`-O1`, JVM `-O0` opt-in; exact 14B/empty/0; proof in
`out/lone-delay-bound-20261016/`). Verdict: PASS branch — the
`Main.runIo` idle pump delivers the lone delay wakeup. No timing
claim, no full TimerManager/bound-thread claim. A skip is NOT
acceptance.
