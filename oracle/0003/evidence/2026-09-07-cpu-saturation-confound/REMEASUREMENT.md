<!-- SPDX-License-Identifier: Apache-2.0 -->
# Re-measured on an idle machine — the UNRESOLVED causation, resolved in part

`FINDING.md` recorded the confound as established and the CAUSATION as
UNRESOLVED, with a falsifiable prediction: *"at load ~0 the median falls well
below 85.4 s and 0/28 time out; if it stays near 85 s the 120 s limit is
genuinely marginal."*

The machine is now idle (load 3.4, **0 runnable processes**), so it was tested.

## Measured

    idle                n=12   min  1.08s   median  1.11s   max  1.33s   0 fail
    under 10 hogs       n=6    min  7.69s   median  9.34s   max 21.99s
    recorded 2026-09-06        min 32.5s    median 85.4s    max 120.2s   2/28 timed out

The idle and recorded distributions **do not overlap at all**: the idle
maximum, 1.33 s, is 24× below the recorded minimum.

## The prediction held, and the rival explanation is refuted

A warm nix eval cache was the obvious alternative — repeated evals are cheap.
It does not fit: the recorded run took 28–30 draws, so its cache was warm by
draw two, and it still never dropped below 32.5 s. My twelve draws are
uniformly ~1.1 s including the first.

The control settles the mechanism directly. Ten deliberate busy-loops, PIDs
captured explicitly and verified dead afterwards (the original spike's
`jobs -p` cleanup is what failed and left them running for 18 hours), moved
the median from **1.11 s to 9.34 s — 8.4× on demand.**

## What this does NOT establish, stated because the gap is real

**8.4× is not 77×.** Reproduced contention accounts for roughly an eighth of
the recorded slowdown. The remainder is unexplained, and candidate causes were
not tested: the recorded draws ran inside a full suite rather than in
isolation; the machine also carried nix builds and two review agents; and it
had been saturated for eighteen hours rather than three seconds.

So the honest statement is: **CPU contention is a confirmed contributing
cause, not the whole explanation.** The earlier document's UNRESOLVED is
downgraded, not discharged.

## What it does establish, and it decides §8

The 120 s budget was set against a distribution that **cannot be reproduced on
a healthy machine**. On the current measurement the true median is ~1.1 s, so
the deadline carries about 100× headroom rather than being "marginal", and the
2/28 timeouts were an artifact of the environment rather than a property of
the check.

**Consequence for the flake study:** its central comparison — *"isolated:
2/28 timed out; under adapter-tests load: 0/30, and FASTER, median 71 s"* —
compared two contended populations and called one of them isolated. The
anomaly it recorded without flagging (more load, faster) is explained: neither
arm was a baseline.

Any conclusion drawn from those wall-clock numbers should be re-derived. The
correctness results in that study are unaffected: exit codes and verdicts do
not depend on load.
