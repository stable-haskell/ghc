<!-- SPDX-License-Identifier: Apache-2.0 -->
# Twelve draws of the gate invocation — 12 clean, and that establishes nothing

    PYTHONWARNINGS=error::ResourceWarning python3 -m unittest \
      tests.provenance.test_d9c_p0_slice2_stable_supervisor \
      tests.provenance.test_d9c_p0_slice2_parent_red_characterization

That is `Makefile:39` verbatim — the two modules in **one** process, which is
how the gate runs them and is why the single module alone (135 tests, OK) does
not reproduce anything.

    12 draws, 12 clean, 0 mode-1 firings, all rc=0

## Why this is not good news, stated before anyone reads it as good news

**The rule of three bounds the rate at ~3/12 = 25%.** The prior estimates for
mode 1 are ~12% at the gate and 2/8 = 25% in isolation. A 25% bound excludes
neither. This measurement is consistent with the failure being exactly as
frequent as it always was.

The sharper question — how surprised should we be — answers the same way:

    P(12 consecutive clean | p = 0.10)  = 0.282
    P(12 consecutive clean | p = 0.12)  = 0.216
    P(12 consecutive clean | p = 0.25)  = 0.032

At the gate's own prior rate, twelve clean draws happen **more than one time in
five**. That is not evidence of improvement. Only against the isolated 25%
figure is it even mildly surprising, and nothing was changed that would move it.

## This is the third time on this failure

`oracle/0003/evidence/2026-09-07-pid-marker-never-written/FINDING.md` records
two prior instances of reading a clean run of draws as an exclusion:

* **0/8** called "excluded" while carrying a 10% probability;
* **0/32** called "never reproduces in isolation" — until draw 5 of a later
  set reproduced it in isolation.

`b3a8b889` then wrote the rule down explicitly: *"What that does not establish
is zero."* These twelve draws are recorded so the number exists, and labelled
so it cannot be quoted as a fix.

## What did change

Nothing in `scripts/` or `tests/`. No fix was applied. The only new thing is
the mechanism in `FINDING.md`, which explains **why** the rate is what it is: a
thread race against the reaper drain loop, unordered by the test. A mechanism
is not a repair and does not move the rate.

## Retained

`draws/draw{1..12}.tail` (last 4 lines each) and `draws/draw{1..12}.exit`.
Full logs were not retained: 12 x ~140 test lines of `-v` output, none of which
differs from the tail in a way any later reader could use.
