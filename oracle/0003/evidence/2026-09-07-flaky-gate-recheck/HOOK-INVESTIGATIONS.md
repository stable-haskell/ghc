<!-- SPDX-License-Identifier: Apache-2.0 -->
# Three UNRESOLVED hook investigations, explained by the same confound

`2026-09-06-hook-nix-load`, `-hook-during-make-ready` and
`-hook-phase0-overlap` each set out to reproduce one failure —
`"preflight subprocess timeout: ['nix','path-info',…]"` in
`test_hook_evaluation_fail_fast_on_resource_hold` — and each failed to, and
each was correctly recorded UNRESOLVED rather than rounded to "fine".

Committed 18:36, 19:09 and 19:17 on 2026-09-06. The ten orphaned busy-loops
were saturating all ten cores from roughly 07:20 that day until 01:35 the
next (`6d275c9f`). **All three ran inside that window.**

## Why they could not reproduce it, and it is structural

Each investigation worked by ADDING load and looking for the timeout:

    hook-nix-load           621 contention rows (619 path-info), 0 occurrences
    hook-during-make-ready  looping nix eval + path-info, 0/30
    hook-phase0-overlap     30 draws, 0/30 failures

**The baseline was already the loaded condition.** Ten busy-loops on ten cores
is at the ceiling; deliberate extra `nix` work could not create a contrast
against it. These are experiments whose control and treatment arms were the
same condition, which is the identical error the flake study made when it
called its saturated arm "isolated".

## What settles it

Re-measured on an idle machine, 2026-09-07:

    test_hook_evaluation_fail_fast_on_resource_hold   0/12 failures
                                                     0.5-0.6s per run

The test whose recorded failure was a subprocess TIMEOUT now completes in
about half a second. The phenomenon these three investigations chased is not
present on an unloaded machine.

## Verdict, and what it does not establish

The three UNRESOLVED verdicts were **correct when issued** — the investigators
could not reproduce it and refused to declare it absent, which is exactly
right, and one of them wrote a whole section titled *"Why this is UNRESOLVED
and not 'fine'"*. What was unavailable to them was the fact that their
baseline was not a baseline.

**They are now explained rather than reproduced.** No run of mine produced the
timeout either, so this is an explanation consistent with all the evidence and
not a demonstration. To demonstrate it, one would re-saturate the machine and
show the timeout returns — which is the experiment those three would have run
if anyone had known the load was there.

12 idle draws bound the rate at ~3/12 = 25% and establish nothing about zero.
The narrower claim is the one made: a test that failed by exceeding a
subprocess timeout now finishes two orders of magnitude inside it.
