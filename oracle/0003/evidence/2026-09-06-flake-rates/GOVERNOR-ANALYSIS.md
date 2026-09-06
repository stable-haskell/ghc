<!-- SPDX-License-Identifier: Apache-2.0 -->
# The two flaky gate tests need OPPOSITE fixes, and neither is a code bug

From the delegate's isolated measurement phase (`isolated.jsonl`, 58 runs).
Its own report and the under-load phase are still running; this records the
isolated split, which is already conclusive and changes the decision.

    test                fail/n    timeouts  assertions   seconds
    mkdir_race          10/30            0          10   2.6 - 3.0
    usagefile_drvpath    2/28            2           0   32.5 - 120.2

The failure KIND separates them completely, which is why the two were worth
measuring apart rather than as "three flaky tests".

## usagefile_drvpath — a timeout margin that is too thin

`timeout=120` at `test_phase0_ac6_check_unsoundness_recipe.py:127`, against an
observed range of **32.5s to 120.2s**. The maximum exceeds the limit. Both
failures are `TimeoutExpired`; no assertion ever failed. The nix evaluation
sometimes takes longer than the budget, and the budget is the only thing wrong.

## mkdir_race — a test that REQUIRES a race to manifest

This one is not a timeout and not a concurrency bug in shipped code. Read what
it asserts:

    hits = _race_unique_rsp_against_cleanup(mod, seconds=2.5)
    self.assertTrue(hits, "base helper must exhibit concurrent
                           unique_rsp_path failures")

It races for a fixed 2.5 seconds and asserts the race DID fire. It fails when
the nondeterminism it is hunting does not happen to occur inside that window.
All ten failures are `AssertionError`, every run takes 2.6-3.0s, and no run
timed out.

So the test is probabilistic by construction: it demands that a race
condition appear on demand. **A ~33% failure rate here means the race fired in
20 of 30 attempts, not that anything regressed.** Reading "mkdir_race is
flaky" as "the production helper has a race" gets it backwards -- the helper
IS meant to have that failure mode, and the test exists to witness it.

## Why this matters for the decision

The obvious remedy for a flaky gate is "raise the timeouts". Applied here it
would fix `usagefile_drvpath` and do **nothing** for `mkdir_race`, which never
times out. And the obvious remedy for `mkdir_race` -- a longer window or more
attempts, so the race has more chances to fire -- would do nothing for
`usagefile_drvpath`, whose problem is that its subprocess is genuinely slow.

One decision would have been wrong for one of them either way.

## Bounds

30 and 28 draws. `mkdir_race` at 10/30 is roughly a third, with a wide
interval; `usagefile_drvpath` at 2/28 is roughly a fourteenth and its interval
includes rates several times larger. Neither sample establishes a rate to a
useful precision, and 28 clean-ish draws certainly do not establish that
`usagefile_drvpath` is safe at 120s -- one run hit 120.2s, so the failure mode
is at the boundary rather than in the tail.

The third test named earlier, `test_hook_evaluation_fail_fast_on_resource_hold`,
does not appear in this phase; it passed 6/6 alone previously and failed only
under concurrent load, which is what the pending under-load phase is for.

## Not fixed here

Both remedies are changes to existing tests and belong to the operator. What
is established is that they are two different problems with two different
fixes, and that neither indicates a defect in shipped code.
