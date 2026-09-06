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

## Completed picture, including the under-load phase

    phase        test                fail/n   timeout  assert   seconds
    isolated     hook_fail_fast       30/30         0       0   0.3 - 0.5   <-- ARTIFACT
    isolated     mkdir_race           10/30         0      10   2.6 - 3.0
    isolated     usagefile_drvpath     2/30         2       0   32.5 - 120.2
    hook re-run  hook_fail_fast        0/30         0       0   0.8 - 6.1
    under load   mkdir_race            8/30         0       8   2.6 - 2.9
    under load   usagefile_drvpath     0/3          0       0   70.3 - 94.2

### The 30/30 is an artifact and must not be read as a finding

Those runs failed with `AttributeError` out of
`unittest.loader._FailedTest`, in 0.3-0.5 seconds, having executed nothing.
The delegate had addressed the test as
`D9cExecutionPreflightHookTests.test_hook_evaluation_fail_fast_on_resource_hold`
and the class is actually `D9cExecutionPreflightEnvPropagationTests`. The
loader could not find it and reported an error thirty times.

It caught this itself and re-ran into `isolated-hook.jsonl`, where the same
test is **0/30**, matching the 6/6 measured earlier by hand. So the hook test
does not flake in isolation at all; it failed once inside a full `make ready`
under contention.

This is the wrong-target class one level up from a mutation anchor: a run that
addresses something that does not exist produces a confident-looking table of
thirty identical results. The 0.3-second runtime is the tell -- the test takes
0.8-6.1s when it actually runs.

### Load is not the driver for either remaining test

`mkdir_race`: 10/30 isolated versus 8/30 under load. The race fires or it does
not, and CPU contention barely moves it -- consistent with a test that demands
nondeterminism inside a fixed 2.5s window.

`usagefile_drvpath`: **faster** under load (70.3-94.2s) than its isolated
maximum (120.2s). So contention is not what pushes it past 120s either. The
plausible driver is nix store state -- a cold evaluation costs more than a warm
one -- which is a property of the machine's cache, not of the gate's
parallelism. Only 3 under-load runs so far; that bounds nothing.

### What this changes

Nothing about the two remedies, which remain opposite and remain the
operator's. It does remove a third item: the hook test needs no fix, because
in 36 isolated runs across two independent measurements it has never failed.
Its single observed failure was inside a loaded `make ready`, and the
under-load evidence here says contention does not reproduce it -- so that one
is UNRESOLVED rather than fixed or dismissed, and one observation is not a
rate.

## Checked against source, and it corrects me

The delegate's full report lands beside this. Its load-bearing claims, verified:

    mkdir_race named in the Makefile        0 mentions   -> NOT in `make ready`
    usagefile module named in the Makefile  1 mention    -> IS in the gate
    mkdir_race's `join(timeout=5)`          a THREAD join, line 102; no subprocess
    usagefile passing draws                 n=28, median 85.2s, MAX 118.6s
    usagefile failures                      120.2s, 120.2s

**My framing was wrong on the point that matters most.** I wrote that three
flaky tests make `make ready` unreliable. `mkdir_race` is not a member of that
gate — its module is named nowhere in the Makefile — so it cannot have caused
a `make ready` failure. It is a real probabilistic test and worth fixing, but
it is not the gate's problem.

**And the usagefile finding is stronger than I put it.** I said the maximum
observed run exceeds the budget. The sharper statement: a PASSING draw took
118.6s against a 120s limit, with a median of 85.2s. The budget does not sit in
the tail of the distribution, it sits *inside* it. Failures are the expected
behaviour of that budget, not an anomaly.

**The under-load null is correctly refused.** `usagefile` was 0/30 under load
and *faster* — median 71s against 85s isolated. That does not say load is safe;
it says the load applied was the wrong kind. A looping `make adapter-tests` is
CPU-heavy Python and does not contend for the nix daemon or the eval cache,
which is what this test actually waits on. The delegate says so itself rather
than banking the zero.

**And the hook test stays UNRESOLVED, correctly.** 0/30 isolated and 0/30 under
load, which reproduces the earlier 0/6 but does NOT reproduce the original
failure, because that one happened inside a full `make ready` — nix evals,
provenance modules and spikes — not a Python-suite loop. The test genuinely can
fail that way: it shells out to `nix-store -q` and `nix path-info` under a
shared 30s preflight deadline before its resource mock is reached. What would
settle it is 30 runs concurrent with other nix work. Combined 0/60 still bounds
the rate only at about 5%.

So of the three, exactly **one** is in the gate and has a diagnosed cause.
