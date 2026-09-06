<!-- SPDX-License-Identifier: Apache-2.0 -->
# The gate flake, measured in the condition it fires in: 25%

Four sightings of `test_identity_verification_failure_enriches_exact_proc` had
accumulated — round 18's, and three of mine — each dismissed after an isolated
re-run passed. §12a recorded the pattern and said the isolated draws "do not
bound the rate in the condition where it actually fires".

That condition was then measured: **eight consecutive `make check-report`
runs**, nothing else dispatched against them.

    run 1   rc=2   d9c-attribution-probe-check
    runs 2-7 rc=0
    run 8   rc=2   d9c-attribution-probe-check
    ------------------------------------------
    8 runs, 2 RED = 25%

Both failures are the **same test**, confirmed from each run's own log.

## Against the isolated measurements

    the test alone                    0 / 32 draws
    its whole check alone             0 /  6 runs
    a full check-report run           2 /  8 runs      <-- 25%

So it is **not** "intermittent and hard to catch". It is reproducible at
roughly one run in four in the full gate, and has never once reproduced
outside it. That is a much sharper statement than four scattered sightings
supported, and it points at interaction with the other sixteen checks rather
than at anything in the test.

## What this means for every "check-report 17/17" in this goal

A green gate run is roughly a 3-in-4 event on a healthy tree. Every commit
message in this goal citing `17/17` — including all of mine — was reporting a
sample from that distribution, and a red run was being treated as noise and
re-run. **The re-run habit was hiding a 25% failure rate**, which is exactly
the shape of thing this project's own rules warn about: a null treated as a
pass.

Nothing in the repository is broken by it. The other sixteen checks are
unaffected, and the test passes in isolation, so the defect is in the
interaction, not in a product path. But "17/17" should be read as "17/17 on
this run" until the interaction is found.

## Bounds

Eight runs, 2 failures: the point estimate is 25% and the interval is wide —
with 8 draws, anything from roughly 5% to 60% is consistent. The claim made
here is the narrow one: **the rate in the gate condition is not zero and not
small**, which the 32 isolated draws could not have established at any N.

The mechanism is UNRESOLVED. What is now known is where to look: something
about running this check alongside the other sixteen, not the check itself.
`d9c-attribution-probe-check` shells out to nix, so contention or a shared
store lock is the obvious candidate — obvious, and untested, and this project
has recorded twice what happens when an obvious candidate is adopted without
being tested.
