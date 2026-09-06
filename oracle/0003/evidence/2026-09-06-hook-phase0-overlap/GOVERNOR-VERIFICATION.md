<!-- SPDX-License-Identifier: Apache-2.0 -->
# The hook investigation ends with a reason, not a fifth null

Verified from the raw rows and the Makefile:

    draws                                   30, all rc=0, no preflight timeout
    hook wall                               0.75 - 2.43s
    phase0 alive at every draw              True (30/30), 1 eval in flight
    draws where the test's own path-info
      or nix-store -q was observed          29 of 30
    path-info latency under that load       max 1.195s, median 0.539s
    the deadline it must beat               30s  -> a margin of about x25

## Two independent reasons this load cannot be the observed failure

**1. The hypothesised mechanism is false on this host.** The failure was
`preflight subprocess timeout` on `nix path-info` under a 30s deadline, so the
theory was that `path-info` queues behind a long impure eval. Measured directly
while a phase0 eval was in flight for all 30 draws: `path-info` completed at a
median of 0.539s and a maximum of 1.195s. It does not rise toward the deadline;
it does not rise at all. That is what makes this population different from the
previous four — it tests the mechanism, not just the failure rate.

**2. The in-gate test never shares a target with those evals.** Verified from
the Makefile's own prerequisite order: `d9c-attribution-probe-check` is
position 8 of 16, `phase0-ac6-check-unsoundness-check` is 9, and
`native-ghc-recipe` is 16. The target that RUNS this test completes before
either of the long-eval targets begins. Population 4 already sat inside that
target. So the phase0 evals were never a candidate cause of the in-gate
failure, and this measurement confirms it from the other direction.

## Standing

    isolated                            0/30
    looping make adapter-tests          0/30
    looping nix eval + path-info        0/30
    during make ready (d9c target)      0/30
    overlapping phase0 serial evals     0/30
    combined                            0/150  -> bounds ~2%, not zero

## The honest conclusion

The failure was observed once and has not reproduced in 150 draws, including
the only load that could have explained it. The delegate's own phrasing is the
right one: we cannot reproduce it here, and we have run out of load-shaped
ideas. What remains is not a new load but host state nobody can schedule — a
wedged daemon, disk or swap pressure — and saying that is more useful than a
sixth null.

This does not become PASS. 0/150 bounds a rate at about 2% and never
establishes zero, and a single observed failure is not explained by failing to
reproduce it. It stays UNRESOLVED, with the mechanism now ruled out rather than
merely untested.
