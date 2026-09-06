<!-- SPDX-License-Identifier: Apache-2.0 -->
# H8 is now fully measured, and one of my own claims about it was wrong

## The measurement that settles it

Clean `git archive` of HEAD, `git init`-ed, **no `build/` products seeded**:

    18 tests run
    exactly ONE fails: test_real_evidence_passes
    test_a_fresh_disabled_run_passes_on_a_clean_checkout RAN and PASSED

So on a clean clone the sentinel suite's only failure is the frozen-product
row, and the live twin — which runs `make disabled` into scratch, so dump,
exit and products are generated together with mtimes consistent by
construction — holds the same property there.

## My earlier framing was wrong

I wrote, in `2026-09-06-h8-clean-checkout/THIRD-OPTION.md`, that retirement
"deletes the coverage everywhere" and that a `skipUnless` guard was therefore
strictly better. That rested on an assumption I never checked: that
`test_real_evidence_passes` was the only test holding "a compile happened and
emitted no STG dump".

It is not. `test_a_fresh_disabled_run_passes_on_a_clean_checkout`
(`test_observe.py:133`) has held that property from a LIVE compile since AC10
round 6, and its own docstring says so — including that it FAILS rather than
skips when the pinned oracle is unavailable, "a check that quietly does
nothing is the defect this file exists to prevent". Verified above by running
it on a clean mirror.

So the choice is not "lose the property or add the first skip". It is between
two ways of handling a machine-local EXTRA whose property is already covered.

## What else was measured

**The products are byte-reproducible.** Two fresh compiles with the pinned
native oracle produced `Sentinel.o` and `Sentinel.hi` identical to each other
and to the machine-local products, in ~1s, with no Nix realisation and no
overlay compile. Bound: this host, aarch64-darwin; cross-host not measured.

**Frozen mtimes cannot survive git, and faking them would hollow the rule.**
Git does not store mtimes, so checkout restamps `disabled.exit` and any
rebuilt product then postdates it — which `check_disabled` is right to refuse.
If a test `utime`d the products into compliance, `check_disabled` would be
verifying the test's own stamps rather than that the products came from the
recorded run. That is the inverse of what round 4 established, so the
"reproducible + recorded timestamp" option splits: the bytes are cheap and
real, the timestamps are not reconstructible honestly.

## Where this leaves the operator decision

Still a test change, so still yours. But it is now a decision with evidence
under every branch rather than a choice among three guesses:

- **Retarget or drop `test_real_evidence_passes`** — favoured by the
  measurement. The property survives in the live twin, verified passing on a
  clean clone, and `make check` would go green there.
- **`skipUnless`** — would be the first skip in these suites and skips the one
  row that cannot run while the twin still covers the property. Weaker than
  retargeting and I no longer recommend it.
- **Timestamp sidecars** — not available honestly with git as it is.

One consequence the review noted and this confirms: `adapter-tests` is third in
`check`'s prerequisites, so while that single row fails on a clean clone,
NOTHING after it runs — foundation-tests, goal-status-consistency-check,
no-tracked-build-artifacts-check and the rest are never reached. The cost of
leaving it is larger than one red test.
