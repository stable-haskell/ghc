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

**SUPERSEDED 2026-09-07, and this is the sentence a Goal 0004 gate would
copy.** Measured end-to-end on a real `git clone --local`: retiring the row
takes `adapter-tests` to rc=0, and `check-report` from **15/17 to 16/17** —
NOT green. `native-ghc-recipe` still fails there, on the unreproducible
173 MB artifact this same directory documents. The claim above is right that
the row is what blocks `adapter-tests` and wrong that it is the only thing
between a clean clone and a green gate.

The "13 of 16 checks never run there" heading below is also retracted: that
was true when `check` stopped at the first failure, and `check-report` now
runs all seventeen independently. See `PENDING-OPERATOR-DECISIONS.md` §1 for
the measured price, which is the source of truth.
- **`skipUnless`** — would be the first skip in these suites and skips the one
  row that cannot run while the twin still covers the property. Weaker than
  retargeting and I no longer recommend it.
- **Timestamp sidecars** — not available honestly with git as it is.

One consequence the review noted and this confirms: `adapter-tests` is third in
`check`'s prerequisites, so while that single row fails on a clean clone,
NOTHING after it runs — foundation-tests, goal-status-consistency-check,
no-tracked-build-artifacts-check and the rest are never reached. The cost of
leaving it is larger than one red test.

## H8 blocks Goal 0004's gate, which changes its priority

Goal 0004's pre-execution reconciliation gate, item 3, verbatim:

> Run `make doctor`, `make review-status`, `make resources`, `make check`, and
> `make ready` from a clean `master` checkout.

Measured on a `git clone --local` of HEAD:

    make doctor         EXIT=0
    make review-status  EXIT=0
    make resources      EXIT=0
    make check          EXIT=2   FAIL: test_real_evidence_passes

So gate item 3 cannot pass while H8 stands. This is no longer a tidiness
question about one red test; it is the next goal's entry condition.

## And 13 of 16 checks never run there

`check` has sixteen prerequisites and `adapter-tests` is the third, so make
stops before the rest. Derived from the Makefile's own ordering, not from
grepping the log:

    ran or attempted:  validate, source-verify, adapter-tests
    NEVER REACHED (13): foundation-tests, progress-report-check,
      supervisor-launch-check, nix-realization-evaluate-check,
      d9c-attribution-probe-check, phase0-ac6-check-unsoundness-check,
      host-link-serial-jobs-check, no-live-authorized-check,
      goal-status-consistency-check, manifest-inputs-check,
      no-tracked-build-artifacts-check, supervise-realization-check,
      native-ghc-recipe

A first attempt at this list came from grepping the log for each target's name
and reported `validate` as never having run. That was wrong — `validate` runs
first and prints "handoff validation passed", and the string "validate" is not
a substring of "validation". The list above is derived from make's prerequisite
order instead, which is what actually determines it.

The consequence is that a clean clone does not merely fail one test. It never
evaluates the tracked-build-artifact ban, the goal-state consistency check, the
manifest-inputs check, or the foundation suite at all — including
`no-tracked-build-artifacts-check`, which is one of the two constraints that
made H8 hard in the first place. A newcomer cloning this repository gets a
single red test and twelve unexamined guarantees.

## Revised recommendation

Unchanged in substance, raised in priority. Retargeting or dropping
`test_real_evidence_passes` is favoured, the property is verifiably held by the
live twin on a clean clone, and it is now on the critical path to Goal 0004
rather than a loose end. It remains a test change and therefore the operator's.
