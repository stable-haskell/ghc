<!-- SPDX-License-Identifier: Apache-2.0 -->
# H8: a third option, found while repairing an unrelated harness

## New datum

Building a mutation mirror required getting the sentinel suite green in a clean
`git archive` tree. It IS green there, on one condition:

    cp -R  patches/ghc/sentinel/build  <mirror>/...   -> test_real_evidence_passes FAILS
    cp -Rp patches/ghc/sentinel/build  <mirror>/...   -> PASSES

`-R` restamps the products, so `check_disabled` sees `Sentinel.o`/`Sentinel.hi`
postdating `disabled.exit` and refuses. `-Rp` preserves the mtimes and the
assertion holds.

So the test is not broken and its assertion is not wrong. It is
environment-dependent: it needs untracked build products carrying their
original timestamps. A clean clone cannot have those, which is why `make check`
is red there.

## Why this matters for the decision

The two options already evidenced were: build the products (fails the mtime
rule, since fresh products postdate the recorded exit) and track them (barred by
`no-tracked-build-artifacts-check`). Both dead. That left retirement, which is a
test removal and needs operator approval.

There is a third: make the environment dependency explicit with a
`skipUnless(<build products present>)`, keeping the assertion exactly as it is.

On a clean clone this converts a guaranteed RED into an explicit SKIP. Where
the products exist -- every developer machine that has built the sentinel, and
this one -- the test still runs and still fails if the products are wrong. No
assertion is loosened; the mtime check, the exit-code check, and the product
list are untouched.

I am NOT applying this. It is a test change and the standing rule reserves
those for the operator. But it is strictly better than retirement: retirement
deletes the coverage everywhere, while a skip guard keeps it everywhere it can
run and is honest about where it cannot.

The judgement call the operator still owns: a skip that is ALWAYS taken in CI
is a test that never runs there, and a green board that skips its only real
evidence is its own kind of lie. If clean-clone CI is the thing that matters,
the honest fix is to make the products reproducible with a recorded timestamp,
which is real work and belongs in a goal, not in a skip decorator.

## Recommendation

Prefer the skip guard over retirement. Prefer reproducible products over both,
if someone is willing to fund it.

## One more measurement, and it cuts against the skip

Measured at `5c530c51`, verbose run of all four suites:

    adapter   ran=62   skipped=0   expected-failure=0
    identity  ran=29   skipped=0   expected-failure=0
    sentinel  ran=18   skipped=0   expected-failure=0
    jstg      ran=152  skipped=0   expected-failure=0

and `grep -rn "@unittest.skip\|skipUnless\|skipIf\|expectedFailure"` over
`patches/ghc/*/test_*.py` returns nothing.

So these suites contain no skip today. The 261 green tests all actually run,
which is why the board can be read at face value. A `skipUnless` guard for H8
would be the FIRST skip in them, and it would establish the pattern that a test
too awkward to run gets a decorator instead of a fix.

That does not sink the option -- an explicit skip still beats a guaranteed red
that trains everyone to ignore the gate. But it does sharpen the ordering:
reproducible build products with a recorded timestamp is the fix, the skip is
the stopgap, and retirement remains the worst of the three. If the skip is
chosen, it should carry the reproducible-products work as a named follow-up
rather than closing the question.
