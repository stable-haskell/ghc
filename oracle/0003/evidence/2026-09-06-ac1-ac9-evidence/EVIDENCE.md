<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0003 AC1-AC9: executable evidence

Collected at 27b91f17. AC10 is decided by a separate fresh review and is NOT
covered here.

The goal says a criterion "is not satisfied by source presence or an agent
assertion", so each row names the module that carries the AC label in its own
source and the exit code of running it. Exit codes captured without pipelines:
the command runs, then `$?` is read on the next line. An intervening command
substitution resets `$?`, which produced eight false PASSes earlier in this
session.

    AC1  spec describes every v1 node/rule used by the corpus  test_spec_coverage
    AC2  canonical parse->write byte-stable and idempotent     test_canonical
    AC3  Goal 0002 golden bundles validate, no identity cases  test_validate, test_boundary
    AC4  a minimal negative fixture per rule and feature       test_validate, test_bundle
    AC5  referential/arity/tag/FFI errors rejected pre-codegen test_validate
    AC6  diagnostics carry context, no nondeterministic paths  test_cli, test_bundle, test_features, test_view
    AC7  fuzzing bounded, no crash/hang on the corpus          test_cli, test_observe
    AC8  unknown optional fields per policy; required closed   test_features
    AC9  no binary encoding, no second semantic model          test_single_model, test_spec_coverage

## Results

  patches/ghc/jstg      test_spec_coverage           PASS  16 tests
  patches/ghc/jstg      test_canonical               PASS  8 tests
  patches/ghc/jstg      test_validate                PASS  52 tests
  patches/ghc/identity  test_boundary                PASS  8 tests
  patches/ghc/adapter   test_bundle                  PASS  21 tests
  patches/ghc/jstg      test_cli                     PASS  34 tests
  patches/ghc/jstg      test_features                PASS  7 tests
  patches/ghc/jstg      test_view                    PASS  24 tests
  patches/ghc/sentinel  test_observe                 PASS  18 tests
  patches/ghc/jstg      test_single_model            PASS  4 tests
  patches/ghc/jstg      test_properties              PASS  8 tests
  patches/ghc/jstg      test_schema                  PASS  4 tests

    12 modules, 204 tests, 0 failures. The rows above SUM to 204;
    the audit found a version where the total was corrected and the rows
    were not, so the sum is stated to make a future mismatch visible.

Full suites at the same commit: `make adapter-tests` EXIT=0, **275** tests
across adapter (66), identity (29), sentinel (18), jstg (162).
66 + 29 + 18 + 162 = 275.

## What this does and does not establish

It establishes that every AC1-AC9 criterion has a named, running test that
passes. It does NOT establish that those tests are adequate to their criteria
-- a passing test proves the code does what the test checks, not that the test
checks what the criterion requires. That gap is what AC10's fresh review and
the mutation matrix exist to close, and neither is folded into this file.

Two known items are open at this commit and are recorded elsewhere rather than
being quietly absorbed here:

- **H8.** `make check` is red on a clean clone, because
  `test_real_evidence_passes` needs untracked build products carrying their
  original mtimes. The AC6/AC7 rows above therefore reflect a machine that has
  those products. See `2026-09-06-h8-clean-checkout/`.
- **AC9 asymmetry.** An unrecognised header is refused and an unrecognised
  record is accepted; the spec argues the first and is silent on the second.
  Measured, judged correct per R1.5, and recorded in
  `2026-09-06-record-kind-mutation/` -- not a defect, but unstated.

## The CLI deliverable, exercised rather than grepped

The deliverable list was first checked by grepping `cli.py` for registered
subcommand names, which is source presence and the goal says that is not
satisfaction. Each command run against the golden bundle
(`patches/ghc/corpus/observed/bundle.txt`):

    validate           EXIT=0  bundle.txt: valid; 32 records, 5 headers
    canonicalize       EXIT=0  GHC-JVM-ADAPTER-BUNDLE-v0
    hash               EXIT=0  9917dd52302baa8f5ed277397ce494d7b45d7…
    pretty             EXIT=0  bundle bundle.txt
    feature-inventory  EXIT=0  bundle bundle.txt
    diff (self)        EXIT=0  no change

and the negative direction, which is the half that matters:

    validate <file whose first line is NOT-THE-MAGIC>
    EXIT=2  magic is 'NOT-THE-MAGIC', expected 'GHC-JVM-ADAPTER-BUNDLE-v0'

So `validate` exits non-zero on a refused document and names what it expected,
rather than exiting 0 with a diagnostic nobody reads.

One cross-goal check falls out for free: `hash` reports `9917dd52…`, which is
the bundle digest Goal 0002's own AC-STATUS cites. The two goals' records agree
about the same artifact, measured independently through different code paths.
