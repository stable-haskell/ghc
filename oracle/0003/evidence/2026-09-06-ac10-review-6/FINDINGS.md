# Goal 0003 AC10 — sixth review

Read-only at `52c80e59`. Verdict: **FAIL-IMPLEMENTATION**, CRITICAL empty,
**eight HIGH**, two of them live through the shipped CLI.

Harness: 190 mutation rows, each running ALL FOUR suites, **19 no-op controls
every one SURVIVED**, ~58 survivors, one equivalent mutant identified and
EXCLUDED rather than reported as a gap. That is the strongest harness of the
six rounds and it found the most.

## H2 — a regression the governor introduced, bisected (FIXED)

`52c80e59` made a missing `modules` header a refusal. The non-UTF-8 fixture
declared no modules, so under a `latin-1` mutation it decoded fine and then
failed R2.1 — rc was still 2, the test still passed, and `cli.py:54` was
unguarded again. Round 5's closing matrix recorded this row as killed; it was 0.

    4f590246 (parent)  PREV-validate-latin1  KILLED
    52c80e59 (HEAD)    A2-validate-latin1    SURVIVED

Second time this fixture passed for the wrong reason — first the magic check,
then a rule added to fix something else. **Fixed**: the fixture is now the
frozen bundle with undecodable bytes in an `x-` header value, so under latin-1
it decodes AND VALIDATES at rc 0 and only a broken decode handler yields rc 2.
A new test pins that premise, so a future rule fails loudly instead of hollowing
the UTF-8 tests out a third time.

## H1 — `diff` announces a difference with an empty body: headers (FIXED)

Round 5 swept the record projections and left the sibling. `_semantic` compares
sorted headers so a duplicate IS a difference; the report does
`dict(a.headers)`, which collapses it; the round-5 fallback was records-only.
Duplicating any header gave an empty body, and unnamed the return value was a
bare newline. `features.check` admits a duplicate header, so the CLI reaches it.
**Fixed**, fallback now covers headers, fixture walks every header.

## H6 — the round-5 LEAK repair was fixtured on the wrong side (FIXED)

`validate.LEAKY` and `bundle.LEAK` were widened together, but every fixture
landed on the jstg side: dropping the backslash arm from `bundle.LEAK` broke
nothing, and so did dropping its pid/hostname/timestamp arms. Nothing asserted
the two patterns are equal — the property the repair's own comment calls the
point. **Fixed**, with an equality assertion.

## H7 — R4.2's only executable evidence was a PASS over an empty set (FIXED)

`observe.NEEDLES` could be emptied entirely with all 212 tests green while the
tool printed "PASS: every unarise-sensitive needle is present in PRE and absent
in POST" at rc 0. A universally quantified PASS over nothing. **Fixed**: the
needle set is pinned to the shapes R4.2 names, with a control.

## H8 — `make check` is RED on any clean checkout (OPERATOR DECISION)

Confirmed by the governor against `git archive HEAD`:

    sentinel  FAIL-CLOSED: disabled compile produced no [.../build/Sentinel.o]
              Ran 10 tests   FAILED (failures=1)   exit 1

`patches/ghc/sentinel/build/` is gitignored, so the suite depends on
machine-local GHC products. **Every "gate is green" claim in this session,
including the governor's, holds on this machine and not on a fresh clone.**

Not fixed here, deliberately. The products are built by `$(ORACLE_GHC)`, a
pinned `/nix/store` path realisable from the tracked `artifacts/native-ghc/`
manifest — so the two honest options are (a) have `check` realise that artifact
and build the products, making the gate self-sufficient but Nix-dependent, or
(b) make the evidence self-contained by tracking a product manifest and
verifying against it. (b) changes what the test verifies and so needs operator
approval under the never-weaken-a-test rule. Recorded for decision.

## H3, H4, H5 — still open

- **H3**: the spec is essentially unpinned to the code. 11 of 14 spec mutations
  survive: the magic string, the scheme name, R5.1's reason, R4.3's "line 0",
  R4.4's `\j`, and a NEW normative rule with no code at all. `validate.py:5-7`
  claims "the spec's coverage test holds the other direction"; that claim is
  false — the code→spec direction is pinned, spec→code is not.
- **H4**: `assert_membership`, the gate AC4 rests on, is 5/6 unasserted, and
  ignoring its result entirely survives.
- **H5**: the fuzzer can be made to mutate NOTHING and still print its bound
  byte-identically; and returning rc 0 on a crash survives.

## Bound

190 rows with 19 clean controls bound the residual at ~3/190 for the classes
drawn. Six rounds have each found real defects; a seventh clean round would not
establish zero.
