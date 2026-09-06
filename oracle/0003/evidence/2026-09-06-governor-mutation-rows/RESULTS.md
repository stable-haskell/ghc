<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's own mutation rows, run independently of the delegate

A delegate is running a full rule-by-rule matrix. These rows were run
separately, in the governor's own mirror, so the delegate's report can be
checked against data rather than accepted. Overlap is the point.

Mirror: `git archive HEAD` at `c4ef843c`, `git init`-ed (test_spec_coverage's
CorpusIndex fail-closes under 100 `git ls-files` paths), sentinel build
products seeded with `cp -Rp` so H8 does not fake a kill,
`PYTHONDONTWRITEBYTECODE=1`, all four suites per row, anchor asserted unique.

## Controls

    validate.py   no-op comment at EOF   SURVIVED
    features.py   no-op comment at EOF   SURVIVED
    cli.py        no-op comment at EOF   SURVIVED

One control per mutated file, because a control only licenses the file it ran
against.

## Rows: fail-closed rules mutated in the fail-OPEN direction

    R2.4  unknown header refused      if key in KNOWN_HEADERS -> if True    KILLED
    R2.6  required feature refused    if feat not in SUPPORTED -> if False  KILLED
    R3.5  leak in record KIND         if LEAKY.search(kind) -> if False     KILLED
    R3.5  leak in record field        if LEAKY.search(f) -> if False        KILLED
    R3.5  leak in header KEY          if LEAKY.search(k) -> if False        KILLED
    R3.5  leak in header value        if LEAKY.search(val) -> if False      KILLED
    R1.1  trailing newline required   if raw and not endswith -> if False   KILLED

Every row killed. Each of those rules has at least one test that genuinely
fails when the rule is disabled in the direction that would let a bad document
through.

## Bound

Seven sites covering five distinct rules, out of roughly nineteen in
JSTG-V1.md. This says nothing about the other fourteen; that is the delegate's
matrix, and its survivors are the finding worth having. Seven kills do not
establish that the remaining rules are tested.

## A false result caught, worth recording

The first attempt reported all seven KILLED with a control that was ALSO
killed, which makes every row meaningless: a suite that fails regardless kills
everything, including mutations that change nothing. The bad control was my
own, inserting `# noop` inside an open `re.compile(` call rather than appending
at end of file.

The rows above are the re-run after the controls survived. The numbers are
identical, which is exactly why the control matters -- an invalid run and a
valid one produced the same table, and only the control distinguishes them.

## The R4 family: checking the delegate's report against source

The delegate's matrix reported R4.1, R4.2, R4.3, R4.4 and R5.1a as SURVIVED.
Read the rows and the verdict does not mean what it says:

    "verdict": "SURVIVED",
    "mutation": "none — no fail-open site in
                 validate.py/features.py/canonical.py/cli.py"

**A row that was never mutated is not a survivor; it is an unrun row.** Filing
it as SURVIVED reports a hole where no observation was made — a claim over zero
observations, wearing the label of a measurement. Every one of that matrix's
five survivors is of this kind, so it currently contains no genuine survivor at
all.

The cause is scope. The delegate searched only the four `jstg/` modules. The R4
family is enforced in `patches/ghc/adapter/refuse.py`: the allowlist test at
line 477, `DENY_FORMS` above it at 469, and `source_location` for R4.3.

## Rows run at the real sites, refuse.py control SURVIVED

    R4.1  if form not in ALLOW_FORMS -> if False           KILLED
    R4.1  add "bogusOp#" (not in R4.1's table) to allowlist KILLED
    R4.1  drop "+#" (listed) from the allowlist            KILLED
    R4.3  fabricate a line: else 0 -> else 1               KILLED
    R4.3  collapse :missing back into :0                   KILLED
    R4.4  make a join binder refuse as an unknown form     KILLED

R4.2 has `test_R4_2_shapes_are_pinned` and R4.4 has
`test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown`, both of which the
delegate's scope missed as well.

So the R4 family is guarded, in both directions where both directions apply,
and the reported survivors were an artifact of where the delegate looked.

## My own wrong call, recorded

Before running those, I mutated `ALLOW_FORMS` by adding `unpackClosure#`, saw
it survive, and wrote it up as a HOLE — the denied form admitted with every
test green. That was wrong for two independent reasons, either of which alone
sinks it. `DENY_FORMS` is tested BEFORE the allowlist and returns, so the entry
is unreachable; and `unpackClosure#` appears in R4.1's own table (marked
DENIED), so `test_allowlist_matches_R4_1_in_both_directions` compares
`allow - listed` and finds nothing. The mutation changed no behaviour. A
survivor is only evidence when the mutation would have changed something.

## R5.1, which the delegate filed as having nothing to mutate

Its row reads `"none — the rule is the absence of a check"`. R5.1 is the
denial of `unpackClosure#`, and `DENY_FORMS` at `refuse.py:149` is a very
concrete site:

    R5.1  if form in DENY_FORMS -> if False                    KILLED
    R5.1  move unpackClosure# from DENY_FORMS into ALLOW_FORMS KILLED

The second is the one that matters: it is the whole fail-open path, the denied
form admitted rather than refused, and a test catches it. The first kills too
because the diagnostic's REASON is pinned, not merely its exit code — with the
deny branch skipped the form still falls through to the allowlist and is
refused, but as `unclassified-stg-form` rather than
`info-table-pointer-and-raw-closure-payload`, and that difference is asserted.

## Totals for the governor's rows

Fourteen mutations across eight distinct rules (R1.1, R2.4, R2.6, R3.5, R4.1,
R4.3, R4.4, R5.1), every one KILLED, with a surviving no-op control for each of
the four files touched (validate.py, features.py, cli.py, refuse.py).

**Bound:** eight rules of roughly nineteen, and mutation kills show a test
notices a specific broken behaviour — not that the rule is fully specified or
that other breakages would be caught.

## Spot-checking the delegate's R1-R3 kills, and R5.2

Its R4/R5.1 rows were wrong about where the code lives, so its R1-R3 kills were
re-run at sites chosen from source rather than taken on trust:

    R1.2  if b.magic != MAGIC -> if False                     KILLED
    R5.2  bad = sorted(... == "REFUSE") -> bad = []           KILLED
    R5.2  changed = True -> changed = False (fixpoint skipped) KILLED

R5.2 needed the same scope correction: `propagate_refusal` is defined at
`adapter/refuse.py:551`, not in validate.py, and my first anchor matched
nothing there. The harness reported ANCHOR-NOT-UNIQUE and refused to score the
row, which is what that guard is for — a wrong-file anchor would otherwise have
produced a silent no-mutation "kill".

Both R5.2 directions matter and both are held: refusal never propagating, and
propagating without reaching a fixpoint so a chain A -> B -> refused leaves A
accepted.

Worth noting what `propagate_refusal`'s own docstring records: this function's
repair was once claimed in a commit message, in a filed FINDINGS.md and in an
AC-STATUS row, and never applied, because the replace anchor did not match and
nothing checked. Third such no-op in this tree. That is the same failure my
ANCHOR-NOT-UNIQUE guard just prevented, which is why the guard exists rather
than trusting the substitution to have happened.

## Running totals

Eighteen mutations across ten distinct rules — R1.1, R1.2, R2.4, R2.6, R3.5,
R4.1, R4.3, R4.4, R5.1, R5.2 — every one KILLED, each touched file
(validate.py, features.py, cli.py, refuse.py) carrying its own surviving no-op
control.

**Bound:** ten rules of roughly nineteen. The unmutated remainder is not
thereby untested; it is unmeasured, and I am not rounding that to either
verdict.

## Auditing the delegate's anchors: one row measured the wrong rule

Every delegate row carrying file+line+anchor was checked against source, with
docstrings and comments stripped via AST, asking two questions: does the anchor
occur exactly once, and does the recorded line hold executable code.

One row fails. R2.4's anchor is `        return Verdict(` — eight spaces — and
that string occurs THREE times in `features.py`:

    line 57  the magic check            (R1.2)
    line 66  the required-feature branch (R2.6; its 20-space indent CONTAINS
             the 8-space anchor as a substring)
    line 77  the unknown-header branch   (R2.4, the intended target)

The harness substitutes with `text.replace(old, new, 1)` and asserts nothing
about uniqueness, so it mutated line 57. The row is therefore a duplicate of
its own R1.2 row: it killed, but it measured the magic check, and R2.4 is
unmeasured in that matrix.

R2.4 is nonetheless guarded — measured here with a unique anchor,
`if key in KNOWN_HEADERS:` -> `if True:`, KILLED. The defect is in the row's
attribution, not in the code.

The other eighteen rows pass the audit. The only other flag was the no-op
control's anchor sitting on a comment line, which is what a no-op control is
supposed to be — a false positive of my own checker, not a defect in theirs.

This is why the discipline says assert the anchor occurs exactly once before
substituting. Without it a non-unique anchor silently scores a different rule,
and the resulting table looks exactly like a correct one.
