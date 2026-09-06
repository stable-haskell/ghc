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
