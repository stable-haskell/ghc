# Goal 0003 AC10 — fifth (rule-to-code, mutation-proved) review

Read-only at `0e06f693`. Verdict on entry: **FAIL-IMPLEMENTATION** — CRITICAL
band empty, six HIGH, one of them a live fail-open.

Harness validity as reported and accepted: 84 mutation rows in four batches,
every anchor asserted to occur exactly once, **four no-op controls all
SURVIVED**, two rows discarded as ineffective-by-construction rather than
counted as findings. All eight round-4 fixes were CONFIRMED-FIXED by
reproduction. Every finding below was re-reproduced by the governor before
being fixed.

## HIGH 3 — live fail-open: a zero-field `status` validated clean (FIXED)

    + 'status\n'  -> valid; 33 records, 5 headers                         rc=0
    + 'stg\n'     -> R3.1: stg record [] carries 0 field(s) ...           rc=2
    + 'export\n'  -> R3.2: export record [] carries 0 field(s) ...        rc=2
    + 'ref\n'     -> R3.3: ref record [] carries 0 field(s) ...           rc=2

The un-swept sibling of round 4's arity fix. `RECORD_ARITY` cannot cover
`status`, whose two productions differ in length, so the status loop kept its
`continue` — and skipping a malformed record is exactly how it becomes
invisible. Now refused, with a fixture.

## HIGH 2 — the non-UTF-8 fixtures asserted a property they never measured (FIXED)

The governor wrote these. `_nonutf8` produced `b"JSTG/1\n\xff\xfe\x00binary\n"`,
whose FIRST LINE fails the magic check independently, so rc=2 and the basename
appeared whether or not the decode failed. Under an `encoding="latin-1"`
mutation:

    old fixture (JSTG/1 first line)   rc=2  magic is 'JSTG/1', expected ...
    valid magic + undecodable bytes   rc=0  valid; 0 records, 1 headers

The only file the suite tested UTF-8 handling on was one that would be refused
anyway. Both fixtures now begin with the VALID magic, so the decode failure is
the only thing that can produce rc=2. The mutation now kills 4 tests where it
killed 1.

## HIGH 1 — `diff` reported a difference and listed none of it, 9 of 12 classes (FIXED)

Round 4 repaired the ORACLE (`_semantic`) and left the REPORT blind to exactly
the cases it added: every projection goes through `set()`/`dict()`, so
multiplicity, unrecognised kinds, bare lines and fields past the projected ones
produced an empty body. An operator reading that concludes the documents match.
Measured after the fix: **0 of 12 empty bodies**, controls still reporting their
specific lines. The two tests round 4 added asserted only
`assertNotIn("not different")`, which an empty report satisfies; both now assert
the report says something.

## HIGH 4 — the digest's content-sensitivity control was one-sided (FIXED)

Replacing `body_digest` with a LINE COUNT survived all 199 tests.
`test_body_change_changes_the_bundle` APPENDS a line, varying content and
length together, so it detects only a constant digest. This is Goal 0002's F2
at reduced strength — "a raw-closure primop can pass AC6 while leaving the
published hash untouched" — and the control written to stop F2 recurring could
not see it. New fixture edits content at CONSTANT line count; the line-count
mutation now kills it and nothing else.

## HIGH 5 — R4.3's MUST had a live check and no fixture (FIXED)

`else 0` -> `else 1`, fabricating a source line the rule forbids, survived all
199 tests, and no test anywhere asserted a `:0` location. "Do not report a
value you did not measure" is this project's signature failure and it was the
one rule with no fixture. Added, with a control asserting a form that IS in the
source reports its real line, so a function returning `:0` always would fail.

## HIGH 6 — R3.3's arity check had no fixture (FIXED)

Round 4 added the check for three kinds and fixtures for two; dropping
`"ref": 2` survived. Round 4's own closing matrix claimed every row was killed
by its own fixture. Both missing fixtures added.

## The governor's mutation harness was itself measuring a subset

`R5H5` first read SURVIVED because `run()` executed only the jstg suite while
that fixture lives in the adapter suite. Fixing it to run all four then made
the CONTROL read KILLED, because the mirror lacked `oracle/0002/corpus` and 18
adapter tests errored in every row. Both were fixed before any row was
believed. A harness that reports on four suites while running one is the same
defect this review exists to find.

## Closing matrix

Isolated mirror, `PYTHONDONTWRITEBYTECODE=1`, all four suites, no-op control
SURVIVED. Every HIGH fix kills its own fixture and only its own:

    R5H1 diff catch-all removed      -> 2 tests
    R5H2 cmd_validate latin-1        -> 1
    R5H3 zero-field status skipped   -> 1
    R5H4 digest = line count only    -> 1
    R5H5 R4.3 fabricates a line      -> 1
    R5H6 ref arity dropped           -> 2

## Still open (reviewer's MEDIUM/LOW, not fixed here)

M1 R1.5's unknown-RECORD-kind preservation has no fixture; M2 `jstg fuzz`
interprets without admitting and its target's composition is unasserted;
M3 R1.4's normative text says "byte for byte" while the parser deliberately
drops blank lines and two tests REQUIRE that — the spec is the side that is
wrong; M4 `LEAKY` misses a drive-less Windows path though its own comment
claims that repair. L1-L6 as filed.

Reviewer's bound, restated: 78 measuring rows with 4 surviving controls bound
the residual rate at roughly 3/78 at 95%. Five rounds have each found real
defects; a sixth clean round would not establish zero.
