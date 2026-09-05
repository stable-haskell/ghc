# Goal 0003 AC10 — fourth (rule-to-code) review

Read-only at `e16190ae`. Verdict on entry: **FAIL-IMPLEMENTATION** — two
CRITICAL and five HIGH fail-open gaps, each reproduced end-to-end at exit 0
with a positive "valid" or "not different" claim.

Reviewer harness validity, checked before any finding was accepted: 73 anchored
mutations (each anchor asserted to occur exactly once; 2 rows rejected as
ANCHOR-MISS and re-anchored), 5 no-op controls all SURVIVED. One earlier batch
had its control read KILLED because the mirror lacked `oracle/0002/corpus`; the
reviewer discarded those five rows and re-ran them rather than reporting a
matrix that had measured nothing.

Every finding below was re-reproduced by the governor against source before
being fixed. None was accepted on the reviewer's report.

## CRITICAL 1 — R3.5 never scanned a record's KIND, so a path validated clean

`canonical.parse` turns any bare line into a record whose KIND is that whole
line, and the R3.5 loop iterated `fields` only.

    cp bundle.txt leak.txt && printf '/private/tmp/build/main\n' >> leak.txt
    jstg validate leak.txt   ->  "valid; 33 records, 5 headers"   rc=0

This is exactly the leak R3.5 exists to stop, in the shape of Goal 0002's F8
where `NO_LEAK` printed above a live path. Header KEYS were unscanned too:
`x-where/private/tmp=1` validated. **Fixed**, both, with fixtures.

## CRITICAL 2 — four of seven commands interpreted an unadmitted document

`pretty`, `diff`, `canonicalize` and `hash` read through `_read_bundle` and
never called `features.check`. R1.2 requires a non-v1 document be refused
"without further interpretation".

    jstg pretty badmagic.txt   ->  renders all seven modules   rc=0
    jstg diff bundle.txt badmagic.txt -> "order-only; not different"  rc=0

A v1 document and a NOT-A-JSTG-DOCUMENT reported as not different. The same
held for `requires=safepoints`, which R2.6 says MUST be refused. **Fixed in the
shared reader**, not per command, so the class is closed: admission now happens
once, in `_read_bundle`. The duplicate check in `cmd_feature_inventory` became
unreachable and was deleted — mutation showed removing it broke no test, which
is the signature of dead code.

## HIGH 1 — R3.1/R3.2/R3.3 defined productions with no arity check

Round 3 gave R3.4 `STATUS_ARITY` and left its three siblings bare: the class
repaired at one instance. Worst case was fail-open AND defeated a live check —
`stg C4Rec` with no digest passed R3.1's PRESENCE check, because the module was
already counted while the digest loop skipped the short record. Also rc=0:
trailing junk on `stg`/`export`/`ref`, a zero-field `export`, a one-endpoint
`ref`. **Fixed** with `RECORD_ARITY`, mirroring R3.4.

## HIGH 2 — a `ref` target was never shape-checked

`IDENTITY` was applied to exports alone, so `ref C6Xmod C1Prim` (a bare module)
and `ref C6Xmod C2Data.9-not-an-occ!` both validated. **Fixed**, shape before
membership, as for exports.

## HIGH 3 — `view.diff` made six distinct false "not different" claims

`_semantic` omitted `b.magic` and projected records through `frozenset`/`dict`,
so a changed magic, a duplicated record and an added unrecognised record all
compared equal. The last directly contradicts R1.5, which the parser
implements. This is the same defect repaired for headers earlier today and left
open for magic and records — the instance fixed, the class not swept.
**Fixed**: `_semantic` is now `(magic, sorted headers, sorted records)`.

## HIGH 5 — R2.3's no-dot module restriction had no fixture

`validate.py:IDENTITY` is the only thing refusing `hierarchical-modules`, and
widening it to admit dots survived every test in two independent harnesses.
**Fixed**: `test_R2_3_a_dotted_module_name_is_refused`.

## Still open, NOT fixed here

- **HIGH 4 — `refuse.ALLOW_FORMS` admits eight forms R4.1 does not list.** R4.1
  says v1 admits "exactly these" and R4.2 says the 2-sum and 2-tuple are the
  only unboxed shapes; the classifier accepts `(#,,#)`, `(##)`, `(# _| #)` and
  more. `test_every_applied_corpus_form_is_specified` compares the table to the
  measured CORPUS, never to `ALLOW_FORMS`, so the divergence is invisible by
  construction. This is a spec-versus-code contradiction in a COMPLETED goal's
  classifier, not a validator bug, and closing it means either narrowing the
  allowlist or amending R4.1/R4.2 and §6. Recorded for decision; not resolved
  unilaterally.
- MEDIUM 1-5 and LOW 1-5 as filed by the reviewer.

## Closing matrix

23 mutations, isolated mirror, `PYTHONDONTWRITEBYTECODE=1`, no-op control
SURVIVED, every row killed by its own fixture. 108 tests green.
