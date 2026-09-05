# H4 — the classifier admitted eight forms R4.1 says MUST be refused

AC10 round 4, HIGH 4. `MEASUREMENT.md` in this directory is the delegated
measurement; the governor re-derived its decisive fact independently before
deciding.

## The contradiction

- **R4.1**: "v1 admits exactly these applied forms, and a document applying any
  other MUST be refused as `unclassified-stg-form`." The table lists 8.
- **R4.2**: the unboxed 2-sum and 2-tuple are "the only unboxed shapes v1
  defines."
- **Section 6** reserves `unboxed-shapes` for precisely "sums and tuples beyond
  the 2-sum and 2-tuple."
- **`refuse.ALLOW_FORMS`** admitted 15, i.e. eight with no R4.1 row: `(##)`,
  `(#,,#)`, `(#,,,#)` and five sum DataCon applications.

`test_every_applied_corpus_form_is_specified` compares the R4.1 table to the
forms the CORPUS applies. It never read `ALLOW_FORMS`, so the divergence was
invisible to it by construction — the corpus is a third thing, and a
table-versus-corpus test cannot stand in for table-versus-classifier.

## The measurement the decision rests on

Re-derived by the governor with `refuse.forms_in_dump` over all seven committed
dumps, in BOTH phases:

    post-unarise: applied = (#,#) +# +## D# I# int2Double# unpackClosure# word2Int#
    pre-unarise:  applied = the same, minus word2Int#   (unarise introduces it, R4.3)
    of the eight removed forms, live in either phase: NONE

So the eight are dead on the pinned corpus in both phases.

## Decision: narrow the allowlist (option A)

Chosen over amending R4.1/R4.2 (option B) for reasons that are not preference:

1. **B requires changing a test to pass.** Adding eight rows to R4.1 breaks
   `test_every_applied_corpus_form_is_specified`, which requires
   `listed == applied` on the corpus. Making it pass would mean weakening the
   test that was tightened for exactly this class. Test changes need operator
   approval; A needs none.
2. **B empties a reserved feature.** §6's `unboxed-shapes` is defined as sums
   and tuples beyond the 2-sum and 2-tuple. Listing them in R4.1 moves that
   surface into v1 and leaves the reservation with almost nothing.
3. **A invalidates nothing.** No corpus verdict changes; Goal 0002's recorded
   AC6 result (six ACCEPT, C7Reject REFUSE) and its golden bundle hash stand.
   50 adapter, 22 identity, 10 sentinel and 111 jstg tests pass.
4. **ADR 0009 already decided the principle** — v1 specifies what the corpus
   uses; everything else is a declared feature. A enforces that; B departs
   from it.

## The behaviour that changes, stated plainly

A pre-unarise document applying a 3-sum constructor is now REFUSED as
`unclassified-stg-form` by `--header 'Initial STG:'` mode. Nothing in the
pinned corpus does this, and it is what §6 requires: such a producer must
declare `requires=unboxed-shapes`, which a v1 reader refuses under R2.6. It is
nonetheless a real behaviour change to that mode, and it is the part to revert
if the operator prefers amending the spec instead.

## The check that was missing

`test_allowlist_matches_R4_1_in_both_directions` compares the two sets
directly. Proven to fire three ways, not assumed:

    re-add (#,,#) to ALLOW_FORMS      -> FAIL  ['(#,,#)'] != []
    add an invented quux# row to R4.1 -> FAIL  ['quux#'] != []
    delete a row from R4.1            -> FAIL  floor control, 7 < 8

The floor control exists because a table regex that matched nothing would make
both set differences empty and the test would pass having compared two empty
sets.
