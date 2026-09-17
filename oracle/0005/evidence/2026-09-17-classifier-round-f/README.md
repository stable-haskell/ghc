<!-- SPDX-License-Identifier: Apache-2.0 -->
# Classifier verdicts before and after the round F dispositions, 2026-09-17

Freeze §7.5: "Any other classifier change records, **in its commit**, the
verdicts before and after on every committed program at both levels; a changed
verdict is an invalidating revision." This commit changes
`scripts/goal0005_classify.py` — round F's finding 3, a correction to the
declared bound's floor table — so it owes that record and carries it here.

Round F's finding 1 is why this directory exists at all: `2cbfeedb` cited round
E's one-sided sweep in place of the record, and `e8d30cc9` before it substituted
an argument that the change was documentation-only. Both arguments were sound and
neither was the record the rule asks for.

## Method

Every positive program in `oracle/0005/corpus/` at this commit's parent (69
programs) was exported **once** with the pinned frontend at `-O0` and `-O1`,
with a pragma-free reference module at each level; the documents do not depend on
the classifier, so one export serves both sides. Both classifier versions then
classified the same documents:

* before: `scripts/goal0005_classify.py` at `2cbfeedb`, read with `git show`;
* after: the same file with this commit's docstring correction.

Each side is one object keyed by program name whose value is `classify()`'s
verdict verbatim, rendered with sorted keys — the shape
`2026-09-15-classifier-round-a/` established.

**Control (freeze §4).** The generator asserts the two classifier files differ as
bytes before it runs, and printed `files identical: False`. Without it, "before"
and "after" could be the same run recorded twice and the record would prove
nothing.

## Result

| Version | Programs | SHA-256 of the verdict object |
|---|---|---|
| before | 69 | `8b885e05d94ead1300ca5902610bbd80bb433a3f384fcb70ddf2f4edaa3ed63e` |
| after | 69 | `8b885e05d94ead1300ca5902610bbd80bb433a3f384fcb70ddf2f4edaa3ed63e` |

**The two hashes are equal, and that is the result.** No program's verdict moved:
not a category, a feature vector, a local-known-function list, an `r2` flag or a
well-formedness error, at either level. §7.5 makes a changed verdict an
invalidating revision, so a documentation-only classifier change must produce
exactly this, and now it is measured rather than argued.

Round F proved the same thing a third way, independently: parsing both revisions
and removing only the module docstring gives byte-identical `ast.dump`, and
recompiling both without it gives an equal `marshal.dumps` digest.

## Not covered

Negative cases — the classifier's verdict is defined over positive programs, and
§7.3's refusals are the negative runner's instrument. The audit
(`scripts/goal0005_audit.py`) is a separate instrument and unchanged here.
