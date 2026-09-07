<!-- SPDX-License-Identifier: Apache-2.0 -->
# H3 — the R4.1 reason-widening dropped the admitted-form half

**Regression I introduced**, found by an independent reviewer and confirmed
here against source before anything was changed.

## The defect

`validate.py`'s R5.1/R4.1 arms accept two reasons. Widening to include
`unclassified-stg-form` was correct for an **unadmitted** form —
`quotRemWord2#`, which R4.1 *mandates* be refused exactly that way. It was
applied to every form, so a refusal asserting that R4.1's table does not
classify a form **that table admits** validated clean.

Measured at HEAD, all seven admitted forms, via the suite's own fixture builder:

```
form=(#,#)  +#  +##  D#  I#  int2Double#  word2Int#   ->  CLEAN   (all seven)
```

Controls, same run:

```
unadmitted + unclassified   -> CLEAN    (R4.1 mandates this; correct)
denied form + unclassified  -> ['R5.1']
unnamed reason              -> ['R5.1']
```

The constant's own docstring already stated the invariant — *"A refusal citing
it names a form that is NOT admitted"* — and the comment four lines above the
arms names `form=+#` as the motivating case. Nothing checked either.

## The fix

A fourth arm, plus `ADMITTED_FORMS` in `validate.py`. The reader needs R4.1's
table to reject an incoherent refusal and cannot import the adapter, so this is
a **second copy** of an enumerated set — the drift this tree keeps paying for.
It is pinned to the spec table and to `refuse.ALLOW_FORMS` in both directions
by `test_spec_coverage.test_validate_ADMITTED_FORMS_matches_R4_1`.

## Red-green

```
arm neutered   ->  FAILED (failures=7)
arm restored   ->  Ran 91 tests  OK
```

Seven, not one: the defect was in the arm, not in any spelling, so a single
fixture would have been the enumerated set failing again. A control test pins
the R4.1-mandated refusal as still accepted, so the fix cannot silently become
a re-narrowing that reinstates the over-enforcement the widening removed.
