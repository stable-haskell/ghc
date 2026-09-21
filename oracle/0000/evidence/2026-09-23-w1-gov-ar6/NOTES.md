<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.GOV-AR6 — implemented-names regen + names gate

- Branch: `agent/grok/w1-gov-ar6-names`
- Base: master `80a4cf31` (after W1.12-r3 integrate)
- Authority: `coord/verdicts/W1.12-r3-64fbd51f.md` (Governor at integration: AR-6)
- Review: `coord/reviews/W1.12-r3-64fbd51f-INDEPENDENT-REVIEW.md` (AR-6/AS-5: names 247 vs Spec 265)
- Recorded: 2026-09-23

## Objective closed

1. Regenerated `primops/implemented-names.txt` and `implemented-specs.tsv` to
   **265** entries (= prior 247 + 18 W1.12 Array/SmallArray Spec names).
2. Fixed `scripts/generate_primops.py` vector-row trap: `implemented` is now
   `name in implemented and not is_vector_row(vector)`, so
   `Vec{Index,Read,Write}ByteArrayOp` rows stay `implemented=false` when the
   colliding Array names are present.
3. Names gate: `CompilerAbiCheck.implementedNamesMatchPrimops` compares
   names/specs to `Primops.names()` / Spec arity-results and asserts zero
   vector-implemented table rows. `check_primops.py` also refuses vector
   implemented flags. Unit test
   `test_vector_bytearray_rows_not_marked_implemented` is failing-first.

## Failing-first (vector trap)

Before the flag change, parsing with
`{indexArray#,readArray#,writeArray#}` in the implemented set marked all three
`Vec*ByteArrayOp` rows `implemented=True` (see `failing-first-vector-trap.txt`).
After the fix, the same probe marks only the scalar Array rows.

## Inventory

| Surface | Count |
|---|---|
| `Primops.names()` production | 265 |
| `implemented-names.txt` | 265 |
| `implemented-specs.tsv` | 265 |
| table `implemented=true` distinct names | 265 |
| vector rows with `implemented=true` | 0 |

`SPEC_ABI` / `SPEC_INVENTORY_DIGEST` unchanged (W1.12 pins). Spec digests and
array corpus not touched.

## Gates (VERIFIED-BY-EXECUTION)

See `GATES.txt`.
