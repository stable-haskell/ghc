<!-- SPDX-License-Identifier: Apache-2.0 -->
# Classifier verdicts before and after review round A's repairs, 2026-09-15

Freeze §7.5. A change to a category predicate is an invalidating revision; any
other classifier change records the verdicts before and after on every
committed program at both levels. This commit makes both kinds of change:

- **Revision 1 (freeze §14).** On the operator's decision, the P04 predicate
  now names one case expression. It needs a default together with a literal
  alternative, or a default together with two alternatives whose constructors
  are not unboxed (round A finding 3).
- **Well-formedness.** Sized shift counts are checked against their widths
  (finding 2). A floating value may reach an integer only through the two
  casts, a comparison, or a literal-only conversion (finding 4).
- **Docstring only.** The classifier's docstring is corrected (finding 11).

The audit's constructor-value check (finding 5) is not part of the
classifier's verdict.

## Method

Every positive program in `oracle/0005/corpus/` at `01fe94d1` (68
programs) was exported once with the frontend at `-O0` and `-O1`, with a
pragma-free reference module at each level. Both classifier versions then
classified the same documents:

* before: `scripts/goal0005_classify.py` at `01fe94d1`;
* after: the same file with this commit's repairs.

For each version, the canonical JSON of every program's verdict was collected
into one object keyed by program name and rendered with sorted keys. The
script ran outside the repository.

## Result

| Version | Programs | SHA-256 of the verdict object |
|---|---|---|
| before | 68 | `90833e876cee64867d3f6cbaab37c92b5a35df3f40a46c7778230b3b9760ea54` |
| after | 68 | `0780ae403622b58977f0e37fea9669a4a03b8b76fce6c46d01a7623364ce7cc6` |

The objects differ. Every changed program and key, from the run:

* `P11Chained/categories_at_both_levels: ["P01", "P04", "P07", "P11"] -> ["P01", "P07", "P11"]`
* `P11Chained/levels/-O0/categories: ["P01", "P04", "P07", "P11"] -> ["P01", "P07", "P11"]`
* `P11Chained/levels/-O1/categories: ["P01", "P04", "P07", "P11"] -> ["P01", "P07", "P11"]`
* `P12R2Result/categories_at_both_levels: ["P01", "P04", "P05", "P07", "P12"] -> ["P01", "P05", "P07", "P12"]`
* `P12R2Result/levels/-O0/categories: ["P01", "P04", "P05", "P07", "P12"] -> ["P01", "P05", "P07", "P12"]`
* `P12R2Result/levels/-O1/categories: ["P01", "P04", "P05", "P07", "P12"] -> ["P01", "P05", "P07", "P12"]`

## Round A finding 6: nested case scrutinees

Codegen makes a case continuation into a separate block, and so checks its
register capacity, only when a case with more than one alternative is itself a
scrutinee. The same export was scanned for that shape. No committed positive program has one at either level. GHC turns a shared case continuation into a join point in the documents, so the continuation capacity check (`Codegen.java`, `continuation of`) is not reached by any corpus program; a source candidate built for N08 became a join point `$j` at both levels as well.
