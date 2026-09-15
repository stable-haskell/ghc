<!-- SPDX-License-Identifier: Apache-2.0 -->
# Classifier verdicts before and after `loops`, 2026-09-15

Freeze §7.5: after the first corpus program is committed, a classifier change
that touches no category predicate and no feature vector records, in its
commit, the verdicts before and after on every committed program at both
levels. A changed verdict would be an invalidating revision.

The change adds `loops(entry, docs)` to `scripts/goal0005_classify.py`, for
freeze §9, and per-body counters inside `Walk`. `classify` is unchanged in
code path and output.

## Method

For every positive program in `oracle/0005/corpus/` at `1c4a3ec0` (67
programs), the frontend exported the documents at `-O0` and `-O1`, and a
pragma-free reference module was built at each level. Both classifier versions
classified the same exports:

* before: `scripts/goal0005_classify.py` at `1c4a3ec0`;
* after: the same file with `loops` added, as committed with this record.

For each version, the canonical JSON of every program's verdict was collected
into one object keyed by program name and rendered with sorted keys. The
script did this outside the repository.

## Result

| Version | Programs | SHA-256 of the verdict object |
|---|---|---|
| before | 67 | `c01edddd7a61c03450e68e7aa87ab36f717f466816eacaa7c2da571b875dcbbf` |
| after | 67 | `c01edddd7a61c03450e68e7aa87ab36f717f466816eacaa7c2da571b875dcbbf` |

The two objects are byte-identical. No verdict changed: not a category, not a
feature vector, not a well-formedness error, not a local known function set,
not an R2 flag.
