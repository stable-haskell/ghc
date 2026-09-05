# Pretty-printer and semantic diff — integration review

Delegate: grok, worktree `.worktrees/0002-overlay`, based on `77749bff`.
Deliverable: `view.py`, `test_view.py`, plus `cli.py` and `test_single_model.py`
edits. Reviewed AGAINST SOURCE and re-run in the MAIN checkout, not the
worktree, where `.cache/` is absent and tests can skip silently.

## Accepted, and why

- `view.py` defines no dataclass and never calls `parse`. The one-model
  constraint (R1.6 / AC9) holds, and grok added `view.py` to
  `test_single_model.py`'s `MODULES` itself — it put its own file under the
  constraint rather than exempting it.
- `cli.py` is a clean additive superset: two subcommands plus a shared
  `_read_bundle`, no edit to any existing path.
- Its diff controls are REAL, verified independently rather than taken from its
  report: mutating `diff` to always answer "no change" kills 10 tests; mutating
  it to never answer "no change" kills 2. Both directions are guarded.

## Defect found in review — a false POSITIVE claim

`_semantic()` projected modules, exports, refs, statuses and digests, but NOT
the other headers. So two documents differing only in `scheme` — the identity
encoding itself — or in `unit`, `kind`, or a `requires` feature compared
semantically equal, and `diff` answered:

    order-only; not different

That is a positive claim, and false. Reproduced on the shipped bundle for all
three of `kind`, `scheme` and `unit`. Fixed by putting `tuple(sorted(b.headers))`
in the projection — SORTED, so a header reorder stays order-only while a value
change does not — and by reporting added/removed/changed headers in the diff
body. A control test asserts the reorder case still reads order-only, so the
repair did not turn every reordering into a false difference.

## Second defect — the third read site was unguarded

`_read_bundle` is a THIRD place `cli.py` reads a file. Round 1 fixed an
undecodable-input traceback; round 2 recorded that fix being reintroduced
because nothing guarded it; the AC10 confirmation round found both then-existing
sites unguarded. The new site arrived with the same handler and, again, no
fixture: mutation showed narrowing it to `except (OSError,)` broke no test.
Fixtures added at both entry points, with the diff case exercising the SECOND of
its two reads.

This is the fourth appearance of one class. Grepping for the class rather than
re-reading the instance is what found it.

## Closing state

74 tests green in the main checkout. Mutation matrix, isolated mirror,
`PYTHONDONTWRITEBYTECODE=1`, control SURVIVED: 13 of 13 mutations killed by
their own fixtures, including all three `cli.py` read sites independently.
