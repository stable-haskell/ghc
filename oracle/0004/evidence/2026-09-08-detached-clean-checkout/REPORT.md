<!-- SPDX-License-Identifier: Apache-2.0 -->
# Detached clean-checkout, re-run at `f3f94e8b`

Supersedes `2026-09-07-detached-clean-checkout/`, which Fable's completion
review found stale: it was taken when the suite had 160 tests, predates the
current `CHECKS` list, and therefore reported only one bare-clone failure
where there are three. **A provenance claim that has drifted from what it
describes is the same defect class as the rest of this goal**, so the old
report stays in place, superseded rather than quietly rewritten.

Method: `git clone --local --no-hardlinks`, `git checkout --detach f3f94e8b`,
no `.cache/`, no build products, `PYTHONDONTWRITEBYTECODE=1`.

## Goal 0004's own surface: reproducible

```
make backend-tests   rc=0   Ran 190 tests in 79.890s   OK
```

**Zero skipped.** The backend suite compiles its Java skeleton, emits,
verifies, sandboxes and executes from a bare checkout with no local state.
The skip count is the point: a green run that skipped everything looks
identical to one that tested everything.

## The full gate: three failures, none of them Goal 0004

| checkout | result |
|---|---|
| main | `make check-report` rc=0, **18/18 passed** |
| bare clone | `make check-report` rc=2, **15/18 passed** |

Nothing here is broken. Each bare-clone failure is an absent artifact, and in
every case the check **fails closed** rather than passing vacuously:

**`adapter-tests`** — `patches/ghc/sentinel/build/` is gitignored, so
`Sentinel.o` and `Sentinel.hi` do not exist in a clone. The test refuses to
read an absent or mtime-stale artifact as evidence that a compile ran, which
is the property it exists to enforce.

**`native-ghc-recipe`** — 3 failures of 632, all under `tests/provenance/`:
`test_original_copy_tree_preserved`,
`test_boundary_check_candidate_preservation_recorded`, and
`test_nondet_pair_hub_shas_match_classification`. These read evidence
directories under `oracle/` that are untracked, so a clone has none of them.
That is the Goal 0020 provenance stream, a separate goal's artifacts. (Also
`skipped=7` in that suite — noted, not investigated, since it is outside this
goal.)

**`d9c-attribution-probe-check`** — this one is **not** an artifact
dependency. Run directly in the same bare clone it gives **rc=0**; it failed
only inside `check-report`. That matches the d9c flake class already
characterised in this project, where the dominant mode was a fixture race
rather than a defect in the code under test. Recorded as a flake observation,
not as a bare-clone prerequisite, because one standalone pass does not
establish which it is — a single observation, not a rate.

## What this result does and does not say

It says Goal 0004's 190 tests are reproducible from nothing but the git
history, with nothing skipped. It does not say the whole repository gate is:
`make check` needs a sentinel build and the Goal 0020 evidence tree, and
neither is expressed as a make target. Recorded rather than fixed — both
belong to other goals, and widening 0004 to repair them is scope this goal
did not ask for.
