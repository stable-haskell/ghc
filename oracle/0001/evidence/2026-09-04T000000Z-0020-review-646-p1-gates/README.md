<!-- SPDX-License-Identifier: Apache-2.0 -->
# review-646 P1 remediation — gates package

Records the closing state of the review-646 window. `ac6: false` — this package
records repairs and gate evidence, not a reproducibility bind.

## What was repaired

**P1-1.** `tests/provenance/test_optp_stage2_rev43_build_include_materialize_060000Z.py`
raised `SkipTest` in `setUpClass` whenever the live `nix/optp_out_stable.py`
diverged from the pinned `REV43_SHA` `d0919f64...`. The helper had moved to
`4dc4e509...` through legitimate revisions, so the module reported
`Ran 0 tests ... OK (skipped=1)` from inside `make check`: green, covering
nothing, blind to a Rev43 materialization regression.

Repair: historical pin re-anchored to the committed frozen snapshot
`optp_out_stable_at_8fba538.py`; class-level skip deleted; `setUpClass` still
loads the LIVE helper so all behavioural assertions exercise production code.

**P1-2.** Three modules added in this window were unreachable from `make check`
and are now wired into `native-ghc-recipe`.

## Instrument defects corrected in the same window

1. **`${PIPESTATUS[0]}` is a bashism.** This host's shell is zsh, where the
   array is lowercase and 1-indexed, so the expansion yields an EMPTY STRING.
   Every exit code captured that way was vacuous. This is the mechanism by
   which `4976ef6` was committed on a red gate. Gates below were run without
   pipelines so `$?` is unambiguous.

2. **Worktree gates are weaker than main-tree gates.** `.cache/` is gitignored
   and therefore absent from any `git worktree`, so tests depending on forensic
   inputs skip silently. The same module: 16 tests / 5 skips in a worktree,
   16 tests / 0 skips in the main checkout. A delegate's green must be
   re-established in the main tree before it is cited. See
   `agent-scratch/review-646/WORKTREE-GATE-CAVEAT.md`.

## Manifest completion, stated not silent

`MANIFEST.json` here adds `ERRATA.md` and `review.json` under the
`2026-09-03T120000Z-0020-review-646-findings` package. Both are tracked at
`cd2cde2` but absent from that commit's manifest, so **`make validate` FAILS at
`cd2cde2`** and passes here. That is the ERRATA item-2 shape recurring inside
the commit that recorded the remedy: `cd2cde2` was verified with `make check`
and `make ready`, but `make validate` was never run.

## Review

Read-only adversarial review by Fable 5.1: **APPROVE, no caveat**. Six findings,
all P3. Three applied: the vacuous-pass guard, the `test_frozen_snapshot_is_rev43`
rename, and a docstring correction. Its handoff validation passed
(goals 21, files 7034).

The guard matters: `_i_shadow_paths` computes `cwd / argv[i+1]`, and
`Path(cwd) / "/abs" == "/abs"`. Had the helper ever stopped rewriting the
build/include `-I`, the selector would have chosen the SOURCE directory — which
also contains the `nested/extra.h` the test itself writes — and the assertion
would have passed for the wrong reason. Negative-controlled: breaking the guard
fails the module; restoring it passes.

## Not in scope, deliberately

- The 124 provenance modules repo-wide that never execute in `make check`.
  Separate triage: wire, re-anchor, or archive-with-reason, per module. Not
  bulk-wired.
- Six sibling modules (rev44 characterization + materialize, rev45/46/47
  materialize, rev49 stage1 configure) share the SHA-gated-skip shape and carry
  `not_copied` assertions that will need the same inversion decision.
- `artifacts/native-ghc/manifest.json` carries
  `project_git_commit_id = "GIT_COMMIT_ID"`, an unsubstituted placeholder in a
  provenance field.
