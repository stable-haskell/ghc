<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: 45-commit gate review since review-146

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. **Do not place annotated `review-196`.**

| Item | Value |
|---|---|
| Review | `0020-review-196` |
| Base / reviewed snapshot | `94f49e9af87a07efbf3036f96a7eb5de0a137a15` |
| Since tag | `review-146` on `7edd669` (45 commits) |
| Isolation | worktree `agent/cursor/0020-review-196` |

## Verdict

**REFUSE** annotated `review-196` on `94f49e9`.

Tag-blocking snapshot-unsafe highs:

1. **AGENTS-12 / attribution:** ten canonical commits in `review-146..HEAD`
   carry exact `Co-authored-by: Cursor <cursoragent@cursor.com>` trailers.
   Remediation requires operator-authorized history correction (forbidden in
   this gate) or explicit operator waiver recorded outside this review.
2. **Scaffold regression:** `make validate` fails on HEAD; `make check` fails.
   At `review-146`, coordinator recorded passing `make check`. MANIFEST /
   SHA256SUMS are out of sync with committed tree.

Carry-forward highs from `review-146` (AC6 empty, stale
`artifacts/native-ghc/manifest.json`, F13 `GIT_COMMIT_ID`, OPTP partial
`pgcg3a3n`) block Goal 0020 completion but do not alone refuse the tag.

## After remediation

Permitted next work (still frozen until tag): operator resolves attribution
and scaffold findings; then coordinator may place `review-196` and unfreeze
540000Z capture enablement wire per 550000Z MAY. No E6/E7. No Goal completion.
