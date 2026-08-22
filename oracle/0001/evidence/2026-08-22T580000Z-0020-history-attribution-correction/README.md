<!-- SPDX-License-Identifier: Apache-2.0 -->
# Controlled history attribution correction (post review-146)

Operator-authorized slice: rewrite canonical `master` history after annotated
`review-146` (`7edd669`) via `git commit-tree` only. Remove the exact trailer
line `Co-authored-by: Cursor <cursoragent@cursor.com>` from ten commit
messages; preserve every tree, parent order, author/committer identity and
dates, and all other message text.

## Scope

- `review-146` tag unchanged (`7edd669`).
- `commit-map.json`: complete old→new mapping for 47 rewritten commits.
- `worktree-inventory.md`: read-only inventory and branch ref reconciliation.
- Tracked embedded commit references updated to rewritten SHAs (excluding
  historical `570000Z` review-196 refusal record).
- Supersedes pre-correction SHAs documented in `570000Z` attribution
  assessment; does not alter file-content evidence hashes.

## Verification

- Attribution scan: zero forbidden trailers in `review-146..HEAD`.
- `tests/foundation/test_manifest.py::test_canonical_history_since_review_146_has_no_forbidden_attribution`.
