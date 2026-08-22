<!-- SPDX-License-Identifier: Apache-2.0 -->
# Attribution scan (review-146..HEAD after wire tip correction)

Scan date: 2026-08-22. Corrected wire tip `10baaaa` is **clean**.

## Remaining violations (11 commits)

| Commit | Subject |
|--------|---------|
| `4df0173` | Update Goal 0020 after 490000Z base capture MAY review |
| `d30d500` | Record P-DET-OPTP-STAGE2-BASE capture isolated MAY review (490000Z) |
| `6578e44` | Add P-DET-OPTP-STAGE2-BASE capture proposal; preserve 0c76rq9 logs |
| `461b2e6` | Record P-DET-OPTP-STAGE2-MAKE first realization failure at base-4.22 |
| `e0d46f5` | Wire P-DET-OPTP-STAGE2-MAKE semantic helper (460000Z MAY) |
| `0687d04` | Update Goal 0020 after 460000Z semantic MAY review |
| `4cb87c7` | Record P-DET-OPTP-STAGE2-MAKE isolated MAY/MUST-NOT review (460000Z) |
| `249eea8` | Add P-DET-OPTP-STAGE2-MAKE semantic proposal from captured argv shapes |
| `0d72221` | Record aborted STAGE2-CONFIGURE preflight after trailer correction |
| `4858846` | Record the isolated P-DET-OPTP-STAGE2-CONFIGURE review: MAY wire |
| `c5c7df2` | Record the 50-commit gate review of 7edd669 |

Each contains `Co-authored-by: Cursor <cursoragent@cursor.com>` in commit
object body. Remediation deferred to a separate history-correction slice;
wire tip corrected via `git commit-tree` (not `git commit --trailer`).

## Clean tip

`10baaaaae432986dfb7bf8e69669c06a68d3cb79` — author/committer Moritz Angermann,
no forbidden attribution.
