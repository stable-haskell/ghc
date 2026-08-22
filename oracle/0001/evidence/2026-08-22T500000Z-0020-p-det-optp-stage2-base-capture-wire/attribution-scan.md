<!-- SPDX-License-Identifier: Apache-2.0 -->
# Attribution scan (review-146..HEAD after wire tip correction)

Scan date: 2026-08-22. Corrected wire tip `1b7cc4d` is **clean**.

## Remaining violations (11 commits)

| Commit | Subject |
|--------|---------|
| `50238d7` | Update Goal 0020 after 490000Z base capture MAY review |
| `bf09f91` | Record P-DET-OPTP-STAGE2-BASE capture isolated MAY review (490000Z) |
| `644bdb6` | Add P-DET-OPTP-STAGE2-BASE capture proposal; preserve 0c76rq9 logs |
| `8265278` | Record P-DET-OPTP-STAGE2-MAKE first realization failure at base-4.22 |
| `184fdc5` | Wire P-DET-OPTP-STAGE2-MAKE semantic helper (460000Z MAY) |
| `efcaea2` | Update Goal 0020 after 460000Z semantic MAY review |
| `9b2453a` | Record P-DET-OPTP-STAGE2-MAKE isolated MAY/MUST-NOT review (460000Z) |
| `6dda3e0` | Add P-DET-OPTP-STAGE2-MAKE semantic proposal from captured argv shapes |
| `74a45b5` | Record aborted STAGE2-CONFIGURE preflight after trailer correction |
| `6c77737` | Record the isolated P-DET-OPTP-STAGE2-CONFIGURE review: MAY wire |
| `6bd704d` | Record the 50-commit gate review of 7edd669 |

Each contains `Co-authored-by: Cursor <cursoragent@cursor.com>` in commit
object body. Remediation deferred to a separate history-correction slice;
wire tip corrected via `git commit-tree` (not `git commit --trailer`).

## Clean tip

`1b7cc4d91546814db1953b32f4c3632970c7b975` — author/committer Moritz Angermann,
no forbidden attribution.
