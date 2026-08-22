<!-- SPDX-License-Identifier: Apache-2.0 -->
# Attribution assessment (review-146..HEAD)

Independent read-only assessment of forbidden trailers against AGENTS.md
rule 12 and the no-shared-history-rewrite policy.

## Method

```bash
git log review-146..HEAD --format='%H' | while read c; do
  git log -1 --format='%B' "$c" | rg -q '^Co-authored-by: Cursor <cursoragent@cursor.com>$' \
    && echo "$c $(git log -1 --format='%s' "$c")"
done
```

Author/committer on all 45 commits: `Moritz Angermann <moritz@zw3rk.com>`.

## Exact ten violations

| Commit | Subject |
|--------|---------|
| `c5c7df263746b55344c2e812c1da0e8dfc747c30` | Record the 50-commit gate review of 7edd669 |
| `48588463d9059e8b6268ffc94003d3799e17258d` | Record the isolated P-DET-OPTP-STAGE2-CONFIGURE review: MAY wire |
| `249eea858c08fda092d6461efa0f9e46715ceb28` | Add P-DET-OPTP-STAGE2-MAKE semantic proposal from captured argv shapes |
| `4cb87c7eb807d4ec4d88b3009920f20e7e8d4e69` | Record P-DET-OPTP-STAGE2-MAKE isolated MAY/MUST-NOT review (460000Z) |
| `0687d040fa4ecbb21e4791c39b120b3706f318ac` | Update Goal 0020 after 460000Z semantic MAY review |
| `e0d46f5c82bcd48773e4cd127e92c8b0273b18cd` | Wire P-DET-OPTP-STAGE2-MAKE semantic helper (460000Z MAY) |
| `461b2e65e3727110eb22d01b5d727a09ee88cd81` | Record P-DET-OPTP-STAGE2-MAKE first realization failure at base-4.22 |
| `6578e44dd65470d3bcab3588019681de1aee2f73` | Add P-DET-OPTP-STAGE2-BASE capture proposal; preserve 0c76rq9 logs |
| `d30d500646861366aa4f2bd084362c43783b9bce` | Record P-DET-OPTP-STAGE2-BASE capture isolated MAY review (490000Z) |
| `4df017391294fbb3070d4f748b457cfd28ca802c` | Update Goal 0020 after 490000Z base capture MAY review |

Each body contains the exact trailer line (not merely prose mentioning it).

## Non-violations

- `0d72221` documents trailer **removal** in prose; no forbidden trailer line.
- `ba9612e`, `10baaaa`, and all commits `ba848ca`..`94f49e9` are clean
  (commit-tree discipline after preflight aborts).

## Rule 12 vs no-history-rewrite

| Requirement | Assessment |
|-------------|------------|
| AGENTS.md rule 12 | Violated in ten immutable commit objects on `master`. |
| Git policy (no rewrite) | Forward `commit-tree` cannot erase existing trailers; correction needs new commit chain or filter rewrite. |
| review-146 baseline | Coordinator explicitly certified zero Co-authored-by for the prior window; this window regressed. |

## Remediation authority

**Option A (preferred):** Operator authorizes a separate isolated
history-correction slice (explicit rewrite permission) to replace the ten
commit messages without changing trees, then re-validate attribution scan.

**Option B:** Operator records an explicit waiver in goal/ADR accepting the
contaminated window with a regression guard (commit-message scan test) and
strict forward commit-tree-only discipline. Reviewer does not recommend
waiving without operator record.

This gate integrates evidence only; it does not perform correction or waiver.
