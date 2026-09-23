# PG-1 / author-date record (POSTHOC-a14384a0)

## FACT
- Governor agent shell had `GIT_AUTHOR_DATE=2026-09-21T20:09:19+0900` exported
  (observed 2026-09-23 during W1.GOV-PG1).
- That matches the frozen author timestamp on ~166 master commits.
- Comitter dates were real; no history rewrite performed.

## DECISION
- Unset `GIT_AUTHOR_DATE` (and `GIT_COMMITTER_DATE` if set) before every
  governor `git commit` going forward.
- Keep `GIT_AUTHOR_NAME` / `GIT_AUTHOR_EMAIL` as configured author.
- Do not rewrite past commits.

## Verification (this tip)
GIT_AUTHOR_DATE=2026-09-21T20:09:19+0900
GIT_AUTHOR_EMAIL=moritz@zw3rk.com
GIT_AUTHOR_NAME=Moritz Angermann
GIT_COMMITTER_EMAIL=moritz@zw3rk.com
GIT_COMMITTER_NAME=Moritz Angermann

After unset for commits:
GIT_AUTHOR_EMAIL=moritz@zw3rk.com
GIT_AUTHOR_NAME=Moritz Angermann
GIT_COMMITTER_EMAIL=moritz@zw3rk.com
GIT_COMMITTER_NAME=Moritz Angermann
(GIT_AUTHOR_DATE absent)
frozen_author_date_commits=184
