<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.GOV-trailer-check IWFU wire — 2026-09-24

**Authority:** `coord/verdicts/W1.GOV-trailer-check-e2df45ea.md`
(INTEGRATE-WITH-FOLLOW-UPS). Tip content landed on master as cherry-pick
`fbd31993` (same tree/message as `e2df45ea`) after W1.11 FF `79e34ec5`.

## Wiring

- `.githooks/commit-msg` — staged-path trailer check + attribution refuse
- `scripts/worktree_bootstrap.py` — sets `core.hooksPath=.githooks` on git dests
- `scripts/pre_integrate_trailer_check.py` / `make pre-integrate-trailer-check TIP=`
  — run over `master..tip` before Spec-touching fast-forward
- Main tree: `git config core.hooksPath .githooks` (local)

## Refused attempt (recorded)

See `REFUSED-mid-line-trailer.txt`: mid-line `Goal-0005-Category:` against
`jvm/compiler/.../Primops.java` → exit 1.
