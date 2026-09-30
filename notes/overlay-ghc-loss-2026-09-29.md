<!-- SPDX-License-Identifier: Apache-2.0 -->
# Note: overlay GHC build lost (2026-09-29)

FACT: `.worktrees/0002-overlay/` — the only built overlay GHC with the
`-ddump-adapter-stg` hook
(`.cache/ghc-overlay/src/_build/dist/bin/ghc`) — was removed on 2026-09-29
at 17:02:19 +0900 (parent directory mtime; no entry added since Sep 16, so
the mtime marks a removal). The actor is unidentified: no logged Muse,
Codex, or Claude session, shell history, or cron entry records the removal;
the governor's own session and subagents verifiably ran no such command.
Branch `agent/grok/0002-overlay` (tip `0e417a28`, Sep 6) is intact, so
sources can be re-checked-out; the built compiler cannot — it was an
uncommitted build product.

CONSEQUENCE: Goal 0003 AC8 evidence re-runs are no longer locally
reproducible. The three `patches/ghc/ac8_*rerun.py` scripts and the
`patches/ghc/corpus/Makefile` `verify-overlay` target fail closed with an
explicit "overlay GHC missing" message (exit 3 / exit 2 respectively, as
before — message text only). Gates are unaffected: `corpus-phase-check`
runs the committed-artifact subset, and no test asserts the old message.
`docs/testing/GOAL-0003-FREEZE.md` still references the overlay path; it is
frozen and is left as the audit trail.

RECOVERY (operator decision required): Time Machine local snapshot
`2026-09-29-050516` (05:05, before the removal) very likely contains the
build; restore from it, or rebuild the overlay GHC if a later goal needs
live re-runs. Rebuild only on need (operator decision).

RULE (standing): no worktree or `.cache` removal without explicit operator
approval.

Authority: `coord/verdicts/OPERATOR-DECISION-BATCH1-TRIAGE-2026-09-30.md`
item 1.
