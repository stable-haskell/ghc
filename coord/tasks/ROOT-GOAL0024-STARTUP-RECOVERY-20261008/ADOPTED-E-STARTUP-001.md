# ADOPTED: Recovery exception E-STARTUP-001 (goal adoption only)

- Status: ADOPTED FOR GOAL ADOPTION ONLY per Root verdict
  `coord/verdicts/GOAL0024-RECOVERY-SCOPE-ROOT-20261008.json`
  (2223B / 4f0240d4af83d12f5d85b44262d891fd71447b4d7d82798367415ff4fbc37bc7,
  pins cited from Root message; file not present in this worktree).
- Scope: exactly one hunk / 16 adds / 0 deletes appended after goal line 278.
  Goal text itself is the reviewed bytes verbatim (header retains its
  as-reviewed PROPOSED wording); this record is the adoption instrument.
- Base: `goals/0024-primop-abi-block-resume-and-families.md`
  15208B / f14784612da33ecd55bddcbf190e62adb71d4edcacd7a173d9703a145d08afc2.
- Patch: 1294B / 7480382c7e4eb80c39a81a9acb633f134d07b4a0fe5a7f480a4d490267fb8b4c.
- Applied: 16179B /
  8ca90ab391b9efc8e81137cc0b560c1827bd50c47eaf7cfc8eea929159fd4763
  (matches Root independent in-memory apply).
- Review: `RESULT-REVIEW-REC-GOAL.md` 3310B /
  b368080070bb53f61375c03610b043890ddb9af474caed6a7acb63640604ee56,
  verdict ACCEPT, GAPS: NONE. Copy in this directory is byte-identical;
  original preserved at
  `coord/tasks/ROOT-H1-Q0-NATIVE-HANDOFF-FOUR-CORRECTIONS-20261006/`.
- Parent-RED baseline (meaningful RED accepted, carried unchanged, no rerun):
  Root verdict `coord/verdicts/GOAL0024-PARENT-RED-ROOT-20261008.json`
  (3111B / 61da596cf22416b9b40ead2cf3b3b555bb0ac0b477e7b995f0774709d0f41349,
  pins cited from Root message; file not present in this worktree).
  Transcript 1106B d788ef54 + RECORD 2300B 3b2b1144.
- Seed (preserved): parent-RED reproducer 12309B c69938bb.
- Preserved unchanged: acceptance criteria 1-13, protected tests/oracles,
  frozen source scope/interfaces (R4+R4D+R4E+R4F), tool pins, resource caps,
  gates, freeze. No source or Makefile changes in this commit. Other dirty
  bytes untouched (M Makefile; A scripts/frontend_reuse_check.py;
  A tests/e2e/test_frontend_reuse_contract.py; rest of untracked coord/).
- Remaining (Root-side): freeze-numbering of E-STARTUP-001, then fresh
  task/admission/extra3 dispatch. No W3, no heavy gate, no push.
