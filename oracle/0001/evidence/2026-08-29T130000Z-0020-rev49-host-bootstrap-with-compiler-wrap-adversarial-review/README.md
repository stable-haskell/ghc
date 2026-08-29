# 130000Z — Adversarial review of host `--with-compiler` bootstrap wrap

**Verdict: ACCEPT** (routing/capture boundary only).

- `fix_permitted`: true for independent per-flag cabal-e1 rewrite
- `launch_permitted_now`: false
- AC6: false

P1 must-fix in implement: independent flag plan/apply; dual-GHC0
failing-first tests. See `review.json`.
