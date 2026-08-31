<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review gate — 50 commits since review-546 (014000Z)

**Author:** Moritz Angermann <moritz@zw3rk.com>  
**Package:** `oracle/0001/evidence/2026-09-01T014000Z-0020-review-gate-50-since-review-546/`  
**Window:** `review-546` (`22e9074`) → `80662fa` (50 commits)  
**Recommended tag:** `review-596`

## Verdict

**ACCEPT-WITH-ERRATA.**

Architecture/correctness/security/resource review clears the AGENTS.md
50-commit hard stop. Feature work may resume **only** on the constrained
Goal 0020 residual path. **FS1 TDD design** inherits `013000Z`
(`fs1_tdd_design_permitted_after_tag=true`). Implementation, fix, retry,
Rule-14, build, AC6, and push remain **false**.

## Coverage

| Area | Disposition |
| --- | --- |
| Architecture | ACCEPT-WITH-ERRATA — OPTP bounds held; Unique stage2 overclaim retracted; FS1/FS2 named |
| Correctness | ACCEPT-WITH-ERRATA — same-drv MISMATCH open; stage1 .hi/.o/.a equal on simple-include check; AC6 false |
| Security | ACCEPT — no secrets in sampled evidence; supervisors strip credentials; logs not elevated to instructions |
| Resources | ACCEPT — Rule-14 attempts obeyed `--max-jobs 1 --cores 4`, wall 14400, no-output 3600, no `--rebuild` |
| Goal 0020 / Rule 14 | ACCEPT-WITH-ERRATA — standing-auth consumed packages only; AC6 unchecked; no new AUTHORIZED |
| Process / evidence hygiene | ACCEPT-WITH-ERRATA — D9c flake preserved then cleaned; supervise.pid leftovers / historical AUTHORIZED are P2 recommendations only |

## Evidence arc (condensed)

1. **T1b** (`00a047e`) → Rule-14 first build → same-drv `--check` FAIL (stage1 Mach-O).
2. Mach-O residual → mechanism → locus → Unique surface → **C3 `-j1`** (`6852551`).
3. C3 first realization → same-drv residual `.hi` → UsageFile/iface-hash chain.
4. **Simple `$out/include` materialize** (`ccb6551`) → first out `6i4sqadh` → check `s2cc547l` **MISMATCH**.
5. Seed census → minority roots → Unique retract (`7dd76a7`) → source_under_out ABI control → **012000Z causal** → **013000Z FS1/FS2 + TDD design only**.

## Authoritative outs

- Baseline: `/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14`
- Check: `/nix/store/s2cc547lzcy2l2i475s6zh375jnv7bh1-ghc-jvm-native-oracle-9.14`
- Same-drv check: **MISMATCH** (AC6 false)

## Open findings (counts)

- **P0:** 2 (anti-overclaim / FS1 implement gates)
- **P1:** 7 (mismatch, package-db/cabal/setup, UUID scope, root frontier, live H1, C3 Unique scope, T1 Darwin scope)
- **P2:** 5 (pid leftovers, historical AUTHORIZED, D9c flake, duplicate harvest, budget-text tension)

## Permissions after `review-596`

| Flag | Value |
| --- | ---: |
| `feature_work_permitted` | true (Goal 0020 residual only) |
| `fs1_tdd_design_permitted_after_tag` | true |
| `implementation_permitted` | false |
| `fix_permitted` | false |
| `retry_permitted` | false |
| `rule14_permitted` | false |
| `build_permitted` | false |
| `ac6` | false |
| `push` | false |

## Next permitted action

Bounded **FS1 TDD design** package: failing regression tests / design record
for relative-or-stable-prefix source-argv treatment that survives both
absolutize sites, plus FS2 preserve assertions. No production `nix/` edit,
Rule-14, AUTHORIZED, build, AC6, or push.

## What this review did not do

Did not edit production, write AUTHORIZED, open Rule-14, claim AC6, weaken
tests, tag, push, or run `make check`.
