<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 019000Z FS1 option-(a) repair → fix permission

**Subject:** uncommitted WT vs `9ab6499`  
(`nix/optp_out_stable.py`, 015/017 provenance tests)  
**Implement package:** `2026-09-01T019000Z-0020-rev49-c3-fs1-source-argv-option-a-implement`  
**Authorizing review:** `2026-09-01T018000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review`  
**Prior reject:** `2026-09-01T019500Z-0020-rev49-c3-fs1-source-argv-option-a-fix-review`  
**This package:** `2026-09-01T020000Z-0020-rev49-c3-fs1-source-argv-option-a-fix-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**ACCEPT-WITH-ERRATA** — 019500Z P0/P1/P2 are closed on the repaired working
tree. Option-(a) basename + `exec_cwd`=module dir survives both absolutize
sites while FS2 relative `SHADOW_DIRNAME` `-I`/`-optP` remain relative and
SHADOW-prefixed on the full `ghc_argv_after_transform` compose path.

`fix_permitted=true`. Coordinator **may commit now** the scoped production +
015/017 (+ `MANIFEST.json`/`SHA256SUMS` if required by the already-green
`make hashes` gate), excluding unrelated WT dirt. Rule-14 / build / retry /
AC6 / push remain **false**. `within_018_bound=true`.

## Findings

No findings.

## 019500Z blocker disposition

| ID | Prior | Disposition |
| --- | --- | --- |
| P0 | FS1 rebase + `abs_base=exec_cwd` destroyed FS2 relative SHADOW `-I`/`-optP` | **CLOSED** — probe + `test_fs1_fs2_full_compose_keeps_shadow_relative_i_and_optp`: `-optP.p-det-optp-out-stable/include/x.h`, `-I.p-det-optp-out-stable/include`; basename `PathSens.hs`; `exec_cwd`=module dir |
| P1 | Unauthorized second-site `abs_base=exec_cwd` | **CLOSED** — `ghc_argv_after_transform` re-absolutizes with `absolutize_non_optp_path_args(argv_out, cwd)` (package cwd); no `abs_base = exec_cwd` in WT |
| P2 | Missing full-path FS1+FS2 composition test | **CLOSED** — new 017 preserve test exercises full compose |

## Bound checks (verified from code + probe + unittest)

| # | Check | Result |
| --- | --- | --- |
| 1 | `$out` abs `.hs` → basename + `exec_cwd`=module dir | **PASS** |
| 2 | Survives both absolutize sites | **PASS** |
| 3 | Bare-filename early-return preserved | **PASS** (017) |
| 4 | Non-`$out` absolute Haskell sources preserved | **PASS** (017) |
| 5 | `-package-db` preserved | **PASS** (017) |
| 6 | FS2 `-I`/`-optP` SHADOW relative on full compose | **PASS** (probe + 017 compose) |
| 7 | Cabal/find-module cases preserved | **PASS** (017 GHC arms) |
| 8 | Parent `46397aa` failing-first retained | **PASS** |
| 9 | expectedFailure removed; gap tests ordinary green | **PASS** |
| 10 | No option (b); second site package cwd | **PASS** |

**FACT (probe):** full-path argv with `$out` `.hs` + `-optP$out/include/x.h` +
`-I$out/include` yields basename + module `exec_cwd` and SHADOW-relative
`-I`/`-optP` (not absolute, still `SHADOW_DIRNAME`-prefixed). Live helper SHA
`e4110479771feb5855eec7612e8a4403df0ee1937b6c6ad40d5398f5c5d44715`.

**FACT (unittest):** 017 (18) + 015 (12) all OK in this review environment.

## Errata (non-blocking)

1. `019000Z` README still mentions `abs_base = exec_cwd or cwd` (stale vs
   repaired code / `implement.json` `second_absolutize_abs_base=package_cwd`).
2. `native-ghc-recipe` ambient red identical to tip `9ab6499` (LIVE SHA pin
   / AUTHORIZED / shadow 3-tuple); not introduced by option-(a).
3. H1 live Format/MonthDay closure remains false; AC6 remains false.
4. 018 empty cabal option-a/relative control-log errata unchanged.
5. WT also dirty on `MANIFEST.json`/`SHA256SUMS` (hashes) and unrelated
   evidence/artifacts — commit only the FS1 slice (+ hashes if gated).
6. This review did not re-run `make check` / `make ready` / Nix build; relies
   on 019000Z gate logs plus fresh narrow unittest + compose probe.

## Decisions

| Question | Decision |
| --- | --- |
| verdict | **ACCEPT-WITH-ERRATA** |
| fix_permitted (commit scoped WT?) | **true** |
| coordinator may commit now? | **yes** (scoped FS1 production+tests[+hashes]) |
| within_018_bound | **true** |
| option_b / FS2 rewrite / live closure | **false** |
| rule14 / build / retry / ac6 / push | **false** |

## Next permitted action

Coordinator may commit the scoped option-(a) production edit and flipped
015/017 tests (and hash manifests if part of the green gate), then continue
ordinary goal workflow. Do not Rule-14, Nix-oracle-build, claim live closure,
apply option (b), or push from this review.
