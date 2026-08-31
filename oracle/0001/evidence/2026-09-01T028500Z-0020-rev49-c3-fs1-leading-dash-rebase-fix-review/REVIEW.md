<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 028000Z FS1 leading-dash rebase fix

**Subject:** uncommitted WT vs `82da743`  
(`nix/optp_out_stable.py::_rebase_rel_path`,  
`tests/provenance/test_optp_fs1_leading_dash_rebase_028000Z.py`,  
Makefile `native-ghc-recipe` wiring, MANIFEST/SHA256SUMS hash updates)  
**Implement package:** `2026-09-01T028000Z-0020-rev49-c3-fs1-leading-dash-rebase-fix`  
**Authorizing review / edit_bound:**  
`2026-09-01T027000Z-0020-rev49-c3-fs1-package-env-sentinel-first-realization-harvest-review`  
**This package:** `2026-09-01T028500Z-0020-rev49-c3-fs1-leading-dash-rebase-fix-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**ACCEPT-WITH-ERRATA** — WT implements the 027 `edit_bound`: preserve
`value.startswith('-')` in `_rebase_rel_path` before join/realpath/relpath
(mirror absolutize `abs_val`); keep `('-', '=-')` explicit; failing-first +
post-fix coverage for `-optP-include`; adjacent relative `-optP` rem still
rebases; sentinels / SHADOW / package-db / FS1 compose controls green; 024
sentinel suite and 081200Z surface not weakened.

`fix_accepted=true`. `fix_permitted=true`. Coordinator **may commit now**
the scoped production + 028 test + Makefile wiring (+ stage remaining 028
post-fix gate logs and regenerate MANIFEST/SHA256SUMS). Rule-14 / build /
retry / same-drv-check / AC6 / push remain **false** until a **new** clearance
after commit. Do **not** open a Rule-14 retry from this review.

## Findings

No findings. Ambient recipe FAIL-set asymmetry is errata only (does not block).

## Bound checks (verified from code + 028000Z evidence; no Nix / no --check/--rebuild)

| # | Check | Result |
| --- | --- | --- |
| 1 | Change is exactly 027 edit_bound (no unrelated production churn) | **PASS** — only docstring + `startswith("-")` early-return after explicit sentinels/SHADOW in `_rebase_rel_path`; Makefile adds 028 module only |
| 2 | Parent `82da743` failing-first retained and green | **PASS** — independent load: parent yields `-optP../-include` / `../-include`; `ParentFailingFirst*` OK (2 tests); package `tdd-parent-failing-first-green.log` OK |
| 3 | HEAD preserves `-optP-include`, `('-','=-')`; relative rem rebases; compose controls | **PASS** — independent: HEAD `-optP-include`, sentinels, `-optP../hdr.h`; 12/12 028 unittest OK; 024 sentinel suite OK (9); narrow FS1 suite OK (51) |
| 4 | Live helper SHA matches expected | **PASS** — WT + 028 `live-helper.sha256` = `245a6cf981992ab8fcfd543199d28e49157bc0ad19d46a79d66b81fcf78d9bc4` |
| 5 | Narrow FS1 + make check/ready evidence in 028 | **PASS-WITH-ERRATA** — check/ready tails green; post-fix logs still `??` untracked at review time |
| 6 | Recipe FAIL-set note / ambient asymmetry | **PASS-WITH-ERRATA** — `identical=false`; head-only FAIL is LIVE SHA pin after intentional helper edit; does **not** block acceptance |
| 7 | did_not_launch_nix / did_not_reuse_025000Z / ac6 false / push false | **PASS** — implement.json + this review (no Nix, no --check/--rebuild, no push, ac6 false) |

**FACT (code):** `_rebase_rel_path` order is abs/empty → explicit `('-','=-')` → SHADOW → `startswith("-")` → join. Mirrors `abs_val` leading-dash preserve. Parent tip lacks the startswith guard.

**FACT (independent unittest):** Ran
`tests.provenance.test_optp_fs1_leading_dash_rebase_028000Z` — 12 OK;
`test_optp_fs1_package_env_rebase_sentinel_024000Z` — 9 OK.

## Errata (non-blocking)

1. `native-ghc-recipe` FAIL/ERROR sets are **not** byte-identical parent vs HEAD.
   Head-only FAIL (`test_rev43_materializes_headers_into_transformed_i_shadow`)
   is LIVE SHA pin class (`245a6cf9…` vs pinned prior hash) after the intentional
   helper edit — expected ambient red, same class as prior bounded helper fixes.
   Parent-only FAILs did not reproduce as semantic FS1 regressions on isolated
   HEAD re-run per 028 ambient note. Narrow FS1/024/028 suites green.
2. `serial-gates/post-fix-make-{check,ready}.{log,tail.txt}` and package
   `SHA256SUMS` are still untracked (`??`) while other 028 paths are staged —
   commit must `git add` those + regenerate root MANIFEST/SHA256SUMS.
3. Unrelated WT dirt (`.poll-out.txt`, stale evidence logs/pids under older
   packages) must **not** be committed with this slice.
4. This review did not launch Nix, did not re-run `make check`/`ready`, and did
   not run native-ghc `--check`/`--rebuild`.

## Decisions

| Question | Decision |
| --- | --- |
| verdict | **ACCEPT-WITH-ERRATA** |
| fix_accepted / fix_permitted (commit scoped WT?) | **true** |
| within_027_bound | **true** |
| rule14 / build / retry / same_drv_check / ac6 / push | **false** |
| next_permitted_action | Commit scoped slice (+stage post-fix gates + hashes); then **NEW** Rule-14/build clearance — do not open retry here |

## Next permitted action

Coordinator may commit the scoped `_rebase_rel_path` leading-dash preserve, 028
failing-first/post-fix tests, Makefile wiring, 028 evidence package (including
currently untracked post-fix gate logs), and regenerated MANIFEST/SHA256SUMS.
Then obtain a **new** Rule-14 / build clearance before any retry. Do not
Rule-14, Nix-oracle-build, same-drv-check, claim AC6, reuse 025000Z, or push
from this review.
