<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 024000Z FS1 package-env rebase sentinel fix

**Subject:** uncommitted WT vs `f79359f`  
(`nix/optp_out_stable.py::_rebase_rel_path`,  
`tests/provenance/test_optp_fs1_package_env_rebase_sentinel_024000Z.py`,  
Makefile `native-ghc-recipe` wiring, MANIFEST/SHA256SUMS hash updates)  
**Implement package:** `2026-09-01T024000Z-0020-rev49-c3-fs1-package-env-rebase-sentinel-fix`  
**Authorizing review / edit_bound:**  
`2026-09-01T023000Z-0020-rev49-c3-fs1-option-a-first-realization-harvest-review`  
**This package:** `2026-09-01T024500Z-0020-rev49-c3-fs1-package-env-rebase-sentinel-fix-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**ACCEPT-WITH-ERRATA** — WT implements exactly the 023 `edit_bound`: preserve
`('-', '=-')` in `_rebase_rel_path` before join/realpath/relpath (mirror
absolutize `abs_val`); failing-first + post-fix rebase and full FS1 compose
coverage for attached `-package-env=-` and separate `-`; adjacent relative
package-env still rebases; 081200Z untouched.

`fix_permitted=true`. Coordinator **may commit now** the scoped production +
024 test + Makefile wiring (+ `MANIFEST.json`/`SHA256SUMS` after staging the
new test and regenerating hashes). Rule-14 / build / retry / AC6 / push remain
**false**. `within_023_bound=true`. Do **not** open a Rule-14 retry from this
review — next is commit, then a **new** Rule-14 clearance.

## Findings

No findings.

## Bound checks (verified from code + 024000Z evidence; no Nix / no build)

| # | Check | Result |
| --- | --- | --- |
| 1 | Change is exactly 023 edit_bound (no broader FS1/FS2/option-b) | **PASS** — only sentinel early-return + docstring in `_rebase_rel_path`; Makefile adds 024 module only; no option-(b) abs prefix; FS2 SHADOW skip unchanged |
| 2 | Failing-first parent `f79359f` retained and green | **PASS** — `PARENT=f79359f` `git show` load; parent tests OK in `tdd-red-before-fix.log`; post-fix tests FAIL before fix |
| 3 | Attached/separate sentinels preserved through rebase + full FS1 compose | **PASS** — post-fix tests + `narrow-unittest.log` OK; code returns `value` for `('-','=-')` |
| 4 | Adjacent relative env still rebases; 081200Z not weakened | **PASS** — `test_rebase_still_retargets_relative_package_env_path`; `git diff f79359f -- …081200Z.py` empty |
| 5 | `make check`/`ready` green; recipe ambient failure set unchanged vs tip | **PASS-WITH-ERRATA** — ambient FAIL/ERROR set identical (`native-ghc-recipe-ambient-note.txt`); no `make check`/`ready` logs in 024000Z; this review did not re-run gates / did not launch builds |
| 6 | Did not launch Nix / use 021000Z / claim AC6 | **PASS** — implement.json `did_not_launch_nix` / `did_not_use_021000Z` / `ac6=false`; review did not launch |

**FACT (code):** live helper SHA
`695b915cdb79384b7e704579c003b688744cfed20f3f4a85e2be615bbecca4a1`
matches WT `nix/optp_out_stable.py` and 024000Z `live-helper.sha256`.

**FACT (unittest evidence):** parent failing-first green; post-fix red-before-fix
then narrow OK (`Ran 47 tests` OK in attached log — broader adjacent FS1
modules included).

## Errata (non-blocking)

1. `024000Z` package has no `make check` / `make ready` serial-gate logs;
   this review did not re-run those gates (no-build authorization).
2. New 024 test is still untracked → absent from `MANIFEST.json`/`SHA256SUMS`
   until `git add` + `make hashes`; current hash WT only refreshes Makefile +
   `optp_out_stable.py`. Commit must include post-stage hash regen.
3. `native-ghc-recipe` ambient red identical on tip `f79359f` (LIVE SHA pins /
   AUTHORIZED / shadow 3-tuple); not introduced by this sentinel fix.
4. `tdd-red-before-fix.log` also failed the adjacent-relative case under
   system `/var`↔`/private/var` skew; final test uses workspace-rooted tmp and
   is green post-fix — red log is imperfect but parent sentinel corruption
   remains proven.
5. Unrelated WT dirt (`.poll-out.txt`, stale evidence logs/pids) must not be
   committed with this slice.
6. Shared `_rebase_rel_path` preserve applies to all rebase callers (023 bound
   explicitly allows shared callers); no option-(b) / FS2 rewrite.

## Decisions

| Question | Decision |
| --- | --- |
| verdict | **ACCEPT-WITH-ERRATA** |
| fix_permitted (commit scoped WT?) | **true** |
| within_023_bound | **true** |
| rule14 / build / retry / ac6 / push | **false** |
| next_permitted_action | Commit scoped slice (+hashes); then **NEW** Rule-14 clearance — do not open retry here |

## Next permitted action

Coordinator may commit the scoped `_rebase_rel_path` sentinel preserve, 024
failing-first/post-fix tests, Makefile wiring, and regenerated
MANIFEST/SHA256SUMS after staging the new test. Then obtain a **new** Rule-14
/ build clearance before any retry. Do not Rule-14, Nix-oracle-build, claim
AC6, reuse 021000Z, or push from this review.
