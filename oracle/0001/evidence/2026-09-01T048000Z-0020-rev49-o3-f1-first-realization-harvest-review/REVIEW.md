<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 048000Z Goal 0020 O3+F1 first-realization harvest

Author: Moritz Angermann <moritz@zw3rk.com>

## Ask

Decide, after one supervised first realization under `046000Z` clearance:

1. whether the harvest is accepted as a **valid successful first realization**;
2. whether the supervisor `--store local` false-negative class holds;
3. `ac6=false`, `push=false`, `same_drv_check_permitted=false`;
4. `retry_permitted` / `rule14_permitted` / `build_permitted` remain false
   for a **new** attempt (046 consumed once);
5. first-realization success is **not** reproducibility; 34 and 88 stay
   uncovered;
6. this review itself must not launch nix / claim AC6 / run `--check` /
   `--rebuild` / write `AUTHORIZED` / push.

Coordinator harvest claims were **re-checked**, not copied.

Labels: **FACT**, **INFERENCE**, **HYPOTHESIS**.

## Subject

| Field | Value |
| --- | --- |
| Standing-auth package | `2026-09-01T047000Z-0020-rev49-o3-f1-first-realization-standing-auth-package` |
| Clearance consumed | `2026-09-01T046000Z-0020-rev49-o3-f1-first-realization-rule14-clearance-review` (`ACCEPT-WITH-ERRATA`; `attempts_permitted=1`) |
| Bound semantic HEAD | `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1` (`7edd4e1`) |
| Tip at launch | `9db0494b493d80e045efb64c1d7903bed0f9dcfd` |
| Helper SHA-256 | `92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302` |
| NEW drv | `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv` |
| Realized out | `/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14` |
| Live status | **valid first realization** (nix exit 0, full build, out-link, daemon path-info/hash, `bin/ghc`) |
| Failure class | none (success); supervisor probe false-negative only |

## Independent verification (FACTS)

This review did **not** run `nix-build` / `nix build`, did **not** write
`AUTHORIZED`, did **not** push, and did **not** run same-drv `--check`.
Read-only queries used: `test -e`, `readlink`, `bin/ghc --version`,
file SHA-256, `nix path-info` (daemon), `nix-store -q --hash` /
`--deriver`, and a reproducing `nix path-info --store local` (exit 1).

### Clearance / attempt

| Check | Evidence |
| --- | --- |
| `AUTHORIZED.consumed` names 046000Z + drv `q4gx04np…` + out `frvy7jwa…` + attempt 1 | subject `AUTHORIZED.consumed` |
| Live `AUTHORIZED` absent in the subject package | `test -e` false |
| argv matches 046 (offline, `substitute false`, max-jobs 1, cores 4, no `--rebuild`/`--check`) | `launch-command.json`; wrapper L1; `supervise_nix_build.py` `ARGV` |
| Exactly one `child_started` (pgid **84400**) | `wrapper.log`; `child-pgid.json` |
| Durable supervisor from launch (pid **84399**); no reattach | `wrapper.log`; `reattach_used=false` |
| No second nix attempt | single `child_started`; `peak_nproc=1` |
| Supervisor and child gone now | `ps -p 84399/84400` empty |
| Tip `9db0494` is docs-only after `7edd4e1` | `git diff --name-status`: `MANIFEST.json`, `SHA256SUMS`, `docs/progress/index.html`, plus 044/045/046 evidence packages; no `nix/` / `flake.*` / tests / goals / ADRs |
| Helper SHA-256 identical at `7edd4e1`, `46766ee`, `9db0494`, worktree, store `zxx400dm…` | `92511ff4…` |
| `native-ghc.nix` / `flake.nix` / `flake.lock` blobs unchanged vs `f940e27` | `4492440a…` / `32d25ed9…` / `e4ba0477…` |
| 046 preflight allowed docs-only tip movement if helper/drv hold | 046 REVIEW.md preflight item 1 |

**FACT:** 046 `attempts_permitted=1` is consumed. Clearance is not reusable.

### Store / harvest (this review; no nix launch)

| Check | Independent result |
| --- | --- |
| drv exists | yes (`q4gx04np…`) |
| out exists | yes (`frvy7jwa…`); complete store directory (no incomplete sibling) |
| `bin/ghc` | present, Mach-O arm64, ~161 MiB |
| `bin/ghc --version` | `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)` |
| out-link | `.cache/native-ghc-standing-auth-rev49-o3-f1-first-realization` → expected out |
| daemon `nix path-info` | `/nix/store/frvy7jwa…` (exit 0) |
| `nix-store -q --hash` | `sha256:1yl8j2dhkdwda4cjflzljxqswhqcxa1y5yh9yibsgp02cpgjwydn` |
| `nix-store -q --deriver` | `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv` |
| daemon `nix path-info --json` | `narHash=sha256-tnku32UC3KdX9An64oPqDEOucZf0UycZUY23CZuQiPo=`; `narSize=6974776008`; `ultimate=true` |
| `--store local` | **exit 1**; `opening lock file "/nix/var/nix/db/big-lock": Permission denied` |
| nix builder exit | 0 (`outcome.json` / wrapper footer `nix_exit=0`) |
| wall | 4152.636992208 s (~4153 s) < 14400 |
| builder log | stderr 278620 bytes; stdout `nix-build.log` empty (`nix build -L` on stderr) |
| full build, not substitution | `this derivation will be built:` + `building '/nix/store/q4gx04np…drv'…` |
| `buildPhase completed in 1 hours 8 minutes 1 seconds`; `fixupPhase completed in 38 seconds` | stderr tail |
| `--check` / `--rebuild` in builder/wrapper logs | **absent** |
| helper in realized out | `e4-host-ghc/bin/optp_out_stable.py` and `e4-bootstrap-ghc/bin/optp_out_stable.py` both `92511ff4…` |
| `GIT_COMMIT_ID` in `ghc --info` | placeholder `GIT_COMMIT_ID` (not the bind) |
| old FS1 out `6zcyg977…` still present | distinct; cannot evaluate O3+F1 |
| harvest JSON | `valid_realization=true`; `supervisor_false_negative=true`; `ac6=false` |

### Supervisor false negative (FACT)

`supervise_nix_build.py` `evaluate_success` probes with:

`nix path-info --store local <EXPECTED_OUT>`

On this multi-user Nix host that fails with `opening lock file "/nix/var/nix/db/big-lock": Permission denied`, so raw `outcome.json` recorded `success=false`, `path_info_ok=false`, `valid_realization=false`, wrapper `done exit=1`, despite `nix_exit=0`, correct out-link, and `bin_ghc_ok=True`.

This review independently reproduced that `--store local` failure (exit 1) and independently confirmed daemon `path-info` + `nix-store -q --hash` + `bin/ghc`. Harvest `outcome.corrected.json` is the correct success record. **False negative; realization is valid.** Same class as 030/031.

`evaluate_success` treats `stop_reason in (None, "completed")` as `nix_ok`. Wrapper `stop=None` is normal completion, not a timeout/kill. **FACT.**

### Post-harvest gates (FACT)

| Gate | Result |
| --- | --- |
| `make check` | `start 2026-09-01T04:06:29Z`; `CHECK_EXIT=0`; `check_done 2026-09-01T04:10:21Z` |
| first `make ready` | `start 2026-09-01T04:10:21Z`; **FAIL** `d9c-attribution-probe-check` / `test_identity_verification_failure_enriches_exact_proc` (line 4555 `assertTrue(retain_incomplete(proc,…))`) |
| retry `make ready` | `READY_EXIT=0`; `retry_done 2026-09-01T04:18:35Z` |
| tracked tests/nix/goals/ADR dirty | **empty** (`git status --porcelain=v1 -uno` only `M docs/progress/index.html`) |
| D9c test last commit | `8ba1b77` 2026-08-29; ancestor of HEAD; file mtime 2026-08-29 |
| Goal 0020 AC6 checkboxes | still `[ ]` including the second-clean-build / Nix output-hash criterion at `goals/0020-…md:144-146` |
| Goal 0020 status | `active`; `completion_commit=None` |

**INFERENCE:** the first `make ready` failure is an ambient D9c supervisor unit-test flake, not a native-ghc realization defect. The same test emitted `... other` and the suite passed in `make check` four minutes earlier and again on retry. Tests were not edited. Exact D9c race mechanism is **not** identified here (**HYPOTHESIS** only: process-identity/`retain_incomplete` race). That does **not** authorize AC6 or weaken gates.

### Distinct from old FS1 realization (FACT)

`q4gx04np…` / `frvy7jwa…` (helper `92511ff4…` / store `zxx400dm…`) ≠ `lpz9ppiv…` / `6zcyg977…` (helper `245a6cf9…` / store `xdghjd3c…`). Old `--check` of `6zcyg977…` still does not evaluate O3+F1.

## Verdict

**ACCEPT-WITH-ERRATA**

| Decision | Value |
| --- | --- |
| `harvest_accepted` | **true** |
| `valid_realization` | **true** |
| `supervisor_false_negative` | **true** |
| `retry_permitted` | **false** |
| `rule14_permitted` (new attempt) | **false** |
| `build_permitted` (new attempt) | **false** |
| `same_drv_check_permitted` | **false** |
| `ac6` | **false** |
| `push` | **false** |
| `first_realization_success_is_not_reproducibility` | **true** |
| `explicit_noncoverage` | 34 minority seeds; 88 stage1 non-hi |
| `did_not_launch` (this review) | **true** |
| `did_not_push` (this review) | **true** |
| `did_not_nix_build` (this review) | **true** |

First-realization success is **not** AC6. Same-drv `--check` / reproducibility / push remain unauthorized. 046 is consumed.

## Errata

1. Supervisor raw `outcome.json` / wrapper `success=False` is a **false negative** from `nix path-info --store local` hitting big-lock Permission denied on multi-user Nix; harvest correctly corrected via daemon path-info/hash + `bin/ghc`. Same 030 class.
2. Raw `outcome.json` remains uncorrected on disk beside `outcome.corrected.json` — do not treat raw success=false as realization failure after harvest correction.
3. Post-harvest first `make ready` failed on ambient D9c `test_identity_verification_failure_enriches_exact_proc`; retry `make ready` EXIT 0. Tests were not weakened. Unrelated to native-ghc realization; does not authorize AC6.
4. First realization ≠ reproducibility: `same_drv_check_permitted=false` unless a later explicit review authorizes same-drv `--check` of `q4gx04np…`.
5. 046 consumed: `retry_permitted` / `rule14_permitted` / `build_permitted` for a **new** attempt are false.
6. `retry-package.json` still has `status=running` (stale vs `launch-command.json` `completed_success`). Do not treat it as a live second attempt.
7. `nix-build.log` is empty; builder output is on `nix-build.stderr.log` (`nix build -L`).
8. `harvest/harvest-probes.txt` truncates the `--json` dump mid-references; independent daemon `path-info --json` is complete and matches hash/deriver.
9. Wrapper `--out-link` is the bound name expanded to an absolute path under the repo `.cache/` directory. Functionally the 046 link.
10. `ghc --info` `Project Git commit id` is the placeholder `GIT_COMMIT_ID`. That is not the bind (drv/out/hash/helper).
11. Tracked dirt `docs/progress/index.html` is ambient and is not a test/oracle/ADR/goal-criteria edit.
12. Hung leftover `ghc-9.8.4` pid 15311 / pgid 15295 remains; not this attempt; was not swept.
13. Optional later infra: fix supervisor path-info probe to use daemon store. That does **not** reopen Rule-14 under 046.

## Findings

### P0

None.

### P1 (operational; do not violate)

- Do not conflate this first realization with AC6, live closure, or Goal 0020 completion.
- Same-drv `--check` of NEW drv `q4gx04np…` requires a **separate later** clearance.
- Do not `--check`/`--rebuild` `lpz9`/`6zcyg977` (or older outs) as O3+F1 evaluation.
- Do not claim coverage of 34 minorities or 88 stage1 non-hi.
- Do not push. Do not retry/rebuild under consumed 046.
- Do not re-interpret raw `outcome.json` success=false as realization failure.

### P2

- Supervisor `--store local` false-negative remains in the 047 supervisor copy.
- Stale `retry-package.json` `status=running`.
- Empty `nix-build.log` / truncated harvest-probes JSON dump.
- Ambient D9c unit-test flake on first `make ready`.
- Ambient `docs/progress/index.html` dirty.
- Leftover pid 15311 remains.

## Forbidden (still)

- push / force-push
- AC6 / `root_frontier_closed=true` / Goal 0020 complete
- retry / new Rule-14 / new build under consumed 046
- `--rebuild` / `--check` of this drv without a **new** clearance
- `--check`/`--rebuild` of `lpz9ppiv…` / `6zcyg977…` as O3+F1
- E6/E7, weakened tests, changed goal criteria, bypassed hard caps
- claiming 34/88 covered

## This package

- `did_not_launch=true`
- `did_not_nix_build=true`
- `did_not_push=true`
- `did_not_create_authorized_marker=true`
- `did_not_claim_ac6=true`
- `did_not_weaken_tests=true`
- `did_not_edit_production=true`
- `did_not_commit=true`

## Next permitted action

Record accepted first realization of drv `q4gx04np…` → out `frvy7jwa…` under consumed 046. Do **not** claim AC6. Do **not** push. Do **not** run same-drv `--check`/`--rebuild` without a fresh authorizing review. Optional later supervisor path-info probe fix does not reopen Rule-14 under 046.
