<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 031000Z Goal 0020 FS1 leading-dash first-realization harvest

Author: Moritz Angermann <moritz@zw3rk.com>

## Ask

Decide, after one supervised first realization under `029000Z` clearance:

1. whether the harvest is accepted as a **valid successful first realization**;
2. whether `package_env_sentinel_cleared` and `leading_dash_cleared` hold;
3. `ac6=false`, `push=false`, `same_drv_check_permitted=false`;
4. `retry_permitted` / `rule14_permitted` / `build_permitted` remain false
   (clearance consumed once);
5. whether further FS1 production fix is needed (`fix_permitted`);
6. record supervisor `--store local` false-negative and other errata;
7. this review itself must not launch nix / claim AC6 / run `--check`/`--rebuild`.

## Subject

| Field | Value |
| --- | --- |
| Standing-auth package | `2026-09-01T030000Z-0020-rev49-c3-fs1-leading-dash-standing-auth-package` |
| Clearance consumed | `2026-09-01T029000Z-0020-rev49-c3-fs1-leading-dash-rule14-retry-clearance` |
| Bound impl HEAD | `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4` (`f940e27`) |
| Tip at launch | `0b81ba67bc68b76b7b122f1262fa9fe6655b489f` |
| NEW drv | `/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv` |
| Realized out | `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14` |
| Live status | **valid first realization** (nix exit 0, out-link, daemon path-info/hash, `bin/ghc`) |
| Failure class | none (success) |

## Independent verification (FACTS)

### Clearance / attempt

| Check | Evidence |
| --- | --- |
| `AUTHORIZED.consumed` names 029000Z + drv `lpz9ppiv…` + out `6zcyg977…` + attempt 1 | subject `AUTHORIZED.consumed` |
| `attempt-consumed.json` `attempt_index=1` / `attempt_count_authorized=1` | subject JSON |
| argv matches clearance (offline, max-jobs 1, cores 4, no `--rebuild`/`--check`) | `launch-command.json` / `wrapper.log` L1 |
| Exactly one `child_started` (pgid **45082**) | `wrapper.log`; `child-pgid.json` |
| Durable supervisor from launch (pid **45076**); no reattach | `wrapper.log`; `reattach_count=0` |
| No second nix attempt | single `child_started`; `peak_nproc=1` |

**FACT:** 029000Z `attempt_count=1` is consumed. Clearance is not reusable.

### Store / harvest (this review; no nix launch)

| Check | Independent result |
| --- | --- |
| drv exists | yes (`lpz9ppiv…`) |
| out exists | yes (`6zcyg977…`) complete store path |
| `bin/ghc` | present and executable |
| `bin/ghc --version` | `… version 9.14 (Stable Haskell Edition)` |
| out-link | `.cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-first-realization` → expected out |
| harvest daemon `nix path-info` record | `/nix/store/6zcyg977…` (`harvest/nix-path-info.txt`) |
| harvest `nix-store -q --hash` | `sha256:0wn8qq118f49cxyhivijk7riq549gvh0jzr8yrzz1p86i430svfs` |
| nix builder exit | 0 (`outcome.json` / wrapper footer `nix_exit=0`) |
| wall | ~2374.3s |
| `../-include` / Package environment / `/=-` in builder logs | **absent** |
| harvest JSON | `valid_realization=true`; `supervisor_false_negative=true` |
| package `conclusion.json` | `valid_realization=true`; `ac6=false`; pending harvest review |

### Supervisor false negative (FACT)

`supervise_nix_build.py` `evaluate_success` probes with:

`nix path-info --store local <EXPECTED_OUT>`

On this multi-user Nix host that fails with `opening lock file "/nix/var/nix/db/big-lock": Permission denied`, so raw `outcome.json` recorded `success=false`, `path_info_ok=false`, `valid_realization=false`, wrapper `done exit=1`, despite `nix_exit=0`, correct out-link, and `bin_ghc_ok=True`.

Harvest corrected with daemon `nix path-info` + `nix-store -q --hash` (`outcome.corrected.json`, `harvest/first-realization-harvest.json`). This review agrees: **false negative; realization is valid**.

## Sentinels / leading-dash (labels)

### Live FACT

Builder stderr / nix log show **no** `../-include`, **no** `Package environment …/=-`, **no** slash-`=-` package-env corruption signatures. Realization completed with working `bin/ghc`.

### Inference

Prior failure class `stage1_happy_cc_preprocessor_dotdot_dash_include` (027000Z) and package-env sentinel class are not reproduced under bound impl `f940e27`. First realization of NEW drv `lpz9ppiv…` succeeds.

## Verdict

**ACCEPT-WITH-ERRATA**

| Decision | Value |
| --- | --- |
| `harvest_accepted` | **true** |
| `valid_realization` | **true** |
| `package_env_sentinel_cleared` | **true** |
| `leading_dash_cleared` | **true** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `rule14_permitted` | **false** |
| `build_permitted` | **false** |
| `same_drv_check_permitted` | **false** |
| `ac6` | **false** |
| `push` | **false** |
| `did_not_launch` (this review) | **true** |

First-realization success is **not** AC6. Same-drv `--check` / reproducibility / push remain unauthorized.

## Errata

1. Supervisor raw `outcome.json` / wrapper `success=False` is a **false negative** from `nix path-info --store local` hitting big-lock Permission denied on multi-user Nix; harvest correctly corrected via daemon path-info/hash + `bin/ghc`.
2. Raw `outcome.json` remains uncorrected on disk beside `outcome.corrected.json` — do not treat raw success=false as realization failure after harvest correction.
3. Post-harvest `make check` in subject serial-gates failed on ambient `docs/progress/index.html` manifest size/hash mismatch — unrelated to native-ghc realization validity; does not authorize AC6 or weaken gates.
4. `fix_permitted=false`: no further FS1 leading-dash production fix is required by this harvest; clearance is consumed; do not open retry/rule14/build without a **new** clearance for a different purpose.
5. First realization ≠ reproducibility: `same_drv_check_permitted=false` unless a later explicit review authorizes same-drv `--check`.

## Next permitted action

Record accepted first realization of drv `lpz9ppiv…` → out `6zcyg977…` under consumed 029000Z. Do **not** claim AC6. Do **not** push. Do **not** run same-drv `--check`/`--rebuild` without a fresh authorizing review. Optional later infra: fix supervisor path-info probe to use daemon store (does not reopen Rule-14 build under 029000Z).
