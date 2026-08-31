<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 027000Z Goal 0020 FS1 package-env sentinel first-realization harvest

Author: Moritz Angermann <moritz@zw3rk.com>

## Ask

Decide, after one supervised first realization under `025000Z` clearance:

1. whether the harvest is accepted as a valid failed realization record;
2. whether `package_env_sentinel_cleared` holds (prior `=-` failure absent);
3. exact `failure_class` of the residual builder failure;
4. `ac6=false`, `push=false`, `same_drv_check_permitted=false`;
5. `retry_permitted` / `rule14_permitted` / `build_permitted` remain false
   until a **new** clearance after any accepted fix;
6. whether a **bounded production fix** is isolated (`fix_permitted`);
7. record reattach false-positive and other errata;
8. this review itself must not launch nix / claim AC6 / run `--check`/`--rebuild`.

## Subject

| Field | Value |
| --- | --- |
| Standing-auth package | `2026-09-01T026000Z-0020-rev49-c3-fs1-package-env-sentinel-standing-auth-package` |
| Clearance consumed | `2026-09-01T025000Z-0020-rev49-c3-fs1-package-env-sentinel-rule14-retry-clearance` |
| Bound impl HEAD | `1deac54e61665212094a204a8cb135f6f0adcc0e` |
| NEW drv | `/nix/store/zklf16vq11rgmbfc8xvbyrymzji0p8v9-ghc-jvm-native-oracle-9.14.drv` |
| Expected out | `/nix/store/4qhwl8n8h6w5lnykply10nqvgas1sin5-ghc-jvm-native-oracle-9.14` |
| Live status | failed / incomplete residue / no `bin/ghc` / no out-link |
| Failure class | `stage1_happy_cc_preprocessor_dotdot_dash_include` |
| Live signature | `clang: error: no such file or directory: '../-include'` |

## Independent verification (FACTS)

### Clearance / attempt

| Check | Evidence |
| --- | --- |
| `AUTHORIZED.consumed` names 025000Z + drv `zklf16vq…` + out `4qhwl8n8…` + attempt 1 | subject `AUTHORIZED.consumed` |
| `attempt-consumed.json` `attempt_index=1` / `attempt_count_authorized=1` | subject JSON |
| argv matches clearance form (offline, max-jobs 1, cores 4, no `--rebuild`/`--check`) | `launch-command.json` / `wrapper.log` L1 |
| Exactly one `child_started` (pgid **80397**) | `wrapper.log`; `child-pgid.json` |
| Original supervisor 80395 died; reattach monitored **same** child 80397 | `wrapper.log` L3–L4; `reattach-note.json` |
| No second nix attempt | single `child_started`; reattach lines only |

**FACT:** 025000Z `attempt_count=1` is consumed. Reattach is infra recovery, not a retry.

### Store / harvest

| Check | Independent result |
| --- | --- |
| drv exists | yes (`zklf16vq…`) |
| expected out exists | yes as **incomplete residue** (`cabal-store`, `e4-bootstrap-ghc`, `stage1`, `stage2`) |
| `bin/ghc` | absent |
| out-link | absent |
| nix builder failed | yes — stderr ends with cannot-build drv; happy exe CPP/`clang` `../-include` |
| package-env `=-` / `Package environment …/=-` | **not** in stderr (sentinel cleared) |
| harvest JSON agrees failure + false-positive reattach exit | `harvest/first-realization-harvest.json` |
| package `conclusion.json` leaves verdict pending harvest review | `verdict_pending_harvest_review=true` |

**NOTE:** subject preflight `host-facts/store-presence.json` recorded
`expected_out_exists=false` (pre-launch). Post-failure residue exists; harvest
correctly records incomplete residue. Preflight staleness is errata only.

### Reattach false positive (FACT)

`reattach_supervise.py` lines 151–155 treat `Path(EXPECTED_OUT).exists()` as
success when `stop_reason=="completed"`. Nix leaves the incomplete out dir on
builder failure, so wrapper footer wrote:

`done exit=0 stop=completed … out=/nix/store/4qhwl8n8… reattach=true`

True result is failure (`nix_exit_inferred=1`; no out-link; no `bin/ghc`).
Harvest correctly flags `reattach_false_positive_success=true`.

## Failure mechanism (labels)

### Live FACT

Stage1 `build:happy-2.1.7` `exe:happy` fails during C preprocessor with:

`clang: error: no such file or directory: '../-include'`

(repeated; then ``cc' failed in phase `C pre-processor'``).

### Offline FACT (this review)

- `absolutize_non_optp_path_args` / `abs_val` already preserves **any**
  `val.startswith("-")` (not only `-` / `=-`).
- `_rebase_rel_path` after `1deac54` preserves only `("-", "=-")`.
- Attached Cabal token `-optP-include` matches rebase prefix `-optP` with
  rem `-include`. Rem is then joined/realpath/relpath’d.
- Probe (`host-facts/offline-rebase-probe.json`): with `new_cwd` one level
  under `old_cwd`, `_rebase_rel_path("-include", …)` → `../-include` and
  argv becomes `-optP../-include`, while `-package-env=-` stays intact.

### Causal locus (inference)

Cause locus: `nix/optp_out_stable.py::_rebase_rel_path` missing the
absolutize leading-dash preserve, as exercised by FS1
`rebase_relative_path_args` on attached `-optP-include` when exec_cwd moves
to the module directory. Same asymmetry class as the prior package-env
sentinel hole; `1deac54` closed `=-` / `-` only.

## Verdict

**ACCEPT-WITH-ERRATA**

| Decision | Value |
| --- | --- |
| `harvest_accepted` | **true** |
| `failure_class` | `stage1_happy_cc_preprocessor_dotdot_dash_include` |
| `package_env_sentinel_cleared` | **true** |
| `fix_permitted` | **true** |
| `retry_permitted` | **false** |
| `rule14_permitted` | **false** |
| `build_permitted` | **false** |
| `same_drv_check_permitted` | **false** |
| `ac6` | **false** |
| `push` | **false** |
| `did_not_launch` (this review) | **true** |

## Exact edit bound (if implementing)

Permitted production change is **only**:

1. **`nix/optp_out_stable.py`**: in `_rebase_rel_path`, preserve values with
   `value.startswith("-")` unchanged before any `join`/`realpath`/`relpath`
   (mirror absolutize `abs_val` leading-dash rule). Keeping the existing
   explicit `("-", "=-")` early-return is fine; the general leading-dash
   rule must cover `-include` and other attached `-optP-*` CPP flag remnants.
2. **Tests (required with the fix, failing-first where practical):**
   - rebase alone: attached `-optP-include` survives `old_cwd ≠ new_cwd`
     (must remain `-optP-include`, never `-optP../-include`);
   - FS1 compose / `ghc_argv_after_transform`: `$out`-rooted `.hs`/`.lhs` +
     `-optP-include` + relative/absolute `-optP…/cabal_macros.h` keeps
     `-optP-include`;
   - adjacent positive: real relative `-optP` path (no leading dash on rem)
     still rebases;
   - adjacent negative/boundary: `-package-env=-` / separate `-` remain
     preserved (do not regress 024/1deac54);
   - do not weaken 081200Z absolutize sentinel tests.
3. **Out of bound:** broadening rebase beyond leading-dash preserve;
   FS2 rewrite; option-(b); oracle/threshold edits; push; AC6; same-drv
   `--check` of incomplete `4qhwl8n8…`; retry under 025000Z; Rule-14/build
   without a **new** clearance after the tested fix; changing reattach
   success criterion is optional infra follow-on and does **not** substitute
   for the optp fix or open build permission.

## Errata

1. Reattach wrapper `done exit=0` is a **false positive** (incomplete out
   path existence ≠ successful realization).
2. Incomplete `4qhwl8n8…` residue is not a successful out or same-drv
   `--check` baseline.
3. Subject preflight `store-presence.json` `expected_out_exists=false` is
   stale relative to post-failure residue.
4. Two reattach supervisor PIDs (82834 then durable 86920) are infra noise;
   still one nix child / one attempt.
5. `fix_permitted` does not open `rule14`/`build`/`retry`; fresh clearance
   mandatory post-fix.

## Next permitted action

Coordinator may implement the bounded `_rebase_rel_path` leading-dash
preserve + failing-first tests, run narrow provenance tests then
`make check` / `make ready`, and commit a scoped slice. **Do not** launch
another Rule-14 attempt until a fresh clearance opens `build_permitted` /
`rule14_permitted` for a **new** derivation at the post-fix HEAD.
