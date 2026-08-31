<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 023000Z Goal 0020 FS1 option-(a) first-realization harvest

## Ask

Decide, after one supervised first realization under `021000Z` clearance:

1. whether the attempt was **validly consumed** (exactly one attempt);
2. `ac6=false`, `push=false`, `same_drv_check_permitted=false`;
3. `retry_under_021000Z=false`;
4. whether a **bounded production fix** is now permitted
   (`fix_permitted` / `implementation_permitted`) for a minimal rebase
   sentinel preserve of `-` / `=-` for `-package-env` and similar GHC
   sentinels that `absolutize` already preserves;
5. whether a **NEW** Rule-14/build clearance is required before any retry;
6. `did_not_weaken_tests` / `did_not_claim_ac6`.

This review does **not** edit production `optp`, launch builds, or push.

## Subject

| Field | Value |
| --- | --- |
| Standing-auth package | `2026-09-01T022000Z-0020-rev49-c3-fs1-option-a-standing-auth-package` |
| Clearance consumed | `2026-09-01T021000Z-0020-rev49-c3-fs1-option-a-rule14-first-realization-clearance` |
| Bound impl HEAD | `ebb506b21854e05ca5be740df942e87d9ef9885a` |
| NEW drv | `/nix/store/4hy3njfyiqsi882nn0rw0acf3l81gna6-ghc-jvm-native-oracle-9.14.drv` |
| Expected out | `/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14` |
| Live status | `failed` / `exit=1` / `stop=child_exited` / `realized_complete_out=false` |
| Failure class | `package_env_dash_sentinel_corrupted_by_fs1_rebase` |
| Live signature | `Package environment "…/stage1/src/=-" not found` (happy stage1) |

## Clearance contract (`021000Z`) — verified against package

| Clearance requirement | Package evidence |
| --- | --- |
| `attempt_count_authorized=1` | `attempt-consumed.json` `attempt_index=1`; `AUTHORIZED.consumed` |
| argv: `nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link …fs1-option-a-first-realization` | `launch-command.json` / `wrapper.log` match |
| caps: wall 14400; no-output 3600; no `--rebuild`; no `--check`; offline | `launch-command.json` `caps` |
| NEW drv `4hy3njfy…` only; not prior `6i4sqadh…` / `s2cc547l…` | harvest + launch record |
| `ac6=false`; `push=false` | harvest, launch, package conclusion |
| reattach not a second attempt | `reattach-note.json` `reattach_not_new_attempt=true`; wrapper reattach line |

**FACT:** Exactly one supervised nix-build child (`pgid 52364`) ran under
`021000Z`. Original supervisor (`pid 52362`) died; reattach (`54924`)
monitored the **same** child. That is infra recovery, not a second attempt.
Clearance is consumed; `retry_under_021000Z` is false.

## Failure mechanism (labels)

### Offline FACT (established; independently rechecked this review)

- `absolutize_non_optp_path_args` already preserves attached/separate
  `-package-env` sentinels `-` and `=-` (`abs_val`, Revision 27).
- `rebase_relative_path_args` / `_rebase_rel_path` do **not** preserve
  those sentinels. Attached `-package-env=-` is rewritten via
  `realpath(join(old_cwd, "=-"))` + `relpath` → a relative token ending
  in `/=-` (e.g. `../../../pkg/=-`).
- FS1 `stabilize_out_rooted_haskell_sources` calls that rebase when
  switching `exec_cwd` to the module dir. Subsequent absolutize then
  treats the corrupted remainder as a normal relative path and joins it
  to the package cwd → GHC sees
  `Package environment "<cwd>/=-" not found`.

### Live FACT

- Stage1 `happy` failed with
  `Package environment "/nix/store/mvc4kpfz…/stage1/src/=-" not found`
  (`nix-log.tail.txt` / `nix-build.stderr.log`).
- Incomplete residue under expected out path is present; not a successful
  realization. Harvest correctly sets `realized_complete_out=false` and
  does not claim AC6.

### Causal locus (inference locked to code path)

- Cause locus: `nix/optp_out_stable.py::_rebase_rel_path` as used by
  `rebase_relative_path_args` for attached/separate `-package-env`
  (and any other path-valued flag sharing the same rebase helper).
- Same sentinel class as 081200Z absolutize fix; FS1 rebase reopened it.

## Findings

No findings against the harvest package’s consumption / AC6 / push claims.

Residual risk (errata, non-blocking for the decisions below):

1. Supervisor death + reattach is operational noise; attempt count remains 1.
2. Incomplete `mvc4kpfz…` store residue must not be treated as a successful
   out or as a same-drv `--check` baseline.
3. Ambient `native-ghc-recipe` red and prior H1 / package-db residuals remain
   open; this failure does not close them.
4. Fix authorization does **not** open Rule-14/build/retry; a fresh clearance
   is mandatory after a tested bounded fix.

## Verdict

**ACCEPT-WITH-ERRATA**

| Decision | Value |
| --- | --- |
| `attempt_validly_consumed_under_021000Z` | **true** |
| `ac6` | **false** |
| `push` | **false** |
| `same_drv_check_permitted` | **false** |
| `retry_under_021000Z` | **false** |
| `fix_permitted` | **true** |
| `implementation_permitted` | **true** |
| `new_rule14_build_clearance_required_before_retry` | **true** |
| `did_not_weaken_tests` | **true** |
| `did_not_claim_ac6` | **true** |
| `rule14_permitted` (this review) | **false** |
| `build_permitted` (this review) | **false** |
| `retry_permitted` (this review) | **false** |

## Exact edit bound (if implementing)

Permitted production change is **only**:

1. **`nix/optp_out_stable.py`**: in `_rebase_rel_path` (preferred single
   choke-point mirroring `abs_val`), preserve GHC path sentinels
   `val in ("-", "=-")` unchanged before any `join`/`realpath`/`relpath`.
   Equivalent preserve at the `-package-env` attached/separate sites inside
   `rebase_relative_path_args` is acceptable only if it covers the same
   sentinel set for every path-valued flag that shares `_rebase_rel_path`
   (do not leave `-package-env` fixed while other callers still corrupt
   `=-`).
2. **Tests (required with the fix, failing-first where practical):**
   - rebase alone: attached `-package-env=-` and separate `-package-env` `-`
     survive `old_cwd ≠ new_cwd`;
   - full `ghc_argv_after_transform` / FS1 compose: `$out`-rooted `.hs` +
     `-package-env=-` must keep `-package-env=-` (no `/=-` join);
   - adjacent positive: a real relative package-env path still rebases;
   - adjacent negative/boundary: absolute package-env paths unchanged;
   - do not weaken or rewrite 081200Z absolutize sentinel tests.
3. **Out of bound:** option-(b) redesign; FS2 rewrite; broadening rebase
   policy beyond sentinel preserve; oracle/threshold edits; push; AC6;
   same-drv `--check` of incomplete `mvc4kpfz…`; retry under `021000Z`;
   Rule-14/build launch without a **new** clearance after the tested fix.

## Next permitted action

Coordinator may implement the bounded rebase sentinel preserve + failing-first
tests, run narrow provenance tests then `make check` / `make ready`, and
commit scoped production+tests. **Do not** launch another Rule-14 attempt
until a fresh launch/clearance review opens `build_permitted` /
`rule14_permitted` for a **new** derivation evaluated at the post-fix HEAD.
