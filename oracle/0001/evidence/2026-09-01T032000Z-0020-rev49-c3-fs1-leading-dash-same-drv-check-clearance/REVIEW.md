<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 032000Z Goal 0020 FS1 leading-dash same-drv `--check` clearance

Author: Moritz Angermann <moritz@zw3rk.com>

## Ask

Authorize or reject **exactly one** supervised same-derivation reproducibility
`--check` of the successful leading-dash first realization (`030000Z`), after
harvest review `031000Z` left `same_drv_check_permitted=false` pending this
fresh clearance.

This review must **not**: launch nix; create `AUTHORIZED` / standing-auth
package; push; claim AC6; start a same-drv `--check`.

## Subject

| Field | Value |
| --- | --- |
| Bound semantic HEAD | `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4` (`_rebase_rel_path` leading-dash fix) |
| Tip (may differ) | `4eeea4838e70693ecd379942efaa490b65ef607d` (030/031 evidence/docs only) |
| drv | `/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv` |
| baseline out | `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14` |
| First realization | `2026-09-01T030000Z-0020-rev49-c3-fs1-leading-dash-standing-auth-package` |
| Harvest review | `2026-09-01T031000Z-0020-rev49-c3-fs1-leading-dash-first-realization-harvest-review` |
| Helper SHA256 | `245a6cf981992ab8fcfd543199d28e49157bc0ad19d46a79d66b81fcf78d9bc4` |
| Prior pattern | `2026-08-31T240000Z-0020-rev49-c3-simple-include-same-drv-check-launch-review` |

## Independent verification (FACTS)

### 030 / 031 harvest

| Check | Result |
| --- | --- |
| 031 verdict | `ACCEPT-WITH-ERRATA`; `valid_realization=true` |
| 031 `same_drv_check_permitted` | **false** until this clearance |
| nix exit | 0 |
| out-link | `.cache/…-first-realization` → `6zcyg977…` |
| daemon path-info / store hash | present; `sha256:0wn8qq118f49cxyhivijk7riq549gvh0jzr8yrzz1p86i430svfs` |
| `bin/ghc` | executable; version 9.14 (Stable Haskell Edition) |
| package serial-gates | `post-harvest-make-check.log` / `post-harvest-make-ready.log` end green |
| `AUTHORIZED.consumed` | present; binds 029000Z + `lpz9ppiv` + attempt 1; `no_check: true` |
| First realization attempt | consumed; not reusable for `--check` |

**FACT:** First realization of `lpz9ppiv…` → `6zcyg977…` is valid. Reproducibility
is **not** claimed. Same-drv `--check` was closed by 031.

### Flake / store binding (no nix launch; host-facts + live FS)

| Check | Result |
| --- | --- |
| drv exists | true |
| baseline out exists | true |
| `bin/ghc` works | true (live `--version`) |
| host-facts flake drv/out | match `lpz9ppiv` / `6zcyg977` |
| live helper SHA256 | `245a6cf…` (matches dossier) |
| `f940e27` ancestor of tip | true |
| tip commits after bound impl | `0b81ba6` (029 clearance record), `4eeea48` (030/031 evidence) — docs/evidence only |

### Resources / concurrency / review gate

| Check | Result |
| --- | --- |
| review-status | `review-596`; 15 commits since; **not due** |
| resources / disk | 32 GiB RAM; ~1.1 TiB free on `/` and `/nix`; heavy-job default 1 |
| competing heavy nix builds | none (`pgrep` clean of `nix-build` / native-oracle builders; only `nix-daemon`) |
| doctor | bootstrap discovery passed |

### Prior same-drv supervision pattern

Prior `240000Z` / `111000Z` clearances: argv-style
`nix-build <EXISTING drv> --check --max-jobs 1 --cores 4 --option substitute false`
(with optional `-o .cache/…`); **no** uncontrolled `--rebuild`; bind existing
drv/out without changing flake inputs; standing-auth package is a **separate**
later task; MATCH ≠ AC6; preserve mismatch outputs/logs.

## Verdict

**ACCEPT-WITH-ERRATA** — open `same_drv_check_permitted` (and build / rule14 /
retry / launch) for **exactly one** supervised same-drv `--check` of existing
drv `lpz9ppiv…` against baseline `6zcyg977…`.

| Decision | Value |
| --- | --- |
| `same_drv_check_permitted` | **true** |
| `build_permitted` | **true** |
| `rule14_permitted` | **true** |
| `retry_permitted` | **true** (one attempt) |
| `launch_permitted` | **true** |
| `attempt_count_authorized` | **1** |
| `require_check` | **true** |
| `no_rebuild` | **true** |
| `ac6` | **false** |
| `push` | **false** |
| `did_not_launch` | **true** |
| `did_not_create_authorized_marker` | **true** |
| `did_not_create_standing_auth_launch_package` | **true** |

### Authorized argv_form

```text
nix-build /nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv --check --max-jobs 1 --cores 4 --option substitute false -o .cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-same-drv-check
```

### Caps / comparison / supervision

- wall 14400 s; no-output 3600 s; max-jobs 1; cores 4; substitute false
- durable process-group supervision; one heavy job; no second attempt
- preserve mismatch outputs/logs; cleanup; restore temp wiring; post-run `make check` / `make ready`
- comparison: same-drv `--check` vs baseline `6zcyg977…`; MATCH ≠ AC6;
  MISMATCH → characterize only; strict exit classification
- standing-auth package + `AUTHORIZED` are **separate later** work — not this clearance

## Forbidden under this clearance

- push / force-push
- claiming AC6 from match alone
- uncontrolled `--rebuild`
- checking a different drv
- more than one attempt
- creating `AUTHORIZED` / standing-auth package from this clearance alone
- changing flake inputs
- conflating consumed `030000Z` first-realization package with the check attempt

## Errata (non-blocking)

1. **E1:** 031 explicitly left `same_drv_check_permitted=false`; this clearance
   is the required opener for one check attempt only.
2. **E2:** Supervisor `--store local` path-info false-negative (big-lock) remains
   a host hazard; check success classification must prefer daemon path-info /
  store hash + `bin/ghc`, not raw local probe alone.
3. **E3:** Standing-auth package is a separate later task; this dossier does not
   write `AUTHORIZED` or start the check.
4. **E4:** Tip `4eeea48` is 030/031 evidence/docs; semantic bound remains
   `f940e27`; flake still evaluates to `lpz9ppiv` / `6zcyg977`.
5. **E5:** First-realization success and `--check` MATCH are characterization
   only — never AC6 under this clearance.
6. **E6:** 031 recorded an ambient `docs/progress/index.html` make-check
   mismatch; package serial-gates logs on disk end green — neither fact
   authorizes AC6 or weakens gates.
