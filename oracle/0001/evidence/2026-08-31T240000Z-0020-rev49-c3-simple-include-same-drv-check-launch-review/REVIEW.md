<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 240000Z Goal 0020 same-drv `--check` launch clearance (NEW drv)

## Ask

Decide whether to open `build_permitted`, `retry_permitted`, and
`rule14_permitted` for **exactly one** Goal 0020 supervised same-derivation
`nix-build --check` of NEW drv
`/nix/store/rjvmwlzf7cmcp0vkvjpvmmf03v25k644-ghc-jvm-native-oracle-9.14.drv`
after successful first realization of the simple-include materialize fix
(`ccb6551`).

Critical bound (230000Z E3): this must be a **separate** standing-auth package
+ launch review from `231000Z` first realization. Do **not** reuse the first
realization package. `nix-build r85x55a0… --check` does **not** evaluate the
fix. Keep `ac6=false` and `push=false` always. Standing Rule-14 auth does
**not** replace this fresh clearance.

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Live HEAD | `c27a3f5a712caf70057e02932c973543e3c693b8` (Moritz; harvest/progress after 231000Z) |
| Authorizing impl | `ccb655165d6bf59bdeb97162966cded3839b242d` — ancestor of HEAD; Materialize exact `$out/include` |
| Live `optp_out_stable.py` SHA256 | `fce016347af7b97e287c21b352f67c3b1c383095e56aab2f7d325c385c64b8c2` (matches store embed `5zwwnkz9…`) |
| NEW drv `rjvmwlzf7c…` | exists; output path `6i4sqadh…` |
| Baseline first-realization out | **present** with executable `bin/ghc` (9.14); no concurrent lock observed |
| First realization package | `231000Z` — `AUTHORIZED.consumed`; verdict `FIRST_REALIZATION_SUCCESS`; `ac6=false`; attempt consumed |
| Separation | This clearance dir ≠ `231000Z`; no check package may reuse first-realization attempt/AUTHORIZED |
| Prior 230000Z E3 | Required separate standing-auth package + launch review for same-drv `--check` of NEW drv; forbade `--check` of old `r85x55a0` as evaluating this fix |
| Review gate | `review-546`; 41 commits since; **not due** (due at 50) |
| Concurrent native-oracle builds | none observed (`pgrep` / process scan clean of `nix-build`/`native-ghc` for this drv) |
| Caps required if permitted | `nix-build DRV --check --max-jobs 1 --cores 4 --option substitute false`; NO `--rebuild`; wall 14400; no-output 3600; process-group cleanup; preserve incomplete evidence; restore temp wiring; post-run gates |

## Verdict

**ACCEPT-WITH-ERRATA** — open all three permission bits for **one** supervised
same-drv `--check` of NEW drv `rjvmwlzf7c…` only, against baseline `6i4sqadh…`,
via a **new** standing-auth package (not `231000Z`).

- `build_permitted`: **true**
- `retry_permitted`: **true**
- `rule14_permitted`: **true**
- `launch_permitted`: **true**
- `ac6`: **false**
- `push`: **false**

## Forbidden under this clearance

- More than one attempt under this clearance
- `--rebuild`
- `--check` of old `r85x55a0…` as evaluating this fix
- Claiming AC6 from check match alone
- Push / force-push
- Broadening the fix (Option A / T1b / L1 / Unique / non-exact include)

## Errata (non-blocking for this one check)

1. **Package-db residual remains open** (220000Z F2 / 230000Z E1): exact
   `$out/include` materialize does not close package-db / non-`$out` absolute
   `-I` UsageFile instances. Check match must not claim that class closed.
2. First realization alone is not reproducibility; check out match vs baseline
   is characterization only — **never AC6** without full comparison + final review.
3. Attempt must live in a **separate** standing-auth package from `231000Z`
   (consumed first realization). Do not write AUTHORIZED into `231000Z` or
   relaunch that package for `--check`.
4. Live HEAD is harvest/progress `c27a3f5…`; authorizing impl remains `ccb6551`.
   Dirty/untracked historical evidence dirs are not nix inputs of `rjvmwlzf7c…`.
