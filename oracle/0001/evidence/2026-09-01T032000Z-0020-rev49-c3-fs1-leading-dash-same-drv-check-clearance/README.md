<!-- SPDX-License-Identifier: Apache-2.0 -->
# 032000Z — FS1 leading-dash same-drv `--check` clearance

Cleared-context read-only clearance review authorizing **exactly one** supervised
same-derivation `nix-build <EXISTING drv> --check` after successful leading-dash
first realization (`030000Z`) and harvest review (`031000Z`).

**Verdict:** `ACCEPT-WITH-ERRATA`  
**`same_drv_check_permitted=true`** · **`build_permitted=true`** ·
**`rule14_permitted=true`** · **`retry_permitted=true`** (one attempt) ·
**`launch_permitted=true`** · **`attempt_count_authorized=1`** ·
**`require_check=true`** · **`no_rebuild=true`** ·
`ac6=false` · `push=false` · `did_not_launch=true` ·
`did_not_create_authorized_marker=true` ·
`did_not_create_standing_auth_launch_package=true`

Bound semantic HEAD: `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4`  
drv: `lpz9ppiv…` · baseline out: `6zcyg977…`

Standing-auth package for the check attempt is a **separate later task**.
This clearance does not write `AUTHORIZED`, does not launch nix, and does not
claim AC6.

See `REVIEW.md` / `review.json` / `conclusion.json`.
