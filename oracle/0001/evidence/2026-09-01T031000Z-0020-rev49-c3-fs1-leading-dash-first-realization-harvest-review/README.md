<!-- SPDX-License-Identifier: Apache-2.0 -->
# 031000Z — FS1 leading-dash first-realization harvest review

Cleared-context adversarial harvest review of standing-auth package
`2026-09-01T030000Z-0020-rev49-c3-fs1-leading-dash-standing-auth-package`
after consuming `029000Z` Rule-14 clearance exactly once (bound impl `f940e27`).

**Verdict:** `ACCEPT-WITH-ERRATA`  
**`harvest_accepted=true`** · **`valid_realization=true`** ·
**`package_env_sentinel_cleared=true`** · **`leading_dash_cleared=true`** ·
**`fix_permitted=false`** · **`retry`/`rule14`/`build`/`same_drv_check` false** ·
`ac6=false` · `push=false` · `did_not_launch=true`

Errata: supervisor raw `outcome.json` success=false is a **false negative** from
`nix path-info --store local` big-lock Permission denied; harvest corrected via
daemon path-info/hash + `bin/ghc`.

See `REVIEW.md` / `review.json` / `conclusion.json`.
