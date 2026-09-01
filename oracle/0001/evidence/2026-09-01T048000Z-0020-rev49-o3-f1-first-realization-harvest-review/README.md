<!-- SPDX-License-Identifier: Apache-2.0 -->
# 048000Z — O3+F1 first-realization harvest review

Cleared-context adversarial harvest review of standing-auth package
`2026-09-01T047000Z-0020-rev49-o3-f1-first-realization-standing-auth-package`
after consuming `046000Z` Rule-14 clearance exactly once (semantic impl
`7edd4e1`; helper `92511ff4…`).

**Verdict:** `ACCEPT-WITH-ERRATA`
**`harvest_accepted=true`** · **`valid_realization=true`** ·
**`supervisor_false_negative=true`** · **`ac6=false`** · **`push=false`** ·
**`same_drv_check_permitted=false`** · **`retry`/`rule14`/`build` false** ·
**`first_realization_success_is_not_reproducibility=true`** ·
**`explicit_noncoverage` 34 and 88** · **`did_not_launch=true`** ·
**`did_not_push=true`** · **`did_not_nix_build=true`**

Errata: supervisor raw `outcome.json` success=false is a **false negative**
from `nix path-info --store local` big-lock Permission denied (same 030
class); harvest corrected via daemon path-info/hash + `bin/ghc`.

See `REVIEW.md` / `review.json` / `conclusion.json`.
