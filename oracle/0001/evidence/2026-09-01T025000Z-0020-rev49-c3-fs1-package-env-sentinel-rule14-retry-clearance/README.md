<!-- SPDX-License-Identifier: Apache-2.0 -->
# 025000Z — Rule-14 first-realization clearance (package-env rebase sentinel)

Cleared-context adversarial clearance after committed HEAD
`1deac54e61665212094a204a8cb135f6f0adcc0e` (FS1 `_rebase_rel_path`
`-`/`=-` sentinel preserve). Prior 021000Z clearance and failed drv
`4hy3njfy…` / incomplete out `mvc4kpfz…` are **consumed / not reusable**.
024500Z left `fix_permitted=true` but `rule14`/`build`/`retry` false; this
package supplies post-commit clearance only.

**Verdict:** `ACCEPT-WITH-ERRATA`  
**`build_permitted=true` · `rule14_permitted=true` · `retry_permitted=true` ·
`launch_permitted=true`** · `attempt_count_authorized=1` · `ac6=false` ·
`push=false` · `did_not_launch=true`

**Bound NEW drv:**
`/nix/store/zklf16vq11rgmbfc8xvbyrymzji0p8v9-ghc-jvm-native-oracle-9.14.drv`  
**Expected NEW out (absent):**
`/nix/store/4qhwl8n8h6w5lnykply10nqvgas1sin5-ghc-jvm-native-oracle-9.14`

See `REVIEW.md` / `review.json` / `conclusion.json` / `dossier.json` /
`host-facts/`.
