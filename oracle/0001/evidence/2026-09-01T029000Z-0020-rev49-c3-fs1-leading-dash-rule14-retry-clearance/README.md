<!-- SPDX-License-Identifier: Apache-2.0 -->
# 029000Z — Rule-14 first-realization clearance (leading-dash rebase fix)

Cleared-context adversarial clearance after committed HEAD
`f940e27a0cbea46574c0e1b01389cb7d8c17b1f4` (FS1 `_rebase_rel_path`
`value.startswith("-")` preserve, keeping explicit `-` / `=-`). Prior
025000Z clearance and failed drv `zklf16vq…` / incomplete out `4qhwl8n8…`
are **consumed / not reusable**. 028500Z left `fix_permitted=true` but
`rule14`/`build`/`retry` false; this package supplies post-commit clearance
only. Standing-auth package creation is a **separate later task**.

**Verdict:** `ACCEPT-WITH-ERRATA`  
**`build_permitted=true` · `rule14_permitted=true` · `retry_permitted=true` ·
`launch_permitted=true`** · `attempt_count_authorized=1` · `ac6=false` ·
`push=false` · `did_not_launch=true`

**Bound NEW drv:**
`/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv`  
**Expected NEW out (absent):**
`/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`

See `REVIEW.md` / `review.json` / `conclusion.json` / `dossier.json` /
`host-facts/`.
