<!-- SPDX-License-Identifier: Apache-2.0 -->
# 021000Z — Rule-14 first-realization clearance (FS1 option-(a) + FS2 compose)

Cleared-context adversarial clearance after committed HEAD
`ebb506b21854e05ca5be740df942e87d9ef9885a` (FS1 option-(a) + FS2 compose
repair). Prior 020000Z left `fix_permitted=true` but
`rule14`/`build` false; this package supplies post-commit clearance only.

**Verdict:** `ACCEPT-WITH-ERRATA`  
**`build_permitted=true` · `rule14_permitted=true` · `retry_permitted=true` ·
`launch_permitted=true`** · `attempt_count_authorized=1` · `ac6=false` ·
`push=false`

**Bound NEW drv:**
`/nix/store/4hy3njfyiqsi882nn0rw0acf3l81gna6-ghc-jvm-native-oracle-9.14.drv`  
**Expected NEW out (absent):**
`/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14`

See `REVIEW.md` / `review.json` / `conclusion.json` / `dossier.json` /
`host-facts/`.
