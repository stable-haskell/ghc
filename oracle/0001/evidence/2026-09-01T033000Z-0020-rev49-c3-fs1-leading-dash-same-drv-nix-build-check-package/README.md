<!-- SPDX-License-Identifier: Apache-2.0 -->
# 033000Z — leading-dash same-drv `--check` (MISMATCH)

Consumes **032000Z** clearance once. Supervised:

`nix-build /nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv --check …`

- Baseline: `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`
- Check scratch: `/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14`
- Verdict: **MISMATCH** (nix exit 1; output differs)
- AC6: **false**; no second attempt; no push

See `conclusion.json`, `residual-characterization.json`, `QUICK-VERDICT-leading-dash-same-drv-check.txt`.
