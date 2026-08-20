<!-- SPDX-License-Identifier: Apache-2.0 -->
# Offline native GHC `--rebuild` is not deterministic

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `9160182`, one supervised

`nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline`

rebuilt derivation
`/nix/store/zj7chm3v062qinhl3k6zm4arvff4a6l5-ghc-jvm-native-oracle-9.14.drv`
(same as 995f9f9). Network disabled. Wall 1953.5s. Exit 1.
No leftover `nix build`. Caps not reached.

Nix error:

`may not be deterministic: output "/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14" differs`

The 995f9f9 output remains valid. The rebuild wrote an unregistered
path `vpsl64q976hs7qbjzfqr7kg5sq3c65s0…`. Binary SHA-256 changed
(`7152296f…` → `6487a8b2…`, 170698208 → 170699504 bytes). 2244 of
2555 files differ (2215 `.hi`, 15 `.a`, 13 `.o`, `bin/ghc`).
`--version` and `--info` `Project Git commit id` stay
`GIT_COMMIT_ID`. `lib/settings` and `source.json` match.

Goal 0020 acceptance criterion 6 fails. Do not mark Goal 0020
complete. Do not set Goal 0001 ready.
