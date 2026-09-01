<!-- SPDX-License-Identifier: Apache-2.0 -->
# Harvest — O3+F1 first realization (047000Z)

**Valid first realization** of NEW drv `q4gx04np…` → out `frvy7jwa…`.

Supervisor raw `outcome.json` has `success=false` because
`nix path-info --store local` hit multi-user `big-lock` Permission
denied. That is the same 030 false-negative class. Daemon
`nix path-info` and `nix-store -q --hash` succeed. `bin/ghc` exists
and runs 9.14 Stable Haskell Edition. Helper SHA-256 `92511ff4…`
is in `e4-host-ghc` and `e4-bootstrap-ghc`.

Do **not** claim AC6. Do **not** same-drv `--check` without a
separate later clearance. Raw `outcome.json` stays uncorrected
beside `outcome.corrected.json`.

34 minority seeds and 88 stage1 non-hi remain uncovered.
`GIT_COMMIT_ID` in `ghc --info` is not the bind.
