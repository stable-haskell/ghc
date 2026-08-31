<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3 same-drv `nix-build --check` package (110000Z)

One Rule-14 supervised `nix-build /nix/store/r85x55a0w4f1gi8w5rhrz05yj0ggsrj5-ghc-jvm-native-oracle-9.14.drv --check` vs baseline
`hm27f8b1…` after C3 first-realization harvest (`9138402`, validation_ok).

**Verdict:** DONE_MISMATCH (exit 1, wall 3746.2s). Check out `1zczfqng…` preserved. Full md5 census 6044 differ / 20470 equal; 5685 `.hi` differ. Stage1 tree `.hi`/`.o` byte-equal (C3 closed T1b Mach-O class); residual mass in stage2 iface propagation. Post-harvest `make check`/`make ready` green at HEAD `62c5210`. Do not claim AC6 or reproducibility. No push.
