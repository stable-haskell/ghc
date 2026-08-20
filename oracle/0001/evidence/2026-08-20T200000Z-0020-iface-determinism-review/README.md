<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated iface-determinism review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `8e1589c`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent,
`children_active` false. No compiler build. `nix/native-ghc.nix`
untouched (SHA-256 `00d6631a…`). AC6 / I-063 unchanged.

**VERDICT: MUST NOT complete Goal 0020.** F20-SECOND-BUILD remains
high. `--show-iface` facts hold: Dummy/Id keep ABI/src; flags
fingerprint differs; Paths_* still bake store-dir. GHC 9.14 has no
`-fdebug-prefix-map`; 192200Z P-DET-PREFIX as that flag is withdrawn.
E1–E7 **MAY** be sequential recipe experiments on a new drv.
Primary E1 falsifier is `Paths_Cabal.hi` nonce (Dummy flags are
not proven store-dir). Post-build UUID/strip **MUST NOT**.
String-removal is not AC6.
