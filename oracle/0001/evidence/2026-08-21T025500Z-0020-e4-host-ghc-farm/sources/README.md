<!-- SPDX-License-Identifier: Apache-2.0 -->
# Sources for P-DET-HOST-GHC-FARM

- Cabal 3.17 `guessToolFromGhcPath` names: parent evidence
  `2026-08-21T023200Z-0020-e4-host-ghc-wrapper/sources/GHC.guessToolFromGhcPath.hs`
  (`ghc-pkg`, `hsc2hs`, `haddock`, `hpc`, `runghc`). `ghc-pkg` is required.
- `buildHcPkg` fallback (why this mapping omits `--with-hc-pkg`):
  parent `ProjectPlanning.configureToolchains.hs`.
- Real stage1 bindir: `e3-stage1-bindir.txt` from E3 output
  `/nix/store/xikqjf9zw2swy9schmfsspgc5fnzqxm7-ghc-jvm-native-oracle-9.14`.
