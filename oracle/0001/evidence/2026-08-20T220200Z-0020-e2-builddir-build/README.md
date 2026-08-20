<!-- SPDX-License-Identifier: Apache-2.0 -->
# E2 first realization (P-DET-BUILDDIR)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `8098d6c` (reviewed mapping from `34b21a1`), one supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/wl2yh41paiwz1whx568jcyan7dzyv24q-ghc-jvm-native-oracle-9.14.drv`
to
`/nix/store/ah8vybajbffhkyc4snlx9ksqsayvkf3l-ghc-jvm-native-oracle-9.14`.
Network disabled. Wall 2049.9s. Exit 0.

**Plan falsifier not hit on this realization.** `bin/ghc` Parser.hs
suffixes use `$out/stage2/build/.../GHC/{Cmm/,}Parser.hs` (117+96).
Zero `nix-PID-NONCE` / `/nix/var/nix/builds` in `bin/ghc`.

**Paths_Cabal.hi build-private nonce falsifier not hit on this
realization.** Six install-dir CStrings are under
`$out/stage2/store/host/aarch64-apple-darwin/{bin,lib,...}`.
Zero `nix-PID-NONCE`. Zero `cabal-store` in Paths. Configure
`--prefix` used `$out/stageN/store` (distStoreDirLayout =
builddir/store).

This is **not** AC6. A second realization of this exact drv is
required. Do not treat string-removal as AC6. Do not add E3–E7.
Preserve E1 evidence (drv `392yiy2v` still mismatched).
