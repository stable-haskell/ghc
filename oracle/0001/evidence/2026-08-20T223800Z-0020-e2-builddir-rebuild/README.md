<!-- SPDX-License-Identifier: Apache-2.0 -->
# E2 `--rebuild` is not deterministic

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `8098d6c`, one supervised

`nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline`

rebuilt derivation
`/nix/store/wl2yh41paiwz1whx568jcyan7dzyv24q-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 2079.6s. Exit 1.

Nix error:

`may not be deterministic: output "/nix/store/ah8vybajbffhkyc4snlx9ksqsayvkf3l-ghc-jvm-native-oracle-9.14" differs`

Check output
`/nix/store/c06nhi030ny8b7sgdl892jxcmd51ggxj-ghc-jvm-native-oracle-9.14`
is not a valid Nix path. Copied to
`.cache/forensics/c06nhi030ny8b7sgdl892jxcmd51ggxj-ghc-jvm-native-oracle-9.14`.
Binary SHA-256 `27d9537c…` vs `9f2d2be8…` (170713792 vs 170714208).

**E2 path-class falsifiers not hit.** Zero `nix-PID-NONCE` /
`/nix/var/nix/builds` in `Paths_Cabal.hi` or `bin/ghc` on either
realization. Pretty-printed Paths install dirs are the six
`$out/stage2/store/host/aarch64-apple-darwin/{bin,lib,...}` strings
under the registered output `ah8vybaj…` on both sides. Parser.hs
suffixes use `$out/stage2/build/...`.

**AC6 of this drv fails.** Raw `Paths_Cabal.hi` still differs
(offset 13 RelBin, +7 bytes; ABI/src/iface/flags hashes differ;
opt/hpc/plugin/orphan match). `Dummy.hi` 824 vs 826 at offset 13.
Do not treat string-removal as AC6. Do not add E3–E7 before review.
Preserve E1 evidence. Goal 0001 stays blocked.
