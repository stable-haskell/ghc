<!-- SPDX-License-Identifier: Apache-2.0 -->
# E3 `--rebuild` is not deterministic

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

At HEAD `1259b74`, one supervised

`nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline`

rebuilt derivation
`/nix/store/rr05gxqd1cwmpyv6yrkvw5v85nyj9zf3-ghc-jvm-native-oracle-9.14.drv`.
Network disabled. Wall 2042.5s. Exit 1.

Nix error:

`may not be deterministic: output "/nix/store/xikqjf9zw2swy9schmfsspgc5fnzqxm7-ghc-jvm-native-oracle-9.14" differs`

Check output
`/nix/store/v6z9j82riwfalnjxz9ld216d7bpnlxwz-ghc-jvm-native-oracle-9.14`
is not a valid Nix path. Copied to
`.cache/forensics/v6z9j82riwfalnjxz9ld216d7bpnlxwz-ghc-jvm-native-oracle-9.14`.
Binary SHA-256 `ebf89374…` vs `714d4ef0…` (170713776 vs 170715728).

**E3 plan falsifier not hit.** Zero `nix-PID-NONCE` /
`/nix/var/nix/builds` in `Paths_Cabal.hi` or published `bin/ghc` on
either realization. `AutoApply.cmm.h` stays the six-plus
`$out/stage2/store/...` class under registered `xikqjf9z…` (83).
Unstripped debug RTS still has `/build/source/rts` on the check
output (filemap applied). Pretty-printed Paths install dirs are the
same six `xikqjf9z…/stage2/store/...` strings on both sides.

**AC6 of this drv fails.** Raw `Paths_Cabal.hi` still differs
(offset 13 RelBin, +2 bytes; ABI/src/iface/flags hashes differ;
opt/hpc/plugin/orphan match). `Dummy.hi` same size 824, first
difference at offset 31 (ABI/src match; iface/flags differ).
Do not treat string-removal or a `/build/` remap as AC6.
Do not add E4–E7 before review. Preserve E1/E2 evidence.
Goal 0001 stays blocked.
