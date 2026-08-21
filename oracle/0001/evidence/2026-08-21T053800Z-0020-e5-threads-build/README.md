<!-- SPDX-License-Identifier: Apache-2.0 -->
# E5 first realization succeeded (P-DET-THREADS)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Failed drvs `7kfih24k`,
`wbjzpip6`, and farm AC6 `r92vgm4a`/`rxsnqlz7` are unchanged.

At HEAD `e1c7d5f` (review-96 / `dc35a84`, tag on `9b7a486`), one
supervised

`nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline`

built drv
`/nix/store/0qpldaycnz8x9lych91rhbvlp35gwppw-ghc-jvm-native-oracle-9.14.drv`
to
`/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14`.
Network disabled. Wall 2348.8s. Exit 0. `enableParallelBuilding =
false`. `THREADS=1`.

## Concurrency and tool selection

- Recipe: `enableParallelBuilding = false;` and `THREADS=1` in
  `nix/native-ghc.nix`. Wrapper SHA-256 unchanged
  `c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131`.
- Live `ps` at 2026-08-21T05:52:05Z:
  `make QUIET=1 DYNAMIC=0 USE_SYSTEM_CABAL=1 GHC0=…/ghc-9.8.4/bin/ghc
  CABAL0=_build/cabal/bin/cabal THREADS=1`.
- Stage1 compiler: one `ghc-9.8.4` process (GHC.Rename.Expr, then
  GHC.Driver.Downsweep). `QUIET=1` does not echo `THREADS=` into the
  Nix log.
- `cabal.project.common` package-wide `-j` was **not** removed. Cabal
  still overlapped some package `Starting`/`Building` lines.
- Stage1 Toolchains: host **ghc-9.8.4**, build **ghc-9.8.4**.
- Stage2 Toolchains: host **ghc-9.14**, build **ghc-9.8.4**.
- Stage2 configure: `checking for ghc... $out/e4-host-ghc/bin/ghc`.
- No `--with-hc-pkg` / `--with-build-hc-pkg`. No shared CLI
  `--ghc-options -fobject-determinism`. Wrap ghc still exec's
  `$out/cabal-store/stage1/.../bin/ghc -fobject-determinism`.
- Wrap siblings: `deriveConstants genapply genprimopcode ghc-pkg
  ghc-toolchain-bin hsc2hs unlit`.

## Interface / object / binary

| Artifact | SHA-256 | bytes |
| --- | --- | --- |
| Nix output hash | `sha256:04mrbrd0ba1fwd3h5gb8znxzwwyl2s5nb0hzdjhlbxi40x2r0b6x` | — |
| `$out/bin/ghc` | `775adac590ba117b89332cc3e97514e954c74a46ac53138bea67be1ac540d046` | 160999632 |
| `Paths_Cabal.hi` | `6241cc1d4f2a7c11e6cb2e9b99081f019fe506952e12e76e1ad9e8dd6e6e6f1c` | 10397 |
| `Dummy.hi` (ghc-bignum) | `6d7861f2251fb6b890f3c784be55086388e7322ca4be0a86ac950b33a44b68c2` | 850 |

`Paths_Cabal.hi` ABI `fbddbcc8b1efa98c602da79870af52c8`, iface
`d7813f357e07dcc2a6f4b2ff64cf8b96`, src `625f321c8b04da1518e2938d734b54c5`.
Sandbox nonce `nix-66999-1701424855` is absent from wrap script,
`$out/bin/ghc`, and `Paths_Cabal.hi`.

## Not AC6

A second realization of **this exact drv** (`0qpldayc`) is still
required. Exact hash equality only. Do not treat first-realization
success as AC6. Do not add E6–E7. Do not post-process. Do not complete
Goal 0020. Do not unblock Goal 0001. Do not write
`oracle/expected/0001/`.
