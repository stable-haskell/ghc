<!-- SPDX-License-Identifier: Apache-2.0 -->
# 090600Z standing-auth wire 9 — diagnosis

Valid foreground supervision. Helper `ef2a80fb…` (085500Z).

| Field | Value |
|-------|--------|
| Parent | `1089d62` |
| Drv | `22pdyflpr10ninn32bmkf14k68464qqd-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `947g00875…` |
| Exit | **1**, wall **1613.7s** |

## Progress (FACT)

085500Z held: Cabal-syntax **compiled and installed** 140/140 modules.
No `dest_root_not_writable`. hp2ps and unlit **completed** in the same
stage2 pass.

## Failure (FACT)

host `hpc-bin-0.69` exe `hpc` failed during configure:

```
<no location info>: error: [GHC-49196] Can't find app/Main.hs
```

Log: `…/stage2/logs/host/aarch64-apple-darwin/hpc-bin-0.69-hpc` (captured).

## Filesystem (FACT)

- Source pin: `an5jpyihbmgih4hyh0n0kjlvmfamvsmv-source` (`hpc-bin@5923da3f…`)
- `app/Main.hs` present on disk
- Build dir: `…/hpc-bin-0.69-hpc` under incomplete out `947g00875…`

## Verified mechanism (101500Z offline)

`absolutize_non_optp_path_args` on base helper `ef2a80fb…`:

- `['-i', 'app', '-i', 'src']` → separate `-i` + `/abs/app` (broken) and
  attached `-i/abs/src` (fixed by 120900Z)
- Offline GHC 9.8.4: separate `-i /abs/app` → *target is not a module*;
  attached `-i/abs/app` compiles `Main.hs`

Cabal `hs-source-dirs: app, src` for exe `hpc` passes `-i`+`app` in the
same class as Cabal-syntax `-i`+`src`. Fix: extend 120900Z attached
`-i{abs}` for `app`/`-iapp`. See `2026-08-25T101500Z-…-hpc-bin-app-include-attached`.
