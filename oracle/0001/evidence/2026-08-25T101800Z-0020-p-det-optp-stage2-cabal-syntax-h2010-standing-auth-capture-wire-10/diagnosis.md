<!-- SPDX-License-Identifier: Apache-2.0 -->
# 101800Z standing-auth wire 10 — diagnosis

Valid foreground supervision. Helper `2ac2acc0…` (101500Z).

| Field | Value |
|-------|--------|
| Parent | `7e3c39d` |
| Drv | `iahbx2g0y2j9ydmarzygmqg7km6zdxb-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `47n1h5fq…` |
| Exit | **1**, wall **1755.3s** |

## Progress (FACT)

101500Z **falsified**: Cabal-syntax **compiled and installed** 140/140
modules (085500Z held). hp2ps and unlit completed in the same stage2 pass.

## Failure (FACT)

host `hpc-bin-0.69` exe `hpc` failed during configure with the identical
4-line log as wire 9:

```
<no location info>: error: [GHC-49196] Can't find app/Main.hs
```

Log:
`…/stage2/logs/host/aarch64-apple-darwin/hpc-bin-0.69-hpc` (captured).

## Production argv shape (VERIFIED offline)

| Field | Value |
|-------|--------|
| cwd class | `…/build/hpc/hpc-tmp` (shadow under `hpc-tmp/.p-det-optp-out-stable/…`) |
| branch class | `no_out_optp` when argv has no `$out` `-optP` macro |
| source token | bare relative `app/Main.hs` (Cabal main-is under `hs-source-dirs: app`) |
| `-i` shape | absolute `…-source/app` and `…-source/src` (from `setup-config` strings) |
| GHC repro | `ghc app/Main.hs` from `hpc-tmp` → exact GHC-49196 string |
| GHC repro fix | `ghc /nix/store/…-source/app/Main.hs` from `hpc-tmp` → file found |

No `OptPArgvCapture` lines in wire 10 stderr (capture emits on
`OptPOutStableError` only; GHC exited 1 without helper error).

## Why 101500Z did not take effect (VERIFIED)

101500Z extends `absolutize_non_optp_path_args` for `-i`+`app`/`-iapp`
attached tokens. That function runs only when:

1. `$out` `-optP` rewrite runs (`collect_out_optp_files` non-empty), **and**
2. `shadow_exec` is true **or** (after 103500Z) `cabal_make`; **or**
3. (after 103500Z) `no_out_optp` branch.

Wire 10 failure is the **configure main-is probe**: `no_out_optp` with
relative `app/Main.hs` while process cwd is `hpc-tmp`, not package
source. 101500Z never rewrote the bare main-is path token and did not
run on the `no_out_optp` branch.

## Remediation

`2026-08-25T103500Z-…-hpc-bin-relative-main-abs` (Revision 35): infer
component source root from absolute `-i …/app`/`…/src`; absolutize bare
relative `app/Main.hs`; run `absolutize_non_optp_path_args` on
`no_out_optp` and always on `cabal_make`.
