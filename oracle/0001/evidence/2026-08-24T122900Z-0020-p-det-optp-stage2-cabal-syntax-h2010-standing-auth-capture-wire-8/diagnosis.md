<!-- SPDX-License-Identifier: Apache-2.0 -->
# 122900Z standing-auth wire 8 — diagnosis

Valid foreground supervision. Helper `8e49b028…` (120900Z attached `-i{abs}`).

| Field | Value |
|-------|--------|
| Parent | `6679b0c` |
| Drv | `pwfgn8sy…` (NEW) |
| Incomplete out | `jxbgprf…` |
| Exit | **1**, wall **1597.2s** |

## Progress (FACT)

120900Z held: Cabal-syntax **compiled and installed** 140/140 modules.
No `src is not a module`. H2010 ord=1 **evaluated** for first time.

## Failure (FACT)

Install-step `--abi-hash` on host Cabal-syntax failed with:

- `OptPOutStableError` / `OptPCaptureExc … msg=source dir is not writable`
- `OptPH2010ProbeTrace v1 ord=1 phase=branch name=identify_source_dirs order=6`
- `phase=shadow role=materialize_one branch=dest_root_not_writable topo=…/syntax/src/Distribution w_ok=0`

Captured argv: `modes=--abi-hash leftover=140 rsp=0 n=215`; `-XHaskell2010`;
`-hide-all-packages`; `-optP-include` `$out` macros; `-outputdir`/`-odir`.

## Verified mechanism (085500Z offline)

`is_cabal_library_abi_hash_install_optp_probe` matches NIP (`-XNoImplicitPrelude`)
only. H2010 install `--abi-hash` with module leftovers missed both
`h2010_library_make` (`--make` required) and NIP abi-hash probe, so
`identify_source_dirs` picked read-only nix store source dirs as
`materialize_one` dest roots.

Fix: add `is_cabal_library_abi_hash_haskell2010_install_optp_probe` →
`library_make_shadow_root` (`h2010_abi_hash_install` branch). See
`2026-08-25T085500Z-…-abi-hash-install-shadow`.
