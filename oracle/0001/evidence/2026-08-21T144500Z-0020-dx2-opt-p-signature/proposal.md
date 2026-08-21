<!-- SPDX-License-Identifier: Apache-2.0 -->
# DX2 P-DIAG-OPT-P-SIGNATURE — diagnosis, not a live recipe

This is **not** a recipe change. It does **not** edit
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py`. It does
**not** start a compiler build. It does **not** reopen E6 or E7.

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

## Purpose

DX1 named the in-situ Dummy/ordinary IfaceDynFlags difference as
`cpp-options.signature` (`opt_P_signature`). Stage1 identity and
equal-argv `opt_P_signature` fingerprint0 were already falsified.
This slice traces the 2c2ebfa8 computation and runs cheap stage1
Dummy pairs that change one input at a time.

## Source map (2c2ebfa8)

1. CLI `-optP*` → `addOptP` updates `toolSettings_opt_P` and
   `toolSettings_opt_P_fingerprint = fingerprintStrings (...)`.
2. CLI `-ghcversion-file PATH` → `addGhcVersionFile` sets
   `ghcVersionFile = Just PATH`. It does **not** call `addOptP`.
3. Pipeline CPP (`getGhcVersionIncludeFlags`) emits
   `["-include", path]` when the preprocessor runs. That is not
   `DynFlags` `opt_P`.
4. `opt_P_signature` = `(wayOptP list, toolSettings_opt_P_fingerprint)`.
   Vanilla ways yield `[]`. The dumped `signature: (FP) []` is that pair.
5. `picPOpts` is hashed as `ifaceCppOpts` (`-U__PIC__`/`-D__PIC__`),
   not as the signature Fingerprint.
6. Cabal 3.17 Dummy argv always includes
   `-optP-include` / `-optP<autogen>/cabal_macros.h` (not in the
   DX1 Nix log; reconstructed from Cabal Dummy `@rsp` 0012).
7. Makefile STAGE1/STAGE2 pass
   `--ghc-options "-ghcversion-file=$(NORMALIZE_FP CURDIR/rts/include/ghcversion.h)"`.
   DX1 logs show that path with a Nix sandbox nonce.

## Pairs (one input at a time)

Compiler: DX1 first-realization **stage1**
`/nix/store/y7gqq93dpg27p2iz0svnhahbgqhrhq2y-…/cabal-store/stage1/…/bin/ghc`.
Never `d6gjiy0/bin/ghc`, never E5 `COPY/bin/ghc`, never wrap.

Closest Dummy argv: Cabal Dummy `@rsp` plus Makefile
`-ghcversion-file` plus wrap `-fobject-determinism`
`-fwrite-if-self-recomp-flags`. Shared `-outputdir`.

- **(A)** only `-ghcversion-file` path; byte-identical contents
  under sandbox-like roots `…/NONCE/source/rts/include/ghcversion.h`.
- **(B)** contents at a stable path.
- **(C)** omit `-ghcversion-file`.
- **rsp:** Cabal-style `@file` with the same `-optP-include`.
- **NEG:** only the `-optP` include path (positive hashed control).
- **nooptP:** ghcversion-file a vs b with no `-optP` (E6-negative
  coverage replay).
- **verbose:** `-v2` and, separately, `-XCPP -v2` to capture
  preprocessor argv. `-XCPP` is **not** part of A/B/C.

## E6-negative reconciliation

075200Z used `llniv2pm/bin/ghc` (E5 stage2), Probe.hs, no Cabal
`-optP-include`. fwrite dumps stored
`(00000000000000000000000000000000) []`. That is **not** the
in-situ Dummy Fingerprint. This slice covers the missing
non-zero `toolSettings_opt_P_fingerprint` condition.

Do **not** reopen E6 unless A/B/C prove `ghcversion-file` is a
hashed `opt_P_signature` input **and** a fresh isolated review
explicitly revises the prior prohibition.

## CI ghcversion-file pattern (not a reproducibility claim)

Stable Haskell cabal-first Makefile and GitHub CI job 85750584380
pass an **absolute** `CURDIR/rts/include/ghcversion.h`. Hadrian
uses a relative path and is not this pin's driver. CI success is
**not** AC6 evidence.

## Protected

- Live recipe hashes stay `nix/native-ghc.nix` `0d162fa1…` and
  wrapper `13d3d587…`.
- No E6-E7 in the recipe.
- No post-process, no expected oracle, no push.
