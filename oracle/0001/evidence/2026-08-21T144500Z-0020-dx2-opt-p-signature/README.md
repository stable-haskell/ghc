<!-- SPDX-License-Identifier: Apache-2.0 -->
# DX2 P-DIAG-OPT-P-SIGNATURE (cheap source-backed probe)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

Diagnosis of the DX1 named member `cpp-options.signature` /
`ifaceCppSig` / `opt_P_signature`. **Not** an AC6 fix. **Not** E6/E7.
No native-ghc derivation build. No live-recipe edit.

Compiler: DX1 first-realization stage1
`/nix/store/y7gqq93dpg27p2iz0svnhahbgqhrhq2y-…/cabal-store/stage1/…/bin/ghc`.
Never `d6gjiy0/bin/ghc`, never E5 `COPY/bin/ghc`.

## Source (stable-ghc-9.14 @ 2c2ebfa8)

- `-optP` → `addOptP` → `toolSettings_opt_P_fingerprint = fingerprintStrings`
- `-ghcversion-file` → `addGhcVersionFile` sets `ghcVersionFile` only
- Pipeline CPP emits `["-include", path]` (`getGhcVersionIncludeFlags`)
- `opt_P_signature` = `(wayOptP list, toolSettings_opt_P_fingerprint)`
- `picPOpts` is `ifaceCppOpts`, not the signature Fingerprint

## Pairs (shared `-outputdir`, fwrite on)

| Case | cpp-options.signature |
|---|---|
| ident ×2 (Cabal Dummy `-optP-include`) | `(6460846d…) []` equal, **non-zero** |
| (A) ghcversion-file path, identical bytes | equal to ident |
| (B) contents at a stable path | equal to ident |
| (C) omit ghcversion-file | equal to ident |
| Cabal-style `@rsp` same `-optP` | equal to ident |
| NEG only `-optP` include path | **differs** `(c0bbbbe4…) []` |
| no `-optP`, ghcversion-file a vs b | fingerprint0 both |

Dummy src hash `a0ab9e42…` matches DX1 Dummy_bignum.

## E6-negative coverage

075200Z fwrite dumps stored fingerprint0 (no `-optP`). That is **not**
the in-situ Dummy Fingerprint. This slice covers the missing non-zero
condition. `ghcversion-file` is still **not** a hashed
`opt_P_signature` input. E6 stays forbidden.

## Preprocessor argv

Dummy has no `CPP`; `-v2` does not invoke `hs-cpp`. With `-XCPP -v3`,
clang `-E` includes both `cabal_macros.h` (`-optP`, hashed) and the
sandbox `ghcversion.h` (pipeline only, not in the signature).

## CI path pattern (not AC6)

Makefile and GitHub CI job 85750584380 pass absolute
`CURDIR/rts/include/ghcversion.h`. Hadrian relative path is not this
pin's driver. CI success is not reproducibility.
