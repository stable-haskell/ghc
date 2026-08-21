<!-- SPDX-License-Identifier: Apache-2.0 -->
# DX3 P-DIAG-OPTP-STRINGS

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
No native-ghc rebuild. No live-recipe edit. Not E6/E7.

## Exact Dummy lists

Cabal Dummy `-optP-include` then `-optP<path>`. `addOptP` prepends, so
`fingerprintStrings` hashes `[path, "-include"]`.

| Side | ordered `-optP` values | Fingerprint |
|---|---|---|
| first | `y7gqq93d…/stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen/cabal_macros.h`, `-include` | `9711c37daff6e712ea20f13bdb59235e` |
| check | `d6gjiy0…/stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen/cabal_macros.h`, `-include` | `b0625122fab652163853820b259a17cb` |

Same match for Dummy_prim, Data.Maybe, Paths_Cabal. Sandbox
`_build/stage2` paths do **not** match. `cabal_macros.h` **bytes** are
identical; only the path string differs.

Stage1 fwrite compile of Dummy with those two `-optP` paths reproduces
the stored `cpp-options.signature` values exactly.

`includePaths` / dumped `cpp-options.includes` are a **different**
IfaceDynFlags field. Check Dummy dumps still print registered
`y7gqq93d` `-I` directories. Do not treat those as the `-optP` strings.

## Nix `--rebuild` $out (from logs)

First `nix-build.log`: `setupDistPref` uses `y7gqq93d`.
Rebuild log line 1: `checking outputs of '1wax7zhy…drv'`.
Rebuild `setupDistPref` / `--prefix` use `d6gjiy0`.
Nix error: output `y7gqq93d` differs. Measurements `check_out` is
`d6gjiy0`.

## E2

E2 maps `--builddir` to `$out/stageN`. Cabal then emits
`-optP$out/stage2/build/host/…/autogen/cabal_macros.h`. That is
stable only if `$out` is the same string both times. Under
`--rebuild` it is not.

Draft follow-on (not wired): `proposal.md`.
