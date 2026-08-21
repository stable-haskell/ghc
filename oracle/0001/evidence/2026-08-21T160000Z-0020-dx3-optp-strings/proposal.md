<!-- SPDX-License-Identifier: Apache-2.0 -->
# Draft only: P-DET-OPTP-OUT-STABLE (not wired)

This is **not** a live-recipe change. Do **not** edit
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py` in this
commit. Do **not** start a compiler build. Not E6/E7.

DX3 proved Dummy `cpp-options.signature` is
`fingerprintStrings [ $out/stage2/…/autogen/cabal_macros.h, "-include" ]`
with first `$out` = `y7gqq93d` and `--rebuild` `$out` = `d6gjiy0`.

E2 already maps `--builddir` to `$out/stageN`. That puts the
realization store hash into a hashed `-optP` string whenever Nix
`--rebuild` assigns a different `$out` than the registered output.

## Smallest follow-on (governor, after isolated review)

In the host wrap only, rewrite GHC argv `-optP*` values that contain
the current `$out` to the same path with `$out` replaced by a constant
token (for example `/output`). Do not pass CLI `--ghc-options`. Do
not add E6 `-ghcversion-file` rewrite or E7 `-no_uuid`.

Falsifier: Dummy first vs check `cpp-options.signature` still differ
after two realizations of that new drv; or 9.8.4 sees the token as an
unknown flag (must not: wrap-only).

This draft does **not** authorize wiring. A later isolated review must
accept it before any recipe edit. Even matching realizations of a new
drv are not Goal 0020 completion until AC6 of that drv passes and the
goal criteria are unchanged.
