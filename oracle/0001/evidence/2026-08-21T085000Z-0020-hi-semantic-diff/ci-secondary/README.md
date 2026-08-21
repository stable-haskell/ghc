<!-- SPDX-License-Identifier: Apache-2.0 -->
# Secondary: GitHub CI on `stable-ghc-9.14` only

Recorded **before** workflow inspection:

```json
{
  "branch": "stable-ghc-9.14",
  "sha": "2c2ebfa8a18a017f023d3681efc98e6731281abd"
}
```

See `stable-ghc-9.14-sha.json`. Local ghc-src
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` matches GitHub
raw files at that SHA (`source-bind-2c2ebfa8.json`), including
`.github/workflows/ci.yml` SHA-256
`df4df84e778c590e5c0f60400ee726679cfb3dd13f6c3921d6eae875faa0a8ba`.

## What CI runs at this SHA

- `on.push.branches`: `[stable-ghc-9.14, stable-master]` — **not**
  `ghc-9.14`
- `make QUIET=1 DYNAMIC=${{ matrix.dynamic }}` and
  `USE_SYSTEM_CABAL=1` on cabal-cache hit
- Not Hadrian for the compiler
- `THREADS` Makefile default is `CPUS+1`; CI does not pass
  `THREADS=1`
- Stage1: `GHC0` (9.8.4) builds stage1 (`--with-build-compiler=$(GHC0)`)
- Stage2: host units via stage1 GHC

`nix/native-ghc.nix` already uses `QUIET=1 DYNAMIC=0
USE_SYSTEM_CABAL=1` and `THREADS=1`.

## Not claimed

This is **not** a proof that CI stage1 nondeterminism is the E5
flags cause. E5 `lib/settings` and stage1 `lib/settings` are
byte-identical across orig/copy
(`0c89773c774e59024d774ad65944a2d5f24faeb986060149a8ae1d96c3acea3a`).
`toolSettings_opt_P` is `[]` / `fingerprint0`. Stage1 `bin/ghc`
bytes differ; wrap texts are identical. No Dummy recompile with the
two stage1 binaries in this slice (prior copy-stage1 compile
SIGKILL is a limitation, not a root cause).

## Rejected

Do not use branch `ghc-9.14` / `902339d`. See `../quarantine/`.
The interrupted `084600` directory is not CI evidence.
