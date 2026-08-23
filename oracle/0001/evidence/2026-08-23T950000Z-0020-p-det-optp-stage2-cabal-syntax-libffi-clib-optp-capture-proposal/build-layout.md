<!-- SPDX-License-Identifier: Apache-2.0 -->
# stable-ghc-9.14 build layout (FACT, 940000Z incomplete out)

Observed under `$out/` (E1/E2 nonce-free paths). No argv inference.

```
$out/
  stage1/
    src/libffi-clib-3.5.2/          ← Cabal source tree
    build/host/.../libffi-clib-3.5.2-<hash>/  ← dist dir (host)
    logs/host/.../libffi-clib-3.5.2-<hash>    ← package log (stderr tee)
    store/host/.../                   ← installed units
  stage2/
    src/libffi-clib-3.5.2/
    build/host/.../libffi-clib-3.5.2-<hash>/
    logs/host/.../libffi-clib-3.5.2-<hash>    ← 4-line abort log
    (no stage2/.../Cabal-syntax-3.17.0.0 log path materialized)
  e4-host-ghc/                      ← stage1 wrapped host GHC farm
  cabal-store/stage1|stage2/
```

Stage2 host compiles use stage1 `e4-host-ghc` wrapped GHC (`P-DET-HOST-GHC-FARM
E4`). Package logs route wrapper stderr from `$out/stageN/logs/{host|build}/…`.

Capture extract path (proposed):

`$out/stage2/logs/host/aarch64-apple-darwin/libffi-clib-3.5.2-*`

plus optional stage1 host libffi logs for contrast (completed in 940000Z).
