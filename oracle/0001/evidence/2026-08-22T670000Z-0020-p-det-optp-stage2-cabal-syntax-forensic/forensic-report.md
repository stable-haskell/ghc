<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax forensic report (670000Z)

## Verified (FACT)

| Item | Source |
|------|--------|
| 140 home modules | `stage2/logs/build/.../Cabal-syntax-3.17.0.0` compile lines → `verified/module-list-140.txt` (SHA-256 `782b4152…`) |
| `leftover=140` | equals module count in offline replay without `-i`/`-I`/rsp |
| `rsp=1` | user argv had `@` response file (660000Z capture) |
| `-fbuilding-cabal-package`, `--make`, `-O`, five `-i`, three `-I` | 660000Z `OptPArgvCapture v1` redacted head |
| `-XNoImplicitPrelude` once | `strings` on host `setup-config` |
| `err=other` (not `missing-source`) | 660000Z package log capture line |
| Wrapper participates | `OptPOutStableError` + capture in host package log |
| `cabal_macros.h` present | `stage2/build/host/.../build/autogen/cabal_macros.h` (9718 B) |

## Offline replay (FACT)

`replay/offline_transform_replay.py` on live helper `de900dd4`, read-only
`bql5hykw` paths, reconstructed Cabal `--make` argv (140 modules, package-dbs
from `setup-config` strings):

| Case | `is_cabal_library_make_optp_probe` | `err_code` | `err_msg` |
|------|-----------------------------------|------------|-----------|
| full, no `-XNoImplicitPrelude` | false | `missing-source` | `missing source` |
| full, with `-XNoImplicitPrelude` | **true** | **`other`** | **`source dir is not writable`** |
| head5, with `-XNoImplicitPrelude` | true | `other` | `source dir is not writable` |

**INFERENCE:** 660000Z `err=other` implies `-XNoImplicitPrelude` was present
(probe match). Without it, replay yields `err=missing-source` (not observed).

Read-only store replay: `materialize_one` → `source dir is not writable`
(`os.access(cwd, W_OK)` false on `/nix/store/...` today).

Writable minimal tree replay (partial argv): `transform` **OK** (not sufficient
to prove in-build exception).

## Not verified (UNKNOWN / INCOMPLETE)

| Gap | Why |
|-----|-----|
| Full expanded argv | v1 capture truncates at 40 tokens / 768 B (`-package-id <truncated>`) |
| Response-file contents | no `ghc.*.rsp` retained under `bql5hykw` |
| Exact `-package-id` list | not recoverable from `setup-config` strings alone |
| Exact `-package-env` path | capture shows `<path>` only |
| Exact `-i`/`-I` paths | replay with guessed paths yields `leftover=145`, not 140 |
| In-build exception message | v1 logs `err=other` code only, not `OptPCaptureExc` text |
| Why in-build failed if cwd was writable | base `--make` probe succeeded same wave; Cabal-syntax writable partial replay succeeds |

## Reconstruction verdict

**INCOMPLETE.** Cannot prepare falsifiable Cabal-syntax semantic proposal without
guessing. Next bounded step: **680000Z v2 capture** (proposed helper + env only;
not wired).

## Distinction table (FACT)

| Capture | Site | modules | probe | err |
|---------|------|---------|-------|-----|
| fn83yaj | configure `--make` | — | exe `-no-hs-main` | `no-primary-source` |
| m2rny7q1 base install | `--abi-hash` | 236 | install probe | `missing-source` |
| **bql5hykw Cabal-syntax** | host `--make` | **140** | **library `--make`** | **`other`** |
