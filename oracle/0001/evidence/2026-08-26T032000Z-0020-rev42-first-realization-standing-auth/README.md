<!-- SPDX-License-Identifier: Apache-2.0 -->
# 032000Z — Rev42 first realization (standing-auth) — FAILED

031500Z-authorized first realization of Revision 42. **Not wire 20.**

| Field | Value |
|-------|--------|
| HEAD at launch | `8ade149` |
| Helper | `8bfec1bb…` |
| Drv | `jcw89klg…` |
| Out | `qr3aa9a41…` (exists, **not valid**) |
| Mode | `nix-build DRV` (no `--check`, no `--rebuild`) |
| Supervise | `done exit=1` wall ≈1291.6s |
| Launch verification | `ok: true` (live); complete `supervisor_not_alive` expected |
| Check-rebuild | **not** launched (out invalid) |
| Wire 20 | not started |

## Outcome (FACT)

Stage2 failed building `host:ghc-internal-9.1400.0`: `clang` in Haskell C
pre-processor exit 1; `HsBaseConfig.h` / `EventConfig.h` **file not found**.
Those headers **are** present under
`…/ghc-internal-9.1400.0/build/include/` in the preserved incomplete out.
Empty `.p-det-optp-out-stable` seen under `libffi-clib` source. No
`OptPOutStableError` text in the log.

## Inference (not proven)

Rev42 `$out`-rooted `-I`/outdir stabilize may have diverted HsCpp include
search from configure-generated `build/include` without materializing those
headers into SHADOW. Dummy micro-suite did not cover this class.

## Preserved

Incomplete out copy: `.cache/forensics/rev42-first-032000Z/qr3aa9a41-incomplete`
(gitignored). Do not GC casually.

## Next

Fresh adversarial review of this failure. **Do not edit the fix. Do not
launch another build or wire 20 from this package alone.**
