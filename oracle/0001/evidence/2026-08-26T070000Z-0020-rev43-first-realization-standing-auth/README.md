<!-- SPDX-License-Identifier: Apache-2.0 -->
# 070000Z — Rev43 first realization (standing-auth) — FAILED

Standing-operator-authorized (AGENTS.md rule 14) first realization of Revision 43 after
063000Z `fix_accepted`. **Not wire 20.**

| Field | Value |
|-------|--------|
| HEAD at launch | `b79e710` |
| Helper | `d0919f64…` |
| Drv | `0apd2s2z…` |
| Out | `1rx48znv…` (exists, **not valid**) |
| Mode | `nix-build DRV` (no `--check`, no `--rebuild`) |
| Supervise | `done exit=1` wall ≈1372.3s |
| Launch verification | `ok: true` (live); complete `supervisor_not_alive` expected |
| Check-rebuild | **not** launched (out invalid) |
| Wire 20 | not started |

## Outcome (FACT)

Stage2 progressed past **ghc-internal** (Rev43 fix verified: `HsBaseConfig.h` /
`EventConfig.h` under `build/include`). Failed building `host:time-1.15`: `clang` in
Haskell C pre-processor exit 1; `HsTimeConfig.h` **file not found**. Configure created
`HsTimeConfig.h` under `…/time-1.15/build/lib/include/` in the incomplete out (not
`build/include`). No `OptPOutStableError` in log.

## Inference (not proven)

Rev43 materializes only `…/build/include`. The time package uses `build/lib/include`
for configure-generated headers; include_dir stabilization may leave SHADOW without
those headers. Dummy / ghc-internal micro-suite did not cover this layout.

## Preserved

Incomplete out copy: `.cache/forensics/rev43-first-070000Z/1rx48znv-incomplete`
(~3.2G; some shadow symlink targets permission-denied on copy). Do not GC casually.

## Next

Fresh adversarial review of this failure. **Do not edit the fix. Do not launch another
build or wire 20 from this package alone.**
