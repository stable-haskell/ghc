<!-- SPDX-License-Identifier: Apache-2.0 -->
# 090000Z — Rev44 first realization (standing-auth) — FAILED

Standing-operator-authorized (AGENTS.md rule 14) first realization of Revision 44 after
084500Z `fix_accepted`. **Not wire 20.**

| Field | Value |
|-------|--------|
| HEAD at launch | `9543435` |
| Helper | `a962967f…` |
| Drv | `rmfri7zw…` |
| Out | `wgnl1s17…` (exists, **not valid**) |
| Mode | `nix-build DRV` (no `--check`, no `--rebuild`) |
| Supervise | `done exit=1` wall ≈1423.7s |
| Launch verification | `ok: true` (live) |
| Check-rebuild | **not** launched |
| Wire 20 | not started |

## Outcome (FACT)

**Partial Rev44 success:** `ghc-internal` **Completed**. `time-1.15` compiled modules **1–14**
(past Rev43/Rev44 `HsTimeConfig.h` HsCpp gate). Failed module **15/47**
`Data.Time.Clock.Internal.CTimespec`: `clang` in **C Compiler** phase;
`HsTime.h` **file not found**.

| Header | Location in incomplete out |
|--------|---------------------------|
| `HsTimeConfig.h` | `…/time-1.15/build/lib/include/` (configure-generated) |
| `HsTime.h` | `stage2/src/time-1.15/lib/include/` (static package header) |

No `OptPOutStableError` in log.

## Inference (not proven)

Rev44 `build/lib/include` materialization cleared the configure-generated header
class. The C Compiler FFI path for `CTimespec` may require delivery of static
`lib/include` headers from the package source tree — a **distinct** class from
`$out/.../build/lib/include`.

## Preserved

Incomplete out: `.cache/forensics/rev44-first-090000Z/wgnl1s17-incomplete` (~3.2G).
Prior forensics: `rev42-first-032000Z`, `rev43-first-070000Z`.

## Next

Fresh adversarial review. **Do not edit the fix. Do not launch another build.**
