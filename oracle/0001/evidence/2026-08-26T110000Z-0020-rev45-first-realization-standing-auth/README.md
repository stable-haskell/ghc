<!-- SPDX-License-Identifier: Apache-2.0 -->
# 110000Z — Rev45 first realization (standing-auth) — FAILED

Standing-operator-authorized (AGENTS.md rule 14) production validation of Revision 45 after
104500Z `fix_accepted`. **Not wire 20.**

| Field | Value |
|-------|--------|
| HEAD at launch | `931e15f` |
| Helper | `74777d73…` |
| Drv | `87drw9s2…` |
| Out | `2vr9lgrr…` (exists, **not valid**) |
| Mode | `nix-build DRV` (no `--check`, no `--rebuild`) |
| Supervise | `done exit=1` wall ≈1504.9s |
| Launch verification | `ok: true` (live) |
| Check-rebuild | **not** launched |
| Wire 20 | not started |

## Outcome (FACT)

**Partial Rev45 success:** `ghc-internal` host **Completed**. `time-1.15` host **Completed**
(all **47/47** modules including module 15 `CTimespec` — **HsTime.h cleared**). `unix-2.8.8.0`
and `file-io-0.1.5` host **Completed**. Failed `host:directory-1.3.10.0`: HsCpp
`HsDirectoryConfig.h` **file not found** on `System/Directory/Internal.hs` and `Config.hs`.

| Header | Location in incomplete out | sha256 |
|--------|---------------------------|--------|
| `HsDirectoryConfig.h` | `…/directory-1.3.10.0/build/HsDirectoryConfig.h` | `8637973883…` |
| `HsTime.h` (cleared) | `stage2/src/time-1.15/lib/include/HsTime.h` | `0d81dce4…` |

No `OptPOutStableError` in log. No `build/include` subtree under host directory dist.

## Inference (not proven without 120000Z)

Configure-generated `HsDirectoryConfig.h` lives at package **`build/` root**, not
`build/include` (Rev43 class), `build/lib/include` (Rev44), or `stage2/src/…/lib/include`
(Rev45). Rev45 shadow under source has autogen only; header not materialized.

## Preserved

Incomplete out: `.cache/forensics/rev45-first-110000Z/2vr9lgrr-incomplete` (~3.4G).
Prior forensics: `rev42-first-032000Z`, `rev43-first-070000Z`, `rev44-first-090000Z`.

## Next

Fresh adversarial review (113500Z). **Do not launch another build.**
