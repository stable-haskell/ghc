<!-- SPDX-License-Identifier: Apache-2.0 -->
# 140000Z — Rev46 first realization (standing-auth) — FAILED

Standing-operator-authorized production validation of Revision 46. **Not wire 20.**

| Field | Value |
|-------|--------|
| HEAD at launch | `fb5b4d4` |
| Helper | `645e0eef…` |
| Drv | `wqy6rcff…` |
| Out | `8a2v95l9…` (exists, **not valid**) |
| Supervise | `done exit=1` wall ≈1604.5s |
| Launch verification | `ok: true` (live) |

## Outcome (FACT)

**Rev46 partial success:** `host:directory-1.3.10.0` lib **Completed** (`HsDirectoryConfig.h` cleared). Also **Completed:** hpc, hpc-bin, process, runghc, hsc2hs, ghci, ghc-internal, time, unix, file-io, and stage1 ghc-9.14.

**New failure:** `host:ghc-9.14` (stage2) HsCpp — missing `primop-vector-uniques.hs-incl`, `primop-data-decl.hs-incl`, `primop-vector-tys-exports.hs-incl` in `GHC/Builtin/*`.

Forensics: `.cache/forensics/rev46-first-140000Z/8a2v95l9-incomplete` (~3.9G).

## Next

143500Z failure adversarial review. **Do not launch another build without bounded Rev47 design.**
