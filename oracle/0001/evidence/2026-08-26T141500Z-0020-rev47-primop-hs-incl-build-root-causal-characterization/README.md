<!-- SPDX-License-Identifier: Apache-2.0 -->
# 141500Z — Rev47 primop `.hs-incl` build-root causal characterization

Closes 140000Z INFERENCE to **FACT** using preserved forensics and Rev46 helper replay.

## Shared source directory (FACT)

All three missing files and **20** top-level `*.hs-incl` artifacts share:

```text
$out/stage2/build/host/aarch64-apple-darwin/ghc-9.14/build/
```

Same six-part Rev46 topology predicate (`stage2/build/<host|build>/<platform>/<package>/build`).

## Production argv (replay FACT)

| Role | Path |
|------|------|
| pre `-I` | `$out/stage2/build/host/aarch64-apple-darwin/ghc-9.14/build` |
| post `-I` | `.p-det-optp-out-stable/stage2/build/host/aarch64-apple-darwin/ghc-9.14/build` |
| `-outputdir` | same as pre `-I` (alias) |

Rev46 shadow after transform: **empty** (no `.h`, no `.hs-incl`).

Directory control (Rev46 cleared): shadow contains `HsDirectoryConfig.h` only.

## Why Rev46 correctly excluded `.hs-incl`

`materialize_package_dist_build_configure_headers` filters `src.suffix != ".h"`.
Generated primop includes are `.hs-incl`, not configure `.h` headers.

## Named-only vs topology

| Approach | Verdict |
|----------|---------|
| Named 3 primop files only | **Unsafe** — 20 top-level `.hs-incl` on disk; other GHC modules may need additional includes |
| Same six-part topology + top-level regular `.hs-incl` | **Bounded** — extends Rev46 materializer filter only; no nested trees |

No build launched from this characterization.
