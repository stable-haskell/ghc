<!-- SPDX-License-Identifier: Apache-2.0 -->
# 080000Z — Rev44 build/lib/include causal characterization (FACT)

Closes 070000Z INFERENCE to **FACT** using preserved incomplete out forensics and
Rev43 argv replay.

| Claim | Status |
|-------|--------|
| `HsTimeConfig.h` under real `$out/.../time-1.15/build/lib/include` | **FACT** (5861 bytes; sha256 `5a0d4069…`) |
| Rev43 shadow for that `-I` path empty | **FACT** (argv replay at `e477b50`) |
| ghc-internal `build/include` completed under Rev43 | **FACT** (log + forensics) |
| Rev43 materialized `HsBaseConfig.h`/`EventConfig.h` in shadow | **FACT** (argv replay) |

Bounded fix scope: extend materialization to exact `.../build/lib/include`
suffix only. No build launched from this package.

Forensics preserved: `rev43-first-070000Z` and `rev42-first-032000Z`.
