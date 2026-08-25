<!-- SPDX-License-Identifier: Apache-2.0 -->
# 100000Z — Rev45 stage2/src lib/include causal characterization (FACT)

Closes 090000Z INFERENCE to **FACT** using preserved Rev44 incomplete out forensics and
Rev44 argv replay.

| Claim | Status |
|-------|--------|
| `HsTime.h` under real `$out/stage2/src/time-1.15/lib/include` | **FACT** (558 bytes; sha256 `0d81dce4…`) |
| `HsTimeConfig.h` under real `$out/.../build/lib/include` | **FACT** (5861 bytes; sha256 `5a0d4069…`) |
| Rev44 shadow for source `-I` empty (`HsTime.h` absent) | **FACT** (argv replay at Rev44 helper) |
| Rev44 shadow for `build/lib/include` materialized (`HsTimeConfig.h` present) | **FACT** (argv replay) |
| CTimespec C Compiler failed `HsTime.h` not found (module 15) | **FACT** (090000Z log) |

Bounded fix scope: extend materialization to exact `$out/stage2/src/<package>/lib/include`
suffix only. No build launched from this package.

Forensics preserved: `rev44-first-090000Z`, `rev43-first-070000Z`, `rev42-first-032000Z`.
