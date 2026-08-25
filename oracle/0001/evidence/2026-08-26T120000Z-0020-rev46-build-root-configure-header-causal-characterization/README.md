<!-- SPDX-License-Identifier: Apache-2.0 -->
# 120000Z — Rev46 package build/ root configure-header causal characterization (FACT)

Closes 110000Z INFERENCE to **FACT** using preserved Rev45 incomplete out forensics and
Rev45 argv replay for `directory-1.3.10.0` host topology.

| Claim | Status |
|-------|--------|
| `HsDirectoryConfig.h` under real `$out/.../directory-1.3.10.0/build/` | **FACT** (2427 bytes; sha256 `8637973883…`) |
| No `build/include` subtree under host directory dist | **FACT** |
| `_is_build_include_suffix` false for `.../build` suffix | **FACT** (Rev43 class requires `build/include`) |
| Rev45 shadow for `-I .../build` lacks `HsDirectoryConfig.h` | **FACT** (argv replay; autogen only) |
| `time-1.15` host CTimespec (module 15) compiled | **FACT** (110000Z log) |
| Rev43 `build/include` materialization scope | **FACT** (distinct suffix; does not cover `.../build` root) |

Bounded fix scope (design only): materialize configure-generated headers at exact
`$out/.../<package-dist>/build/` root when used as `$out`-rooted `-I` include_dir,
without broadening to arbitrary build trees. No build launched from this package.

Forensics preserved: `rev45-first-110000Z`, `rev44-first-090000Z`, `rev43-first-070000Z`, `rev42-first-032000Z`.
