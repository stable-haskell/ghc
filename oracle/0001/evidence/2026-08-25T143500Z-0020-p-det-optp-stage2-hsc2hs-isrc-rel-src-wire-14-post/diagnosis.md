<!-- SPDX-License-Identifier: Apache-2.0 -->
# 143500Z — wire 14 post-run; Revision 37 production-falsified

| Field | Value |
|-------|--------|
| Parent wire | 131800Z wire 14 (valid supervision) |
| Parent commit | `27a2e9c` (Revision 37) |
| Helper | `30100f5e…` |
| Incomplete out | `yjjfbykkhp9kki9b97q5p044s8b1v2wp-ghc-jvm-native-oracle-9.14` |
| Wall | ~2349s |
| Exit | 1 |

## Supervision (FACT) — valid

Foreground launch; heartbeats through 2340s; `done exit=1` footer;
`launch-verification.json` audited `ok`.

## Outcome (FACT)

| Gate | Wire 13 | Wire 14 |
|------|---------|---------|
| libffi-clib | Completed | Completed |
| hpc-bin | Completed | Completed |
| hsc2hs | GHC-82272 | **Same GHC-82272** |

Revision 37 is **production-falsified**.

## Production wrapper argv (recovered)

| Field | Value |
|-------|--------|
| cwd / exec_cwd | `…/build/hsc2hs/hsc2hs-tmp` |
| branch / order | `cabal_make` / 2 |
| rsp | 1 (`@rsp` after transform) |
| registered pkg root | `/nix/store/6qyyjmkl…-source` (`cache/config`, `setup-config`) |
| **input `-i` shape** | `-isrc` + separate `-i` + **relative** `…/6qyyjmkl…-source/src` + separate `-i` autogen |
| **not in input** | separate `-i` + bare `*-source` root (131500Z synthetic) |
| `argv_import_paths` | `src`, relative `…-source/src`, autogen abs |
| `discover_hs_source_dir` (Rev 37) | **null** — only scanned absolute `-i` paths |
| realpath(`cwd` + relative src) | `/nix/store/6qyyjmkl…-source/src` (exists) |
| Rev 37 rewritten `-isrc` | attached `-i{hsc2hs-tmp}/src` (missing) |
| GHC error | GHC-82272 module leftovers |

Recovery sources: wire-14 incomplete out paths, `cache/config` / `setup-config`
strings, wrapper replay (`fake-ghc` capture), `relpath` from production
`hsc2hs-tmp`, error-class matrix (82272 vs compile-target).

## Why Revision 37 had no production effect

`discover_hs_source_dir` only considered **absolute** `import_paths` and
attached `-i` argv tokens. Cabal passes the registered source tree as a
**relative** separate `-i` path from `hsc2hs-tmp` cwd. `discover` never ran;
`-isrc` still absolutized to missing `hsc2hs-tmp/src`.

## Remediation (Revision 38)

Resolve relative `-i` import paths from cwd in `discover_hs_source_dir`
(`src`/`app` basename or `*-source` root + subdir).
