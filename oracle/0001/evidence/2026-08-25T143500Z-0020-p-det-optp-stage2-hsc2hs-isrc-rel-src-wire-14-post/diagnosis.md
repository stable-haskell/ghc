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

## Production wrapper argv (HISTORICAL — 143500Z recovery; SUPERSEDED)

> **Errata (161600Z adversarial review):** The table below is the **wire-14
> post-run reconstruction** used to design Revision 38. It mixed CAPTURED path
> facts with REPLAY/synthetic argv. **Exact production expanded argv remains
> uncaptured.** Keep for provenance.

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

Recovery sources (as recorded then): wire-14 incomplete out paths,
`cache/config` / `setup-config` strings, wrapper replay (`fake-ghc` capture),
`relpath` from production `hsc2hs-tmp`, error-class matrix.

### Superseding notes (161600Z FACT)

| Topic | Correction |
|-------|------------|
| Initial GHC cwd | Cabal sets cwd to **local package source root** (`mbWorkDirLBI` / `ghcInvocation`), not `hsc2hs-tmp` |
| Cabal `-i` render | bare `-i` reset + attached `-isrc`/`-i<build>`/`-i<autogen>` — not the separate relative `*-source/src` token sequence assumed here |
| Tests | Rev37/38 tests manufactured separate `-i` values and `-no-hs-main`; production module build uses `-no-link` |
| Rev37/38 on Cabal shape | identical relevant output to Rev36 → **semantic no-ops** on that shape |
| Why Rev37 looked like a miss | Prior narrative (“relative import path not discovered”) is **invalid as production causal claim**; hold until exact production trace |

## Why Revision 37 had no production effect (HISTORICAL narrative; SUPERSEDED)

Original claim: `discover_hs_source_dir` ignored relative `-i` paths from
`hsc2hs-tmp`. That explained the manufactured test gap, not Cabal’s verified
source-backed render. Wire 14 still **FACT**-falsified Revision 37
(same GHC-82272).

## Remediation attempted (Revision 38) — production-falsified

Relative-import discover in `discover_hs_source_dir`. Wired and falsified on
wire 15. **No further source-discovery fix** until 161600Z hold clears.
