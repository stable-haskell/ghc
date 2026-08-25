<!-- SPDX-License-Identifier: Apache-2.0 -->
# 131500Z — host:hsc2hs GHC-82272 (`-isrc` under `hsc2hs-tmp`)

| Field | Value |
|-------|--------|
| Parent wire | 124800Z wire 13 |
| Parent commit | `7595e38` |
| Incomplete out | `w1z4x3mwmdygqn28qxfgwyyj1rxby0sd-ghc-jvm-native-oracle-9.14` |
| Package log | `…/stage2/logs/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs` |

## Failure (FACT)

Configure executable `hsc2hs` (stage2 only; stage1 used stock GHC 9.8.4):

```
<no location info>: error: [GHC-82272]
    module ‘CrossCodegen’ cannot be found locally
```

(all `other-modules` listed; not `app/Main.hs` / hpc-bin shape).

## Production argv shape (HISTORICAL — 131500Z claim; SUPERSEDED)

> **Errata (161600Z adversarial review):** The table below records the
> **original 131500Z offline hypothesis**. It is **not** production-verified.
> Keep for provenance. See superseding notes after the table.

| Field | Value |
|-------|--------|
| cwd class | `…/build/hsc2hs/hsc2hs-tmp` |
| branch class | `cabal_make` (`--make` `-no-hs-main` `$out` `-optP`) |
| hs-source-dirs | `src/` (`hsc2hs.cabal` exe stanza) |
| registered pkg root | `/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source` (`setup-config` strings) |
| include shape | `-isrc` + separate `-i` + `*-source` root + `-i` autogen |
| base rewrite | `-isrc` → `-i{hsc2hs-tmp}/src` (missing) |
| GHC repro fail | `@rsp` with `-i{tmp}/src` → GHC-82272 for module leftovers |
| GHC repro ok | attached `-i/nix/store/6qyyjmkl…-source/src` from `hsc2hs-tmp` |

Stage1 configure on the same incomplete out succeeded (no OptP wrapper).

### Superseding notes (161600Z FACT)

| Topic | Correction |
|-------|------------|
| Initial GHC cwd | Cabal `ghcInvocation` / `mbWorkDirLBI` → **package source root**, not `hsc2hs-tmp` |
| Cabal `-i` render | bare `-i` (reset) then attached `-isrc` / `-i<build>` / `-i<autogen>` — **not** separate `-i` + bare `*-source` root |
| Module-build flag | production uses **`-no-link`**; `-no-hs-main` was test-manufactured |
| Exact production argv | still **uncaptured** |
| Revision 37 | production-falsified on wire 14; on Cabal-rendered source-backed shape Rev36/37/38 emit the same relevant `-i` output (**semantic no-op**) |

## Mechanism (HISTORICAL — 131500Z; SUPERSEDED as production causal claim)

103500Z / 120900Z `absolutize_non_optp_path_args` joins `-isrc` against
process cwd. The 131500Z write-up assumed cwd class `hsc2hs-tmp` and a
separate `-i` + `*-source` root shape. That manufactured shape is **not**
Cabal’s `renderGhcOptions` source-path rendering. Failure FACT (GHC-82272)
stands; the cwd/`-i` mechanism claim does not.

## Remediation attempted (Revision 37) — production-falsified

`discover_hs_source_dir` over absolute `-i` `*-source` roots. Wired and
falsified on wire 14. **Do not** treat as the open fix path; see 161600Z
adversarial hold.
