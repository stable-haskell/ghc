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

## Production argv shape (VERIFIED offline)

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

## Mechanism (VERIFIED)

103500Z / 120900Z `absolutize_non_optp_path_args` joins `-isrc` against
process cwd (`hsc2hs-tmp`). Unlike hpc-bin, there is no `app/Main.hs` token;
Cabal passes module-name leftovers only. Package sources live under the
registered `*-source` tree, not under `hsc2hs-tmp/src/`.

## Remediation (Revision 37)

`discover_hs_source_dir`: when `src/`/`app/` shorthand target is missing under
cwd, join under absolute `-i` package roots ending in `-source` (or absolute
`…/src`). Emit attached `-i{abs}` for separate `-i` + absolute `…/src|app`.
