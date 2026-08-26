<!-- SPDX-License-Identifier: Apache-2.0 -->
# D9a — Cabal Paths_*.hs rewrite call-graph (pin 01d053ac)

Goal 0020 active. Read-only. Authorized by `033000Z` decision review. No build / fix / retry / wire20 / commit. **D9b not executed.**

## Sole content writer (FACT)

```text
generatePathsModule pkg lbi clbi
  → builtinAutogenFiles (AutogenModule Paths_<pkg>.hs)
  → writeBuiltinAutogenFiles
  → writeAutogenFiles
  → rewriteFileLBS path contents
       → writeFileAtomic only if missing or content differs
```

Destination: `autogenComponentModulesDir` = `componentBuildDir </> "autogen"` + `Paths_<pkg>.hs`.

No other Cabal `Distribution.Simple` site writes `Paths_*.hs` bytes. `Install` does not. GHC build modules do not. `Link.hs` `…/paths/<unit>` is unrelated multi-repl metadata.

## Call order vs GHC iface (FACT)

Per component in `build_setupHooks`:

1. **preBuildComponent** → rewrite Paths (and macros, …)
2. **buildComponent** → GHC `--make` → iface (`mi_sr_src_hash` sealed)
3. **postBuildHook** (no builtin Paths rewrite)

| Situation | Paths rewrite after iface? |
|-----------|----------------------------|
| Same build iteration, same CLBI | **UNREACHABLE** |
| Later `preBuildComponent` (rebuild / haddock / repl) same CLBI | **REACHABLE**, but `rewriteFileLBS` **no-ops** if content unchanged |
| Byte-changing later rewrite | Only if `generatePathsModule` output differs (LBI install dirs) |

## Can this explain check `.hi` src ≠ preserved `.hs`?

**NOT SUPPORTED** by pin graph + persisted evidence.

- D4: check LBI embeds baseline `rrrvffhf…`
- D8: check Paths_*.hs / Paths_*.hi embed `rrrvffhf…`; hash is `ml_hs_file` before preprocess
- D7: check src MD5s absent

A post-iface Cabal rewrite from “other bytes” → preserved baseline-content Paths would need a different `generatePathsModule` output after iface; persisted LBI/Paths do not show that.

## Artifacts

`d9a-summary.json`, `citations.json`, `excerpts/*.txt`
