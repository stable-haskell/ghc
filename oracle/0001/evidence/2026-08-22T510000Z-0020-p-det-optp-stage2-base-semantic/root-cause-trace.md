<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE — root-cause trace (500000Z capture)

Read-only trace from incomplete out `fn83yaj…`, live helper `40d54cf3`, and
helper/GHC source semantics.

## FACT (preserved capture)

From `500000Z/.../captured/base-optp-argv-capture.txt` and
`fn83yaj/.../base-4.22.0.0.log`:

```
OptPArgvCapture v1 modes=--make leftover=241 rsp=1 n=40 err=missing-source
```

Redacted token head includes: `--make -fbuilding-cabal-package … -optP-include
-optP<macros> … -XHaskell2010 -XNoImplicitPrelude <mod> …`

Distinct from hp2ps/unlit (`leftover=18/1`, `err=no-primary-source`,
`-no-hs-main` present, no `-XNoImplicitPrelude` in capture class).

| Package (fn83yaj) | OptP |
|-------------------|------|
| hp2ps-0.1 | Completed (MAKE wire holds) |
| unlit-0.1 | Completed (MAKE wire holds) |
| base-4.22.0.0 | `OptPOutStableError` + capture above |

Macros path under incomplete out:
`stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/build/autogen/cabal_macros.h`

## FACT (probe classification on live helper)

| Predicate | base argv | hp2ps/unlit argv |
|-----------|-----------|------------------|
| `is_configure_optp_only_probe` | false (has `--make`) | false |
| `is_cabal_make_optp_probe` | false (no `-no-hs-main`) | true |
| `is_cabal_library_make_optp_probe` | **absent on live** | false (has `-no-hs-main`) |

## FACT (missing-source chain in helper)

Live `transform()` with `$out` `-optP` macros and base capture class:

1. Not query passthrough; not configure optP-only.
2. `is_cabal_make_optp_probe` → **false** (`-no-hs-main` absent).
3. `identify_source_dirs(expanded, cwd, out)`:
   - `consume_dyn_flags` leaves **module name tokens** in leftovers (rsp-expanded).
   - `partition_args` keeps tokens matching `looks_like_an_input` (module names
     match `looks_like_module_name`).
   - `guess_target_file(mod, import_paths, cwd)` → `resolve_via_finder`.
   - Finder searches `import_paths` × `FINDER_SOURCE_EXTS` for `Mod/Path.hs` etc.
   - **Zero hits** → `OptPOutStableError("missing source")` → `err=missing-source`.

Relevant helper sites: `looks_like_module_name`, `resolve_via_finder`,
`identify_source_dirs`, `ERROR_CODES["missing source"]`.

## FACT (GHC/Cabal semantics — not missing-source on exe class)

hp2ps/unlit capture class includes `-no-hs-main`. Leftovers are dash-only flags
after rsp expansion (`leftover=18/1`) → `had_named=False` →
`no-primary-source`. That path is handled by wired `is_cabal_make_optp_probe`.

Base library `--make` passes **home-module names** (batch compile). GHC resolves
them via package databases and import paths at runtime; the helper's Finder
simulation is not required to locate every module for **`-optP-include` macro
shadow** placement (same cwd-only rationale as configure/MAKE exe probes).

## INFERENCE (narrowest fix)

Add **`is_cabal_library_make_optp_probe`**: `--make` +
`-fbuilding-cabal-package` + `-XNoImplicitPrelude` + verified `$out` `-optP`,
explicitly **excluding** `-no-hs-main`. Cwd-only shadow branch (mirror
configure/MAKE exe). Does **not** edit `is_cabal_make_optp_probe`.

Capture-derived discriminators:

| Token | base (500000Z) | hp2ps/unlit (440000Z) |
|-------|----------------|------------------------|
| `-no-hs-main` | absent | present |
| `-XNoImplicitPrelude` | present | absent |
| capture `err` | `missing-source` | `no-primary-source` |

## Rejected basis

- Relax `is_cabal_make_optp_probe` (drop `-no-hs-main` requirement)
- Treat `leftover=241` alone as sufficient (not byte-verified in redacted capture)
- Unconditional `--make` passthrough or QUERY broaden
