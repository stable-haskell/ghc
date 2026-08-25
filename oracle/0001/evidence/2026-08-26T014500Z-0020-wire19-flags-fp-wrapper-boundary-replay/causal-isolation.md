<!-- SPDX-License-Identifier: Apache-2.0 -->
# Causal isolation (014500Z)

## Question

Does the Rev41 stage2 wrapper rewrite turn identical Cabal LBI argv into the
wire-19 Dummy flags-fp pair?

## Verdict

**Wrapper rewrite: no. `$out`-absolute includes: yes.**

## Facts

1. Helper SHA-256 `84af39af…` matches wire-18/19 Rev41.
2. Transform branch for `--make Dummy` + ghc-prim LBI: `h2010_library_make`.
3. Evidence-faithful final argv identical across sandboxes (`--out`=`1jsdhs6s…`).
4. One-var **`-outputdir` family + `-I$out/…`** remapped `1jsdhs6s→vpfkzw57`
   reproduces `d5aff65c… → ad5e2fcd…`.
5. Either family alone does **not** reproduce `ad5e2fcd…`.

## Named member

`IfaceDynFlags` / `fingerprintDynFlags` **includes** (includePaths), values
containing the realization `$out` hash from Cabal `-I` and `setStubDir(outputdir)`.
