<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposal: P-HPC-INDEX (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
This file is a proposal. It does not change `nix/native-ghc.nix`.

## Verified cause

Stage1 `compiler` depends on the **hpc library** (`hpc >= 0.6 && < 0.8`),
not `hpc-bin`. `cabal.project.stage1` lists `directory-1.3.10.0` as a
package URL and does **not** list `hpc-0.7.0.2`. CI job 85750584380,
after `cabal update` (log index-state `2026-07-07T21:19:07Z`) and
project `index-state: 2025-10-26T19:17:08Z`, selected

```text
host directory-1.3.10.0 (lib) (requires build)
host hpc-0.7.0.2 (lib) (requires download & build)
```

and downloaded `hpc-0.7.0.2` from Hackage. `hpc-bin-0.69` appears only
in stage2.

The Nix recipe writes an **empty** `01-index.tar.gz`. Cabal then reports
no index-state at `2025-10-26T19:17:08Z` and an empty repo. The solver
sees only GHC 9.8.4 **installed** `hpc-0.7.0.0` (depends on
`directory-1.3.8.5`) and Cabal-7107s against source `directory-1.3.10.0`.

The empty offline index caused the conflict by hiding Hackage
`hpc-0.7.0.2`. `hpc-0.7.0.2` accepts `directory >= 1.1 && < 1.4`, so
`1.3.10.0` fits.

## Smallest offline input matching CI resolution

Already pinned:

- `hpc-0.7.0.2` sdist in `nix/hackage-tarballs.nix`
  (nix-base32 `17dnfs7wllcivxyl49gqn9xj1q94l43sbk57x8b690yjxh5ki0gh`,
  SHA-256 `f081380becd2836416eaa7cca507a124e1207bb2f825427ddf9151ca8f76b69d`,
  license BSD-3-Clause).
- `directory-1.3.10.0` sdist, already a stage1 URL, BSD-3-Clause.

Missing:

- A **non-empty**, hashed `01-index.tar.gz` that includes
  `hpc-0.7.0.2` metadata visible at `index-state: 2025-10-26T19:17:08Z`.
- That sdist in the cabal remote-repo cache layout so `--offline` can
  use it.

Preferred implementation (next write, after this proposal is accepted):

1. Replace the empty `01-index` with a **fixed-output** index snapshot
   that is a superset of packages published by that index-state
   **or** a minimal content-addressed `01-index` whose only extra
   metadata needed for this conflict is `hpc/0.7.0.2/hpc.cabal` with tar
   mtime `<= 2025-10-26T19:17:08Z`.
2. Install the already-hashed `hpc-0.7.0.2.tar.gz` into
   `_build/packages/hackage.haskell.org/` in the layout cabal expects
   for `--offline`.
3. Keep `make QUIET=1 DYNAMIC=0 USE_SYSTEM_CABAL=1`, flake
   `cabalInstall317`, flake-locked SRPs, `--offline`.
4. Do **not** patch the GHC Makefile, `cabal.project.stage1` in
   ghc-src, or `compiler/ghc.cabal.in`.
5. Do **not** add `--allow-newer`, hide installed `hpc`, or treat
   `hpc-bin` as the missing unit.

Alternative, also matching CI's **selected source** (larger semantic
drift from the stage1 file): have the Nix rewriter add the already
hashed `hpc-0.7.0.2` tarball as a `packages:` path, as stage2 already
lists that URL. Prefer the index/cache path because it is what CI
actually did for stage1.

## Residual (not this conflict)

CI stage1 also downloaded `happy-lib-2.1.7`, `happy-2.1.7`, and
`alex-3.5.4.0` from the index. Those are not Cabal-7107. A later
index-shaped failure is possible after hpc is visible. Do not silently
expand this proposal to those tools without a separate gate.

## Forbidden

- Native GHC compile in this slice.
- `oracle/expected/0001/`.
- Goal 0001 activation.
- Loosening bounds, `--allow-newer` extras, ad-hoc installed-package
  hiding, upstream patches.
