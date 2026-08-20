<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposal: P-STAGE1-INDEX-UNITS (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
This file is a proposal. It does **not** change `nix/`, `flake.nix`, or
the Makefile. The existing stage1 `hpc-0.7.0.2` packages: injection stays.

## Verified inputs (CI job 85750584380)

Stage1 (`cabal.project.stage1`, Hackage index enabled) downloaded exactly
four index units:

| Package | Version | Role |
|---|---|---|
| hpc | 0.7.0.2 | host lib (compiler `hpc >= 0.6 && < 0.8`) |
| happy-lib | 2.1.7 | build lib for happy |
| happy | 2.1.7 | `build-tool-depends: happy:happy >= 1.20.0` |
| alex | 3.5.4.0 | `build-tool-depends: alex:alex >= 3.2.6` |

All other stage1 Hackage units are already project URLs (directory,
filepath, unix, …). Those are already hashed in `nix/hackage-tarballs.nix`.

Stage2 (`cabal.project.stage2.common`, `active-repositories: :none`) does
**not** use the index. It lists explicit URLs including **alex-3.5.2.0**,
**happy-2.1.5**, **happy-lib-2.1.5**, and **hpc-0.7.0.2**. The rewriter
already maps those URLs to hashed tarballs. Empty `01-index` is fine for
stage2.

## Alex / happy are not one version

| Version | Role |
|---|---|
| alex **3.5.4.2** | nixpkgs executable for cabal-install-317 Lexer.x (P-ALEX-TOOL). Not a GHC stage package. |
| alex **3.5.4.0** | CI **stage1** index pick. |
| alex **3.5.2.0** | CI **stage2** project URL. |
| happy **2.1.7** + happy-lib **2.1.7** | CI **stage1** index pick. |
| happy **2.1.5** + happy-lib **2.1.5** | CI **stage2** project URL. |

Do not collapse these. Do not put 3.5.4.2 into stage1. Do not replace
stage1's 2.1.7/3.5.4.0 with stage2's 2.1.5/3.5.2.0.

## Can packages: injection replace the empty index?

- **Stage2: yes (fact).** Closed URL world + `active-repositories: :none`.
- **Stage1: yes if the remaining three index units are injected
  (inference).** hpc is already injected. The 15:04 failure is unknown
  `build:ghc:happy:exe.happy` with an empty index.
- **A hashed 01-index is not required for this closed set (inference).**
  It is larger, still needs every selected sdist hashed, and a synthetic
  index has the F20-HPC-1b mtime footgun.

## Next write (after this proposal is reviewed)

1. Documented FOD prefetch of `happy-2.1.7`, `happy-lib-2.1.7`, and
   `alex-3.5.4.0`. Require the hashes in `matrix.json`. If a prefetch
   hash differs from the host-cache hashes, stop.
2. Add those tarballs to `nix/hackage-tarballs.nix`.
3. Extend `patch-cabal-projects.py` to inject those three paths into
   rewritten `cabal.project.stage1` `packages:` next to existing
   `hpc-0.7.0.2`. Fail closed if a sdist is missing.
4. Keep the empty `01-index` stamp. Keep `--offline`. Keep stage2 URL
   pins at 2.1.5 / 3.5.2.0.
5. Invert tests in the same commit. Then **one** supervised offline
   `native-ghc` build.

## Forbidden

- `--allow-newer`, hide-installed, git, `cabal update`, GHC Makefile
  patch, synthetic `01-index`.
- Fetch or Nix/Makefile edits **in this research slice**.
- Mixing stage2 happy/alex versions into stage1.
- Treating nixpkgs alex 3.5.4.2 as the GHC stage1 lexer.
- `oracle/expected/0001/`, Goal 0001 activation, a compiler build.

## Falsifier

Same recipe with hashed `happy-2.1.7`, `happy-lib-2.1.7`, and
`alex-3.5.4.0` injected into stage1 `packages:` (hpc injection kept,
empty `01-index` kept) still emits Cabal-7107 on an unknown package, or
requires loosening.
