<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage1 index-unit FOD prefetch: happy-lib-2.1.7 SHA-256 mismatch

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Native GHC was **not** started.

Selected bind remains P-STAGE1-INDEX-UNITS: inject hashed
`hpc-0.7.0.2`, `happy-lib-2.1.7`, `happy-2.1.7`, and `alex-3.5.4.0`
into rewritten `cabal.project.stage1` `packages:`. Empty `01-index`
remains a Makefile stamp.

## Command

At HEAD `0d696d9340651690864aabd7f07cac8c1a7a4657`, after the recipe
commit, documented FOD prefetch (not `--offline`):

```text
nix build .#ghc-hackage-offline-tarballs -L --max-jobs 1
```

| Item | Value |
|---|---|
| Started | `2026-08-20T16:12:03Z` |
| Ended | `2026-08-20T16:12:08Z` |
| Exit | 0 (prefetch) |
| Network | enabled for fixed-output prefetch only |
| Tarball dir | `/nix/store/bfdrsqv8hr1h8z4anjri58jsl0bmh1l6-ghc-hackage-offline-tarballs` |
| Tarball dir drv | `/nix/store/6gaamd83dqh28l4l10cwv2p7y5j68fsq-ghc-hackage-offline-tarballs.drv` |
| Log SHA-256 | `48d47709b7bd00fd6bfa858aa8b8186ffa4f0faa3ae9fa45ae228b47466d1ca9` (909 bytes) |

## Facts

1. Nix reported **no** `hash mismatch` in the prefetch log. The three
   new FODs were substituted from `https://cache.nixos.org`.
2. Realized **NAR / nix-base32** hashes match `matrix.json` for all
   four stage1 index units, including `happy-lib-2.1.7`.
3. Realized **cabal metadata** SHA-256 values match the extracted
   evidence cabals for all four units.
4. Realized **raw SHA-256** matches the matrix for `hpc-0.7.0.2`,
   `happy-2.1.7`, and `alex-3.5.4.0`.
5. Realized raw SHA-256 of `happy-lib-2.1.7.tar.gz` (94227 bytes) is
   `f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84c2692fc943380900f269`.
   Matrix / `sources/manifest.json` record
   `f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84b2692fc943380900f269`.
   Difference: hex index 44, realized `c`, matrix `b`.
6. Independently confirmed with `hashlib.sha256` and `shasum -a 256`.
   `nix hash file` of the same bytes yields matrix nix-base32
   `0sgj004khhy95xlw514s7pl8vk02fmssh3sn7kxgmdgjlg2b49gn` and SRI
   `sha256-9iWyxKPytfr6PFYPqHV1AsyN6D2ahMJpL8lDOAkA8mk=`.
7. No leftover `nix build .#native-ghc`. `artifacts/native-ghc/manifest.json`
   is absent.

## Inferences (not a second measurement)

The one-hex-digit raw SHA-256 disagreement with a matching NAR hash of
the same file is consistent with a transcription error in
`matrix.json` `tarball_sha256` for `happy-lib-2.1.7`. It is **not** a
Nix fixed-output failure. Substitution from `cache.nixos.org` does not
split raw SHA-256 from NAR: both hashes are of the realized file.

## Stop

Preserve this evidence and stop for review. Do not start the offline
native GHC compile. Do not rewrite `matrix.json` or
`sources/manifest.json` in this commit. Do not capture
`oracle/expected/0001/`. Do not complete Goal 0020 or unblock Goal 0001.
