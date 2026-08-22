<!-- SPDX-License-Identifier: Apache-2.0 -->
# Flake capture enablement removal (bounded MAP step 3)

**FACT:** `08baff5` fixed a stray `};` left when capture fragment was removed with
blind `sed`, breaking `nix` evaluation.

## Insert (wire only)

After the `native-ghc = pkgs.callPackage ... };` block, before
`ghc-hackage-offline-tarballs`, insert `proposed_flake_packages.fragment` lines
verbatim (the `native-ghc-capture` output only).

## Remove (post-capture)

Delete **only** the `native-ghc-capture = pkgs.callPackage ... };` block (7
lines). Do **not** delete the closing `};` of the `native-ghc` block.

**Rejected:** `sed` that removes `native-ghc-capture` and an adjacent `};` without
matching the `native-ghc` vs `native-ghc-capture` boundary.

## Verify

Result must byte-match `flake_after_enablement_removal.nix` and pass
`nix flake metadata .`.
