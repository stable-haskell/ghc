# Foundational package overlay (Goals 0016/0026)

`status.json` (schema version 2) catalogs the 68-package foundational set
for the Cabal/package-ecosystem qualification: the 29 pinned Hackage
bootstrap tarballs from `nix/cabal-bootstrap-hackage.nix` (exact `sha256`
SRI hashes copied from that file), 8 Stackage Wave 5/6 Hackage packages
pinned in `nix/stackage-914-snapshot.nix` (Wave 5: `Diff-1.0.2`,
`dlist-1.0`; Wave 6: `call-stack-0.4.0`, `unbounded-delays-0.1.1.1`,
`transformers-compat-0.7.2`, `HUnit-1.6.2.0`, `syb-0.7.4`,
`utf8-string-1.0.2`; exact `sha256` SRI hashes copied from that file),
and 31 GHC 9.14 boot packages — the 14 in-tree `libraries/*` units
(including `system-cxx-std-lib`) from the pinned GHC source tree, the 15
stage2 ecosystem libraries at the oracle global-DB versions, plus
`Cabal`/`Cabal-syntax` at the oracle global-DB versions.

## Counts

68 packages total. Per category: `pure` 23, `bytes-text` 8, `compression` 2,
`network-process-time` 12, `crypto-ffi` 5, `boot-core` 16, `build-tool` 2.
Per classification: `shim-required` 33, `unchanged-pure` 7,
`ffi-allowlisted` 6, `unsupported-private-rts` 9, `boot-precompiled` 13.
Per verification status (INV-TEST-002): `scanner-verified-source` 58
(packages whose actual source tree was scanned — `/nix/store` trees or
hash-verified Hackage sdists unpacked offline and SRI-checked against
their nix pin before scanning), `cabal-metadata-pinned` 10 (Hackage
packages whose sdist is only hash-pinned in
`nix/cabal-bootstrap-hackage.nix`).

## Fields

Each entry carries `name`, `version`, `category` (`pure`, `bytes-text`,
`compression`, `network-process-time`, `crypto-ffi`, `boot-core`,
`build-tool`), `classification` (`unchanged-pure`, `boot-precompiled`,
`ffi-allowlisted`, `shim-required`, `unsupported-private-rts`), `license`
(SPDX), `origin` (`ghc-9.14-boot` or `hackage-pinned`), `sha256` (exact SRI
for every `hackage-pinned` package taken from
`nix/cabal-bootstrap-hackage.nix`; `null` for packages that ship inside the
pinned GHC tree or global package DB), `native_deps` (declared system
libraries from the pinned `.cabal`, empty when there are none),
`verification_status` (`scanner-verified-source` or
`cabal-metadata-pinned`), `patches`, `notes`, and `owner`.

## Provenance

- Hackage hashes: `nix/cabal-bootstrap-hackage.nix` (copied verbatim;
  `package-overlay-check` fails on any mismatch), plus
  `nix/stackage-914-snapshot.nix` for the Wave 5/6 additions
  (`Diff-1.0.2`, `dlist-1.0`, `call-stack-0.4.0`,
  `unbounded-delays-0.1.1.1`, `transformers-compat-0.7.2`,
  `HUnit-1.6.2.0`, `syb-0.7.4`, `utf8-string-1.0.2`; copied verbatim,
  cross-checked by `test_snapshot_wave5_pins_match` and the Wave 6
  triad's `test_wave6_sri_pins_match_nix_oracles`).
- Licenses, `native_deps`, and C-source evidence: the pinned `.cabal`
  files from the Nix-store sdists where realized (18 of the 29
  bootstrap tarballs plus all 8 Wave 5/6 sdists unpacked from
  `/nix/store/*-<pkg>-<ver>.tar.gz`
  plus the Cabal tarballs); the in-tree `libraries/*/` sources, the
  unpacked `stage2/src/<pkg>-<ver>` and `stage1/src/<pkg>-<ver>`
  sources, and the oracle `package.conf.d` versions otherwise. Entries
  whose sdist was not realized offline say so in `notes` and carry
  `cabal-metadata-pinned`; their metadata follows Hackage and is
  re-verified at qualification time.
- Classifications are scanner-verified claims. The authoritative surface
  evidence comes from `scripts/package_surface_scanner.py`: 55 entries
  record the scanner verdict for their `/nix/store` source tree in
  `notes` (whole-tree plus library-attributed verdicts where test-only
  or build-artifact findings differ — e.g. `transformers-compat` records
  test-only `template_haskell` separately from its `[cpp]`-only library).
  `ghc-heap` and `ghci` are
  `unsupported-private-rts` (private RTS headers / Cmm, INV-FFI-003).
  In-tree boot units that ship precompiled keep `boot-precompiled` with
  the scanner verdict and the boot-archive bridge reason recorded in
  `notes`. Run the scanner over a package source tree before porting,
  and move the entry to `unsupported-private-rts` (or add the minimized
  patch under `patches/`) when it reports private surfaces.

## Regenerating

Bump `schema_version`, re-copy hashes from
`nix/cabal-bootstrap-hackage.nix`, re-run the scanner evidence step, and
keep every entry's `owner` as `Moritz Angermann <moritz@zw3rk.com>` with no
tool attribution.
