# Foundational package overlay (Goals 0016/0026)

`status.json` (schema version 2) catalogs the 103-package foundational set
for the Cabal/package-ecosystem qualification: the 29 pinned Hackage
bootstrap tarballs from `nix/cabal-bootstrap-hackage.nix` (exact `sha256`
SRI hashes copied from that file), 43 Stackage Wave 5/6/7/8/9/10/11/12 Hackage packages
pinned in `nix/stackage-914-snapshot.nix` (Wave 5: `Diff-1.0.2`,
`dlist-1.0`; Wave 6: `call-stack-0.4.0`, `unbounded-delays-0.1.1.1`,
`transformers-compat-0.7.2`, `HUnit-1.6.2.0`, `syb-0.7.4`,
`utf8-string-1.0.2`; Wave 7: `prettyprinter-1.7.2`, `tagged-0.8.10`,
`xhtml-3000.2.2.1`, `exceptions-0.10.11`, `happy-lib-2.1.7`,
`happy-2.1.7`; Wave 8: `colour-2.3.7`, `ansi-terminal-types-1.1.3`,
`ansi-terminal-1.1.5`, `base-orphans-0.9.4`, `base-compat-0.14.1`,
`if-0.1.0.0`; Wave 9: `xml-1.3.14`, `nanospec-0.2.2`, `Glob-0.10.2`,
`temporary-1.3`, `hspec-expectations-0.8.4`, `hostname-1.0`;
Wave 10: `terminal-size-0.3.4`, `code-page-0.2.1`,
`th-abstraction-0.7.2.0`, `ansi-wl-pprint-1.1.1`,
`prettyprinter-ansi-terminal-1.1.4`,
`prettyprinter-compat-ansi-wl-pprint-1.1.1`;
Wave 11: `edit-distance-0.2.2.1` (already in the overlay since the
original 60-package set, here re-qualified with full Wave 11 scanner
and driver evidence), `generic-deriving-1.14.7`,
`unordered-containers-0.2.21`, `QuickCheck-2.17.1.0`,
`generic-random-1.5.0.1`, `quickcheck-classes-base-0.6.2.0`;
Wave 12: `file-embed-0.0.16.0`, `optparse-applicative-0.19.0.0`,
`regex-tdfa-1.3.2.7`, `tasty-1.5.5`, `tasty-hunit-0.10.2`,
`tasty-quickcheck-0.11.1`;
exact `sha256` SRI hashes copied from that file),
and 31 GHC 9.14 boot packages — the 14 in-tree `libraries/*` units
(including `system-cxx-std-lib`) from the pinned GHC source tree, the 15
stage2 ecosystem libraries at the oracle global-DB versions, plus
`Cabal`/`Cabal-syntax` at the oracle global-DB versions.

## Counts

103 packages total. Per category: `pure` 52, `bytes-text` 8, `compression` 2,
`network-process-time` 16, `crypto-ffi` 5, `boot-core` 16, `build-tool` 4.
Per classification: `shim-required` 61, `unchanged-pure` 13,
`ffi-allowlisted` 6, `unsupported-private-rts` 10, `boot-precompiled` 13.
Per verification status (INV-TEST-002): `scanner-verified-source` 93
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
  `nix/stackage-914-snapshot.nix` for the Wave 5/6/7/8/9/10 additions
  (`Diff-1.0.2`, `dlist-1.0`, `call-stack-0.4.0`,
  `unbounded-delays-0.1.1.1`, `transformers-compat-0.7.2`,
  `HUnit-1.6.2.0`, `syb-0.7.4`, `utf8-string-1.0.2`,
  `prettyprinter-1.7.2`, `tagged-0.8.10`, `xhtml-3000.2.2.1`,
  `exceptions-0.10.11`, `happy-lib-2.1.7`, `happy-2.1.7`,
  `colour-2.3.7`, `ansi-terminal-types-1.1.3`, `ansi-terminal-1.1.5`,
  `base-orphans-0.9.4`, `base-compat-0.14.1`, `if-0.1.0.0`,
  `xml-1.3.14`, `nanospec-0.2.2`, `Glob-0.10.2`, `temporary-1.3`,
  `hspec-expectations-0.8.4`, `hostname-1.0`,
  `terminal-size-0.3.4`, `code-page-0.2.1`, `th-abstraction-0.7.2.0`,
  `ansi-wl-pprint-1.1.1`, `prettyprinter-ansi-terminal-1.1.4`,
  `prettyprinter-compat-ansi-wl-pprint-1.1.1`; copied
  verbatim, cross-checked by `test_snapshot_wave5_pins_match`, the
  Wave 6 triad's `test_wave6_sri_pins_match_nix_oracles`, the Wave 7
  triad's `test_wave7_sri_pins_match_nix_oracles`, the Wave 8
  triad's `test_wave8_sri_pins_match_nix_oracles`, the Wave 9
  triad's `test_wave9_sri_pins_match_nix_oracles`, the Wave 10
  triad's `test_wave10_sri_pins_match_nix_oracles`, the Wave 11
  triad's `test_wave11_sri_pins_match_nix_oracles`, and the Wave 12
  triad's `test_wave12_sri_pins_match_nix_oracles`).
- Licenses, `native_deps`, and C-source evidence: the pinned `.cabal`
  files from the Nix-store sdists where realized (18 of the 29
  bootstrap tarballs plus the Wave 5/6 sdists, all 6 Wave 7 sdists,
  and 4 of the 6 Wave 8 sdists unpacked from
  `/nix/store/*-<pkg>-<ver>.tar.gz`
  plus the Cabal tarballs); the in-tree `libraries/*/` sources, the
  unpacked `stage2/src/<pkg>-<ver>` and `stage1/src/<pkg>-<ver>`
  sources, and the oracle `package.conf.d` versions otherwise. Entries
  whose sdist was not realized offline say so in `notes` and carry
  `cabal-metadata-pinned`; their metadata follows Hackage and is
  re-verified at qualification time. All 6 Wave 7 sdists were
  unpacked from `/nix/store/*-<pkg>-<ver>.tar.gz`, SRI-checked with
  `sha256` against `nix/stackage-914-snapshot.nix`, and scanned before
  their library modules were compiled with store GHC 9.14.1
  (Wave 5/6 evidence is recorded per-entry in `status.json`).
  Of the 6 Wave 8 sdists, 4 came from
  `/nix/store/*-<pkg>-<ver>.tar.gz` and 2 (`base-compat-0.14.1`,
  `if-0.1.0.0`, absent from `/nix/store`) were fetched from Hackage;
  all 6 were SRI-checked with `nix hash file --sri` against
  `nix/stackage-914-snapshot.nix` and scanned before their library
  modules were compiled with store GHC 9.14.1
  (per-entry evidence in `status.json`).
  None of the 6 Wave 9 sdists was realized in `/nix/store`; all 6
  were fetched from Hackage, SRI-checked with `nix hash file --sri`
  against `nix/stackage-914-snapshot.nix`, and scanned before their
  library modules were compiled with store GHC 9.14.1
  (per-entry evidence in `status.json`).
  None of the 6 Wave 10 sdists was realized in `/nix/store` either;
  all 6 were fetched from Hackage, SRI-checked with
  `nix hash file --sri` against `nix/stackage-914-snapshot.nix`,
  and scanned before their library modules were compiled with store
  GHC 9.14.1 `--make -j2` (plus `hsc2hs` for the `terminal-size`
  `Posix.hsc`, and a `/tmp` scratch package db registering the
  SRI-matched `colour`/`ansi-terminal-types`/`ansi-terminal`/
  `prettyprinter` dep closure so the `ansi-wl-pprint` `PackageImports`
  re-export and Safe-Haskell trusted imports resolve Cabal-style)
  with a combined deterministic driver
  (`terminal-size=Window {height = 24, width = 80}`,
  `code-page=65001`, `th-abstraction=a`, `ansi-wl-pprint=wave10`,
  `prettyprinter-compat=compatok`,
  `prettyprinter-ansi-terminal="\ESC[0;91mwave10\ESC[0m"`);
  per-entry evidence in `status.json`).
  None of the 6 Wave 11 sdists was realized in `/nix/store` either
  (one of the six, `edit-distance-0.2.2.1`, was already an overlay
  member since the original 60-package set and is re-qualified here
  with full Wave 11 evidence); all 6 were fetched from Hackage,
  SRI-checked with `nix hash file --sri` against
  `nix/stackage-914-snapshot.nix`, and scanned before their library
  modules were compiled with store GHC 9.14.1 `--make -j2`
  (plus a `/tmp` scratch package db registering the SRI-matched
  `splitmix`/`random`/`hashable`/`th-abstraction`/`QuickCheck` dep
  closure) with a combined deterministic driver
  (`edit-distance=3`, `generic-deriving=GD`,
  `unordered-containers=Just 'a'`, `quickcheck=7`,
  `GENERIC_RANDOM_TOKEN`, `quickcheck-classes-base=Eq`);
  per-entry evidence in `status.json`). The `edit-distance` top
  module is `Safe`-marked while GHC 9.14.1 enables
  `GeneralizedNewtypeDeriving` by default, so its `EditCosts`/`Bits`
  deps infer `Unsafe` and plain `--make` stops at the Safe-import
  check; `-XNoGeneralizedNewtypeDeriving` compiles all 7 library
  modules with exit 0 (pre-existing upstream Safe-Haskell wart,
  recorded per-entry).
  None of the 6 Wave 12 sdists was realized in `/nix/store` either;
  all 6 were fetched from Hackage, SRI-checked with
  `nix hash file --sri` against `nix/stackage-914-snapshot.nix`,
  and scanned before their library modules were compiled with store
  GHC 9.14.1 `--make -j2` (plus a `/tmp` scratch package db registering
  the SRI-matched `colour`/`ansi-terminal-types`/`ansi-terminal`/
  `terminal-size`/`prettyprinter`/`prettyprinter-ansi-terminal`/
  `tagged`/`regex-base`/`splitmix`/`random`/`QuickCheck`/`call-stack`
  dep closure, with `-XSafe -XNoImplicitPrelude` for `regex-base`,
  `-Imisc` for both prettyprinters, `hsc2hs` for the `terminal-size`
  `Posix.hsc`, `cbits-apple/init.c` + `-DSPLITMIX_INIT_C=1` for
  `splitmix` on darwin, `-DUSE_WCWIDTH`, `MIN_VERSION_*` emulation with
  only the three scratch-built packages defined since GHC 9.14
  predefines the rest, `-optP-Wno-expansion-to-defined` for the
  pre-existing upstream `version-compatibility-macros.h` clang wart,
  and `Paths_*` stubs for the two `autogen-modules`) with a combined
  deterministic driver (`file-embed=5`, `optparse=wave12`,
  `regex=True`, `tasty=built`, `tasty=done`);
  per-entry evidence in `status.json`).
- Classifications are scanner-verified claims. The authoritative surface
  evidence comes from `scripts/package_surface_scanner.py`: 93 entries
  record the scanner verdict for their source tree in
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
