# STACKAGE-DASHBOARD — L0 71-package, 10-variant build & telemetry status (L1: 300 · L2: 1k · L3: 3.5k+ full)

Generated 2026-12-09 12:45 UTC; sources `docs/reports/stackage-matrix-runs.json` + `docs/reports/stackage-914-conformance.json`.

Canonical variants (from `scripts/compiler_variants.py`, `VARIANT_ORDER`; all in principle cross-compilers): stock (Stock); stock-stable-ghc (Stable GHC); ghc-ng-ncg (ghc-ng NCG); ghc-ng-llvm (ghc-ng LLVM); temurin-jar (Temurin .jar); temurin-ncg (Temurin NCG); temurin-llvm (Temurin LLVM); graal-jar (Graal .jar); ghc-ng-wasmgc (WasmGC); ghc-ng-clr (CLR .NET 10) (`stock` is the ground-truth oracle column).


Packages: 71; cells executed: 142/710 (568 pending, 0 blocked, 0 missing-sdist).

## Layer Ladder (L0 -> L1 -> L2 -> L3)

| layer | scope | packages | compile telemetry | differential cabal test parity |
| --- | --- | --- | --- | --- |
| L0 | L0 · Core Backbone | 71/71 | 142/710 cells | 142 MATCH / 0 DIVERGED |
| L1 | L1 · App Closure | 0/300 | 0/0 cells | 0 MATCH / 0 DIVERGED |
| L2 | L2 · Mid-Tier | 0/1000 | 0/0 cells | 0 MATCH / 0 DIVERGED |
| L3 | L3 · Full Stackage | 0/3500 | 0/0 cells | 0 MATCH / 0 DIVERGED |

## Variant rollup

| variant | built | suites | parity vs stock | median wall | median rss | artifact size |
| --- | --- | --- | --- | --- | --- | --- |
| stock | 71 | 71/71 | 71 same / 0 reg / 0 fix / 0 both-fail / 0 pending | 1.00x | 1.00x | 882.0 MiB (1.00x) |
| stock-stable-ghc | 71 | 71/71 | 71 same / 0 reg / 0 fix / 0 both-fail / 0 pending | 2.47x | 0.94x | 881.3 MiB (1.00x) |
| ghc-ng-ncg | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| ghc-ng-llvm | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| temurin-jar | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| temurin-ncg | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| temurin-llvm | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| graal-jar | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| ghc-ng-wasmgc | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |
| ghc-ng-clr | 0 | 0/0 | 0 same / 0 reg / 0 fix / 0 both-fail / 71 pending | n/a | n/a | 0 B (0.00x) |

## Per-package oracle verdicts (stock vs rest)

| package | version | wave | profile | layer | Stock | Stable GHC | ghc-ng NCG | ghc-ng LLVM | Temurin .jar | Temurin NCG | Temurin LLVM | Graal .jar | WasmGC | CLR .NET 10 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| array | 0.5.8.0 | 0 | c-ffi | L0 | PASS 10.2s/245MB SAME_PASS | PASS 14.2s/267MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| atomic-counter | 0.1.2.4 | 0 | pure | L0 | PASS 11.0s/278MB SAME_PASS | PASS 17.6s/251MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| base-compat | 0.14.1 | 0 | unknown | L0 | PASS 10.7s/219MB SAME_PASS | PASS 12.9s/259MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| base-orphans | 0.9.4 | 0 | pure | L0 | PASS 11.0s/280MB SAME_PASS | PASS 12.8s/246MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| call-stack | 0.4.0 | 0 | pure | L0 | PASS 11.1s/259MB SAME_PASS | PASS 12.6s/263MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| code-page | 0.2.1 | 0 | unknown | L0 | PASS 11.0s/278MB SAME_PASS | PASS 13.5s/276MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| colour | 2.3.7 | 0 | unknown | L0 | PASS 10.7s/230MB SAME_PASS | PASS 13.0s/296MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| deepseq | 1.5.1.0 | 0 | pure | L0 | PASS 11.1s/220MB SAME_PASS | PASS 13.2s/261MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| ghc-paths | 0.1.0.12 | 0 | unknown | L0 | PASS 8.9s/236MB SAME_PASS | PASS 22.3s/262MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| hostname | 1.0 | 0 | unknown | L0 | PASS 6.7s/293MB SAME_PASS | PASS 22.3s/250MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| syb | 0.7.4 | 0 | pure | L0 | PASS 9.3s/260MB SAME_PASS | PASS 22.8s/290MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| terminal-size | 0.3.4 | 0 | c-ffi | L0 | PASS 9.7s/230MB SAME_PASS | PASS 22.4s/229MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| transformers | 0.6.1.2 | 0 | pure | L0 | PASS 9.5s/264MB SAME_PASS | PASS 21.4s/247MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| unbounded-delays | 0.1.1.1 | 0 | pure | L0 | PASS 9.1s/286MB SAME_PASS | PASS 22.4s/232MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| xhtml | 3000.2.2.1 | 0 | pure | L0 | PASS 8.6s/278MB SAME_PASS | PASS 20.2s/298MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| HUnit | 1.6.2.0 | 1 | pure | L0 | PASS 8.6s/284MB SAME_PASS | PASS 18.5s/266MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| ansi-terminal-types | 1.1.3 | 1 | unknown | L0 | PASS 9.1s/259MB SAME_PASS | PASS 12.0s/254MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| bytestring | 0.12.2.0 | 1 | c-ffi | L0 | PASS 8.4s/286MB SAME_PASS | PASS 14.9s/260MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| containers | 0.8 | 1 | pure-th | L0 | PASS 7.7s/293MB SAME_PASS | PASS 13.5s/268MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| directory-ospath-streaming | 0.3 | 1 | posix-unix | L0 | PASS 8.2s/244MB SAME_PASS | PASS 14.3s/298MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| dlist | 1.0 | 1 | unknown | L0 | PASS 7.7s/297MB SAME_PASS | PASS 14.2s/268MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| mtl | 2.3.1 | 1 | pure | L0 | PASS 7.7s/243MB SAME_PASS | PASS 13.4s/294MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| pretty | 1.1.3.6 | 1 | pure | L0 | PASS 7.5s/288MB SAME_PASS | PASS 13.7s/296MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| splitmix | 0.1.3.2 | 1 | c-ffi | L0 | PASS 7.7s/251MB SAME_PASS | PASS 14.7s/278MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| stm | 2.5.3.1 | 1 | pure | L0 | PASS 5.6s/257MB SAME_PASS | PASS 12.9s/253MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| tagged | 0.8.10 | 1 | pure-th | L0 | PASS 5.9s/297MB SAME_PASS | PASS 15.3s/264MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| time | 1.15 | 1 | c-ffi | L0 | PASS 5.7s/296MB SAME_PASS | PASS 14.0s/261MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| transformers-compat | 0.7.2 | 1 | unknown | L0 | PASS 5.4s/219MB SAME_PASS | PASS 15.4s/252MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| Diff | 1.0.2 | 2 | pure | L0 | PASS 7.0s/255MB SAME_PASS | PASS 14.7s/251MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| ansi-terminal | 1.1.5 | 2 | pure | L0 | PASS 7.5s/303MB SAME_PASS | PASS 13.2s/255MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| base16-bytestring | 1.0.2.0 | 2 | pure | L0 | PASS 6.9s/252MB SAME_PASS | PASS 14.2s/244MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| base64-bytestring | 1.2.1.0 | 2 | pure | L0 | PASS 6.9s/271MB SAME_PASS | PASS 16.7s/232MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| binary | 0.8.9.3 | 2 | c-ffi | L0 | PASS 5.3s/306MB SAME_PASS | PASS 18.2s/212MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| exceptions | 0.10.11 | 2 | pure-th | L0 | PASS 4.9s/306MB SAME_PASS | PASS 16.7s/241MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| ghc-exactprint | 1.12.1.0 | 2 | unknown | L0 | PASS 4.8s/265MB SAME_PASS | PASS 17.6s/233MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| random | 1.3.1 | 2 | pure | L0 | PASS 4.9s/269MB SAME_PASS | PASS 17.5s/231MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| th-abstraction | 0.7.2.0 | 2 | pure-th | L0 | PASS 5.9s/306MB SAME_PASS | PASS 18.0s/240MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| utf8-string | 1.0.2 | 2 | unknown | L0 | PASS 5.7s/266MB SAME_PASS | PASS 20.3s/271MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| zlib | 0.7.1.1 | 2 | system-c-lib | L0 | PASS 5.6s/306MB SAME_PASS | PASS 20.2s/251MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| QuickCheck | 2.17.1.0 | 3 | pure-th | L0 | PASS 7.1s/305MB SAME_PASS | PASS 22.3s/239MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| edit-distance | 0.2.2.1 | 3 | posix-unix | L0 | PASS 5.8s/306MB SAME_PASS | PASS 20.2s/227MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| generic-deriving | 1.14.7 | 3 | pure-th | L0 | PASS 6.1s/255MB SAME_PASS | PASS 23.2s/208MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| os-string | 2.0.8 | 3 | pure-th | L0 | PASS 5.8s/256MB SAME_PASS | PASS 27.1s/233MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| text | 2.1.3 | 3 | c-ffi | L0 | PASS 5.5s/237MB SAME_PASS | PASS 26.9s/235MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| filepath | 1.5.4.0 | 4 | pure-th | L0 | PASS 4.9s/300MB SAME_PASS | PASS 31.7s/199MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| generic-random | 1.5.0.1 | 4 | pure | L0 | PASS 4.4s/256MB SAME_PASS | PASS 32.7s/255MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| parsec | 3.1.18.0 | 4 | pure | L0 | PASS 4.5s/234MB SAME_PASS | PASS 35.0s/269MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| prettyprinter | 1.7.2 | 4 | unknown | L0 | PASS 4.7s/226MB SAME_PASS | PASS 30.9s/254MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| quickcheck-classes-base | 0.6.2.0 | 4 | pure | L0 | PASS 5.3s/267MB SAME_PASS | PASS 20.7s/258MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| regex-base | 0.94.0.3 | 4 | pure | L0 | PASS 5.3s/231MB SAME_PASS | PASS 17.0s/245MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| xml | 1.3.14 | 4 | unknown | L0 | PASS 5.1s/293MB SAME_PASS | PASS 16.7s/235MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| directory | 1.3.10.0 | 5 | posix-unix | L0 | PASS 5.9s/299MB SAME_PASS | PASS 17.7s/250MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| hashable | 1.5.1.0 | 5 | unknown | L0 | PASS 5.5s/293MB SAME_PASS | PASS 17.9s/279MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| prettyprinter-ansi-terminal | 1.1.4 | 5 | unknown | L0 | PASS 5.5s/260MB SAME_PASS | PASS 13.5s/316MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| regex-posix | 0.96.0.2 | 5 | unknown | L0 | PASS 6.5s/296MB SAME_PASS | PASS 18.0s/301MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| regex-tdfa | 1.3.2.7 | 5 | c-ffi | L0 | PASS 5.7s/298MB SAME_PASS | PASS 12.4s/278MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| Glob | 0.10.2 | 6 | unknown | L0 | PASS 7.0s/293MB SAME_PASS | PASS 15.6s/270MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| file-embed | 0.0.16.0 | 6 | pure-th | L0 | PASS 8.0s/293MB SAME_PASS | PASS 13.7s/276MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| optparse-applicative | 0.19.0.0 | 6 | pure | L0 | PASS 6.4s/287MB SAME_PASS | PASS 17.1s/271MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| prettyprinter-compat-ansi-wl-pprint | 1.1.1 | 6 | unknown | L0 | PASS 6.8s/295MB SAME_PASS | PASS 14.9s/255MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| tar | 0.7.2.0 | 6 | pure | L0 | PASS 6.3s/297MB SAME_PASS | PASS 15.2s/254MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| temporary | 1.3 | 6 | posix-unix | L0 | PASS 7.2s/176MB SAME_PASS | PASS 15.7s/286MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| unordered-containers | 0.2.21 | 6 | unknown | L0 | PASS 6.7s/301MB SAME_PASS | PASS 14.4s/276MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| ansi-wl-pprint | 1.1.1 | 7 | unknown | L0 | PASS 6.7s/303MB SAME_PASS | PASS 18.3s/288MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| doctest-parallel | 0.4.1 | 7 | unknown | L0 | PASS 5.0s/266MB SAME_PASS | PASS 17.4s/234MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| tasty | 1.5.5 | 7 | posix-unix | L0 | PASS 5.1s/260MB SAME_PASS | PASS 17.9s/228MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| tasty-hunit | 0.10.2 | 8 | pure | L0 | PASS 6.3s/263MB SAME_PASS | PASS 15.9s/241MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| tasty-quickcheck | 0.11.1 | 8 | pure | L0 | PASS 5.9s/283MB SAME_PASS | PASS 17.0s/246MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| test-framework | 0.8.2.3 | 8 | pure | L0 | PASS 6.4s/281MB SAME_PASS | PASS 15.3s/275MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| test-framework-hunit | 0.3.0.3 | 9 | pure | L0 | PASS 6.6s/295MB SAME_PASS | PASS 17.5s/225MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |
| test-framework-quickcheck2 | 0.3.0.7 | 9 | pure | L0 | PASS 7.1s/245MB SAME_PASS | PASS 16.1s/270MB SAME_PASS | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING | PENDING |

PENDING = no sampled run recorded yet for that cell (never fabricated). Legacy campaign suites are marked LEGACY in the HTML dossiers and JSON snapshot, distinct from fresh matrix-probe runs.
