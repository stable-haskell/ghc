# Demo Highlights Acceptance Suite (WO72)

INV-TEST-002: every verdict below compares live oracle output against
live JVM output (byte-identical stdout plus equal exit codes). No golden
files. Every driver is an upstream-library-backed CLI driver; full
upstream executables remain future work and are never claimed here.

## Provenance

- Generated: 2026-11-24 02:37:15.079045 UTC
- Tool: ghc-demo-highlights/wo72
- Oracle: The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)
- Temurin 25: openjdk version "25.0.3" 2026-04-21 LTS
- GraalVM 25: openjdk version "25.0.2" 2026-01-20
- Slices: 10, matched: 10

## Byte-identical CLI acceptance

| slice | app | unit | bytes | docs emitted/linked | verdict |
| --- | --- | --- | --- | --- | --- |
| pretty-doc | pandoc | pretty-1.1.3.6 | 63 | 4/382 | MATCH byte-identical |
| parsec-arith | pandoc | parsec-3.1.18.0 | 9 | 7/385 | MATCH byte-identical |
| xhtml-page | pandoc | xhtml-3000.2.2.1 | 487 | 14/392 | MATCH byte-identical |
| haddock-doc | pandoc | haddock-library-1.11.0 | 31 | 4/382 | MATCH byte-identical |
| tar-roundtrip | ghcup | tar-0.7.2.0 | 43 | 24/400 | MATCH byte-identical |
| cabal-version | cabal-install | Cabal-syntax-3.17.0.0 | 60 | 35/413 | MATCH byte-identical |
| happy-nameset | happy | happy-lib-2.1.7 | 24 | 4/382 | MATCH byte-identical |
| hscolour-html | hscolour | hscolour-1.25 | 1770 | 8/386 | MATCH byte-identical |
| alex-charset | alex | alex-3.5.4.0 | 600 | 7/385 | MATCH byte-identical |
| shellcheck-ast | ShellCheck | ShellCheck-0.11.0 | 469 | 50/428 | MATCH byte-identical |

## Warm/cold timing (run-only, milliseconds)

Cold is the first process execution; warm is the immediate repeat in
the same campaign. JVM totals in the JSON add the shared emit+link
stages to the run below.

| slice | native cold | native warm | temurin cold | temurin warm | graalvm cold | graalvm warm |
| --- | --- | --- | --- | --- | --- | --- |
| pretty-doc | 107 | 50 | 4942 | 4475 | 5528 | 4999 |
| parsec-arith | 76 | 35 | 9108 | 8079 | 7073 | 6816 |
| xhtml-page | 83 | 29 | 9419 | 8827 | 8251 | 7234 |
| haddock-doc | 131 | 113 | 5056 | 4657 | 6173 | 5119 |
| tar-roundtrip | 68 | 28 | 4430 | 4251 | 4556 | 4317 |
| cabal-version | 96 | 27 | 6133 | 8131 | 6213 | 4962 |
| happy-nameset | 78 | 24 | 3546 | 5314 | 4263 | 3561 |
| hscolour-html | 64 | 24 | 6067 | 4940 | 5444 | 6677 |
| alex-charset | 66 | 32 | 4369 | 4775 | 4243 | 4022 |
| shellcheck-ast | 79 | 31 | 5104 | 7247 | 7351 | 5933 |

## Stage totals (milliseconds, shared emit+link counted per runtime)

| slice | native compile+run | temurin emit+link+run | graalvm emit+link+run |
| --- | --- | --- | --- |
| pretty-doc | 1493 | 304821 | 305407 |
| parsec-arith | 1135 | 77566 | 75531 |
| xhtml-page | 1064 | 84318 | 83150 |
| haddock-doc | 1801 | 87749 | 88866 |
| tar-roundtrip | 2793 | 80209 | 80335 |
| cabal-version | 4589 | 133290 | 133370 |
| happy-nameset | 1021 | 57440 | 58157 |
| hscolour-html | 1034 | 80199 | 79576 |
| alex-charset | 1566 | 46978 | 46852 |
| shellcheck-ast | 4848 | 223043 | 225290 |

## Per-application substrates

### hscolour (hscolour-1.25)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `hscolour-1.25.tar.gz` sha256:54ce30da55599e872fd38d927aa518369e2971b284acc67ed0caac6ae14cc77c
- Dependencies: containers-0.8
- Entry modules (6): Language.Haskell.HsColour, Language.Haskell.HsColour.Classify, Language.Haskell.HsColour.HTML, Language.Haskell.HsColour.ANSI, Language.Haskell.HsColour.LaTeX, Language.Haskell.HsColour.CSS
- Acceptance slices: hscolour-html
- Note: Library exposes base < 10 + containers only; exe adds CPP -DMAJOR/-DMINOR.

### alex (alex-3.5.4.0)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `alex-3.5.4.0.tar.gz` sha256:a9ea70f2c4900e685312cf330d1fe955a3e8f00acd1328d463ae150481d28ade
- Dependencies: array-0.5.8.0, containers-0.8, directory-1.3.10.0, process-1.6.29.0
- Entry modules (6): AbsSyn, CharSet, DFA, DFAMin, DFS, Main
- Acceptance slices: alex-charset
- Note: Exe needs base/array/containers/directory; tests need process + a built alex for .x files.

### happy (happy-2.1.7)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `happy-2.1.7.tar.gz` sha256:9e390f0ab082d11d46598f6215b2f6e8253059721860f81082409091532d7e2a
- `happy-lib-2.1.7.tar.gz` sha256:f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84c2692fc943380900f269
- Dependencies: array-0.5.8.0, containers-0.8, directory-1.3.10.0, filepath-1.5.4.0, mtl-2.3.1, process-1.6.29.0
- Entry modules (5): Happy.Frontend, Happy.Frontend.Parser, Happy.Backend.LALR, Happy.Backend.GLR, Happy.Tabular
- Acceptance slices: happy-nameset
- Note: happy exe pins happy-lib == 2.1.7; Main.lhs needs CPP + MagicHash.

### ShellCheck (ShellCheck-0.11.0)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `ShellCheck-0.11.0.tar.gz` sha256:81a72e9c195788301f38e4b2e250ab916cf3778993d428786bfb2fac2a847400
- `aeson-2.2.5.1.tar.gz` sha256:ea82d650c0bbd8877dbf13a03b9baae3be7ed4a65f4e8cfe5b4eacb4f5beae75
- `Diff-1.0.2.tar.gz` sha256:cd7e26d3d5ebf7f2c1a7525aebe251fbcbffee2a6362db634b4be23b9e354d85
- `fgl-5.8.3.1.tar.gz` sha256:02f71384d3f286f8473a58c55ed3ca040f4d142ca4badf5c024ab077bc40362f
- `regex-tdfa-1.3.2.7.tar.gz` sha256:909b50d0cb703bbd8f0e627eda5d7101bcfc7c373205b2e1a2187e9accf9a862
- `QuickCheck-2.16.0.0.tar.gz` sha256:0b563fa6ea11653d76d57e96625f4a476e02b9fdaeba9c05d2ccc10d8da802c0
- `semigroups-0.20.1.tar.gz` sha256:bf4c71224397c3777e6a79145f5c9c31d5a13f27548345e55138461d87348ffe
- Dependencies: aeson-2.2.5.1, array-0.5.8.0, bytestring-0.12.2.0, containers-0.8, Diff-1.0.2, fgl-5.8.3.1, filepath-1.5.4.0, mtl-2.3.1, parsec-3.1.18.0, QuickCheck-2.16.0.0, regex-tdfa-1.3.2.7, transformers-0.6.1.2
- Entry modules (6): ShellCheck.Parser, ShellCheck.Analyzer, ShellCheck.Checker, ShellCheck.Formatter.JSON, ShellCheck.Formatter.GCC, ShellCheck.Formatter.TTY
- Acceptance slices: shellcheck-ast
- Note: Live substrate is the AST token patterns plus the Interface positioned-comment/fix records, the Data shell-builtin tables and the Prelude utilities; the TDFA-backed Regex matcher compiles but stays outside runtime reachability, and JSON/GCC/TTY formatters need aeson + Diff and stay a static audit.

### cabal-install (cabal-install-3.17.0.0)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `hackage-security-0.6.3.1.tar.gz` sha256:1def1a524cc894351e28e86a91cf2d043f18eeaba79070e1cc1304c9f79e4c17
- `tar-0.7.2.0.tar.gz` sha256:d84e77b028024eacf4324e805aa2eff4478a6249c7d9f2588c97273f41b88d5e
- `zlib-0.7.1.1.tar.gz` sha256:bf95ab01ed924be800addea195fba5ca97ec69f378368f6ff466bdc29666c1c1
- `HTTP-4000.4.1.tar.gz` sha256:df31d8efec775124dab856d7177ddcba31be9f9e0836ebdab03d94392f2dd453
- `async-2.2.5.tar.gz` sha256:1818473ebab9212afad2ed76297aefde5fae8b5d4404daf36939aece6a8f16f7
- `cryptohash-sha256-0.11.102.1.tar.gz` sha256:73a7dc7163871a80837495039a099967b11f5c4fe70a118277842f7a713c6bf6
- `base16-bytestring-1.0.2.0.tar.gz` sha256:1d5a91143ef0e22157536093ec8e59d226a68220ec89378d5dcaeea86472c784
- `base64-bytestring-1.2.1.0.tar.gz` sha256:fbf8ed30edde271eb605352021431d8f1b055f95a56af31fe2eacf6bdfdc49c9
- `ed25519-0.0.5.0.tar.gz` sha256:d8a5958ebfa9309790efade64275dc5c441b568645c45ceed1b0c6ff36d6156d
- `lukko-0.1.1.2.tar.gz` sha256:8a79d113dc0ccef16c24d83379cc457485943027e777529c46362fecc06607d2
- `echo-0.1.4.tar.gz` sha256:c9fe1bf2904825a65b667251ec644f197b71dc5c209d2d254be5de3d496b0e43
- `edit-distance-0.2.2.1.tar.gz` sha256:3e8885ee2f56ad4da940f043ae8f981ee2fe336b5e8e4ba3f7436cff4f526c4a
- `resolv-0.2.0.2.tar.gz` sha256:880d283df9132a7375fa28670f71e86480a4f49972256dc2a204c648274ae74b
- `network-uri-2.6.4.2.tar.gz` sha256:9c188973126e893250b881f20e8811dca06c223c23402b06f7a1f2e995797228
- `directory-ospath-streaming-0.2.2.tar.gz` sha256:1ade8fbee13db15e8d22a1ecdca54794617cabc69911b51d46a65e12f4554ef7
- `Cabal-syntax-3.8.1.0.tar.gz` sha256:07e8ddb19fe01781485f1522b6afc22aba680b0ab28ebe6bbfb84a2dd698ce0f
- `Cabal-3.8.1.0.tar.gz` sha256:7464cbe6c2f3d7e5d0232023a1a7330621f8b24853cb259fc89a2af85b736608
- `cabal-install-solver-3.8.1.0.tar.gz` sha256:df2369f6c37517a3b2625bc19057d9e206bbb40386bcb607f17dc7d2e588ffe7
- Dependencies: Cabal-syntax-3.17.0.0, Cabal-3.17.0.1, cabal-install-solver-3.17.0.0, cabal-install-3.17.0.0, Cabal-syntax-3.8.1.0, directory-ospath-streaming-0.2.2, tar-0.7.2.0, zlib-0.7.1.1, network-uri-2.6.4.2, edit-distance-0.2.2.1, async-2.2.5
- Entry modules (4): Distribution.Version, Distribution.Types.VersionRange, Distribution.Client.Version, Distribution.Solver.Types.PackageConstraint
- Acceptance slices: cabal-version
- cc -O2 -fPIC -shared -o libcabal-install-3-17-0-0-CBITS.dylib zlib-0.7.1.1/cbits-extra/hs-zlib.c ed25519-0.0.5.0/src/cbits/ref10
- Note: Core units ship via cabal-src rev 01d053ac; tar pack needs directory-ospath-streaming on -i; Cabal-syntax-3.17.0.0 (cabal-src) is the live differential substrate.

### ghcup (ghcup-0.2.6.2)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `ghcup-0.2.6.2.tar.gz` sha256:62bba28f5a67a6eee9b9704c6f02806122a31af1817ff17fc269c213dc4b5173
- `tar-0.7.2.0.tar.gz` sha256:d84e77b028024eacf4324e805aa2eff4478a6249c7d9f2588c97273f41b88d5e
- `zlib-0.7.1.1.tar.gz` sha256:bf95ab01ed924be800addea195fba5ca97ec69f378368f6ff466bdc29666c1c1
- `directory-ospath-streaming-0.2.2.tar.gz` sha256:1ade8fbee13db15e8d22a1ecdca54794617cabc69911b51d46a65e12f4554ef7
- `atomic-counter-0.1.2.3.tar.gz` sha256:ce4b63391b3c0d426cbe32af89f483222602a5b43aa5379aa720bf6f45f4cf04
- Dependencies: tar-0.7.2.0, zlib-0.7.1.1, directory-ospath-streaming-0.2.2, atomic-counter-0.1.2.3, directory-1.3.10.0, filepath-1.5.4.0, process-1.6.29.0, unix-2.8.8.0, time-1.15, ghc-platform-0.1.0.0, ghc-toolchain-0.1.0.0
- Entry modules (3): GHCup.OptParse.List, GHCup.OptParse.Install, GHCup.OptParse.Rm
- Acceptance slices: tar-roundtrip
- cc -O2 -fPIC -shared -o libghcup-0-2-6-2-CBITS.dylib ghcup-0.2.6.2/cbits/dirutils.c zlib-0.7.1.1/cbits-extra/hs-zlib.c
- Note: cbits/dirutils.c ships in-tree; full TUI/optparse fringe stays a static audit.

### pandoc (pandoc-3.7.0.2)

INV-TEST-002 driver class: UpstreamLibraryDriver (upstream-library-backed CLI driver).

- Tarballs:
- `pandoc-3.7.0.2.tar.gz` sha256:bfd221cf6c143b8e5fed974a909633a3a315868090cccde25b7dcd56605563d0
- `pandoc-types-1.23.1.2.tar.gz` sha256:81ddadbca8c524dce6cc5d94422598e2ccd72e12a67d8bf242fdcc4ab901519b
- `commonmark-0.2.6.1.tar.gz` sha256:fbce7dfe801d68c4c65623f35a3b25b47a22d496a08994140ecbd786ab069073
- `commonmark-extensions-0.2.8.tar.gz` sha256:df949d0942dbc133724c38e4035ef77e29a4db679313ce08773e46a534a7d940
- `commonmark-pandoc-0.2.3.tar.gz` sha256:b4bcf8b4f76a32eab79de97678f8fda2e58b1540da5a742d5aebdc0bf69eefa0
- `doctemplates-0.11.1.tar.gz` sha256:b74faa9e2670c1518d4a23b5c3759992387371e82973f123f892fa6140a1cc70
- `doclayout-0.5.0.3.tar.gz` sha256:52dfe6278173e4464f4ae6fbafdf18576336a8d8f2b5a51aac95d318537d48e9
- `texmath-0.12.10.3.tar.gz` sha256:57e43a897c1864e1fae6b1d75c055de6cd7c9e3ca4d839d89cc2f6a8fa2ffb76
- `skylighting-0.14.7.tar.gz` sha256:05df6bce0aba5af7da7b618e1891cbe02833f6810b2405e96c254e9ff741001f
- `skylighting-core-0.14.7.tar.gz` sha256:e04fbc7b4243b5cb69819ae10f26bd375f94d8986a939cd4e6f6ca555dab7dbd
- `citeproc-0.9.0.1.tar.gz` sha256:b97ed54abdca1312dbd9caab3cb6284059a7d3f56ef16556b95af3784f6b2fe8
- `jira-wiki-markup-1.5.1.tar.gz` sha256:9ca23d369c3ccf1b3ffb209dda8e6288a5f5901fb8235113825fa48d3ae8e520
- `ipynb-0.2.tar.gz` sha256:9a743d74e95ccccfadca4a734f44c7b3e2a5b838da3f9044231590d7355191c7
- `gridtables-0.1.1.1.tar.gz` sha256:e93c9823e98b882dde82037e68029c519cd8efb4c604c53b3e1496777b2d5233
- `typst-0.8.1.tar.gz` sha256:f9c97383b21fd50f297e1adfd55d4b7baf9fe580c7bad70c90aa11877e7d6488
- `emojis-0.1.6.tar.gz` sha256:8276ce47974cd0dcad1855a6e1e78350c6af00fd89136060762d61b68c0bf265
- `syb-0.7.4.tar.gz` sha256:ddcaca983f67a170c0cfdbd037a268779880e2f9b57f93135eaccb6ae4c5da3f
- `aeson-2.2.5.1.tar.gz` sha256:ea82d650c0bbd8877dbf13a03b9baae3be7ed4a65f4e8cfe5b4eacb4f5beae75
- `QuickCheck-2.16.0.0.tar.gz` sha256:0b563fa6ea11653d76d57e96625f4a476e02b9fdaeba9c05d2ccc10d8da802c0
- Dependencies: pandoc-types-1.23.1.2, commonmark-0.2.6.1, commonmark-extensions-0.2.8, commonmark-pandoc-0.2.3, doctemplates-0.11.1, doclayout-0.5.0.3, texmath-0.12.10.3, haddock-library-1.11.0, parsec-3.1.18.0, pretty-1.1.3.6, xhtml-3000.2.2.1
- Entry modules (4): Text.Pandoc.Definition, Text.Pandoc.Readers.CommonMark, Text.Pandoc.Writers.HTML5, Text.Pandoc.Writers.LaTeX
- Acceptance slices: pretty-doc, parsec-arith, xhtml-page, haddock-doc
- Note: Reader/writer versions honour pandoc.cabal bounds; heavy native deps stay a static audit.

## C-FFI and companion-source resolutions

- ghcup cbits/dirutils.c present: True
- zlib cbits-extra/hs-zlib.c present: True
- ed25519 ref10 present: True
- directory-ospath-streaming source present: True
- The `text`/`haddock-library`/`commonmark` `_hs_text_measure_off`
  refusal class stays a static audit: no slice in this suite exercises
  the Data.Text take/span family, and every linked slice exits 0 on
  both runtimes. Zero-interpreter staging holds: every child is
  argv-executed (`ghc`, `tar`, `java`, `chmod`, `cc` plans) and every
  digest goes through the OS cryptographic library.

