# ECO-PANDOC: pandoc document & markup pipeline on JVM-GHC

WT-4 ecosystem target 2: compile real document/markup packages (`xhtml`, `haddock-library`, `parsec`, `pretty`, plus the `pandoc-types`/`commonmark`/`pandoc` audit) through `ghc-jvm-frontend` -> `.jstg.json` -> JVM `.class`/`.jar`, execute markup-to-HTML / AST-transformation slices on Temurin 25, and verify byte-for-byte against native GHC 9.14.

Compatibility claim (INV-COMP-003): GHC source profile 9.14.1 (`ghc-9.14.1-source`) with oracle GHC 9.14; JSTG ABI v2 (`jstg2`-validated); RTS ABI `ghcjvm.rts.Main` `--profile native`; JVM Temurin 25.0.3; 64-bit machine model (`aarch64-apple-darwin`); pure/native platform profile `native` (FFM posix fd lanes).

## 1. Toolchain pins

- frontend: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend`
  - sha256: `9d97cba96461b116b07f1d03f228f36ef6e57b27452dd63731b3c2e88787ec5a`
- oracle: `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)`
- java: `openjdk version "25.0.3" 2026-04-21 LTS` (`/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java`)
- compiler jar sha256: `5ab322908f2effedb74404e510d6489dfe21819dbcf86a75dfc433486bd06d4c`
- rts jar sha256: `42890bbd6432ab4a8cde2508297ffed55797206b74ae1f2f252b0db458a5deee`
- parsec tarball sha256: `402f9f133a71462678f9c257934f504f55e441d70c54a73ee70582182450d0af`
- pretty tarball sha256: `eb12cc23cbaf7d3f3e2a5e804e2e0ddb2a2d98d3ad456617d1b87fd3951d66e8`
- retained docs: boot=207 closure=167 (reused, never rebuilt)
- driver: `eco_pandoc.py 1.0`, schema 1

## 2. Module compile / admission rates

All four units compile at `-O1` against the installed `-O1` `.hi` interfaces; every emitted document passes `jstg2`. Admission is the compiler's per-binding verdict inside the full program (boot + closure + eco + slice docs). A module is *admitted* when zero of its bindings are refused.

| unit | docs | admitted | refused bindings |
| --- | --- | --- | --- |
| xhtml-3000.2.2.1 | 13 | 13/13 | 0 |
| haddock-library-1.11.0 | 7 | 3/7 | 8 |
| parsec-3.1.18.0 | 25 | 21/25 | 4 |
| pretty-1.1.3.6 | 6 | 6/6 | 0 |

Eco total: **43/51 modules fully admitted**.
Refused eco bindings (exact):

- `Documentation.Haddock.Parser`: Documentation.Haddock.Parser.$wtableStepFour#0: foreign operation _hs_text_measure_off
- `Documentation.Haddock.Parser`: Documentation.Haddock.Parser.$wpoly_k#0: foreign operation _hs_text_measure_off
- `Documentation.Haddock.Parser`: Documentation.Haddock.Parser.header#0: foreign operation _hs_text_measure_off
- `Documentation.Haddock.Parser`: Documentation.Haddock.Parser.poly_k1#0: use of refused binding Documentation.Haddock.Parser.header#0 as a value
- `Documentation.Haddock.Parser.Identifier`: Documentation.Haddock.Parser.Identifier.$wgeneral#0: foreign operation _hs_text_measure_off
- `Documentation.Haddock.Parser.Identifier`: Documentation.Haddock.Parser.Identifier.$wparseValid: foreign operation _hs_text_measure_off
- `Documentation.Haddock.Parser.Monad`: Documentation.Haddock.Parser.Monad.scan1: foreign operation _hs_text_measure_off
- `Documentation.Haddock.Parser.Util`: Documentation.Haddock.Parser.Util.takeUntil: foreign operation _hs_text_measure_off
- `Text.Parsec.Expr`: Text.Parsec.Expr.poly_go6#0: literal rubbish is not supported
- `Text.Parsec.Prim`: Text.Parsec.Prim.$fSemigroupParsecT1: recursive let-bound constructors
- `Text.Parsec.Text`: Text.Parsec.Text.parseFromFile1: call of Data.Text.IO.readFile1 from unit text-2.1.3, which is not in the program
- `Text.Parsec.Text.Lazy`: Text.Parsec.Text.Lazy.parseFromFile1: call of Data.Text.Lazy.IO.readFile1 from unit text-2.1.3, which is not in the program

## 3. Runnable slices (native GHC 9.14 vs Temurin 25, byte-for-byte)

One program jar (`eco-pandoc.jar`, sha256 `69e5fe1946f171e73402cffec45dfa5af93ff6027b6d03f21d30ff869b0e6b88`) holds boot + closure + eco + slice docs. Each `--io` entry runs under `ghcjvm.rts.Main --profile native` inside the deny-default `sandbox-exec` profile; stdout must be byte-identical (INV-TEST-001: no golden files, the live oracle output is compared).

- `xhtml` (`SliceXhtml.main`): native=477B jvm=477B -> **PASS (byte-identical)**
- `haddock-doc` (`SliceHaddockDoc.main`): native=3377B jvm=3377B -> **PASS (byte-identical)**
- `parsec-doc` (`SliceParsecDoc.main`): native=348B jvm=348B -> **PASS (byte-identical)**
- `haddock-parse` (`SliceHaddockParse.main`): admission-only probe (native=310B; admission-only probe: parser runtime refused by compiler (7 bindings, e.g. `Documentation.Haddock.Parser.Identifier`: Documentation.Haddock.Parser.Identifier.$wgeneral#0: foreign operation _hs_text_measure_off; see report))

Slice coverage:

- `xhtml`: `head`/`title`/`body`/`h1`/`p` page with an `a` hyperlink (`href` attribute), `ul`/`li` nested list, `code` span inside a list item, `pre`/`code` code block, `table`/`tr`/`th`/`td` table, and `&quot;` entity escaping, rendered with `Text.XHtml` to XHTML (no `em`/`div`/`html` wrapper in this slice).
- `haddock-doc`: rich `DocH` AST (header, lists, def-list, code block, table, hyperlink, identifier, warning, math, anchor, examples) built with `Documentation.Haddock.Doc` smart constructors, walked (`countNodes`), transformed (`fmap`-style `upperStrings`), rendered with `Documentation.Haddock.Markup`. Compiled in-unit with the `haddock-library` sources: the oracle's installed `.hi` carries `{-# UNPACK #-}` pragmas (`DocHeader`/`Header`) absent from the pinned source tree, so a `main`-unit client records constructor `field_reps` the source-built `Types` doc refuses; the in-unit batch keeps one consistent view (co-emitted library docs asserted byte-identical to the standalone batch).
- `parsec-doc`: a real `parsec` markup grammar (headers, lists, code blocks, emphasis, code spans, links) parses to a `Block`/`Inline` AST, which is walked and rendered to HTML.
- `haddock-parse`: `parseString`/`toRegular`/`markup` over real Haddock markup. Compiles and is compiler-admitted except the workers below; link-refused because `Data.Text.take`/`span` lower to the unimplemented foreign op `_hs_text_measure_off`.

## 4. Full pandoc-cli dependency graph audit

`pandoc-3.7.0.2` propagates 159 transitive Haskell packages (breadth-first walk of every `nix-support/propagated-build-inputs` file in the Nix store closure). Classification:

INV-TEST-002: this audit is a static package-graph classification, not a compilation claim. The 4 packages / 51 modules compiled and admitted through the actual pipeline are §2 (`xhtml`, `haddock-library`, `parsec`, `pretty`); the runnable slices executing real module code are §3. Everything below that is not in §2/§3 is uncompiled here until its blocker is resolved.

Note: `xhtml`, `parsec`, and `pretty` ship with the oracle GHC install (implicit GHC-shipped deps, hence absent from pandoc's propagated list, direct and transitive) and are compiled in this slice (§2); `haddock-library` is the one overlap between the two sets. (`pretty-show`/`prettyprinter` below are different packages from GHC-shipped `pretty`; matched by exact package name.)

### blocked: C library (INV-FFI-003 classification required)

- libyaml-0.1.4
- zlib-0.7.1.1

### blocked: C library sources for libyaml (INV-FFI-003 classification required)

- libyaml-clib-0.2.5

### blocked: needs C + asm crypto backends; out of slice scope

- crypton-1.0.4

### blocked: needs crypton + network; out of slice scope

- crypton-connection-0.4.5
- crypton-socks-0.6.2
- crypton-x509-1.7.7
- crypton-x509-store-1.6.12
- crypton-x509-system-1.6.7
- crypton-x509-validation-1.6.14
- tls-2.1.8

### blocked: needs network + tls C/C++ surface; out of slice scope

- http-client-0.7.19
- http-client-tls-0.3.6.4

### blocked: needs sockets C surface; out of slice scope

- network-3.2.8.0

### blocked: source absent offline

- attoparsec-0.14.4
- djot-0.1.2.4
- gridtables-0.1.1.0
- text-conversions-0.3.1.1
- typst-0.8.0.2

### blocked: source absent offline (GHC 9.10.3 .hi/.so only); needs aeson, scientific, vector, syb

- pandoc-types-1.23.1

### blocked: source absent offline (GHC 9.10.3 .hi/.so only); needs commonmark, unicode-transforms

- commonmark-pandoc-0.2.3

### blocked: source absent offline (data tables)

- mime-types-0.1.2.0

### blocked: source absent offline (large generated tables)

- emojis-0.1.4.1

### blocked: source absent offline; TH abstraction (needs TH execution review on JVM)

- th-abstraction-0.7.1.0

### blocked: source absent offline; TH lifting (needs TH execution review on JVM)

- th-lift-0.8.6
- th-lift-instances-0.1.20

### blocked: source absent offline; commonmark parser (needs unicode-transforms tables)

- commonmark-0.2.6.1

### blocked: source absent offline; core primop array library (needs primop coverage review)

- primitive-0.9.1.0

### blocked: source absent offline; large pure codebase, untested against admission

- citeproc-0.9.0.1
- citeproc-0.9.0.1-bin

### blocked: source absent offline; large pure codec codebase, untested

- JuicyPixels-3.3.9

### blocked: source absent offline; needs ADPfusion + primop coverage

- bitvec-1.1.5.0
- vector-0.13.2.0
- vector-algorithms-0.9.1.0
- vector-stream-0.1.0.1

### blocked: source absent offline; needs TH file embedding (TH execution on JVM untested)

- file-embed-0.0.16.0

### blocked: source absent offline; needs TH-heavy generics + text/vector/containers closure

- aeson-2.2.3.0

### blocked: source absent offline; needs aeson

- aeson-pretty-0.8.10
- doctemplates-0.11.0.1
- ipynb-0.2

### blocked: source absent offline; needs attoparsec + aeson

- attoparsec-aeson-2.2.2.0

### blocked: source absent offline; needs bytestring (available)

- base64-bytestring-1.2.1.0

### blocked: source absent offline; needs case-insensitive + text

- http-types-0.12.4

### blocked: source absent offline; needs commonmark

- commonmark-extensions-0.2.6

### blocked: source absent offline; needs conduit + xml-types + resourcet

- xml-conduit-1.10.1.0

### blocked: source absent offline; needs directory + filepath closure

- Glob-0.10.2

### blocked: source absent offline; needs directory + filepath closure + posix surface

- temporary-1.3

### blocked: source absent offline; needs generated tables

- unicode-transforms-0.4.0.1

### blocked: source absent offline; needs ghc-lib-parser

- pretty-show-1.10

### blocked: source absent offline; needs icu C surface

- unicode-collation-0.1.3.6

### blocked: source absent offline; needs integer + text/real-float closure

- scientific-0.3.8.0

### blocked: source absent offline; needs libyaml C library

- yaml-0.11.11.2
- yaml-0.11.11.2-bin

### blocked: source absent offline; needs parsec (now available) + th-compat

- network-uri-2.6.4.2

### blocked: source absent offline; needs parsec (now available): candidate next slice

- jira-wiki-markup-1.5.1

### blocked: source absent offline; needs prettyprint/unicode-transforms

- doclayout-0.5.0.1

### blocked: source absent offline; needs regex-pcre C library (INV-FFI-001 ADR required)

- skylighting-0.14.7
- skylighting-core-0.14.7

### blocked: source absent offline; needs splitmix C or pure fallback

- random-1.2.1.3

### blocked: source absent offline; needs text + hashable

- case-insensitive-1.2.1.0

### blocked: source absent offline; needs xml + parsec (parsec now available)

- texmath-0.12.10.3

### blocked: source absent offline; needs zlib C library

- zip-archive-0.4.3.2

### blocked: source absent offline; pure Haskell XML (candidate slice with xml-conduit)

- xml-1.3.14
- xml-types-0.3.8

### blocked: source absent offline; pure Haskell regex (candidate next slice)

- regex-base-0.94.0.3
- regex-tdfa-1.3.2.5

### blocked: source absent offline; pure combinators: candidate next slice

- blaze-html-0.9.2.0
- blaze-markup-0.8.3.0

### blocked: source absent offline; pure generic programming (candidate next slice)

- uniplate-1.6.13

### blocked: source absent offline; pure, small: candidate next slice

- tagsoup-0.14.8

### blocked: source absent offline; small: candidate next slice

- syb-0.7.2.4

### blocked: source absent offline; tiny TH compat shim (candidate next slice)

- th-compat-0.1.6

### blocked: source absent offline; tiny: candidate next slice

- data-default-0.8.0.1
- data-default-class-0.2.0.0
- safe-0.3.21
- split-0.2.5

### blocked: source absent offline; transitive-only (needs vendored sources + admission triage)

- Only-0.1
- QuickCheck-2.15.0.1
- StateVar-1.2.2
- byteorder-1.0.4
- cassava-0.5.4.1
- cereal-0.5.8.3
- digest-0.0.2.1
- haskell-lexer-1.2.1
- tasty-1.5.3
- toml-parser-2.0.2.0
- utf8-string-1.0.2

### blocked: transitive CLI/terminal stack (out of slice scope)

- ansi-terminal-1.1.5
- ansi-terminal-types-1.1.3
- cmdargs-0.10.22
- colour-2.3.6
- optparse-applicative-0.18.1.0
- prettyprinter-1.7.1
- prettyprinter-ansi-terminal-1.1.3

### blocked: transitive via aeson (needs vendored sources + admission triage)

- OneTuple-0.4.2
- assoc-1.1.1
- base-compat-0.14.1
- base-orphans-0.9.3
- base16-bytestring-1.0.2.0
- bifunctors-5.6.2
- character-ps-0.1
- comonad-5.0.9
- contravariant-1.5.5
- data-fix-0.3.4
- distributive-0.6.2.1
- dlist-1.0
- generically-0.1.1
- hashable-1.5.0.0
- indexed-traversable-0.1.4
- indexed-traversable-instances-0.1.2
- ordered-containers-0.2.4
- semialign-1.3.1
- semigroupoids-6.0.1
- strict-0.5.1
- tagged-0.8.9
- text-iso8601-0.1.1
- text-short-0.1.6
- these-1.2.1
- time-compat-1.9.8
- transformers-compat-0.7.2
- unordered-containers-0.2.20.1
- uuid-types-1.0.6
- witherable-0.5

### blocked: transitive via aeson; needs integer closure

- integer-conversion-0.1.1

### blocked: transitive via blaze; pure combinators (candidate next slice)

- appar-0.1.8
- blaze-builder-0.4.4.1

### blocked: transitive via crypton/tls x509 stack; out of slice scope

- asn1-encoding-0.9.6
- asn1-parse-0.9.5
- asn1-types-0.3.4
- basement-0.0.16
- cborg-0.2.10.0
- half-0.3.3
- hourglass-0.2.12
- memory-0.18.0
- pem-0.2.4
- serialise-0.2.6.1

### blocked: transitive via http-client/network IO stack; out of slice scope

- async-2.2.5
- cookie-0.5.1
- iproute-1.7.15
- old-locale-1.0.0.7
- old-time-1.1.0.4
- streaming-commons-0.2.3.1
- typed-process-0.2.13.0
- unix-time-0.4.17

### blocked: transitive via random (C or pure fallback; out of slice scope)

- splitmix-0.1.3.1

### blocked: transitive via scientific; needs integer closure

- integer-logarithms-1.0.4

### blocked: transitive via skylighting; needs regex-pcre C library (INV-FFI-001 ADR required)

- skylighting-format-ansi-0.1
- skylighting-format-blaze-html-0.1.1.3
- skylighting-format-context-0.1.0.2
- skylighting-format-latex-0.1
- skylighting-format-typst-0.1

### blocked: transitive via typst (generated symbol tables)

- typst-symbols-0.1.8.1

### blocked: transitive via unicode-transforms (generated tables)

- unicode-data-0.6.0

### blocked: transitive via xml-conduit; needs conduit + resourcet closure

- conduit-1.3.6.1
- conduit-extra-1.3.8
- mono-traversable-1.0.21.0
- resourcet-1.3.0
- unliftio-core-0.2.1.0

### compiled here (7/7 docs; parser runtime blocked, see report)

- haddock-library-1.11.0

Source-availability notes:

- `pandoc-types-1.23.1`, `commonmark-pandoc-0.2.3` exist in /nix/store only as GHC 9.10.3 build products (`.hi`/`.so`); no source tarball or `-source` tree is present offline, so `ghc-jvm-frontend` (GHC 9.14 `.hi`) cannot compile them here. Vendoring their Hackage sources is the prerequisite slice.
- No `pandoc`/`commonmark`/`attoparsec`/`aeson` source tarballs exist in /nix/store (only `.drv` files); same prerequisite.
- `haddock-library-1.11.0` ships inside the pinned GHC 9.14.1 source tree and is the only Pandoc-adjacent parser with real sources offline; its parser runtime needs `_hs_text_measure_off` / `_hs_text_memchr` (also load-bearing for `Data.Text` `take`/`drop`/`span`/`isInfixOf` families JVM-wide).
- Full `pandoc-cli` additionally needs C/FFI surface (`zlib`, `libyaml`, `crypton` C+asm, `network` sockets, Lua) classified under INV-FFI-001/003: each needs an explicit ADR and bounded proof before it can run on the JVM.

## 5. Reproduce

```
python3 scripts/eco_pandoc.py --write-report
python3 -m unittest tests.test_eco_pandoc
```

All frontend/compiler/JVM children run argv-style, sequentially (one heavy job), with bounded timeouts and credential-stripped environments. The retained boot/closure docs are reused read-only.

Determinism: tarball-hosted sources extract to a fixed content-addressed root and slice sources live in a fixed digest-addressed root (fresh JSTG documents embed absolute source directories), globs are `LC_ALL=C` sorted, flags are fixed, and the report carries tool versions + SHAs instead of timestamps, so reruns reproduce the documents, the program jar, and this report byte-for-byte.
