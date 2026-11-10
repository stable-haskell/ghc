# ECO-CABAL-INSTALL — `Cabal-syntax` → `Cabal` → `cabal-install` on the JVM

Owner record for WT-3 Ecosystem Target 1: compiling the GHC 9.14 boot-package
closure (`pretty`, `os-string`, `filepath`, `parsec`, `stm`, `exceptions`)
plus `Cabal-syntax-3.17.0.0`, `Cabal-3.17.0.1`, `cabal-install-solver-3.17.0.0`
and `cabal-install-3.17.0.0` (library stanza) through
`ghc-jvm-frontend` → `.jstg.json` → JVM `.class`/`.jar`, with runnable
Temurin-25 vertical slices compared byte-for-byte against native GHC 9.14.

Deliverables (branch `feat/eco-cabal-install`):

- `scripts/eco_cabal_install.py` — deterministic builder + slice runner
- `tests/test_eco_cabal_install.py` — pytest/unittest suite (87 tests)
- `docs/reports/ECO-CABAL-INSTALL.md` — this report

Machine-readable evidence: `.build/eco-cabal-install/results.json`
(`units` keyed by out dir, `slices` by name), per-batch full stderr in
`.build/eco-cabal-install/logs/`, pruned-tree caches under
`.build/eco-cabal-install/pruned/`.

## 1. Results at a glance

### 1.1 `.jstg.json` emission counts (exact)

| Package batch | Listed | Emitted unit docs | Extra dep docs | Unemitted | Missing src | Batch rc |
|---|---|---|---|---|---|---|
| `pretty-1.1.3.6` | 6 | 6 | — | 0 | 0 | 0 |
| `stm-2.5.3.1` | 10 | 10 | — | 0 | 0 | 0 |
| `exceptions-0.10.11` | 2 | 2 | — | 0 | 0 | 0 |
| `filepath-1.5.4.0` | 11 | 11 | — | 0 | 0 | 0 |
| `os-string-2.0.8` | 11 | 11 | — | 0 | 0 | 0 |
| `parsec-3.1.18.0` | 25 | 25 | — | 0 | 0 | 0 |
| `Cabal-syntax-3.17.0.0` | 139 | 139 | — | 0 | 0 | 0 |
| `Cabal-3.17.0.1` (`-XCPP` batch) | 134 | 134 | — | 0 | 0 | 0 |
| `Cabal-3.17.0.1` (no-CPP batch) | 14 | 14 | — | 0 | 0 | 0 |
| `cabal-install-solver-3.17.0.0` | 53 | 52 | 7 | 1 | 1 | 0 |
| `cabal-install-3.17.0.0` (lib) | 33 live of 144 | 33 | 1 | 0 | 0 | 0 |
| **Total** | **438 listed** | **437 unit + 8 dep = 445 docs** | | | | |

- Layer 1 (boot libs): **65/65** compile clean, `rc=0`.
- `Cabal-syntax`: **139/139**; the representation-polymorphic
  view-pattern matcher in
  `Distribution.Types.VersionRange.Internal` used to refuse
  serialization (`representation not known: binder $j`). Its
  diverging 0-argument join-point binder now exports as a lifted
  closure, so every module emits (`rc=0`).
- `Cabal`: **148/150** across the two split batches; the 2 losses are
  `Distribution.Simple.Build` + `Distribution.Simple.ConfigureScript`,
  which need real CPP and stay excluded from both batches (see §3.3).
- Solver: **52/52** present modules emit; `UnitTests.…MessageUtils` has
  no present source (test module not shipped in the sdist — reported,
  never synthesized). Extra: 7 shadowed dep docs (`Network.URI` +
  six `Text.EditDistance.*` modules). `rc=0`; the formerly pulled
  `Internal` refusal is fixed (see §3.1).
- Install lib: **33/33** live modules emit (incl. generated
  `Paths_cabal_install`); 111 modules are oracle-proven uncompilable
  offline (see §3.4). Extra: 1 shadowed dep doc (`Network.URI`).

### 1.2 Runnable JVM slices on Temurin 25 (all `INV-TEST-001` byte-compared)

| Slice | What it runs | Verdict |
|---|---|---|
| `pretty` | `Doc` nest/`$$`/render | MATCH, byte-identical |
| `filepath` | takeDirectory/takeFileName/splitDirectories/normalise | MATCH |
| `parsec` | two `Parsec` parses | MATCH |
| `cabal-version` | `Version`/`simpleParsec`/`prettyShow`, membership avoided | MATCH |
| `cabal-versionrange` | `withinRange`/`intersectVersionRanges`/`simplifyVersionRange` over a union range | MATCH |
| `cabal-solver` | solver `PackageConstraint` construction, scope match, pretty | MATCH (construction only by design; range evaluation lives in the versionrange slice) |
| `cabal-version-cli` | real `Distribution.Client.Version` (`cabal --version` path) | MATCH (construction only by design) |

JVM outputs (all byte-identical to the sandboxed oracle binary built
from the same sources):

- `cabal-solver`: `cabal-install installed`, `foo source`, `True`
- `cabal-version-cli`: `cabal-install version 3.17.0.0`, `git info:␣`
- `cabal-version`: `[3,17,0,0]`, `3.17.0.0`, `True`, `True`
- `cabal-versionrange`: `False`, `False`, `True`,
  `(==3.17 || >=3.18) && ==3.17`, `==3.17 || >=3.18`

The former `cabal-versionrange` blocker (JVM link refusal naming the
missing `...VersionRange.Internal` module, §3.1) is fixed: the
diverging join-point binder now exports lifted, the unit reaches
139/139 emitted docs, and the JVM leg matches the oracle byte for
byte (reference outputs preserved in the record).

## 2. How it is built

`python3 scripts/eco_cabal_install.py all` (or `build` / `slices`;
`--only` selects units/slices, `--rebuild` forces). Offline: pinned
`/nix/store` inputs + the sibling `.build` toolchain only.

- One frontend invocation per unit (`-this-unit-id`, `-O1`,
  `-no-link`), mirroring `scripts/build_testsuite_closure.py`, so
  same-unit interface hashes stay self-consistent.
- Third-party packages missing from the oracle are compiled home from
  pinned sdists (pure Haskell only): `edit-distance-0.2.2.1`,
  `network-uri-2.6.4.2`, `open-browser-0.4.0.0` (platform branch),
  `safe-exceptions-0.1.7.4`. Packages needing C, `.hsc`, `configure`
  or further absent sources are never shadowed (§3.4).
- Snapshot `Cabal-syntax` + `Cabal` sources shadow home in the solver
  and install batches (the task snapshots are newer than the oracle's
  installed interfaces, e.g. 3- vs 2-parameter `CondTree`), with two
  surgical hide lists: `SYNTAX_SHADOW_HIDE` (`Structured`, whose
  oracle twin wins a `Compat.Prelude.Internal` name clash) and
  `CABAL_SHADOW_HIDE` (the 16-module Glob CPP comment-eating closure
  plus `Build`/`ConfigureScript`).
- `Paths_cabal_install` is generated as fixed Cabal-autogen content
  (a build artifact like `cabal_macros.h`, not a synthesized source);
  `GitHash`/`lukko` imports are CPP-guarded off (`git-rev`/`lukko`
  off); `resolv`/`windns` are absent so `#if defined(...)` selects the
  dependency-free DNS fallback branch; `System.Win32` imports are
  `mingw32_HOST_OS`-guarded.
- GHC auto-provides all needed `MIN_VERSION_*` macros; no `-optP`
  header is passed (a second definition aborts clang under
  `-traditional`).
- `derive_sound_targets` (solver + install batches): copies the
  package-owned tree aside, then loops the **real** tools —
  oracle `ghc -M` downsweep, `ghc -E` guard validation (only
  guard-active importers are blamed), and `ghc -fno-code` typecheck
  (owned failures excluded, shadow failures hidden) — to a fixpoint.
  A frontend batch dies whole on any downsweep/type error, so only the
  proven sound set is compiled. Results are cached in the workdir
  under a content key (flags, sources, hide lists).
- Slice programs use the emit-time staging docs (single consistent
  `main` unit tag) plus globbed installed-unit docs; the native oracle
  leg compiles the slice `Main` to a standalone binary with the pinned
  oracle `ghc` (same `-i` path the frontend batch used) and executes
  that binary under the deny-default `sandbox-exec` profile. The
  compile runs unsandboxed (`ghc` needs its `lib/settings`, package
  databases, linker, and object outputs); the standalone binary needs
  only its linked dylibs, allowlisted via
  `jvm_sandbox.native_inputs`. The link carries the oracle's own Nix
  store lib dirs (notably `libiconv`, derived at runtime from
  `otool -L` on the pinned `ghc`, since this environment exports no
  `NIX_LDFLAGS` for the Nix cc wrapper to apply).
- The BatchDriver heap is 6 GB (single `.jstg.json` docs approach
  9 MB, e.g. the SPDX license tables, and the driver's DOM parser
  materializes them).

## 3. Blockers and excluded modules

### 3.1 `Distribution.Types.VersionRange.Internal` (frontend, fixed)

View-pattern matcher over a representation-polymorphic binder:
`representation not known: binder $j`. Root cause: the
pattern-synonym fail join point (`$mTZUpperBound`) binds a local
`$j :: forall (r :: RuntimeRep) (a :: TYPE r). a` to a 0-argument
closure, so `typePrimRep_maybe` returns `Nothing`. Every STG `let`
binder is a heap closure, so the 0-argument closure binder now
exports `["lifted"]` (the unknowable result type already omits
`type_reps` via `closureTypeReps`). Verified: 139/139 syntax docs
emit (`rc=0`), and no other binder in the unit has an unknown
representation. Range evaluation (`withinRange`,
`intersectVersionRanges`, `simplifyVersionRange`) now MATCHes byte
for byte; the `cabal-versionrange` slice covers all three.

### 3.2 Missing sources (reported, never synthesized)

- `UnitTests.Distribution.Solver.Modular.MessageUtils` (solver test
  module not shipped in the sdist).

### 3.3 `Cabal` split batches (pre-existing, kept)

- `-XCPP` batch excludes the 16-module `GLOB_CPP_HAZARD_CLOSURE`
  (Haddock `@**/` opens a C comment eating two lines — verified with
  `ghc -E`); the no-CPP batch compiles 14 of those, minus
  `Distribution.Simple.Build` + `Distribution.Simple.ConfigureScript`,
  which need real preprocessing and stay blocked.

### 3.4 Install-lib exclusions (111, all oracle-proven)

Direct dead roots (19 seeds): tar (`Codec.Archive.Tar*`, no
`tar-internal` sources offline), zlib (`.hsc`, needs `hsc2hs`),
HTTP/network (`network` needs `configure` + C), Hackage.Security
(needs base64-bytestring/tar/network), `Crypto.Hash.SHA256`
(C sources), `Text.Regex.Posix` (`.hsc`), `Control.Concurrent.Async`
(needs `hashable` FFI to `rts_getThreadId`), `System.Random` (only
importer is dead `HttpUtils`), plus `GitHash`/`Paths` handled above.
The remaining ~92 fall out transitively (each validated by the real
preprocessor/typechecker before exclusion; guarded imports never
over-exclude). Notable transitive losses: all `Cmd*`, `Init*`,
`ProjectBuilding`, `FetchUtils`, `IndexUtils`, `TargetSelector`
(`edit-distance` importer — wait, TargetSelector imports
`Text.EditDistance`, which IS shadowed; it dies on its *other* dead
imports), `Store`, `Config`, `Errors`/`List` (regex).

Packages deliberately NOT shadowed (C/`.hsc`/`configure`/missing
further deps): `tar`, `zlib`, `HTTP`, `network`, `hackage-security`,
`cryptohash-sha256`, `ed25519`, `base64-bytestring`, `regex-posix`,
`async` (+`hashable`), `random` (+`splitmix`), `resolv`.

### 3.5 Snapshot interface drift (handled, documented)

The task snapshots postdate the oracle's installed interfaces:
3-parameter `CondTree v c a` vs 2-parameter, `CompilerFlavor` with
`UHC` vs release, `Compat.Prelude` (flattened) vs
`Compat.Prelude.Internal` (oracle-only). The solver/install batches
compile one snapshot-consistent world via home shadowing; the
`Internal` name clash is resolved by hiding snapshot `Structured`
(the oracle twin wins). Consequence: install-batch `Orphans` references
oracle-`Structured`, so slice programs must not mix it with the
syntax-batch snapshot `Structured` doc — slice doc selection (§2)
guarantees this structurally.

## 4. INV-COMP-003 Compatibility Tuple & Provenance

Every compatibility claim names the pinned toolchain tuple below.
`collect_provenance()` (in `scripts/eco_cabal_install.py`) probes the
live toolchain for the concrete values plus SHA-256 content digests,
`write_results()` stamps the record into `results.json`, and evidence
is only reused across runs when the stored tuple matches.

| Field | Value (pinned campaign) | Probed from |
|---|---|---|
| `ghc_source_profile` | `ghc-9.14.1` | pinned oracle store path |
| `jstg_abi` | `1.0.0` | builder contract version |
| `rts_abi` | `ghcjvm-rts-1` | RTS contract version |
| `jvm_version` | `25` | Temurin JDK (`java -version` first line also stored as `java_version`) |
| `machine_model` | `64-bit` | 64-bit host model |
| `platform_profile` | `native-ffm` | slices run `--profile native` with FFM `posi` lib |
| `frontend_sha256` | hex digest | `ghc-jvm-frontend` binary |
| `compiler_jar_sha256` | hex digest | `jvm/compiler/ghc-jvm-compiler.jar` |
| `rts_jar_sha256` | hex digest | `jvm/rts/ghc-jvm-rts.jar` |
| `compiler_classes_sha256` | hex digest | class-directory tree digest (`BatchDriver` classpath `jvm/compiler`) |
| `rts_classes_sha256` | hex digest | class-directory tree digest (`BatchDriver` classpath `jvm/rts`) |
| `compiler_test_classes_sha256` | hex digest | class-directory tree digest (`BatchDriver` classpath `jvm/compiler-test`) |
| `oracle_ghc` / `oracle_ghc_version` | path + `ghc --version` | native differential oracle |

Evidence-reuse rule: when merging with an existing `results.json`,
previous `units` and terminal slice verdicts are preserved only when
the stored `"provenance"` record is identical to the current run. A
legacy file without a provenance record is dropped, never silently
re-stamped. When provenance differs — a different toolchain or ABI —
stale slice verdicts are dropped rather than re-reported, so a `MATCH`
from another build can never masquerade as current evidence. Each
`jstg/<unit>/` directory additionally carries its own `.provenance.json`
sidecar; `_unit_provenance_matches` compares the full 12-key core
record (`frontend`/`compiler_jar`/`rts_jar` digests, the three class-dir
digests, `jstg_abi`, `rts_abi`, and the INV-COMP-003 tuple), and a
missing, unreadable, malformed, or mismatched sidecar vetoes cache
reuse and forces recompilation. The `slices` entry point rebuilds any
stale slice unit before running, and every `run_slice` refuses to load
`.jstg.json` documents from a stale unit directory (`SKIPPED` with a
provenance-mismatch detail) instead of validating against them.

Document-validity rule (`_existing_jstg_valid`): an emitted
`.jstg.json` counts only when it parses, its schema field matches
(`schema_version == "1.0.0"` / `"1.*"` for versioned docs,
`format == "jstg"` with a non-empty `version` for frontend docs), its
module name matches the file, its bind table is a list (`binds` or
`bindings`), and — when a unit is expected — its unit tag equals that
unit (split batches such as `Cabal-3.17.0.1-nocpp` validate against
their spec `unit_id`, not the directory name). All 444 previously
emitted campaign docs validate under this rule with zero recompiles,
so the provenance stamp below reuses them as-is.

## 5. Verification

- `python3 -m unittest tests.test_eco_cabal_install` — 87 tests, 0
  failures (spec shape, doc validation incl. the synthetic
  `.refused.txt`-is-missing classification, per-unit counts from
  `results.json`, slice verdicts incl. stdout content, all runnable
  without the toolchain except the clearly-marked build/slice legs;
  plus regression coverage for sandboxing, the two-step sandboxed
  oracle (compile-then-execute incl. `-Llibiconv` derivation and both
  timeout legs), driver cleanup, failed rebuilds, fresh-`all` unit
  hand-off, sidecar provenance binding/mismatch vetoes in
  `compile_unit`, `run_slice`, and the `slices` entry point, and the
  non-empty class-directory digests in `collect_provenance()` and
  `results.json`).
- `results.json` totals: 438 listed, 437 emitted unit docs (445 with unique extra dep docs; 575 total across split batches), 11 units,
  7 slices, 7 MATCH, plus the `"provenance"` record (§4).
- Full per-batch stderr logs under `.build/eco-cabal-install/logs/`.

## 6. Reproduce

```
python3 scripts/eco_cabal_install.py build     # all 11 batches
python3 scripts/eco_cabal_install.py slices    # all 7 slices
python3 scripts/eco_cabal_install.py all       # both
python3 -m unittest tests.test_eco_cabal_install
```

`--only <units|slices>` selects; `--rebuild` forces. Workdir
`.build/eco-cabal-install` holds docs, slices, caches (regenerable,
untracked). One heavy job at a time; driver heap 6 GB (see §2).
