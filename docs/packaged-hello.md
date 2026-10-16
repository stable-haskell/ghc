# Packaged Hello jar (Goal 0028, batch 11)

<!-- SPDX-License-Identifier: Apache-2.0 -->

Basis: batch-11 tree (variant/export/E2E/docs batch integrated).
Claims below are what the integrating tree's Makefile, sources, and
checks state or pin. Observed-run evidence (jar SHAs, byte counts,
rc values) names the exact artifact it was measured on. The
`879e4931` baseline jar predates batch-11 source deltas (entry-line
tolerance, argv wiring, CAF refusal, closure extension); current
results cite the stable deliverable `.build/dist/Hello.jar` SHA.

## Pipeline

Retained validated JSTG documents are compiled to a program jar, then
merged with the RTS, one dependency jar, native assets, and license
texts into a single executable jar. The driver is one Make target:

```sh
make jar-hello JAR_OUT=<path>
# then
java -jar <path>
```

Variant cases (compiled Haskell arguments, uncaught exceptions,
nonzero exit, signals, `-main-is`, O0):

```sh
make jar-hello JAR_OUT=<path> FIXTURE=echo   # echo|exit7|uncaught|signal|othermain|hello
make jar-hello JAR_OUT=<path> OPT=O0         # O1 default; O0 is known-unsupported (CAF root)
make jar-hello JAR_OUT=<path> FIXTURE=othermain MAIN_IS=Other.start
```

`make jar-hello` (see `Makefile`, target `jar-hello`) runs, in order:

1. `rts-build-fast`, `compiler-build-fast` (host-javac module builds).
2. Docs selection: default `hello`/`O1` compiles the 205 retained
   JSTG documents from `$HELLO_DOCS_LIST`; any `FIXTURE`/`OPT`/
   `MAIN_IS` variation instead runs
   `scripts/jarhello_case_export.py`, which exports the case's
   `case.jstg.json` plus the bounded closure extension
   (`--extra-module` for `GHC.Internal.System.Environment`,
   `...ExecutablePath`, `...Exit` at the exact retained fd1 recipe;
   byte-identical across runs) and writes the merged 208-doc list
   with provenance. The immutable 204 base docs are never modified.
   `HELLO_EXTRA_DOCS_LIST` (empty by default) is an explicit
   optional batch input reusing one already-exported extension
   instead of regenerating per variant; default Make generation
   stays reproducible.
3. `ghcjvm.compiler.Main --require-entry --jar $STAGE/hello205.jar
   $(cat "$DOCS_LIST")` — compiles the selected documents and
   records `META-INF/ghcjvm/entry.json` (fail-closed when the
   unique root is missing or ambiguous). The recorded root is the
   exact GHC identity `main/:Main.main` (ns `v`, no `ord`) with the
   owning document kept separately (supports `-main-is`
   `Other.start`); an updatable-CAF root is recorded truthfully
   and refused loudly at link (`O0 support is a distinct owed
   semantic). Entry bytes tolerate one trailing LF.
3. `sh scripts/build_native_assets.sh --out $STAGE/native-build` —
   builds the current-platform `libposixsignal` asset, prints
   `ASSET path=... sha256=...`; the target stages bytes plus a
   `native.json` index row (`schema 1`, `role "signal"`).
4. Licenses stage: copies `LICENSE`, `nix/bcprov-1.83.LICENSE.txt`,
   and five GHC license texts from `$(GHC_PINNED_SRC)` into
   `$STAGE/licenses/`, then writes a sha-pinned `README.md` over them.
5. `ghcjvm.compiler.AssembleExecutable --program $STAGE/hello205.jar
   --rts $BUILD_ROOT/jvm/rts --dep
   $BUILD_ROOT/deps/bcprov-jdk18on-1.83.jar --native $STAGE/nativedir
   --licenses $STAGE/licenses --out $JAR_OUT` — merges program
   classes (excluding the program jar's `META-INF/`), RTS classes,
   the dependency jar, native inputs, and licenses into the
   executable jar; prints `OUT <path> SHA256 <hex>`.

The build JDK is the pinned Temurin JDK 25 (`temurin-bin-25`,
`JAVA_HOME` set by `flake.nix`; observed `25.0.3`). The runtime
command takes no flags, no classpath, and no wrapper: only
`java -jar`.

## Build prerequisites

- `JAR_OUT=<path>` (required; the target refuses without it).
- `JAVA_HOME` naming a JDK with `bin/java`.
- `HELLO_DOCS_LIST` (default `/tmp/hello-keepalive1-docs.txt`,
  overridable): a file listing the 205 Hello JSTG documents. The
  documents total ~86MB and are kept out of the repo.
- `.build/deps/bcprov-jdk18on-1.83.jar` (default `BUILD_ROOT`
  `.build`): the pinned Bouncy Castle provider
  (`org.bouncycastle:bcprov-jdk18on:1.83`, 8492458 bytes).
- `GHC_PINNED_SRC` (default
  `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`): read at
  BUILD time only for GHC license texts; the runtime jar needs no
  store path.
- `HELLO_BASE_DOCS_DIR`, the variant interface (`FIXTURE`/`OPT`/
  `MAIN_IS` via `scripts/jarhello_case_export.py`, per-case docs
  lists with provenance), `tests/e2e/test_jar_packaged_hello.py`,
  and `tests/e2e/fixtures/jarhello/README.md`: all present in this
  tree (variant/export/E2E batch).

## Jar layout (as assembled)

- Manifest (first entry, fixed bytes): `Main-Class:
  ghcjvm.rts.JarMain`, `Created-By: ghcjvm JarAsm`,
  `Specification-Version: 0.1`, `Multi-Release: true`,
  `Enable-Native-Access: ALL-UNNAMED`.
- `META-INF/ghcjvm/entry.json`: compiler-recorded entry record.
- `META-INF/ghcjvm/native.json`: opaque native index passthrough.
- `NATIVE/native/<platform-key>/<file>`: opaque native asset bytes
  (index paths stay `native/<key>/<file>`; storage adds `NATIVE/`).
- `META-INF/ghcjvm/licenses/`: license texts preserving stage relative
  paths — `README.md` (sha-pinned manifest), `ghcjvm/LICENSE`,
  `bcprov-jdk18on-1.83/LICENSE.txt`, `ghc-9.14/...` (five GHC texts).
  The prefix lives alongside the other `META-INF/ghcjvm/` launcher
  metadata (`JarAsm.LICENSES_PREFIX`; integrated with the E2E license
  contract, which reads this path).
- Dependency merge: bcprov classes under their own paths, including
  multi-release versioned classes and `org/bouncycastle/LICENSE.class`
  byte-exact; dependency manifest, signing material (`*.SF/*.DSA/
  *.RSA/*.EC`), and `module-info.class` stripped; ours replaces the
  manifest.
- Assembly is deterministic for identical input bytes and toolchain
  (sorted entries, fixed DOS timestamp 2000-01-01). A full `make`
  rerun additionally rebuilds the native asset and re-embeds the
  `$(GHC_PINNED_SRC)` license texts, so distinct builds are compared
  by content (entry bytes, class bytes, asset SHA), not by jar SHA
  alone.

## Runtime contract (`ghcjvm.rts.JarMain`)

Strict order, wired by the launcher:

1. `Reexec.ensureGrants`: genuine in-place `execv` of `[javaBin,
   -Xrs, -Dghcjvm.reexec.xrs=true, -jar, selfJar, ...args]` when the
   marker plus a real `-Xrs` is not already observed; `-Xrs` arrives
   via this re-exec, never via user flags.
2. `NativeAssets.bindPackagedAssets`: extracts this platform's assets
   to a fresh randomized private dir, verifies shas, sets role
   properties.
3. `NativeBootstrap.selectNative()` / `selectSignalNative()`.
4. `NativeAssets.releasePackagedAssets`: unlinks files plus dir after
   the bind succeeds (bind -> select -> release -> run); the
   `Arena.global` binding stays live, so signal death leaves zero
   residue with no hook dependence.
5. `META-INF/ghcjvm/entry.json` validation: exact top-level keys,
   `schema` 1, `io` true, non-empty `declaring_module`, and the exact
   `main/:Main.main` root identity (binding, unit `main`, module
   `:Main`, name `main`, ns `v`; no `ord`, no extra keys).
6. `Main.runPackaged` with profile `native`, `argv0` = jar path.

## Qualified platform (only)

| Triple | Status |
|---|---|
| Temurin JDK 25.0.3, `darwin64`/aarch64, `libposixsignal.dylib` | QUALIFIED (fresh extraction, unlink-after-bind with continued ops, signal-death zero residue, forged-marker re-exec) |
| `darwin64`/x86_64 | UNSUPPORTED/UNQUALIFIED (selector branch present, unbuilt, unrun) |
| `linux-x86_64`, `linux-aarch64` | UNSUPPORTED/UNQUALIFIED (selector branches present, unbuilt, unrun) |
| Any other JDK | UNSUPPORTED/UNQUALIFIED |

Selector branches are not qualification claims. There is no Linux or
x86 support claim.

## Observed results and limits

Stable deliverable (batch-11): `.build/dist/Hello.jar`,
13889235 bytes,
SHA256 `78bb3215375902cae3a1435e4e11e38bc5cd46ce8e1f84da56a1bddc8575df97`.
These bytes differ from the e2e3-tested `8a5c6f84…` bytes in exactly
one entry (`META-INF/ghcjvm/licenses/README.md`, self-checksum row
removed; all 7 license rows re-verified) and re-smoke rc 0 /
10-byte `Hello JVM!` / empty stderr; the full runtime batch carries.
The `879e4931` baseline predates batch-11 deltas. Build:

```sh
make jar-hello JAR_OUT=.build/dist/Hello.jar
# then, from a chosen directory outside the checkout, no flags:
mkdir -p /tmp/hello-run && cp .build/dist/Hello.jar /tmp/hello-run/
cd /tmp/hello-run && java -jar Hello.jar
# (equivalently: java -jar /absolute/path/to/Hello.jar from any cwd)
```

Assembled acceptance `tests/e2e/test_jar_packaged_hello.py`
(e2e3, 35 tests / 335.582s): 34 PASS + 1 explicit O0 expected
failure (known-unsupported CAF root, kept separate from O1
acceptance). Observed on the retained bytes:

- `hello`/`O1`: exact 10-byte `Hello JVM!`
  (SHA `ea775664…`), stderr empty, exit 0; twice outside the
  checkout (fresh empty owned `HOME`, unrelated cwd, clean env),
  both reaped/CLEAN, no tmp residue.
- Compiled-Haskell `getArgs` (9 argv vectors incl. spaces, quotes,
  unicode, empty-string, newline-in-arg, 50 args): rc 0, empty
  stderr throughout.
- `exit7`: silent both streams, status exactly 7.
- `-main-is Other.start`: 12 bytes, status 0, via
  `declaring_module`.
- Packaged `SIGTERM` via `shutdownHaskellAndSignal`: child dies
  `WIFSIGNALED` (raw `-15`), streams empty.
- Uncaught `error`: status 1, stdout empty, TopHandler report
  byte-matching the pinned native oracle after RX-3 prog-prefix
  normalisation only (oracle
  `/tmp/jarhello-pkg/native-uncaught/stderr.bin`,
  SHA `70ff5c4c…`; pin
  `tests/e2e/fixtures/jarhello/uncaught/EXPECTED.stderr`).
- Real-jar twice/no-orphans, outside-checkout isolation, license
  record, and all entry/native negative legs: green.
- `HOME`-unset segfaults during JVM startup, observed even for
  bare `java -version` (platform limit); acceptance runs use a
  fresh empty owned `HOME`. Bare `env -i` is unsupported.
- Unit gates on this tree: `JarAsmCheck` PASS 147 (real-bcprov
  merge incl. `LICENSE.class` byte-identity),
  `SignalBoundaryCheck` 41/41 (BASE-GAP-001 closed: bare
  production `Main.main` dies by the signal), `NativeBootstrapCheck`
  23/23, `SignalInstallNativeCheck[full]` 33/33 (owned-child
  install/restore after the 3-lane caller follow-through),
  `FFIAdmissionCheck` all-ok (incl. new `getProgArgv` rows).
  Carried unchanged: `NativeAssetsCheck` 86/86, `ReexecCheck`
  74/74, `ProgramArgvCheck` 54/54.

## Queued (with dependencies)

- `linux-x86_64` / `linux-aarch64` packaged positives: need built
  `.so` assets on those hosts, extraction/bind/unlink/death legs run
  there, and a support-matrix update; selector branches exist, assets
  and positives do not.
- `darwin64`/x86_64: same, for the remaining macOS arch.
- Variant matrix (`FIXTURE`/`OPT`/`MAIN_IS` cases): driven by
  `scripts/jarhello_case_export.py` (per-case docs lists with
  provenance, byte-identical `--extra-module` closure extension)
  and asserted by `tests/e2e/test_jar_packaged_hello.py` — e2e3
  outcomes above. O0 program entry is supported (genuine
  updatable-CAF root forced under update frames, then the IO action
  void-applied); extras always compile at the O1 base profile. This
  is not an all-base-O0 claim.
- Any JDK other than pinned Temurin 25: unqualified; needs a fresh
  qualification run per triple.
