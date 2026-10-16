# Source-to-JAR early demo (Goal 0028 demo)

<!-- SPDX-License-Identifier: Apache-2.0 -->

EARLY DEMO — no broad compatibility claim. Target UX:

```sh
$ jvm-unknown-java25-ghc Main.hs
Compiling Main.hs
Linking Main.jar
$ java -jar Main.jar
Hello JVM!
```

Fresh source is `module Main where / main :: IO () / main = putStrLn
"Hello JVM!"` (fixtures carry one SPDX header comment line above it;
run output is unaffected). Required runtime: exact stdout `Hello
JVM!` + LF (11 bytes), empty stderr, exit 0. The earlier cached
10-byte/no-LF Hello is NOT this acceptance.

## Agreed CLI (reversible routine choice, integrator-owned)

- `jvm-unknown-java25-ghc Main.hs` → `./Main.jar` (default); `-o OUT`
  overrides; `-O0`/`-O1` (default `-O1`); `--timeout S`; `--help`;
  `--version` (truthful: driver version + target id + java path).
- Exactly one existing `.hs` file; module/entry shape is decided by
  the pinned frontend and the recorded entry (real diagnostics on
  failure, never header guessing). Unknown options fail exit 2, never
  guess.
- Fresh compile every run via the pinned matching GHC frontend; only
  the validated boot-library cache is reused (per-file sha256 checked
  before use; a missing/changed doc refuses instead of substituting).
- Entry `Main.main` recorded at compile time (`--require-entry`);
  `runMainIO`, explicit Haskell stack, CAF/static init,
  Loader/Linker validation, shutdown all preserved (same qualified
  pipeline as `jar-hello`: frontend → `jstg2` → compiler →
  `AssembleExecutable` → `JarMain`).
- Atomic publish: a unique owned `<out>.staging-<token>/` dir on
  the output filesystem + rename only on success (no predictable
  `OUT.building`); a failed build leaves no partials and the
  previous artifact is preserved until the rename.
- Java 25 only (pinned Temurin 25 profile); other JDKs refused loudly.

## Agreed installed layout (integrator-owned)

`<prefix>/bin/jvm-unknown-java25-ghc`, `libexec/ghc-jvm/` (BUILD_ROOT
shape: `frontend/`, `jvm/`, `deps/`, `native/`, `licenses/`, plus the
`jstg2` validator package and the `ghc_jvm.py` shared driver),
`share/ghc-jvm/` (`bootlib.index.json` + `docs/` snapshot +
`validation-receipt.json`).
`GHC_JVM_HOME` overrides discovery for dev trees. Setup: `make
prepare-demo-stage`, then `make install-demo PREFIX=...` (PREFIX
outside the checkout). Qualification is a full 207-doc per-doc
`jstg2` validation minting an exact-bound receipt (ordered doc
hashes, profile, frontend, validator bytes, interpreter, dependency
closure), or reuse of a compatible snapshot that already carries a
valid receipt (re-checked per compile; the driver fully validates on
any doubt). A bare schema-1 index / hash-only carry can NEVER
authorize skipping validation, and install refuses without a
receipt. The prepared qualified frontend binary and library inputs
are reused as-is (verified, never rebuilt here); a fresh frontend
rebuild would be a new qualification, not this setup. `make
install-demo` pins the wrapper interpreter, ships the receipt/tool
records, and appends install provenance. Setup is QUALIFIED
(installs reproduce byte-identical drivers; `prepare-demo` full path
also builds). After setup, compile/run need no manual classpath,
entry, native properties, or `HELLO_*` variables (child envs pop
`PYTHONPATH`/`JAVA_HOME` to prove it). The jar runtime needs only
`java -jar` (no checkout/compiler install/boot cache/scratch).

## Lane ownership (delivered; shared paths integrator-owned)

- D — DRIVER (delivered: thin wrapper + `tests/e2e/test_demo_cli.py`
  6/6, then delegate-once fix):
  [scripts/jvm_unknown_java25_ghc.py](../scripts/jvm_unknown_java25_ghc.py).
- R — RESOURCES/bootlib index (delivered: snapshot tool +
  `tests/test_demo_bootlib_index.py` 12/12; real seed Main refused,
  real base doc validates):
  [scripts/demo_bootlib_index.py](../scripts/demo_bootlib_index.py).
- T — ACCEPTANCE (delivered + fixed: 11 legs, fixtures, this doc):
  [tests/e2e/test_source_to_jar_demo.py](../tests/e2e/test_source_to_jar_demo.py),
  fixtures under
  [tests/e2e/fixtures/source-to-jar-demo/](../tests/e2e/fixtures/source-to-jar-demo/).
  Legs skip loudly without the installed command; a skip is NOT
  acceptance. All `java -jar` runs sandboxed (profile-direct, owned
  TMPDIR/HOME/cwd-literal); every leg retains jar+sources pre-run.
- Shared (integrator-owned, delivered): `scripts/ghc_jvm.py`
  executable op (exact Java 25 gate, staging-dir publish, recorded
  JDK/validator discovery, opt-in pruning hook, default-off
  `--timings`), `Makefile` `prepare-demo`/`install-demo` +
  `DEMO_SNAPSHOT_FROM` resume, `jvm_sandbox` `env_extra` + profile
  `literals` seams, RTS `Reexec` default caps + owned-TMPDIR forward
  (`ReexecCheck` 88/88), `PrePruneValidate` (opt-in, Hello-only
  installed PASS 2026-10-16, Root exec50952 exit0).
- Pruning helper + tests intaken (Luna-owned) and installed-qualified
  on Hello only: 2 fresh-source compiles + 2 sandboxed copied-jar
  runs, exact 11B/empty/rc0 each, inputs stable
  (`tests/e2e/test_executable_metadata_pruning.py`,
  `out/prune-hello-20261016/outcome.json`). Matched-repack control
  13881484B vs pruned 12594063B = 1287421B / 9.274375852% saved
  (`size-comparison.json`); link bindings 55853->2013, static_defs
  34792->520; generated bytecode 3804533 compressed B unchanged; NO
  startup speedup established. Usage stays opt-in
  (`--prune-metadata`: full production validation first, then the
  metadata-only transform, atomic publish; default full exports
  unchanged) and never blocks the demo. No broad program or
  compatibility claim from this Hello case; absent exported names
  are not safe dead-code identifiers (later size work is
  instrument-first, Luna step3 proposal, not started).

## Acceptance legs (lane T)

01 fresh hello → installed compile → ONLY the jar copied elsewhere →
clean-env `java -jar`: exact 11B, empty stderr, rc 0. 02
changed-greeting recompile: the NEW jar is RUN, changed RUN OUTPUT
bytes asserted. 03a `-o` + spaces in paths (run asserted); 03b
program-args fixture (argv run asserted); 03c local-import fixture
(same-dir helper module, run asserted). 04a syntax error → nonzero rc
+ no final jar; 04b unknown option → rc 2; 04c failed fresh build →
no OUT/OUT.building/`*.staging-*`/partials/scratch; 04d failed
rebuild → previous artifact bytes preserved and still runnable. 05
two-launch cleanup (both `java -jar` runs under the deny profile
with owned TMPDIR/HOME; `pgrep -f <marker>` pattern-matched PIDs
over the unique per-run copied-jar filename, validated by a
positive control: an owned marker-carrying child is detected while
live, then terminated+reaped and gone; owned-dir inspection
post-exit + procgroup reaping execute; the sweep is OWED with
reason ONLY when pgrep itself is unusable; owned facts only are
logged, never the host table). 06
ACCEPTED-OUTER runtime independence (2026-10-16, Root window; no
rerun owed): archived aff21248 jar +
exact-byte relocated pinned Temurin (400 files/307977796B copied
unchanged outside Nix; no Nix refs/Mach-O deps) under explicit deny
ALL /nix/store reads — positive-control `cat` of an allowed pinned
file denied, proving the denial active — then plain relocated
`java -jar` exact 11B/empty-err/0 TWICE (21.893s + 16.436s wall;
not speedup comparisons). 3 owned groups/runtime dirs gone, no
extracted-asset/HOME residue, inputs stable, exit 0. Outcome
`/private/tmp/jvm-ghc-relocated-jdk-20261017-dd93m7a_/outcome.json`;
concise proof archived under `out/source-to-jar-demo-20261016`.
Scope: same pinned JDK bytes relocated ONLY — no alternate-JDK or
platform compatibility claim, no Java-driver migration completion.
(The nested-sandbox JDK crashed with HOME unset; owned HOME rides
the `jvm_sandbox.launch` `env_extra` seam; the leg keeps direct
launch; BLOCKED-ON-SHARED still recorded if the seam regresses.)
Child envs pop `PYTHONPATH`/`JAVA_HOME` to prove self-contained
install discovery (a leg failing for lack of ambient discovery is a
real BLOCKED-ON-SHARED finding). Full leg text lives in the test
module docstring.

- Every generated-program run is sandboxed: each leg's `java -jar`
  runs execute under the deny-default `jvm_sandbox` profile (the
  copied jar file + observed JDK readable, owned TMPDIR writable,
  owned cwd allowed as ITSELF only so getcwd works, owned HOME) via
  `run_child`, and leak assertions inspect the owned dirs after child
  exit; compiles, pgrep sweeps, and java probes stay on bare
  `procgroup`. Observed bound: wall timeout + process-group kill
  only, no RLIMIT_CPU (that stays leg 06's direct-`launch()` bound).
- Every leg retains its built jar + sources into the surviving case
  log immediately after compile (before any runtime step); work
  dirs are removed by cleanup even on failure, so without this a
  runtime failure deletes its own evidence.

## Demonstration (REAL output only; see staged delivery below)

Setup (qualified): from a prepared tree (`nix develop` with the
pinned JDK + Nix python on `PATH`, and a built `BUILD_ROOT`
carrying frontend + RTS/compiler jars), `make prepare-demo-stage
DEMO_SNAPSHOT_FROM=<accepted-snapshot-dir>` (reuses a compatible
207-doc snapshot already carrying a valid receipt —
copy-integrity only, library validation inherited; records the
`NIX_CC` tool dir automatically — no separate call needed) + `make
install-demo PREFIX=<outside-checkout>` (pins interpreter, ships
receipt/tools records, appends install provenance). This is
qualified staging from prepared inputs, NOT a fresh-checkout
bootstrap: it requires the accepted snapshot/receipt and a built
tree, and rebuilds nothing. The stage validator probe resolves the
selected `$(PYTHON)` to an absolute path before its sanitized-`PATH`
`import jsonschema` check, so the default `python3` keeps the
pinned Nix interpreter instead of macOS system python.

Compile (bare installed command, minimal env — install/bin, JDK/bin,
`/usr/bin`, `/bin` only; no `JAVA_HOME`/`PYTHONPATH`/Nix vars):

```sh
$ cat Main.hs
module Main where
main :: IO ()
main = putStrLn "Hello JVM!"
$ jvm-unknown-java25-ghc Main.hs
Compiling Main.hs
Linking Main.jar
```

Run (only the jar copied elsewhere):

```sh
$ java -jar Main.jar
Hello JVM!
```

Observed final capture (Root outer run, 2026-10-16): compile rc 0
(53.105 s), run rc 0 with exact `Hello JVM!` + LF (11 B), empty
stderr; install/suite/helper file sets and bytes UNCHANGED
(`stable_inputs`, added/removed/changed all empty); no owned
TMPDIR/HOME residue; source sha `c49df793…`, jar sha
`aff21248…` (13946729 bytes) — BYTE IDENTICAL to the full-11 Hello
jar, so the carried 11/11 functional pass stands. Prior strict-guard
exit 1 (9 `__pycache__` adds, each verified equal to a fresh compile
of bound source) was product-fixed (no cache writes) before this
capture; both records preserved. JDK Temurin 25.0.3, Darwin 25.5.0
arm64 (EARLYDEMO JDK25 Darwin arm64). Full profile/entry/manifest/
native/licenses in the staged `profile-and-packaging.json`.

Staged delivery (ignored `out/`, never committed):
`out/source-to-jar-demo-20261016/` — `Main.hs`, `Main.jar`,
`terminal.log`, `outcome.json`, `profile-and-packaging.json`,
`bindings-before/after.json`, `SHA256SUMS`. Screenshot BLOCKED
(terminal capture policy-denied); the PTY `terminal.log` is the
record. This is the EARLY DEMO claim only, not broad compatibility.
