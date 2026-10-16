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
`share/ghc-jvm/` (`bootlib.index.json` + `docs/` snapshot).
`GHC_JVM_HOME` overrides discovery for dev trees. Setup: `make
prepare-demo-stage` (qualified two ways: full build with per-doc
`jstg2` validation, or `DEMO_SNAPSHOT_FROM=` reuse of the accepted
204-doc snapshot with hash-integrity check only — validation
inherited, never repeated cosmetically; + native/licenses staging +
recorded validator path/JDK pins) then `make install-demo PREFIX=...`
(PREFIX outside the checkout; pins the wrapper interpreter, records
provenance). Setup is QUALIFIED (installs reproduce byte-identical
drivers; `prepare-demo` full path also builds). After setup,
compile/run need no manual classpath, entry, native properties, or
`HELLO_*` variables (child envs pop `PYTHONPATH`/`JAVA_HOME` to prove
it). The jar runtime needs only `java -jar` (no checkout/compiler
install/boot cache/scratch).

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
  (`ReexecCheck` 88/88), `PrePruneValidate` (opt-in, unqualified).
- Pruning helper + tests intaken (17/17); pruning stays opt-in and
  unqualified, never blocking the demo.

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
OWED-OUTER runtime independence under a deny profile with an owned
HOME (this JDK crashed with HOME unset; TMPDIR scoped to the
launch's private work dir) — the owned HOME rides the
`jvm_sandbox.launch` `env_extra` seam (HOME-only allowlist; the leg
still records BLOCKED-ON-SHARED if the seam ever regresses; Root
runs it outside the nested sandbox; the leg keeps its direct
launch).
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

## Demonstration (filled at qualification; REAL output only)

Proven so far (Root outer runs, real output): fresh-source compile
rc 0 with stdout exactly `Compiling Main.hs` / `Linking Main.jar`
(timed baseline 460.224 s: frontend 0.8, validator 417.5, compiler
29.8, assembly 11.6); SAME retained jar
(`run-only/Main.jar`, sha
`2eb27a26f68d0a6f127f671a68c9d489515fe8dca8188291f3b5632beec4c398`,
13929859 bytes) under the restricted profile: exact `Hello JVM!` +
LF (11 B), empty stderr, exit 0, 29.33 s; sandbox work removed,
PIDs absent. JDK: Temurin 25.0.3; host Darwin arm64 (EARLYDEMO JDK25
Darwin arm64). Status: first fresh-source Hello MILESTONE, NOT full
acceptance. Remaining: common-profile retained-JAR proof (cwd
literal fix, no recompile) + full 11-leg zero-skip suite + PTY
transcript. Screenshot BLOCKED (terminal capture policy-denied).
Runtime dynamic checks are refreshed at run time; nothing here
waives qualification.
