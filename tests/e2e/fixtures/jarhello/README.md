# jarhello fixtures (Goal 0028 packaging queue 3)

Minimal Haskell programs + hand-built contract jar builders for the packaged
executable-jar E2E (`tests/e2e/test_jar_packaged_hello.py`). License of every
file in this directory: Apache-2.0 (SPDX headers in each source file).
Run book: `docs/packaged-hello.md`.

## Layout

- `hello/HelloMain.hs` — `putStr "Hello JVM!"`: EXACTLY 10 bytes on stdout,
  no newline, stderr empty, status 0.
- `echo/EchoMain.hs` — compiled-Haskell argv echo (`getArgs`, one line per
  arg). QUEUED: `getArgs` has no `getProgArgv`/program-args implementation
  in the RTS/compiler yet; acceptance runs after the integrator lands that
  seam. The driver keeps harness-level argv legs (below) green meanwhile.
- `echo/EchoArgs.java` — harness-level argv echo fixture (NOT the launcher):
  `Main-Class: jarhello.EchoArgs`, same line-per-arg stdout contract. Proves
  byte-exact argv delivery through `java -jar`; distinct from queued
  compiled-Haskell `getArgs` acceptance.
- `echo/ReexecEcho.java` — harness-level re-exec echo (NOT the launcher):
  first hop re-execs `java -jar <self>` with a marker, second hop echoes
  line-per-arg. Proves byte-exact argv across a re-exec hop at harness
  level only; the launcher's own chain stays a queued real-target leg.
- `isolation/EnvProbe.java` — harness-level env probe (NOT the launcher):
  prints `NAME=value` / `NAME=<UNSET>` per argv entry. Proves through the
  real child path that sanitized bindings do not leak into the packaged
  run's environment.
- `uncaught/UncaughtMain.hs` — `error "jar-uncaught-boom"`: TopHandler
  contract => status 1, stdout EMPTY, stderr exactly one
  `<prog>: Uncaught exception <display>\n` report (strict shape, no
  Java-crash markers, not trace-only; the payload text itself is NOT
  asserted). Exact bytes are RECORDED at integration, never invented:
  an optional `uncaught/EXPECTED.stderr` pin (absent until then) turns
  the shape assertion into an exact-bytes assertion (after RX-3
  `<prog>:` normalisation) when present.
- `exit7/Exit7Main.hs` — `exitWith (ExitFailure 7)` => status 7, both
  streams empty.
- `signalterm/SignalMain.hs` — `shutdownHaskellAndSignal SIGTERM` graceful
  (`fastExit=0`) => owned child dies WIFSIGNALED(SIGTERM), never 128+sig.
- `othermain/Other.hs` — `-main-is Other.start` variant: EXACTLY 12 bytes
  `Other start!`, discriminating declaring-module routing.
- `jar_builder.py` — hand-built contract-valid/invalid jar builders (zip),
  `validate_*` refusal-contract mirror, `repack_jar`/`truncate_jar`
  corruption derivations (keep launcher classes intact at integration),
  `flip_native_sha` schema-robust native tamper, and the `javac
  --release 25` harness-jar builders (`build_harness_echo_jar`,
  `build_harness_reexec_jar`, `build_harness_envprobe_jar`).
- `README.md` — this file.

No alias resource is modeled anywhere: the root link row is kind=function.

## Typecheck (feasible now; no heavy job)

One invocation per file (each `Main` is its own module). Pinned oracle
form (integration; Goal 0020 provenance) with fallback actually run here:

```sh
for f in \
  tests/e2e/fixtures/jarhello/hello/HelloMain.hs \
  tests/e2e/fixtures/jarhello/echo/EchoMain.hs \
  tests/e2e/fixtures/jarhello/uncaught/UncaughtMain.hs \
  tests/e2e/fixtures/jarhello/exit7/Exit7Main.hs \
  tests/e2e/fixtures/jarhello/signalterm/SignalMain.hs \
  tests/e2e/fixtures/jarhello/othermain/Other.hs; do
  ghc -fno-code -Wall "$f"   # pinned oracle GHC 9.14 at integration;
done                         # PATH GHC 9.8.4 actually run here
```

Result at authoring (2026-10-16, GHC 9.8.4): all six fixtures typecheck
clean with `-Wall`, zero warnings. (The retained partial set missed `IO`
imports under `NoImplicitPrelude` in four files; fixed minimally.)
Full NATIVE builds of these fixtures queue behind the heavy lane (not this
task): nothing here is linked or executed as Haskell until
`make jar-hello` exists.

## Build variants (integrator-owned `make jar-hello`)

- Default: `make jar-hello JAR_OUT=<path>` — Hello, `declaring_module Main`
  (root entry always the exact `:Main.main` Ident).
- Optimisation: `make jar-hello JAR_OUT=<path> OPT=O0` (resp. `OPT=O1`)
  when the target supports `OPT`; the driver parametrises O0/O1 and records
  OPT-support evidence (whether the two jars differ) in the per-case logs.
- `-main-is`: `make jar-hello JAR_OUT=<path> MAIN_IS=Other.start`
  (exact flag name owned by the integrator; the driver tries `MAIN_IS=`,
  then `MAIN-IS=`, verifies routing via the built jar's `entry.json`, and
  records the form that worked). Asserts the distinct 12-byte output plus
  `declaring_module Other` with the root entry kept at the exact
  `:Main.main` Ident in the built jar.
- Per-fixture programs (echo/uncaught/exit7/signalterm): same target with a
  fixture selector owned by the integrator (`FIXTURE=<name>` primary; a
  silently-ignored selector fails loudly via behavior mismatch). Until then
  the driver runs the Hello jar for layout legs and hand-built jars for
  negative/structure legs.

## entry.json contract (frozen, integrator-owned)

```json
{"schema":1,
 "entry":{"entity":"binding","unit":"main","module":":Main","ns":"v","name":"main"},
 "declaring_module":"Main",
 "io":true}
```

Full exact root Ident, NO `ord` key, NO `target` member; canonical
compact JSON bytes. `-main-is Other.start` changes `declaring_module`
ONLY (`Main` -> `Other`, NO colon prefix); the root entry Ident stays
the exact `:Main.main` root ALWAYS.

## native.json (fixture proposal; schema owned by the native slice)

Hand-built jars use `{"schema":1,"assets":[{"path":...,"sha256":...}]}` with
assets under `NATIVE/...`, pinned by the structural legs. The native slice
owns the exact schema: the driver's runtime native legs therefore tamper
generically (any sha-looking run flipped, any `NATIVE/` entry dropped) and
assert refusal-before-execution without hard-coding the shape.
