<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native single-source worker fixture

Status: source-only preparation. All installed-compile, JAR-execution,
and lowering-receipt claims are **UNRUN** from the preparing lane: a
skip is not acceptance (skip-is-not-acceptance). Runtime evidence is
owed to exactly one integration leased batch after the shared bridge
lands.

`Main.hs` is the SINGLE supplied source file: it defines its own
`NOINLINE` scalar worker `applySucc :: Int -> Int`
(`applySucc n = n + 1`) in `module Main`, and `main` prints
`applySucc 41`, so a correct build prints exactly `42\n`. There is
deliberately NO `import Worker` here (no lifted-wrapper import): the
bridge binds a worker sidecar ONLY to the exact supplied source file,
and the old imported-`Worker` route deliberately REFUSES worker
lowering, so the first functional milestone needs this fresh
single-file shape, compiled as `[cmd, "Main.hs"]` with
`--worker-lowering Main=<recorded identity>`.

Worker identity: the raw-worker precedent
(`main:ScalarSupport:$wplusOne:v`, `$w`-prefixed, ns `v`) shows a raw
worker does NOT carry the source-level name, so this lane does NOT
guess the new worker name: the test harness records
`TBD-AT-LEASED-COMPILE` until the integrator reads the exact worker
identity from the leased compile. The worker shape is gate-compatible
by construction (one `Int` argument, `+# 1` body, no free variables;
cf. the strict structural gate in
`native-hs/jstg-reader/Jstg/Gate.hs`), but gate passage itself is
proven only by the leased run, never by this note.

## Provenance and license (honest record)

- `Main.hs` follows the fresh originals discipline: it is a new
  single-file original written for this fixture (Apache-2.0, same as
  the surrounding `source-to-jar-demo` fixtures). No bytes were
  copied from oracle outputs, captured JSTG documents, or any other
  fixture; the `x +# 1` worker *concept* mirrors the existing
  `ScalarSupport.plusOne` fixture family (see
  `tests/e2e/fixtures/jstg-only-scalar-consumer/`).
- The Java `T1Program` `println(op(41L))` composition under
  `jvm/compiler/test/` is a test-harness helper, explicitly NOT the
  semantic substitute for this program: acceptance is only the
  installed-command JAR run through the compiler-recorded
  `META-INF/ghcjvm/entry.json` root identity and the RTS
  packaged-`main`/`runPackaged` path (`java -jar`), asserting exact
  `42\n`, empty stderr, and exit 0.

## Route ownership

The Haskell-lowered T1 worker path (Gate/Lowerer/Encoder through the
Codegen/assembly bridge into the packaged JAR) is integrator-owned
and shared. The test consumes it read-only via the installed
`jvm-unknown-java25-ghc` command in the leased batch (single source
with no sibling file, ONLY the jar copied elsewhere, deny-profile
sandboxed `java -jar`). If the lowering-receipt signal the bridge
must emit is absent — or the exact worker name is still
`TBD-AT-LEASED-COMPILE` — the lowering-attribution leg records
explicit `BLOCKED-ON-SHARED` naming the missing integrator-owned
piece: behavior output alone is never presented as lowered-path
evidence.
