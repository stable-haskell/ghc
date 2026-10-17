<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native lowered-worker program fixture

Status: source-only preparation. All installed-compile, JAR-execution,
and lowering-receipt claims are **UNRUN** from the preparing lane: a
skip is not acceptance. Runtime evidence is owed to exactly one
integration leased batch after the shared bridge lands.

`Worker.hs` defines a fresh `NOINLINE` scalar worker `applySucc ::
Int -> Int` (`applySucc n = n + 1`); `Main.hs` prints
`applySucc 41`, so a correct build prints exactly `42\n`. The worker
shape is gate-compatible by construction (one `Int` argument, `+# 1`
body, no free variables; cf. the strict structural gate in
`native-hs/jstg-reader/Jstg/Gate.hs`), but gate passage itself is
proven only by the leased run, never by this note.

## Provenance and license (honest record)

- Both files are fresh originals written for this fixture
  (Apache-2.0, same as the surrounding `source-to-jar-demo`
  fixtures). No bytes were copied from oracle outputs, captured JSTG
  documents, or any other fixture.
- The `x +# 1` worker *concept* mirrors the existing
  `ScalarSupport.plusOne` fixture family (see
  `tests/e2e/fixtures/jstg-only-scalar-consumer/`); all module,
  binding, and worker names here (`Worker`, `applySucc`) are new.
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
`jvm-unknown-java25-ghc` command in the leased batch, exactly like
the `localimport` leg of `test_source_to_jar_demo.py` (two sources
beside each other, `[cmd, "Main.hs"]`, ONLY the jar copied
elsewhere, deny-profile sandboxed `java -jar`). If the
lowering-receipt signal the bridge must emit is absent, the
lowering-attribution leg records explicit `BLOCKED-ON-SHARED`
naming the missing integrator-owned receipt — behavior output alone
is never presented as lowered-path evidence.
