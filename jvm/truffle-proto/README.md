# W15-4 experimental GraalVM Truffle guest engine prototype
# W18-2b opt-in GraalVM Truffle PE specialization tier for `eff/*` kernels

A clean, self-contained JSTG-subset guest bytecode/AST evaluation prototype
(`JstgGuestEngine.java` + `JstgGuestBench.java`, package `jstg.guest`)
structured around Truffle Bytecode-DSL / partial-evaluation principles:
frame-virtualized `VirtualClosure` / `PapVal` dispatch with per-site
polymorphic inline caches, long-specializing arithmetic nodes, a
loop-counted OSR tier-up (`CountedLoopNode`), and unfused-vs-fused
`map`/`foldl'` PAP-fusion benchmarks.

W18-2b adds an opt-in PE specialization tier modelling the nofib
`real/eff/*` (`eff/S`, `eff/FS`, `eff/VS`, `eff/CS`, `eff/CSD`)
effect-handler / delimited-continuation + state-passing monadic bind
(`>>=`) dispatch loop: inline PIC (`AppNode` 4-shape unrolled chain,
the `@ExplodeLoop` shape) and a monomorphic `DirectCallNode` ideal
(`@CompilationFinal` target shape) with a reflective
`TruffleHints.transferToInterpreterAndInvalidate()` uncommon-trap hook
that forwards to real `CompilerDirectives` when Truffle jars are present
and is a no-op otherwise, plus `HandlerFrame`-virtualized freer loops.

## Status (INV-TEST-002: facts, not forecasts)

- Pure Java, zero dependencies: no Truffle jars, no unpinned Maven
  downloads (per `AGENTS.md`). It *models* the Bytecode-DSL shape
  (executable nodes, inline caches, tier-up counters) without claiming to
  be Truffle or to control the JIT.
- Runs on Temurin 25 (HotSpot C2) and on GraalVM 25 with partial escape
  analysis (`-XX:+UnlockExperimentalVMOptions
  -Djdk.graal.PartialEscapeAnalysis=true`); the bench prints the exact VM
  tag (`vm=...`) alongside every metric, and the Wave 15 harness reports
  which VM ran. GraalVM presence is detected, never assumed: when
  `GRAAL_HOME`/`/tmp/graalvm-25` is absent the harness runs Temurin 25
  and labels it.

## Layout (isolated: outside `jvm/rts/src`, never in the RTS build)

- `JstgGuestEngine.java` — values (`W`, `VirtualClosure`, `PapVal`,
  `ListVal`), virtual frames, Truffle-shaped nodes (`AppNode` PIC,
  `AddNode`/`MulNode` specialization, `CountedLoopNode` OSR), program
  builders (`incClosure`, `addClosure`, `fibClosure`), and the W18-2b PE
  tier (`TruffleHints` reflective bridge, `DirectCallNode` monomorphic
  ideal, `HandlerFrame`, `effStateLoop`/`effStateLoopMega` state bind
  loops, `effFreerReader`/`effFreerReaderMega` freer-handler loops).
- `JstgGuestBench.java` — standalone main: correctness self-checks
  (`fib 25 == 75025`, closed-form sums, fused == unfused, plus the
  `effState`/`effFreer` closed forms and specialized-vs-mega parity) plus
  `mapFoldUnfused` / `mapFoldFused` / `mapPapAdd10` / `foldRangeOsr` and
  `effStateLoop` / `effStateLoopMega` / `effFreerReader` /
  `effFreerReaderMega` benchmarks reporting `ns/op`, `bytes/op`, node
  counters, and an `eff-reduction` allocation-reduction line.

## Run by hand (inside `nix develop`)

```sh
javac -d /tmp/truffle-out jvm/truffle-proto/*.java
java -cp /tmp/truffle-out jstg.guest.JstgGuestBench --n=200000
# With GraalVM 25 PEA (when installed):
"$GRAAL_HOME/bin/java" -XX:+UnlockExperimentalVMOptions \
  -Djdk.graal.PartialEscapeAnalysis=true \
  -cp /tmp/truffle-out jstg.guest.JstgGuestBench --n=200000
```
