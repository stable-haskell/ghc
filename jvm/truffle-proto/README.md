# W15-4 experimental GraalVM Truffle guest engine prototype

A clean, self-contained JSTG-subset guest bytecode/AST evaluation prototype
(`JstgGuestEngine.java` + `JstgGuestBench.java`, package `jstg.guest`)
structured around Truffle Bytecode-DSL / partial-evaluation principles:
frame-virtualized `VirtualClosure` / `PapVal` dispatch with per-site
polymorphic inline caches, long-specializing arithmetic nodes, a
loop-counted OSR tier-up (`CountedLoopNode`), and unfused-vs-fused
`map`/`foldl'` PAP-fusion benchmarks.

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
  `AddNode`/`MulNode` specialization, `CountedLoopNode` OSR), and program
  builders (`incClosure`, `addClosure`, `fibClosure`).
- `JstgGuestBench.java` — standalone main: correctness self-checks
  (`fib 25 == 75025`, closed-form sums, fused == unfused) plus
  `mapFoldUnfused` / `mapFoldFused` / `mapPapAdd10` / `foldRangeOsr`
  benchmarks reporting `ns/op`, `bytes/op`, and node counters.

## Run by hand (inside `nix develop`)

```sh
javac -d /tmp/truffle-out jvm/truffle-proto/*.java
java -cp /tmp/truffle-out jstg.guest.JstgGuestBench --n=200000
# With GraalVM 25 PEA (when installed):
"$GRAAL_HOME/bin/java" -XX:+UnlockExperimentalVMOptions \
  -Djdk.graal.PartialEscapeAnalysis=true \
  -cp /tmp/truffle-out jstg.guest.JstgGuestBench --n=200000
```
