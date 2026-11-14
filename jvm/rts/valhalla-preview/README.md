# W15-4 Project Valhalla `value class` carrier prototype
# W18-2b `--enable-preview` `value record` multi-return carriers

Experimental carriers for the 2-lane `(Object owner, long offset)` `Addr#`
passing convention and unboxed multi-return tuples (`ValueAddr`,
`ValueWord2`), plus identity-class twins (`IdentityAddr`, `IdentityWord2`)
with byte-identical APIs and mirrored benchmark mains
(`ValueCarrierBench`, `IdentityCarrierBench`).

W18-2b adds `value record` multi-return unboxed tuple carriers modelling
GHC unboxed tuple returns (`(# Int#, a #)`, `State# RealWorld -> (# State#
RealWorld, a #)`, `quotRem#`, `splitAt`, parser `(Result, Offset)`
returns) without writing back to `Fiber.w[]` / `Fiber.r[]`:
`ValueMultiReturn2(long w0, Object r0)` and `ValueMultiReturn3(long w0,
long w1, Object r0)` alongside identity `record` twins
(`IdentityMultiReturn2`, `IdentityMultiReturn3`), with `multiReturn2` /
`multiReturn3` loop-local scalarization loops and `multiReturn2Escape` /
`multiReturn3Escape` must-allocate controls mirrored in both benches.

## Empirical status (INV-TEST-002: facts, not forecasts)

- Standard JDK 25 (Temurin 25.0.3, the pinned toolchain) does **not**
  support `value class`: `javac --release 25 --enable-preview` rejects the
  declaration (`error: class, interface, ... expected`). Standard JDK 25
  ships JEP 519 (compact headers) and JEP 514/515 (Leyden AOT), while
  JEP 401 (value classes) targets Valhalla early-access builds only.
- The Wave 15 harness (`Wave15LeydenShardsValhallaTruffleCheck`) therefore
  probes `javac` live: it always compiles and runs the identity leg, and it
  compiles and runs the value leg **only** when the probe proves JEP 401 is
  present. A missing value leg is a reported observation, never a failure.

## Layout (isolated: outside `jvm/rts/src`, never in the RTS build)

- `ValueAddr.java`, `ValueWord2.java` — value-class carriers (preview only).
- `IdentityAddr.java`, `IdentityWord2.java` — identity twins (every JDK 25).
- `ValueMultiReturn2.java`, `ValueMultiReturn3.java` — W18-2b `value
  record` 2-lane/3-lane multi-return carriers (preview only).
- `IdentityMultiReturn2.java`, `IdentityMultiReturn3.java` — W18-2b
  identity `record` twins (every JDK 25).
- `ValueCarrierBench.java`, `IdentityCarrierBench.java` — mirrored mains
  reporting `ns/op` and `bytes/op` (per-thread allocated bytes) for
  `addrBox` (box + bump chain), `word2Add` (loop-local tuple chain, the
  scalarization candidate), `word2Escape` (field-stored tuple, the
  must-allocate control), `multiReturn2` / `multiReturn3` (loop-carried
  multi-return chains, the W18-2b scalarization candidates), and
  `multiReturn2Escape` / `multiReturn3Escape` (per-step escaping carriers,
  the must-allocate controls).

## Run by hand (inside `nix develop`)

```sh
# Identity leg (always works):
javac -d /tmp/valhalla-out jvm/rts/valhalla-preview/Identity*.java
java -cp /tmp/valhalla-out IdentityCarrierBench --iters=10000000

# Value leg (only on a JEP-401-enabled JDK):
javac --release 25 --enable-preview -d /tmp/valhalla-out \
  jvm/rts/valhalla-preview/Value*.java
java --enable-preview -cp /tmp/valhalla-out ValueCarrierBench
```

## W18-2b multi-return runs (same commands: `Identity*.java` / `Value*.java`
globs now include the `MultiReturn2`/`MultiReturn3` carriers)

The W18-2b harness
(`jvm/rts/test/ghcjvm/rts/Wave18TrufflePeAndValhallaMultiReturnCheck.java`)
compiles `IdentityCarrierBench` + `IdentityAddr` + `IdentityWord2` +
`IdentityMultiReturn2` + `IdentityMultiReturn3` on every JDK 25, probes
`javac --release 25 --enable-preview` for both `value class` and `value
record` (JEP 401), and compiles `ValueCarrierBench` + `ValueAddr` +
`ValueWord2` + `ValueMultiReturn2` + `ValueMultiReturn3` only when both
probes pass, checking exact `acc` parity (`multiReturn2 == iters`,
`multiReturn3 == 2*iters`, escapes `== iters*(iters-1)/2`) plus `ns/op`
and `bytes/op` on Temurin 25 and GraalVM 25 when present.

## Standalone vs co-compiled bench shape (Wave 15 compatibility)

The multi-return timed loops live in the carrier classes as direct
(non-reflective) code (`IdentityMultiReturn2.benchAll`,
`IdentityMultiReturn3.benchAll`, and the `Value*` twins). The bench mains
invoke them reflectively (`Class.forName(...).getMethod("benchAll",
long.class)`), one call per carrier outside the timed regions, and print a
`note multiReturn skipped (...)` line when the carriers are absent. So the
benches compile standalone with only the 3 legacy files (the Wave 15
harness shape, which then runs just the legacy loops) and exercise the
real carriers whenever they are co-compiled (the Wave 18 shape), without
any reflective overhead inside the measured loops.
