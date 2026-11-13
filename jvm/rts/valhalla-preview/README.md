# W15-4 Project Valhalla `value class` carrier prototype

Experimental carriers for the 2-lane `(Object owner, long offset)` `Addr#`
passing convention and unboxed multi-return tuples (`ValueAddr`,
`ValueWord2`), plus identity-class twins (`IdentityAddr`, `IdentityWord2`)
with byte-identical APIs and mirrored benchmark mains
(`ValueCarrierBench`, `IdentityCarrierBench`).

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
- `ValueCarrierBench.java`, `IdentityCarrierBench.java` — mirrored mains
  reporting `ns/op` and `bytes/op` (per-thread allocated bytes) for
  `addrBox` (box + bump chain), `word2Add` (loop-local tuple chain, the
  scalarization candidate), and `word2Escape` (field-stored tuple, the
  must-allocate control).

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
