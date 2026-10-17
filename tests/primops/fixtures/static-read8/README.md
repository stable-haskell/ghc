# Static one-byte Addr reads

All files here and `jvm/rts/test/ghcjvm/rts/StaticRead8Check.java` are original
zw3rk work, Copyright 2026 zw3rk pte. ltd., licensed Apache-2.0. No upstream
Haskell source was copied. `Main.stdout` is a fixed expected value table;
native qualification of this fresh source is still owed.

`Main.hs` reads the exact static payload `00 7f 80 ff` through all seven
registered one-byte read/index operations sharing `Addr.readInt8Off`. It prints
each value independently, including signed `80 -> -128`, `ff -> -1`, unsigned
`80 -> 128`, `ff -> 255`, shifted bases, and the synthetic NUL at payload length.
Base 2 with offset -1 must read byte 1 (`127` through all seven operations):
the combined address is in-span even though the offset alone is negative.
The payload itself remains four bytes. `NOINLINE observe` takes address/index
parameters so the real operations remain observable at `-O0` and `-O1`.

The direct RTS check covers bounds, checked-add overflow (including a wrap
that would otherwise become valid offset zero), defensive input/output copies,
static writes, PURE/MANAGED refusal, and existing NATIVE open/closed behavior.
The emitter probe follows `ReadWord8EmitRun.java`'s classfile/hidden-class
pattern and invokes all seven actual `Primops.Spec` emitters with relocated
result slots. There are 37 carrier checks and 70 emitter checks. Wider loads,
atomics, new native lifetime semantics and `indexCharOffAddr#` are outside this
regression.

The failing-first observation is unchanged upstream `cgrun020`, pinned GHC
source revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`, store
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`,
`testsuite/tests/codeGen/should_run/cgrun020.hs` SHA-256
`eeca4bcda6fb1ec2fb20f62f5e2429bd20829fbac0b01c1e9d957df156179840`.
Its independent `.stdout` is exactly `-1\n`, SHA-256
`ee3aa64bb94a50845d5024cd4bd20202a4567aed5cd5328c0d97e9920775fc28`.
Upstream license is that store's `LICENSE:1-12` (GHC BSD-style license).
The 2026-10-17 native-first subset-A run passed natively and compiled a fresh
installed JAR, then strict copied `java -jar` returned 4, stdout empty, with
this line twice on stderr:

```text
ghc-jvm: fault: java.lang.IllegalStateException: REFUSED: readInt8OffAddr# on a static Addr# byte region
```

Original stopped attempt outcome SHA-256 is
`a370a8bef1958b3c3023c0887d5e7313669595bd1db906e552e99592e12be077`;
that observer stop is distinct from the actual runtime RED, outcome SHA-256
`b62c1d821d6a55376521253366904be4752b614e2b016ce05ba6b22262b26fba`,
at `/private/tmp/jvm-ghc-normal5-subset-a-retry1-20261017-pgismafn/outcome.json`.
The RED used compiler `3d67c45bf681f3188b7a80a45a35eeec8015ac8370f46c59b68e9448ab75581f`
and RTS `292a67514a51f2c348922bf37ec21d28e6afcdcbfb3ec9b10c995697afb0ef34`.
These records and the independent oracle are preserved, not rewritten here.

Pure controls and honest missing-selector skips:

```sh
python3 -B tests/primops/test_static_read8_offaddr.py -v
```

Leased execution uses the same test entry point, with explicit selectors:

- `GHC_JVM_EXEC_NATIVE_GHC`: pinned native GHC 9.14 oracle; the existing route
  checks its exact binary hash.
- `GHC_JVM_EXEC_INSTALL_HOME`: candidate installed target-prefixed compiler.
  The candidate must contain the integrated static-read fix; the old immutable
  prefix is expected to retain the failing-first refusal.
- `GHC_JVM_STATIC_READ8_RTS_JAR`, `GHC_JVM_STATIC_READ8_COMPILER_JAR`:
  explicitly bound candidate artifacts for the two Java probes.
- `JAVA_HOME`: pinned JDK25, including `javac`.
- `GHC_JVM_STATIC_READ8_RESULTDIR`: owned persistent evidence directory.

There is no auto-build, download, stale artifact fallback, or model substituted
for native execution. Missing selectors SKIP loudly; present invalid inputs
fail. The parent serial controller binds all sources/tools/artifacts, applies
the established strict compile profiles, and supervises the whole process tree
under the existing host caps. Compile phases have a 180-second cap. Generated
native/Java programs run in `jvm_sandbox`, with network/fork denied, owned HOME,
120-second wall and 60-second CPU caps. Fresh native and installed source
compiles run independently at both optimization levels. Only the resulting JAR
is copied for a plain sandboxed `java -jar`, compared byte-for-byte to native
and `Main.stdout`. Inputs, command argv, full bounded stdout/stderr, artifact
hashes and after-bindings are retained in the selected results directory.

Status when authored: source and pure controls only. Java compilation, carrier
and emitter execution, fresh frontend export, native oracle and JVM `-O0/-O1`
differentials are **UNRUN** pending a fresh serial grant and candidate artifacts.
