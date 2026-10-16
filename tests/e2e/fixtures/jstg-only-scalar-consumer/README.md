<!-- SPDX-License-Identifier: Apache-2.0 -->
# Conservative JSTG-only scalar consumer control

Status: source-only regression preparation. All frontend, validation, compiler,
assembly, native and JVM execution claims are **UNRUN**. A skip is not acceptance.
This is the scalar consumer milestone of Goal 0024's
`SIMD-PRODUCER-QUAL-ADOPTED` scope; it makes no native-vector or transparency claim.

`Main.hs` imports the `NOINLINE` scalar `plusOne` and `greeting` string CAF from
`ScalarSupport.hs`, reads argv, prints the greeting and `plusOne (length args)`,
then echoes each argument. Both fresh modules must come from the marked producer
`ghc-jvm-frontend 0.1 (conservative-jstg-only)`.

Run under the outer heavy-job lease with the pinned environment already active:

```sh
export GHC_JVM_DEMO_CMD=/absolute/accepted-install/bin/jvm-unknown-java25-ghc
export GHC_JVM_FRONTEND_BIN=/absolute/bound-candidate/bin/ghc-jvm-frontend
export GHC_JVM_JSTG_SCALAR_NATIVE_GHC=/absolute/pinned-oracle/bin/ghc
python3 -B tests/e2e/test_jstg_only_scalar_consumer.py JstgOnlyScalarConsumer.test_O1
```

The outer caller must bind matching compiler/RTS/dependencies/native assets,
licenses, validated boot-library snapshot, candidate and pinned native GHC.
The install prefix is derived from `GHC_JVM_DEMO_CMD`; no historical install or
cached application is selected. For separately authorized O0 coverage, set
`GHC_JVM_JSTG_SCALAR_O0=1` and select `JstgOnlyScalarConsumer.test_O0`.

The test copies and checks both fixture sources on every invocation, runs the
candidate with `--jstg-only --jstg-out DIR -O1 -no-link -outputdir OWNEDDIR`,
validates fresh JSTG unconditionally, compiles it with all accepted library docs
using `ghcjvm.compiler.Main --require-entry`, and assembles via the existing
`AssembleExecutable` CLI. The accepted library receipt is checked against its
original installed frontend; it is not relabeled as candidate provenance.
An incompatible/missing receipt causes full validation. The compiler-recorded
entry must match the fresh GHC root and retain `runMainIO`; no entry identifier
is supplied to the compiler. The assembled manifest must select `JarMain`.

Native GHC compiles the same fresh sources and optimization level. Native and
`java -jar` runs use the maintained deny-default sandbox, owned cwd/TMPDIR/HOME,
no network, 60 CPU seconds and 120 wall seconds. JVM heap is 1 GiB with four
active processors. Frontend/compiler/assembler stages have 1800-second process
group timeouts. All `.hi`, `.o`, scratch and build outputs live in owned trees.

Exact outputs (exit 0, empty runtime stderr) are:

```text
# no arguments
jstg-only scalar
1
# arguments: alpha beta
jstg-only scalar
3
alpha
beta
```

The existing demo case log retains commands, output, tool hashes and profile
bindings, sources, JSTG, compiler entry, link manifests, executable/native
artifacts and sandbox profiles before work cleanup, including failure paths.
The first actual milestone remains the complete O1 scalar differential on one
bound candidate; runtime acceptance is owed to the outer supervised run.
