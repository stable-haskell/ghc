<!-- SPDX-License-Identifier: Apache-2.0 -->

Native source-to-JAR acceptance, BUILD slice. The three focused builds and
four actual API cases passed; standalone runtime acceptance remains queued.
Execution requires the serialized Root resource grant. Original files use
Apache-2.0 and Moritz Angermann,
zw3rk pte. ltd.

`SourceToJarLiveCheck.hs` imports the parent `SourceToJar` module read-only,
with `JarRequest`, `JarFailure`, `JarSuccess`, and `runSourceToJar` frozen at
parent signature-fix commit `65515db5` (module SHA256
`2ca94159e15bb4a096254cf28391a736b4705468b8b3b4a6081cf2f20b6bb7d1`).
It owns no compiler, assembler, launcher, resource-discovery fork, or shared
consumer. Compile against CURRENT parent module paths, including
`native-hs/native-driver`, never a copied implementation.

Arguments: actual install home, frozen C supervisor, pinned coreutils
sha256sum, `fixtures`, fresh owned output directory. This focused acceptance
binds the existing immutable 207-boot-document/217-digest install at
`/tmp/jvm-ghc-fp-20261017`; it invents no install
layout (compiler SHA256 prefix `3d67c45b`, RTS `292a`, frontend `830f`).
Every one of four calls hashes all 217 requested resources with the
established SHA tool through real C/capture. The pinned schema is hashed
before parsing. It exercises the actual Java-25 probe, pinned frontend,
native JSTG admission, compiler `--require-entry`, unchanged assembler, and
atomic JAR publication.

Four actual API cases:

1. Fresh `Hello.hs` copied as `Main.hs`, with spaces in source/output paths
   and a pre-existing unowned `<out>.stage/user-owned.bin`. The real product
   must succeed, record all 207 boot docs in index order followed by fresh
   Main JSTG, and preserve the unowned binary sentinel and directory.
2. Replace the source with `Changed.hs` and rebuild. New bytes must differ;
   runtime output, independently checked below, must change too.
3. Copy `Broken.hs` and build a fresh output. It must reach the real frontend
   and return `JarJSTG (FrontendFailed ... ProcExit 1)`, leave no final JAR or
   staging/atomic partial, and preserve unowned data.
4. Rebuild the successful output from broken source. The same stage-specific
   refusal must preserve previous bytes exactly; retain those bytes for a
   further copied-JAR runtime check.

The harness independently spells reference compiler/assembler argv instead
of asserting the implementation's command builders against themselves. Java
appears exactly once; boot documents, native assets, licenses and dependency
paths come from actual installed discovery. Only public output adjacency is
assumed for exclusive staging; private suffix choices are not an oracle.
All receipts, per-case elapsed times, SHA observations and FD baseline in 0..511
are recorded. Initial discovery obligations are preserved as initial state,
not promoted into production qualification by a functional JAR result.

`check_runtime.py` is TEST ONLY. It requires the already built hello, changed,
and preserved JARs plus two independently compiled native-GHC executables
from the exact Hello/Changed source bytes. It reuses the protected existing
`tests/e2e/fixtures/jarhello/jar_builder.py` manifest/entry IO checks and
license requirement read-only. Its older fixture native-index spelling is
inapplicable to production. `native_layout_check.py` independently checks
the frozen production `NativeAssets`/`JarAsm` mapping: metadata paths are
`native/<platform>/<file>`, ZIP entries are `NATIVE/` plus those paths.
It checks exact schema/fields, safe paths, roles, unique roles, nonempty
asset bytes and hashes. Seven closed positive/refusal fixtures cover that
contract; the protected fixture checker and its expectations stay unchanged.
It copies ONLY each JAR into a fresh location, then invokes plain
`JAVA -jar COPIED_JAR` from unrelated empty directories with fixed clean
HOME/TMPDIR/environment. No classpath, properties, flags, `HELLO_*`, compiler
install, source tree, cache or build scratch is made readable to the program.
The existing `jvm_sandbox.profile` allows only the copied JAR, exact pinned
relocated JDK, owned runtime work, cwd itself and established OS exceptions.
The unchanged qualified JDK is
`/private/tmp/jvm-ghc-relocated-jdk-20261017-dd93m7a_/jdk`, bound by the
existing `jdk-bindings.json` SHA256
`2c60f062c570036793e9e711ce87461f1bdf07d55615930e689de519646ddbae`.
All 402 records (400 regular-file sizes/modes/hashes and two exact symlink
targets) are checked before/after;
no new JDK copy occurs. The existing qualified profile's explicit
`(deny file-read* (subpath "/nix/store"))` rule is retained for every JAR
runtime, with its already qualified denial-control evidence. Build stages
still use the install-bound Nix JDK. Network and process fork remain denied. Native oracles use `native_inputs` and a
64-MiB Haskell heap bound.

Two native executions assert exact `Hello JVM!\n` (11 bytes) and
`Hello Again!\n` (13 bytes), empty stderr and exit 0. Four strict copied-JAR
runs compare those independently observed bytes and the literal requirement:
Hello twice consecutively, changed greeting, and the preserved failed-rebuild
product. No normalization occurs. All runtime children use the existing
supervisor's bounded owned process-group cleanup and complete-tree observer,
including observed reparented identities. Inspect owned TMPDIR/HOME after
exit; all extracted `ghcjvm-native-*` directories and unknown residue fail.
The existing narrow `hsperfdata_*` administrative exception is recorded.

Build only with pinned GHC 9.14, `-Wall -Werror -threaded -rtsopts`, existing
base/directory/filepath/unix/bytestring/text and parent helper modules. The
two oracle binaries use the same pinned GHC, exact fixture bytes, `-O1`,
`-rtsopts`, separate output directories, and no JVM implementation code.
Route pinned-wrapper diagnostics into each owned `-dumpdir` and use a
relative `-ddump-file-prefix`; never allow dump writes beside read-only source.
No new libraries, Java/C source, crypto implementation or downloads occur.
Preserve the proven full SDK environment and both Nix wrapper role flags.
Use strict deny-default build/runtime sandboxes, DEVNULL input, compile wall
120s/CPU60 and a Root-granted bounded build phase. Each API case has a 300s
local bound and actual stage tool limits120s/CPU60; an outer wall cap remains
mandatory. Each runtime leg is capped120s/CPU60, observed owned-tree RSS4GiB,
24 processes, 32MiB logs and live host/swap hard-stop policy. Keep complete
RED evidence and all owned inputs/results; never run without the grant.

Scope: actual source-to-JAR functionality through existing compiler/RTS/
assembler/JarMain and independent native outputs. It does not retire the Java
writer/assembler, qualify another toolchain profile, prove general validator
parity or boot-cache qualification, migrate pruning, or complete the installed
native CLI. The earlier six-case JSTG-only acceptance remains unchanged.
