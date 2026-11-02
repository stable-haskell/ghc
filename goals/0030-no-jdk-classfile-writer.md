<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0030 — Native Compiler with No Python or JDK/JVM Dependency (noJDK)

- **Status:** complete
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** the shared typed emission contract and retained API reference writer from Goal 0029; the selected pinned runtime ABI, corpus and native oracle
- **Phase:** independent bytecode emission and future bootstrap work
- **Blocking dependency:** satisfied by Goal 0029's shared typed emission contract (`native-hs/plan-model/FinishedMethod.hs` / `ModuleEnvelope.hs`) and runnable Class-File API reference writer (`jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java`), qualified across the finite Goal 0029 baseline (`16b5bdf37`, five installed-native results: fresh `Hello JVM!` 11B, installed `--prune` fresh/changed-source, practical no-Python `--prune` 9/9, parked-input 10B DATA-before-EOF, two-module STM 70B 11/11).

## Context

A classfile is a specified byte stream. A Haskell program can encode it
without calling Java or the Class-File API. Existing Haskell assemblers show
this route is possible; their present suitability for this backend is unproven.

The operator requires keeping the minimal Class-File API path as a permanent
reference for validation. The two writers should consume the same typed JVM
emission representation, while independently constructing classfile bytes.

The operator clarified the intended outcome on 2026-10-17: the native host
`jvm-unknown-java25-ghc` compiler must produce an executable application JAR on
a compilation host with neither Python nor a JDK/JVM installed. This is a
compiler execution/deployment requirement, not merely avoidance of the
Class-File API. Java 25 names the application target. The emitted application
runs on a separate host with the declared compatible JRE/JVM.

Building the compiler distribution or Java RTS/support assets and running
reference/verifier qualification may still use the pinned JDK, `javac` and
Java build tools in development, as native components may use `$CC`. These
are declared asset-build dependencies, not dependencies of ordinary installed
Haskell compilation. The deployed native compiler consumes bundled or
installed prebuilt, pinned target runtime/library artifacts as ordinary data;
it must not require Python, installed Java tooling, a JVM library, or Java
execution to compile and package the application. A future JVM-hosted compiler
is a separate execution profile and does not satisfy this goal.

## Objective

Deliver an end-to-end native compiler route from Haskell source, through the
pinned native GHC frontend and Haskell backend, to application classfiles/JARs
that run with the selected JRE and target RTS. The compiler's execution and
packaging path has no dependency on Python, a JDK, JVM, Java helper, Java FFI
or Class-File API. Qualify its independent Haskell writer against the retained
API writer, JVM verifier and independent native-GHC semantic oracles.

## Required outcomes

- Encode the selected classfile version, constant pool, fields, methods,
  descriptors, attributes and instructions correctly.
- Resolve labels and instruction widths, including wide operands, branch
  distances and switch padding; calculate max-stack/max-local requirements.
- Produce valid StackMapTable frames, including exception edges, reference
  merges, category-two values and uninitialized-object states where required.
- Preserve the runtime ABI, semantic safe points, control-flow conventions,
  class/method splitting limits and truthful compatibility metadata.
- Write deterministic artifacts and keep the API reference writer selectable.
- Native source compilation, class-hierarchy resolution, classfile emission
  and application packaging work without Python, Java executables or libjvm.
  This includes installed resource discovery, production validation,
  boot-library validation-reuse checks and supported pruning operations.
  Native archive construction must not invoke the JDK `jar` tool. Any required
  target runtime/library metadata is bundled or supplied as declared, pinned
  data; do not discover it from an installed JDK/JRE.
- Assemble standalone executable JARs with the required generated classes,
  compiler-recorded entry and link metadata, RTS classes, Java dependencies,
  platform-native assets and licenses. Preserve automatic native loading,
  integrity/lifetime safeguards, launcher options, `runMainIO`, explicit
  Haskell stacks, CAF initialization, Loader/Linker checks and shutdown.
- Declare unsupported inputs explicitly; do not reduce classfile version,
  disable verification, omit required frames or alter expectations to pass.

## Implementation sequence

1. Inventory the instructions, attributes and class-hierarchy information
   actually required by the current backend and selected target profile.
2. Evaluate a pinned existing Haskell writer or implement the required subset.
   Record licenses and concrete capability gaps before adoption. Existing
   candidates include codec-jvm and h2jvm; neither is qualified by this goal.
3. Emit one real compiled Haskell arithmetic example through both writers.
   Parse, verify and execute both artifacts against unchanged expected output.
4. Extend through the complete bound backend corpus, including branches,
   exception handlers, closures and explicit-stack control flow.
5. Complete native archive assembly and installed source-driver integration
   using the prebuilt target assets. Exercise the full fresh source-to-JAR
   route without Python or Java on the compilation host.
6. Add meaningful writer-negative and boundary controls, then perform the
   relevant integrated writer qualification on one assembled batch.

## Acceptance criteria

1. The native writer emits the complete bound compiler corpus using the same
   target profile and runtime ABI as the API path. Focused examples do not
   establish completion of the full corpus.
2. The deployed native compiler accepts fresh Haskell source and produces a
   standalone executable JAR in a restricted compilation environment with no
   Python, JDK or JVM installation: no Python or Java/javac/helper execution,
   Python runtime or libjvm linkage/loading, Java FFI, Class-File API, or
   installed-Java metadata discovery. Record exact allowed inputs,
   executable/library dependencies, filesystem access and owned process
   evidence; PATH removal alone is insufficient. The prepared distribution
   includes its declared native compiler dependencies and prebuilt target
   assets. No bundled Python interpreter or JVM may satisfy this criterion.
3. Compile a fresh `Main.hs` containing `main = putStrLn "Hello JVM!"` with
   `jvm-unknown-java25-ghc Main.hs`. Copy only `Main.jar` to an unrelated
   directory on a host with the selected compatible JVM and run
   `java -jar Main.jar`: require exact stdout `Hello JVM!\n`, empty stderr
   and exit 0. The JAR needs no compiler, native GHC, checkout, Nix store,
   compiler resource cache, historical temporary files, custom classpath or
   manual native-library properties. Recompile a changed greeting to prove
   fresh source use. A JVM-hosted compiler is a separate future profile.
4. Both writers' outputs pass the pinned JVM verifier and the original native
   differential checks for supported programs, including actual Haskell IO
   and scheduling cases already qualified by the selected baseline.
5. Compare decoded class structure and control flow, symbolic constants,
   method/field descriptors, exception regions and frame validity. Exact byte
   identity between writers is not inherently required; reference byte goldens
   stay unchanged, and any comparison equivalence policy is fixed before
   observing failures. Behavioral equality alone does not prove writer validity.
6. Writer controls reject or expose invalid descriptors, unresolved labels,
   incompatible frame merges, malformed exception ranges and exceeded classfile
   limits. Retain each defect's original reproducer.
7. Repeated emission is deterministic within each writer. Artifact hashes and
   import bindings describe the actual selected outputs; stale mixtures refuse.
8. The Class-File API writer, parsing/verification checks and independent
   native oracle remain maintained and runnable after this goal completes.

## Tests and protected surfaces

Reuse existing compiler, classfile, negative JSTG, regression and native-GHC
differential suites without weakening them. Add focused writer boundary cases
and resource/cleanup checks. Writer-to-writer agreement is not sufficient when
both share lowering logic: native oracles and independently specified verifier
requirements remain necessary. Review consequential writer/ABI risks on the
integrated candidate without repeated whole-history qualification.

## Non-goals

- Removing the JVM/JRE requirement from a JVM-hosted compiler or applications.
- Removing the API reference backend, Java RTS or JDK-based test infrastructure.
- Removing Python from development tooling or independent test oracles, or
  forbidding JDK/`javac` use when explicitly building Java RTS/support assets.
- Implementing every optional JVM feature unrelated to the selected backend.
- Changing Haskell semantics, independent oracles, compatibility thresholds,
  source pins, the explicit-stack ABI or accepted reachability/FFI invariants.
- Claiming compilation speed or memory improvements without instrumented measurements.
- Activating this work ahead of the main thread's current functional milestones.

## Resources and ownership

Use current project hard resource limits, bounded generated-program execution,
restricted filesystem access, no network and owned cleanup. Keep one heavy job,
one integration owner and at most six disjoint writers within actual capacity.
Investigate after two failures at the same blocker. No push is authorized.

## Phase 5 slice record — Steps 1–3 (2026-11-01)

Step 1 (Instruction, Attribute, and Hierarchy Inventory). The writer
consumes exactly the `FinishedOp` vocabulary of
`native-hs/plan-model/FinishedMethod.hs` (loads/stores, `ldc_int`/
`ldc_long`, the frozen `Fiber` field triple, `checkcast`, the six array
ops, `new` plus the three bounded guest-array allocations, `dup`/
`pop`/`pop2`, the three invoke forms, the int/long/FP arithmetic and
comparison ops, `ifne`/`ifeq`/`iflt`/`goto`/`label`, `ireturn`/
`areturn`/`return`). The emitted class mirrors the
`ghcjvm/rts/Code` subclass structure of `ModuleCodeWriter.java`:
`ACC_PUBLIC | ACC_FINAL | ACC_SUPER` (`0x0031`), superclass
`ghcjvm/rts/Code`, private final fields `infos`/`imports`/`statics`/
`cons` (`[Lghcjvm/rts/Info;`, `[Lghcjvm/rts/Info;`,
`[Ljava/lang/Object;`, `[Lghcjvm/rts/Info;`), constructor
`([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V` (super
`<init>()V`, table stores, `Info[N]` allocation, per-entry
`Info.block` / `Info.blockWithFormal` / `Info.thunkBlock` population),
`info(I)Lghcjvm/rts/Info;` (direct `infos` index read),
`run(ILghcjvm/rts/Fiber;)I` (`tableswitch` dispatch plus the
`Fiber.fault("no block with this label")` default arm), and private
`b<N>(Lghcjvm/rts/Fiber;)I` workers replaying the `FinishedOp` stream.
Target is Java 25 (`major_version = 69`, `minor_version = 0`), so every
method with branches carries a valid `StackMapTable` alongside `Code`.

Step 2 (Writer Evaluation & Decision). External candidates `codec-jvm`
and `h2jvm` are unpinned and have no Java 25 (`v69`) `StackMapTable`
plus `FinishedMethod` integration; neither is adopted. The slice
implements a self-contained, deterministic pure-Haskell binary
classfile writer (`native-hs/classfile-writer/ClassFileWriter.hs`,
module `ClassFileWriter`, `Apache-2.0`) using only the pinned GHC 9.14
boot packages (`base`, `bytestring`, `containers`); no `java`,
`javac`, or `java.lang.classfile` is invoked. Verified source values
the writer pins: `Abi.RETURN = 2` (not 1), `Abi.FUNCTION = 1` /
`RETURN_POINT = 2`, `Info.blockWithFormal` for every non-thunk entry,
`Fiber.fault(Ljava/lang/String;)I` as the run-default tail. Slice
notes: worker stores refuse slots `< 2` (slots 0/1 are the read-only
receiver/`Fiber` and stay loadable, matching the RTS bank windows);
method flags follow the task slice (`info`/`run` `PUBLIC|FINAL`,
workers `PRIVATE|FINAL`) while the reference writer uses plain
`PUBLIC`/`PRIVATE`; `Info` entry names travel verbatim from
`MethodInfo` (no public-entry renaming in this slice).

Step 3 (first runnable slice) is `ClassFileWriterCheck.hs`: a real
adapter-built arithmetic `FinishedMethod` (`(w0 + w1) * 3 - 7`,
`RETURN = 2`) plus a branching method, binary structure verification,
determinism, six negative writer controls, and a `--emit-arithmetic-dir`
CLI mode writing `hs/main/ArithSample.class` for a JVM harness.
Independent JVM evidence (2026-11-01, Temurin 25.0.3, real RTS): the
emitted class passes `ClassFile` verification, constructs with
`(new Info[0], new Object[0], new Info[0])`, and executes exactly —
`run(0)` returns `RETURN` with `(w0+w1)*3-7` on five rows including
`Long` wraparound edges, `run(1)` returns the equality probe on four
rows, `info(0/1).kind` is `FUNCTION`. The verifier caught three
writer opcode defects during the slice (`lastore`, `iload_1`,
dispatcher `aload_2`); all are fixed and pinned by byte assertions.

Step 4 (senior-review hardening, 2026-11-01). Fable review findings on
the writer are fixed and pinned: strict JVMS §4.3.2/§4.3.3 descriptor
parsing (array arguments counted exactly, exact reference returns into
frames, `aload` replays the recorded slot type), `setLocal` preserving
higher locals with split-wide clobbering, `newarray`/`anewarray` with
no stack pop and exact array types, Modified UTF-8 (§4.4.7, NUL and
surrogate halves), `<init>` substitution with no silent `Top` on
unresolved offsets, `u2`/`code_length`/`ldc`-range/thunk-arity/infos
refusals, offset-0 branch frames with terminal `goto` and no
unreachable code. `ClassFileWriterCheck` pins each fix; a second
`hs/main/RichSample.class` exercises `newarray`, `new`+`<init>` across
a label, local preservation across a label, an offset-0 loop, and a
Modified UTF-8 info name. `make native-classfile-writer-check` runs
the pure-Haskell check plus
`NativeClassFileWriterJvmCheck.java`, which `ClassFile.verify`s both
classes and executes the terminating `run` arms on a real `Fiber`.

## Completion record

Steps 1–9 are implemented and qualified in pure Haskell with no
Python, JDK/JVM, Java helper, or Class-File API on the compilation
host: `ClassFileWriter.hs` (deterministic Java 25 classfiles with
valid `StackMapTable` frames), `JarWriter.hs` (deterministic `STORED`
archives plus raw `STORED`/`DEFLATED` splicing), `EnvelopePackager.hs`
(finished-envelope to class/link/entry rows through the canonical
`LinkMetadata` codec), `ExecutableJarAssembler.hs` (standalone
executables from the pinned boot archive, RTS classes, `bcprov`,
native assets and licenses), and `PureSourceToJar.hs` (fresh
`Main.hs` through the pinned frontend to a standalone executable
JAR). `ClassFileWriterCheck.hs` plus `NativeClassFileWriterJvmCheck.java`
qualify every step on the real RTS and JVM, including the fresh and
changed-greeting source-to-JAR executables. Per-step evidence lives
in the Step records below; remaining unsupported inputs refuse
explicitly and no test, oracle, threshold, or compatibility
classification was weakened.

## References

- [Goal 0029 — Haskell backend with a minimal Class-File API dependency](./0029-minimal-jdk-haskell-backend.md)
- https://docs.oracle.com/javase/specs/jvms/se25/html/jvms-4.html
- https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/classfile/package-summary.html
- https://github.com/rahulmutt/codec-jvm
- https://github.com/ElaraLang/h2jvm

## Step 4 record — Full module `ClassFileWriter.hs` (2026-11-02)

`ClassFileWriter.hs` now emits full module `Code` subclasses with
`ModuleCodeSpec` / `writeModuleCodeClass` (`writeCodeClass` is kept as
the empty-tables wrapper), with feature parity against
`ModuleCodeWriter.java:3194-3380` and `BodyLiteralPoolEmitter.java`:

- `mcsPublicInfoNames` renames each mapped non-`ReturnPoint` placed
  info index to its canonical runtime name (`Main.main`,
  `Main.helper#1`); unmapped and `ReturnPoint` positions keep `miName`.
  Unknown indices and empty names refuse.
- `mcsBodyLiterals` refuses non-dense or duplicated payloads; a
  non-empty pool gains the `PRIVATE | FINAL` `bodyLiterals` field
  populated in `<init>` with the exact emitter byte sequence
  (`aload_0`, `ldc N`, `anewarray`, per-literal `dup`/`ldc`/`newarray`
  byte fill, `Addr.staticBytes`, `aastore`, `putfield`).
- `mcsCafs` validates each slot (non-negative statics index, non-empty
  key, info index declared `Thunk`, unique indices and keys) and emits
  the exact `CafRegistry.RUNTIME.putIfAbsent` sequence after the
  `infos` store. `<init>` `max_stack` is 13 on the module sample
  (entries peak above the literal depth 8 and CAF depth 6).
- Factory selection follows the reference: `Thunk` takes
  `thunkBlock`, `Function`/`ReturnPoint` take `blockWithFormal`,
  other kinds take `block`. All prior no-tables legs (field layout,
  descriptors, flags, max_locals, JVM execution) pass unchanged.

Pinned in `ClassFileWriterCheck.hs` (positive structure pins plus 11
module negative legs, empty-tables-keeps-four-fields leg, module
determinism) and `--emit-arithmetic-dir` (new
`hs/main/ModuleSample.class`). `NativeClassFileWriterJvmCheck.java`
verifies all three classes, instantiates the module with one statics
slot, pins `info(0).name == "Main.main"`,
`info(1).name == "Main.helper#1"`, `info(2).kind == THUNK`,
`statics[0]` as the `Main.caf0`-registered `Thunk`, the two `Addr`
payload bytes, and executes `run(0)`.

Evidence (2026-11-02, one job, `nix develop --offline -c`):
`make native-classfile-writer-check-build` `-Wall -Werror` clean;
`make native-classfile-writer-check` PASS —
`ClassFileWriterCheck: focused checks passed`, three classes written,
`ok arith verify-and-execute over five rows plus four equality rows`,
`ok rich verify-and-execute over the newobj, keep, and join workers`,
`ok module verify-and-execute over public names, body literals, and
the CAF slot`, `JVM verify-and-execute passed (44 checks)`.

## Step 5 record — Pure-Haskell ZIP/JAR writer (2026-11-02)

`native-hs/classfile-writer/JarWriter.hs` (module `JarWriter`,
`Apache-2.0`, only pinned boot packages `base`/`bytestring`) exports
`writeJar :: Maybe String -> [(String, BS.ByteString)] -> Either
String BS.ByteString` and `crc32 :: BS.ByteString -> Word32`, so the
native compiler can package `.class` files and
`META-INF/MANIFEST.MF` without `jar`, `java` or Python:

- `Just mainClass` prepends the exact manifest bytes
  (`Manifest-Version: 1.0`, `Main-Class:`, blank line); the main class
  refuses empty/CR/LF/NUL input.
- Entry names refuse empty, >65535 UTF-8 bytes, NUL, backslash,
  leading/trailing slash, and `.`/`..` segments; duplicates refuse —
  including a caller-passed `META-INF/MANIFEST.MF` colliding with the
  generated manifest, which closes D-034 by construction on the
  native archive path. Counts above 65535 and sizes/offsets above the
  `u4` bound refuse.
- Deterministic `STORED` archives (method 0, version 20, made-by 20,
  flag `0x0800`, fixed `1980-01-01` stamp, IEEE 802.3 CRC-32):
  local headers in order, central directory, end record.

No `Makefile` edit was needed: the existing
`native-classfile-writer-check-build` `-i` closure already covers the
`classfile-writer` directory, so `ClassFileWriterCheck.hs` picks up
`JarWriter.hs` through GHC `--make` import chasing.

Pinned in `ClassFileWriterCheck.hs` (CRC vectors: empty `0x00000000`,
`"123456789"` `0xCBF43926`; determinism; full local/central/end
structure parse with CRC/size/offset/manifest pins; empty-archive
leg; 14 negative legs) and `--emit-arithmetic-dir` (new
`SampleBundle.jar` with the three classes under
`Main-Class: hs.main.ArithSample`). `NativeClassFileWriterJvmCheck.java`
opens the bundle with `JarFile` (CRC-checked reads), pins the
manifest, verifies all three entries, and loads + executes
`hs.main.ModuleSample` from the bundle via `URLClassLoader`.

Evidence (2026-11-02, one job, `nix develop --offline -c`):
`make native-classfile-writer-check-build` `-Wall -Werror` clean;
`make native-classfile-writer-check` PASS —
`ClassFileWriterCheck: focused checks passed`, four artifacts written,
arith/rich/module legs as in Step 4 plus `ok bundle JarFile
manifest, CRC-checked entries, verify, and ModuleSample execution`,
`JVM verify-and-execute passed (56 checks)`.

## Step 6 record — Pure-Haskell `EnvelopePackager` & end-to-end Linker/Dispatcher corpus qualification (2026-11-02)

`native-hs/classfile-writer/EnvelopePackager.hs` (module
`EnvelopePackager`, `Apache-2.0`, only pinned boot packages
`base`/`bytestring`/`containers` plus `ClassFileWriter`,
`JarWriter`, `FinishedMethod`, `PlanModel`, `Jstg.Ast`,
`LinkMetadata`, `ModuleTailLower`) joins finished-method carriers
with their manifest tables in pure Haskell — no Python, JDK, JVM or
Class-File API call, and no import of the 142-module
`PLAN_ROUTE_LANE_INCLUDES` closure, so
`native-classfile-writer-check-build` stays fast and self-contained.
Hashes are carried, never computed, exactly like every other native
lane. It exports `PackagedEnvelope`, `packageEnvelope ::
PackagedEnvelope -> Either String [(String, BS.ByteString)]`,
`packageEnvelopesToJar :: Maybe String -> [PackagedEnvelope] ->
Either String BS.ByteString`, and `helloPackagedEnvelope ::
String -> String -> AstDoc -> Either String PackagedEnvelope`:

- `PackagedEnvelope` carries `peUnit`, `peModule`, `peOwner` (slash
  internal class name), `peDocHash`/`peSrcHash` (64-char lowercase
  hex), `peMethods`, the assembly tables (`peImports`, `peStatics`,
  `peDataBindings`), the manifest rows (`peBindings`,
  `peImportRows`, `peStaticRows`, `peCtors`, `peStaticDefs`),
  `peBodyLiterals`, `peNonPublicLabels`, and `peEntry`
  (`Just (declaringModule, entryIdentity, entryLabel)` for
  executable envelopes, `Nothing` for libraries).
- `packageEnvelope` fails closed on: empty unit/module, malformed
  `peOwner`, bad hashes, empty methods, foreign method owners,
  doc/source hash drift, methods not declaring exactly one `b<label>`
  info, duplicate info indices, `void#` in tables, duplicate
  identities, import/static row drift, per-kind binding row shapes
  (no `refused` row ships; `Function`/`Caf`/`Addr`/`Static` rows
  carry exactly their kind's fields, with `Addr` bytes non-empty
  even-length lowercase hex), public-method/manifest-code-row
  cross-checks both directions (missing or orphan `Function`/`Caf`
  rows refuse), entry identity/kind agreement with the method at the
  entry label, and table read windows (`infos`, `imports`,
  `statics`, `cons`, `bodyLiterals` triples rooted at `peOwner`
  only, each immediately followed by its `ldc`/array-load window;
  any other owner-rooted `getfield` refuses). The `infos` bound is
  the highest placed index plus one, matching `ClassFileWriter` and
  `ModuleCodeWriter`: gapped placements such as `[0, 2, 5]` admit
  `infos[5]` while unplaced holes still refuse.
  It derives public info names and CAF registrations (a public
  `Thunk` missing from `peStatics`, or shared by two public
  `Thunk`s, refuses; keys use `LM.identityKey`), then emits
  `<owner>.class` via `ClassFileWriter`, `<owner>.link.json` (built
  as `LM.Manifest` and encoded with `LM.encodeManifest`, then
  validated with `LM.decodeManifest` — a refused manifest never
  ships), and `META-INF/ghcjvm/entry.json` for entries (rendered
  with `LM.renderCanonical`, validated with `LM.parseCanonical`).
  No hand-rolled JSON renderer and no partial (`error`) field
  accessors remain on this path.
- `packageEnvelopesToJar` refuses empty lists, more than one
  entry-carrying envelope, duplicate `(unit, module)` pairs even
  under distinct owners, and duplicate generated paths; entries
  travel sorted by path through `JarWriter`.
- `helloPackagedEnvelope` lowers the real bound
  `tests/e2e/fixtures-finished-method/hello-main.jstg.json`
  document through `ModuleTailLower.resolveTailTables` /
  `lowerHelloTailCalls` and extracts the manifest tables (11
  bindings, 3 import rows with arities 1/4/2, 4 static rows, 3
  constructors with tycon tag cross-check, 3 static defs, 6 data
  bindings, entry `:Main.main` at label 4) from the same document.

Three briefings in the assignment could not stand against the
oracles and were corrected in favour of the oracles (recorded here,
no test or threshold weakened):

- `rts_abi` is the pinned `LM.rtsAbi` (`"ghc-jvm-rts-0.4-draft"`),
  not `"0.1"`: the real `Linker` refuses any other ABI at plan
  time.
- `static_defs` is emitted (empty for the synthetic modules, three
  defs for Hello): the real `Linker` reads the key for every
  module.
- The synthetic tail jump returns `CONTINUE` (0), not a `JUMP`
  status: `Abi` has no `JUMP` (`1` is `ENTER`, which evaluates
  `r[0]`); every finished tail call in the corpus returns `0`.

Pinned in `ClassFileWriterCheck.hs` (`checkEnvelopePackager` in
`runChecks`): Hello envelope determinism (pack twice, byte-equal),
class/link/entry row names, `parseOrDie` on `hs/main/Main.class`
(eight methods, `b0`..`b4` present),
`LM.decodeManifest` counts (11/3/4/3/3 plus import arities 1/4/2),
byte-exact entry record, jar determinism for `HelloPure.jar`
(`Main-Class: ghcjvm.rts.JarMain`) and `PureMultiModule.jar` (the
`PureHelper` library plus the `PureMain` executable, whose entry
adds `w0 + 3`, jumps to `imports[0]` and returns `CONTINUE` while
`step` computes `(w0 * 5) + 11` and returns `RETURN`), seventeen
packaging negatives (empty list, two entry-carrying envelopes, two
duplicate-module jars, four out-of-bounds table windows, two
unplaced `infos` holes, a statics-missing `Thunk`, two `void#`
table rows, a foreign method owner, two binding row mismatches,
and an entry identity mismatch) plus a gapped-placement positive
(labels `[0, 5]` admit `infos[5]` via the synthetic `Gap`
envelope). `--emit-arithmetic-dir` additionally writes
`HelloPure.jar`, `PureMultiModule.jar`, and the loose
`hs/main/Main.class`, `hs/main/PureHelper.class`,
`hs/main/PureMain.class` files (loose classes ride the application
classpath because `ClassFile.verify` resolves the current class
through it — the same reason the `ArithSample` legs are loose).

`NativeClassFileWriterJvmCheck.java` qualifies both jars on the
real RTS: `checkHelloPureJar` asserts `Main-Class`, verifies
`hs/main/Main.class`, loads `hs.main.Main` with `(new Info[3], new
Object[4], new Info[0])`, pins info names `Main.main2`,
`Main.main1`, `Main.main`, `Main.main4`, `:Main.main` with kinds
`THUNK`/`FUNCTION`x4, pins the CAF registry slot for
`Main.main2`, and parses the link manifest and entry record with
`ghcjvm.rts.Json.parse`; `checkPureMultiModuleJar` verifies both
classes, links `PureMain.entry` through the real `Linker`, and runs
it through the real `Dispatcher` across four `Int#` inputs
(`0 -> 26`, `7 -> 61`, `-3 -> 11`, `100 -> 526`).

`Makefile`: `native-classfile-writer-check-build` gains
`-inative-hs/jstg-ast` (the only build-graph edit).

Evidence (2026-11-02, one job): `make
native-classfile-writer-check` PASS — `ClassFileWriterCheck:
focused checks passed`, eleven artifacts written, all prior legs
green plus `ok hello pure verify over Main-Class, class, info names
and kinds, CAF slot, and manifests` and `ok pure multi-module
Linker plus Dispatcher execution over four Int# rows` —
`NativeClassFileWriterJvmCheck: JVM verify-and-execute passed (126
checks)`. Exact per-leg `require` counts ride the check binaries;
no threshold was adjusted for this step.

## Step 6 Fable hardening record (2026-11-02)

Senior-review findings R1–R3 and E1–E6 are fixed and pinned; no
test, oracle, threshold, or compatibility classification was
weakened:

- R1 (`backend/recursion_guard.py`, `jstg2/validate.py`): on entry
  the baseline is captured only when `state[2]` is `None` (a
  pending baseline from a failed restore survives); on exit
  `state[2]` is cleared only when `setrecursionlimit(baseline)`
  succeeds, so a `RecursionError` from a deep-stack exit leaves the
  true baseline for the next outermost exit.
- R2 (`backend/tests/test_split.py`, `SharedRecursionGuardTests`):
  a genuine deep-stack exit (depth past the baseline, verified to
  raise `RecursionError` on restore) pins that `state[2]` retains
  the baseline and a subsequent shallow guard restores
  `sys.getrecursionlimit()`; a second test pins
  `inspect.getsource` identity of both guard copies so they cannot
  drift (`jstg2/validate.py` now carries the same annotated
  signature, docstring, and a `collections.abc.Iterator` import).
- R3 (`StableTable.java:168-171`): the `INDIRECTION`-cycle comment
  keeps only the accurate first clause; the entry-point phrasing is
  removed.
- E1/E4 (`EnvelopePackager.hs`): the link manifest is built as
  `LM.Manifest` and travels `LM.encodeManifest` /
  `LM.decodeManifest` (fail-closed); the entry record renders with
  `LM.renderCanonical` and validates with `LM.parseCanonical`; CAF
  keys use `LM.identityKey`. The hand-rolled `PJson` encoders and
  the three `error` partials are deleted. The entry record stays
  byte-exact under the existing pin.
- E5: `infoSlots` is `foldl max 0 [i + 1 | i <- placed]`;
  `bodyLiterals` windows check against `peBodyLiterals`; unknown
  owner tables and non-triple owner `getfield`s refuse.
- E2/E3/E6: per-kind binding row shapes, bidirectional
  public-method/code-row cross-checks, entry identity/kind
  agreement, and duplicate `(unit, module)` refusal across
  envelopes, as recorded in the Step 6 bullets above.

Evidence (2026-11-02, one job): `make
native-classfile-writer-check-build` `-Wall -Werror` clean; `make
native-classfile-writer-check` PASS — `ClassFileWriterCheck:
focused checks passed` with the gapped positive and all seventeen
packaging negatives, eleven artifacts written, and
`NativeClassFileWriterJvmCheck: JVM verify-and-execute passed (126
checks)` unchanged; `python3 -m unittest
backend/tests/test_split.py backend/tests/test_join_termination.py
backend/tests/test_loader_door.py` — 79 tests OK (110 s, includes
the new guard tests and the JVM emit-and-run legs).

## Steps 7-8 record — Pure-Haskell raw ZIP splicing & standalone `HelloStandalonePure.jar` (2026-11-02)

`JarWriter.hs` gains the raw-splice API (`ZipEntryRaw` with method 0
`STORED` / 8 `DEFLATED`, `writeJarRaw`,
`writeJarWithManifestRaw`, `readZipEntriesRaw`, all `Either`-refusing,
`base`/`bytestring`/`containers` only). The reader parses the central
directory and slices each entry's stored bytes out of its local
header without decompressing, so Java-built `DEFLATED` archives are
re-packaged with byte-identical payloads; the writer re-emits
deterministically (manifest first, ascending path order, fixed DOS
stamp), refusing duplicates, invalid names and inconsistent sizes.

`native-hs/classfile-writer/ExecutableJarAssembler.hs` (new module,
same pinned packages plus `directory`/`filepath`) assembles the
standalone executable with no `python`, `java`, `javac` or `jar`
call: user `PackagedEnvelope`s, the pinned boot archive (raw-spliced,
manifest replaced), compiled RTS classes, `org/bouncycastle/` plus
multi-release `META-INF/versions/` classes from `bcprov` (manifest,
signing and module descriptors skipped, mirroring `JarAsm`), `NATIVE/`
assets with `META-INF/ghcjvm/native.json`, and
`META-INF/ghcjvm/licenses/`. Duplicate paths across sources refuse
(the D-034 posture). The emitted layout is exactly the one
`JarMain`/`NativeAssets` enforce (`Main-Class: ghcjvm.rts.JarMain`,
`Enable-Native-Access`, compiler-recorded `entry.json`).

Envelope repair on the way: `helloStaticKind` matched the wrong
`AstExternal` field (`details` instead of `lf`), so the arity-0 thunk
external `GHC.Internal.IO.Handle.FD.stdout` was declared a deferred
`binding` static and the link refused (`not a static constructor`).
One-line fix (`lf` binds the third field) declares it a foreign `caf`
and the standalone jar links, runs and prints. `True` keeps resolving
through the boot `static_def`.

Pinned in `ClassFileWriterCheck.hs` (`checkJarRaw` structural
round-trips/refusals; `testExecutableJarAssembler` assembles the
real `HelloStandalonePure.jar` twice under failing bare-name tool
shims with an empty-invocation-log pin, then pins manifest, entry
record, user class/link bytes, `JarMain`, `bcprov`, native and
license rows, `DEFLATED` splicing and ascending order) and in
`NativeClassFileWriterJvmCheck.java`
(`verifyStandalonePureExecutableJar`: copies only the jar into an
isolated directory and runs `java -jar`: exit 0, exact stdout `Hello
JVM!` 11 B, empty stderr).

Evidence (2026-11-02, one job):
`make native-classfile-writer-check-build` `-Wall -Werror` clean;
`make native-classfile-writer-check` PASS — `ClassFileWriterCheck:
focused checks passed`, all prior legs green, `ok standalone pure
executable jar runs Hello JVM! (11B, empty stderr)`,
`JVM verify-and-execute passed (132 checks)`.

## Fable hardening record — MEDIUM 1/2 + LOW 1-7 (2026-11-02)

Senior-review findings on commit `207bfe121`, applied in one slice; no
test, oracle, threshold, or compatibility classification weakened:

- MEDIUM 1 + LOW 6 (CAF link staging): `CafRegistry.putIfAbsent`/`get`
  scope thread-local staging strictly to `RUNTIME` (a separate instance
  publishes into its own cells); `commitLinkStage` rolls back keys
  already inserted on a conflict before throwing
  (`CAF link commit conflicts on <key>`); new
  `abortLinkStageIfActive` (no-op without a stage) is used in the four
  `Linker` catch blocks so a commit conflict is never masked by an
  abort refusal (`abortLinkStage` still refuses when called directly).
  `SelfCheck.checkCafRegistryLinkStageIsolation` gains the
  conflict-rollback path (staged `k1`/`k2`, a racing publisher wins
  `k2`, commit refuses naming `k2`, `k1` rolled back, rival wins) and
  the fresh-instance isolation check.
- MEDIUM 2 + LOW 5 (executable assembly): `depRaws` mirrors
  `JarAsm.readDepJar` (module descriptors, the dependency manifest and
  stale signing material — `*.SF`/`*.DSA`/`*.RSA`/`*.EC`
  case-insensitive plus `META-INF/SIG-*` — drop; `org/bouncycastle/`,
  `META-INF/versions/` and `META-INF/services/` merge);
  `checkClassPlacement` mirrors `JarAsm.checkClassPlacement` across
  combined entries (no `.class` under `NATIVE/`, no
  `module-info.class` anywhere, `META-INF/` classes only under
  `META-INF/versions/<n>/` with `n >= 9`). Pinned in
  `ClassFileWriterCheck` (services present, no module descriptor in
  `HelloStandalonePure.jar`, placement negatives) and in
  `NativeClassFileWriterJvmCheck` (same pins over the staged jar).
- LOW 1–4 (`JarWriter`): `findEocd` honors the comment length (a
  `PK\5\6` decoy inside a comment is skipped; `lo` fixed to
  `len - 22 - 65535`); `readZipEntriesRaw` refuses multi-disk
  archives, ZIP64 sentinels and central-directory extent mismatch;
  `readCentralOne` refuses general-purpose encryption flags
  (`0x0041`) in both headers; `writeJarWithManifestRaw` refuses
  non-empty extras without a main class. Each guard has a focused
  negative in `ClassFileWriterCheck`.
- LOW 7: stale `UNRUN` labels removed from
  `AddrEffectiveOffsetCheck` (wired via
  `make rts-addr-effective-offset-check`, 40 checks green).

Evidence (2026-11-02, one job each, sequential):
`SelfCheck` exit 0 (348 checks incl. 8 new CAF-stage checks);
`make rts-addr-effective-offset-check` exit 0 (40 checks);
`make native-classfile-writer-check` exit 0
(`-Wall -Werror` clean, `ClassFileWriterCheck: focused checks
passed`, `JVM verify-and-execute passed`).

## Step 9 record — Pure-Haskell fresh & changed-greeting source-to-JAR compilation (2026-11-02)

`native-hs/classfile-writer/PureSourceToJar.hs` (new module,
`PureSourceToJar`, `Apache-2.0`, only pinned boot packages
`base`/`bytestring`/`directory`/`filepath`/`process` plus the sibling
pure modules) exports `PureSourceToJarSpec` (pinned frontend binary,
trimmed frontend tools directory, boot archive JAR, RTS classes
directory, `bcprov` JAR, optional native/licenses directories, and
the carried 64-char hex doc/src hashes) with
`compileSourceToJarPureBytes` /
`compileSourceToJarPure`. The route verifies the source file, the
frontend binary, and the non-empty existing tools directory; compiles
the single source file in a fresh temporary staging directory that is
removed unconditionally (`bracket`); runs the frontend by absolute
path with a `PATH`-only child environment (the pinned tools
directory first so the pinned `clang` wins, followed by the caller
`PATH` with its installed failing shims;
`JAVA_HOME`/`JDK_HOME`/`PYTHONHOME`/`PYTHONPATH` stripped); refuses
on non-zero frontend exit; reads `Main.jstg.json` (strict
`BS.readFile` plus strict UTF-8 validation, then `parseJson` and
`readAstDoc`); lowers it with
`helloPackagedEnvelope` under the carried hashes; and assembles the
standalone executable with `assembleExecutableJarBytes` /
`assembleExecutableJar`. `ExecutableJarAssembler.hs`,
`EnvelopePackager.hs`, `ClassFileWriter.hs` and `JarWriter.hs` stay
free of `System.Process`; `Makefile` gains `-package process` on
`native-classfile-writer-check-build`.

Pinned in `ClassFileWriterCheck.hs` (`testPureSourceToJar`,
invoked from `emitArithmetic`): the frontend tools path is read from
`.build/boot-archive/frontend-tools-path.txt` and trimmed; the leg
asserts the tools directory carries none of
`python`/`python3`/`java`/`javac`/`jar`. The whole leg runs under
`withFailingToolPath`, whose `shimDir`-only `PATH`
`PureSourceToJar` extends to `frontendToolsDir:shimDir` (the pinned
`clang` wins; the tools dir carries no shimmed names), so any
bare-name `python`/`python3`/`java`/`javac`/`jar` falls through to
the shim (logs, exits 127). A fresh `Main.hs` (`putStrLn "Hello JVM!"`)
compiles twice with byte-identical JARs (written to
`HelloFromSourcePure.jar`); overwriting it with `putStrLn "Hello Pure
Haskell JVM!"` changes the JAR (written to
`HelloChangedFromSourcePure.jar`, proving fresh source use, Goal
0030 Criterion 3); missing source and invalid Haskell syntax refuse, with the
invalid-syntax leg pinning that the `Left` message starts with
`pure source-to-jar: frontend failed:` and that no fresh staging
directory remains. `NativeClassFileWriterJvmCheck.java` copies only each new
JAR into a fresh isolated directory and runs
`java --enable-native-access=ALL-UNNAMED -jar`: exit 0, exact stdout
`Hello JVM!\n` (11 B) and `Hello Pure Haskell JVM!\n` (24 B)
respectively, empty stderr.

Fable backlog polish in the same slice: `isVersionedClass` parses
the version segment as `Integer` (`readMaybe ... :: Maybe Integer`,
capped to the `Integer.parseInt` range the reference enforces) so
`META-INF/versions/18446744073709551625/dep/Sub.class` cannot wrap
to `9` (negative pinned in `ClassFileWriterCheck`); and
`CafRegistry.commitLinkStage()` documents that on the conflict error
path a concurrent reader could briefly observe an earlier key before
rollback removes it, though any such thunk is already fully
initialized by `fillCafs`.

Evidence (2026-11-02, one job):
`make native-classfile-writer-check-build` `-Wall -Werror` clean;
`make native-classfile-writer-check` PASS —
`ClassFileWriterCheck: focused checks passed`,
`ClassFileWriterCheck: wrote .../HelloFromSourcePure.jar`,
`ClassFileWriterCheck: wrote .../HelloChangedFromSourcePure.jar`,
`ok source-built pure executable HelloFromSourcePure.jar runs (11B,
empty stderr)`,
`ok source-built pure executable HelloChangedFromSourcePure.jar runs
(24B, empty stderr)`,
`NativeClassFileWriterJvmCheck: JVM verify-and-execute passed (19735
checks)`.

## Step 10 record — Complete bound corpus (`Parked-input`, two-module `CatchStm`), `--prune`, and `jvm-unknown-java25-ghc` noJDK CLI (`98f4499be`, 2026-11-02)

- `ClassFileWriter.hs`: admits capture/lexical `Thunk` info rows (`miFormalArity == miIncomingW + miIncomingR`, `miSavedW == miIncomingW`, `miSavedR == miIncomingR`, `miCaptureFullWidth == (miIncomingW > 0)`) while retaining `"thunk with nonzero formal arity"` on zero-incoming thunks and restricting `validateCafs` to zero-arity CAF thunks; normalizes `<init>` receiver types via `normClass`.
- `EnvelopePackager.hs`: adds `decodePackagedEnvelope` / `decodePackagedEnvelopeBytes` for wire-v2 executable and library envelopes, validating context rows (`private_infos`, `lexical_infos`, `algebraic_infos`, `local_function_infos`, `captured_thunk_infos`, `main_group_infos` `sat_labels`, `spine_scopes`, `body_literals`) and refusing duplicate non-public labels.
- `ExecutableJarAssembler.hs`: adds `assembleExecutableJarPruned` / `assembleExecutableJarPrunedBytes` using `MetadataPrunePlan.planMetadataPrune` over the 207 `STORED` boot `.link.json` entries (verified against `boot-archive.jar` on path, order, CRC32, and uncompressed size before pruning) plus user envelopes, cutting uncompressed `.link.json` payload size from ~47 MB to ~3.5 MB with zero `java`, `python`, or `jar`.
- `PureSourceToJar.hs` and `PureCompilerMain.hs`: adds `compileSourcesViaModuleEnvelopePure` / `compileSourcesViaModuleEnvelopePureBytes` and the standalone pure-Haskell CLI `.build/native-cli/bin/jvm-unknown-java25-ghc` (`[--prune] [-o OUT.jar] [-iDIR] [Helper.hs ...] Main.hs`).
- `ClassFileWriterCheck.hs` and `NativeClassFileWriterJvmCheck.java`: compiles and verifies `HelloCliPure.jar` (`11B`), `HelloChangedCliPure.jar` (`24B`), `HelloPrunedPure.jar` (`11B`, pruned `.link.json`), `ParkedPure.jar` (`24` worker methods / `27` total methods, isolated live `10B` `Main: RDY\n` -> `"ping\n"` -> `10B` `wakeup:ok\n` `DATA-before-EOF`), and two-module `CatchStmPure.jar` (`48 + 42` worker methods, isolated `70B` stdout) under failing `python`/`python3`/`java`/`javac`/`jar` shims (`19,787` JVM checks PASS).

