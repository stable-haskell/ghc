<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0029 — Haskell Backend with a Minimal Class-File API Dependency

- **Status:** complete (baseline selected 2026-10-17; finite migration baseline qualified at `16b5bdf37` / `79d80c88b`)
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** the selected pinned JSTG/RTS ABI and an executable baseline of the existing Java backend; verify exact commits and artifacts at implementation start
- **Phase:** compiler implementation and future bootstrap work
- **Blocking dependency:** RESOLVED 2026-10-17 -- executable anchor: base commit `925b81a9`, rebuilt compiler `56ec292a` / RTS `73be8b51`, retained scalar jar `bbcdc717`, provisioned inputs per `.build/demo-bootlib/provenance.txt` (frontend `830f1a5c`, GHC 9.14, index `a0b6d397`); strict external replay PASS both argv. Record: Goal 0028 baseline/status section; map `out/assembled-build-20261017/`

## Practical completion boundary (user decision, 2026-10-30)

This is a BUILD migration goal, not full GHC compatibility or release
qualification. Preserve its technical outcomes and the selected API writer.
Before closure, the integration owner records a finite list of the supported
migration baseline and the affected checks in existing CURRENT/usage notes,
with implementation commits and retained evidence. Reuse existing corpus and
results; no new framework or per-patch approval is required. Do not silently
expand that list with every upstream probe, or drop previously supported
behavior after a failure. Broader conformance is Goal 0017.

No-Python acceptance is practical: review the native installed path and its
known tool dependencies; place failing `python`, `python3` and relevant versioned
shims first on PATH; exercise representative fresh/changed compilation and
pruning; confirm the shims were not called and outputs are correct. Existing
assets-absence, copied-JAR and failed-publication evidence carries while its
inputs remain applicable. Inspect known absolute interpreter paths. A universal
OS-level Python execution/read prohibition is not required. Retain prior nested
sandbox failures as history, not a completion blocker or a new product-policy
feature. This explicitly replaces stronger whole-CLI-denial interpretations.

Authors may run focused checks through the integration owner's exclusive heavy
lease. Run the relevant broader checks once for the assembled migration batch;
reuse unchanged validation evidence and avoid repeated boot/install work for
unrelated deltas. Review consequential semantics; fix mechanical wiring directly.
Deterministic output is required, but universal byte identity with the previous
backend is not. Claims still name the profile and actual tested inputs.

## Context

The current backend reads JSTG, checks admission, lowers Haskell execution
semantics, and writes classfiles with the JDK Class-File API. Compiler logic
can be implemented in Haskell independently of the compiler's execution
platform. The stable normalized JSTG boundary remains before Cmm.

The operator requests retaining the Class-File API path permanently, including
as a reference for the eventual independent writer. Here, "minimal JDK" means
minimizing the Java-specific part of the compiler while retaining that API;
it does not promise a particular runtime-image size. The API is in java.base.
A native bootstrap backend and a future JVM-hosted backend have different
runtime requirements: the latter still needs a JVM/JRE.

The operator's 2026-10-17 deployment requirement is a native host
`jvm-unknown-java25-ghc` compiler with no Python requirement for ordinary
compilation. Java 25 names the application target, not the compiler's host
execution platform. This goal delivers the native Haskell compiler with the
API writer; Goal 0030 removes its remaining compiler-side Java dependency.
Neither stage requires replacing the pinned native GHC frontend.

## Objective

Implement a native Haskell compiler driver and JSTG backend, preserving the
supported behavior and runtime ABI, with a small, selectable Java adapter
responsible for Class-File API construction, parsing and verification. Ordinary
installed source-to-JAR compilation has no Python dependency. Keep this writer
maintained after the independent writer is introduced.

## Required outcomes

- Haskell owns the JSTG model/reader, admission, primop specifications and
  lowering, continuation and frame construction, local-slot allocation,
  diagnostics, and compiler metadata.
- The native compiler owns source CLI handling, installed resource discovery,
  pinned frontend invocation, production validation, packaging coordination,
  bounded execution, cleanup and atomic output publication. Preserve the
  existing driver behavior; do not introduce a second compiler pipeline.
- Remove installed-path dependencies on the Python driver, JSTG validator,
  boot-library validation-reuse helpers and any supported metadata-pruning
  operation. Equivalent native validation and refusal checks must be in place
  before retiring those dependencies. Keep the independent Python validator
  and regression/differential tooling available for development qualification.
- A typed JVM emission representation records the information both writers
  need, including method descriptors, labels, exception regions and source
  metadata. Java builder objects do not define compiler semantics.
- The Java adapter owns builder scopes, object lifetimes, callbacks, Java
  exception translation, class-hierarchy resolution and returned bytes.
- Preserve explicit Haskell stacks, safe points, representation conventions,
  classfile limits, source/profile bindings and deterministic output.
- Keep reference-writer checks runnable through documented Make targets.

## Implementation sequence

1. Bind the existing backend, corpus, source profile, JSTG ABI, RTS ABI, JVM
   version, 64-bit machine model and pure/native profile. Use passed evidence
   while its relevant inputs remain unchanged.
2. Map the existing lowering/emission boundary. Prove one compiled Haskell
   arithmetic example through a Haskell lowering and the API writer.
3. Select and pin the adapter transport: useful Java FFI or a bounded JVM
   helper. Investigate its actual callback, lifetime and exception behavior.
   Any mechanism requiring an ADR under existing invariants remains subject
   to that requirement; this goal grants no JNI or Unsafe exception.
4. Migrate source-driver, installed-resource, validation and packaging behavior
   in runnable slices, retaining the user command and existing acceptance
   examples. Prove fresh source-to-JAR compilation without Python while using
   the declared API writer and pinned JDK.
5. Migrate remaining compiler families and control-flow lowering in runnable
   slices. Preserve the original regression cases and independent oracles.
6. Run relevant integrated compiler checks once on the assembled backend.
   Retain the API writer and its regression route as a supported backend.

## Bridge enforcement decision (native-inline seam)

Entry-block prologue to `emitInline` (via `m.local`/`m.alloc`) to Tail
delivery is the correct shape for the pure fixed worker; no extra
safepoint/ref protocol there. The production bridge additionally
enforces, since `emitInline` accepts any generic T1 DAG: exact gated
three nodes (Param0/Const1/Add, root 2) plus consistent IR name
against the selected qualified binding; independent binding to the
UNIQUE TOPLEVEL full qualified ID under the same frozen input
snapshot (reentrant, closed, one INT arg/result, full Var
Ident.key equality). Both known gaps are fixed: Gate operand
comparison is full six-field Ident equality including the update
tag (`3888651d`); production selection is the exact
`--worker` full identity (`7621b0b7`). The old short-name mode
stays intentionally TEST-ONLY (harness surprise prevention).
Normal Reader/Admission retained.

## Memo decision (SchemaValidate completed-expr memo)

Memo DECISION after measured K065c plus fresh adversarial RO: authorize bounded completed-expr memo in SchemaValidate ONLY — keep full prepare (all unused schema) and raw bounds; per-run immutable defs, exact 7 ref expr plus exact JVal; completed idle Bool only (no active/incomplete/Uncovered); local False; positive fuel plus current-depth check first; a hit is 1 ACTUAL dispatched Eval with no children and the 2m cap unchanged (old ref/const-fusion precedent, no counterfactual old-cost charge); logical relative peak composes nested hits/ref depth and all active ancestors even under saturation; reuse only when depth+peak <= 8192 else original eval; 4096 entries/frames full fallback; no performance/compat claim until remeasure; independent RO author read 86f0e while Root bridges 2c via byte-equal semantic run/tail proof plus full observer review (the RO read claims no 2c new code); Native author SOURCE-implements SchemaValidate while Root SEPARATELY owns the ENTIRE SchemaWorkCheck physical-trace 3 deltas plus new adversarial controls (no overlap); protected 53/884/native goldens and semantic-Bool/cycles/depth/fuel expectations unchanged with the original 175/K trace archived; stats new ssExprMemoHits/ssExprMemoDepthFallbacks frozen while existing stats stay ACTUAL depth with a separate cache LOGICAL proof; BUILD routine goal, no approval packet.

## Identity seam decision (private target-record schema2)

Scoped identity hold applies ONLY to the target-record producer/consumer seam: introduce private target-record schema2 for full stable top-binding identities, preserving optional parent exactly in the Java producer while retaining strict value-only schema1 decoder compatibility — separate from the unchanged native-plan v1/v1.1/v1.2 gates and JSTG/RTS ABIs. Haskell uses a PRIVATE parent-aware full identity/key for every record/doc binding, duplicate/ghost coverage, preserving canonical ord and schema's parent iff ns=f (empty parent string is valid); Gate.Ident drops parent, so merely widening its accepted namespace is unsafe. Only parent-absent ns=v rows enter existing native projectors; other legitimate rows stay identity/archive checked and outside current native IR, with ordinary compilation keeping NoEligible; the producer's ALL-final-label record scope is not filtered. Java AutoArchiveCheck.identity is a THIRD coupled v-only/no-parent consumer and must be updated coherently, retaining exact link-map equality coverage. ExpectedBindings/public native-plan worker/IR stay unchanged; the frozen projection API keeps targetRows :: TargetRecord -> [(Ident, MethodSpec)] and targetClasses :: TargetRecord -> [(Ident, String)] unchanged in type — under schema2 they expose ONLY parent-absent ns=v native-candidate rows while schema1 results stay unchanged; ALL rows including fields retain a PRIVATE full identity with parent for record decoding and duplicate/ghost/document coverage, and those full validation keys never round-trip through Gate.Ident; decideAuto expects classifier results for the candidate projection count while validating every retained row against complete document identities first, so fields cannot become native candidates; Java AutoArchiveCheck validates the raw ALL-row record/archive/link mapping independently and candidate projection must not shrink that check. Minimum failing-first pure reproducer is an existing real field-containing FD or F2 document plus valid empty record (old documentIds refuses even without field rows); the actual cgrun040 record was cleaned, so a fresh original-source doc/record is retained before that specific fix is claimed. No relabeling, oracle changes, ALL-label filtering, or whole retry before focused checks. Ownership: exclusive Upstream loan for NativePlanAuto.hs + NativePlanAutoCheck.hs; integrator retains Java Main.java + AutoArchiveCheck.java with tests/caller/build integration; disjoint implementation begins after this seam is fixed, authors kept through corrections.

## Acceptance criteria

1. Every supported case in the bound baseline corpus compiles through the
   Haskell backend and API writer, verifies, and matches the independent
   native-GHC expected behavior under the same selected profile.
2. Existing invalid-JSTG, admission, ABI mismatch and class-limit controls
   retain their acceptance meaning. Refused cases remain explicit.
3. Compiled Haskell examples exercise arithmetic, applications, laziness,
   explicit-stack continuations, exceptions and scheduling where the baseline
   supports them. A generated literal result is insufficient for these claims.
4. Identical bound inputs produce deterministic classfiles and metadata.
5. Adapter failure and cleanup checks cover Java errors, callback failures,
   object-reference lifetimes and owned-process cleanup as applicable.
6. The API writer remains selectable and tested through Goal 0030 and afterward;
   completing this goal does not authorize removing it.
7. The installed native `jvm-unknown-java25-ghc` accepts fresh user source and
   builds an executable JAR without a production Python dependency. Use the
   practical acceptance decision below: absent Python driver/helper assets,
   failing interpreter shims first on PATH, and inspection of bound executable/
   dependency records plus observed production child commands for absolute
   Python interpreters. PATH shims alone are insufficient. Global OS-level
   Python execution/read prohibition is not required. The API writer may use
   its declared JDK/JVM dependency; independent Python test oracles remain.
8. Retain driver regressions for default output, `-o`, `--help`, `--version`,
   paths containing spaces, supported local-module dependencies, arguments,
   syntax errors, unsupported options and failed-build atomicity. Preserve
   compiler-recorded entry selection, `runMainIO`, explicit Haskell stacks,
   CAF initialization, Loader/Linker checks, native lifetimes and shutdown.
   A copied executable JAR runs independently of the compiler installation.

## Current acceptance decision — 2026-10-30

Explicit operator decision: use practical no-Python-dependency acceptance,
not a global exclusion proof. This supersedes every earlier whole-CLI-denial
requirement or assignment in this goal and its handoffs. Stop the failing
whole-CLI nested-sandbox proof. Preserve its original failures as historical
platform/test evidence; they are neither passes nor current Goal 0029 gates.

Use one coherent test on an authenticated copied installation with Python
production assets absent. Put failing, invocation-recording `python`,
`python3` and versioned shims first on PATH. Inspect bound executable/dependency
records and observed production child commands for absolute interpreters;
shims do not intercept absolute paths. Exercise fresh and changed source,
native boot validation/reuse, `--prune`, failed-output preservation and copied
JAR execution. Carry already-valid assets-absence/pruning results by their
exact bindings; add only missing shim/command evidence. Never modify global
interpreters or Nix-store tools. Keep stage/generated-program sandboxes, real
resource limits, native-driver direction, independent oracles, exact outputs
and error assertions. No extra-deny policy framework or universal proof is
required. Demonstrate the agreed behavior with discriminating checks and move
on; this decision does not declare the whole goal complete.

## Tests and protected surfaces

Use existing verifier/classfile, compiler ABI, negative JSTG, regression and
native differential suites for the migrated behavior. Add focused adapter
checks where necessary. Native-GHC expected results, goldens, thresholds,
profiles and acceptance meaning remain independent of the implementation.
The API writer is a classfile reference, not a substitute for the native
Haskell semantic oracle. Shared lowering bugs require independent tests.

## Non-goals

- Porting the JVM runtime, scheduler, JMM operations or FFM implementation.
- A new frontend, public Haskell-to-Java interop, or complete GHC self-hosting.
- Repairing unrelated Nix packaging or displacing the current Hello work.
- Performance or deployment-size claims without instrumentation and measurement.
- Removing the JDK from runtime development or qualification infrastructure.
- Removing all Python development scripts, tests or independent oracles.

## Resources and ownership

Follow current project hard limits: isolated disjoint writers, one integration
owner, at most six writers within actual capacity, and one heavy build/test
job at a time. Generated programs and helpers have bounded execution, no
network, restricted filesystem access and owned cleanup. Investigate the
cause after two failures at the same blocker. No push is authorized.

## Completion record

Baseline selected 2026-10-17 (integrator decision; acceptance criteria
UNCHANGED, all preserved byte-for-byte above). Anchor: base commit
`925b81a9` + compiler `56ec292a` / RTS `73be8b51` + scalar jar
`bbcdc717`; strict external replay PASS both argv (19B/30B exact vs
carried native O0). Remaining milestones: (a) Haskell JSTG model/reader
+ CLI slice, (b) adapter transport selection (ADR-gated; no JNI/Unsafe
exception granted), (c) API-writer consumer + runnable slices per the
implementation sequence, (d) full acceptance corpus per criteria 1-8.
No tests, dependency choice, FFI capability, migration, performance
improvement, runtime-image size or compatibility claim is established
by this goal record. Exact commands, bound artifacts and remaining
unsupported cases belong in the existing project completion/status
record when executed. Goal 0030 stays blocked. (SUPERSEDED: Goal 0029 and Goal 0030 are now complete.)

## Current native-first coverage (updated 2026-10-31)

The installed source2e3c220f1 accepts fresh Hello and the original scheduling
program through the native Haskell envelope producer and mechanical Java
consumer; copied standalone JARs pass exact streams/status/cleanup. Relevant
bindings and commands are in Goal0028 CURRENT and
`.build/deliverables/native-scheduling-20261031/`. Current terminal STM worker
source5574cc9c2 has focused native/Java coverage but is not installed-qualified;
full original catchSTM helper/Main/S4 lowering remains in implementation.

The actual `SourceToJar.runStagesWorker` and `autoAfterDocs` branches refuse
`NativeDeclined` with no Java fallback. `NativeLegacy` is a distinct legacy
resource route; neither it nor a Java-lowered result proves Haskell backend
coverage. The native-first path may reuse the authenticated bound boot archive;
that is library-artifact reuse, not evidence that every historical Java family
has migrated. Whole-goal completion still needs the finite supported migration
baseline and criteria1-8; practical no-Python acceptance is distinct from that
backend-coverage claim. Do not revive the retired global-denial proof or
silently add every new upstream probe to this goal's completion criteria.

### Finite supported migration baseline (2026-11-01)

The qualified Goal 0029 native migration surface is exactly these five
installed-native results (fresh `jvm-unknown-java25-ghc` compiles, copied
standalone JAR runs, pinned native GHC references where noted). Broader
conformance stays with Goal 0017; new upstream probes do not silently extend
this list.

1. Fresh external `Hello JVM!\n` (11B, `528f52c57` / `985ce26d1`).
2. Installed `--prune` fresh/changed-source + local module `Greeting` +
   failed-publication preservation (`6a0642b9b` / `fb4470348`).
3. Practical no-Python `--prune` acceptance with failing interpreter shims
   first on PATH (`57fcc0aab`,
   `/private/tmp/jvm-ghc-practical-no-python-fresh-changed-1`, `219.81s`
   PASS + `PracticalNoPythonPipelineControls` `9/9` PASS).
4. Original parked-input 10B DATA-before-EOF (`24680f011`,
   `/private/tmp/jvm-ghc-install-0029-parked-24680f0`,
   `Parked-data-24680.jar` SHA256
   `2a29dcbd8c5baa13b45e8f5319e94e17bc34b3ad8630ca9ae81e4d263f8af9f3`,
   `60.92s` PASS).
5. Original two-module STM `catchSTM`/`orElse` 70B (`d865f485b` +
   `d81e07696`, `/private/tmp/jvm-ghc-install-0029-stm-d81e07696`,
   `CatchStm-d81e07696.jar` SHA256
   `cc0d1e6594f0b488e7502233b0554d655b9bb86fffe469184db05fc99e0d6088`,
   `native-installed-catch-stm-check` `11/11` PASS in `78.60s`).

The Java Class-File API writer remains selectable and tested as a reference
oracle via Make targets. This finite baseline is the qualified native
migration surface, not universal GHC/base compatibility.

### Historical ordinary-backend coverage (source checked 2026-10-24)

This retained snapshot describes its named commit, not the newer native-first
branch. Its source observations remain provenance, not current routing claims.

At integrated source `683df5010a3101a0becf7f70794ef5e05e975749`, native
entry/orchestration and Python independence must not be counted as a whole
Haskell backend. `SourceToJar.autoAfterDocs` first invokes Java
`ghcjvm.compiler.Main --require-entry --record-targets=... --jar ...` on
all bound boot and fresh JSTG documents (`SourceToJar.hs:1039`). Java reads
and admits JSTG, then constructs `Codegen` and lowers closure bodies through
`expr` (`Main.java:186-234,628-635`; `Codegen.java:669-670,1231-1232`).
`KeepOrdinary` publishes that Java-lowered result. Selected native worker,
pair and frame sidecars replace only their selected bindings; other bindings
still use Java lowering. These inspected files were unchanged during the
concurrent pruning/boot integration. Source blobs: SourceToJar `224c31d`,
Java Main `b046b229`, Codegen `0dc5fa5`, NativePlanAuto `897d0ea`.

This is an explicit remaining implementation-sequence step 5 dependency,
not a change to criteria 1-8. Java STG lowering is not the permitted
writer-only adapter. A functional JAR alone cannot close this gap: evidence
must bind Haskell-produced lowering for every supported binding in the
selected corpus, with Java consuming emission requests instead of applying
its STG `expr` path. Keep the selected worker/frame evidence scoped.

Prepare the next substantial Muse backend block by reconciling delivered
families/authors and the existing typed-emission bridge. Identify genuine
whole-program representation, closure/frame and metadata seams before
dependent parallel writers; use ready disjoint families and compiled
Haskell examples where those seams already permit them. Preserve the
current pruning/boot outcome and runnable installed-command qualification.
No new pipeline, goal, approval packet or completion claim is introduced.

## Functional milestone 2026-10-17: one native Haskell-lowered raw worker

ONE native Haskell-lowered raw worker through the actual compiled
Haskell program, runMainIO, and the explicit closure ABI: single
supplied `Main.hs` (own NOINLINE `applySucc`), worker
`main:Main:$wapplySucc:v` with the exact gated x+1 body,
installed-command compile rc 0, retained JAR `f2427a5f`
(`out/worker-v1-bound-20261017/`, outcome `6dfcc15a` after the
binding correction), strict external replay TWO launches exact
`42\n`/empty/0 native-equal, frozen 7-key receipt + source/JSTG/T1/
class/entry bindings all held, 411 RTS classes == `292a6751`,
compiler `8aeb8889` stable, x+2 mutant refused rc 1 with no JAR.
NOT a whole native compiler, Python retirement, primop addition,
or full-compat claim; acceptance criteria unchanged.

## Queued next: general +#-literal worker (+2) via explicit family selector

Delivered general lowerer (`LowerAddLiteral`, intaken) supports any
in-range literal through the existing IR Param/ConstI64/AddInt +
emitter (no new IR nodes/carrier/ABI). An ACTUAL compiled +2/rawINT
worker requires an EXPLICIT new experimental family selector with
a frozen small family-selector/source-proof contract recorded here
(or linked status) BEFORE parallel consumers: the legacy +1 route
keeps its current wrong-literal refusal and frozen 7-key receipt
meaning (no silent widening of the old guard); source↔T1 constant
equality, fullIdent, closed-reentrant-INT guards carry over.
Writer prepares NEW family-proof/helper/tests while the parent
owns shared selector + Codegen glue; fresh native/JAR evidence
with different edge values/overflow follows assembly. Whole
backend NOT done.

## Reserved: Int# arithmetic family (+#,-#, *#) via PlanRoute

Read-only diagnosis finds straight-line closed/reentrant
2Int#->Int# bodies with +#,-#, *# absent, while PlanModel/ladd/
lsub/lmul are already sufficient. Retained author implements ONLY
NEW native-hs/plan-int-arithmetic/IntArithmetic.hs,
IntArithmeticCheck.hs, fixtures/arith/Main.hs in an isolated WT.
Frozen seam: pure projectArithmeticPlan :: WantedWorker ->
MethodSpec -> String -> String -> JVal -> Either String Plan with
existing qualified selection, full operand idents, closed 2Int
rep, source hash, canonical validation; first 3 ops only;
rejects cases/calls/lets/captures; explicit Fiber bank preserved.
NO PlanModel/Java/receipt/RTS/ABI changes. Parent owns PlanRoute
(exactly one LT/Eq/Arithmetic or refuse ambiguity, no fallback)
plus Make/acceptance wiring. First milestone: rawSub boxed
ordinary/negative/overflow native-vs-JAR with actual capture/plan
bindings; legacy/+1/Eq/LT regressions kept. Status SOURCE
reservation only; no qualification claim.

## Reserved: Int# predicate family (<#,<=#,>#,>=#,==#,/=#) via PlanRoute

Read-only assessment confirms ready: direct closed/reentrant
2Int#->Int# bodies with comparison primops returning 0/1 lower to
the EXISTING Plan IR already carried by lowerCond -- bank-read
prefix, operand leaves, OLCmp, OIfeq/OIflt branch to the 1-arm,
OGoto join, bank-write, RETURN -- with Java lcmp/ifeq/iflt/goto
replay already qualified under PlanVerify. All six operators are
expressible by label arrangement only (==# direct, /=# swapped
arms, ># swapped operands, <=#/>=# paired branches); no new IR
node, no new opcode, no invented branch semantics. Disjointness is
structural: LT/Eq projectors require case bodies, arithmetic
admits only +#/-#/*# op bodies, so a direct comparison-op body is
admitted by none of the three current lanes. Retained arithmetic
author may implement ONLY NEW
native-hs/plan-int-predicate/IntPredicate.hs, IntPredicateCheck.hs,
fixtures/predicate/Main.hs in an isolated WT. Frozen seam: pure
projectPredicatePlan :: WantedWorker -> MethodSpec -> String ->
String -> JVal -> Either String Plan with existing qualified
selection, full operand idents, closed 2Int rep, source hash,
canonical validation; six comparison ops only; rejects
cases/calls/lets/captures; explicit Fiber banks 0/1 preserved. NO
PlanModel/Java/receipt/RTS/ABI/ADR changes, NO silent widening of
the arithmetic family (its +#/-#/*# gate stays exact). Parent owns
PlanRoute (exactly one lane or refuse ambiguity, no fallback) plus
Make/acceptance wiring. Independent pinned-native/JAR
differential evidence required later. Status PROPOSED ready lane,
not dispatched; no qualification claim.

## Reserved: Int# chain family (unboxed DEFAULT-case binder, direct tail)

Diagnosed from the ACTUAL ae554 document: one unboxed primitive
DEFAULT-case binder followed by a direct arithmetic tail, with
captured +# to *# and *# to -# shapes. The existing Plan IR covers
both shapes with ordinary physical instructions (26 instructions in
the captured plans, not 26 distinct opcodes) and no ABI extension,
and the shape is disjoint from the
current four lanes (case-on-compare, direct comparison op, direct
arithmetic op). Source author may implement ONLY NEW
native-hs/plan-int-chain/IntChain.hs, IntChainCheck.hs,
fixtures/chain/Main.hs in an isolated WT. Frozen seam: pure
projectChainPlan :: WantedWorker -> MethodSpec -> String -> String
-> JVal -> Either String Plan. Source-only two ops, rejects
additional cases/calls/lets/captures; scoped bind ident fresh;
slots 2/4/6/8; fixed banks 0/1. NO PlanModel/Java/receipt/RTS/ABI
change, NO widening of any admitted family. Parent owns routing
plus Make/acceptance. Status PROPOSED ready lane, not dispatched;
no qualification claim.

## Reserved: local-module dependency driver acceptance (criterion 8)

The c79682eb outcome harness (echo/uncaught/exit7, single-module)
stays with its accept-branch author for intake; existing
tests/e2e/fixtures/source-to-jar-demo/localimport/{Main.hs,
Greeting.hs} and test_03c semantics are reused read-only, never
duplicated. Retained lowering author owns ONLY NEW
native-hs/native-jar-accept/SourceToJarLocalModuleCheck.hs (plus an
optional NEW local-module README): an acceptance adapter that
fresh-copies the two modules to an owned spaced directory, runs
the pinned native oracle first, then the installed native CLI
both default and -o, compares the copied standalone JAR byte for
byte, and covers helper edit/recompile plus missing-module
failure with publication preservation. No production, harness,
shared, Make, or install edits; no new framework; no heavy
execution until a lease grant. If the driver cannot resolve the
helper module, the leg records the refusal loudly (failing-first
finding, no driver repair in this slice). No overlap with shared
PlanRoute or the static8 RTS qualification. Status PROPOSED, not
dispatched; no qualification claim.

## Reserved: installed-CLI outcome regression (basename RED retention)

Retained lowering and test author owns ONLY NEW
native-hs/native-jar-accept/SourceToJarCliOutcomeCheck.hs: it
exercises the PUBLIC installed native CLI on the UNCHANGED c796
EchoMain, UncaughtMain, and Exit7Main files with filenames
preserved (thereby retaining the actual basename RED), with
independent native runs plus copied plain-JAR outputs against
unchanged check_outcomes.py and cases.json, following the typed
per-child sandbox pattern of cfe and e1. No new framework, no
production, Make, or oracle changes; the existing
SourceToJarOutcomeCheck stays API-only. This is the focused
regression for the concrete bug, not duplicate API qualification.
The author reports actual case counts and UNRUN state and keeps
the original RED evidence. Status PROPOSED, not dispatched; no
qualification claim.

## Reserved: recorded-target family acceptance adapter (plan-target seam)

The compiler records its final admitted map under --trace-phases
as `ghc-jvm-compiler: <class>: plan-target <b-label> <worker-key>`
lines (Main, from the successful Codegen only, no receipt or ABI
change; driver contract in lower_plan). Retained lowering author
owns ONLY NEW native-hs/plan-model/PlanTargetAcceptCheck.hs: for
each ACTUAL committed Haskell fixture (arithmetic, predicate,
chain Main.hs) it runs the pinned native oracle for expected
outputs, takes the frontend-produced JSTG, reads the REAL
first-target record from a --trace-phases compile of that JSTG,
projects via routeWorker with the recorded target, and checks
validatePlan plus the strict receipt shape, then a copied-JAR
differential against the native outputs. No synthetic route-doc substitution for this
runnable result; the existing route legs stay the unit layer. No
new IR, Java, fixtures, or framework; no heavy execution until a
lease grant. Dispatch after the LocalModuleCheck delivery. Status
PROPOSED, not dispatched; no qualification claim.

## Reserved: Int# negate family, SMALL explicit unary seam (profile permits)

Assessment ACCEPTS a narrow unary lane, no ADR or ABI widening.
negateInt# is Int#->Int# with 0-x wrap semantics (pinned
primops.txt): the proposed 17-op plan (w[0] read to slot 2,
ldc 0 plus lload plus lsub to slot 4, write w[0], RETURN 2,
max slots 6) uses existing IR only, and every PlanVerify rule is
arity-free (receiver/fiber reserved pair, word-indexed bank
templates with write index 0, slots from 2, entry label plus
ldc_int 2 and ireturn exit, same (Fiber)I descriptor). The
projector gates the ORIGINAL negateInt# op name exactly (no
pretending -#): exactly 1 int formal and result, closed
reentrant, full operand identity, no dummy arg. Disjointness is
structural: 2-formal lanes refuse 1 formal, case lanes refuse op
bodies. Frozen API: projectNegatePlan :: WantedWorker ->
MethodRef -> String -> String -> JVal -> Either String Plan
(MethodRef, not MethodSpec: one fixed bank admits no remap; the
route enforces msBankX equals 0 and derives the ref, bankY
vestigial under the single production caller). SHAPE BET
RECORDED: no 207 boot doc has a closed direct unary worker, so
the first captured doc must actually be e equals op on
negateInt# or the family is stillborn with no reframe. New ONLY
native-hs/plan-int-negate/{IntNegate.hs, IntNegateCheck.hs,
fixtures/negate/Main.hs}; parent owns route, Encoder, Make.
Capture owed: fresh NOINLINE rawNegate native and JAR; boxed
508c evidence is not admission. Status PROPOSED, not dispatched;
no qualification claim.

## Reserved: Int# chain-three family, SMALL explicit nested-case seam (profile permits)

Assessment ACCEPTS a narrow three-op lane, no ADR or ABI
widening. A direct closed reentrant 2-Int# worker with TWO
nested primitive-Int# DEFAULT cases then an arithmetic tail
(three +#/-#/*# ops total) is refused by every current lane:
MVP/Equal gate on comparison ops, direct-arith and predicate
gates refuse case bodies, IntChain.projectChainPlan demands
exactly one case with direct-op scrutinee AND direct-op tail (a
nested e equals case fails both arithmetic calls), negate
demands one formal. The proposed plan reuses existing IR only
(long bank reads, OLLoad, OLAdd/OLSub/OLMul, OLStore,
writeback, RETURN 2): five 2-long slots at 2/4/6/8/10 occupy
10 non-reserved units, highest index 11, 12 total including
reserved 0/1, within limitMaxSlots 16,
about 30 instructions within limitMaxInstructions 64, one
entry label within limitMaxLabels 16. No new RTS calls,
carrier, opcodes, receipt, or ADR change. Int# only: ADR26
does not cover Word# or other reps, so non-int reps refuse.
Frozen API: projectChainThreePlan :: WantedWorker ->
MethodSpec -> String -> String -> JVal -> Either String Plan
(same contract as projectChainPlan: banks exactly (0,1),
b-label, ns v, full qualified identity, doc/source hash
assertions, validatePlan). Gate: exactly two nested cases,
each one DEFAULT alternative with no binders and alt_type
prim int; outer scrutinee direct op, inner scrutinee direct
op, tail direct op; all three ops +#/-#/*#; both case binders
fresh full identities (complete 6-field ID comparison; ord is
per-name, so a shared numeric ord across different names is
legal) distinct from the formals and each other;
outer binder scoped over inner region and tail, inner binder
over tail only; fixed distinct slots with no reuse, so
lifetimes are trivially safe; everything else refuses. SHAPE
2CASE-3OP RECORDED: the first captured doc must actually be
case(op)/case(op)/op on +#/-#/*# or the family is stillborn
with no reframe. New ONLY
native-hs/plan-int-chain-three/{IntChainThree.hs,
IntChainThreeCheck.hs, fixtures/chain-three/Main.hs};
parent owns route, Encoder, Make. Capture owed: fresh
NOINLINE rawThree x y = (x +# y) *# x -# y at O1 native and
JAR; no synthetic-doc substitute. Status PROPOSED, not
dispatched; no qualification claim.

## Reserved: Int# order/neq case family, SMALL explicit case-arm seam (profile permits)

Assessment: genuine gap, no ADR, ABI, or IR widening. A @case@
scrutinee on @<=#@/@>=#@/@/=#@ is refused by every current
lane: MVP gates @<#@/@>#@ only, Eq gates @==#@ only, the
predicate lane demands direct @e == "op"@ bodies, all other
lanes refuse case bodies. Direct bodies of all six comparison
ops stay in the predicate lane; this lane is case arms only.
Lowering reuses the existing shared @lowerCond@ unchanged:
@<=#@(x,y) T E is @lowerMvpWorker@ on cond (y,x) with
then=E else=T; @>=#@(x,y) T E is @lowerMvpWorker@ on cond
(x,y) with then=E else=T; @/=#@(x,y) T E is
@lowerEqualWorker@ on cond (x,y) with then=E else=T. Frozen
API: projectOrderCasePlan / projectNeqCasePlan ::
WantedWorker -> MethodSpec -> String -> String -> JVal ->
Either String MvpSpec (same bank/identity/hash contract as
projectMvpWorker; the route pairs order into @lowerMvpWorker@
and neq into @lowerEqualWorker@, mirroring the LT/Eq split).
Gate: @e == "case"@, scrutinee a direct op in {@<=#,@>=#@}
(order) or {@/=#@} (neq), exactly one @1#@ arm plus
@__DEFAULT@ in either order, leaf operands, closed
reentrant; refuses @<#@/@>#@/@==#@, direct bodies, and
everything else. Old accept sets preserved verbatim. SHAPE
ORDER-CASE RECORDED per op: the first captured doc must
actually be case(op)/1#/DEFAULT or that op is stillborn with
no reframe. New ONLY
native-hs/plan-int-ordercase/{IntOrderCase.hs,
IntOrderCaseCheck.hs, fixtures/ordercase/Main.hs}; parent
owns route, Encoder, Make. Capture owed: fresh NOINLINE
order/neq workers at O1 native and JAR. Status PROPOSED, not
dispatched; no qualification claim.

## Reserved: plan-auto default seam (typed router-selected native compile)

Assessment: ordinary SourceToJar invokes the Java compiler
directly and never routes; the four native examples are
manual sidecars. The default path cannot reuse
@--trace-phases@ (@~4MB@ exceeds the @1MiB@ stage caps), so
the compiler gains default-off
@--record-targets=\<ownedfile\>@. Worker keys are JSON
objects (spaces/escapes possible), so the record is a bounded
versioned JSON file, never whitespace-split lines:
@{"plan_targets_v": 1, "entry_doc": \<module\>,
"doc_sha256": \<hex of THOSE exact bytes\>, "targets":
[{"worker": \<JVal identity object\>, "owner": ...,
"method": "b\<label\>", "bank_x": 0, "bank_y": 1,
"class": ...}]}@, from the existing Codegen final map.
Banks are fixed v1 constants (every served lane requires
exactly @(0,1)@, enforced by projection refusal); a lane
needing other banks requires record v2. This matches the
established @MethodSpec owner method 0 1@ call pattern. The record
covers ONLY the entry document declaring the
compiler-recorded entry (selected by the exact entry flag),
never last-doc or all-modules-under-one-hash; the worker JSON
fullIdent matches the original binder including optional ord,
and owner and class are both kept (no equality assumption).
Written atomically on FULL success including the JAR
write only (a write failure publishes nothing); strict unique
entries; file at most @1MiB@ with at most 1024 entries;
otherwise the compiler writes an explicit
@{"plan_targets_v": 1, "outside_auto_budget": true, ...}@
marker and @decideAuto@ yields @KeepOrdinary OutOfBudget@
(skipped, ordinary compile stays usable) -- valid target
evidence is never truncated and over-budget never fails the
ordinary program. No label guessing, no pretty-string
parsing, no provisional targets. Parent first writes the
route-classification API in plan-model (exact frozen
signatures):
@data LaneVerdict = OutsideNativeIR | UniqueAdmitted Plan | AmbiguousLanes | LaneLowerRefused@
(one projector Right whose lowering refuses is
@LaneLowerRefused@, distinct from 2+ Rights ambiguity;
diagnostic strings are logs only, never control flow),
@classifyWorker :: WantedWorker -> MethodSpec -> String ->
String -> JVal -> LaneVerdict@,
@data KeepReason = NoEligible | MultipleEligible [WorkerIdent] | OutOfBudget | OutsideNativeLimits@,
@data RecordError = MissingRecord | UnparseableRecord | VersionMismatch | StaleDocSha | DuplicateRows | GhostRow WorkerIdent@,
@data RefuseReason = RouterAmbiguous WorkerIdent | LaneRefused WorkerIdent | BadRecord RecordError@,
@data AutoDecision = KeepOrdinary KeepReason | RecompileOne WorkerIdent Plan | RefuseAuto RefuseReason@,
@decideAuto :: JVal -> TargetRecord -> [(WorkerIdent, MethodSpec, LaneVerdict)] -> AutoDecision@
over the fresh entry doc ONLY. Candidate matching is full
6-field identity between doc workers and record rows; the
admitted plan uses the ACTUAL recorded owner/method/banks
per bound row (never a provisional @b0@, never provisional
eligibility). A missing record file after the required
successful flag is @MissingRecord@ (toolchain error); a
missing per-binding row is declared-scope skip; ghost rows,
duplicate rows, stale @doc_sha256@, and bad bindings REFUSE;
a failing chosen plan REFUSEs. Eligibility decision: only
@UniqueAdmitted@ valid plans count toward NoEligible /
Multiple / One; @LaneLowerRefused@ (e.g. admitted projection
whose native geometry exceeds 16 slots / 64 ops) is
ineligible with typed reason kept, yielding @KeepOrdinary@
(@OutsideNativeLimits@ when it explains the zero) so
existing ordinary programs are preserved -- never a global
refuse, and native PlanModel caps are not relaxed. Router
2+ admissions stay hard refuse; corrupt bindings stay hard
refuse; after @RecompileOne@ any sidecar/replay failure is
hard refuse. The @class@ field names the exact emitted
archive entry (@\<ClassName\>.class@ key string); authors
compare exact strings, no normalization. Required focused
regressions (author): one unsupported oversized worker
preserves ordinary; one selected valid plan with failing
replay cannot fall back. On @RecompileOne@ the parent
SourceToJar writes the owned sidecar and recompiles ONLY
that worker through the same Java writer/assembler; ANY
binding, plan, or replay failure REFUSES, never falls back. No auto-all: fixed-name plan
resources would collide without a new collection contract,
explicitly out of scope. The versioned file is an internal
compiler boundary, not an inventory framework; v1 plan and
6-key receipt untouched. No default activation and no
semantic widening before assembled qualification; no
IR/ABI/runtime change; no startup or speed claim. Parent owns
the Main flag/record write, the classification API, the
SourceToJar invocation plus sidecar/recompile, route, and
Make. Stale-binding closure: @JVal@ carries no byte hash and
Haskell implements no crypto, so the caller passes
@ExpectedBindings@ (doc/source SHAs from the established
provider) into both decode and decide; matching uses
@Jstg.Gate.Ident@ full 6-field identity including optional
ord (planv1 @WorkerIdent@ stays 4 fields for plan/receipt,
decisions return it only after the exact full match). Exact
frozen author-owned surface:
@data ExpectedBindings = ExpectedBindings { expEntryDoc ::
String, expDocSha :: String, expSrcSha :: String }@,
@decodeTargetRecord :: ExpectedBindings -> JVal -> Either
RecordError TargetRecord@ (validates version, entry doc, doc
SHA, row uniqueness/bounds),
@decideAuto :: ExpectedBindings -> JVal -> TargetRecord ->
[(Ident, MethodSpec, LaneVerdict)] -> AutoDecision@
(validates each admitted plan's embedded doc/source
hash/method against expected plus the matched row; no
strings for control). @TargetRecord@/@ExpectedBindings@ are
owned by the NativePlanAuto author, @LaneVerdict@ plus
@classifyWorker@ by parent plan-route (implemented now, ahead
of the author). Class-key accessor (frozen): @targetClasses
:: TargetRecord -> [(Ident, String)]@ returns the exact
recorded (full-Ident, class-entry-key) pairs with no
owner-to-class inference; the parent validates every such
key against the successful ordinary-output archive through
the existing supervised-child inspection tooling (no new
parsing pipeline, no Haskell zip library). Class/archive
binding is a caller obligation verified at assembly, never
claimed from @targetRows@ alone. Suggested authors: one pure NativePlanAuto
author plus one actual public-CLI auto-native acceptance
author. Status PROPOSED, not dispatched; no qualification
claim.

## Adopted: HASKELL-PRODUCED TYPED WHOLE-METHOD PLAN (ADR 0026)

Review findings (pinned sources, no edits): Java still chooses
slots and opcodes (`IrBodyEmitter.emitInline`: hardcoded
`IntFamily` +# emitter, opcode switch, per-node word locals via
the caller `m` allocator), entry/branch/bank/return shape
(`Codegen` prologue, `goto_`/`areturn`, result-bank delivery),
while `Jstg.Model` is a shape summary only (bind name/reps/
rhs-kind/nargs/body-tag/primops — no slots, labels, or typed
instructions). Every future literal/family flag re-pays this
interpretation cost in Java. The scalable seam is therefore a
HASKELL-PRODUCED TYPED WHOLE-METHOD PLAN alongside the unchanged
T1 — not a new public flag per operator or literal.

Frozen plan scope (separately versioned, tiny; revised once
against actual `Codegen`/`Fiber` sources): full binding/input/
profile/ABI/owner+method/descriptor; nonoverlapping physical
slot intervals (cat-2 upper-half TOP); physical JVM ops +
symbolic labels with merge states (empty stack at labels) and
unconditional GOTO; exact physical bank templates
(`load_bank_word`/`store_bank_word` per `loadW`/`writeArgs`,
contract-fixed `return` per `Tail`); exception regions/source
meta empty; forward-only limits/deterministic order. Instance
block ABI (`(Lghcjvm/rts/Fiber;)I`, slots 0/1 receiver/fiber,
first free 2, `ireturn` exit) per the actual `MT_BLOCK` shape;
ZERO invokes in v1, no invented clearing calls. Haskell owns
ALL slots/opcodes; Java does mechanical ClassFile-API replay
ONLY: no `m.alloc`, no IntFamily, no JSTG semantic
interpretation, no invented bank/ABI lowering.

MVP: one actual closed reentrant TWO-rawInt worker with a real
surviving branch and several `+#`/`-#`/`*#`/`<#` ops, full-method
Haskell slots + bank delivery; native/JAR evidence on both
branches, distinct inputs, overflow; malformed label/type/
category-2-slot/descriptor/source-binding refusals. Legacy +1
T1, its refusals, the frozen 7-key receipt, and the explicit
stack are preserved; Goal30 stays blocked.
Carried native oracle (Root sealed, no rewrites): outcome
`0194bdef…354d3f`, SHA256SUMS `0c5bde8c…887c367c22`, 31 files /
37,790,919B under `out/native-plan-bound-20261017/
native-oracle` — source `345785de`, literal-4 and branch_gt
mutants, `$wplanWorker` in all STG dumps, outputs `-1,26,2,
minBound+5` / `2,26,2,5` / `26,27,maxBound-4,-10`. Carry
these exact inputs for the assembled-JAR checks; never rerun
natives unchanged. Plan JVM-candidate external strict replay
next when assembled.

Resolution: the +2 family-selector queue above is FROZEN at
contract level and does not accumulate flags — the general
literal is demonstrated as the first plan instance under this
proposal, not as a second selector. After the tiny contract
freeze, THREE disjoint writers: (a) native plan/types/layout/
lowering, (b) Java decoder/replay/verifier, (c) maintained
Haskell accept fixture/tests; parent owns shared Main/Codegen/
receipt/install only.

Prerequisite (satisfied by ADR 0026 adoption): ADR 0025 is
scoped to the 3-node v0 +1 worker; whole-method plans exceed it.
The concrete contract is drafted as follow-on
`docs/adr/0026-whole-method-plan-v1.md` (Status: Proposed):
exact bounded grammar/limits, v1 ABI profile with reserved
slots, Haskell-semantics vs Java-API split, zero permitted RTS
calls in v1, empty regions/meta, deterministic forward-only
order with refusal vectors, and a NEW protocol receipt
with NO T1 coupling (`lowering-receipt.json` and old T1
untouched). Trust stated normatively: hashes bind inputs only;
native admission/lowering owns semantics with independent
oracles; the Java adapter must not become another JSTG lowerer.
Root RO delta review completed on `5b9e7a79` with no blocking
finding; ADR 0026 is ADOPTED (integrator, operator may revise or
retract). The three-writer dispatch (native model/lowering,
Java decode/replay, Haskell accept fixture/tests) follows from
this adoption; legacy T1 route, frozen 7-key receipt, and the
accepted legacy receipt path stay unchanged.

## References

- docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md, sections 5 and 6
- https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/classfile/package-summary.html
- https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/classfile/ClassBuilder.html

## Canonical-depth coverage decision (ArithInt8 o3blhi79; decided after Demo bounded RO, not before)

Original failure recorded: exact original ArithInt8/O0/FE830 capture `o3blhi79/.../Main.jstg.json` (`abb48786…b75`, 421450 ASCII bytes) refuses at lexical first-refusal offset 7106 — the opening 129th live container, fuel 64797, whole-peak depth 144, 37270 opens+commas (< 65536), max 44 commas, under 1MiB. Unchanged protected `canonical.parse`+`render` PASS byte-exact. Diagnosis is a real supported-depth-128 envelope (local Uncovered), NOT a counter bug, invalid JSON, or token exhaustion; `Main.$cshow` nested nullary binds / local ord 29 are ordinary content. The installed-CLI failure `e17c5001` stands until this decision executes. No constant is raised by this paragraph: Demo first completes fresh bounded RO on the recursive parser plus downstream protections, exact protected-boundary meaning, and needed focused tests. Only then is a maintainable guarded extension chosen, preserving 1MiB / fuel 65536 / width 2048 unless that RO concretely decides otherwise. Scope may extend local Uncovered coverage if allowed, but must never relabel invalid-JSON PASS, alter semantic oracles, hide a bound, or force a pass via source-O1/cached-program/Python-fallback. Hard host caps, the independent oracle, and the original corpus stay unchanged.

## Frozen v1.3 dynamic-count shift seam (Demo final review; minimal, no writer yet)

Only the adjacent template is admitted: initialized-LONG `lload`, `l2i`, shift — plus the unchanged literal 0..63 form. Every `l2i` belongs to that adjacent triple; arbitrary `iload`-fed counts, stores/reloads, and general conversions refuse. All old gates reject `l2i` in raw decode AND in manual validators via explicit per-gate allowlists (never via the global known-ops set, which would silently widen old raw decode). No `PlanJson` change (`cb.l2i()` exists). Claims stay inside native-defined 0..63 (unchecked out-of-range is GHC-undefined; JVM low-6-bit masking is implementation fact, not compatibility). Goal30 stays blocked. The two-formal Int/Word dynamic-shift writers dispatch only once this seam is implemented and reviewed.

## Adopted v1.4 FP addition seam (ADR 0028; adopted and frozen)

Adopted: additive `native-plan-v1.4` with seven typed operations for
Float/Double raw-bit conversion, `fadd`/`dadd`, and added `i2l` alongside the
constrained use of existing `l2i` for the word representation. The exact
stack types, fixed JDK member bindings, closed/reentrant Add source-projector
shape, physical order, and refusal rules are in
`docs/adr/0028-amend-0026-v1-4-fp.md`. The first independent examples are
actual `+##` (`DoubleAddOp`) and `plusFloat#` workers (`Double+`/`Float+`).
The proposed shared producer names are `PlanModel.planGateV14` and
`PlanLower.emitAdmissionV14`; v1.4 retains both the existing dynamic-shift
`l2i` context and the new Float bit-conversion context.
Keep old gates, ABI, banks, receipts,
schema, and plan limits unchanged. Implementation dispatch for FloatAdd
(Luna) and DoubleAdd (Muse workflow) is authorized under this frozen seam. Qualification requires actual public-path JARs
and native-GHC differential evidence over finite boundaries, signed zero,
subnormals, overflow, infinities and NaNs; no signaling-NaN payload or
bit-roundtrip identity claim is proposed. This append does not change Goal 29
status or its existing acceptance criteria.

## Adopted Int# case-tree seam (scoped, no new IR/Java emitter)

Adopted: typed nested Int# case-tree lowering in NEW
`native-hs/plan-int-case-tree/` over the existing AST with the v1 LONG
compare/branches/labels/locals physical ops. The old arm gate refuses
comparison-scrut cases, so the projector REQUIRES a nested comparison and
admits only <#/==# with exact 1#/DEFAULT plus direct +#/-#/*# leaves over
original formals/canonical Int64 literals. Fixed two Int# formals on banks
0,1; slot-6 result; empty-stack joins/forward labels/RETURN2. Refuses
calls/lets/ticks/heap/captures and cap overflow. Frozen pure API:
`projectIntCaseTreePlan :: WantedWorker -> MethodSpec -> String -> String
-> AstDoc -> Either String Plan` (first AstDoc-typed projector).
SourceToJar passes the already-decoded SAME ast+JVal into an additive
`classifyWorkerDoc`/typed route; legacy JVal APIs and all-record/provenance
checks stay unchanged. Existing IR sufficient per fresh read-only
assessment; capture/native qualification owed. Native retained author owns
the NEW directory; shared Route/classifier/Make stay integrator-owned.
Companion bound: the 55-element route tuple stops growing — further lanes
(incl 15 pending families) join an ordinary local list of named admission
outcomes preserving admission-vs-lowering distinction (admitted Spec with
failed lowering STILL counts for ambiguity), all-refusal diagnostic
ordering, no fallback, exact old behavior. This append does not change
Goal 29 status or its existing acceptance criteria.

## Proposed v1.5 saturated tail-call seam (ADR 0029; frozen on Root review)

Proposed: one Haskell-owned unary Int# caller with a single saturated tail
App (`use x = divide3 (x +# 2#)` vs same-doc `quotInt# x 3#` leaf) proving
caller application lowering only. Bounds: same validated raw+Ast, full
7-field identity, `FUNCTION` closed/reentrant `[int] -> [int]`, target
re-resolved against FINAL Codegen entryLabel+BlockSpec
(kind/formalArity/wordArgs 1/refArgs 0), `CONTINUE = 0`, `RETURN2`
unchanged. New versioned gate/template only (`w0`, fixed own-Info,
fixed `Fiber.next`, empty stack, `ldc0`/`ireturn`); receipt schema and
v1–v1.4 semantics unchanged; no new budget class. Additive classifier
(opaque exact-ID `TargetBinding` lookup) and additive replay entry
(Codegen-resolved target); legacy entries preserved. Evidence gate owed:
fresh JSTG must prove arithmetic `DEFAULT` to single saturated tail App.
No consumer dispatch before the freeze; this append does not change
Goal 29 status or its existing acceptance criteria.


## Bounded native-host bootstrap cohort (Goal 0029)

The native Haskell compiler's build host is distinct from the matching GHC
frontend and differential oracle. This cohort uses the already declared flake
GHC0/bootstrap-ghc, GHC 9.8.4:
    /nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4
Wrapper SHA256: 0ad119e7e7e79ae86f133b0219965c9d04a60f26f26096d45c72ff660ac88c26.
Root NAR: sha256-UA6QCIclqk0IswLH5HR19g4kzNSR6K5BbO+09+mUgT0=,
1,485,491,688 bytes. The exact reachable input closure has 48 paths and
3,533,243,360 NAR bytes, bound by bootstrap-closure.json SHA256
21f1f0b33ebc640df00af19f4d758fbbfc5c56efc3f56773491e62ef1f209050
in /private/tmp/jvm-ghc-host-bootstrap-readiness-20261018-js5yy6cb.
Record the actual host package versions, registered paths, tools and hashes.

A read-only official-cache metadata lookup matched the local NAR. It does not
qualify installation, execution, a speedup or compiler compatibility. Local
9.14 builds still stop for sustained host swap. The exact bootstrap is absent
on runners 1, 3, 4 and 5 as of the recorded probes.

Permit ONE bounded provisioning attempt on the selected runner, initially
aarch64-darwin-5.lan, fetching only that closure from
https://cache.nixos.org with normal signature verification retained. No
arbitrary source build, alternate cache, unchecked signature or automatic
retry. The three spent Goal 0028 matching-9.14 local-store transport attempts
remain RED and closed; this is a separately pinned host-tool route.

Provisioning limits: 240 seconds total, including 60 seconds reserved for
cleanup; the fetch gets at most 120 seconds, CPU 30 seconds, 1 GiB observed
RSS, 12 processes, 4 MiB physical logs and 45 seconds without output.
Preserve partial immutable outputs and original failures. Independently bind
registration/NAR/closure/tool results; investigate before any new attempt.

The existing Make native compiler/check targets remain the build route.
Use a fixed committed source cohort, fresh owned outputs and an explicit
host-tool manifest. Compilation retains 600 seconds total, a 90-second
cleanup reserve, 420 seconds per compile phase, CPU 60 seconds, 4 GiB observed
RSS, 24 processes, 32 MiB physical logs, 120 seconds without output, one Make
job and at most four cores. One heavy job globally; no concurrent heavy gate.
Run the heavy work on the runner with its normal host memory/swap/disk and
process supervision. Local SSH/control operations remain small, bounded and
credential-sanitized. Remote supervision, deadlines and owned cleanup must
remain effective if the SSH connection is lost; do not leave unbounded work.
Refresh ownership, leases, host resources and cleanup for actual execution.

Narrow local exception (no acceptance weakened, no cap increased, no retry
of anything RED): permit EXACTLY ONE first-local run of
`native-int-join-check-build` plus the `int-join-check` 868-core binary
ONLY, on the fixed committed 11-module/179814-byte source cohort, using
the already-declared flake host GHC0 `fddf91` 9.8.4 via explicit
`PINNED_GHC`, with fresh owned outputs and no cache or old-artifact
qualification inheritance. Matching 9.14 frontend/oracle, base 4.22,
Java 25, and all protected expectations stay unchanged; this covers no
Route16/Auto/CLI/fresh-source capture/native oracle/JAR, no old
Int/Word retry, and no transport/fetch. The same existing guards apply
as actually enforced: 600s total/90s cleanup reserve, 420s per compile
phase, CPU 60s, 4GiB observed RSS, 24 procs, 32MiB logs, 120s no-output,
one Make job, at most four cores; check-binary runtime 30s wall/CPU60
with heap 384MiB -N1; full 2s census + 1s cleanup with unknown-STOP;
one heavy globally; all host hardcaps. Root may narrow its own
self-imposed local hold ONLY for this cohort after new fresh
host/swap/disk/ownership/FREE-CAS admission; successful 97s Nix census
samples are NOT future stability or admission proof, and all earlier
REDs stay immutable. ANY failure stops for investigation with no
automatic retry. Root freezes the snapshot/controller and reviews the
complete changed delta plus bindings before GO. Rationale: the minimum
11 base-only modules need no JDK/provisioning, the local pinned host is
already available, and the user prefers local. Uses the existing Make
targets and guards; no new framework, goal, or approval packet.

Continuation revision (same cohort, diagnosed phase-budget failure, not
a repeat full default and not a new goal/gate): the first-local run
STOPPED RED at 63.141215083s on the 60s phase timeout during [11 of 12]
with no source/type/warning diagnostic (host 9.8.4 version check passed;
peak 187203584B/6proc/log2204B; runtime 868 UNRUN; terminal 74f3e538
CLEAN; originals immutable). Authorize EXACTLY ONE continuation
(infraretry1) for the SAME cohort, charged against the SAME 420s
cumulative compile ceiling: at most 356.858785s of further compile
remain (420 minus 63.141215083). Whole window stays the ORIGINAL
02:54:34.547836Z to 03:04:34.547836Z with the SAME work cutoff
03:03:04.547836Z and 90s reserve; NO deadline or budget reset, no other
retry/fetch/Hello/Route/JAR reopened. All actual CPU60/RSS4GiB/24proc/
32MiB-log/120s-no-output, fixed 2s+1s cleanup with unknown-STOP, host
hardcaps, and one-heavy stay unchanged. Fresh NEW dynamic admission
plus FREE lease and root ownership are required; Root may use
MIN(remaining cumulative compile, remaining original work time), and
the original deadlines stay binding — preserve shutdown/cleanup
reserves and stop if the continuation cannot fit. Source, flags, and
tool cohort stay IDENTICAL with fresh owned roots for continuation
outputs; carry ONLY hash-bound complete .o/.hi preimages from the
initial owned build with exact source/tool/flag binding while the
originals never mutate; Make may recompile as needed with no cache
benefit claimed. No inherited 868 pass or binary qualification exists;
the passed host-version check may carry its exact binding with no
repeated version probe. Root freezes the minimal controller data,
deadline, and sequence delta, completes changed-delta review plus the
66-binding recheck, then GO. ANY further failure stops with no further
automatic attempt. If the original window expires before freeze and
admission, DO NOT reset it; report the continuation unrun.

Reschedule revision (one unused continuation, not a new attempt): the
original 600s window has EXPIRED with the manual continuation UNRUN —
its READY.GO=false candidate correctly refused launch at
remaining-work <= 25s with no GHC/native process, no admission, and no
lease, so there is NO second actual failure or second build to report.
Reschedule ONLY that unused continuation into ONE additional 480s wall
window that begins ONLY at new fresh dynamic admission AFTER packet
freeze and review, with the 90s reserve INSIDE the 480s. This is an
EXPLICIT additional wall allowance, not a claim the old deadline moved:
the old 600s window and its outcome stay immutable. The cumulative
compile ceiling is STILL 420s with 63.141215083s charged, so at most
356.858785s of further compile remain (the actual job is also bounded
by the new work time). CPU60/RSS4GiB/24proc/32MiB-physical-logs-
CUMULATIVE-old+new/120s-no-output, full 2s+1s cleanup with
unknown-STOP, host hardcaps, one-heavy, and check-binary runtime
30s-wall/CPU60/heap-384MiB-N1 all stay unchanged. NO actual build
attempt beyond the ONE unused manual continuation, no further
automatic retry; all Int/Word/Hello/4-transfers stay CLOSED/RED. Same
11 modules/179814B, same source/flags/tool host 9.8; exactly the 20
complete .o + .hi of the 10 finished deps (Main EXCLUDED — the
sequential GHC pass finished them before Main started) may carry as
hash+mtime preimages while the original objects never mutate, GHC
decides recompilation, and no cache benefit or pass is claimed. The
passed host-version 9.8.4 check may carry its bound
stdout/tool/package/source/terminal without replay. No Route/Auto/CLI/
capture/oracle/JAR/fetch, no full-Goal29 completion or primop counts.
Root prepares a new owned root with minimal return to standard bounded
admission 480 instead of 600; full source/code/profiles normalize
unchanged except deadline calc/data plus the ALREADY-reviewed immutable
logs cumulative and the mutable cache-map clear. Root completes
changed-delta bindings before GO plus fresh actual
ownership/host/swap/disk/FREE-CAS. No more deadline pressure from
preparation consuming the window: the 480s begin AFTER all review.
Root owns the avoidable error frankly: the copied 60s RZM subphase was
narrower than the existing 420s ceiling, and control
preparation/review then consumed the remaining original time — the
initial 63s RED and the manual UNRUN are recorded separately.

Run-only correction permission (diagnosed test-profile fixture
failure, not an automatic retry and not rewriting the first RED):
the rescheduled build PASSED in 16.342472166754s (peak 288161792B,
8proc, empty compiler diagnostics except normal progress; all 10
copied dependency objects RECOMPILED with Flags-changed, NO cache
benefit claimed; fresh binary SHA
386a7d7a9e9054f3e1b416626015c135e68b770230db9b2ab9447919b3b61656 and
receipt built-int-join-core.json). Cumulative build is
63.141215083 + 16.342472167 = 79.483687250s against the 420s ceiling;
NO MORE BUILD or recompile for the next step. The runtime attempt ran
0.437126s and exited -6 BEFORE Haskell main because the dyld sandbox
blocked GMP; the 868 core is UNRUN; terminal 76752d34 is CLEAN with 0
failed census queries. Concrete read-only Mach-O diagnosis (no child,
no program run): the exact compiled binary loads System lib, iconv
(already allowed), and the pinned GMP plus libffi — both ALREADY in
the exact declared GHC0 bootstrap 48-closure, while the copied old-14
native sandbox profile omitted their read rules. Exact literals:
GMP /nix/store/xm36788bm9i0s7fd2x24ny6r215mf59p-gmp-with-cxx-6.3.0/lib/libgmp.10.dylib
SHA e548527653f190c901c8941b05c6f0aac062d5cd76910723e9834e619d1e6d84,
and libffi /nix/store/yakc89h1xr3jzzrlffybpywh3qm0m0mc-libffi-40/lib/libffi.7.dylib
SHA 0ad37f73f209fee12510177b58e94fce172de6d929a32da6ba68da84e563ccb0;
both paths resolve identically with no aliases and load ONLY
/usr/lib/libSystem.B.dylib. No new unapproved library, provenance,
crypto code, or foreign semantics. Permit EXACTLY ONE manual runtime
attempt inside the SAME 03:08:29.871957Z to 03:16:29.871957Z window
(cutoff 03:14:59.871957Z, 90s reserve), with NO reset, NO new wall,
and NO build attempt. Root may add ONLY those two exact read-literal
allow rules for the hash-bound declared libs; fork/network DENY and
all other sandbox guards stay unchanged. Fresh owned root plus the
EXACT 386a7d7a compiled-binary copy with strict build receipt,
source/tool/old-terminal bindings; no rebuild, no repeated
version/source checks. Expected result is exact 868 PASS with final
empty-err-0 under the same oracle. Runtime bounds stay:
30s-wall/CPU60/heap-384MiB-N1/RSS4GiB/24proc/cumulative-old+new-32MiB-
log/120s-no-output, full 2s+1s cleanup with unknown-STOP, host
hardcaps, one-heavy; fresh ownership/host/swap/disk/FREE-CAS
admission required. Include ALL prior physical raw/controller logs in
the 32MiB and bind old preimages immutable. ANY failure stops with no
more automatic attempt. Root freezes and reviews the full two-read-rule
plus run-only sequence/deadline/data and bindings before GO, carried
by the same accepted guards under exact normalization. BUILD spec
permits this repair-harmless sandbox-fixture fix preserving expected
product behavior, and the explicit bounded count honors the older
one-retry cap. Root owns the avoidable old-profile host mismatch and
corrects it directly, not as a new general profile supervisor. The
user-goal functional Hello stays OUTSTANDING; the host-compiler helper
868 run is not JVM compatibility. Source fixes (2 slices, 18 files)
are intaken with 0 primop names and are not qualified by this 11-file
build.

Scheduling carry-over (one unused allowance, not a new attempt): the
bgey runtime candidate stayed GO=false with no admission, job, or
lease, and the original 03:14:59 work cutoff EXPIRED — it is UNRUN,
not another failed runtime, and the old deadlines are NOT extended.
Carry the SAME unused run-only allowance from the paragraph above
into ONE new 480-second wall window that begins ONLY on fresh
admission after complete prepared-input review, with the same 90s
cleanup reserve INSIDE the 480s. Same runtime30/CPU60/heap384MiB-N1/
RSS4GiB/24proc/cumulative-32MiB-old+new-logs/nooutput120/full-2s+1s-
census/unknown-STOP/host-hardcaps/single-heavy; ZERO build/version
attempts; carry the exact 386a7d7a binary and receipt; same ONLY two
literal GMP/libffi reads already approved; exact 868 oracle with
final empty-err-0. Preserve the original first-60s RED, the qualified
16.342s build, the dyld RED, and both old-window unrun preparations
separately. This schedules an unused allowance: no additional runtime
count and no automatic retry, and no old allowance reopens. Any
actual failure STOPS. Same accepted guards and complete changed-delta
review apply, with no broad rereview, approval packet, new goal, or
framework.

Operational budget amendment (adversarially reviewed, BEFORE any new
qualification — not a cap waiver): the 2.202s Hello and 2.443s core
full-query timeouts with 0 output show the hardcoded 2s full census
cannot currently be relied on under load, with cause still unknown.
Permit an explicitly OPT-IN caller-selected full-query deadline of 5s
under ALL of these preserved boundaries, else the change is NOT
authorized: (1) explicit per-call opt-in on the full wrapper only,
default path byte-identical 2s; (2) numeric-query signature and
behavior unchanged; (3) same 1s cleanup with identical
kill-drain-reap-close order, cleanup notes never replacing the
original failure; (4) whole-job hard deadline dominates —
effective deadline is min(5s opt-in, remaining job budget), never
past the cutoff; (5) unknown-STOP preserved — zero-byte
`TimeoutExpired` still raises, staged bytes diagnostics-only, malformed
rows still STOP; (6) REDs immutable — exact argv allowlist,
complete-rows-only, ownership scoping, no-retry, no-cached-census;
(7) telemetry records the selected deadline per row, and a 5s expiry
still classifies `TimeoutExpired`. Risks accepted as bounded and
caller-elected: up to ~+3s per-poll blind interval under load (no
descendant/CPU/RSS/orphan observability inside it), per-poll budget
erosion against the cutoff, and no basis to claim the stall clears
at 2-5s (likely outcome on a true hang is the same loud STOP 3s
later). No memory/CPU/process/disk/log cap increases, no frequency
relaxation. The original 2s control file, all failures, and all
protected expectations stay immutable. No forbidding instruction was
found in AGENTS.md or the operations budgets (RESOURCE-BUDGETS holds
no census-timeout value; Goal 0020 scope is unrelated); goal
discipline is satisfied by this committed revision. Scope NOW is code
plus review only: Root is authorized to implement the new parameter
with focused preserving-default/boundary/failure-cleanup checks in ONE
isolated writer branch owning ONLY `scripts/agent_supervisor.py` plus
one NEW focused test — no live attempt by anyone, no automatic
core/Hello retries, and NO use of the changed guard until a later
explicit bounded actual cohort is named. Preserved-semantic fallback
on record (not adopted): caller-side full-query elision supervised
from the numeric census. Core ran the exact old helper, so nothing
here claims new instrumentation repaired anything.

Bounded operational-guard qualification cohort (named per the amendment
above — the ONLY use of the changed guard; no generic retry permission):
exactly ONE actual 5s-guard run of the SAME carried built 386a7d7a
core-868 binary only (from the strict 9.8 build, 16.342s; NO
build/version/oracle/capture/Route/CLI/JAR), with the same approved
GMP/ffi literal reads, fresh owned root/outputs, and the new committed
helper only. This tests the amended 5s full-query behavior; old
local/Hello/Int/Word/transport REDs and exhausted allowances stay
immutable/closed. Any failure STOPS with no automatic second. ONE 480s
wall window begins ONLY after prepared-input review on fresh admission,
with 90s cleanup INSIDE; core runtime30/CPU60/heap384MiB-N1/RSS4GiB/
24proc/cumulative-old+new-32MiB-log/nooutput120/host-hardcaps/one-heavy.
ONLY the full query opts into 5s on EACH explicit caller, with the 1s
cleanup, full-complete-fresh-rows, unknown-STOP, ownership, frequency,
no-cache, and no-retry semantics preserved; numeric default stays 2s.
A mandatory real absolute cutoff bounds every call, never past the
work cut; the terminal census uses the hard end with its cleanup
reserve. The outer job hard deadline stays effective even under
Popen/callback latency; per-row selected/effective cuts and the
existing default-off phase timers are enabled for THIS cohort
(metadata only, no host args). Admission itself gets a bounded fresh
deadline; all ownership/leases/8-new-host-swap-samples/disk/FREE-CAS
are refreshed, with no future-stability inference. Exact 868 PASS with
final empty-err-0 is required; the old 231 PASS is not qualification.
Nothing here establishes that 5s clears the true host stall — a new
5s expiry remains a `TimeoutExpired` STOP. No memory/CPU/disk/process/
log cap increase, no frequency elision, no unknown-ignore, no new
framework. Root completes the changed-controller delta plus all
source/tool/original-terminal/binary/profile bindings before GO and
then owns the turn; the wall does not start until actual admission.

Named 5s-guard cohort RESULT — functional helper milestone, PASSED
(2026-10-19, Root 81643, EXIT0, lease FREE; NOT broader
compatibility): fresh admission 03:43:31Z (free34, disk39.9GB);
exact carried 386a7d7a binary with source 09c04bef on the GHC 9.8
host ran 868 PASS with final empty-err-0 and exit 0 in 1.052s
(peak 63,913,984B, 1 proc). Terminal efdaee13 CLEAN 03:43:33Z:
2 IDs/2 groups absent, 134 bindings stable, scratch clean, within
480, all 5 guard census rows reaped/closed with no errors; physical
raw/controller/census logs 104703B under 32MiB; all 134 hashes plus
the terminal phase hash independently rechecked; all 5 guard queries
0 errors with max elapsed 0.305342s (max Popen 0.028653s,
communicate 0.274261s), opt-in selected-5/effective-4.969–4.998
with absolute cuts recorded. IMPORTANT: every actual query ran
under 2s, so there is NO evidence the 5s guard cleared the prior
stall — no reliability/speedup/rootcause claim; host-latency cause
stays unknown and the original _x4e0ysi/Hello REDs stay preserved.
No Route/capture/native-oracle/CLI/JVM/JAR or 18-foldl
qualification follows from this 868. The strict 16.342s build PASS
stands separately, as does the first-60s RED.

NEXT named assembled batch (new source/cohort after integrated
WordJoin + 18 imports + new guard — NOT a reopen of old
Int/Word infra-retry-1, the 5th copy, or the qsk1 RED, which stays
immutable): (a) FIRST build the actual native CLI with the declared
GHC0 fddf91 9.8.4 via the existing `native-jar-build` target
(outputs `$(BUILD_ROOT)/native-cli/bin/jvm-unknown-java25-ghc-native`);
the four Int/WordJoin check/route targets stay OPTIONAL
qualification legs as time permits — the check targets build CHECK
binaries, not the installed compiler, and must never serve as CLI
proof; (b) record exactly which corrected modules the actual
compiled CLI/check closure covers, with any absent pruning helper
explicitly UNRUN — no blanket 18-import claim from source or from
the unrelated 11-module core; (c) run the NEW WordJoin 876 core
and the FIRST Int/Word Route 16 each on the assembled routing as
needed; (d) install the new native CLI into a fresh owned COPY of
the validated existing prefix via `install-native-cli`
(boot/frontend/Java resources and exact bindings preserved);
(e) prioritize the actual fresh installed Hello — ONE fresh
default Main.hs compile plus copy-only-JAR runtime via
`native-installed-hello-check` — right after the strict CLI build
and owned-prefix install. Matching frontend/oracle
9.14, base 4.22, Java 25, and installed entry/runMainIO stay;
all existing semantic oracles and cleanup are preserved; no
cached-program substitution, no full-JVM-compatibility claim, no
Python-retirement claim. Opt-in 5s is adopted as the
caller-selected operational profile for THIS NAMED batch only,
under ALL b922 boundaries — helper code/source/mock checks plus
this one actual core cohort have now passed — with unknown-STOP
unweakened and no host qualification for the future. SAME bounds:
600 total with 90 cleanup inside, 420 per-compile-phase, CPU60 /
4GiB / 24proc / 32MiB cumulative physical+telemetry logs /
nooutput120 / one Make job with at most 4 cores / one heavy;
core checks 30 wall with heap384MiB-N1; actual Hello keeps the
existing 390/300 subphase bounds. If all legs cannot fit one
600 window, run the smallest runnable prefix and queue the rest;
no silent deadline/budget reset. Fresh host/swap/disk/process-
ownership/FREE-CAS per actual admission; explicit absolute
cutoffs and phase/deadline telemetry. The new window begins
after freeze at admission, not during coordination. Any manual
new actual Hello after a failure must be explicitly named before
execution; no automatic retry. Root owns the next heavy turn
and binds actuals from the prior qsk packet; Muse runs nothing.

Assembled-batch RESULT — actual source RED, Root 31900 EXIT1,
lease FREE 04:00:37Z (NOT a sampler failure): strict
`native-jar-build` under declared GHC0 9.8.4 exited 2 after
83.258227917s (peak 317014016B, max 6 proc, log 26571B); the ONLY
stderr is the duplicate ProcAdapter.hs:368 discarded-`Any`
`-Wunused-do-bind`/`-Werror` diagnostic — the one-line `_ <-`
fix (`a12a936e`) landed after the frozen snapshot, so no CLI
binary/link/install/Hello exists and the fresh Hello is
explicitly UNRUN. GHC printed 132 module attempts including the
failed ProcAdapter and left 131 complete .o/.hi pairs (last
PlanRoute/NativePlanAuto); `MetadataReachability`/`PrunePlan`
are NOT in the actual compiled closure — no 18-qualified claim;
precise coverage is the logged/built modules only. Terminal
dd9f1fde CLEAN: 266 IDs/3 groups absent, 6059 bindings stable,
scratch clean, within 600, 0 failed queries; 340 guard queries
0 errors, max elapsed 1.899128s — AGAIN all under 2s, so NO
claim the 5s guard cleared the stall and no host-cause /
reliability / speedup claim. All partial objects preserved as
diagnostic evidence; no success claim.

ONE corrected-source cohort (changed committed source, not an
infra-retry launder): exactly ONE actual corrected native-CLI
compile plus manual forward step (owned install via
`install-native-cli`, fresh Hello via `native-installed-hello-check`
only if the full 390 leg fits remaining work, else queue it and
carry the strict build without repeating) after the one-line fix.
Fresh 600 window AFTER full prep/review on fresh admission, 90s
cleanup inside; SAME cumulative 420 compiler ceiling charged
83.258227917, so the corrected compile gets at most
336.741772083s — no compute reset. CPU60/4GiB/24proc/32MiB
cumulative old+new physical+phase/deadline logs/nooutput120/one
Make job with at most 4 cores/one heavy/full-5s-per-call under
b922. All old windows/failures/allowances immutable, no silent
extension; the old source window ended/closed and this explicit
new window is for the CHANGED committed source only. Any failure
STOPS, no automatic retry. Carry hash-bound complete 131
GHC-9.8 dependency .o/.hi preimages ONLY where original module
bytes/tool/flags match; old outputs immutable in a fresh owned
copy; exclude the failed ProcAdapter/Main; GHC may legitimately
recompile — NO cache/speedup claim. Clear the mutable copied-cache
map only AFTER a successful build and before install/runtime,
keeping original preimage bindings immutable. The validated
RZM656 prefix copy/resources/supervisor stay unchanged; install
the new exact built binary via Make and fully bind the new owned
prefix after install; the old prefix is never modified. Routes
and the new 876 stay queued behind Hello. No old Int/Word
retry-1, no 5th GHC copy, no oracle/profile/acceptance changes,
no new goal/packet/framework/review-clock. Root prepares in
parallel and owns the turn; the wall starts at admission.

Functional dependency correction + ONE standalone fresh Hello
cohort (explicit ordering; fresh Hello does NOT depend on
rebuilding the latest GHC0 compiler source or on WordJoin): an
already-qualified installed native compiler and prefix exists at
/private/tmp/jvm-ghc-int-primitive-corrected-focused-20261019-rzm1oqkn/build/installed
(current) — compiler SHA
9a5e51207c28ddebb093565837dd1b652c1a618aa35af5ba823959670de3a561,
656-file receipt SHA
2611958c1edddd8a1d4f1fe9294dde2c7c1f36fd97b587227001217fc94cdcc3,
terminal
53e9ebce2bcbb7db350ab5868fa9a196a703b55f4406a86d7d6fcafd701895a2
(read-only; no version claim about the old binary's host-bootstrap
beyond its receipt). This cohort performs NO compiler rebuild and
NO install: reuse the existing maintained
`native-installed-hello-check` /
`NativeInstalledCliBasics.test_01_fresh_hello_outside_checkout`
with its exact qsk5bbp1 assertions, compiling a fresh supplied
Main.hs and copying ONLY the resulting JAR to another directory —
not a replay of a cached Hello program. The original qsk
2-second observer RED and its incomplete output stay preserved.
Fresh owned root; fresh ownership/lease/resources/cleanup
admission; 600s outer cohort with 90s cleanup reserve; ONE
390s test leg with its existing 300s compile cap. Carry the
unchanged bound acceptance inputs/verdicts and the qualified
prefix read-only; no library/IR/oracle weakening; no generic
retry. Use the reviewed full-census 5s profile with a real
absolute job deadline per mvxlo9sn; the old-prefix compiler
sandbox rules come from qsk, NOT from mvx's owned-build-prefix
sandbox. A failed or unknown sampler remains STOP. The earlier
5s run established NO stall fix or speedup (every query finished
below 2s). Matching pinned source frontend/oracle and Java 25
stay mandatory. Root prepares/reviews the changed controller
delta and executes the one heavy job after this named scope;
Muse and children do source-only work while Root owns it.

Standalone fresh-Hello RESULT — actual functional CPU failure,
Root exec32240 EXIT1, heavy FREE 04:23:27Z (NOT a sampler issue):
the maintained test compiled a fresh Main.hs but source-to-jar
refused with compiler ProcExit152; the supervisor tool-terminal
carries si_code2 si_status24 = SIGXCPU. Fresh Main.jar ABSENT —
no runtime/Hello claim. Leg 87.609174166s, peak 1,089,732,608B,
max 8 proc, stop_reason None, no swapping; 340 census queries
0 errors, max 1.420116s. Terminal 77d00d68 CLEAN: 314 IDs /
134 groups absent, 3647 bindings stable, scratch clean, within
600, FREE. Original CPU60 shell and all diagnostics preserved.
Foreign/coercion refusal lines in the retained stderr precede the
signal but are NOT proven causes — not labeled as missing Hello
dependencies. No blind retry, no CPU raise.

ONE existing-timers diagnostic cohort (measurement after a
concrete CPU failure, not a retry or optimization): ONE fresh
--timings source compile under the ORIGINAL bounds (CPU60 /
compile300 / 390 leg / 600 total incl 90 cleanup) with reviewed
query5 and a real cutoff, using the already-committed
PipelineTiming/JarMain --timings and SourceToJar JvmEmission
timers (RZM JarMain e3316d6f / SourceToJar ee3d3861 /
PipelineTiming e7dfbee4 match the RZM source receipt; the native
binary contains --timings; compiler JAR a7ed contains
--trace-phases but native --timings does NOT currently forward
it — no new instrumentation needed for initial phase
measurement; the maintained new timing singleton may be used
when delivered). Same unchanged RZM compiler/656 prefix
read-only; owned fresh source/streams; matching frontend/JDK; no
compiler rebuild/install; no default-acceptance expectation
change; no CPU raise. Partial/incomplete phase records remain
measured observations, never a pass. Pin the failing compiler
stage and recorded native-C supervisor semantics before any fix;
no optimized change from code-reading or call counts alone. The
a12/a835 warning fixes still need their own strict build but
must not displace this diagnosis. Prior GHC0 charge stays
152.0453 of 420, no reset. Root owns preparation/execution; no
GHC/JVM by Muse/children until Root announces release.

Timing-measurement RESULT — Root 32603 EXIT1, heavy FREE
04:42:59Z: fresh compilation SUCCEEDED and published Main.jar
(compile-timings.json rc0, issues[], 13 COMPLETE phases;
retained JAR 14,037,130B SHA
1257798333b9b43be0faaef238b58035a445665b25a4735b29d1ade776100b1c;
fresh original Main.hs unchanged). The maintained singleton
then STOPPED at 101.992832125s on sustained-bidirectional-swap
under the unchanged host guard, BEFORE any retained runtime
result — no observed -jar child identity, no run streams, no
Hello verdict. Peak 1,197,817,856B, max 8 proc, log 2567B,
exit-15; no RSS-cap or sampler failure. Terminal 4a522fe6
CLEAN: 354 IDs / 146 groups absent, 3661 bindings stable,
scratch clean, within 600, FREE; 497 query records 0 errors.
Original 8c CPU RED and this whole-cohort RED preserved. No
claim the timing flag fixed the CPU failure or gives speedup;
no code optimization occurred; prior CPU variation unexplained.
Measured phase JSON
ab838e7c0108a7a07ae61b212c7588e59d35de5ccf5d8d047bace19e30ed3af0:
resource-digests 35.127556s, jvm-emission 28.425892s, assembly
16.425186s, frontend 0.614694s, native-full-validation
0.014071s, schema 0.164294s, jdk-probe 0.161380s, three
source-digest 0.161386/0.156677/0.158814s, publication
0.026569s — all actual returned records, not proof each phase
is semantically successful alone; the compiler command record
plus JAR are the independent proof. Runtime signal/cleanup
qualification outstanding. Default no---timings installed
compile still NOT qualified — this is not substituted for it.

ONE bounded runtime-only cohort (next functional milestone):
run THIS newly freshly compiled JAR (SHA 12577983 above) in an
unrelated owned directory using the exact recorded Java25
`-jar Main.jar`, clean env, existing deny-default guest
profile, with NO checkout/compiler/prefix/cache/frontend
access and automatic native/signal options. Carry exact
source/tool/JAR/entry bindings; do NOT recompile merely to
reach runtime. Runtime<=120 / CPU60 / RSS4GiB / 24proc /
32MiB / noout120; total 240 incl 60 cleanup; reviewed query5
with actual deadline; lease + fresh ownership/resources/
cleanup. Root checks host recovery and fresh dynamic
admission first, preserves all hard caps, local preferred;
runner1 (exact Java25 present) is fallback for the runtime
artifact ONLY — distinct from the four CLOSED GHC-closure
transports, no Nix provisioning/fetch/reset. This is not a
cached-Hello demonstration: the source compiled freshly in
this attempt and all raw source/command/phase/tool receipts
stay bound; compiler default acceptance still owed. One
copied-JAR launch is next; second launch/signals/args stay
later explicit acceptance. Root prepares and executes; no
execution by Muse/children.

FUNCTIONAL MILESTONE PASSED — Root 3844 runtime-only cohort
afd20770 EXIT0, heavy FREE: the exact fresh-source JAR
1257798333b9b43be0faaef238b58035a445665b25a4735b29d1ade776100b1c
ran as recorded Java25 `-jar Main.jar` from an unrelated owned
cwd under the deny-default guest profile. Stdout EXACT 11B
`Hello JVM!` LF (SHA
78ef7c878ff2dda67b60689f5b014f729a21efd99c08491e127a8e24f8725a00),
stderr 0, exit 0, 18.853184542s, peak 997556224B, 1 proc, log
11B, no STOP; no remaining extracted native assets. Terminal
6b8e7a85 CLEAN 04:53:41Z: 2 IDs / 2 groups absent, 31 bindings
stable, scratch clean, within 240, FREE. Source compiled
freshly in prior 32603 with --timings; no manual entry/native
properties; no checkout/compiler/cache/profile exposure to the
guest. Compiler-recorded entry stays :Main.main in Main, IO
true; normal JarMain/runMainIO/Loader/shutdown exercised, no
numbered-name bypass. Original whole-32603 swap RED and 8c CPU
RED unchanged. Default no---timings compile, second launch,
signals/args/exception/exit qualification still owed; no broad
compatibility/speedup/goal-completion claim.
Resource transparency: the pre-run 60s diagnostic observation
2f3c8b5p returned passedFALSE (extra diagnostic needed a clear
final sample) — that false result stays bound, NEVER accepted
as admission or rewritten; established fresh admission/live
guard criteria unchanged. Actual runtime admission freshly
passed at 04:53:21Z (free33, disk29.29GB; 8 current samples,
ownership/lease/disk), no cached recovery; the sustained
5-sample hard stop held throughout. No cap waiver or threshold
edit. Controller delta normalized accepted
guard/sealer/launcher byte-equal; data 240 incl 60, runtime
120; exact guest profile from existing jvm_sandbox.profile
(copied JAR / observed JDK / owned work / cwd only).

SECOND launch cohort (explicit two-launch requirement, not a
broad suite or recompile): run the SAME fresh artifact SHA
12577983 again — first pass carried exactly — with separate
new owned outputs, same 120 / CPU60 / 240 incl 60 / query5 /
owned clean-env guest profile / fresh admission. Root
executes; no GHC/JVM by Muse/children yet.

Current-source strict batch RESULT — all THREE builds PASS in
one serial Make (141 CLI + 138 verifier + 12 batch stages,
101.389961584s, peak 699547648B, max 8 proc, no STOP); native
binary SHA 82c62e0f5c577195252e302ea2dfc3c0be2955d074eb375e1f4f11d1f32bcfb4.
Ledger now 253.43527379166335 charged / 166.56472620833665
remain of 420 — no more GHC needed for the current
candidate. Install first attempt RED 0.326s on test-x of the
frozen supervisor (host 755/X_OK/hash e403 unchanged; same-cwd
shell test-x rc1 vs exact supervisor process-exec literal rc0 —
fixture, not product/oracle); continuation c44h3hve reused all
3 binary hashes with no GHC: install PASS 0.178448875s,
verifier/pair 18/18 PASS 0.30298s, batch binding 9/9 PASS
0.17546s, empty err. Terminal 6d7323b8 CLEAN 05:16:12Z (5
IDs / 5 groups, 5783 stable, queries closed 0 failed). Owned
prefix .../jvm-ghc-native-batch-install-corrected-20261019-c44h3hve/build/installed
(656 receipt
e936660793245fc5011ddb1c3b1efed594f9447c78a5b67b708d7ea55b23ad98);
original RZM untouched. Strict+integrity+install ONLY — not
runtime or perf.
Current-default Hello cohort ACTIVE Root26567
(.../jvm-ghc-current-batch-default-hello-20261019-6ygk1are):
3654 inputs, 11-file exact acceptance closure, 656 prefix
verified, candidate 5783 post-rehashed. Installed native
Main.hs with NO --timings to fresh Main.jar to copied-only
Java25 -jar; CPU60/compile300/390 leg/600 incl 90/query5
actual deadline/caps/fresh admission; no rebuild. Required
unqualified default path, not cached Hello; two-launch
125779 PASS carried separately. Default wall alone is not a
phase finding; speedup UNMEASURED until the separate timers
comparison.

Default-source-path RESULT — PASS Root26567 (source 651 /
native 82c): installed native Main.hs with NO --timings
freshly compiled f905 to JAR 12577983; copied-only Java25
-jar from unrelated cwd gave exact 11B Hello JVM! LF
(SHA78ef7c87), empty runtime err, exit 0, no assets. Whole
singleton 64.993025500s, peak 1252982784B, max 8 proc, no
STOP; terminal 8fdf23ac CLEAN 05:18:30Z (31 IDs / 15 groups
absent, 3662 inputs post-rehashed stable, 319 queries 0
failed). User-visible default native compilation now
qualified for THIS source/profile. Prior CPU/swap REDs
unchanged; no broad compatibility/new-primop/speedup claim.
Timings-singleton comparison against same 651/82c/e936
prefix under original CPU60/300/390/600/query5 bounds is the
required post-change measurement (old 35.127556s vs new
phases unknown); no causal/startup/warming claim from the
default wall. Root owns the heavy turn.

Post-change measurement RESULT — PASS Root99889 (same
651/82c/e936): fresh compile with 13/13 COMPLETE phases and
empty issues to the SAME JAR SHA + f905 source, exact copied
Hello 11B/emptyerr/exit0. Profile 7611cf9a: resource-digests
1.093420s (old ab838 35.127556s), emission 22.624718s,
assembly 12.222677s, frontend 0.410264s, full-validation
0.012518s, others <0.16s. Whole 51.782475458s, peak
1279787008B, no STOP; terminal decf992b CLEAN 05:23:01Z (30
IDs / 14 groups absent, 3678 inputs stable, queries closed).
Supportive phase reduction for the batching hypothesis —
SINGLE before/after with host warming and other phases
changed, so NO causal/settled-state/startup-speedup claim and
no default-wall-equals-profile claim. Integrity/security
checks intact; no further optimization from counts. Java
--trace-phases exists for finer emission instrumentation
later; no source churn now. Changed/args group ACTIVE
Root26179 (admitted 05:28:12Z, 390 group/600 incl 90,
CPU60/300/query5, 2 tests + 3 compiles + 3 launches,
fail-fast; frozen oracle is 13B `Hello Again!\n`, not 12B —
correction recorded here, original metadata preserved).

ONE named current-source assembled strict cohort (for Root
preparation AFTER the source fixes below; do NOT execute from
this record): strict GHC0 `native-jar-build` of the current
committed source (warning fixes a12/a835 + batched-verifier
pair wiring + unused-import removal + pair parity checks),
then the batched-verifier/pair focused checks plus the owned
install candidate. SAME cumulative 420 compiler ledger:
152.04531220812351 charged, 267.9546877918765 remaining — no
reset, no cap increase. Current full-query5 with actual
deadline and all existing bounds (CPU60/4GiB/24proc/32MiB/
nooutput120/one Make job ≤4 cores/one heavy). After it, the
default fresh-source Hello plus a --timings comparison is the
next functional compiler result; the prior --timings compile
success is NOT default-compile qualification. Keep the
required second JAR runtime separate from any recompile or
candidate build. No throughput/speedup claim before
same-profile measurement.

The matching 9.14 frontend/oracle, base 4.22 target sources, JSTG/RTS ABIs,
Java 25 profile, protected artifact/deriver/oracle tests and all acceptance
meaning remain unchanged. No existing admission, partial compiler objects or
qualification is inherited merely by changing the host compiler. Qualify the
fresh native binary, focused checks and installed fresh-source/JAR behavior
before reporting outcomes. Java/backend dependencies may carry only with
explicit exact bindings and the gates they actually support. No push.

## Upstream GHC testsuite harness integration

Operator direction, 2026-10-18: reuse the pinned upstream harness as the main
GHC conformance route. This is an implementation milestone under active
Goal0029; prepare and exercise it now rather than waiting for Goal0017's
release campaign. Preserve the native compiler direction in Goals0029/0030,
the current Java25 application profile and useful concurrent source work.

The current pinned GHC source is
`2c2ebfa8a18a017f023d3681efc98e6731281abd`. Its testsuite already supplies
compiler selection (`TEST_HC` / `config.compiler`), cross-target configuration,
`--target-wrapper`, `all.T` discovery/actions, test ways, input/output handling
and result comparison. Relevant upstream seams are `testsuite/mk/test.mk`,
`testsuite/ghc-config/ghc-config.hs`, `testsuite/config/ghc` and
`testsuite/driver/{runtests.py,testlib.py,testglobals.py}`. Reuse those seams
against the matching pinned sources instead of creating another general
testsuite framework.

Implementation progression:

1. Reconcile the existing compiler-driver, packaging and testsuite owners.
   Muse retains shared driver/build integration. Supply the GHC-compatible
   invocation/probe surface needed by an initial upstream run, including the
   relevant `--make`, `-o`, `-v0`, compiler/version/capability queries, package
   information and per-test flags. Use the existing installed compiler pipeline;
   a thin testsuite-only adapter may bridge conventions while production driver
   support grows. Never silently discard flags or report the native frontend's
   host capabilities/packages as proof of JVM-target support.
2. Configure truthful JVM-target capabilities and an upstream target wrapper
   that launches the actual produced JAR with `java -jar`. Preserve program
   arguments, stdin, stdout, stderr, exit status and applicable signal behavior,
   along with existing bounded supervision and owned cleanup. Preserve the
   compiler-recorded entry, `runMainIO`, explicit stack, Loader/Linker and
   shutdown checks. Do not substitute cached programs or generated binding names.
3. First demonstrate an already covered upstream `compile_and_run` case through
   the official harness using fresh source and the installed target compiler.
   Then add a documented root Make target (planned name
   `ghc-testsuite-check`, not implemented by this note) for bounded upstream
   selections and the resulting report. Start with the normal way where
   applicable in `primops/should_run` and `codeGen/should_run` (227 live
   declarations at this pin), honoring each original action, options and expected
   behavior rather than forcing every declaration into a simple run recipe.
4. Account for every declaration in that initial scope, then expand through
   the remaining upstream directories and applicable ways. Keep upstream
   expected-pass/expected-fail, unexpected-pass/fail and skip results; also
   report compile failures, runtime/differential failures, setup failures,
   unsupported cases and unrun cases with reasons and explicit test/way
   denominators. Unsupported capabilities need a concrete target rationale;
   an observed semantic failure is not permission to exclude or weaken a test.

Keep the existing `scripts/testsuite_exec_route.py` and focused regressions
for independent native-GHC comparison and defect reproduction; they do not
replace upstream discovery and execution. Preserve protected upstream
sources, flags, expected results and normalizers. Bind reports to the actual
compiler, tools, libraries, source revision, JSTG/RTS ABIs, JDK/OS/architecture
and target profile; historical passes across different builds are not one
current-profile pass rate. Missing setup or skipped execution cannot satisfy
an execution milestone.

Use focused checks and one heavy job at a time under existing hard limits;
source-only adapter/driver preparation can proceed while qualification is
resource-blocked. Python in the upstream development/test harness is allowed
and does not restore an installed production-compilation Python dependency.
Record the reconciled owner, paths, next runnable result and concrete blocker
in Goal0028's existing CURRENT roster at implementation dispatch. No new goal,
approval packet or orchestration framework is required. This planning addition
claims no harness execution or expanded compatibility, changes no existing
acceptance criterion, and leaves Goals0017/0030 blocked on their real outcomes.

### Initial JVM normal-way adapter slice (2026-10-18)

The first upstream-harness case is unchanged codeGen/should_run cgrun003,
normal way, with the original source, declaration and expected output. Use
an explicit JVM-target common recipe of `-O0` for this initial configuration.
This does not qualify GHC's native test.mk/Hadrian lint/diagnostic recipe.
Every supplied per-test option and TEST_HC_OPTS value must be forwarded with
its meaning preserved or clearly refused; the adapter must never discard
unsupported flags. Native-driver lint/diagnostic forwarding remains a
concrete prerequisite for the broader recipe, not a claimed capability.

The two test-tool boundaries share GHC_JVM_TEST_COMPILER, an absolute
installed native compiler command. Compiler resource/profile queries and
the wrapper's JDK come from that same installation, never ambient host
GHC/package information or JAVA_HOME. The target wrapper receives TARGET
followed by program arguments and execs the recorded Java 25 on the actual
produced JAR, preserving streams, process identity and applicable signals.
The current packaged runtime does not parse RTS controls: effective RTS
markers or nonempty GHCRTS require an explicit unsupported refusal, not
silent removal or delivery as ordinary getArgs. Preserve literal arguments
after the upstream '--' escape. Outer admission, supervision and resource
limits still apply. The trusted harness/controller stays outside the guest
sandbox. Compilation requires the caller-bound absolute
GHC_JVM_TEST_COMPILER_PROFILE; target execution requires
GHC_JVM_TEST_RUNTIME_PROFILE. Each boundary execs sandbox-exec once with
its corresponding profile and refuses missing setup. The actual run manifest
and admission bind profile bytes, owned paths and tools; existence or an
environment flag alone proves neither admission nor qualification.
This source preparation is not an executed-harness or
compatibility claim; the first real run requires an admitted bound cohort.


## Additive unary FP negation source family (existing v1.1)

Goal 0029 authorizes an isolated implementation of this separate source
family, following fresh read-only review by sized_word_shift and source
assessment by upstream_normal2 on the current cf9b7d69 cohort. Muse retains
shared-file integration. Goal status and acceptance criteria do not change.
ADR 0028's addition projectors and all existing gates remain unchanged.

The frozen API in NEW `native-hs/plan-fp-negate/FpNegate.hs` is:

```haskell
projectFpNegatePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
```

The projector selects one fully qualified original, closed, reentrant top
worker with a lifted binder and exactly one ordinal-bearing local formal.
The formal, closure result and body result must agree on exactly `[float]`
or `[double]`. The body is exactly the corresponding pinned primitive,
`negateFloat#` or `negateDouble#`, applied to the same full formal identity.
Context, captures, dead-end workers, literals, aliases, calls, cases, foreign
operations and representation mismatches refuse.
The only admitted nonprofiling closure cost-centre markers are `current`
and `dont-care`; `caf`, `singleton`, unknown markers and every `AstTick`
refuse. This restriction applies only to this new source family.
The caller still owes canonical/schema/header/semantic validation of the same document and exact
source/document bindings; hashes alone do not establish correct lowering.

Use `MethodSpec`, existing `emitAdmissionV11` and the existing physical LONG
vocabulary. Fix banks X0/Y1; read w0 into LONG slot 2, compute into LONG slot
4, store w0 and return RETURN2. Slots 0/1 stay reserved. Float computes
`(x xor 2147483648) and 4294967295`; Double computes
`x xor (-9223372036854775808)`. Float's upper 32 bits are zero. The 19/17
physical-op estimates are size bounds, not performance findings. There are
no calls, branches, safe points, FP locals, FP/bitcast operations or Java
stack state. This adds no opcode, gate, carrier, schema or ABI and does not
broaden an existing source projector. ADR 0027's generic LONG bitwise
operations and accepted unary Word64Not/SizedWordComplement establish the
physical seam; the new projector supplies the separate source proof.

The retained author owns only NEW `native-hs/plan-fp-negate/**`, including
`FpNegateCheck.hs` and `fixtures/{float,double}/Main.hs`. Shared route,
registration, Java replay, Make, inventory and manifests remain Muse-owned.
Keep source/refusal tests and actual Haskell fixtures in the repository.

First prove the NOINLINE fixture's actual producer shape; capture and
unique route eligibility are currently unproven. If the captured source
shape differs, diagnose it rather than broaden admission. Qualification
requires actual compiled Haskell and independent native GHC results:
exact finite, subnormal, maximum finite, infinity and signed-zero bits;
NaN-class outcomes under the declared convention, retaining raw native/JVM
observations. No signaling-NaN quieting, payload/sign preservation or raw
native NaN-bit equivalence is claimed. Source-only work is not qualification.

Review bindings: ADR 0027 `6e6d973ef1d8136801514ea2e635002fa45d11f1c016a73da85e35db66b15883`;
ADR 0028 `1e19520a73a375e3ffb24c925723632892b246b3034282b2fc1bfd495a16f6eb`;
PlanModel `eed2fe4e2a3c8d1badc41187b9e7f2ca3d63d8ab7d5d1469dbf633522c066045`.
Pinned primops are DoubleNegOp at line 1167 and FloatNegOp at line 1345.


## Additive source family: raw FP bitcasts (BUILD)

A separate direct-source family may use the existing v1.1 LONG word-bank seam.
This does not widen ADR 0028's Add-only source projectors, change an IR/ABI,
or admit Java/FP numeric conversions. The exact pinned operation table is:

| Original primop | Formal rep | Closure/body result rep |
|---|---|---|
| `castFloatToWord32#` | `float` | `word32` |
| `castWord32ToFloat#` | `word32` | `float` |
| `castDoubleToWord64#` | `double` | `word64` |
| `castWord64ToDouble#` | `word64` | `double` |

Frozen API: `projectFpBitcastPlan :: WantedWorker -> MethodSpec -> String ->
String -> AstDoc -> Either String Plan`, in NEW `native-hs/plan-fp-bitcast/`.
Select one fully qualified original lifted top, closed reentrant closure,
current/dont-care context, one ordinal local and its exact complete-ID VAR
operand. Require the table's distinct input/result reps and original op.
Refuse captures, ticks, dead_end, literals, aliases, calls, cases, lets,
other operations/reps and ambiguous identities. The caller supplies the SAME
bounded, fully validated original document and exact source/document bindings.

Use uniform `native-plan-v1.1`, fixed X0/Y1, reserved slots0/1, LONG slots2/4,
word-bank0 input/output and RETURN2. Both 32-bit directions AND4294967295
(17 physical operations); both 64-bit directions copy the LONG (15).
Old-ops-only v1.1 retains its gate, as ADR0027 requires. No Java call, floating
materialization, safepoint or new stack state is introduced.

Require **exact raw bits for every value, including NaN payload, sign and
signaling bits**. Arithmetic's NaN-class convention does not apply. Fixtures
must observe immediate raw inverse casts/word output without FP arithmetic,
comparisons or canonicalizing conversion. Retain any native/JVM mismatch as a
failure or unsupported result pending a decision; do not normalize it away.
Each original NOINLINE program requires fresh pinned-GHC capture, automatic
unique selection, exact plan/source/full-ID/method attribution and native
differential comparison of two copied standalone JAR runs through runMainIO.
Actual producer shape, uniqueness and runtime results are BET/UNRUN.

Two read-only source/carrier checks found this table consistent with pinned
primops2c2ebfa8 (vendor SHA256 `8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a`),
StgToCmm/Prim.hs (`a7b483ea740c0d9415e865b9b14d7d879608acc176630c26678923690e044110`)
and the existing raw LONG carriers. They are source findings, not qualification.
Module/check/fixture paths are family-owned; shared routing, build/install,
metadata and inventory remain integration-owned. Muse retains live integration.
Existing goal criteria/status and older source envelopes remain unchanged.

## Additive unary FP absolute-value source family (existing v1.1)

Goal0029 authorizes NEW `native-hs/plan-fp-abs/**` after two fresh read-only
source/carrier checks. Muse retains live integration. No existing criterion,
status, gate, source envelope, opcode, carrier or ABI changes.

Frozen API: `projectFpAbsPlan :: WantedWorker -> MethodSpec -> String ->
String -> AstDoc -> Either String Plan`. Select one fully qualified original
lifted top, closed reentrant closure, current/dont-care context, no captures,
ticks or dead_end, and one ordinal local formal. Require exact complete-ID
VAR use, matching singleton formal/closure/body reps and exactly the original
`fabsFloat#` (`float`) or `fabsDouble#` (`double`). Other shapes refuse;
do not broaden admission when an actual producer shape differs. The caller
owes the SAME bounded, fully validated source document and exact bindings.

Use uniform `native-plan-v1.1`, existing `emitAdmissionV11`, X0/Y1,
reserved slots0/1, LONG slots2/4, word-bank0 input/output and RETURN2.
Float AND2147483647; Double AND9223372036854775807. Both use 17 physical
operations, with no FP materialization, calls, branches or new stack state.
Float upper bits are zero. The model clears the sign and retains remaining
bits; native arithmetic qualification requires exact non-NaN magnitude bits,
including both zero signs becoming +0, subnormals, finite limits and infinity.
Observe NaNs as NaNs under the existing arithmetic convention. This is NOT
qualification of raw fabs-to-bitcast NaN sign/payload/signaling compositions;
those require separate exact-bit evidence/decision. Preserve every raw
bitcast requirement, existing oracle/normalizer and emitter golden.

The author owns only the new family module, check and original
`fixtures/{float,double}/Main.hs`. Separate E2E ownership may use a NEW
family test; shared route/build/metadata remain integration-owned. Freeze
original NOINLINE fixtures before writing the E2E consumer. Fresh capture,
unique automatic selection, full source/document/worker/method attribution,
independent native comparison and two copied standalone JAR launches through
runMainIO remain BET/UNRUN. Source models are not execution qualification.

Pinned primops2c2ebfa8 vendor SHA256
`8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a`;
StgToCmm/Prim.hs maps fabs to MO_F32/F64_Fabs. AArch64 emits FABS
(CodeGen SHA256 `397dd7c3397c9bfba2c9ce663bd499ad5dc28d19e781c0a3985d52b61fab1b08`);
x86 and current Java families use sign-clear masks. These are source findings,
not retained native/JVM NaN-bit evidence or a broader compatibility claim.

## Separate FP subtraction source family (BUILD; unchanged v1.4)

After two fresh read-only source/stack assessments, authorize preparation of
NEW `native-hs/plan-fp-subtract/**` under Goal0029. This is an explicit separate
source-envelope decision. ADR0028's original Add projectors remain Add-only,
including their subtraction refusals, fixtures and independent oracles.
No gate, opcode, carrier, ABI, threshold or existing acceptance meaning changes.
Muse retains live integration and source-family registration ownership.

Frozen API: `projectFpSubtractPlan :: WantedWorker -> MethodSpec -> String ->
String -> AstDoc -> Either String Plan`. Select one fully qualified original
lifted top, closed reentrant current/dont-care closure, with two DISTINCT
ordinal-bearing local formals. Require the original ordered complete-ID VAR
operands, singleton matching formal/closure/body reps, and exactly
`minusFloat#` (`float`) or `-##` (`double`). Refuse captures, dead_end,
ticks, literals, aliases, swapped/repeated operands, calls, cases, lets,
foreign operations and all other shapes. The caller owes the SAME bounded,
fully validated original document and exact source/document/target bindings.

Use existing `emitAdmissionV14` and uniform `native-plan-v1.4`, X0/Y1,
reserved slots0/1, LONG slots2/4/6 and word-bank0 result/RETURN2. Read banks0/1
into slots2/4. Before converting either operand, emit
`lload4; ldc_long SIGN; lxor; lstore4`, SIGN2147483648 for Float or
-9223372036854775808 for Double. Then use the unchanged ordered left/right
Add conversions, fadd/dadd and return conversion. Float's
`lload,l2i,int_bits_to_float` adjacency and
`float_to_raw_int_bits,i2l,ldc_long4294967295,land,lstore6` stay exact.
Double uses long_bits_to_double and double_to_raw_long_bits/lstore6.
Both store/reload the right LONG before FP materialization; no swaps,
FP locals, generic calls or new stack state. Float34/Double29 physical ops,
one label and eight occupied slots fit existing64-op/16-slot limits.
This is feature lowering, not a measured performance improvement.

JVMS25 specifies subtraction as equivalent to adding the negated right
operand ([fsub](https://docs.oracle.com/javase/specs/jvms/se25/html/jvms-6.html#jvms-6.5.fsub),
[dsub](https://docs.oracle.com/javase/specs/jvms/se25/html/jvms-6.html#jvms-6.5.dsub)).
Qualification still requires fresh original compiled Haskell and independent
native GHC, exact non-NaN bits and NaN-class observations in these NEW
fixtures only. Cover all four signed-zero pairs, unequal/reversed inputs,
cancellation, subnormal/normal boundaries, midpoint ties, overflow, infinities,
and NaNs in either/both positions. No raw NaN sign/payload/signaling
composition or FP-status equivalence is claimed. Preserve old Add and raw
bitcast tests unchanged. Discriminate missing/wrong/left sign flips, operand
reversal, wrong reps/identities, Float mask/conversion and gate/layout mutants.

Freeze two original NOINLINE fixtures before E2E consumption. Family module,
check and fixtures are author-owned; a separate NEW E2E test is disjoint.
Shared routing/build/metadata remain integration-owned. Producer shape,
automatic uniqueness, full method/entry/runMainIO attribution and two copied
standalone JAR launches per fixture remain BET/UNRUN; do not broaden an
envelope to accommodate an observed failure. Host holds and limits remain.

Source checks bind pinned primops2c2ebfa8/vendor8ef00edb and Prim.hs a7b483ea
(original MO_F_Sub W32/W64). Current committed ADR0028 SHA256 is
`779c7eb30e803443abfea9f441986a94aef8c523ba0ed13a9c068c931862aa5a`.
The live working adoption-label version is `1e19520a73a375e3ffb24c925723632892b246b3034282b2fc1bfd495a16f6eb`;
Root verified their delta is title/status/adoption headings only. Preserve
that operator-owned working edit; this append changes neither ADR blob.
PlanModel remains `eed2fe4e2a3c8d1badc41187b9e7f2ca3d63d8ab7d5d1469dbf633522c066045`.
Existing goal status and criteria remain unchanged.

## Unary Word byte-swap source family (existing v1.2; BUILD)

Authorize NEW `native-hs/plan-word-byte-swap/**` after two fresh read-only
source/physical assessments and Root's pinned-source check. This is separate
source authorization, not a widening of old projectors or an IR/ABI change.
Muse retains live integration. Prior goal criteria/status and oracles stand.

Frozen API: `projectWordByteSwapPlan :: WantedWorker -> MethodSpec -> String ->
String -> AstDoc -> Either String Plan`. The original op fixes this table:

| Original | Formal/closure/body rep | Width | Native result obligation |
|---|---|---|---|
| `byteSwap#` | `word` | 64 on jvm64 | All64 bits |
| `byteSwap64#` | `word64` | 64 | All64 bits |
| `byteSwap16#` | `word` | 16 | Only low16 bits |
| `byteSwap32#` | `word` | 32 | Only low32 bits |

Select one original fully qualified lifted top, closed reentrant
current/dont-care closure, one ordinal local formal and its exact full-ID
VAR operand, matching singleton reps. Reject captures/ticks/dead_end,
aliases/literals/calls/cases/lets/foreign operations and other shapes/reps.
Caller owes the SAME bounded fully validated original document, jvm64
profile and exact source/document/target bindings.

Use existing `emitAdmissionV12` and uniform `native-plan-v1.2`, X0/Y1,
LONGinput2/result4, reserved0/1, w0/RETURN2. For N bits, n=N/8 bytes,
i=0..n-1, s=8i, t=N-8-s and d=t-s: if d>0, emit
`lload2,ldc_long(255<<s),land,ldc_int(d),lshl`; otherwise emit
`lload2,ldc_int(-d),lushr,ldc_long(255<<t),land`. OR each subsequent
term into the accumulator; lstore4 and the canonical7-op result suffix.
Including label/bank prologue6: 25/37/61 ops, one label, six occupied slots,
peak six JVM stack words. Counts8/24/40/56 satisfy existing literal-shift
constraints; no macro/spill/call or new gate. Canonical lushr is pinned;
post-mask arithmetic shift is equivalent here, not a discriminating numeric
mutant. Wrong byte masks/counts/order or missing OR must discriminate.

Pinned narrow declarations explicitly leave upper result bits undefined.
Keep the existing JVM target choice of zero upper bits in source/physical
checks. Do NOT require full-word native equality for16/32: pinned AArch64
REV16 W32 can retain upper bytes. Freeze separate original narrow programs
whose lifted observer masks only declared low16/32 bits; the raw NOINLINE
worker still contains exactly its original primop. This is source semantics
chosen BEFORE execution, not stdout normalization. Preserve raw stdout and
all older tests. Full64 programs require exact unsigned bits.
Freeze all four fixtures early; implement fully defined64 rows first,
then narrow rows as a separate small slice. Retain the author through fixes.

Require independent byte-list reversal, zero/max/sign/walking-byte/complement/
asymmetric/high-input/narrow-boundary/involution checks and fresh native
FIRST versus two copied standalone JAR launches. Actual original capture,
unique automatic selection, full plan/worker/recordedentry/runMainIO
attribution and qualification remain BET/UNRUN. No registry-name addition
or broader compatibility claim follows from source work.
Bindings: pinned vendor `8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a`
lines1067–1076; Prim.hs827–834/3579; AArch64CodeGen2217–2234;
current WordFamily381–389 and unchanged WordBitSlice narrow observers.

## Narrow Word bit-reversal source slice (existing v1.2; BUILD)

Prepare only NEW `native-hs/plan-word-bit-reverse/**` for original
`bitReverse8#` and `bitReverse16#`, each singleton `word` formal/closure/body
reps. This separate native-backend source slice leaves existing projectors,
RTS implementations, protected oracles, goal criteria and status unchanged.
Muse retains live integration. Shared routing/build remain integration-owned.

API: `projectWordBitReversePlan :: WantedWorker -> MethodSpec -> String ->
String -> AstDoc -> Either String Plan`. Use the byte-swap family's closed
nonprofiling reentrant unary envelope: exact original fully qualified lifted
top, one ordinal-bearing local formal, exact full-ID operand, current/dont-care
CCS, no capture/tick/dead_end/literal/call/case/let/foreign shape. Require the
SAME fully validated bounded original document and exact bindings from caller.

Use existing emitAdmissionV12/uniform v1.2, X0/Y1, LONGinput2/result4,
reserved0/1 and canonical w0/RETURN2 suffix. Starting with the existing
6-op bank-load prologue, swap groups in slot2 using pairs (d,mask):
8-bit (1,85),(2,51); 16-bit (1,21845),(2,13107),(4,3855).
Each intermediate stage is exactly
`lload2; ldc_int d; lushr; ldc_long mask; land;
 lload2; ldc_long mask; land; ldc_int d; lshl; lor; lstore2`.
The first stage clears all high input bits. For the final half-swap, d=4/8
and mask=15/255, emit `lload2; ldc_int d; lushr; lload2; ldc_long mask;
land; ldc_int d; lshl; lor; lstore4`.
The final right term needs no mask because prior stages established the
low-width invariant. Append the unchanged seven-op result suffix.
Totals47/59 ops, slots2/4, one label, six occupied locals/peak six JVM stack
words; no new opcode/gate/ABI, calls, macro, dynamic counts or budget increase.
Canonical wire is exact. Masked arithmetic-right equivalence is not a
discriminating numeric mutant; test meaningful mask/count/order/stage mutants.

Pinned vendor8ef00edb lines1078-1083 declares defined_bits8/16; Prim.hs
a7b483ea835-839/3586 and AArch64 397dd7c32178-2216 confirm original widths.
Preserve the current JVM zero-upper-bit choice in owned physical models.
Freeze NEW original NOINLINE programs whose lifted observers mask only
defined8/16 result bits BEFORE stdout. The raw worker contains its original
primop. Require exact raw observations versus fresh native FIRST and two
copied JAR launches, no posthoc normalization/full-native-upper-bit claim.
Cover exhaustive low inputs where bounded, high-bit inputs, asymmetric values,
walking/complement bits and involution with an independent bit-list oracle.

Freeze two fixtures before separate E2E consumption. Author owns NEW
family/check/fixtures; E2E author owns one NEW test. Preserve source/document/
fullworker/method/recordedentry/runMainIO attribution and refusal controls.
Actual Haskell controls, capture, auto-selection, native and JAR qualification
remain UNRUN. BitReverse32/64/full-word are outside this slice: the assessed
same-template counts71/81 exceed64; no fitting alternative or universal
impossibility is established. Do not widen the slice to accommodate failure.

## Word population-count source family (existing v1.2; BUILD)

Prepare NEW `native-hs/plan-word-pop-count/**`, API
`projectWordPopCountPlan :: WantedWorker -> MethodSpec -> String -> String ->
AstDoc -> Either String Plan`. Existing guards and all prior projectors stand.
Muse owns live integration; shared routing/build remain integration-owned.

The ORIGINAL operation fixes (input rep,result rep,input width):
`popCnt8#` (word,word,8), `popCnt16#` (word,word,16),
`popCnt32#` (word,word,32), `popCnt64#` (word64,word,64),
`popCnt#` (word,word,64 on jvm64). Every RESULT bit is defined: count0..N.
Use the same closed/nonprofiling reentrant unary full-ID source envelope;
require operation-derived formal/closure/body reps, one exact local operand,
no capture/tick/dead_end/literal/call/case/let/foreign shape. Caller owes the
SAME bounded fully validated original document and exact source/target hashes.

Uniform emitAdmissionV12/v1.2, X0/Y1, LONGinput2/result4, reserved0/1,
canonical w0/RETURN2. Use existing six-op input prefix; for8/16/32 add
`ldc_long(2^N-1); land` immediately after laload BEFORE initial lstore2.
Then emit these fixed stages, assigning x=slot2 and result=slot4:
`x = x - ((x >>> 1) & M1)` (8 ops, left x first);
`x = (x & M2) + ((x >>> 2) & M2)` (10 ops, left term first);
`x = (x + (x >>> 4)) & M4` (8 ops, left x first);
`result = ((x * H) mod 2^64) >>> 56` (6 ops).
M1=6148914691236517205, M2=3689348814741910323,
M4=1085102592571150095, H=72340172838076673.
Append unchanged seven-op result suffix: full45/narrow47 ops, slots2/4,
one initialized label, six occupied locals/peak six JVM stack words.
Use actual lsub/ladd/lmul wraparound and literal shifts1/2/4/56; no new
opcode/gate/ABI, generic call, macro or cap change. This is feature lowering,
not a performance finding. Pin canonical lushr without inventing a numerical
arithmetic-right discriminator when masks/invariants make it equivalent.

Freeze all five NEW original NOINLINE fixtures early; print the FULL Word
result, including narrow rows, with no observer/output mask. For the word64
input row the raw worker is Word64# -> Word#; the lifted Word observer may
use wordToWord64# on its INPUT and W# on the raw result. No result64 cast.
Preserve old tests/oracles. Cover high input bits, all width boundaries,
zero/max/sign/walking/complement/asymmetric values, modular multiplication,
and meaningful missing-mask/wrong-mask/count/operation/multiplier/rep mutants
with an independent bit-list count oracle. Require fresh native FIRST, exact
raw stdout and two copied standalone JAR launches per original program, full
worker/method/receipt/class/recordedentry/runMainIO attribution and cleanup.

Pin vendor8ef00edb963-972, Prim.hs a7b483ea848-857/3593-3598 and pinned
rts/prim/popcnt.c32126005. No existing native projector/owner was found.
Family/check/fixtures and separate NEW E2E file have disjoint authors.
All Haskell controls, actual capture/auto/native/JVM/JAR remain UNRUN.

## Word trailing-zero source family (existing v1.2; BUILD)

Prepare only NEW `native-hs/plan-word-ctz/**`, private API
`projectWordCtzPlan :: WantedWorker -> MethodSpec -> String -> String ->
AstDoc -> Either String Plan`. Existing projectors/oracles/goal criteria stand.
Muse retains live integration; shared routing/build remain integration-owned.
Original ctz8#/16#/32# have word input/word result, ctz64# word64 input/word
result, ctz# word input/word result64profile. EVERY result bit is defined;
zero LOW-N input returns N, including high-only inputs in narrow rows.

Use the same bounded/full-ID/closed nonprofiling reentrant unary source
envelope as population count, operation-derived input rep and singleton word
closure/body results. No capture/tick/dead_end/alias/literal/call/case/let/foreign
shape. Caller owes SAME fully validated bounded original document/exact hashes.

Uniform existing emitAdmissionV12/v1.2, X0/Y1, reserved0/1, LONGslots2/4.
Start with the unchanged6-op bank prefix storing ORIGINAL raw input slot2.
Emit exactly `lload2; ldc_long(-1); lxor; lload2; ldc_long1; lsub; land;`
then ONLY for8/16/32 `ldc_long(2^N-1); land;`, finally `lstore2`.
The narrow mask is AFTER this transform: masking only before it would
incorrectly return64 for low-zero input. Subtraction wraps modulo64.
Append the exact32-op LEFT-first SWAR population-count stages from15724cbd
(M1=6148914691236517205,M2=3689348814741910323,
M4=1085102592571150095,H=72340172838076673,mod64mul,shifts1/2/4/56),
then unchanged7-op w0/RETURN2 suffix. Total53full/55narrow ops,one label,
six occupied locals/peak six JVM stack words. No newopcode/gate/ABI/cap,
call/macro/dynamic count or performance claim. Keep helpers family-owned;
do not change/export population-count internals as an unfrozen shared seam.

Freeze five NEW original NOINLINE rawCtz fixtures early, with FULL W#result
observations/no observer-output mask; word64 INPUT conversion only. Include
zero/high-only values, all width boundaries, walking/complement/asymmetric
inputs, subtraction wrap and count0..N. Independent oracle scans original
low bits from least significant until the first1, returningN if absent;
do not use the lowering's popcount identity as its sole oracle. Discriminate
missing complement/wrong subtraction/OR combine/missing postmask/pre-mask-only,
width/result reps and meaningful SWAR mutants. Preserve canonical wire without
claiming arithmetic-right differences when masks/invariants make them equivalent.
Fresh native FIRST, exact raw stdout, unique auto/full worker-plan-method-class-
recordedentry/runMainIO attribution, two copied JARs and cleanup are required.

Root and independent source prep read pinned vendor8ef00edb1056-1065,
Prim.hs a7b483ea896-905/3621-3626 and complete rts/prim/ctz.c
SHA51d9d1f587c2153565bdf38ca4241e663e56f48a9fefe6220e2bd70770a69d73.
Family/check/fixtures and NEW E2E file have disjoint authors. No existing
native projector/owner found. All Haskell/capture/auto/native/JAR remain UNRUN.

## Word8 leading-zero source slice (existing v1.2; BUILD)

Prepare only NEW `native-hs/plan-word-clz8/**` and the separate maintained
`tests/e2e/test_native_word_clz8_pipeline.py`. Private API
`projectWordClz8Plan :: WantedWorker -> MethodSpec -> String -> String ->
AstDoc -> Either String Plan`. Muse retains live integration; Root proposes
shared route/Make changes separately. Existing family guards and APIs stand.

Admit only exact original clz8# with unary word input/word closure/body result,
closed full-ID nonprofiling reentrant shape and the existing bounded validator
prerequisite. Every result bit is defined: count0..8 of ORIGINAL low8 bits;
low8 zero, including high-only input, returns8. No result/observer mask.

Use existing uniform emitAdmissionV12/v1.2, X0/Y1/LONGslots2/4:
unchanged6-op bank prefix, except mask raw input255 BEFORE lstore2 (+2ops).
For d=1,2,4 append `lload2;lload2;ldc_int d;lushr;lor;lstore2` (18ops).
Append `lload2;lload2;ldc_int1;lushr;ldc_long85;land;lsub;lstore2` (8),
then `lload2;ldc_long51;land;lload2;ldc_int2;lushr;ldc_long51;land;ladd;lstore2` (10).
Finish `ldc_long8;lload2;ldc_int4;lushr;lload2;ladd;ldc_long15;land;lsub;lstore4` (10),
then unchanged7-op w0/RETURN2 suffix: exactly61 physical ops/one label,
six occupied locals/peak six JVM stack words. In the final addition the shifted
term is FIRST while8 is pending; left-first would exceed the existing peak.
This is a new private template, not a change to existing popcount ordering.
No new opcode/ABI/gate/cap, shared helper export or measured speedup claim.

Freeze one NEW original NOINLINE rawClz8 fixture before writing expected tests.
Print FULL W# result; include zero/high-only, all8 bit positions, widths,
complements and asymmetric high/low inputs. Independent oracle scans ORIGINAL
low8 bits from MOST significant until first1 or8, not spread/popcount identity.
Check masking, spread distances/combine, subtract polarity, count and result
reps, literal/shape refusals and true stack peak. Retain equivalent arithmetic
right-shift/order cases as equivalences rather than false numeric mutants.
Fresh native FIRST, automatic unique exact worker, v1.2 plan/method/class,
recorded IO entry/runMainIO, two copied JARs and cleanup remain required.

Root and independent prep read exact pinned primops8ef00edb1045–1054,
StgToCmm/Prim.hs a7b483ea884–893/3614–3618 and complete rts/prim/clz.c
SHA8e161d7ad42b067a7881f7c9eaa6c38a662f2fdf05133dce78bf2651d646de41.
Assessed wider spread/SWAR templates exceed64ops; no universal impossibility
claim or wider admission. Existing Java general backend support is separate.
All Haskell/capture/auto/native/JAR qualification remains UNRUN.

## Word32 leading-zero source slice (existing v1.4; BUILD)

Adopted family, source-only UNRUN. Luna DELIVERED, Muse INTAKEN
author-preserving (commits `fbeb768b`/`5008e13`/`22db3a9`, base `bd89cca4`
confirmed): ONLY 4 NEW files `native-hs/plan-word-clz32/{WordClz32.hs,
WordClz32Check.hs, WordClz32RouteCheck.hs, fixtures/word32/Main.hs}` (SHAs
`2b85dad4`/`336219b0`/`8ea9e232`/`46ce8f1a`). Private API
`projectWordClz32Plan :: WantedWorker -> MethodSpec -> String -> String ->
AstDoc -> Either String Plan`, same shape as the clz16 projector. Muse retains
live integration; Root owns the disjoint new Clz32 E2E acceptance authoring
after this wiring per seam agreement. Existing family guards and APIs stand.

Admit only exact original clz32# with unary word input/word closure/body result,
closed full-ID nonprofiling reentrant shape and the existing bounded validator
prerequisite. Every result bit is defined: count0..32 of ORIGINAL low32 bits;
low32 zero returns32; high Word bits ignored. No result/observer mask.

Use existing uniform emitAdmissionV14/v1.4, X0/Y1, LONG slots2/4/6: mask raw
input low32 BEFORE the 16-bit-half select; nonzero high half selects base119
else low half selects base135; Float normalize at 0x3f800000, exponent-derived
count clamped to32 on the zero path; unchanged w0/RETURN2 suffix: exactly64
physical ops incl4 labels, modeled peak5. No new opcode/ABI/gate/carrier/count
claim, shared helper export or measured speedup claim.

Freeze one NEW original NOINLINE rawClz32 fixture before writing expected tests.
Print FULL W# result; include zero/high-only, all32 bit positions, widths,
complements and asymmetric high/low inputs. Independent integer bit-scan oracle
plus IEEE Float/bitcast exponent model; author-declared probes cover all low16,
all nonzero-high16 cross pairs and upper-mask edges. Refusals: adjacent widths
(clz8#/clz16#/clz64#/clz#/ctz32#), wrong reps/identity/closure shape,
wanted-identity/ambiguity/method/banks/owner/hashes, plus the joined-done
initialized-state regression (valid plan with done mutated to omit slot6
refuses; positive projector still validates). Route: legacy classifier leaves
clz32# outside; typed route admits exactly the validated 64-op plan; wrong
primitive/result and malformed source stay outside. Fresh native FIRST,
automatic unique exact worker, v1.4 plan/method/class, recorded IO
entry/runMainIO, two copied JARs and cleanup remain required. All
Haskell/capture/auto/native/JAR qualification remains UNRUN.

## Word64 leading-zero source slice (existing v1.4; BUILD)

Adopted family, source-only UNRUN. Luna DELIVERED, Muse INTAKEN
author-preserving (commits `be424c5f6`/`bfa7f64`, base `dc82e3969`
confirmed): ONLY 4 NEW files `native-hs/plan-word-clz64/{WordClz64.hs,
WordClz64Check.hs, WordClz64RouteCheck.hs, fixtures/word64/Main.hs}` (SHAs
`066b3051`/`d4483206`/`a1a99d9a`/`a02991a1`). Independent upstream complete
4-file review found ONLY the bare-`W#` import defect, fixed by importing
`Word (W#)` from `GHC.Word` (raw worker/observer/all inputs unchanged).
Private API `projectWordClz64Plan :: WantedWorker -> MethodSpec -> String ->
String -> AstDoc -> Either String Plan`, same shape as the clz32 projector.
Muse retains live integration; Root owns the disjoint new Clz64 E2E
acceptance authoring after this wiring per seam agreement, and the Clz64 E2E
is not yet written — do NOT duplicate Root Upstream until ownership is
reconciled. Existing family guards and APIs stand.

Admit only exact original clz64# with mixed `Word64#` formal/`Word#` result,
closed full-ID nonprofiling reentrant shape and the existing bounded
validator prerequisite. Every result bit is defined: full-Word count 0..64
of the ORIGINAL 64 bits; zero returns 64. No result/observer/input mask.

Use existing uniform emitAdmissionV14/v1.4, X0/Y1, LONG slots 2/4/6, method
`b7`, owner law: high12 (`>>> 52`, nonzero) selects base 982 else low52
(mask 4503599627370495) selects base 1034; Double normalize at magic
4607182418800017408 with delta via raw -4616189618054758400,
exponent-derived count clamped to 64 on the zero path; exponent stored
before the base load (avoids peak 6); unchanged w0/RETURN2 suffix: exactly
54 physical ops incl 4 labels, modeled peak 4. No new opcode/ABI/gate/
carrier/count claim, shared helper export or measured speedup claim.

Freeze one NEW original NOINLINE rawClz64 fixture before writing expected
tests. Print FULL W# result; 25 fixed inputs plus the 64 one-hot walk
(FIRST 89 inputs). Independent integer bit-scan oracle plus binary64/bitcast
exponent model; author 69765 pure vectors + token stack model PASS and
independent upstream 16580 vectors PASS are author-declared only. Refusals:
adjacent widths (clz8#/clz16#/clz32#/clz#/ctz64#), wrong reps/identity/
closure shape, wanted-identity/method/banks/owner/hashes. Route: legacy
classifier leaves clz64# outside; typed route admits exactly the validated
54-op plan; wrong primitive/representation and malformed source stay
outside. 7 core + 3 route checks DECLARED-UNRUN. Fresh native FIRST,
capture, native, JVM qualification remains UNRUN.

CURRENT: source INTAKEN author-preserving (`c3bd852bc`/`65979dc6d`);
PlanRoute import + typed-outcome entry wired; `-inative-hs/plan-word-clz64`
in all 37 `-i` closures; new `native-word-clz64-check-build` (lean 6-root)
+ `native-word-clz64-route-check-build` (full closure); verified `git diff
--check` + `make -n` on both new targets only (no heavy). GHC/core/route/
capture/native/JVM all UNRUN — Root heavy owns all execution. New-family
qualification needs a new candidate, not current 651; no compatibility or
completion claim. Luna retained for actual compile findings; no duplicate
Clz64 writer.

## Two-method collection migration slice (BUILD candidate)

The earlier single-worker auto restriction stays the default until this
additive candidate is implemented and qualified. Prepare exactly two
independently admitted return-only methods from the same entry document/class
using the distinct collection transport in ADR0026's appended
"Additive BUILD candidate: two-method collection transport" section.
Per-plan schemas/gates/caps, full-record validation, explicit Haskell banks
and stacks, entry/runMainIO, CAF/shutdown and atomic publication stay intact.
Zero/one behavior and >2 ordinary MultipleEligible remain unchanged. No
selected failure may fall back or publish a partial collection.

Next runnable result: one freshly compiled original +#/-# two-worker source,
both actual plans/methods/receipts bound to the same final class, native
differential output and two copied standalone JAR launches. Fresh source
shape/unique eligibility and all actual execution remain UNRUN/BET.
This does not migrate IO/closures/general control flow out of Java and does
not complete Goal0029. The full native compiler acceptance above is unchanged.

No current owner/delivery reserves this collection seam after Root's live
CURRENT/history reconciliation and independent source map. Muse remains
sole live integration owner; Root prepares isolated shared wiring. The
retained NativePlanAuto author may receive an explicit exclusive selector
loan plus NEW plan-collection/** after the candidate contract review. Other
family writers stay disjoint and one heavy job remains serialized.

Candidate contract correction after independent source review: numeric-label
normalization, complete escaped UTF-8 budget before selection, and strict
collection-only member-byte canonicality are explicit in ADR0026. Complete
old goal criteria remain unchanged; no implementation or execution is claimed.


Collection validity clarification after fresh source review: generic JSON
canonicality alone does not establish the existing PlanModel wire. Reject
schema integer coercion, noncanonical signed-long spellings and non-ASCII
hex digests at the collection boundary, preserving the old single decoder.
Native pair construction must also respect the unchanged Java per-plan
owner envelope (`hs/worker.unit/worker.module`, with module dots replaced
by slashes). An arbitrary different owner is outside the pair profile.
This corrects an invalid proposed positive fixture, not the Java verifier.
The target record's independent `class_entry` still comes from its exact
full-Ident row; never derive that key from the method owner. All earlier
goal acceptance and ordinary single-plan behavior remain unchanged.

## Additive native source family: unary primitive Int# case

Goal0029 step 5 now includes this bounded control-flow slice. It moves the
primitive-literal comparison/dispatch currently performed by Java Codegen
into Haskell lowering. Existing goal acceptance, default routes, gates,
JSTG/RTS ABIs and protected oracles remain unchanged.

The stable pure API in NEW `native-hs/plan-int-primitive-case/IntPrimitiveCase.hs`
is `projectIntPrimitiveCasePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan`.
The caller supplies the same fully validated, canonical and source/document/
target-record-bound current AST as existing projectors; hashes are assertions,
not a source-semantics proof. Select the unique qualified original worker
across all top bindings and strings, refusing projection collisions including
absent/present ordinals. Keep existing bounded traversal, complete value IDs,
canonical compiler-recorded b<label>, owner law and argument banks X0/Y1.

The worker is a closed, reentrant, nonprofiling closure with one ordinal-bearing
original local Int# formal, an Int# result and no dead_end/free variables.
Only current/dont-care cost-centre markers qualify. Its body is exactly
`AstCase (AstApp formal []) freshBinder (PrimAlt int) alternatives`, matching
the full original formal identity. The fresh unused local case binder has
[int] reps, no exported field and a full identity distinct from the formal.
Require exactly [DEFAULT, literal-A, literal-B], no alternative binders, two
distinct canonical signed-64 Int# tags and three canonical signed-64 Int#
literal returns. Preserve the relative literal order. JSTG-V2 V6.4 requires
DEFAULT first; Java's permissive extraction does not broaden this envelope.
Bound literal text before parsing and refuse -0, leading zeros, Unicode
numerals, out-of-range numbers, other literal types, ticks and other shapes.

Use the existing v1 LONG vocabulary only: read w0 into slot2; compare against
both tags using lcmp/ifeq; each of the three arms stores its literal in slot4;
join and write w0, then RETURN2. The first taken arm must jump over the second
arm. The fixed template has 32 ops, four forward labels, LONG locals2/4,
six physical local slots and peak stack4. Taken labels initialize[0,1,2];
the join initializes[0,1,2,4]. Validate the final plan with existing limits.
No call, allocation, safe point, tail target, gate or representation is added.
The local-App scrutinee/literal-return shape is disjoint from existing
comparison-Op case trees and legacy arithmetic/predicate routes.

Retained author sized_word_shift owns only NEW plan-int-primitive-case/**,
including focused positive/refusal/edge/physical-model checks and an original
NOINLINE rawChoose fixture. Root owns private shared PlanRoute/build/acceptance
wiring; Muse remains the sole live integrator. Keep independent worktree
ownership and the single heavy lease. Fresh read-only assessment by
upstream_normal2 confirmed the existing geometry and identified the normative
DEFAULT ordering above; Root read the AST, source projector, Model and V6.4.
These are source decisions, not executed-Haskell or compatibility evidence.

The first runnable result is that original fixture through the installed
compiler and a copied executable JAR, exercising all three arms and signed
boundaries against fresh pinned native GHC. Actual producer shape, unique
auto eligibility, strict compilation and JVM qualification remain UNRUN/BET.
Diagnose a different capture shape instead of silently widening this contract.

## Additive native source family: unary primitive Word# case

This BUILD slice extends the existing native compiler family scope. It does
not alter prior criteria, library exports, compatibility claims or the v1 ABI.
Root read the typed AST/model, V6.4/V7.2/V8.1 and existing Word literal/case
lowering after Sized's source map and Upstream's fresh read-only adversarial
review. The reviewed decision is unsigned literal equality over the existing
LONG carrier; an unsigned ordering operation is not needed.

Interface and ownership:

- New family-only path: `native-hs/plan-word-primitive-case/**`.
- Function: `projectWordPrimitiveCasePlan :: WantedWorker -> MethodSpec ->
  String -> String -> AstDoc -> Either String Plan`.
- Sized owns that module, focused checks, route checks and original fixture.
- Upstream owns only new `tests/e2e/test_native_word_primitive_case_pipeline.py`.
- Root owns private shared PlanRoute/Make wiring; Muse owns live integration.
  No writer changes the model, ABI, registration, carrier, or existing oracles.

Frozen accepted envelope:

- One closed reentrant current/dont-care closure, no free variables, tick or
  dead_end field; one original ordinal-bearing local [word] formal and
  exactly [word] result. Inherit complete identity, bounded all-top selection
  including strings and projection collisions, exact source/document binding,
  owner law, canonical b<label> and X0/Y1 checks from the Int primitive slice.
- Body is exactly a direct AstCase of AstApp SAME_FULL_FORMAL [] with a fresh
  unused local [word] case binder and PrimAlt word. Exactly three binder-free
  alternatives: DEFAULT first, then two distinct number/word literal tags.
  Each arm returns one original number/word literal. Other reps stay outside.
- Parse bounded canonical ASCII decimal 0..18446744073709551615 before
  conversion; reject overflow, signs, leading zeroes, Unicode and other types.
  Privately map BOTH tags and returns to u when u<2^63, otherwise u-2^64.
  This bijection preserves equality across the entire unsigned range; never
  truncate modulo 2^63, accept overflow modulo 2^64, or add an ordering bias.
- Emit the existing v1 32-op Int-case layout with four forward labels, LONG
  locals 2/4 (six physical slots), peak stack four and canonical w0 RETURN2.
  Keep the first taken arm's jump past the second arm. No call, allocation,
  safe point, tail target, new gate or IR extension is introduced.

The old WordCaseTree requires binary comparison-Op scrutinees, PrimAlt int,
two formals and arithmetic leaves, so this direct unary Word case is disjoint.
Unexpected capture shapes must be diagnosed without silently widening scope.

First runnable result: an original NOINLINE Word# worker dispatches tag zero
to maxWord, tag maxWord to 2^63, and DEFAULT to one. Observe through W#/show
with 24 full unsigned inputs spanning zero, high-bit boundaries and maxWord.
Freeze that source before capture. Prove exact selected worker/plan/compiled
method/recorded entry/runMainIO and two copied-JAR launches against fresh
matching native GHC plus an independent unsigned piecewise oracle; retain
empty runtime stderr, exit 0, process and extracted-asset cleanup checks.
Focused controls include high-bit tags AND returns, overflow-before-mapping
refusals, wrong-bank, branch-target and missing-join witnesses.
Source capture, unique auto eligibility, native/JVM execution and qualification
are BET/UNRUN until measured. This adds no registry primop name by itself.

## Additive native source family: captured Int# local join

This bounded Goal0029 BUILD slice moves one finite, same-method
let-no-escape and its two tail applications into Haskell lowering. All
earlier acceptance criteria, default routes, full-export library behavior,
JSTG/RTS ABIs, independent oracles and hard budgets remain unchanged.
ADR0012 permits a JVM goto only within the same block method. This slice
uses no call, allocation, safe point, backedge, new frame or new IR/gate;
general closures, recursive joins and continuations stay outside.

Frozen interface and ownership:

- Pure API in NEW `native-hs/plan-int-join/IntJoin.hs`:
  `projectIntJoinPlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan`.
- Sized owns only NEW `native-hs/plan-int-join/**`, including producer,
  focused checks and the already committed original fixture.
- Upstream owns only NEW `tests/e2e/test_native_int_join_pipeline.py`.
- Root owns private shared PlanRoute/Make/acceptance wiring; Muse remains
  sole live integrator and owner of shared registration, carriers, Codegen,
  inventory and manifests. No author changes the model or protected oracles.

The caller provides the same bounded, canonical, fully validated current
AST and exact source/document/target-record bindings as existing projectors.
Retain bounded all-top selection including strings and projection collisions,
complete value identities including optional ordinals, owner law, canonical
compiler-recorded b<label>, X0/Y1 banks and final FUNCTION/wordArgs2/refArgs0
replay. Hashes alone do not prove source semantics.

Accepted typed shape, conditional on fresh pinned capture:

- One closed top reentrant current/dont-care closure with two distinct
  ordinal-bearing local [int] formals x/y, [int] result and no dead_end.
- Its body is exactly a nonrecursive singleton AstLetNoEscape. The local
  value binder has [lifted] reps and no exported field. Its closure update
  is **jumped-to**, not reentrant: pinned CoreToStg passes isJoinId and
  Stg.Make selects JumpedTo before the ordinary ReEntrant case.
- The join closure has exactly free=[SAME_FULL_y], fresh unary [int] z,
  current/dont-care CCS, [int] result, no dead_end and body exactly
  primop +# [SAME_FULL_z,SAME_FULL_y] with [int] result and no result_tycon.
- The enclosing body is exactly a primitive [int] case of
  primop <# [SAME_FULL_x,canonical int 0], with a fresh unused [int] binder.
  Exactly two binder-free alternatives: DEFAULT first is nonnegative;
  literal canonical int 1 is negative. Each arm is one strict primitive
  [int] case of +# x 1 (DEFAULT arm) or -# x 1 (negative arm), with
  one fresh [int] binder and one DEFAULT alternative whose RHS is the
  saturated tail AstApp SAME_FULL_join [SAME_FULL_argument_binder].
- Preserve original ordering and all lexical scopes. All these local full
  binder identities are distinct; local unit/module/exported fields must
  have their normative absent form. Reject ordinary let, recursive or
  multiple bindings, ticks, escaping or wrong-arity applications, wrong
  captures/identities/reps/operators/literals, other contexts and shapes.

Emit the existing v1 LONG template: load w0 into slot2 and w1 into slot4;
signed compare slot2 with zero; each arm computes x plus/minus one into
slot6 and explicitly jumps forward to the shared join; join adds slots6/4
into slot8, writes w0 and returns RETURN2. Canonical layout: 38 ops,
three labels, ten physical locals including reserved0/1, peak stack4.
The negative label initializes [0,1,2,4], the join [0,1,2,4,6].
Keep existing 64-op/16-label/16-slot bounds and validatePlan. Include
wrong-branch/capture/store/target/initialization witnesses. Swapping
addition operands discriminates wire shape, not arithmetic semantics.

The FIRST original fixture is ea257790c96226096548afa57c5e5f3b06ec157f,
`native-hs/plan-int-join/fixtures/join/Main.hs`, SHA256
94a39993e36225841b91e56309e76bf6d42631a7f8642f0252efd25a8101220c.
It prints actual rawJoin results for 24 signed input pairs. Freeze that
source independently of any producer; never substitute a cached document
or force a selected plan. Native GHC is the independent executable oracle;
also check wrap(wrap(x +/- 1)+y) in signed64 arithmetic, including overflow,
asymmetry and both comparison arms.

First runnable outcome: fresh original source through the installed native
compiler, exact captured worker/plan/final method/receipt and recorded IO
entry/runMainIO, then two copied standalone JAR launches matching native
stdout/status with empty runtime stderr and process/asset cleanup.
Actual capture, retention of this local-join shape, unique automatic
eligibility, strict builds and native/JVM qualification are **BET/UNRUN**.
The current heavy hold does not clear any of those prerequisites. Source
implementation may proceed against this explicit normative shape; a
different actual capture requires diagnosis, not silent widening.
This adds zero registry primop names and does not complete Goal0029.

Root read the typed AST, existing Int projector, PlanModel flow/branch
rules, JSTG-V2 sections4/V6.5 and ADR0012. Upstream's independent read-only
assessment confirmed same-method geometry and corrected jumped-to.
No compiler, capture or model execution was performed for that assessment.

## Additive native source family: captured Word# local join

Goal29 step5 migration, analogous to the accepted captured Int join
above. This bounded BUILD slice reuses the EXISTING v1 plan,
`MethodSpec`/`WantedWorker`, and 7-field identity APIs with no new
IR/ABI, Java opcode, or shared carrier. Scope: exactly two raw Word#
formals x/y; one non-recursive jumped-to LNE join capturing y with
one fresh Word# z; tail result plusWord# z y; the zero/nonzero branch
tests eqWord# x 0## and chooses minusWord# x 1## versus plusWord# x 1##
with machine64 wrap. Unlike unsigned ordering, equality-to-zero needs
no new unsigned-comparison seam. Closed reentrant top-level only,
with full identity/refusal bounds preserved; no escaping or recursive
join, no heap use, no frame, no backedge. The first source fixture
must be retained; never rewrite it after a capture mismatch.

Frozen interface and ownership:

- Pure API in NEW `native-hs/plan-word-join/WordJoin.hs`:
  module `WordJoin` exposes `projectWordJoinPlan` with the SAME
  signature as `projectIntJoinPlan`.
- Selector family name: `word-join`. Fixture path:
  `native-hs/plan-word-join/fixtures/join/Main.hs`.
- Sized owns ONLY NEW `native-hs/plan-word-join/**`, including
  fixture and semantic checks.
- Upstream owns ONLY NEW
  `tests/e2e/test_native_word_join_pipeline.py`, reusing the current
  common/IntJoin acceptance logic without modifying it.
- Shared PlanRoute/Make/USAGE/inventory/manifests are Muse's,
  serialized; Muse does NOT wire the family until the authors
  deliver. All existing IntJoin files and independent oracles are
  protected; no author touches them.

Authors do source plus bounded in-memory/pure checks only; GHC, JVM,
and heavy stay on HOLD. Qualification comes later as one assembled
admitted batch, not per-slice gates. This adds zero JVM registry
names and does not complete Goal0029; functional Hello stays
critical. If a concrete existing scope/representation blocks this
family, the blocker must be named precisely at once; the family must
not be silently broadened.

## Cross-reference 2026-10-19: UNKNOWN EXACT VV lowering (Goal0024 behavior revision)

Goal0024 adopts scoped UNKNOWN EXACT VV lowering under accepted ADR0018
section 1 (recorded FIRST in Goal0024 queue work, not here): a
function-valued reference UNKNOWN target with exactly two recognized
zero-width actuals lowers V1 now through
Queue2VoidApply.applyVoids(f,target,1) and V2 later through one pushed
marker-only ApplyFrame.voidFrame, on both the local-unknown path and the
function-valued CAF admission mirror. No new RTS ABI, frame, carrier, op,
or count arithmetic; mixed negatives, >=3 all-VOID refusals,
known-surplus exclusions, and non-reference refusals preserved;
Goal0013 stays blocked. For Goal0029 applications this changes only
which previously-refusing two-void shapes now lower: the native
`multi` fixture (getV2[token,token], 47 for input 3) moves from the
refusal expectation to the positive expectation in
tests/e2e/test_void_apply.py with byte-identical native oracle bytes;
no new JVM registry names, no new family, no compatibility claim. All
compiler/capture/native/JVM execution remains UNRUN under host hold.

## Frozen record 2026-10-19: metadata-prune-transport interface + ownership (V1)

Native compiler ownership parity for the prune-transport lane: a NEW
bounded private export/apply route beside the existing Java
Pruner/PrePruneValidate default. No new pruning algorithm, DCE,
size/startup claim, pipeline, or approval framework. The planner API
and algorithm are preserved; the independent Python oracle is
unchanged; no replacement with older PruneCore.

Transport files (canonical JSON, strict UTF-8, canonical key order,
code-point ordering, duplicate-key and type checks; LinkMetadata JVal,
NOT Jstg.Json; each INNER document parsed independently at existing
depth128 so the wrapper adds no depth penalty):

- EXPORT exact keys: `{format:"ghc-jvm-metadata-prune-export",
  version:1, program_sha256:<64 lower hex>,
  entry:<STRING original canonical entry.json>,
  links:[{path:<original ZIP entry name>,
  metadata:<STRING original canonical .link.json>}, ...]}`.
  Links preserve ARCHIVE order, unique paths, one per actual link
  document. ENTRY IS UNCHANGED, not a guessed name.
- PLAN exact keys: `{format:"ghc-jvm-metadata-prune-plan",
  version:1, program_sha256:<same>,
  links:[{path:<same ordered path>,
  metadata:<STRING filtered canonical link>}, ...],
  counts:{modules, original_bindings, kept_bindings,
  original_static_defs, kept_static_defs}}`.
  Counts are exact canonical non-negative decimal strings (`0` or
  `[1-9][0-9]*`) within `0..2^64-1` (existing LinkMetadata/
  JavaCanonicalJson 31-bit JSON-number grammar is not widened).
  Wrapper version MUST be numeric `1`, not `true`.
- Metadata is STRING deliberately. The transport boundary requires
  entry schema JNum1 and io JBoolTrue (the exact existing entry
  shape); the historical pure port accepts `schema:true` via Python
  bool-int equivalence, so it is rejected HERE without editing the
  historical port or oracle.
- Caps (checked BEFORE unbounded allocation/return/write; UTF-8 BYTES
  not character counts; no unchecked sum overflow, no truncated
  accept): each transport file <= 64 MiB; each decoded canonical
  document <= 32 MiB; decoded entry+links sum <= 64 MiB; <= 4096
  links. Cap refusals are explicit, never compatibility claims.

Adapter allocation profile (NEW bounded private route only; existing
default Java Pruner/PrePruneValidate acceptance unchanged): source
JAR <= 128 MiB, <= 65536 archive entries, any single uncompressed
payload <= 64 MiB, actual total uncompressed <= 256 MiB. Enforced
while reading and BEFORE growing buffers; declared ZIP sizes alone
are not trusted. Every original CRC/size check is preserved,
including unused payloads and directories. The bounded snapshot uses
the SAME bytes for hashing and archive parsing. No handwritten
crypto/ZIP codec/new dependency: SHA via existing JDK
MessageDigest, archives via existing java.util.zip, native UTF-8 via
existing pinned bytestring/text.

Frozen CLI (Muse-owned Java adapter):

```text
java ... ghcjvm.compiler.prune.MetadataArchive export --program JAR --validated-sha256 SHA --out EXPORT
java ... ghcjvm.compiler.prune.MetadataArchive apply --program JAR --validated-sha256 SHA --plan PLAN --out STAGED
```

Success has empty stdout/stderr (data in owned files), exit 0;
closed argv, usage 2 / refusal 1 with a useful diagnostic. Existing
output/alias/symlink collisions are refused; no final-user
publication. Each invocation reads ONE bounded immutable original
snapshot, hashes and compares the prevalidated SHA first, and
derives all checks and data from that snapshot. Complete ordered
link-path coverage and SHA must match. Apply mechanically verifies
replacement metadata: every other field and opaque value preserved;
ONLY ordered-subsequence deletion of bindings and ARRAY static_defs
permitted; inserted/changed/reordered rows and ANY unkeyable-static
deletion (multiplicity/order included) refused; non-array
static_defs preserved verbatim; exact mechanical counts recomputed
and verified. ENTRY original bytes unchanged; all class/resource/
native/license bytes and existing archive order/method/time/comments
guarantees retained. Existing ZIP-extra/Unix-attr normalization
stays documented, never claimed lossless.

Structural deletion is not semantic proof. Mandatory original
production PrePruneValidate before use, and mandatory production
Linker postvalidation of STAGED output before usable/published. The
S1 tool is stage-only; apply success never means executable
qualification. New acceptance composition MUST include
postvalidation; a root-drop plan must fail there. Later PruneStage/
SourceToJar integration keeps this postvalidation and exposes ALL
extra phase argv/captures/transport digests in the receipt (the
current 2-call PrunedStage cannot conceal extra phases).

S1 first runnable result: original attestation -> export -> native
Haskell plan -> apply -> staged postvalidate, unchanged Python
oracle metadata/counts/payload/layout compare, two copied JAR
launches. Runtime native assets/licenses preserved; owned
process/extraction cleanup; original JAR preserved on every failure.
S2 afterwards: integrate into production PruneStage/SourceToJar and
truthful installed CLI only after matching parity evidence; keep all
phase receipts and atomic publication. No second pipeline, no
default/library change now.

Input-size evidence (Root measured): authoritative `6ygk1are`
outcome and retained JAR bind the SAME Hello JAR, 14,037,130 bytes,
SHA256 `1257798333b9b43be0faaef238b58035a445665b25a4735b29d1ade776100b1c`.
The earlier 12,577,983-byte claim was a mistaken SHA prefix and is
retracted/corrected here. Retained path:
`/private/tmp/jvm-ghc-current-batch-default-hello-20261019-6ygk1are/retained-scratch/tmp/demo-e2e-e4tizl6a/NativeInstalledCliBasics.test_01_fresh_hello_outside_checkout/compile.retained-Main.jar`
with 6673 entries / 81,359,280 total uncompressed bytes / 208 links /
47,016,011 metadata bytes / largest 17,387,977; streamed prospective
export 56,261,096 B. It fits the selected file caps. Haskell heap
fit, startup, and performance are UNQUALIFIED: no fits-384MiB claim.

Ownership (disjoint; Root releases writers from this record's tip):

- Luna owns ONLY NEW
  `native-hs/metadata-prune-transport/{MetadataPruneTransport.hs,
  MetadataPruneTransportCheck.hs, MetadataPruneMain.hs,
  fixtures/**}`. Pure public API
  `planMetadataTransport :: ByteString -> Either String ByteString`
  delegating to planMetadataPrune; fixed caps exported as needed. IO
  entry reads bounded `--export FILE --out FILE`, strict UTF-8,
  fresh output via existing owned atomic-output conventions, no
  partial publication, empty stdout/stderr on success. No hashes,
  ZIP, Java, process, driver, or shared edits.
- Upstream owns ONLY NEW
  `tests/e2e/test_native_metadata_prune_transport.py` plus NEW
  `tests/e2e/fixtures/metadata-prune-transport/**` if needed.
  Existing oracles and expected fixtures protected; existing
  drivers/helper controls used.
- Muse owns `jvm/compiler/src/ghcjvm/compiler/prune/
  MetadataArchive.java` (CLI/API) plus the focused check, and
  retains ALL shared Goal/Make/USAGE/PruneStage/SourceToJar/Pruner/
  build/install/receipt/manifest/inventory integration. Muse alone
  may factor existing Pruner private Program/readArchive/writeJar/
  verifyJar/SHA plumbing to package-private or same-class bounded
  seams. Existing ZIP/CRC/path/writer implementation is REUSED, not
  duplicated or forked. Old pruneProgramJar roots/reachability/
  default behavior unchanged. The new export/apply path MUST NOT
  call the old Java graph as a fallback. Missing sources are not
  wired before delivery; the reference route stays runnable.
  Authors kept through fixes; no duplicate writers.

Capacity: max 6 ALL writers incl Root/integrator/descendants, no
recursion; Root runtime 4 slots incl 1 pending-init leaves Root +
two writers available; Muse remains integration owner; one heavy
NONE under host hold. This record is the release gate; no separate
approval.

## BUILD execution record 2026-10-19 (Muse sole integrator)

Basis (fact): Root FULL diff at
`42438079df0c4d0f42966fdce6ca4a48aadacb02` plus the completed Luna
delta were reviewed SOURCE CLEAN. No assertions, oracles, or product
behavior were weakened. Muse077/Root76390 terminal state 0.

Original metadata-prune compile/check cumulative-600 cohort is
CLOSED, with 501.039993s charged and 98.960007s remaining. That
remainder covers the mandatory 90s cleanup, leaving 8.960007s of
work, which is below the existing 15s guard, so no reusable
retry window remains and no relabeling resets it. It stays RED on
the original actual failures. Last original sealer
`82cebfc5637393cf31b53b7be6123fa6c883f2f189478845a3e972c2bb6d513a`
reported CLEAN/FREE at 12:43:57.411344Z with 6177 stable, no drift,
and empty scratch. Root's retained-copy setup had dereferenced a
deliberately dangling test link; the next owned retention preserves
symlinks. The sealer stays mandatory.

Carried forward unchanged (fact): the actual RTS, validator, whole
Java compiler, native CLI, and native checker runtime passes with
their exact source/dependency/tool bindings. Java test compile on
the old 6761 tree passed; the changed fixture at 424 requires test
recompilation. The closed native-save420 cohort (415.256248s) also
stays CLOSED; no transport allowance reopens it.

Diagnosis before any further attempt (fact): six runtime failures
were diagnosed, followed by an independent complete affected-API
read and a complete 14-line correction review, still SOURCE CLEAN:
a proper BigInteger fixture value, same-name/refusal assertions
matching the production bounded-allocation phrase, and 4096/4097
valid minimal manifests holding the exact cap boundary. No
product, default, pruning-algorithm, oracle, or acceptance change.

Next (UNRUN): one corrected-source focused batch under the current
BUILD scope, explicitly separate from the closed original. Compile
corrected Java TEST sources ONLY, then run MetadataArchiveCheck
followed by Queue2VoidCheck/Queue2VvCheck against unchanged
qualified production outputs. The source snapshot is 424 plus this
record. Budget is the SAME 600 total (510 work, 90 cleanup), CPU 60
per child, 4 GiB tree, 24 processes, 4 cores, 32 MiB logs,
no-output 120, full-query 5 plus cleanup 1: one leased heavy job
with fresh dynamic ownership, host swap, disk, and cleanup. ONE
attempt only, no automatic retry, no cap increase, and no repeated
already-passing broad compiler/helper suites. On failure or
insufficient time, stop and investigate; no completed compatibility
claim is made.

Blocked lane (UNRUN): the distinct already-scoped PRIVATE S1
fresh-source roundtrip stays blocked on that focused batch: pinned
native FIRST, fresh installed 651, original attestation, export,
native plan, apply to STAGED, mandatory post-Linker validation,
unchanged Python oracle, and two copied runs plus cleanup. S2 waits
on parity; full-export libraries and defaults are unchanged.
Preparation may proceed independently; no new supervisor or
framework is created. This record adds facts and next scope only;
frozen protocol and criteria above are untouched.

Continuation (fact, corrected-source batch): Root55155 terminal 1 CLEAN/FREE at 12:52:48.751277Z, terminal SHA `032ff3d162d7b38db2178fa596fb64e7022e262236081fb1736ec32d08aa1417`, 6179 stable, no drift, scratch EMPTY; corrected Java TEST compile PASS 23.825546s/RSS 367329280 and MetadataArchiveCheck ALL legs PASS 43.298646s/RSS 222904320 with exact fixture/caps/refusals retained, then Queue2VoidCheck 8.545015s reached positive inline cases but refused the authored fixture because the ROOT partial source snapshot omitted `tests/primops/fixtures/queue2/QVoidSoleApp.jstg.json` (present in committed source), so Queue2VvCheck is UNRUN — a concrete setup omission, not a product defect; passed evidence stands, the whole batch stays original-RED, STOP/investigation done, no broad repeat. ONLY allowance: one MANUAL diagnosed repair of the remaining two Queue2 runtime checks after complete unchanged tracked fixture closure/bindings, charged to the SAME corrected 600 cohort (102.018592 charged / 497.981408 remaining incl 90 cleanup; no new window/cap/reset, no test/production/compiler rebuild, no Archive/native-helper rerun, full tracked snapshot not an ad hoc fixture allowlist, fresh dynamic admission/lease with existing CPU60/4GiB/24proc/4cores/32MiB/no-output-120/query-5+cleanup-1/cleanup; stop on failure, no further automatic retry); closed original 501.039993/600 and old 415.256/420 stay CLOSED. The distinct S1 lane's prerequisites remain native-helper/MetadataArchive plus exact tools/source/cleanup, so unrelated Queue2 fixture/setup qualification is not semantic pruning evidence and causes no silent S1 blanket requalification; S1 run scope (fresh native FIRST / fresh installed / etc.) is unchanged with no S1 PASS claim, and Root finishes remaining Queue2 first as ready/narrow. Source follow-up (fact): ctz16 was already implemented AND E2E `4bc8bab` already integrated, so the Root ownership check stopped duplicate source/test work before writes; ready work is existing qualification (source-only family support, not a new registry count), so no further ctz goal/change. Acceptance and frozen protocol untouched.

Outer-Text helper intaken + fine baseline BEFORE hypothesis (fact, source-only UNRUN): Luna private-helper chain of three author-preserving cherry-pick intakes `d6ba5f71b` (NEW MetadataPruneEnvelope.hs, compact outer canonical-JSON with escaped-Text lexemes, keys decoded/sorted/unique at parse, values decoded per doc for the UNCHANGED inner LinkMetadata parser; strict UTF-8/BOM/depth-128/31-bit/refusal-order/entry-before-links/byte-caps preserved) + `abb533514` (unused-Cursor binder fix, parity adapter no longer double-decodes already-decoded keys) + `ec703a4ac` (non-BMP ordering U+E000/U+10000 and raw/escaped offset parity legs); full original+correction+4-vector review plus fresh affected production/security review SOURCE CLEAN, LinkMetadata.parseCanonical byte-untouched, no new deps/wiring (ghc --make follows the module, text/base already declared); strict compilation still UNRUN here. Actual fine baseline measured first (Root30659, WT `/private/tmp/jvm-ghc-prune-fine-helper-prepared-20261019-to_6owqb`, source `4c9`): strict CLI 6.666890s / transport CHECK BUILD 12.560354s / timing CHECK BUILD 4.265397s, all PASS; actual control runs maintained transport-checks 0.466071s + 11 timing legs 0.294759s PASS carried. Historical packets immutable — no rerun or rereview. ONE same-input diagnostic (exact 56261096B export SHA `a8d4e041223a523e87c00c704116b39be5f18e5a0426d7feb7b27da0fe3bba45`, RTS `-M384m -N1`): read 29.601ms, `outer_parse START` unmatched, explicit RTS heap exhaust 402653184B / exit 251 after 3.430343s / peak 424312832B, NO host/resource STOP; terminal `2aa80aa401880f1eb1ab9faad5913ecc9c7fd735674f9a1db4e4c588e8188069` CLEAN/FREE 14:06:38, 4586 stable, empty. Hypothesis counts as supported ONLY if a remeasure completes the outer stage under the same input and 384 caps — not a default-heap-fit, inner/graph, S1-apply, post-Linker, Python-oracle, or two-JAR parity claim. SAME S1 measurement 600 now 372.344598 charged / 227.655402 remaining incl 90 cleanup (137.655402 work), NO reset. Next Root needs ONLY the changed helper + transport-check build/run + same 384 diagnostic; unchanged Timing11 PASS carried (source/deps unchanged). Original two HOST swap stops `9f0`/`371a` remain RED with no causal OOM reinterpretation and no default large replay.

Compact-Text remeasure RESULT — outer-stage memory hypothesis supported, full helper still RED (fact; Root 27187, WT `/private/tmp/jvm-ghc-prune-text-helper-prepared-20261019-sem98j3k`, source 32f): strict helper 9 modules 6.944989042s PASS and checker 10 modules 6.975667625s PASS; focused transport controls 0.232397334s PASS, existing Timing11 PASS carried by exact unchanged bindings. Same 56,261,096B export under `+RTS -M384m -N1`: read 24.893ms; outer_parse COMPLETES 3026.439ms; inner_parse START then explicit RTS heap exhausted 402653184B, exit 251 after 5.246950707s, peak 422264832B, no supervisor STOP/no output. Only the outer-stage memory hypothesis is supported in this cap-specific diagnostic — no startup speedup, default heap fit, full-S1, or JAR parity claim. Original REDs remain. Terminal `a73057c4e39f5b46de532ad8c79a9a4c5eb52a6f35f8c44b78b95953f3b2b978` CLEAN/FREE 14:30:23.492866Z: 54 identities / 10 groups / 4623 stable, no drift, empty. Same S1 cumulative 409.077128s charged, 190.922872s remain incl 90 cleanup, no reset. Retained Luna is implementing default-off document/substage diagnostics in the same family WT; unchanged LinkMetadata parser/oracle/default semantics/refusal ordering retained. Upstream independently reviews the changed delta.

Bounded qualification allocation (distinct maintained runtime-behavior cohort; operator already authorized these compiled-Haskell runtime outcomes; no new goal/approval packet): for ALREADY-WRITTEN `tests/e2e/test_native_installed_runtime_basics.py`, starting with `NativeInstalledRuntimeBasics.test_caught_exception_exit_code_3` only. Not a renamed retry or reset of closed Ctz/prune/native-save/remote budgets. Total cumulative 600s incl 90 cleanup, at most 510 work, one initial job 390s maximum clipped to remaining absolute work-cut; no automatic retries. Shared hard CPU60/tree4GiB/24processes/4cores/32MiB aggregate physical logs/no-output120/full census query5+cleanup1, fresh dynamic ownership/leases/host/swap/disk/cleanup before execution; one heavy job globally. Later runtime cases and any attempts charge to this SAME 600 and 32MiB with no reset by selector; after two failures at the same blocker investigate. No execution or GO by Muse. Unchanged caught-test order is native compile, installed compile, native run, ONE copied-JAR run (not native-run-FIRST, not a Ctz 24-input/two-launch case). Expected exact 14B `rtb-caught:ok\n`, empty runtime stderr, status 3, independent fresh native stdout/status match, owned cleanup. Uses current qualified installed native 651/82c plus recorded pinned Java25/Nix GHC. First runnable result is that maintained case with compile/unsupported/runtime/differential/resource failures kept distinct; the early test does not complete broad Goal17/29.

Per-document timing instrumentation integrated, UNRUN (fact, source-only): Luna retained chain of three author-preserving intakes `2c2fab5f` (per-document `inner_doc_entry|linkN` decode_size/unpack_parse/roundtrip plus entry validation substages, entry-then-link0..4095 in archive order, shared single unpacked String, unchanged LinkMetadata parser/roundtrip/oracle, bounded labels/completed counts/byte metadata, no new checksum/traversal/GC/algorithm paths) + `74fca85c` (shared-input correction) + `7def5759` (non-string refusal fixture); full original/correction/final fixture delta plus fresh affected source/security review SOURCE CLEAN, existing Timing logger byte-unchanged with Timing11 PASS carried by exact binding. Entry decode/size moved from the old internal outer phase to the first inner document phase, so old outer timings are not identical work. Strict compile, new controls, 32MiB negative-fixture heap fit, and timed actual parity are UNRUN until Root — no memory/default-fit/S1 parity claim. Root next measures under the same 56MB export / 384 diagnostic; no heap increase or autoretry. Same S1 cumulative 409.077128s charged, 190.922872s remain incl 90 cleanup (100.922872 work), no reset; tests/oracles and hard resources unchanged. Independent maintained-case progress (fact, no execution by Muse): Root24197 TERMINAL0, WT `/private/tmp/jvm-ghc-native-runtime-caught-prepared-20261019-4_kbzbs9`, caught-exception case 55.935s / guard 56.266758s / peak 1267826688B / max6 / noSTOP; fresh native+installed source, ONE copied-JAR run, both exact 14B `rtb-caught:ok` LF with empty stderr and status 3. Terminal `050bbbf9d137d71fb840b3dcbfe6f0e895661b479f77c42b7fdbb491d60964fa` CLEAN/FREE 14:46:31.715823Z: 35 identities / 13 groups / 1883 stable, empty. One of 5 cases qualified, 0 new registered primops. SAME runtime 600 charged 61.239060 / 538.760940 remaining incl 90 cleanup; physical 8106776/33554432, no reset. Upstream prepares the remaining 4 original cases in one fail-fast supervised batch, no caught repeat and no native-oracle claim for uncaught.

Per-document actual run Root77180 (fact): WT `/private/tmp/jvm-ghc-prune-perdoc-prepared-20261019`: helper 9 modules 6.780326s PASS (`eb5f1613bcbef8824c420e9852a5b3fd525a692c8bd6c377e9ad3cd97507ba47`); checker 10 modules 9.631182s PASS (`27f26e0a...`); full checker at 384MiB heap exited 251 after 3.793455s / 425050112B / no supervisor STOP. Diagnostic helper NEVER RAN. New 32MiB negative boundary fixture is suspected; the failing group is not measured yet — no cause asserted. Terminal `3cf6158651258300f10d29c2f306cb80d841773d2b70949248cd22413ec40580` CLEAN/FREE 15:08:07.628517Z: 60 IDs / 8 groups / 4662 stable / empty. SAME S1 600 cumulative 444.882778 charged / 155.117222 remaining INCLUDING 90 cleanup (65.117222 work); no reset. Physical 15245885/33554432 plus narrowly reconciled omitted captures.

ONE investigative per-document diagnostic authorized (UNRUN, ordering revision only): on the SAME retained 56,261,096B export (`a8d4e041...`) using that EXACT already-built `eb5` helper, `+RTS -M384m -N1`, timing flag 1; wall <= 60, CPU 60, tree 4GiB, 24 proc, 4 cores, 32MiB physical, query 5 + cleanup 1, no-output 120; fresh dynamic ownership/lease/host/swap/disk/cleanup; charged to the SAME remaining 155.117222 incl 90. Purpose is to investigate the existing inner-phase heap failure despite the new checker resource failure. No checker/build repeat and no default-large replay. This revises diagnostic ordering ONLY, before execution; checker RED stays RED; no S1 qualification/apply/parity/installation/S2 claim even if the diagnostic produces a plan. S1 acceptance still requires full maintained controls and unchanged semantic/oracle criteria. All original evidence/caps/refusals preserved; no heap increase, no automatic retry.

Distinct bounded official004 qualification adopted (UNRUN; no new goal/approval packet/framework): 600 total / 510 work / 90 cleanup; one initial harness job <= 390; same CPU60 / 4GiB / 24proc / 4cores / 32MiB / query 5 + cleanup 1 / no-output 120; one heavy job; no automatic retry. Expired 003 windows carry no cumulative remaining credit. Actual execution waits for the cgrun004 retention/import fixes AND the independently reviewed/intaken exact004 classifier, plus Root review and fresh admission. Pinned revision `2c2ebfa8`: cgrun004 fresh source `1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4`, golden `2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a` (exact 9 LF); original all.T normal `compile_and_run ['']`, `-O0`, literal-v0; real timeout.py 120 / harness 390; one selected of the 227 pool; g1 skip recorded separately. No native-oracle or full conformance claim. Historical packets are not requalified by this record.

Investigative per-document diagnostic actual Root41854 (fact, TERMINAL1/CLEAN, setup failure before helper): WT `/private/tmp/jvm-ghc-prune-perdoc-diagnostic-20261020-c941e7d2`. The command never reached the helper because `/bin/sh` re-execed `/bin/bash`, denied by the narrowed profile; exact stderr `Failed to exec /bin/bash as variant for /bin/sh (1: Operation not permitted).` Guard 0.203853541s / exit 1 / no resource STOP / 0 helper diagnostic phases; stdout empty (0B), stderr 78B. Root review missed the removed shell permission. Terminal `8c32ffdd9e597fb74df9899984befd2b05f280883553a278001baba63bc5ce54` CLEAN/FREE 15:36:01.236985Z: 2 IDs / 2 groups / 4645 stable / empty / no drift / within hard deadline. Fresh admission 15:35:58.198455Z => 3.038530s charged; SAME S1 600 now 447.921308 charged / 152.078692 remaining INCLUDING 90 cleanup (62.078692 work), no reset. ONE MANUAL diagnosed setup-correction run authorized before execution (explicit bounded ordering/retry-scope amendment after concrete diagnosis; no operator permission cycle/approval packet): restore ONLY the exact `/bin/bash` process-exec permission already present in the accepted old baseline, otherwise exact `eb5` helper / `a8d4` export / `+RTS -M384m -N1` / timing 1 / job <= 60 clipped to the current work deadline / same hard caps. NO rebuild/checker rerun/heap increase/default large replay/automatic retry; prior RED immutable and controls still RED; even a successful diagnostic is not S1/apply/parity/install/S2. Root prepares controls only and waits for the actual adoption commit plus fresh dynamic ownership/lease/host/swap/disk/cleanup. No execution by Muse.

Per-document shell-repair actual + ONE scoped source-changed strict-counter experiment adopted (UNRUN; no new goal/approval packet/framework/compatibility claim; no execution by Muse): actual Root79510, WT `/private/tmp/jvm-ghc-prune-shell-repair-20261020-0bnl5uk0`, exact `eb5` helper / `a8d4` export / `+RTS -M384m -N1` / timing 1 after diagnosed bash repair: read 41.528ms / outer 6086.147ms / entry 131B all 4 stages PASS / links 0..14 all 3 stages PASS (completed_docs 16). FIRST unmatched START `inner_doc_link15_decode_size`, then RTS heap 402653184B / exit 251 / 8.945522s / peak 414941184B / no STOP; no link15 `unpack_parse` START. Terminal `bc589b4fae32f210ae439121918f93a514f4bdb0dd47249824e57a40c6c4b3cf` CLEAN/FREE 15:42:51.458160Z: 2 IDs / 2 groups / 4646 stable / empty / no drift / within hard. Admission 15:42:38.204476Z => 13.253684s charged; SAME S1 600 now 461.174992 charged / 138.825008 remaining INCLUDING 90 cleanup (48.825008 work), no reset; original RED immutable. Explicitly scoped ONE MANUAL SOURCE-CHANGED strict-counter experiment on the exact reviewed candidate after intake: strict helper build <= 20, strict checker build <= 20, full maintained checker 384N1 <= 15, SAME `a8d4` export / timing 1 / 384N1 diagnostic <= 60 clipped to the shared current work cut. Sequential one heavy; all phase + overheads within the SAME 48.825008 work / 90 cleanup / 138.825008 total, no new window/cap/heap increase/autoretry or default large replay. Source-changed includes strict counter + fixed-width checks, original reproducer preserved. Unchanged Timing11 PASS exact bindings carry. Full transport controls MUST PASS before diagnostic qualification; failed setup/controls stop and diagnose, no autoretry. Hypothesis SUPPORTED only if SAME input + 384 link15 `decode_size` completes; later parse/graph/full helper/default fit/S1/apply/postLinker/Python oracle/two-JAR parity separate, not implied. Fresh dynamic ownership/lease/host/swap/disk/cleanup required; exact source/tool/input bindings/owned fresh outputs; preserve existing hard caps/profile including bash. Root prepares GO=false capsule from candidate `09cb` now, will bind actual intake source + this adoption before GO, not execute early. If budget cannot fit, stop without reset.

## Strict-counter actual 19 + S1 cap proposal PENDING + distinct 005/006 allocation (fact/scope only; no execution by Muse)

Basis (fact): Muse091/Root39875 TERMINAL0, LIVE clean `a7c49dad5e0265c426466cc491c115c2a19b692f`. All four product intakes exact Root FULL SOURCE CLEAN, scope append reviewed. No product change in this bounded continuation: ONE existing Goal29 status/scope append only.

Actual strict-counter 19 (fact): Root57622 TERMINAL1/CLEAN, scope `/private/tmp/jvm-ghc-prune-strict-counter-prepared-20261020-bd2e8258`, exact source `09cb` / full archive 16862 files 334299492B, intaken Transport/Check hashes match LIVE. Two strict builds PASS: helper 9 modules 6.164028708s (bin `236ec840177bc28659fc0f88cf8fdad407de4fefb1cde0344a9ccb9092d746b7`); checker 10 modules 5.826231750s (bin `4089af27055937f76ff103f545ccd40ee04669aaccdbc33c85ff683e6eab9b85`). FULL maintained checker at `+RTS -M384m -N1` PASSED 9.024588625s / peak 157663232B / empty stderr, including unchanged 32MiB+1/trailing-outer/caps and new fixed scalar widths. Diagnostic NOT ADMITTED by the existing >15s work guard, not a product failure. Terminal `c76317807bb5a08e4927ce99da994cea258a5f0b33d360a137d86ca75e1060c4` CLEAN FREE 16:01:37.099083Z / 52 IDs 8 groups 4668 stable / empty / no drift / within Hard. Admission 16:00:58.011899Z => 39.087184s charged; SAME S1 600 now 500.262176 charged / 99.737824 remaining INCLUDING 90 cleanup => 9.737824 work, below guard; CLOSED for new phase / no reset / rebuild / checker repeat. Original checker heap failure cleared under 384; large-export link15 hypothesis still UNMEASURED, no optimization finding / default fit / S1 / apply / parity / retirement claim. Root data-only runtime binding correction `50d3b8d5` preserves full 18931 original SHA map / full snapshot, restores exact 2562 source-relative files bound by accepted per-doc 16 (all active family roots / fixtures / Make; no oracle content change), runtime 4632 inputs; original copied READY counts corrected before GO `e9c3487b`. All relevant bindings verified / guard unchanged.

PENDING permission, NOT authority (fact): Root asked operator via async question to extend SAME cumulative S1 measurement cap 600 -> 720 (+120s) for ONE <=60 already-built `236` helper / `a8d4` export / 384N1 / timing-1 diagnostic ONLY, no rebuild / checker rerun, prior 500.262176 charge carried, 90 cleanup and all CPU / memory / process / log caps unchanged. Answer is PENDING. This records the proposal pending only; the extension is NOT adopted or authorized and dependent work is NOT executed before an explicit answer. Existing cap and STOP-without-reset remain.

Distinct bounded official 005+006 batch qualification adopted (UNRUN; no new goal / framework / approval packet; new cases, not renamed S1 / 004 retry): exact restored maintained `scripts/ghc_testsuite_run.py` repeated `--only cgrun005 --only cgrun006 --directory codeGen/should_run`; pinned `2c2ebfa8` original all.T / flags / actions / goldens / normalizers; normal 2 selected / 4 candidate ways / 2 normal expected passes + 2 g1 skips / JUnit 2 normal cases, actual results BET. Closed 005/006 golden classifier `b7376644` exact owned roles, no generic raw exclusion. Exact qualified installed 651/82c + current runner 6c96 / adapter 51f / config 501bc / wrapper 56b8 / source / tool / resource bindings required. Preserve the maintained runner's lack of internal supervisor: use accepted O2 controller exact `/bin/sh -c 'ulimit -t 60 || exit 125; exec "$@" </dev/null' sh <pinnedPython> ... wrapper`, CPU60 inheritance; unchanged compiler profile already permits `/bin/sh` + `/bin/bash`. Distinct 600 total / 510 work / 90 cleanup, one batch job <= 390, CPU60 / tree 4GiB / 24proc / 4cores / 32MiB physical / noout120 / query 5+1 / one heavy, no autoretry; fresh dynamic ownership / lease / host / swap / disk / cleanup. Canonical capture RSS / host / admission / retained actual raw accounting, preserve original inputs / symlinks and program outputs. No borrowed credit: old 003 windows closed; distinct 004 600 with 53.902566 charged / 546.097434 incl 90 left does not fund new cases. Upstream retained author prepares GO=false now; Root binds actual scope / reviews changed controller then fresh admission, no execution by Muse. No fresh native oracle / full 227 / Goal17 compatibility claim. This record adds facts and next scope only; all earlier criteria / evidence / resource caps and authors preserved.

## Retained-input classifier intake + official 005/006 actual + distinct 008/009/010 allocation (fact/scope only; no execution by Muse)

Intake (fact): upstream `4b3f6b8b2cefe0bea7ff0627ffe35c2ea5a7d960` (exact parent `cd97db6181c6439d55f33219733c933228f5fe6e`, Moritz author/committer, ONLY `scripts/ghc_testsuite_capture_inputs.py` + `tests/foundation/test_ghc_testsuite_capture_inputs.py`, +261/-1) cherry-picked as `26b004160dab4275e354d5b3d4457a5a64a425a7`; complete diff/diffcheck clean, tree identical to upstream; resulting hashes helper `27d627f3861620b6024ba8752202066077e8df479e249108f0780afcc9999168` / test `4060bdaae1e380c44e209909e8259f2bd2b966ed59a729c195c4aa23e2450ef6`. New additive 85-line helper + 177-line tests `is_bound_retained_expected_input` identifies ONLY exact 005/006 staged expected-link provenance AFTER cleanup (stable owned real parents / exact same capsule original mapping / literal readlink / pinned retained discovery alias / unchanged live-classifier counterpart / hash / UID / identity / repoint checks); caller MUST still count the 147B link payload, not a generic output-cap exclusion. Old live-classifier source prefix byte-identical. Carried evidence, NOT rerun: author 70 focused mock controls PASS (bounded pinned Python, CPU15/wall20/RSS31653888/output11939/audit0; failing-first 2 missing-API errors preserved); Root actual-retained packet probe 2 positive + 6 actual raw negative PASS (wall .009517/CPU .03529/RSS20938752/audit0, read-only, no program replay). No other product edits; no broad suites or heavy jobs.

Actual official 005/006 (fact): Root69533 TERMINAL1 (collector failure retained), WT `/private/tmp/jvm-ghc-official-cgrun005006-prepared-20261020-ijbphect`, source `a7c` 7-file closure + actual `cd97` scope + qualified 651/82c. Actual original pinned-GHC official maintained runner: BOTH normals PASS; fresh 005 source `19c9379d` / JAR `958e444cdce7622400e04c2dce403f769efb68f0880ad9b7fac8a38f2fa145de` stdout 196596 LF7B SHA `a3aa43b3`; 006 source `8ebf6f7f` / JAR `24121aa0a128174a6687c80b8dc1554ced47028d84bb0fc8796699d5293f73b0` stdout 13 LF3B SHA `1a252402`; runtime errs empty / status 0. 2 selected / 4 ways / 2 normal PASS + 2 g1 SKIP / framework 0; no fresh native oracle / native plan / full-227 compatibility claim. Guard 103.882638708s / peak 1324056576B / max 8 / no STOP. Actual admission 16:11:38.839313 / free 41 / disk 81564119040; terminal `83c53d258e76b999aec134f2d04dcdd05b5afc4e24c4a7b3336fb8874d0e928d` CLEAN/FREE 16:13:26.588614 / 65 IDs 28 groups 1902 stable / 498 queries closed / empty / no drift / within Hard. Charged 107.749301; SAME distinct 005/006 600 remaining 492.250699 INCLUDING 90 cleanup. No program retry. After-sealer original postdrain assertion failed ONLY on two retained absolute upstream expected-input links whose original-scratch discovery targets had been removed. Original outer exit 1 / all controls / READY / plans / results immutable. Root data-only `root-result-reconciliation.json` SHA `ef054e3fe70db43c5d48a541a8c438e0cb0e7925e056fb1f3bc3adbbd5a65344`: rehashed 1902 + preserved 15 original SHA; actual 18 canonical regular captures 15322589B + conservative 294B two exact link spellings = 15322883B < 33554432. Exact pinned alias / oracle / live classifier / raw proof; upstream independent full report + 50 affected-binding review CLEAN. Source `4b` prevents future interpretation defect; it does NOT rewrite original exit 1 or imply new harness replay. Accepted narrow product / outcome + cleanup with complete separate accounting correction; controller original T1 explicit.

Distinct routine first-008/009/010 batch allocation adopted (UNRUN; no operator approval cycle / new goal; new case batch, not same-input rerun): exact pinned original all.T normal `compile_and_run ['']` cases cgrun008/listcomprehension, 009/takeWhile, 010/lazypairpattern; goldens 12LF3B / 5LF2B / 7LF2B; no source / flags / actions / normalizers / expectation edits. Current restored maintained repeated-`--only` runner / qualified 651 / Java25 / native entry / runMainIO; upstream author implements closed classifier extension + focused checks then GO=false prep in isolated next branch, no duplicate owner. Next source intake + Root review required before execution. Proposed 3 selected / 6 candidate ways / 3 normal outcomes + 3 g1 SKIP / JUnit 3 normals, actual unknown; 227 planning pool NOT execution denominator. SAME hard caps CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB / noout120 / query 5 + cleanup 1; distinct 600 total / 510 work / 90 cleanup / job <= 390 / no autoretry / one heavy. Fresh Root GO + dynamic ownership / lease / resources / cleanup with exact source / tool / input / profile / resource binding; existing CPU60 inherited shell wrapper + sh/bash profile unchanged. Complete canonical raw / host / RSS / admission / retained streams plus separately counted exact expected-link payloads. No borrowed old 003/004/005/006 or S1 credit. 3-case planning from observed 2-case 15.3MB/104s suggests log headroom only, not a fit or speedup claim. Root executes only after actual scope + source + full changed-delta review / fresh admission; no execution by Muse.

S1 cap + Luna lane (fact): S1 operator 600 -> 720 extension STILL PENDING, NOT adopted or executed. Luna capsule `/private/tmp/jvm-ghc-prune-strict-counter-continuation-20261020-_ompwz15` GO=false / operator-approved false; current final READY `c15dd651`. Strict19 existing full-checker PASS carries; large-export measurement UNRUN. Cap 600: 500.262176 charged / 99.737824 incl 90 CLOSED for new phase. Elapsed time is NOT approval. This record adds facts and next scope only; criteria / invariants / authors preserved.

## Native full-validation core-build port + official 008/009/010 actual + source-changed parity scope (fact/scope only; no execution by Muse)

Basis (fact): LIVE clean `74cf4124b66ed8f40e1244436b159bfa074bc2c0` after 094, Root FULL 93/-6 source delta + all result SHA exact. Root 49983 next official 008009010 TERMINAL0/PASS/CLEAN, one heavy FREE now. Root agent capacity 4 incl stuck pending_init; Luna ACTIVE isolated one-test fixture correction, Upstream READONLY outcome/native oracle readiness. Writers stay <= 6 TOTAL incl all descendants, no SDK children (2 placement failures CLOSED). Muse remains sole shared integrator. S1 operator 600 -> 720 STILL PENDING, no adoption/GO/run.

Shared source change in this commit (fact): new documented root target `native-full-validation-core-build` (+ `.PHONY` / `.NOTPARALLEL`, one heavy kept) beside `native-full-validation-check-build`. No existing target could fresh-build the closure via a documented port: the check target compiles ONLY Main via `-c` against caller-bound READONLY `FULLVAL_REUSE_OBJDIR` then explicitly links the fixed 19 objects (no `--make`/rebuild/timestamp assumption), and no other target emits those 19 `.hi`/`.o` — so this is a gap fill, not a duplication. It fresh-compiles ONLY the production FullValidation import closure (`--make -no-link`, fresh owned `BUILD_ROOT/native-cli/full-validation-core-obj` + `core-dumps`, wall 120; same qualified `PINNED_GHC` vars/flags/packages as the check target; no Main/program/CLI/install/JVM/full123 module build). Static closure verified from current imports: FullValidation -> Canonical/Composer/External/Feature/Header/Literal/Metadata/Schema/Table/Validate/Jstg.Json; Composer -> Binder/Case/Expr/Free/Let/Scope/Tick/Validate/Jstg.Json; all other closure modules -> Validate/Jstg.Json/base only; Jstg.Json -> base only — exactly the fixed 19 link objects. Root binds exact HOST bootstrap 9.8.4/tool + all source hashes + owned fresh output/profile, compiles once, seals 19 `.hi`/`.o` SHA read-only; then the existing check target consumes them via `FULLVAL_REUSE_OBJDIR` with no timestamp/copy/cache assumption. Old 9.14 `fresh-fullval-obj` stays stale canonical/schema and is NEVER relabelled 9.8.4. Frontend GHC 9.14 unchanged. No second validator/pipeline/orchestration framework. Luna path/oracles/current-validator implementation, protected oracles, manifests, registry, accepted ADRs, and expected meanings untouched; USAGE gains a component-qualification note only (not normal user flow).

Actual official 008/009/010 (fact): Root official run TERMINAL0/PASS/CLEAN in `/private/tmp/jvm-ghc-official-cgrun008010-prepared-20261020-k3w4dv2r`, terminal `7473a340c6af0eb295344696dc3c95660cfd72a9a3113565333885bd0089c2b9` CLEAN/FREE 16:35:36.617956Z. 3 original official normals PASS on fresh source / qualified 651, exact goldens 12LF/5LF/7LF, empty program err 0; 3 selected / 6 ways / 3 normal PASS + 3 g1 SKIP / framework 0, no fresh native oracle / full-227 claim. Guard 156.374083459s / peak 1339506688B / max 8 / no STOP. 89 IDs / 36 groups / 1908 stable / 699 queries / empty / no drift / within Hard; Root rehash all 1908 / JAR / raws PASS. Final post-drain `4711b4ae`: regular 20870586 + 3 expected link payload 450 = 20871036 / 33554432 PASS. Original 005006 exit 1 / `ef054` correction immutable; new retained proof actually worked after cleanup. SAME distinct 008010 600: 159.174261 charged / 440.825739 incl 90 left funds THIS scope ONLY — do NOT borrow for the parity experiment.

Distinct source-changed native-validation parity qualification adopted (UNRUN; no new goal/approval packet; not another same-input failed retry): native readiness investigation found the EXISTING maintained `tests/e2e/test_native_full_validation_parity.py` (`559b5fe53`), not a missing test — FullValidationCheck SCHEMA DOC... with protected jstg2 oracle, 14 pinned fixtures + optional actual 15th. Old Oct17 actual `3e190` checker result 4accept/10refuse/1uncovered/15selected is NOT current-source qualification: CanonicalValidate+SchemaValidate changed; current cap 256 vs old 129 (resource fixture expects Uncovered); test FullValidation pin `4f7cc8` stale vs current `23b401` (comment-only delta). Older `4c0c4fc` record RED 1 IO-refusal mismatch. ALL old records preserved; current parity NEVER attempted. Luna retained author fixes ONLY the existing parity test isolated from 74cf: preserve original 129 fixture / independent oracles / semantics, align ONLY to accepted 256-bound implementation, add relevant 256/257 boundary, refresh comment-only FullValidation pin after full comparison. No test candidate delivered yet; actual fixture count/categories must be bound and Root-reviewed BEFORE GO. ONE source-matching current-256-bound core/checker + CORRECTED maintained parity experiment after Root complete candidate/criteria/binding review: distinct bounded 600 TOTAL / 510 WORK / 90 cleanup, sequential one heavy — fresh 19-module core build <= 120, existing Main-c/link <= 30, maintained parity <= 120, all clipped shared workcut; CPU60 / tree 4GiB / 24proc / 4cores / 32MiB physical / noout120 / query5+cleanup1 unchanged / no autoretry. Source core CanonicalValidate+SchemaValidate and test boundary/pins differ from the old 15-case candidate; exact complete delta / affected assumptions / old findings must be reviewed, old RED + old PASS remain. No whole-CLI build/install/export/SIMD/save-main attempt; closed native-save420 (415.256248) stays CLOSED, compile-600 pruning and S1 unrelated. Acceptance: actual current native verdicts vs unchanged independent Python oracle with explicit case/stage/category denominators incl UNSUPPORTED/UNCOVERED separate; original 129 retained and correct native 256-bound behavior; no full-schema/Python-retirement claim from focused cases. Optional actual-producer doc must be exact already-retained source/tool/schema-bound bytes; no fresh `--save-main-jstg`/export (that allowance CLOSED), no claiming old producer fresh now. Root-only GO / fresh dynamic ownership / lease / host / swap / disk / cleanup; bind source+test+all-19-module-core+tools/schema/fixtures/existing protocol, not historical binary hint. No cap increase / new attempt automatically after failure; investigate after 2. Standing-rule check for THIS distinct scope: user BUILD authorizes routine source fixes and scoped qualification with hard caps unwaived, and this record follows the same adopted-UNRUN-with-Root-GO pattern as the 004/005006/008009010 allocations above (no new goal packet, no execution by Muse); if a specific standing rule is later found to require operator approval for this source-changed scope, a concrete amendment will be prepared without execution — approval is NOT inferred from old always-approved runs. No execution by Muse.

Parity core-build actual + ONE setup-only remaining-parity correction (fact/scope only; no execution by Muse):

Basis (fact): LIVE clean `bb1a9000bb02b5877cc9598abbad8f43c6429077` after 096. Upstream ACTIVE implementation 011012 classifier + foundation tests is disjoint; Luna PREPARATION of the corrected one-phase capsule; Root GO governance; heavy FREE. Do not claim 6 active implementation.

Actual (fact): Root42392, WT `/private/tmp/jvm-ghc-native-full-validation-prepared-20261020-bvstrlks`: fresh 19-core strict PASS 9.109863915s / 244629504B; Main-only compile+link PASS 1.608649709s / 328679424B; 38 hi/o sealed readonly; checker SHA `a279ea3089ab4f138c4d09ad6f6c86294c2973735f9a70c084d2b1b265ffc3d2`. Maintained-17 parity setup FAILED: inner `sandbox_apply` EPERM/status71 before the native checker emits any row — 17 transport, 0 verdicts, not a product mismatch. Terminal `42074d6ed501caafb28fb1d08d047a960dc3ef68232e1f764040bffc997288ad` CLEAN/FREE 17:01:48.220345Z: 60 IDs / 9 groups / 431 stable / 72 queries / empty / no drift / within Hard; all 431 Root-rehashed; physical 387689/33554432. SAME 600 charged 12.968245 / remaining 587.031755 INCLUDING 90 cleanup (497.031755 work). Original RED preserved. Compiler phases already PASS and stay carried.

ONE explicit diagnosed manual SETUP-ONLY remaining-parity correction (UNRUN; no new goal/packet; no sandbox=False; no checker/profile/test/oracle/expected changes): independent retained Luna full affected source/security review + Root read found the outer compiler.sb already allows sandbox-exec, but the trusted Python parent calling maintained `jvm_sandbox.launch` triggers the nested sandbox_apply refusal. Repair ONLY the native-parity outer argv: run the trusted Python harness directly under the SAME Root guard + shell CPU60 / clean env / source-tool-fixture bindings / owned cwd-TMP-results. Preserve the inner native checker's DEFAULT sandbox=True, deny-default/network/fork, allowlisted exact inputs/libs, wall120/CPU60/1MiB streams/group-kill/run-dir cleanup. Explicit trust boundary: the trusted Python parent no longer has outer compilerSB filesystem/network restriction — do NOT claim it remains sandboxed. This source path reads/hashes/validates JSON data, writes owned evidence, and performs otool-linked library discovery; fixtures are never executed as code; no network calls in the bound harness. Scope: SAME original 600 cumulative, carry 12.968245 charged, remaining 587.031755 incl 90 cleanup; all caps CPU60/tree4GiB/24process/4cores/32MiB physical cumulative/nooutput120/query5+cleanup1. ONE remaining maintained-17 parity job <= 120 with fresh dynamic ownership/host/swap/disk/FREE lease + new abs work cut from cumulative remaining. No build/link/full-CLI/install/export/old-passed-controls/oracle-reproof reruns; the protected Python oracle executes only as necessary within the corrected maintained case. No automatic retry/cap increase/reset; investigate further failure. Require all readonly original core/checker source/tool bindings unchanged and preserve the old-17-transport RED. Root-only GO after final corrected-capsule review/adoption; no execution by Muse. Acceptance unchanged: 4accept/12refuse/1Uncovered/17selected, native rc1/unittest0/empty native stderr/unchanged bindings/owned cleanup; unsupported separate; no full-schema/Python-retirement/Goal-completion claim. Old native-save420/prune-compile/S1 unaffected; S1 extension STILL PENDING/no GO.

## Official cgrun011/012 capture-input intake + distinct qualification allocation (fact/scope only; no execution by Muse)

Basis (fact): LIVE clean `e51c1f53e286f39ddc75ebe65da7fcdcde945a42` after 097 / Root70904 TERMINAL0; Root FULL 8-line actual + same-600 remaining parity setup amendment reviewed SOURCE CLEAN. Luna prepares that same-cohort one-phase continuation; Root-only GO / fresh admission. No build / oracle / program execution by Muse.

Intake (fact): upstream `8124c501877ef492e52d7cc1ea9e8ff22af68039` (parent `bb1a9000`, Moritz author) cherry-picked author-preserving, ONLY `scripts/ghc_testsuite_capture_inputs.py` SHA `df426b5dd8f22232136905495fc4296b18ebd3c5063786fc323fc91d83938263` + `tests/foundation/test_ghc_testsuite_capture_inputs.py` SHA `0d8324018f5be6ebd058d50da4b9261e8d41c1032969612b3311edcc2deda6fe`; +84/-4 Root FULL diff + author/stats SOURCE CLEAN: closed 011/012 additions only, public signatures / strict identity / path-role / bounded reads / retained link provenance + payload accounting unchanged. 011/012 share the 003 golden hash `084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0`; new negative controls explicitly prevent equal-hash confused path/role and adjacent 007/013/014/raw-output exemption; independent oracle expectations untouched. Carried author evidence, NOT rerun: 4 failing-first expectedFAIL / 0 error / 0 skip, then 46 affected PASS / 0 skip / 0 error, 0.118844s / RSS 32178176B under CPU15s / wall20s / RSS128MiB / output1MiB, audit0; old unchanged controls carried, no full rerun needed. No actual compiler / harness / JVM verdict claim yet.

Distinct bounded official 011/012 batch qualification adopted (UNRUN; no new goal / approval packet / framework; new cases, NOT retry / reset / credit-borrow of old 004/005/006/008/010 / prune / native-save / S1): exact maintained `scripts/ghc_testsuite_run.py --directory codeGen/should_run --only cgrun011 --only cgrun012` via the accepted Root guard / trusted parent / native CPU wrapper; original pinned `2c2ebfa8` all.T normal `compile_and_run ['']`, default O0 / literal v0 / flags / actions / goldens / normalizers preserved. Exact pinned 011 source 508B SHA `0ffd5eed0be4ad48b063ce795315c05ccfee54ed25612d032ba76475bdd9ad1f`; 012 source 1064B SHA `7788f5473a40a873c639d55bfe05ebbc1dd06884f4027b221cae0f2eb4ee9bbc`; both protected stdout 3B `42` LF SHA `084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0`. Next result: 2 fresh-source official normal PASS + 2 g1 SKIP / 4 candidate ways / 2 selected, exact `42` LF / empty program stderr / exit 0; compile / runtime / framework / differential / unsupported kept separate. Qualified installed 651/82c + current exact 7-file harness closure + pinned tools / source / schema / case bindings, preserved original oracles; no fresh native oracle / native FIRST / full 227 / Goal17 completion claim. Distinct 600 total / 510 work / 90 cleanup, ONE job <= 390 clipped to the shared workcut; CPU60 / tree 4GiB / 24proc / 4cores / 32MiB physical / noout120 / query 5 + cleanup 1; one heavy / FREE lease / fresh dynamic ownership / host / swap / disk + cleanup; no autoretry / cap increase / reset. Count retained expected link payload as physical, all raw output strict canonical regular; no overbroad golden exclusion. Upstream prepares GO=false; final source / scope bindings + Root review + Root-only GO precede execution. Old passed batches cannot fund new cases. S1 extension PENDING unchanged. No execution by Muse.

## Official cgrun013/014 capture-input intake + actual 011/012 + distinct 013/014 allocation (fact/scope only; no execution by Muse)

Basis (fact): LIVE clean `e8bb1c158c8b14dcf4795778fd20a6948a5aa702` after 099 / Root53542 TERMINAL0. Root actual 011/012 TERMINAL0/CLEAN now. Luna narrowly corrects 17-parity control evidence binding/scope copy GO=false; Root-only GO later. No product overlap.

Intake (fact): upstream `25d83c2a9e147b7f804a180dca2a902949ce5224` (EXACT parent `e8bb`, Moritz author) cherry-picked author-preserving, ONLY `scripts/ghc_testsuite_capture_inputs.py` blob `75e633042949f76967b0ba24fe20652095d5ffe3` + `tests/foundation/test_ghc_testsuite_capture_inputs.py` blob `6670ccac8d15d47388881e51b362d6f63aaf3f7e`; Root FULL +85/-5 diff + author/stats SOURCE CLEAN: closed 013/014 pairs additive, exact path role/identity/repoint/ownership/retained positive provenance + payload accounting meaning unchanged. Bound reads per-case pinned bytes + 1, new max 17 ONLY for 014 16B; no unbounded/global read/API change. Explicit quoted-Haskell show/backslash-n goldens unchanged; 015 foreign-putchar remains UNADMITTED (separate boundary, NOT observed failure). Carried author evidence, NOT rerun broad: parent 4 expected FAIL / 0 error / 0 skip, final 48 affected PASS / 0 skip (44 new + 3 boundary + 1 affected old), 0.169963s / RSS 31752192B under CPU15s / wall20s / RSS128MiB / output1MiB / audit0. Narrow post-intake foundation file 230 tests OK. No full broad repeat / actual GHC/JVM verdict claim yet.

Actual official 011/012 (fact): Root29383, WT `/private/tmp/jvm-ghc-official-cgrun011012-prepared-20261020-lbap7fd8`, source `e8bb` / qualified 651: 2 fresh-source official normal PASS + 2 g1 SKIP / 4 ways / framework 0, both exact 42LF / empty compile and program stderr / exit 0. Guard 122.282556209s / 1304018944B / max 8 / no STOP. JAR 011 `c0d7a02dfe49f32f137c68751fb05099ab0ee47870cb8950b8c40800d989586e`; JAR 012 `8561e9c2863ef6b61338c4ce743efa46f8d7bda09998059e37fc4fbf5d9c5ab4`. Terminal `f01bc52f6c4b663eaaf55190ffda7b96a3e3b9c9132a277df14303c2ae4b570f` CLEAN 17:14:46.578943Z / 63 IDs / 26 groups / 1916 stable / 577 closed queries / empty / no drift / within Hard. Physical 19269463 regular + 294 expected link payload = 19269757 / 33554432; postdrain 40136 `bbd`. SAME 011/012 600: 127.197634 charged / 472.802366 left incl 90 funds ONLY that closed case scope. Root all 1916 + JAR/raw verified; independent Upstream complete affected-70 hash bindings / source / flags / oracles / cleanup / physical CLEAN / no replay. Retained native 011/012 exact source/tool/output matches; old common/lint argv lacks literal O0/v0; no fresh oracle / native FIRST / full 227 / Goal17 claim.

Distinct bounded official 013/014 batch qualification adopted (UNRUN under current Goal29; no new goal / approval packet / framework; new cases, NOT renamed retry / reset / old-credit borrow): existing maintained `scripts/ghc_testsuite_run.py --directory codeGen/should_run --only cgrun013 --only cgrun014`, pinned `2c2ebfa8` original all.T lines 17-18 normal `compile_and_run ['']` no flags/input companions, default O0 / literal v0 / normalizers / actions / goldens unchanged. 013 source 2222B SHA `8b5bd48028237d828166d3b6b7f754f4d844b91d036ed4e3832b579eb635528b`; golden 7B SHA `e59660ee960c614fb40611beef4aa18a0589f7268737473eb924ea2c300b7460`. 014 source 141B SHA `219e354c21cdca08cdcd80bd202db49b9c2f05bc945f30e0b844e860d9124e19`; golden 16B SHA `a3a2cf633f4e293ab3c0b45cc91ba60141374788900a734449da87627c7e9c6f`; literal quotes/backslash-n preserved. Expected 2 normal PASS + 2 g1 SKIP / 4 ways / 2 selected, exact original raw goldens / empty stderr / exit 0, compiled fresh through qualified 651/82c; failures/unsupported separate. 600 total / 510 work / 90 cleanup / one 390 max clipped job; CPU60 / tree 4GiB / 24 process / 4 cores / 32MiB physical / noout120 / query 5 + cleanup 1, one heavy / Root-only GO / fresh dynamic ownership / FREE lease / host / swap / disk + cleanup. New cases not renamed retry/reset/old-credit borrow; no autoretry/cap increase. All old budgets/REDs remain; no broad compat / full 227 / native plan / fresh native claim. Bind exact current 7 source files / tools / scope / native assets / pinned original cases; strict canonical raws + positive expected-input provenance / link-payload accounting. Upstream retained owner prepares GO=false after canonical tip; no execution by Muse. Protected oracles/tests meaning / frozen actuals unchanged. S1 extension STILL PENDING / no GO.

## Current-validator 17-parity actual + official 013/014 actual + distinct broader validator-corpus scope (fact/scope only; no execution by Muse)

Current-validator 17-parity actual (fact): Root45446 TERMINAL0, WT `/private/tmp/jvm-ghc-native-full-validation-parity-continuation-20261020-6fd83a2c`, same `a279ea3089ab4f138c4d09ad6f6c86294c2973735f9a70c084d2b1b265ffc3d2` checker, no rebuild. Maintained 17 PASS: 4 acceptance / 12 refusal / 1 native Uncovered / 0 mismatch / 0 transport failures / 0 unrun. Native 0.76561425s / rc1 / empty err; unittest 1.243s / 0. Guard 1.640028625s / 76464128B / max 2 / no STOP. Terminal `5e24a99ab93fb8735e33e7cdbd92f5ca433c07a57f80519955d81e2875a5f454` CLEAN/FREE 17:28:35.043406Z: 4 IDs / 3 groups / 470 stable / 11 closed queries / empty / no drift / within Hard; Root all 470 + profile / results / stages / before-after verified. Physical 421226 incl old 387689. Attempt 2.19305s; SAME focused 600 cumulative 15.161295 charged / 584.838705 remaining incl 90 funds ONLY focused-17 scope, no borrowing for new corpus. Original 17-transport RED 42074 preserved. Focused 17 is not full-schema / Python-retirement / whole-CLI / compat. Root coordination mistake: corrections were sent via send_message to the COMPLETED author, so the author stayed idle until a followup task resumed; later active prep corrected to ready -- do not claim that waiting time as implementation. No fabricated duration.

Official 013/014 actual (fact): Root46847 TERMINAL0/PASS/CLEAN, WT `/private/tmp/jvm-ghc-official-cgrun013014-prepared-20261020-_cgxyod6`, source 615d / qualified 651. 2 fresh-source official normal PASS + 2 g1 SKIP / 4 ways / framework 0; exact original quoted 7B/16B raw goldens, empty compile+run stderr, exit 0. Guard 100.516882s / 1360510976B / max 8 / no STOP. JAR 013 `ced9b55a8efd03ebd0d47e42c0d5d903d9690f54bd0c5ba703c08e8d8717c8d7`; 014 `1f5d3af72a4d0ddd7a210174c15257aeffd3471ee2a8c3fc2bafe78c64fdb981`. Terminal `a28878834c1ba03c0a0fb743a05c9920fee0b3e36b2edf0027e4787b72090d24` CLEAN 17:32:11.980152Z: 65 IDs / 28 groups / 1928 stable / 564 closed queries / empty / no drift / within Hard; Root all 1928 + JAR / raw / accounting verified; independent Upstream affected review DONE/CLEAN: exact source / flags / protected goldens / native bindings / all 564 census + 19 regular 2 proven links checked, no replay or packet mutation, no new compatibility claim. Physical 17731786 regular + 294 expected-link payload = 17732080 / 32MiB; postdrain `60e8d1bb`. SAME 013/014 600: 104.549371 charged / 495.450629 remaining incl 90 funds ONLY that case scope, no old credit. Historical native 013 normal-3 / 014 normal-4 bound to exact sources / tool / output with old common-lint argv delta; no fresh / native-FIRST / full-227 claim.

Distinct broader CURRENT-validator corpus qualification adopted (UNRUN; no new goal / approval packet / framework; different broad corpora and checker Mains from focused 17; no duplicate or reopened native-save420 / prune / S1 / old scalar-case budget): build the two existing Mains (SchemaValidateCheck, CanonicalValidateCheck) against the CURRENT sealed read-only 19-core `a279` family via the two new root targets, then run the UNCHANGED maintained canonical/schema oracle scripts with `--native` exact fresh binaries and `--actual` exact historical ae554. Bounded 600 total / 510 work / 90 cleanup, sequential one heavy in 4 phases: two Main-c/link <= 30 each, then canonical/schema comparators <= 180 each incl native <= 120; clip shared abs work cut, fail fast, no autoretry / cap increase / reset. Same CPU60 / tree 4GiB / 24 process / 4 cores / 32MiB physical / no-output 120 / query 5 + cleanup 1; exact tool / source / all referenced corpus / protected oracle / readonly-core / producer bindings, fresh absent outputs / results, dynamic ownership FREE lease host swap disk + cleanup; Root-only GO after full candidate / scope-delta review. Preserve original protected TSVs / classifications; byte-only SKIP / Uncovered / refusals separate; no all-UTF8 / full-schema / Python-retirement / Goal-completion claim from sample or checkers alone. No whole-CLI / build / install / export / save-main / new-producer attempt. If an existing exact current accepted broader proof is found, carry it unchanged and do not repeat it. Root / source-qualification owner later prepares one GO=false capsule with the same accepted guard flow; no framework or packet cycle. No execution by Muse.

## Broader validator-corpus actual attempt 1 (link RED) + SAME-scope canonical-link continuation (fact/scope only; no execution by Muse)

Actual attempt 1 (fact): Root60633 TERMINAL1 on the immutable original `/private/tmp/jvm-ghc-native-validator-corpus-prepared-20261020-ihoqppp_`. LIVE clean `38ec51a00b976cbd1060913c528441ba62d6d7e7`. Schema Main-c/link PASS 2.400941584s / RSS293683200 / max8; canonical Main-c succeeds then link FAILS `ld: Absolute addressing not allowed in arm64 code but used in _Lc1bIS_info referencing _JstgziJson_parseJson_closure`, make exit 2 / 1.499454709s / RSS270303232 / max8. Both schema/canonical comparators UNRUN. Terminal `0d2d2bec0d0cf32c9b32f5fbd166637da498e40fee7b22de0a646f961b925420` CLEAN/FREE 17:53:46.725495Z: 34 IDs / 7 groups / 2363 stable / no drift / empty owned scratch / within Hard; physical 1312967B of 32MiB, terminal physical `8447667524e6711df5e12715dc39dcb81c248f57edd9e7443dd40c78ca096b87`. Same original 600 (start 17:53:41.715381) charged 5.010114 / remaining 594.989886 incl 90.

Cause (fact, candidate Makefile wiring, not test/oracle weakness): the canonical target linked only `CanonicalValidate.o Validate.o`, but `Validate` imports `Jstg.Json` (and `CanonicalValidate` imports both `Jstg.Json` and `Validate`), so the transitive link closure MUST include read-only `$$FULLVAL_REUSE_OBJDIR/Jstg/Json.o` exactly as the passing schema target does. The earlier Root review missed this transitive closure; recorded plainly. Fix in this commit ONLY: add `"Jstg/Json.o"` to the `native-canonical-validation-check-build` linker argv (+ its two descriptive lines). Schema target, both Mains, 19-core, protected oracles/TSVs, profile, and pins unchanged.

Continuation (UNRUN, SAME 600 cumulative, not new/reset/borrow): carry the passed unchanged schema binary, exact read-only 19-core/source, protected oracles, and old RED/captures; do NOT repeat passed schema/core builds. ONE canonical Main-c/link <= 30 with the fixed owned Makefile, then the UNCHANGED schema/canonical comparators <= 180 each (natives <= 120). Same CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB physical / no-output 120 / query 5 + cleanup 1, absolute clips, 90 cleanup reserve, fresh dynamic ownership/lease/host/swap/disk + cleanup, fail-fast, no autoretry. Whole-CLI / native-save420 / prune / S1 stay closed/pending respectively; NO comparator/native qualification claim until actual. Root/Luna own the thin prepared GO=false candidate later; no approval packet/framework or whole-historical reproof. No execution by Muse.

## Distinct bounded ordinary cgrun015 producer capture (UNRUN; no new goal / approval packet / framework; no execution by Muse)

Next useful product prerequisite: exact ordinary qualified producer capture for pinned upstream codeGen/should_run/cgrun015 foreign putchar. The existing qualified 651 frontend already exposes the ordinary --jstg-out interface and stays unchanged as an installed qualified resource; no current CLI rebuild, --save-main-jstg, or --jstg-only work is needed. Upstream-verified exact frontend: /private/tmp/jvm-ghc-native-batch-install-corrected-20261019-c44h3hve/build/installed current/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend, SHA 830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e, 156435200B. Ordinary argv shape from qualified 651 SourceToJar: FRONTEND --jstg-out OWNED/jstg -O0 -no-link -outputdir OWNED/ghc -iOWNED/src OWNED/src/cgrun015.hs; frontend lint checks are empty; -v0 is handled CLI-quiet and is NOT passed to the frontend, so do not invent a literal observed argv. Installed frontend carries baked matching 9.14 yvg3/lib/pinned 2c2ebfa8 sources. Source 015 is 707B SHA dafce2b5380dc25d387e79543c193066d4b7eb6a6b385559dff1985aedfedba9 with unchanged golden A-noLF 559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd. Scoped search found no retained 015 JSTG; no actual 015 capture or JVM case claim exists.

Scope (new operation only; no borrowing or reopening of any closed 420 transport/prune/S1/old-official-case cohort): local qualified frontend/profile/tool closure plus exact source binds, fresh owned source/ghc/jstg/HOME/TMP dirs; network-denied compiler sandbox as the accepted 013/014 tool closure with only owned-paths delta. One frontend phase <= 120 wall / CPU 60; total 240 with 150 work and 90 cleanup, no autoretry, absolute clips, unchanged tree 4GiB / 24 proc / 4 cores / 32MiB physical / noout 120 / query 5 + cleanup 1, fresh ownership with FREE lease, host swap/disk, and cleanup. No JVM code generation / JAR assembly / linking or execution of native calls, and no frontend flags/profile/source/pin changes; ordinary pinned-frontend GHC code generation / object outputs under -no-link remain allowed and required to preserve the already qualified ordinary producer route. No new mode/flags/route: this is a Root wording correction, not an alternate producer qualification. All 240/150/90/caps/owned outputs/bindings remain unchanged. Upstream 015 preparation will bind this corrected scope before final seal; worker scope is untouched and not redirected. Capture the fresh literal argv and the actual foreign label, convention, safety, target, is_function, argument/result representations, and state tokens from the emitted document; do not guess CChar/CInt ABI. Retain the original generated document, raw stdout/stderr, source/tool/producer receipts; validate the JSTG with the current qualified native checker against the exact schema only if supported within the phase, separately, without claiming full compatibility from capture. Existing protected oracles and goldens stay unchanged. Product putchar helper dispatch waits on the actual ABI contract plus the stdio flush/lifetime decision, not on a new generic FFI framework. The maintained target/producer route is already USAGE 147-155 / test_frontend documented; no second pipeline and no whole-CLI pruning/S1/closed-current-build requirement for this ordinary route. Root prepares and executes after one heavy lease; no execution by Muse. Luna's 578-bound immutable validator scope is untouched and is not rebound by this unrelated 015 append. No SDK placement retry.

## Validator-corpus linkfix-continuation actual (comparator PASS with summary-selector failure; batch stays RED; fact only, no execution by Muse)

Actual (fact): Root40572 TERMINAL1 on owned continuation `/private/tmp/jvm-ghc-native-validator-corpus-linkfix-continuation-20261020-4f2d9c`. Fixed canonical Main compile/link PASS 2.848852916s / RSS249872384 / max8; binary SHA `fb14a39ac17a7278699e6811c2455e64b0590f8af93776bba5bad38c5e12d6a9`. Both UNCHANGED protected comparator sources ran with rc 0 / empty stderr / no cap stop / clean process groups: schema 9.086269833s / RSS86343680 / max2, stdout SHA `c4fdb54a188fa86745067d9e30e9eda2fc302097cf3c63cc1452c2143bf2ff06`; canonical 2.104801793s / RSS480526336 / max2, stdout SHA `cefe514e090f90e307e28ee741c62fd7d3c399d7147d4a15aa946f4437d6a476`. Native SCHEMA 884 rows = 442 Pass / 433 Fail (expected refusals) / 9 Uncovered; native CANONICAL 382 = 258 Pass / 119 Fail / 5 Uncovered. Protected full canonical oracle 168 vectors (5 byte-only) + 211 fixtures (1 byte-only) unchanged; native eligible 163 + 210 plus 4 real docs + 5 probes = 382, six byte-only SKIPs explicit. Schema 4 real + 15 boundary + 657 projected + 208 existing = 884. No mismatches reported by the unchanged comparators. The wrapper guard then went RED because its required_stdout expected 168/211 in the NATIVE footer instead of the already-source-declared 163/210: controller-summary selector error, not a native verdict mismatch. Root + retained author Luna independently checked the protected script/table pre-existing strict-UTF8 exclusions / raw rc0 / class counts / all 2424 bindings / census / caps; no rerun and no oracle/TSV/assertion changes. ALL original guard/batch RED is preserved; classification is actual comparator PASS with summary-selector failure, NOT whole-batch PASS. A future authorized run's wrapper selector uses literal 163 vectors / 210 fixtures / 6 skips; no new run is needed on unchanged inputs just to fix the summary. Whole-UTF8 / whole-schema / Python-retirement / full-CLI / compat remain unclaimed. Terminal `a22348a3ffa1ec7e01aeb069d2f2f97d2ac70ed56e5ccd661d27f8c051f6516d` CLEAN/FREE 18:05:06.723012Z: 22 IDs / 8 groups / 2424 rehashed / 69 closed queries / empty / no drift / within Hard; physical 2834596 incl old 1312967, receipt `01cfa1b8db6b08c7c2a4a9247a38652225031bf856e5a782eb3898f5ad8fcae9`. Attempt 15.647745s; same 600 cumulative 20.657859 charged / 579.342141 remaining incl 90 funds ONLY that validator cohort, no borrowing/reset/new attempt. Old 60633 canonical-link RED preserved. Root metadata-only scope parent correction 3e0 -> actual 38ec preimages in root-metadata-correction-preimage; old schema 5189 chmod 0555 before GO with hash unchanged. No semantic code changed in this reconciliation.

## Ordinary cgrun015 producer capture actual (fact only; capture, not qualification; no execution by Muse)

Actual (fact): Root54082 TERMINAL0 on owned `/private/tmp/jvm-ghc-cgrun015-capture-prepared-20261020-6mb3211n`, using the ordinary qualified 830f frontend on the 707B source `dafce2b5` with pinned 9.14 / `2c2ebfa8`, with the literal prepared-SB-wrapped `--jstg-out` / `-O0` / `-no-link` argv actually executed. Phase 0.448771709s / RSS 179486720B / max 3 / exit 0 / no STOP; stdout EMPTY, stderr 42B `ghc-jvm-frontend: wrote 1 documents: Main\n`. Fresh `Main.jstg.json` 32276B SHA `aaeaf4e8af93952b95870c733d096a6646d8a11bc92a7cd911c1954071575366`, now read-only. Terminal `b95de96b2b0801a28fb7636e9793c62d339556997a2d7e0ed4820db422c74df8` CLEAN/FREE 18:18:27.021575Z: 4 IDs / 2 groups / 133 rehashed / 5 closed queries / empty / no drift / within Hard; strict physical 77871B / postdrain `e87351b9e345cf8661490a534f9061c3b111a94b776879f71e793a1d2b2811ae`; attempt 1.601785 charged / same 240 remaining 238.398215 incl 90 funds ONLY capture, no reset / borrow / autoretry. Capture only: NOT JVM putchar execution, FullValidation, native program, or compat qualification. Root actual node: inside `Main.finish`, static / unsafe / ccall / is_function true, label `putchar`; args lexical `ds1` int8 plus zero-rep `ghc-internal.GHC.Internal.Prim.void#`, `result_reps` `[int32]`. Binder names are capture evidence, not entry-selection heuristics. Fresh read-only adversarial `stdio_putchar_contract_review` is running on the exact captured shape plus current FFM / errno / lifetime / shutdown; contract decision and helper implementation are pending, with no signedness guess, no Java println substitute, and no general FFI framework. Criteria, oracles, caps, and registry unchanged.

## Distinct bounded existing-CLI local-modules qualification allowance (UNRUN first case; no new goal / approval packet / framework; no old-cohort borrow / reset; no execution by Muse)

Scope (new first UNRUN case operation only): the existing unchanged `tests/e2e/test_native_installed_cli_basics.py` `NativeInstalledCliBasics.test_04_local_import` ONLY: fresh `Main` + `Greeting` modules through the installed native 651 command, then ONLY the JAR copied elsewhere plus a clean Java25 `-jar` run, expecting exact `Hello Local!` LF, empty stderr, exit 0. Exact test SHA `7633bc72d73c0ef6c6fbcc6122fecf8cccd3f1657df1bf502bdd30d203505f88`; source is the accepted 11-file bound snapshot `/private/tmp/jvm-ghc-current-batch-default-hello-20261019-6ygk1are/source`, not copied. Qualified 651 CLI `82c62e0f` / prefix receipt `e9366607` / current JDK / native asset profile bindings unchanged; no CLI / RTS / rebuild / fallback / profile widening. Local04 accepted proof not found: old notes queued 04-06, so never claim default-Hello results prove imports. Root/Luna prepared GO=false `/private/tmp/jvm-ghc-native-local-import-prepared-20261020-kzrv2p4e`. Single existing-selector outer <= 390, test frozen compile <= 300 / run <= 120, total 600 / 510 work / 90 cleanup, absolute clips / one heavy / no autoretry; CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB physical / noout 120 / query 5 + cleanup 1 / fresh ownership FREE lease host swap disk + owned group / asset / scratch cleanup. Existing compiler and guest deny-default/net profiles and correct standalone-JAR refusals retained; no new JVM / CLI helper / pipeline / framework. Authoritative case output comes from the bound test AST, not backslash spelling. Root GO next only after complete changed delta / bindings plus fresh admission. Positive 2-module leg only: no broad criterion-8 / default `-o` / helper-edit / missing-module / native-FIRST acceptance claim until actual relevant outcomes. Other closed native-save420 / prune / S1 cohorts remain closed / PENDING.

## Bounded existing-CLI local-modules actual (fact only; positive 2-module leg; no execution by Muse)

Actual (fact): Root10924 TERMINAL0 on owned `/private/tmp/jvm-ghc-native-local-import-prepared-20261020-kzrv2p4e`: original maintained `NativeInstalledCliBasics.test_04_local_import`, fresh `Main` + `Greeting` via qualified native 651 then ONLY the JAR copied elsewhere, exact `Hello Local!` LF 13B plus empty stderr and exit 0. Phase 52.467649542s / RSS 1274904576B / max 6 / no STOP; terminal `3b646d9e555366bbb221a4164ce7d3bfea4e187b6ee94af08291a8a47606b89a` CLEAN/FREE 18:36:49.997799Z: 32 IDs / 17 groups / 3678 Root-rehashed / 287 closed queries / no drift / orphans / scratch / assets. Strict physical 11,416,831B / 32MiB postdrain `be0c7ede54364c5515509cf2b8bcd3af77d0c2ccba6d6c3289af74a11515a674`. Charge 59.928234 / SAME 600 remaining 540.071766 incl 90 ONLY the local case, no reset / borrow. JAR `68b79960a414d0229a01b0700b244b1e2ee7ea1192c48aa4a0164561d2086858`. Positive 2-module leg only, not all-criterion-8 / helper-edit / missing-module / native-FIRST. The old local scope stays immutable for unrelated shared edits.

## Narrow libc stdio putchar decision and shared wiring batch (fact/scope only; compile/runtime UNRUN; no execution by Muse)

Decision (narrow, routine BUILD scope; no new goal / approval packet / review clock / full gate): admit ONE exact foreign symbol `putchar` as ADR 0015 allowlist version 7 (19 v6 rows data-identical carried plus 1 new exact row), with the exact captured shape only — `ccall unsafe static` is_function `putchar(int8, void#) -> [int32]` — lowering to the delivered synchronous `LibcStdioOps.putchar` leg (signed-int8 input promoted, full C int result: successful -1 char yields 255, EOF stays -1; EOF captures errno to DeviceErrno, success preserves under existing TARGET policy; native cold/warm errno differentials still owed). Stream lifetime stays owned by libc: no FILE* exposure, close, or buffering change. The internal `fflush(NULL)` process-exit operation is documented launcher-boundary behavior, not a user admittable symbol. No general FFI framework/search/assets/properties, no private JDK/JNI/Unsafe/critical. Preserved: independent expected behavior and refusals; original cgrun015 stays the oracle/acceptance with its goldens unchanged.

Batch (fact): Luna branch `agent/grok/0029-libc-stdio-20261020` retained author-preserving onto this line (commits `d8cdbbe558` + `bbcc71e689`, exact base `e3c3f5387`; diffcheck clean; blobs SHA256 `c0b787321d0a58c6c4745732a93cdfd3d22b6e90a2973130cc85167c2aca38b1` + `926158e9f1da3aa4828083eb4b6fec210c63a3f8ddf3f7e8ba874b47465dc253`; no helper reimplementation). Shared wiring by the sole integrator in this batch, all UNRUN (no compile, no JVM execution, no heavy job; Luna holds the only heavy lease for the direct helper check): `Admission` new `STDIO_PUTCHAR_LABEL` + `stdioPutchar()` predicate + dispatch; `Codegen` new `CD_LIBCSTDIO`/`MT_LIBCSTDIO_PUTCHAR` + `emitStdioPutchar` + dispatch (explicit-stack unsafe pattern, int32 result i2l to long); `Loader` ONE `RTS_ALLOWLIST` entry (packaging untouched per clock precedent); `NativeBootstrap` stdio lane select immediately after `PosixFdOps` + five-lane `isNativeSelected` + docs; `Main.main` + `JarMain.main` true process-exit boundary via shared `flushLibcStdioForProcessExit` (guarded `isNativeProfile`, after run and any signal delivery attempt, immediately before `System.exit`; C result discarded, requested status preserved; never embedded run/`hsExit`/scheduler/hook/per-putchar/pre-signal); new `stdio-putchar` fixtures (`PutcharStdioOk` + `PutcharStdioResult`) with focused `stdioPutchar` checks in `FFIAdmissionCheck` via the maintained compiler-test regression route (conv/safety/target/function/label/arity/reps mutations, independent goldens); `docs/adr/0015-allowlist-v7.json` (20 rows; SHA256 `9ea58ff46edf6fa19ce7e780de7a4b95163b06610e723e2682d58bece810ce7e`; v7 rows[:19] compare equal to v6 rows as row objects including the clock `carried:false` annotation, plus 1 new putchar row) plus the matching normative pin block/protected data amendment. Old actual source/scope criteria unchanged. Next: Root actual on the assembled tip only — existing `rts-build-fast`/`compiler-build-fast`/`test-build-fast`, affected `CompilerAbiCheck`/`FFIAdmission`+`LibcStdioCheck` (new `rts-stdio-check`)+`NativeBootstrapCheck`, maintained NEW-prefix install reusing qualified 651, fresh Hello plus 3 new native-FIRST putchar cases (ascii, ff, exit 7); one leased 600/510-work/90-cleanup operation. No `make check`/`make ready` prerequisite here — `ready` is release qualification only; original completion criteria unchanged.

## Source integration actual (fact/source-only; runtime UNRUN; no execution by Muse)

Intake (fact): upstream `526c963227` (branch `agent/grok/0029-upstream015-capture-20261020`, base `e3c`) cherry-picked author-preserving, ONLY `scripts/ghc_testsuite_capture_inputs.py` + `tests/foundation/test_ghc_testsuite_capture_inputs.py` (exact 015 golden input registration, 2-byte bounded read/max-17 preserved; no runtime/qualification claim); Luna `22519026a` + `fe972147e` (branch `agent/grok/0029-libc-stdio-20261020`) cherry-picked author-preserving, ONLY new `tests/e2e/test_libc_stdio.py` + `tests/fixtures/libc-stdio/{positive,signed-byte}/Main.hs` (CChar(..)/CInt(..) constructors, fixture SHAs `837b6fa6`/`7360577e` pinned in-test; native-first/provenance gate owed, registry not runtime claim). Base helper `d8`/`bbcc` equivalents already on this line, not re-picked. Author-exclusive loan `scripts/testsuite_exec_route.py` + `tests/e2e/test_ghc_testsuite_exec.py` untouched; no duplication.

Integrator fixes (source-only, this tip): `FFIAdmissionCheck` stdio assertion `(IJ)I` -> `(J)I` (actual `LibcStdioOps.putchar(long)->int` descriptor; admission/refusal expectations unchanged); v7 row-18 `carried:true` -> `false` so v7 rows[:19] compare equal to v6 rows as row objects (verified `==`), new hash `9ea58ff4`, frozen pin recomputed, v6/protected pins untouched; `NativeBootstrapCheck` pure/native stdio assertions added with four-lane -> five-lane docs; `NativeBootstrap` signal-pair wording fifth/sixth -> sixth/seventh; new documented `.PHONY` leaf `rts-stdio-check` runs maintained `LibcStdioCheck` via `rts-test-build` with `-Xmx256m -XX:ActiveProcessorCount=4` (child `ActiveProcessorCount=4` now intaken author-preserving as Luna `f6199c583d`, one line, test-only).

Follow-up intake (fact, source-only, this tip; runtime UNRUN): Luna `f6199c583d` + `b39493928` (branch `agent/grok/0029-libc-stdio-20261020`) cherry-picked author-preserving — new `tests/fixtures/libc-stdio/exit-status/Main.hs` SHA `b719f7e067650c348c360d8af64a39525545419ef802d769a99422c3d9c50915` (emits A, checks CInt 65, `exitWith (ExitFailure 7)`), `PutcharCase.expected_exit_status` default 0 + third selector, old expectations unchanged; native oracle and copied JAR both assert exact A/no-LF, empty err, status 7 — plus upstream `b709d2b98c` (branch `agent/grok/0029-upstream015-capture-20261020`) cherry-picked author-preserving, ONLY `scripts/testsuite_exec_route.py` + `tests/e2e/test_ghc_testsuite_exec.py` (explicit `STDIO_BATCH='stdio'` singleton cgrun015, exact 707B source `dafce2b5` / golden A-noLF `559aead0`, native-first gate before installed leg, pinned-unrun 35; paired tooling only, NOT official runtests.py qualification; cgrun015 actual still UNRUN). Source checks only (diffcheck/pycompile/AST/JSON/fixture-pin); no GHC/JVM execution. Make and RTS/compiler prod sources unchanged. Assembled batch unchanged: strict pinned Java 25 existing builds + affected checks, fresh Hello + 3 new native-FIRST source cases (ascii, ff, exit 7), one leased 600/510-work/90-cleanup operation.

Runtime direct-helper actual (fact): Luna `.check1` first javac RED (wrong cwd), corrected javac STRICT PASS 0.957486874s/RSS128221184/no-output (`--release 25 -Xlint:all -Werror`); subsequent Java parent RED before assertions (`posix_spawn` failed: pinned JDK25 `javaHome/lib/jspawnhelper` 72000B SHA `a5871fb0` exists, profile lacked exact process-exec for it). Old 180s absolute cut expired; `.check1` cohort CLOSED/FREE terminal `9559eb2a`. No window reset/reopen/third blind run. Carried: javac PASS, assertions UNRUN; maintained helper check runs ONCE on the genuinely changed assembled RTS/compiler batch with owned test-tooling sandbox allowing exactly that pinned helper (not arbitrary exec/network), same hard caps. No `make check`/`make ready` at integration; current BUILD selects the one relevant assembled batch check above.

## Official-015 e2e intake + fast-driver resource repair + failed-cohort close (fact/scope; no execution by Muse)

Basis (fact): LIVE clean `6a237fa77` after 111 COMPLETE; no heavy jobs/descendants; sole LIVE integrator; retained Luna authored official015. No remap of historical tree.

Intake 1 (fact, source-only): branch `agent/grok/0029-official-stdio-20261020` commits `155e2f71751` + `21cbb63685` integrated author-preserving, ONLY `tests/e2e/test_ghc_testsuite_official_cgrun004.py` + NEW `tests/e2e/test_ghc_testsuite_official_stdio.py`; staged intake byte-identical to source-branch diff (`cmp` IDENTICAL). Tiny existing-004 helper parameter seam (`selected`/`expected_stdout` defaults `cgrun004`/9-LF) keeps 004 defaults/strict classification/retention; new maintained `GhcTestsuiteOfficialStdio.test_cgrun015_normal` uses original exact pinned runtests.py/all.T/golden A-noLF/normal 1 pass + g1 skip/no setup-skip acceptance. Original source 707B `dafce2b5`/golden `559aead0` unchanged. Correction adds shared `ADAPTER_PINS` comparisons + adapter/config/wrapper mutation controls; original hashes untouched. Checks: 15 focused pure controls PASS (existing 11 + new 4), AST/diffcheck PASS, no actual GHC/JVM/harness. No native-FIRST or whole-227 compatibility claim. Source evidence reused; broad suite NOT rerun.

Intake 2 (fact, source-only, integration-owned, no other writer): narrow maintained fast-Java build resource repair in `scripts/jvm_module_build_fast.py`. Root's two actual attempts stopped before Java source compilation, so fresh source qual still owed. Root's explicit `/usr/bin/env JDK_JAVAC_OPTIONS='-J-Xmx1g -J-XX:ActiveProcessorCount=4'` was WRONG: pinned javac rejects env-supplied `-J` (`error: invalid flag: -J-Xmx1g`, exit 2, verified on pinned temurin-bin-25.0.3); direct argv `-J-Xmx1g -J-XX:ActiveProcessorCount=4 -version` prints `javac 25.0.3` exit 0. Fix: bound javac JVM with documented DIRECT argv `-J-Xmx1g` + `-J-XX:ActiveProcessorCount=4` before `--release 25` (pinned tools/release/Xlint-all/Werror/atomic behavior unchanged); bound jar tool directly `-J-Xmx256m` + `-J-XX:ActiveProcessorCount=4` after inspecting the exact pinned jar tool (help documents no `-J`, but launcher forwards it: bogus `-J` reaches JVM startup, valid `-J --version` prints `jar 25.0.3`). No `JDK_JAVAC_OPTIONS`/`JAVA_TOOL_OPTIONS` wiring in the driver; ambient env clean; ordinary program stdout/stderr stays clean. Code tiny, existing driver, no wrapper pipeline/env framework. Resource correctness only, no optimization/speedup claim; readonly oracle expectations untouched. Argv-order probes mocked (nothing executed); no Java/GHC compilation by Muse. Root MUST remove the wrong explicit `JDK_JAVAC_OPTIONS` job data in the next operation; this source change alone does not neutralize that erroneous env.

Failed old cohort CLOSED (fact): Root21923 original 600/510/90 admitted 19:22:47.579582Z, build 0.181343875s failed pinned Git 2.55 runtime dylib read denied zlib-ng; no javac/source compiled. Original outer Root used launch.py around execute erroneously, sealer saw own parent; manual unchanged sealer after Root terminal proved CLEAN/FREE 19:23:58.230422Z SHA `939ac1320d03f10af386b9ccad3832ca8aa33abc49a2d44aa7886400b75bcce5`, only drift finalized Root observer log (original RED preserved). Root94065 one diagnosed manual SAME-window continuation `/private/tmp/jvm-ghc-stdio-assembled-20261020-81CcoT/continuation1`: exact read-only Nix/Git closure grants + direct Root exec, fresh admission start orig/work cut 19:31:17.579582Z/hard 19:32:47.579582Z no reset; Git/CWD passed then javac flag-parse RED 0.994249959s/RSS82395136/max3, no Java source compiled. Terminal `07892aea45f7e6c572e9ab0ad5df67c2628bd20fdb241950793917c56924fa13` CLEAN/FREE 19:26:53.050737Z / 6 IDs / 2 groups / 4156 bindings / no drift / scratch empty. Original 600 operation + its one infra retry now CLOSED: no 3rd attempt/reset/borrow. Both failures are Root setup, not demonstrated product defect. First actual classes/JAR/compiled stdio cases still UNRUN; last functional positive remains local-module HelloLocal native 651.

ONE next assembled operation adopted (UNRUN; no new goal/packet/framework; no cap increase/waiver): GENUINELY CHANGED fast-driver candidate + new maintained official-015 source, same 600 total / 510 work / 90 cleanup / CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB all physical / noout 120 / query 5 + cleanup 1 / one heavy / fresh dynamic admission / owned cleanup; max ONE infrastructure retry with diagnosis, stop/investigate after two failures. Old 600 closed, no unspent-credit reuse, old outcomes unchanged. Root first verifies direct JVM flags with exact pinned tools, builds current RTS/compiler/tests ONCE via existing Make with owned outside BUILDROOT, selected checks, NEW-prefix existing install-native-command reusing qualified 651 CLI/supervisor/frontend/205docs/native assets/licenses (no prepare-demo-stage/frontend/native-asset/CLI rebuild), then fresh Hello + 3 native-FIRST stdio cases, and official015 when appropriate remaining window or separately named first-case operation. Carry unchanged evidence; unfinished explicit. No integration ceremony/compat completion claim/Python retirement. Source/tool/profile bindings final tip. S1 extension still PENDING; unrelated cohorts closed.

## CompilerAbi actual: broad groups PASS, sole FFI putchar fixture failure + tiny repair (fact/scope; no execution by Muse)

Actual (fact): Root84213 initial probe/build PASS (original 600 admitted): exact pinned javac `-J` flags PASS 0.3437915s / jar 0.2065595s PASS; all 5 modules via existing Make rts/validator/compiler/rts-test/compiler-test STRICT PASS 62.611540666s / RSS453853184 / max3. Carried current artifact proof; no rebuild needed. Original CompilerAbi 11.169s failures were Root-unowned `java.io.tmpdir` default `/var/folders`. Root53119 one diagnosed SAME600 retry added ONLY `-Djava.io.tmpdir=<owned-scratch>/tmp` (profiles unchanged), carried the 1732-byte-identical built JVM files, skipped passed build/probes. Actual CompilerAbi 12.316139959s / RSS488554496 / max2: EVERY other group PASS, SOLE FAIL `FFIAdmissionCheck` stdio-putchar: `Json.Refused PutcharStdioOk.jstg.json` V1.1 trailing input offset 1882. Original 600 cohort + one allowed infra retry now CLOSED: no 3rd attempt, no reset, no borrow. Root53119T1 terminal `eddcb29174fd8e2811a630639a100c0c2f93afb563da8eff8673bca2df1a5adb` CLEAN/FREE 19:43:02.459345Z / 5889 bindings / no drift / scratch empty; postdrain `d53d4dc320a5ab3e4410d5760ae95c71768e41f70fe14c63a3a84b3742da2eff` / 13,048,027B <= 32MiB. Helper/bootstrap/install/4 Haskell cases still UNRUN.

Diagnosis (fact, exact byte inspect): `PutcharStdioOk.jstg.json` 1883B; first JSON object ends 1882; suffix ONE LF. Result fixture 1891B, first object ends 1890, suffix ONE LF. `ghcjvm.rts.Json.parseCanonical` lines 77-81 intentionally refuses ANY trailing input; standard `json.loads` hid this fixture bug. Existing new-fixture wiring/type/source compiled PASS. Do NOT relax JsonReader/admission/schema/independent oracle. Harmless fixture-format fix permitted BUILD.

Owned changes ONLY (this tip, source-only, UNRUN runtime): 1. `jvm/compiler/test/ghcjvm/compiler/fixtures/stdio-putchar/{PutcharStdioOk,PutcharStdioResult}.jstg.json` remove EXACT one trailing LF each (1883->1882 / 1891->1890), no parsed JSON value/key/order change; parent reproducer preserved in Git plus Root actual raw failure. 2. Existing `jvm/compiler/test/ghcjvm/compiler/FFIAdmissionCheck.java` gains thin `public static void main(String[]args)` calling existing `run()`, exit failure when `run()!=0`; no duplicated checks, no expected changes. Same existing `run()` still called by CompilerAbi unchanged. 3. Root Makefile documented `.PHONY compiler-ffi-check` leaf reusing the existing `compiler-test-build` route/pinned tools; runs the new main with `-Xmx1g`/`-XX:ActiveProcessorCount=4` and EXPLICIT owned `-Djava.io.tmpdir=$(BUILD_ROOT)/tmp` (creates only that owned output dir), bounded `timeout -k 10 300` wall consistent with existing style. No new driver/framework. 4. This Goal29 record.

ONE next operation adopted (UNRUN; GENUINELY CHANGED fixture/test-entry candidate; no new goal/packet/framework; no cap increase/waiver/broad repeat): reuse exact current 674d13e8 built production modules/classes; compile ONLY the updated FFIAdmissionCheck test class against current already-built RTS/compiler/test classes in owned output (no Prod RTS/compiler rebuild). Then focused FFI (`make compiler-ffi-check` selector or equivalent single-class route) + helper/bootstrap legs; NEW-prefix existing `install-native-command` reusing qualified 651 CLI/supervisor/frontend/205 docs/native assets/licenses; fresh Hello + 3 native-FIRST stdio cases; official 015 if appropriate window or its named first-case operation. Same 600 total / 510 work / 90 cleanup; same CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB all physical / noout 120 / query 5 + cleanup 1 / one heavy / fresh admission / owned cleanup; max ONE diagnosed infra retry. No old-credit reuse, no passed-test repeat, no compat-completion / Python-retirement claim. Ordinary leaf users can build necessary modules; Root existing-artifact reuse explicit. S1 extension still PENDING; other closed cohorts remain closed. Authoritative current first full Hello/stdio still owed; latest functional positive remains HelloLocal 651. No execution by Muse.

Focused FFI RED10 second fixture-format diagnosis + minimal repair (fact/scope; no execution by Muse): Root6672 strict single updated-FFI-class compile PASS 1.199362s/RSS171966464 reusing prod modules; focused FFI RED 10.165610s/RSS112115712/max1, sole FAIL stdio-putchar `Json.Refused PutcharStdioOk.jstg.json V6.2 arg_reps must be empty in codegen-input STG` (Reader.java441). Inspected Reader/Admission.stdioPutchar/Codegen.emitStdioPutchar/Linker contracts + adjacent passing iconv/posix-fd fixtures (con `arg_reps:[]`); entire stdio fixture otherwise codegen-input clean. Owned repair ONLY: `stdio-putchar/PutcharStdioOk.jstg.json` `"arg_reps":["int32"]`->`"arg_reps":[]` (1882->1875B) and `PutcharStdioResult.jstg.json` `"arg_reps":["int64"]`->`"arg_reps":[]` (1890->1883B); binder/result reps, op shape, keys/order, no-trailing-newline preserved; Ok positive narrow int8->int32 and Result int64 refusal meanings unchanged. No Reader/admission/schema/oracle/product change. Canonical JSON parse ok, diff-check clean. ONE next retry adopted SAME ORIGINAL600 only (fresh admission/host/lease, exact bindings, cleanup reserve 90, caps unchanged); no new 600/waiver/goal/packet. Root owns qualification; Muse ran no heavy/JVM/GHC/install/build/tests. Original RED raw/Git preserved.

Pre-retry missing-descriptor finding + complete fix delta (fact/scope; no execution by Muse): independent COMPLETE fixture-trace found BEFORE any retry that BOTH stdio-putchar fixtures use MkSolo# data-alt + ConE RHS with `constructors:[]`/`tycons:[]`, so Admission.con1096-1098 will refuse `constructor ... MkSolo# has no descriptor`; arg_reps-only fix was INSUFFICIENT. Repair here ONLY: both fixtures gain the exact passing unboxed-tuple descriptor from `posix-fd/FdGetErrnoOk` (`MkSolo#` rep_arity 1 / tag 1 / tycon `Solo#` / `unboxed tuple`, canonical key order), `tycons:[]` unchanged per reference; constructor ids/expression/result reps untouched (Ok int8->int32 positive stays positive; Result int64 stays refusal for foreign putchar); Reader/Admission/Codegen/Linker/oracle/assertions untouched; no trailing LF; static Reader/alt/body/bounds/link-shape consistency inspected, no complete-proof claim from json.loads. SAME ORIGINAL 600 ONLY one actual retry: 19:59:12.036183Z start, 20:07:42.036183Z workcut, 20:09:12.036183Z hardend/90cleanup; no reset/new600/capwaiver/oldcredit; root fresh admission still required; if clock exhausts leave UNRUN. Keep 1732 prod + new FFI-class passed outputs, no rebuild. Actual FFI first-attempt RED 10.1656s original raw preserved. No actual attempt by Muse.

117-reference incomplete correction, complete fixture-only delta (fact/scope; no execution by Muse): the 116/117 descriptor-only reference was INCOMPLETE: it copied `tycons:[]` from legacy `FdGetErrnoOk` and left the ConE RHS returning unboxed `MkSolo#` while `type_reps:[lifted]` plus unchanged Linker `result_reps=[lifted]` assertions expect lifted (per pinned GHC Stg/Syntax closure result type, Export closureTypeReps, JSTG-V2 closure RESULT type, Codegen manifest copy, Linker compare). Complete fix here ONLY, assertions/Reader/admission/oracle/product untouched: each stdio-putchar fixture keeps the `MkSolo#` multi-return case alt plus its descriptor and gains matching `Solo#` tycon entry, and the alt RHS now returns fixture-local boxed `MkBoxed` carrying `ds` (`field_reps[int32]` Ok / `[int64]` Result, rep_arity 1/tag 1, tycon `Boxed` + membership, unit main/proper module); `arg int8`, foreign `int32` Ok positive vs `int64` negative refusal for foreign putchar preserved; canonical sorted JSON, no trailing LF; static FULL fixture trace PASS before commit. SAME ORIGINAL 600 ONLY one actual retry window (start 19:59:12.036183Z/workcut 20:07:42.036183Z/hard 20:09:12.036183Z, 90 cleanup); no reset/new600/credit; if clock exhausts leave UNRUN. No heavy/JVM/GHC/tests by Muse.

## Focused FFI/helper/bootstrap PASS + install exec-boundary diagnosis + profile-corrected installation scope (fact/scope only; no execution by Muse)

Actual (fact): Root38738 TERMINAL1 on owned `/private/tmp/jvm-ghc-stdio-canonical-focused-20261020-6pmzafvp/continuation1`. COMPLETE fixture correction WORKS: focused FFI PASS 11.677389458s/RSS132546560/max1; maintained LibcStdioCheck ALL9 PASS 1.068807s/RSS120389632/max2; NativeBootstrapCheck 25/25 PASS 0.261668s/RSS61931520/max1. No stops, owned tmp. Carries all 5 modules strict build PASS from 84213 + all other broad ABI groups from 53119; no repeat needed. Install began normal existing Make/install-demo path and validator fast up-to-date, but stopped at install-native-cli shell `-x` test: staged CLI `not executable`. Four fresh Haskell cases UNRUN. Terminal `6588eba814c45aca9b9c2eedbe690ef848fe1ddb9d6c4bdaedc93bc0665a04e5` CLEAN/FREE 20:06:08.326950Z / no binding drift / empty / no remaining IDs/groups/orphans. Postdrain `df4e0463a029726a3d1e1439e50ee90d0f4dc4e3e16cd800da7133f79403d5be` / 9828792B. ORIGINAL 600 + ONE retry CLOSED, NO 3rd/reset/borrow.

Setup-cause diagnosis (fact, EXACT read-only probe): `/private/tmp/jvm-ghc-install-exec-access-diagnostic-20261020-qhs_wten/outcome.json` SHA `d5df2a341fad7e03fd34f8585f22ef774cba4e5e11b0c93c7f8beaf0f2ceb885`. Both qualified binaries mode 0755 and exact SHA native-CLI `82c62e0f` / supervisor `e403fba9`. Original install.sb shell `test -x` REFUSED for both; with ONLY exact literal process-exec for staged native-CLI + supervisor both EXECUTABLE. No native binary exec/compilation/install/retry in probe; 4 shell checks 0.05-0.084s each. Root's earlier `bad exec bit` commentary was WRONG and explicitly retracted; do NOT record a mode fault. Actual cause is sandbox missing stage-path permission; binary bytes/modes preserved and old RED stands. Original profile already allows installed-prefix normal/-native/.new binaries/supervisor/frontend; missing ONLY qualified-binaries/native-cli+supervisor exact literal paths used as installer inputs (test-x sandbox policy).

ONE profile-corrected INSTALLATION/unfinished-4-program qualification operation adopted (UNRUN; genuinely changed EXACT setup; NOT reopened old 600/build/check repeat): NEW owned buildroot / new absent prefix; copy/hashcheck current prod 1732 + new FFI class and 651 CLI/supervisor/frontend/205 docs/native assets/licenses; carry passed build/FFI/helper/bootstrap unchanged. Root existing install.sb gains ONLY two exact staged-binary literal exec rules; bound hash/mode and read-only access-probe prerequisite. Existing Make install-native-command, then maintained fresh Hello + 3 native-FIRST stdio; official 015 if appropriate or its named first case. Same 600 total / 510 work / 90 cleanup, CPU60 / tree 4GiB / proc 24 / cores 4 / 32MiB all physical / noout 120 / query 5 + cleanup 1, one heavy, fresh dynamic ownership/lease/host/cleanup; failfast, NO automatic retry. Not a cap increase/waiver/old credit; actual Root GO only after exact bindings/control-data review. Other S1 pending / old cohorts closed. No new full build/probe/broad check/repeated passed verification. No compatibility/retirement/Hello claims until actual. This is routine BUILD changed-setup qualification within Goal29. No product code/Make/test changes in this record. Luna isolated new FP sources pending review, not integrated while Root freezes.

## FP compare-case source wiring completion + install-boundary actuals/limit/next single signed-byte case (fact/scope only; no execution by Muse)

FP source wiring actual (fact, source-only; no GHC/JVM/build/acceptance by Muse): finished partial Muse120 wiring on this branch — `native-hs/plan-model/PlanRoute.hs` import + `classifyWorkerDoc` admission for `projectFpCompareCasePlan` (5/-2 uncommitted now staged), 35 existing PlanRoute searchpath closures gained `-inative-hs/plan-fp-compare-case`, +2 focused Make targets `native-fp-compare-case-check-build` / `native-fp-compare-case-route-check-build` with list + `.NOTPARALLEL` registry, sibling-style blocks (check references sibling compare lane; route shares full import closure). Toolscript `/tmp/fp_compare_case_makewire.py` one-line leftover failure was routine authorized build setup: scoped leftover check to ONLY exact old `fp-negate-route`/`fpnegate`/`FpNegate` tokens (existing `plan-fp-compare` lane legitimate; shared closure retains `plan-fp-negate`). No new IR/opcode/gate/carrier/ABI. `make -n` both new targets PASS, `git diff --check` clean, static full review fine.

Install-boundary 9x5pi6c2 actuals carried (fact): existing new-prefix install PASS 12.828625416s/RSS172949504/max5; fresh Hello outside checkout copied-ONLY-JAR exact Hello JVM LF/empty err/status0 PASS; ASCII putchar exact A/noLF/empty err/status0 + native FIRST PASS; exit7 exact A/noLF/empty err/status7 + native FIRST PASS; signed-minus-one independent native leg PASS exact ff/status0 with installed compile interrupted so that target qualification INCOMPLETE. Overall batch FAIL guard log-cap after 189.917258s/tree RSS1296449536/max6, stop log-cap exit-15, cleanup PROVEN/CAS FREE, terminal `be25722cba5f896cb406acb6744ea6053a7156faa2f27d0cbff00a0c78c06962` 20:13:49.185894Z, no drift/owned tmp empty/no remaining IDs/groups/orphans/all closed queries. Root independently rehashed ALL 6569 completed input bindings no drift + exact 3 JAR/raw bytes. Hello JAR `1db5bd80f6b52b268ec3b390a1840c18646c3ab8fd1ebabd3d99186dd8f92ade`, ASCII JAR `9c90a01702e6bca3ded152da53ca37463c66432b72ebf4ec29f397744dbf9618`, exit7 JAR `09788e8566bb63da2b8539d53ddb507ad9f71f87d44bf8b89ee606cd2d848d83`, all under retained `/private/tmp/jvm-ghc-stdio-install-boundary-20261020-9x5pi6c2/retained-scratch/tmp/demo-e2e-*`. Physical 36190116 > 33554432 (postdrain `9154fb218762812e4d0b8b003b51d288096185a9813b2fb837d383f2559f9e4b`), so overall resource qualification RED; preserve original, no auto retry/new clock under old scope. 1005 RSS samples alone 28648978B largest 62100B from two owned process commands ~30587/30434 chars repeat: measured capture volume, NOT memory/stdout failure; do NOT expand supervisor/framework/loosen logs/caps. Resource failure NOT compat PASS; prior 3 functional outcomes valid with limitation, never claim all-batch accepted.

Limit/next UNRUN adopted (ONE distinct signed-byte-only qualification, not batch replay): maintained `LibcStdioPipeline.test_putchar_signed_cchar_minus_one` ONLY, using EXACT already-installed newprefix/receipt/source/tool/native asset bindings from 9x5pi6c2 with current RTS; no reinstall/rebuild/passed broad/helper/bootstrap/Hello/ascii/exit7 repeat; one fresh native oracle in the single maintained test OK (same fixed fixture+pin), not a new resume framework. ONE 300 total/210 work/90 cleanup (narrower than 600), same CPU60/tree4GiB/proc24/cores4/all-physical32MiB/noout120/query5+cleanup1; one heavy fresh host/ownership/lease/cleanup/exact bindings Root GO. NO automatic retry; old 600 log exhausted CLOSED; no reset/borrow/raise; max 2 full 205-doc programs per future operation is measured planning only, not new global framework. Current GHC9.14/JDK25 native profile; cached native651 prefix excludes NEW FP route until new CLI build — never misclaim FP qualification. New FP scope is source-only until actually compiled.

## Signed-byte single-case actual + FP equality source intake + ONE new FP check qualification (fact/scope; no execution by Muse)

Signed-byte actual (fact): Root80655 TERMINAL0 on owned `/private/tmp/jvm-ghc-stdio-signed-only-20261020-7fhju4q2` (source `cd254`/GoalSHA `c5141f101bf6a992900e96e229081f394e4827a0779d94f468dae20746f58824`), exact already-installed 9x5 prefix reused 659 files, no reinstall/build/check/passed-3-program repeat. Maintained single signed CChar-minus-one case fresh native FIRST + copied standalone JAR exact ff/empty err/status0 PASS 44.966189750s/RSS1332674560/max6/no STOP. JAR `cdf31b74283cd6317685b401474f2cefb4b399590a70f5155cf281a291677e68`; source `7360577e`/nativeGHC `4239868a`/native-binary `35e15d7d` (before=after). Terminal `59476b43b23419971bca1929a93990f8ecc50e80a236f85590359a38e974ef8d` CLEAN/FREE 20:25:30.404515Z/no drift/empty/no remaining IDs/groups/orphans/all closed queries/within Hard. Root independently rehashed ALL 4595 completed input bindings + raw stdout/JAR. Physical 9388985<33554432/postdrain `389aba676bf8a0949cc6899c05ee7cdfc00dca080427e147322ec06be5f7bf83`. Original 4-batch 98682 resource RED remains unchanged, but now 4 functional program outcomes demonstrated in separate operations. No full compat/current complete compiler/Python retirement claim.

FP equality intake (fact, source-only; no GHC/JVM/build/acceptance by Muse): retained Luna equality extension + fixed name-coupling commits cherry-picked author-preserving onto this line (`d1c8800a18` THEN `696a810abf`), ONLY the exact 6 scoped paths — `native-hs/plan-fp-compare-case/{FpCompareCase.hs,FpCompareCaseCheck.hs,FpCompareCaseRouteCheck.hs}`, `native-hs/plan-fp-compare-case/fixtures/{double-equality,float-equality}/Main.hs`, `tests/e2e/test_native_fp_compare_case_pipeline.py` — no other product edits. Equality `fcmpg`/`dcmpg`+`ifeq` handles NaN-false/±0-equal/equal-+Inf. Corrected helper selects the full Wanted Worker then derives lane formal reps/op whitelist, accepting arbitrary renamed ordinal full identities (production no longer coupled to names). Stable projector API/v1.6 gates/slots/ABI; no new shared wiring beyond `cd254`. Existing lt fixtures/pins unchanged; author 4 pure checks PASS; NO Haskell/GHC/native/JVM qualification yet. Luna retained for actual compile fixes; helper not rewritten.

cd254 wiring review carried (fact): normalized Make removes exact new-include tokens/2 targets/2 registry names leaves ONLY one blank line, all other bytes identical; diff PlanRoute 5/-2 reviewed, new check-target closure/route closure valid static; 38 text occurrences of include = 35 existing + 2 new commands + 1 comment, not unexpected writes. `make -n` is not semantic compile. Never claim the native CLI includes new FP until a new native CLI build is qualified later. Goals 29/30 native-Haskell direction unchanged; Java API writer stays intermediate/reference.

ONE new FP source/check qualification adopted (UNRUN; genuinely changed NEW FP source/check candidate; no new goal/packet/framework; no cap increase/waiver/broad repeat): `make native-fp-compare-case-check-build` THEN `make native-fp-compare-case-route-check-build`, `make -j1`, explicit pinned DECLARED host bootstrap `fddf91` GHC9.8.4 via `PINNED_GHC` override (distinct frontend/native-oracle GHC9.14/base4.22 unchanged). Host profile manifest binds exact tool/package/runtime closure; no transport/fetch/closed native-save420/prune/S1/whole-CLI attempt here. Compiler jobs each <=180s clipped shared workcut; check binaries each <=30 wall/+RTS `-M384m -N1`; no frontend/capture/JAR/native-oracle in this operation. Source helper/check behavior only, not fresh Haskell acceptance. Carry accepted existing model/ABI/source reviews exact unchanged; NO prod Java rebuild/prior broad/stdio/Hello reruns. If same exact accepted current FP helpers found, carry, not repeat. Same 600 total/510 work/90 cleanup; same CPU60/treeRSS4GiB/24proc/4cores/all-physical32MiB/noout120/query5+cleanup1/one heavy fresh host/ownership/lease/cleanup/exact source+tool bindings; no auto retry. Root prepares/executes actual after committed scope; Muse runs no heavy now.

## FP compare-case first actual RED + corrected-source SAME-scope continuation (fact/scope only; no execution by Muse)

Actual RED (fact): Root60358 first actual FP operation, terminal 1, on original `/private/tmp/jvm-ghc-native-fp-compare-case-checks-20261020-79enqjxc` (source `993ce3f08`). Projector/dependency modules compiled; Main parse RED `FpCompareCaseCheck.hs:185:3 unexpected ]`. Guard 19.135290124s / RSS 240287744 / max 6 / no STOP. Runtime checks / route build UNRUN. Terminal `b04f88dae9be8cca6e3624a9c6be279337c317bde563abc7bd630fe8d8691dcf` CLEAN/FREE 20:52:31.381549Z; physical 1585417 SHA `3e4d7de47e4135ff6d62e700abb3e28412550f876b0d215b957f47ba6a56c233`. Root rehashed all 2482 completed input bindings, no drift. Original 600 start 20:52:10.444830Z, consumed 20.936719 total incl cleanup; remaining 579.063281 incl 90 cleanup (489.063281 work). This is NOT a new/reset/borrowed 600 or auto retry. Original RED preserved.

Diagnosed fix + source intakes (fact, source-only, this tip; NO GHC rerun yet): retained Luna `2dadb71d1520b42ed75cc3d7281ca7deadcb5cfe` cherry-picked author-preserving, ONLY `native-hs/plan-fp-compare-case/FpCompareCaseCheck.hs` — mixed-formal-reps refusal tuple missing closing paren, `items -> items}))` becomes `items -> items})))`; all assertions and the same negative preserved; file SHA256 `8671c5de0d22132587f4188e736f6d02dafb3727752897c95676ddd984937260`; author diffcheck PASS. Fixture `f3abfed9dc95aaee82005e3789c57534b2e7bd4d` cherry-picked author-preserving, ONLY `native-hs/plan-int-nontail-call/fixtures/single-word/Main.hs` (SHA `c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed`; prints 42 via NOINLINE rawCaller saving x across non-tail rawCallee y call) — source-preparation only; pinned producer shape/capture/native ownership UNRUN, no new native non-tail support claim.

Corrected continuation adopted (UNRUN; SAME 4-phase scope only; no new goal/packet/framework; no cap change): two `make -j1` builds each <=180, each checker <=30 wall / `+RTS -M384m -N1`; explicit pinned declared host `fdd` GHC9.8.4 / matching frontend+oracle 9.14 unchanged; same CPU60 / tree 4GiB / 24 procs / 4 cores / all-physical 32MiB / noout 120 / query 5 + cleanup 1 / fresh host / marginal swaps / ownership / FREE lease / cleanup. Carry original 1.585MB captures plus exact unchanged dependency .o/.hi as owned cache if safely rebound; preserve original immutable root; no full Java rebuild / CLI / producer / JAR / S1 / prune / current old budgets. Root prepares and executes only after corrected intake. Retain author through observed fixes; after a second same-blocker failure investigate rather than blind rerun. Criteria, oracles, caps, old failures unchanged.

## No-Python normal-path regression intake (fact/source-only; actual sandbox/GHC/installed-compiler/JVM acceptance UNRUN; no execution by Muse)

Source-only intake (fact): retained Luna WT `/private/tmp/jvm-ghc-native-clz64-e2e-20261020`, author branch `agent/grok/0029-word-clz64-e2e-20261020`, three commits cherry-picked author-preserving onto this line in exact order `448c77692` THEN `ec4754c19` THEN `12cc986f3`, ONLY `tests/e2e/test_native_no_python_pipeline.py` (331 new + 22/-6 strengthen + 4 bind = 351 lines; final SHA256 `c1db1920a10efacb221ae007bc9a5e283c1ba7ab65c8d9b2e5995c75e19c474b`). New LIVE commits `deb6432c8` / `2166f3d9c` / `070fcd34b`, author `Moritz Angermann <moritz@zw3rk.com>`, no attribution; base exact `16f7874b7` CLEAN verified before intake, post-integration W/index clean, isolated WT untouched at `16f7874b7`. Scope: base and restricted probes use the same bound interpreter/code/cwd/env/limits; base requires rc0 plus exact `must-run` LF plus empty stderr before the negative leg; new test plus generated `Main.hs` initial/final bindings preserved alongside the basics helper. Reviewed author evidence carried unchanged (source-side `py_compile` / 3 `NoPythonPureControls` / diffcheck PASS); NOT rerun here, no broad rerun. Actual sandbox/GHC/installed-compiler/JVM acceptance UNRUN by Muse; no heavy by Muse. Never claim Python retired or Goal29 done; criteria, old outcomes, and budgets unchanged.

## FP route second-actual RED + corrected-source SAME-scope continuation (fact/scope only; no execution by Muse)

Actual RED (fact): Root20675 terminal 1 on `/private/tmp/jvm-ghc-native-fp-compare-case-continuation-20261020-avb_ozc7` (source `e2d1af2f8`). Projector build PASS 9.673961250s / RSS 414990336 / max 8; pure 13 groups PASS 0.194332958s / RSS 4505600 / max 1. Route dependencies 115 .o + 115 .hi (NOT 116; emitted labels 116of117 include Main) compiled clean; Main typecheck RED fixture arity 48.903821125s / RSS 263585792 / max 6, no resource STOP. Terminal `b080d912ef3acae490975acb88c884d5bd9d008de870323e21f725bde7b8b4d2` CLEAN/FREE 20:58:54.028348Z; all 2550 completed inputs independently rehashed, no drift. Physical 7799799 includes original captures, SHA `109603d3d78bb6f767c4d285f849c693bff1991317805e901caf0daa50673a04`. This operation charged 60.543437; cumulative 81.480156 of original 600; remaining 518.519844 including 90 cleanup (428.519844 work). Preserve both originals and failed statuses; no reset, no new budget, no auto retry.

Diagnosed fix + Make intake (fact, source-only, this tip; NO GHC rerun yet): retained author `663cd22f1f999208e9699d797b98d16c902315f4` cherry-picked author-preserving (this line), ONLY `native-hs/plan-fp-compare-case/FpCompareCaseRouteCheck.hs` — missing third `String` in fixture signature fixed; all definitions/calls already 3 args; file SHA256 `e0f1791f4af44a53ba48ab3383733e5c68e59ef5a382a27ed438cd162ab863a7`. Full 1-line delta reviewed plus fresh independent entire 132-line module/types/calls/6-checks review CLEAN; no weakening, no assertion change. Author diffcheck PASS. Actual fixed compile UNRUN. `Makefile` target `native-fp-compare-case-route-check-build` gains one optional READONLY reuse branch `FP_COMPARE_CASE_REUSE_OBJDIR` on the existing two-step pattern: fixed Main compiles once with `ghc -c` against the exact passed route `.hi` (`-i` reset + reuse dir, owned output/dump dirs, same 6 packages/flags) then links explicit `Main.o` + closed fixed sorted 115 `.o` (each readability-gated, argv quoted; `-with-rtsopts=-M384m`; each phase `timeout -k 60 30`; no `--make`/rebuild of the readonly core, no writes to the original root, no copy-time/flags guess). Normal ELSE branch keeps original fresh `--make` behavior byte for byte; one target/phony/interface, no new target/framework. Explicit unchanged-evidence reuse only, NOT a benchmark claim: attempted cache copies recompiled 10 modules reporting Flags-changed, so no reuse speedup established. No heavy by Muse.

Corrected continuation adopted (UNRUN; SAME scope only; no new goal/packet/framework; no cap change): carry exact passed 13 projector+binary/source; ONLY route Main-c/link <=30 combined bounded job, then 6 route checks <=30 wall / `+RTS -M384m -N1`; same 518.519844 remaining incl 90 cleanup; same CPU60 / tree 4GiB / 24 procs / 4 cores / all-physical 32MiB / noout 120 / query 5 + cleanup 1 / one heavy / fresh host / ownership / FREE lease / cleanup. Bind readonly 115 .o / 115 .hi + relevant exact source/tool/package/current Make/Goal delta + both old captures; fixed Main is the only source change. After 2 check-compilation failures the whole 132-line route boundary/types/fixtures received an independent fresh read-only CLEAN before this next attempt; no blind retry. Do not repeat passed projector/runtime or broad Java/Hello/buildCLI/producer/S1/prune. Actual fixed route/JVM FP still UNRUN. Retain author.

## NEXT (distinct, routine Goal29, no approval): single-word non-tail frontend capture (scope only; UNRUN)

ONE fresh normal qualified pinned-9.14 frontend capture of the new single-word non-tail fixture (already in repo, `Main.hs` SHA `c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed`) to bind actual caller case/App/captures before new frame-IR consumers. 240 total / 150 work / 90 cleanup; frontend <=30; common caps / fresh admission / owned outputs; no new CLI / save-main / prune / S1 / oracle / JAR. Exact frontend `830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e`, baked profile 9.14 / current pinned source `2c2ebfa8`; ordinary `--jstg-out -O0 -no-link -outputdir -i` owned dirs, existing qualified route only. Scope is capture-only / producer AST, not native ownership acceptance. Root may run after FP completes; never holds the required FP fast-forward. No protected W/index/sequencer/reset/rebase/force or push.

## FP compare extension intake + old-scope actuals carried (fact/source-only; no execution by Muse)

FP extension intake (fact, source-only): retained branch `agent/grok/0029-word-clz64-e2e-20261020` four commits cherry-picked author-preserving in order `bd92851ac4e47b38fe7bd406e997b13dc30d660f` THEN `ccde952346a8ccfe9e2f29001b2018aa3a61c7e7` THEN `51235a31847f44775de78663ea3cb2e714ca6f13` THEN `5ddbc4fd7f75aa6f2229d42dcd6e91ea655d7d1d`, ONLY the exact 12 scoped files — `native-hs/plan-fp-compare-case/{FpCompareCase.hs,FpCompareCaseCheck.hs,FpCompareCaseRouteCheck.hs}`, 8 new fixtures `float-{le,gt,ge,ne}/Main.hs` + `double-{le,gt,ge,ne}/Main.hs`, `tests/e2e/test_native_fp_compare_case_pipeline.py` — no other product edits. Adds `<=,>,>=,/=` for Float/Double through frozen v1.6; original `<,==` shapes/pins preserved, same public projector `projectFpCompareCasePlan`. Final SHAs: helper `bbdf30542ca611674033a80bf0684aae95b870297b4460cdec049bce5485e592`, check `b8639488d9df151eedbbde809465baf6719f36f2f2c542babbe03592eb1ac1f8`, RouteCheck `c7e54521e26a4259126e0cec95671adc22133b410502d3249b29f3122f17bf1c`, E2E `033a0b9dd77583eda37e58c852335268d92d5fef46e1799ab8bee87c518a0ef4`. Fresh complete semantic/fixture/type/pin review plus both corrections CLEAN, no outstanding finding; author 4 Python controls PASS (`py_compile` + `unittest`: 16 tests, 12 leased SKIP, 4 pure PASS, 0.010s); new Haskell/native/JVM UNRUN. Branch consumption fixed by recomputing cmp from saved FP locals before second branch: `<=`/`>` 41 Float / 37 Double ops, others 33/31, max 64, no new slots/gate. Route-outside test now truly `unsupportedFloatCompare#` since `leFloat#` intentionally supported. Check-only shadowing `pred`/`lane` params renamed, no warning suppressions. No new runtime primop-name or compat claims. All 12 files byte-identical to retained source (`cmp` IDENTICAL), `git diff --check` clean. Integrated FF-only into LIVE (base `1ed70fc77` CLEAN verified both WTs). Root old-13+6 evidence applies only to the unchanged old candidate, not the new extension.

Old-scope actuals carried (fact, Root evidence, unchanged): Root5272 old `<,==` corrected-route Main compile/link PASS 1.893347208s / RSS 385449984 / max 8, runtime 6 groups PASS 0.231498708s / RSS 4685824 / max 1, using sealed 115 o/hi; source `1ed70fc77`. Terminal `289d8f7f31f55db32e5ba5681131f781c08ef2c7cc54685db1d0dac3d1a768eb` CLEAN/FREE 21:06:41.263087Z, physical 10270877 incl old captures SHA `f496d338db2a9247aafa0abdcc2048d8d00481419c65313a63b731ab08920f7e`, all 2798 bindings rehashed / no drift. Earlier 13 projector groups carried from `avb_ozc7`. Original 600 cumulative 85.131662 incl cleanup; old scope completed/CLOSED, unused 514.868338 does NOT fund new work. Route binary `0cad390ba67512c539814a38e4c875317d270cae01aa6a11e0ebebfc14d895a5`. No fresh FP Haskell/native/JVM claim.

Non-tail capture actuals carried (fact, Root evidence, unchanged): Root43117 on `/private/tmp/jvm-ghc-int-nontail-capture-20261020-igbqpkga`, source `1ed70fc77`; fixture `c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed`; qualified frontend `830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e` / GHC 9.14 / pinned `2c2ebfa8`; ordinary `--jstg-out -O0 -no-link -outputdir -i` owned source, no new pipeline. Main DOC `/build/jstg/Main.jstg.json` SHA `05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea` (independently re-verified by Muse: same SHA, 8713B). Frontend PASS 0.505100043s / RSS 160235520 / max 3; terminal `ba77457a722471df5e880f072f166611f4038615e1e7f3d9be2ee5f6b65af371` CLEAN/FREE 21:11:45.077473Z, physical 44151 SHA `5b62d85cf73f23e7786490f08fec8e2e412d1f81cc237d7cc111adfb67add1c1`; 45 bindings Root-rehashed / no drift.

Muse DOC read (fact, capture/AST interpretation only): jstg 2.2-draft / main / Main / O0 / profile 9.14 / jvm64. `rawCaller` global full identity unit main / Main / name rawCaller / ns v, exported / reentrant / free[], formals x/y Int# (both ord 0); body PrimAltInt case(App exact same-module global `rawCallee`[y]), result binder r Int#, ONE DEFAULT / no alt binders, rhs `+#` [x,r]. Callee unary Int#->Int#, reentrant / free[], body `+#` y 1#. Ord 0 for x/y/r names differ: full identities, no ordinal/name guessing. Native JVM / program-42 UNRUN. Current producer route remains qualified; no source frontend/entry guessing.

## STABLE INTERFACE FREEZE (Goal29, routine BUILD): single-word non-tail frame seam v1.11 (source-only; no execution by Muse)

Version check (fact): current max gate both sides is `native-plan-v1.10` (Haskell `PlanModel.planGateV110`, Java `Plan.GATE_V110`); v1.11 is UNUSED on both sides. The seam below is the v1.11 candidate; older gates/Pair/ABI/acceptance meanings unchanged.

Read-only seam review (fact, exact bodies read): `Codegen.call` (Java `Codegen.java:2773`) — reserve BEFORE any push/bank/next change, failure returns `reserveFailed()` with no frame/transfer mutation, then pushW/pushInfo/setNext/CONTINUE; `returnBlock` (`:3960`); `Fiber.reserve` (`Fiber.java:328`) word/ref spill+limit contract; `reserveFailed` (`:739`) RAISE-if-raised else FAULT; `Dispatcher` (`Dispatcher.java:76`) ENTER/CONTINUE/RETURN/YIELD ownership. Smallest confirmed contract:

- ONE worker payload owns TWO Haskell-planned bodies (entry + symbolic RETURN_POINT), NOT return-only PlanPair.
- Entry FUNCTION arity 2, wordArgs 2 / refArgs 0. `reserve(1,1)` BEFORE any push/bank-overwrite/next change; failure immediately returns `reserveFailed()` with no frame/transfer mutation.
- Success: pushW(saved x), pushInfo(resolved symbolic resume), set w0 = actual y, next = exact callee Info, return CONTINUE 0.
- Resume RETURN_POINT: incoming wordArgs 1 / refArgs 0; capture wordSlots 1 / refSlots 0; extra Info reservation is +1 ref independent of refSlots 0. PopInfo, pop saved x, read result w0, add x+r, write w0, RETURN 2.
- Haskell owns both bodies, capture layout, physical locals, branch initialization, descriptor metadata. Java only mechanically binds the fresh resume block label, builds the supplied descriptor, replays checked ops; do NOT call Java `Codegen.returnBlock` to lower resume or guess bN from reference.
- Exact final callee identity/entry-map checks reuse v1.5 adjusted caller-binary/callee-unary; final Info FUNCTION / arity 1 / word 1 / ref 0. Bounded fixed typed ops; count expanded instructions/per-block bounds; no generic invoke/arbitrary frames. RTS ABI unchanged.

Frozen contract (this record is the freeze; Haskell/JSON shape follows verbatim):
- JSON: one `nonTailCall` payload with `entry` body + `resume` body sharing one symbolic resume label; Haskell-planned `reserve`/`pushW`/`pushInfo`/`popInfo`/`popW`/word-load/store/add ops only; Java decode/verify/replay adapter binds the label + descriptor, no semantic decisions.
- Haskell public constructor (parent-owned, NEW disjoint path under `native-hs/plan-int-nontail-frame/`, Luna's `plan-int-nontail-call/IntNonTailCallShape*.hs` untouched): `projectIntNonTailCallFrame :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String NonTailCallPlan` at gate `native-plan-v1.11`; frozen `Jstg.Ast`/`PlanAdmission` only, no new IR assumptions.
- Test contract: E2E later must fresh-compile through the actual installed pipeline + native GHC oracle, real runMainIO/stack/Loader/entry/shutdown, assert native entry+resume ownership proof, varied x/y/overflow; reserve-failure + segment-spill discriminating tests. Main42 alone insufficient. Independent oracles/old fixtures/exact passed bindings kept.

Ownership/dispatch (fact): Luna (Root-dispatched, ACTIVE isolated) owns ONLY NEW `native-hs/plan-int-nontail-call/IntNonTailCallShape.hs` + `IntNonTailCallShapeCheck.hs` + own small fixture/provenance; Muse does NOT duplicate/overwrite that WT. Muse owns all shared model/codec/route/Auto/SourceToJar/replay/Codegen/build/manifests/inventory integration; parent owns Haskell model + Codegen hooks/wiring. Consumer writers (at most 3 additional: one Java decode/verify/replay adapter writer, one focused Java boundary-test writer, one compiled-Haskell E2E/source-vector writer; isolated WTs/allowlists, no overlap with Luna/each other; shared-file changes serialized under integration control) NOT dispatched this turn: host load ~4.4/10 with ~73MB free pages (memory pressure) + Luna active + no ready disjoint consumer slice until the parent Haskell frame API commits stable — concrete limitation named instead of invented work. No heavy while Root qualifies; one heavy globally via existing leases. Active writers now: Root coordinator + Muse integrator + Luna (Shape) = 3/6; no queued/idle/research counted as implementation. Next runnable: parent commits stable Haskell frame API in isolated WT, publishes exact type/ops/JSON/path in status, then Root extends Luna into the family projector/check (author retained).

## v1.11 frame API implementation + freeze publication (fact/source-only; no execution by Muse)

Implemented source-only on lane branch `agent/muse/0029-fp-compare-route-20261020` (base `0cf937f8e` CLEAN, W clean throughout; LIVE untouched this turn):

- Matcher intake author-preserving `b1a2c602c` THEN `dba11629b` from retained `agent/grok/0029-word-clz64-e2e-20261020` (`ef5985bd` THEN `83b33199`): ONLY the exact 4 paths under `native-hs/plan-int-nontail-call/`. Byte-identical verified (git blobs equal; content SHA256 helper `596db674...`, checker `21d95275...`, provenance `6b00964d...`, jstg `05eb6b06...` 8713B, Main.hs `c331f0d5...`). Luna's lane untouched; matcher files never edited here.
- Shared model `2b74f7a77` (ONLY `native-hs/plan-model/PlanModel.hs` + `PlanLower.hs`): gate `native-plan-v1.11` (`planGateV111`), emitter `emitAdmissionV111`, 8 frame ops with exact-key JSON, v1.11-only decode/vocabulary, frozen entry/resume templates, walker effects, frame-callee binding rules. Older gates/constants/equations/protected messages byte-identical.
- Projector + check `397dc9cb7` (NEW disjoint `native-hs/plan-int-nontail-frame/`): `projectIntNonTailCallFrame :: WantedWorker -> MethodSpec -> String -> String -> (AstIdent -> Either String TargetBinding) -> AstDoc -> Either String NonTailCallPlan`; pair type `NonTailCallPlan` (shared worker/method/hashes/admission, `fCallee`, `fEntry`, `fResume`); wrapper kind `non-tail-call-frame-v1` with exact keys entry/kind/resume; check pins both bodies op-for-op plus 14 refusals (21 assertions) against the retained capture with real doc/source hash bindings (`05eb6b06...` / `c331f0d5...`) and a law-abiding check-scoped callee stub.
- Wiring + freeze guard `2c742c2f2`: Make `native-int-nontail-call-shape-check-build` + `native-int-nontail-frame-check-build` (sibling argv/closure/registry, `make -n` both PASS) and `tests/e2e/test_native_int_nontail_frame_contract.py` (10 tests PASS 0.004s, offline).

Frozen op JSON (exact): `reserve` (op/refs/words), `reserve_failed`, `push_w`, `push_info`, `pop_info`, `pop_w`, `get_callee_info` (op/target), `resume_info` (label/op). Frozen labels `entry` / `return_point` / `reserve_failed` / `entry_ok`. Entry slots [2/2/long, 4/2/long], reserve (1,1) before any mutation, failure returns reserveFailed immediately, success pushW(x)/pushInfo(resume)/bank-w0=y/next=callee/CONTINUE 0. Resume slots [2/2/long, 6/2/long], incoming W1/R0, popInfo/popW(x)/read-w0/add/write-w0/RETURN 2. Method banks X0/Y1, owner `hs/<unit>/<module slash>`, canonical `b<label>`; callee own-module FUNCTION arity1/W1/R0, non-self method and worker, `owner.class` entry. RTS ABI unchanged.

Haskell/Java consistency verified concretely: descriptor `(Lghcjvm/rts/Fiber;)I`, profile `mplan-blockInt-v1`, limits 64/16/16 agree in `PlanModel.hs` and `Plan.java`; all 8 v1.11 op names plus the v1.11 gate are ABSENT from `Plan.java`, so v1.11 plans fail closed in Java until the replay adapter lands (mechanical next slice: bind fresh resume label, replay checked ops, never `returnBlock` for resume).

Deliberately NOT wired: no `classifyWorkerDoc` entry (avoids AmbiguousLanes across the 30 typed lanes; route integration follows with the Java adapter). No subagents this turn: ~84MB free pages plus the active Root qualification heavy window and Luna active left no useful disjoint ready slice for writers; parent-owned shared edits were serialized directly. No Java/Haskell/GHC/JVM/Make-heavy execution by Muse; Haskell compile/run UNRUN. Next runnable: Root extends retained Luna from matcher to projector/check (author retained), then the Java decode/verify/replay adapter plus compiled Haskell E2E.

## v1.11 Java helper API freeze (routine BUILD, parent-declared before consumers)

Parent-owned shared files (writers MUST NOT edit): `jvm/compiler/src/ghcjvm/compiler/plan/Plan.java`, `PlanDecode.java`, `PlanVerify.java`, `PlanReplay.java`, `PlanBridge.java`, `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `Makefile`, inventory/manifests, `native-hs/plan-int-nontail-call/*`, `native-hs/plan-int-nontail-frame/*`.

NEW disjoint writer paths (exact, no overlap with Luna or each other):

- Adapter writer ONLY: `jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java` (NEW). Public final class with: `String GATE_V111 = "native-plan-v1.11"`, `String KIND = "non-tail-call-frame-v1"`, `record FramePair(Plan.PlanData entry, Plan.PlanData resume)`; `static FramePair decode(JVal-ish map via PlanDecode-decoded PlanData list)` — exact keys entry/kind/resume, kind equality, both halves already `PlanDecode`-decoded; `static void verify(FramePair)` — gate equality v1.11 on both, shared worker/method/hashes/admission, exactly one `get_callee_info` in entry equal to supplied `TargetBinding`, zero in resume, exactly one `resume_info` equal to resume lead label, reserve (1,1) first-mutation rule, frozen slot decls [2/2/long, 4/2/long] entry and [2/2/long, 6/2/long] resume; `static void replay(CodeBuilder cbEntry, CodeBuilder cbResume, FramePair pair, Plan.ResolvedTarget callee, String resumeLabel)` — binds fresh symbolic resume label, builds supplied Info descriptor `(Lghcjvm/rts/Fiber;)I`, replays checked ops via existing `Fiber.reserve/reserveFailed/pushW/pushInfo/popInfo/popW/putNext` calls only; MUST NOT call `Codegen.returnBlock` for resume, MUST NOT guess binder/method names, MUST throw `PlanRefused` with preserved messages on any mismatch; old gates fail closed (any non-v1.11 gate refuses here, and old `PlanVerify` still refuses v1.11 ops).
- Boundary/test writer ONLY: `jvm/compiler/test/ghcjvm/compiler/plan/PlanFrame111BoundaryCheck.java` (NEW, `main`-runnable offline, no network). Covers: malformed wrapper (missing/extra key, wrong kind, duplicate key), non-v1.11 gate refusal, reserve-not-(1,1) refusal, missing/duplicate callee binding refusal, resume-label mismatch refusal, descriptor-mismatch refusal, reserve-failure path replays `reserveFailed` with no frame mutation. MUST NOT duplicate Luna lane `tests/e2e/test_native_int_nontail_call_pipeline.py` or `native-hs/plan-int-nontail-call/fixtures/*`; MUST NOT edit shared files.

Native-ownership receipt schema v1 (exact, for Luna E2E assertion; producer: Java adapter `PlanFrame111.receipt(FramePair)` returning canonical JSON text with sorted keys):

`{"callee":{"classEntry":"<owner.class>","method":"b<N>","owner":"hs/<unit>/<modpath>"},"docHash":"<hex>","gate":"native-plan-v1.11","kind":"non-tail-call-ownership-v1","method":{"name":"b<M>","owner":"hs/<unit>/<modpath>"},"reserve":{"refs":1,"words":1},"resume":{"label":"return_point","result":2},"srcHash":"<hex>","worker":{"module":"<Mod>","name":"<Name>","ns":"v","unit":"<Unit>"}}`

Keys sorted; integers bare; strings quoted; no extra keys; refusal (not receipt) on any verify failure. Luna asserts this receipt from the production adapter path only (not file presence/templates); until receipt-ready Luna prepares varied signs/overflow/native oracle independently. Source-only declaration; Java/Haskell/GHC/JVM UNRUN; no criteria change.

Correction (fact, retains adapter author `ff77e86a2`): as built, `PlanFrame111.FramePair` carries adapter-owned `Body` records (not `Plan.PlanData`) because frozen `PlanDecode`/`PlanVerify` cannot represent v1.11 ops and stay byte-identical/fail-closed; `replay` takes the caller-allocated resume infos-table index explicitly rather than deriving it. Declaration above is read with that substitution; no shared-file change, no semantic-lowering change.

## v1.11 amendment-1: Haskell-owned Info descriptors (independent review H3, parent-frozen before consumers)

Wrapper JSON gains exactly two keys (sorted order `entry`, `entry_info`, `kind`, `resume`, `resume_info`); the 3-key wrapper refuses. Each descriptor object has exactly the sorted keys `arity`, `kind`, `refs`, `saved_refs`, `saved_words`, `words` with bare-integer counts. Frozen values: entry `{"arity":2,"kind":"FUNCTION","refs":0,"saved_refs":0,"saved_words":0,"words":2}` (FUNCTION arity 2, incoming W2/R0); resume `{"arity":1,"kind":"RETURN_POINT","refs":0,"saved_refs":0,"saved_words":1,"words":1}` (RETURN_POINT arity 1, incoming W1/R0, saved W1/R0). The extra return-Info reference (one ref) stays accounted by the frozen `reserve` (1,1) request, reserved separately from either descriptor. Haskell `decodeInfoDescriptor` admits any well-formed descriptor (exact keys, `FUNCTION`/`RETURN_POINT` kind text, every count 0..64 range-checked on `Integer` BEFORE narrowing); `validateNonTailCallPlan` pins both descriptors to the frozen values, so any mutation refuses. The Java adapter MUST decode/verify the supplied descriptors the same way and build the RTS `Info` objects from the supplied values (entry via `blockWithFormal`-shape FUNCTION arity 2/W2/R0, resume via `block`-shape RETURN_POINT W1/R0 slots W1/R0); it MUST NOT infer kind/arity/lanes from roles, op shapes, or the `(Fiber)I` block-method descriptor (method signature, not Info metadata). Receipt schema v1 (`PlanFrame111.receipt`) is byte-identical and stays plan-assertions-only; actual native ownership is receipted separately by the Codegen production path (fresh resume block, caller-allocated infos index, final entry-map callee check). Runtime ABI unchanged; frozen `Plan`/`PlanDecode`/`PlanVerify`/`PlanReplay`/`PlanBridge`, old gates, `Pair` vocabulary, and every protected refusal stay intact.

## v1.11 tally correction + Luna input-matrix intake + codec Make target (Muse130 integrator, 2026-10-20; source-only except stated checks)

Tally verdict (fact, two independent routes agree; implementation upheld, expectation fixed): the frozen 40-op entry template carries 10 `aload` + 2 `lload` (12 `LoadInstruction`) and 8 int-constant pushes (6 `ldc_int` + `get_callee_info` idx + `resume_info` idx); reserve appears exactly once. Hand count of `ENTRY_CODE` (`BoundaryCheck.java:76-101`) plus independent source-text recount (`/tmp/v111-tally-recount.py`: `RECOUNT-OK loads=12 consts=8 reserve-once`). The uncommitted `11 loads / 6 constants` expectation (never committed; `git log -S` empty) omitted the `reserve_failed`-arm `aload` and both info-index `ldc`s; its J2-defect counterfactual is corrected with it (defect re-pushing reserve operands would read 13/10, not 12/8). Fix `3945ce69a` (ONLY the 2 Java files): expectation to `== 12 && == 8`, constants counter widened to every `ConstantInstruction` so `iconst`/`bipush` folding cannot skew the tally (in-repo precedent: families emit small ints via explicit `iconst_*`/`bipush`, `FpDecodeCheck` reserves `cb.ldc` for wide canaries); assertion stays exact and still discriminates the defect; reserve success/failure replay paths and all refusal assertions untouched; stale 3-key decode javadoc corrected to the frozen 5-key wrapper. Seven-findings delta review carried from the read-only workflow (H1 put_next gate, H2 ireturn-empties-stack, H3 amendment-1 descriptors, H4 reserve-(1,1)-on-Integer, J1 schema/range-before-cast, J2 single-invoke reserve, J3 expanded-emission limits; no hunk without finding coverage; no blanket template-test claim). Haskell 33/33 + codec 10/10 carried per `f09932e33` (UNRERUN here).

Luna intake (fact, author-preserved): `3ea8cb63` cherry-picked as `a6bd8070e` (same message/author), ONLY the 2 Luna paths; file SHAs verified exact (`Main.hs` `61acedd2…0b31ecb4`, e2e `a8773105…6facccb75`); pure controls `python3 -m unittest tests.e2e.test_native_int_nontail_call_pipeline` 4 PASS 0.002s offline; no native/JVM qualification. Earlier `ac4/144/89` already present on this line; no duplication.

Maintained Make (fact): `native-int-nontail-codec-check-build` added (same pinned argv/packages/`-i` closure as the frame check; separate owned obj/dumps; existing `IntNonTailCallCodecRegressionCheck.hs` only); registered in serial list + `.NOTPARALLEL`; `make -n` passes for both codec and frame targets (dry run only). Committed `78fc8b84a`.

Revised narrow API frozen for the production Codegen/plan-auto/source-to-JAR slice (parent-owned shared files; NOT yet implemented): Haskell supplies explicit entry `FUNCTION` arity2/W2/R0 and resume `RETURN_POINT` incomingW1/R0 captureW1/R0 descriptors; Java consumes them, allocates a fresh resume table entry BEFORE dependent replay, checks the exact final callee `FUNCTION` arity1/W1/R0 identity, honors the explicit Haskell stack, emits reserve only once, enforces expanded-emission counts in both languages with hard 64 unchanged, refuses schema/range violations before casts, wires a REAL native ownership/replay receipt for BOTH entry and resume (no helper-`receipt(pair)` assertion alone, no guessed `bN` names); `runMainIO`/CAF/Loader/Linker/shutdown invariants intact; no Java `returnBlock` lowering for resume. Owner/path/milestone/dependency: integrator (Muse130) owns shared `Codegen.java`/`PlanAuto`/`SourceToJar`/Spec/Make/goals/manifests in `/private/tmp/jvm-ghc-v111-correct-20261020` branch `agent/muse/0029-v111-correct-20261020` (now `78fc8b84a`); next runnable is the production-slice implementation + ONE Root assembled qualification (affected nativeCLI + Java build + helper checks incl. corrected 12/8 tally + fresh source/native-oracle/JVM). Active writers: Root coordinator + Muse130 integrator + Luna (shape) = 3/6; diagnosis/fix workflows completed (research/queued/completed not counted as active). LIVE `/private/tmp/jvm-ghc-clean-integration-20261019` untouched at `0cf937f8e`; v111 index clean.

## v1.11 production route wired: selection/bridge/Main receipt + PlanAuto/SourceToJar flow (Muse132 integrator, 2026-10-20; source commits, assembled qual owed to Root)

Route wired end to end on branch `agent/muse/0029-v111-route-20261020` (from frozen `517cacf32a0ac029bfaf490fe1061280d28c2798`; worktree `/tmp/jvm-ghc-v111-route-20261020`). Reuses the pinned frontend/JSTG/actual-Codegen/`AssembleExecutable`/JarMain pipeline; no second compiler or orchestration framework. `runMainIO`, CAF/static init, Loader/Linker/refusals/shutdown, older gates, full library export, and the native-Haskell driver direction are untouched; Java stays the intermediate adapter.

Java (bridge/selection/Main receipt): NEW `jvm/compiler/src/ghcjvm/compiler/FrameBridge.java` (mirrors `PlanBridge`: `FRAME_PATH`/`FRAME_RECEIPT_PATH`, sibling `.frame.json` sidecar, `select`/`validateBytes`/`matches`; decode+whole-pair verify, stale-doc refusal, 64-hex source attestation, `requireOneBinding` caller presence, `b<label>` shape; fail closed, never silent reference fallback). `Codegen.java`: `frameSel` lane (7-arg ctor, old 6-arg delegates null so `PlanCollectionGlueCheck` is untouched), one-lane guards extended (frame/worker/plan/collection), emission dispatches `FrameBridge.matches` to the existing `entryFrame` with the exact sidecar bytes. `Main.java`: selects `frameSel`, passes it through, embeds `frameReceipt` + `FRAME_PATH` bytes + `JSTG_PATH` (single-lane counted), refuses present-but-unrealized frame sidecars exactly like the plan lane.

Haskell (decision/production flow): `NativePlanAuto.hs` gains additive `FrameDecision` (`NoFrame`/`FrameSelected WorkerIdent String`/`FrameRefused RefuseReason`), `attemptFrameSidecar` (frozen projector over the same expected hashes/AST/record, callee lookup via `lookupTargetBinding`), and `decideFrameDoc` (exactly one validated sidecar next to a silent legacy lane selects; re-validates parse/decode/worker/method/hash; second lane or bad sidecar refuses; existing types/signatures untouched). `SourceToJar.hs` gains `SelectedFrame`, `frameSidecarFor`/`writeFrameSidecar` (exact `FrameBridge.sidecarFor` mirror, O_EXCL, refuses coexistence with plan/collection sidecars), `decideAutoForWith` triple, and the merged SingleAuto/PairAuto decision (legacy `RefuseAuto` first, then frame refusal, then frame recompile in SingleAuto only; every other frame+lane mix refuses loudly). `Makefile`: `plan-int-nontail-call` + `plan-int-nontail-frame` added to all 15 `plan-auto` build closures (flags only, same precedent as the tail lane).

Integrated author branches (cherry-picked, disjoint, authors retained): `d60b0195d` boundary fix (resume Info built FROM `pair.resumeInfo`, kind/arity/lanes/slots asserted both paths; reserve/tally/refusals intact) + `PlanFrame111EntryConsumerCheck` (11 entryFrame consumer checks incl. final callee ABI refusals); `700a7d437` narrow static route guard (new disjoint path only; Luna E2E file untouched) extended here with `RouteSelectionWired` (6 selection/receipt/decision/flow/closure classes). No family/shape/matrix duplication.

Evidence (fact, this worktree): route guard 22/22 PASS; neighbors (`call_pipeline` + `frame_contract`) 14/14 PASS; `javac -Werror` clean for `Main`/`FrameBridge`/`Codegen` + both checks; `PlanFrame111BoundaryCheck` 48/48 + `EntryConsumerCheck` 11/11 via `java` (independent rerun); GHC `-Wall -Werror -fno-code` clean 121/121 (auto-check closure) and 151/151 (jar-check closure) on ambient 9.8.4 (pinned-9.14 full builds owed to Root). Full-tree `javac` still needs the repo-provided validator+bcprov legs (pre-existing, unrelated). No push. Owed next: Root ONE assembled relevant batch (native CLI + Java/helper + fresh source/native GHC + copied JAR) proving actual 42, signed/overflow matrix, and the real both-halves receipt with actual Info + callee identity + source binding. Roles: implementing (Muse132 integrator, route branch) / integrating (same, cherry-picks landed) / qualifying (Root assembled, pending) / research (Luna Java review seam, fixed) / idle (none); queued/completed Luna work not counted active.

## v1.11 three adversarial route corrections (Muse134 integrator, 2026-10-20; source fixes, qualification owed to Root)

Independent adversarial review of the full 10-file aba delta confirmed THREE findings; all three are corrected here as SOURCE fixes before the Root assembled qualification (no helper-only re-gate, no new goal/packet/framework; retained fixture untouched).

1. HIGH packaging retention: `AssembleExecutable.extractProgram` adds EXACTLY the two frozen `FrameBridge` constants (`FRAME_PATH`, `FRAME_RECEIPT_PATH`) to the existing whitelist; no broad META-INF admission. New static guard `tests/e2e/test_frame_assemble_retention.py` (4 checks, offline).
2. HIGH one-frame-vs-existing-callee policy (decision update, no approval cycle): `SourceToJar` SingleAuto now takes the frame recompile when the legacy verdict is exactly one `RecompileOne` for a DIFFERENT worker beside one `FrameSelected` (the retained input-matrix shape: rawCallee admits as `IntArithmeticLiteral`, rawCaller selects the frame). Same-worker pairs fall through to the loud frame-lane refusal (genuine ambiguity); `RefuseAuto`/`FrameRefused`/budget/foreign-lane refusals unchanged (outside-budget records carry no rows, hence `NoFrame`; this retracts the preliminary bypass concern, which had zero attempts). Intended source reaches the Haskell frame route; never silent Java fallback.
3. MEDIUM bounded strict bridge: `FrameBridge.select` reads at most `MAX_BYTES + 1` via a `NOFOLLOW_LINKS` handle closed by try-with-resources BEFORE decode, and decodes with STRICT UTF-8 (`REPORT`, malformed bytes refuse, never replaced); nofollow/regular-file fail-closed kept. New static guard `tests/e2e/test_frame_bridge_bounded_utf8.py` (6 checks, offline).

Receipt seam sync (shared consumer contract): `docs/v111-production-interface.md` now records the frozen 7-key `Codegen.frameReceipt` schema (`class_sha256`, `emitted_class`, `entry_info`, `non-tail-call-replay-receipt-v1`, `plan_sha256`, `replay`, `resume_info`); the E2E author owns it from here on and must be told before future changes.

Luna deliveries reconciled (fact, test-only, source UNRUN): timer tip `f23f6f179`, non-tail tip `b9fa90c45`, scheduling tip `e0834bf51` are present in-tree, each touching ONLY its E2E file; `py_compile` clean on all three plus the two new guards; retained fixture intact; the non-tail pipeline intentionally exposes findings 1+2 without weakening (strict contract, no xfail/skip). Cited hashes `f23f6df17`/`7c7ebcb4`/`55dc40753` do not exist (transposed digits); actual tips above govern.

Evidence (fact, this worktree): new guards 10/10 PASS (`test_frame_assemble_retention` + `test_frame_bridge_bounded_utf8`); route guard 22/22 still PASS; Luna files compile; Haskell/Java full builds and the functional oversized/malformed/valid-JAR + actual-42/matrix/receipt qualification are owed to the Root ONE assembled batch. Host GHC here is 9.8.4 (distinct from matching frontend 9.14), so no local typecheck claim. Next functional milestone: actual 42 + signed/overflow matrix + real both-halves 7-key receipt through the corrected route. No push.

## Luna E2E actual integration (Muse135 integrator, 2026-10-20; source-only, runtime UNRUN, no push)

Accounting correction (fact): the 134 entry's "Luna deliveries reconciled ... present in-tree" was wrong. At `36b1e8ccf` the three E2E paths were still at their OLD tips (`test_packaged_haskell_timer.py` at `d67e8374c`, `test_native_int_nontail_call_pipeline.py` at `a6bd8070e`, `test_packaged_haskell_scheduling.py` at `472fd0407`; `36b` touched only 7 other files, none of these). The five commits existed as objects but were NOT integrated. The 134 "cited hashes do not exist" note was also wrong in the other direction: `55dc40753d67a26dc194d68dfac8456c8b532ae1b8686902aa00584e3d3aa0cf` and `7c7ebcb4a5814086dc7fe6a3b532476795b505a89750de5714bd5ac9c353ef25` are SHA-256 FILE digests, not commits (both verified below), and the source commits named below all exist.

Integrated now (fact, author-preserving cherry-picks IN ORDER onto `36b1e8ccf`, tree clean before and after, each commit touching ONLY its single E2E file): timer `87eb271925b5ab5ebf0c03791359eba74580194d` THEN `f23f6f179e9b6de05176b23d662f6621b65e8935` (branch `agent/grok/0029-packaged-haskell-timer-20261020`) as LIVE `04241cba5` + `9c5194f4f`; non-tail `ec04516a9af2cc504a48fd3d80ec88a576da9382` THEN `b9fa90c458867e1705af94270e57e7a72f2a0eb5` (branch `agent/grok/0029-int-nontail-e2e-20261020-fresh`, base `aba2308ae`, worktree `/private/tmp/jvm-ghc-native-int-nontail-call-e2e-fresh-20261020`) as LIVE `d60c12c66` + `1f970846f`; scheduling `e0834bf514b647e3300c2e59a922b621180a49ab` (branch `agent/grok/0029-packaged-haskell-scheduling-20261020`, base `0cf937f8e`, worktree `/private/tmp/jvm-ghc-packaged-haskell-scheduling-20261020`) as LIVE `47f869240`. Author on all five: `Moritz Angermann <moritz@zw3rk.com>`, retained. Cherry-pick bases verified ancestors of LIVE with byte-identical pre-files, so all five applied clean with no conflict resolution.

Verification (fact, this worktree, no heavy): LIVE SHA-256 file digests match source worktrees byte-for-byte — timer `6ce8f5aa34abb68351381ea111f3e9c7dce74c9d947f10dd696b9d4b751e53df`, non-tail `55dc40753d67a26dc194d68dfac8456c8b532ae1b8686902aa00584e3d3aa0cf`, scheduling `7c7ebcb4a5814086dc7fe6a3b532476795b505a89750de5714bd5ac9c353ef25`. Selector discovery by grep + AST (pytest absent here; no execution): `NativePackagedHaskellTimer.test_timer_native_first_installed_cli_copied_jar_twice` (exact 48B/first-overall-guard-RED shape, flag 0 not full TimerManager), `NativeIntNonTailCallPipeline.test_input_matrix_native_first_copied_jar_and_both_body_receipt` (original 7 vectors/strict 7-key receipt/Infos/caller+callee/doc/source/sidecar/class/replay-block-mapping/native-FIRST/two-copied-JARs/cleanup), `NativePackagedHaskellScheduling.test_scheduling_native_first_installed_cli_copied_jar_twice` (original 48B fixture/native-FIRST/current native CLI/two-copied-JARs/process+TMPHOME cleanup). Existing old tests/raw W1/oracles unchanged. Runtime/scheduling/timer all still need actual native installed qualification distinct from the old Python route (no-Python Make wrapper `3b7d` is source-only/dry-run; original program actually compiled and the two copied JARs 0/28B/empty-err under the Python block, first overall guard RED retained).

Writers/seams (fact): integrating — Muse135 (this turn, shared SourceToJar/FrameBridge/Assembler/Main/Codegen/Make/goals/inventory only); implementing — Luna owns EXCLUSIVELY `jvm/compiler/test/ghcjvm/compiler/FrameBridgeCheck.java` in a NEW isolated 36b-based WT (12 actual Java API checks incl. exact-bound/+1-oversize/malformed-UTF8/valid-pair-raw-bindings/no-follow; no Java/GHC/heavy while Root active; NOT touched here) plus one Muse writer in isolated `/private/tmp/jvm-ghc-assemble-frame-evidence-20261020` (detached at integrated `47f869240`) authoring the disjoint NEW `jvm/compiler/test/ghcjvm/compiler/AssembleFrameEvidenceCheck.java` (real assembly/extractProgram path, owned temp JARs/stage, exact 2 frame resources retained + unrelated META-INF refused + duplicate/unsafe-entry protections; author-only while Root heavy active, compile/run UNRUN); qualifying — Root ONE heavy `78882` active (OLD qualified-659 default retry, SAME original 600: 66.722650 charged/533.277350 remaining incl 90; lifecycle fix only, sticky-bytes/census/permissions/canonicality STOPs preserved; 16 AST controls PASS, changed-delta RO CLEAN; terminal/PASS NOT claimed here); research — Root fresh read-only 36b-vs-3b7 review retained. No new orchestration framework/approval packets/goals/review clocks. Active writers 4/6 (Root + Muse135 + Luna + assemble-writer); 2 slots free with NO ready disjoint slice named: shared integration paths are parent-serialized, FrameBridgeCheck is Luna-exclusive, heavy lease is Root-held. Queued/completed Luna deliveries are integrated, not active. Static `test_frame_assemble_retention.py`/`test_frame_bridge_bounded_utf8.py` (32 static checks) remain source-text mirrors, NOT functional JAR/byte-bound proof; the one assembled Root check plus the new evidence check are the meaningful Java boundaries. No push/full-compat/goal-completion claim.

## Frame boundary Java checks integrated (Muse136 integrator, 2026-10-20; source-only, runtime UNRUN, no push)

Integrated now (fact, tree clean before and after, `git diff --check` clean, no conflict resolution, no author duplication, no LLM attribution):

1. Luna boundary delivery: `3b1d82b01e1cf7994ee055063d30322e63db68df` (branch `agent/grok/0029-frame-bridge-live-boundary-20261020`, base `36b1e8ccf`, ONLY `jvm/compiler/test/ghcjvm/compiler/FrameBridgeCheck.java`) cherry-picked author-preserving as LIVE `26f5a0e97`. File SHA-256 `e4ca3e409b0ff48a9e23822670b0128a22568e28bf4eff80588b83c7dfc3a9cc` matches source byte-for-byte. Full source read: real `FrameBridge.select` valid-pair/raw-bindings/doc+source-hash assertions, exact 1MiB accept / MAX+1 refuse, malformed-UTF8, stale-hash, symlink-nofollow + cleanup; `GOOD` fixture reused via reflection; `PlanBridge.requireOneBinding` accepts the flat minimal binding doc (binder.id unit/module/name/ns match the fixture worker). Existing 12 checks retained (now 17 paths incl. valid+size+utf8+stale+symlink). `javac`/`java` UNRUN.
2. Assembler evidence delivery: the 136 slice authored ONLY the untracked `jvm/compiler/test/ghcjvm/compiler/AssembleFrameEvidenceCheck.java` in detached `/private/tmp/jvm-ghc-assemble-frame-evidence-20261020` (`47f869240`); no branch, no commit, no process activity, file untouched since delivery — author terminal/quiescent, so the integrator preserved the file byte-identical (SHA-256 `20916ce8074cf42335cf0cfaca2197009328d90ff4bb259fe93713360d99f7a0`), committed it on explicit branch `agent/muse/0029-assemble-frame-evidence-20261020` as `60e0e4419`, and fast-forwarded it into LIVE. Nothing else in that worktree touched. Full source read: real private `AssembleExecutable.extractProgram` via reflection over an owned staged JAR, exact 2 frame resources byte-identical, unrelated `META-INF/NOTES.txt` kept out, `..`/leading-`/` entries refused with `IOException`, duplicates observed (throw or one intact payload, never mixed) against existing refusal meaning. Compile/run UNRUN.
3. Root Make leaf (parent-owned, source-only edit, nothing executed): `frame-evidence-checks` committed `2b662eb1b` compiles once via the existing fast driver (`rts-build-fast validator-build-fast compiler-build-fast compiler-test-build-fast`) and runs each main ONCE serially — `ghcjvm.compiler.FrameBridgeCheck`, `ghcjvm.compiler.AssembleFrameEvidenceCheck`, `ghcjvm.compiler.plan.PlanFrame111BoundaryCheck`, `ghcjvm.compiler.plan.PlanFrame111EntryConsumerCheck` (all four class names and mains verified in source; existing `rts:compiler:compiler-test` classpath; no new framework, no whole-CompilerAbiCheck prerequisite). `make -n` parse verified (dry run only).

Next runnable (owed to Root SINGLE assembled qualification, heavy lease currently FREE): `make frame-evidence-checks` (no args) at source tip `2b662eb1b` on branch `agent/muse/0028-standalone-adopt-probe-20261019`, then the new-Java/nativeCLI/install/source-native/JAR 7-vector + both-body-receipt run. Java E2E selectors remain runtime-UNRUN on the new v111 source.

Writers/seams (fact): integrating — Muse136 (this turn, shared FrameBridge/Assembler/Make/goal paths only); implementing — Luna COMPLETE and available for boundary fixes (pending SDK slot, NOT active); assembler author terminal (no live writer retained); qualifying — Root (SINGLE heavy assembled run reserved, lease free); research/queued/completed not counted as active. Capacity: 6 TOTAL incl ALL descendants, 1 heavy; no new general-framework work invented. No push/full-compat/goal-completion claim.

## Frame-evidence setup-defect correction + leaf retarget (Muse137 integrator, 2026-10-20; source-only, runtime UNRUN, no push)

Factual correction (fact, full source read): the `60e0e4419` duplicate leg never exercised extraction — `JarOutputStream.putNextEntry` rejects the second same-name entry with `ZipException` during `dup.jar` fixture setup, outside the extraction try/catch, so the check failed in setup. Fixed in-place (authored file, real `extractProgram` target, unsafe + exact-2-resource assertions, and duplicate-observation meaning all preserved): `dup.jar` is now built by a small test-only raw-ZIP helper (STORED local headers + central directory, one record per payload), and the unchanged assertion still accepts either a refusal or exactly one intact payload — existing `Files.write` extraction behavior is last-wins, not a silent mix. `Makefile` `frame-evidence-checks` no longer rebuilds RTS/validator/compiler: prerequisite is only `compiler-test-build-fast` (run ONCE; fails loud without already-built rts/compiler — Root runs `compiler-build-fast` first in the same batch), with an explicit missing-classes guard, and all four existing mains run ONCE serially under `-Xmx256m -XX:ActiveProcessorCount=4` on the unchanged `rts:compiler:compiler-test` classpath. No new framework, no whole-CompilerAbiCheck, no Java/GHC/heavy executed here: `git diff --check` clean, `make -n frame-evidence-checks` parse verified (single compiler-test build + guard + four bounded runs), four class/main names source-verified.

Relay note (fact): Root attempted ONE live session-message relay for 137 and it failed `external_agent_ingress_closed`; no further relay retry. Root finding preserved at `/private/tmp/jvm-ghc-cli-integration-20261016/muse-137-root-assembler-note.txt`. Original assembler child quiescent-confirmed at 137; correction kept as Muse integration author under the Moritz identity, no duplication/deletion/new pipeline.

Actual first next result (fact): none — compile/run UNRUN. Next owed to Root SINGLE assembled qualification (lease FREE but Root-reserved): Root runs `compiler-build-fast` first, then `make frame-evidence-checks`, then the new-Java/nativeCLI/install/source-native/JAR 7-vector + both-body-receipt run

## Bounded-reader intake + owned-tmpdir leaf fix (Muse138 integrator, 2026-10-20; source-only, runtime UNRUN, no push)

Integrated now (fact, author-preserving, tree clean before and after, `git diff --check` clean): (1) Luna followup `c140f5a4b` (branch `agent/grok/0029-frame-bridge-live-boundary-20261020`, parent `3b1d82b01` byte-equal to local `26f5a0e97`, ONLY `FrameBridgeCheck.java` +78, blob `671063e2` both sides) cherry-picked as `1d035f018` — bounded `readBounded` consumption legs (exact-MAX accepted, MAX+100 refuses after exactly MAX+1, caller-owned streams never closed); existing fixture and all prior legs retained; (2) leaf fix `8270b7a93` (ONLY `Makefile` +7/-5): `frame-evidence-checks` creates `$(BUILD_ROOT)/tmp` and passes `-Djava.io.tmpdir="$(BUILD_ROOT)/tmp"` on all 4 Java argv (JVM ignores TMPDIR; same pattern as `compiler-ffi-check`), `-Xmx256m`/`ActiveProcessorCount=4`/single fast-driver build unchanged — source + `make -n` dry-run only, Root owns execution. javac/java UNRUN throughout; no new testsuite, compatibility, or qualification claim. Luna COMPLETE retained for fixes. Tip `8270b7a93` is the Root-bindable LIVE tip for the SINGLE assembled qualification.. No actual-Java/source-JAR pass claimed. No push.

## Ready-lane freeze + dispatch record (Muse139 integrator, 2026-10-20; source-only, no execution by Muse)

Reconciliation (fact): LIVE tip `70419ee6c` verified (`git log --oneline -15`, FrameBridgeCheck SHA `5cb99032bbec1d741d8720704cbeaff074b38a2abed488c679c33b65e9f13c`). Luna E2E (timer/non-tail/scheduling) COMPLETE-integrated, runtime UNRUN owed to Root SINGLE assembled qualification (`compiler-build-fast`, `frame-evidence-checks`, 7-vector + both-body receipt). Fix/intake queue EMPTY. No shared Spec/Codegen/carriers/Make/build/install/inventory/manifest edits by writers.

Frozen seams (parent-owned, writers MUST NOT widen):
- Lane 1 `plan-word-clz`: NEW ONLY `native-hs/plan-word-clz/WordClz.hs`, `WordClzCheck.hs`, `fixtures/word/Main.hs`. API `projectWordClzPlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan` mirroring `WordClz64.projectWordClz64Plan`; gates exact `clz#` unary word->word, formal `[word]`, LONG ops only, banks X0/Y1, canonical `b<label>`, owner law, closed reentrant, no captures/cases/calls; disjoint from clz8/16/32/64 refusal vectors. Parent owns route/Make/Java.
- Lane 2 `plan-word-negate`: NEW ONLY `native-hs/plan-word-negate/WordNegate.hs`, `WordNegateCheck.hs`, `fixtures/word/Main.hs`. API `projectWordNegatePlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan` mirroring `IntNegate.projectNegatePlan`; gates exact `negateWord#` (0-x mod 2^64), slots 2/4 LONG, RETURN 2; disjoint from `negateInt#` gate and FpNegate refusal list. Parent owns route/Make/Java.

Dispatch: two isolated writers, source-only, no GHC/Java/compile/heavy; `git diff --check` + source-read verification only. New source is future candidate, not qualified by the Root current run. Active writers after dispatch: Root + Muse139 + 2 lane writers = 4/6. No push.

## Lane 2 correction — `negateWord#` withdrawn, `plan-word-clz` retained (Muse140 integrator, 2026-10-20; source-only, no execution, no push)

Correction (fact): lane 2 `plan-word-negate` (`5fdc3cc5e`) gates a pinned-nonexistent primop and is WITHDRAWN. Pinned `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Builtin/primops.txt.pp` has `ClzOp "clz#" Word# -> Word#` at line 1053 and `grep -c negateWord#` = 0; scalar negations are only `negateInt8/16/32/64#`, `negateInt#`, `negateFloat/Double#`. Source-only/AST checks are not implementation; no `negateWord#` wiring, compatibility, or primop-addition claim. Revert `b5591c8a1` (NEW commit, no rewrite/force-push, author data preserved) removes ONLY the 3 `native-hs/plan-word-negate/` files; valid `f50af7440` `plan-word-clz` source retained untouched. Prior 2981250 lane-2 freeze text above stays as history and is superseded by this section.

Author (fact): original lane-2 branch/WT preserved, author retained for correction/retask and next source-ready work; no replacement for parent CLI turn end. Concrete resume limitation: this CLI session has no resumable lane-2 worker — `work_list` empty, no live session for old worker `01a15693-49cd-71d2-8fa1-1f09d0e249c8` — so no retask dispatched this turn and no author files touched beyond the revert.

Retask candidate (validated, NOT dispatched): `bitReverse32#` pinned `BRev32Op Word# -> Word# defined_bits=32` (line 1084) fits the existing seam; `bitReverse64#` pinned `BRev64Op Word64# -> Word64# defined_bits=64` (line 1087) needs new `Word64#` formal handling so scope is 32-only. Existing `native-hs/plan-word-bit-reverse/` admits ONLY `bitReverse8#/16#` and refuses larger, so the new path must be DISJOINT `native-hs/plan-word-bit-reverse-wide/` reusing existing `Jstg.Ast` + `PlanModel`/`PlanAdmission`/`MethodSpec` + `limitMaxInstructions=64` LONG ops, no imaginary `MethodRef`/`JVal` API, no new IR/ABI/opcode helper. Reconciliation: no `*reverse-wide*` path or branch exists, no dup owner; `agent/grok/0029-word-bit-reverse-20261019` is the narrow-lane owner and stays untouched. Parent freezes the one small wide API before any writer depends; no GHC/Java/heavy with writers. Active writers now: Root + Muse140 only (2/6); lane authors retained-for-fixes, not counted active; no queued/complete-as-active.

Pending pointer ONLY (no adoption/probe/retry): operator infra-retry question stays PENDING — `/private/tmp/jvm-ghc-cli-integration-20261016/native-frame-one-extra-infrastructure-retry.diff` (3998B, SHA `d084d531ed91bba43e7394849fc40fcf38db5b32907a145b3c9e05a5d627d7cd`) plus sibling exec-permission delta; current-tip `git apply --check` FAILs at `goals/0029` hunk (drafted at `70419ee6c`, tip moved), so rebase/GO needs explicit operator answer plus committed scope adoption. Same-original-600 accounting (70.085496 charged / 529.914504 remain incl 90; 420/compile, CPU60, tree 4GiB, 24proc/4cores, 32MiB physical, no-output120, query5+cleanup1) unchanged. Root Java `70419` PASS (25.73503475s / 272138240B) and the 107-leg Java-only continuation (exit 0, 31.99s / 414924800B) stand as carried evidence; no rerun of 107/broad Java build, no new native/GHC numeric-version attempt; Root relays the answer, sole next heavy stays Root.

## Bounded native-frame build continuation (operator amendment pending)

Proposed scope is only the current v1.11 native-frame compiler batch whose
source bindings were captured at 70419ee6c5572137de01fc12b6acc00ee2d1100e.
Its first attempt stopped before compilation because pinned Git was omitted
from the build sandbox. The default infrastructure retry built the current
Java compiler successfully, then stopped before GHC compilation because
the permitted GHC 9.8.4 wrapper could not execute its declared compiler at
/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/lib/ghc-9.8.4/bin/ghc-9.8.4.
Both original failures and their cleanup records remain failures.

After explicit operator approval, permit ONE additional infrastructure retry
for this cohort only (retry hard cap 1 -> 2; not two additional retries).
Correct only the exact pinned bootstrap compiler execute permission in the
build sandbox, retain the actual positive/foreign-worktree isolation checks,
and verify the exact wrapper/compiler/settings/closure bindings before use.
Run one bounded numeric-version preflight, then only the still-unrun native
CLI build, existing installation and fresh-source seven-vector native/JVM
case. Reuse unchanged passed Java compilation and four frame checks when
available; this amendment never claims unrun tests passed.

Permit one fresh admission window for that continuation, limited to the
UNSPENT part of the SAME original 600 cumulative seconds, with 90 seconds
of cleanup inside it and 420 seconds maximum per compiler phase. The first
three closed phases used 70.085496 seconds in total; charge every intervening
owned qualification/cleanup phase before admission. Thus the new window
is at most 529.914504 seconds and must be reduced by intervening charges.
The previous absolute deadline and failed evidence remain immutable; this
explicit amendment allows the single continuation deadline to be set at
fresh admission rather than silently resetting the old record.

Preserve CPU60, tree RSS4GiB, 24 processes/4 cores, all physical capture
bytes32MiB (including both prior failures and any intervening qualification),
no-output120s, census query5s plus cleanup1s, and fresh host/ownership/lease/
disk/swap admission. No second heavy job, further retry, cap borrowing,
protected expectation change, 015/S1/remote retry, or push is authorized.
If the additional retry fails, stop and investigate; no further attempt is
authorized by this amendment. Native bootstrap9.8.4 remains distinct from
the matching GHC9.14 frontend/native oracle and Java25 target profile.

Adoption (fact, operator approval received, no reconfirmation): operator answer `Approve one bounded retry` to question `call_75e26c1f98224817b8b4c54c909f3573`, durable record `/private/tmp/jvm-ghc-cli-integration-20261016/native-frame-one-extra-retry-operator-answer.json` (SHA `d4e3759d0882c3fab4de027a414e5c8836916bce5fb579db41e0dd819bf68333`, recorded `2026-10-19T23:59:20.051316+00:00`) approving EXACT proposal `/private/tmp/jvm-ghc-cli-integration-20261016/native-frame-one-extra-infrastructure-retry.diff` (SHA `d084d531ed91bba43e7394849fc40fcf38db5b32907a145b3c9e05a5d627d7cd`). Adopted on LIVE `77d704d2bfefbd2cf9fa4e80d530608c2702f938` as this coherent doc-scope commit; pending header above kept as history. Hard cap 1->2 plus ONE fresh continuation window UNSPENT of the same original 600: at most 529.914504s incl 90 cleanup with 70.085496s charged; 420/compile-phase, CPU60, tree RSS 4GiB, 24proc/4cores, all-physical 32MiB INCLUDING prior 21,271,099B, no-output120, query5+cleanup1; original failures/deadlines immutable. Exact one build-profile exec permission for declared real GHC 9.8.4 `lib/ghc-9.8.4/bin/ghc-9.8.4` (SHA `47ea84236810a0235baa8826b97bb850d343965cc277103d411a8bea1f1b379b`) MUST be newly bound before Root GO; first bounded numeric-version preflight, then the still-unrun native CLI/install/fresh 7-vector native/JAR case. Root is the ONE heavy owner; no GHC/Java/build/probe/heavy by Muse/children. Other 015/S1 approvals remain PENDING; no push.

## bitReverse32 wide-lane freeze + dispatch (Muse142 integrator, 2026-10-20; source-only, no execution, no push)

Resume limitation (fact): lane-2 `negateWord#` worker handle from the prior session is not resumed here — this session's work list carries no live lane-2 worker and the lane itself is withdrawn (`b5591c8a1`), so no retask assumption or repeated handle probing. Original lane-2 branch/WT preserved, author retained for correction/retask. Parent proceeds with the validated new candidate below.

Reconciliation (fact): NEW path `native-hs/plan-word-bit-reverse-wide/` does not exist; no `*reverse-wide*` branch exists. Narrow owner `agent/grok/0029-word-bit-reverse-20261019` (+ e2e) stays untouched; narrow `WordBitReverse` admits ONLY `bitReverse8#/16#` and its check explicitly refuses `bitReverse32#/64#`, so the wide lane is structurally disjoint. Old 8/16 helpers, refusal tests, and independent oracles preserved.

Frozen seam (parent-owned, writer MUST NOT widen): NEW ONLY `native-hs/plan-word-bit-reverse-wide/WordBitReverseWide.hs`, `WordBitReverseWideCheck.hs`, `fixtures/word32/Main.hs`. API `projectWordBitReverseWidePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan` (AstDoc-typed, same shape as narrow `projectWordBitReversePlan`; no `MethodRef`/`JVal`). Gate EXACT pinned `bitReverse32#` (`BRev32Op Word# -> Word#`, primops line 1084) on one closed reentrant `Word# -> Word#` formal; `bitReverse64#` (line 1087, `Word64#` formal) refused — initial scope 32-only. Existing `Jstg.Ast` + `PlanModel`/`PlanAdmission`/`MethodSpec` + `limitMaxInstructions=64` LONG ops only; no new op/IR/ABI/helper. Fixture: actual NOINLINE `rawBitReverse32 :: Word# -> Word#` with edge inputs and mathematical expectations, not observed goldens. Source/pure checks ONLY; no GHC/Java/heavy until Root qualifies. Shared Spec/Codegen/carriers/Make/install/inventory/manifests stay parent-only. Active writers after dispatch: Root + Muse142 + 1 wide writer = 3/6; no push.

Delivery + finding (fact, source-only, `828d00e43`, no execution, no push): writer delivered ONLY the three frozen paths (163/346/68 lines), no shared edits, `git diff --check` clean. Top finding: the exact 32-bit reversal lowering needs 71 LONG ops (`reverseCode`: 4 stages x 12 + 11 half-swap + 7 prologue/epilogue), but frozen `limitMaxInstructions = 64` refuses admission — so the seam-compliant validating `projectWordBitReverseWidePlan` refuses while the pure `buildWordBitReverseWidePlan` holds the correct-by-construction 71-op plan; the Check pins this with an `ADMISSION BLOCKED` tripwire (71-op count + `isLeft project`). No cap amendment is proposed or made here; no Haskell typecheck/capture/native/JAR qualification; no compatibility/primop-count claim. Writer released; active writers now Root + Muse142 only (2/6).

## clz integration + Root retry outcome + backlog status (Muse143 integrator, 2026-10-20; source-only, no execution, no push)

Root retry outcome (fact, carried, HONEST RESOURCE FAIL): approved one-extra retry 2/2 built the native CLI (154 modules PASS 188.716892s, empty err) and install (PASS 11.892477s) then STOPPED at physical post-drain 34,171,001B > 33,554,432B cap; the fresh seven-vector native/JAR case NEVER RAN. Terminal cleanup `51b0cc24` CLEAN, lease still ROOT-ACTIVE until Root closes it. No further probe/build/test/retry authorized; elapsed 220.763848 + prior 70.085496 = 290.849344s charged of 600 (309.150656 unspent is NOT automatic permission). Passing 107-Java checks carry with no rerun.

Integrated implementation (fact, `b6b8d94c8`, source-only, `make -n` parse only): genuine `f50af7440` `plan-word-clz` wired into the product — `PlanRoute.hs` import + `typedOutcomes` entry beside clz8/16/32/64 (no legacy clz lane exists anywhere, so `clz#` docs admit uniquely, no ambiguity), `-inative-hs/plan-word-clz` added to all 40 route/check closures carrying clz64, new focused `native-word-clz-check-build` (mirrored closure, `make -n` parses) + line-16 registration. GHC/typecheck/capture/native/JAR qualification UNRUN — owed to a bounded qualification cohort, not claimed here.

Source-only, not integrated, not qualified: `plan-word-bit-reverse-wide` (`828d00e43`) honestly admission-BLOCKED (71 ops vs frozen 64); author retained for corrections in the preserved isolated WT, Luna RO reviewer examining fit; no cap amendment, no 64-bit slice, no duplicate writer. `negateWord#` stays withdrawn (`b5591c8a1`); no fake primop.

Next runnable: (1) Root closes its lease, then owns any bounded native/GHC qualification (clz check-build, 7-vector); (2) bitReverse32 corrections only from the retained author after Luna RO reports — parent will not reframe the math or move the cap. No further ready lane dispatched this turn: prior workflow found the fix/intake queue EMPTY, and dispatching an unready family slice now would be saturation, not product work. Active writers: Root (lease-active, closing) + Muse143; 2 SDK RO reviewers (clz/bitReverse32, log-cap) are not writers; SDK pending_init closed. No push/full-compat/goal-complete claim.

## clz E2E case delivered + wide header corrected (Muse144 integrator, 2026-10-20; source-only, UNRUN, no push)

Reconciliation (fact): no `*word-clz-e2e*` branch existed; clz8/16/32/64 E2E owners (`38b836a98`, `c7ada9b00`) untouched; original clz author (f50) retained for fixes, f50 fixture byte-identical (SHA `f465bb0b…`). New E2E author worked in an isolated WT touching ONLY the new file.

Delivered (fact, `8a187cb2b`, 694 lines, AST-parse + `diff --check` only): NEW `tests/e2e/test_native_word_clz_pipeline.py` reuses the unchanged clz64 binding adapter + clz16 execution code (byte-bound, no new runner, no oracle edits). It binds the immutable 23-input FIRST fixture (`rawClz :: Word# -> Word#`, NOINLINE asserted), independent high-to-low bit-scan oracle over 0..64, exact 54-op v1.4 plan with 4 labels/full identity/receipt bindings, narrow-family refusals incl. all four sized clz ops (no cached-narrow64 fallback), native-first + pinned-GHC-first ordering, copied-only JAR twice with exact bytes/status/empty-err, process/asset cleanup, and missing-admission/profile FAIL-before-children (skip is never acceptance). Shared Make/PlanRoute/Spec/Codegen/helpers/install/manifests untouched by the writer. GHC/JAR execution UNRUN — this is a source case, not a PASS.

Parallel parent correction (fact, `06aaab4b4`): wide header impossibility claim removed per completed Luna RO (no semantic defect; first `0x55555555` stage clears high bits; `defined_bits` 32 so low-32 fixture correct; 71 = 6+4*12+10+7 refuses 64). Only the claim text changed; math, refusals, cap, BLOCKED status preserved. No live wide-author handle exists in this session (empty work list, no repeated probes), so the routine correction stays parent-owned; the author is retained for future corrections. `negateWord#` never counts (withdrawn `b5591c8a1`).

Not committed: Root's proposed capture-guard amendment (32->64MiB / 600->780 / max-240) stays UNADOPTED until operator approval is relayed by Root. Implementation vs source-only vs qualification: integrated = `b6b8d94c8` route/wiring (parse-verified only); source-only = `828d00e43` wide family + `8a187cb2b` E2E case; qualified = nothing new this turn (old 659 Hello/no-Python/parked-data carry narrowly scoped to the old prefix, not new v111). Active writers now Root + Muse144 only (E2E writer released); the 2 SDK RO reviewers stay read-only. No push/full-compat/goal-complete/new-primop-count claim.

## Proposed native-frame acceptance-only continuation (operator approval pending)

The approved one-extra infrastructure retry built the immutable 70419ee6
native compiler successfully (154 modules, 188.716892 seconds) and installed
it successfully (11.892477 seconds). It then stopped before the maintained
fresh-source seven-vector case: postdrain physical captures were 34,171,001
bytes against the 33,554,432-byte cohort cap. The original RESOURCE_FAIL,
failed physical seal, earlier failures and deadlines remain unchanged.
Cleanup was verified independently; closure fd99dfb4 records no survivors
or drift, qualification false, and no further execution authorization.

After explicit operator approval and committed adoption of this section,
permit ONE acceptance-only continuation of the still-unrun maintained
NativeIntNonTailCallPipeline seven-vector test. Reuse the exact completed
native CLI, current compiler JAR and installed resources from
/private/tmp/jvm-ghc-native-frame-approved-r2-20261020-xhskw9i8;
first seal and independently verify their actual hashes, source bindings,
existing dependency receipts and installation shape. Do not rebuild them.
This is not another infrastructure retry; the retry hard cap remains 2,
and this section authorizes no retry if the acceptance continuation fails.

For this cohort only, increase the cumulative execution/cleanup budget
from 600 to 780 seconds and all physical capture cap from 32 to 64 MiB.
Conservatively charge 507.728678 seconds through the prior independent
cleanup closure, including the entire interval from admission through
that closure. Charge every subsequent executed qualification/cleanup phase
before admission. Permit one fresh admission window of at most the lesser
of 240 seconds and the remaining 780-second cumulative budget, including
90 seconds reserved inside the window for cleanup. The earlier absolute
deadlines remain immutable. This explicit amendment permits the one new
deadline; it does not convert unused historical time into automatic credit.

Count all prior physical captures, including original failures, terminal
metadata and the resource-failure closure, without truncation, deletion,
compression credits, reclassification or oracle changes to create room.
The verified post-closure lower bound is 34,791,002 bytes; recalculate
the exact full physical charge before admission and at terminal closure.
Keep the 12 focused capture-accounting regressions and exact-bound passed
Java compilation/107 checks as evidence; do not rerun broad passed suites.

Use the narrowly corrected existing observer: include earlier batch
stdout/stderr; refresh after census/sample/host writes and final guard
metadata; retain observed physical bytes separately from a 4 MiB pending
closing-metadata reserve plus pending duplicate scratch-capture retention.
Refuse a new phase or stop the active phase when projected use exceeds the
cap. Unused reserves are never charged as spent bytes. Final postdrain
and terminal physical accounting remain authoritative and may still fail.
This is an accounting correction, not permission to omit dynamic evidence.

Preserve native-first independent differential results, seven source
vectors, compiler-recorded entry, runMainIO/explicit stack, strict supplied
entry/resume Info and seven-key receipt checks, both copied standalone JAR
launches, exact stdout/empty stderr/status, all refusal checks, and owned
process/extracted-asset cleanup. Refresh ownership, lease, host, disk and
marginal swap admission. Keep CPU60, treeRSS4GiB, 24 processes/4 cores,
no-output120s, census5s plus cleanup1s, sandbox/network restrictions and
the single heavy job. No other test, retry, cap, 015/S1/remote authorization,
compatibility claim, goal completion or push is granted.

Adoption (fact, operator approval received, no reconfirmation): operator answer `Approve acceptance-only continuation` to `call_9e1afefa07d349bab14e5764ee0c0340`, durable record `/private/tmp/jvm-ghc-cli-integration-20261016/native-frame-acceptance-only-operator-answer.json` (SHA `e4ea728e62c0970239ecfff4b772cf07db39353121c9ce4314d3e50ebb12103e`, recorded `2026-10-20T00:24:12.404260+00:00`) approving EXACT proposal `/private/tmp/jvm-ghc-cli-integration-20261016/native-frame-acceptance-only-capture-budget.diff` (SHA `d5826beac223a303e9d4e7b423958509abc5d7e941f5f0c2a3b12cd937573f41`, section file SHA `dd2e26ea095cac92fd0b92d34afd57260b9676e23f2f00149b0c9c4060a8a8a6`). Adopted on LIVE `3e4640812` as this coherent DOC-scope commit; the `pending` header above is kept as history and the prior `Not committed` note is superseded. Scope: 600->780 cumulative, 32->64MiB all-physical history carry, ONE fresh window of at most min(240, remaining 780) incl 90 cleanup, conservative 507.728678s charged through closure plus intervening executed charges; reuse already-built 659 prefix/current Java107 with no rebuild/install/extra retry/acceptance retry/other caps/015/S1/push. Historical RESOURCE_FAILs and deadlines immutable. Root owns actual execution and cannot GO until this adoption; reviewed guard correction (`63a878c8`/`93448d35`: 12 AST controls PASS, parent 24-vs-31 FAIL) and assembled R3 stay Root-side pending this commit. No push.

## Post-adoption source reconciliation (Muse145 integrator, 2026-10-20; source-only, UNRUN, no push)

Hook reconciliation (fact): the existing-pattern focused hook `native-word-clz-check-build` is already present from `b6b8d94c8` (.PHONY/.NOTPARALLEL, target body, line-16 registration; `make -n` parses) and the route dispatch (`PlanRoute.hs` import + `typedOutcomes` entry) is wired — no missing hook, no duplicate edit made. A `WordClzRouteCheck`-style route-check hook has no source (no such file exists) and is left as a possible future ready slice, not dispatched now. Family gate and pure checks inspected: `clz#` admits uniquely (no legacy clz lane), `WordClzCheck` imports match its mirrored closure; original clz author retained for fixes, f50 fixture RO. Generic clz source `f50` stays typecheck/capture/JAR UNRUN; wide lane stays BLOCKED 71>64 with corrected header; `negateWord#` never counts. E2E case `8a187cb2b` is a source case, not a PASS. Implementation vs qualification: integrated = route/wiring/hook (parse-verified only); source-only = wide family + E2E case; qualified = nothing new (old 659/no-Python/parked-data carry narrowly). Active writers Root + Muse145 only; SDK RO reviewers read-only; pending_init CLOSED. Proposed capture-guard section now ADOPTED above — Root owns the ONE heavy acceptance continuation. No push/full-compat/goal-complete claim.

## clz route-check delivered + E2E pure checks pass (Muse146 integrator, 2026-10-20; source-only, UNRUN heavy, no push)

Route check (fact, `65f8ff379`): writer delivered NEW in-family `native-hs/plan-word-clz/WordClzRouteCheck.hs` (in-family path explicitly reserved: clz16/32/64 majority over the historical clz8 separate `-route` dir; writer owned ONLY that file). Review found one defect — its "wrong-sized primops stay outside" check used whole-route `Outside` for docs the sibling lanes legitimately admit (`clz8#/16#/32#` on word/word, `clz64#` on word64/word). No live author handle existed (empty work list, no repeated probes), so the routine fix stayed parent-owned: the check now asserts this family's own `projectWordClzPlan` refusal plus sibling-lane still-UniqueAdmitted (no steal, no ambiguity). Parent also fixed the integration consequence the b6b wiring created in `WordClz8RouteCheck.hs` (`clz#`/word no longer outside; coverage moved to the new check) and added parent-owned `native-word-clz-route-check-build` (sibling closure, `make -n` parses) with line-16 registration. GHC/typecheck/capture/JAR UNRUN throughout.

E2E pure checks (fact, 12/12 OK in 0.079s, no children launched): `WordClzEvidenceChecks` — fixture binding, independent 0..64 oracle, 54-op model, narrow refusals, FAIL-before-children gating, identity, cleanup. `test_Word` heavy pipeline NOT run — UNRUN for Root's bounded cohort.

Split: implemented = route check + hook + clz8 fix (parse-verified only); source-only = wide family + E2E case (pure checks pass, heavy UNRUN); qualified = nothing new (Root's 7-vector/second-JAR run owns qualification); research/queued/completed-as-active = none. Unused writer slots (Root + Muse146 = 2/6): held deliberately — E2E and route authors released, no further ready disjoint slice reconciled (a `WordClz64`-style second route file does not exist to hook; inventing a lane for occupancy is out of scope). Author branches/WTs preserved. No push/full-compat/goal-complete claim.

## R3 partial outcome + E2E provenance fix + harness queue (Muse147 integrator, 2026-10-20; source-only, UNRUN heavy, no push)

R3 functional outcome (fact, carried, HONEST PARTIAL): native FIRST PASS (exact 73B/empty err/0), fresh native installed compile PASS (exact 35B), FIRST copied standalone JAR PASS (exact 73B); SECOND copied JAR launch has NO completed result — HOST_RESOURCE_STOP during launch (exit -15, stop=sustained-bidirectional-swap at five consecutive positive host swap-delta samples; CPU phase 101.997786s). Terminal `835fbea6` CLEAN (00:28:15.19Z, 38 IDs/17 groups, 3010 Root-rehashed inputs, no drift/survivors/orphans/scratch, 284 census queries reaped). Physical seal PASS 47,435,162B < 64MiB all-history-plus-removed. Scope elapsed 108.598079 / cumulative 628.598079 of 780 CLOSED; unused is NOT automatic credit and the amendment prohibits retry. Lease FREE/CLOSED. Durable partial verification `/private/tmp/jvm-ghc-cli-integration-20261016/native-frame-acceptance-partial-functional-verification.json` (SHA `b7b993249087a5237c3f2e534452b4eb6d67913ef029cf90438bfe5a0b234`); retained JAR `f1bb809d…` (14,048,120B); 7-key BOTH Infos + source/doc/frame/class hashes verified. R2 cap RESOURCE_FAIL and all prior failures KEEP. Adopted d582 section unchanged; no new scope. No additional native/GHC/Java/probe/test/retry under this approval — Root owns only notes/diagnosis now.

E2E provenance fix (fact, `26f43d81a`, pure-Python only): Luna RO found the executed clz32 adapter unbound — `_bound_driver` runs clz64 code that delegates through live module `reused.reused`, but `REUSED_FILES` bound only clz64+clz16. Parent fix (no live author handle; branch/WT preserved, no repeated probes): added `clz32_binding_driver: Path(reused.reused.__file__)` plus `test_transitive_clz32_adapter_is_bound_live`, which binds from the loaded modules themselves, not from `REUSED_FILES`. Failing-first shown on parent binding (AssertionError: clz32 path not in bound set); with fix, 13/13 pure checks OK in 0.389s, existing mutation loop now covers the new key. No GHC/Java/heavy; fixture RO; oracles untouched.

Harness queue (fact, no dispatch): all named adapter branches fully intaken or superseded in LIVE (grammar constraint at runner lines 172-173; O2/quiet forwarding live via `230ba45b6`/`893a0eced`; 40+ adapter tests cover target queries, package/libdir, O2, quiet, lint, RTS, signals, registry, config, common flags, ways). A TODO/FIXME scan finds only covered refusal-path names — no marked gap. A new truthful refusal/probe would need a fresh differential review against pinned upstream all.T actions (research, not a ready slice), so no writer was dispatched: concrete limitation, not idle capacity. Active writers Root + Muse147 (2/6); RO reviewers complete/read-only; pending_init CLOSED. Split unchanged otherwise: nothing newly qualified (old 659/no-Python/parked-data carry narrowly). No push/full-compat/goal-complete claim.

## v1.12 lreverse decision + frozen contract (Muse148 integrator, 2026-10-20; source-only, UNRUN heavy, no push)

Decision (parent-owned, recorded BEFORE any consumer): bitReverse32#/64# support ships as ONE fixed backend op under a NEW gate `native-plan-v1.12` — NOT a generalization of the 71-op SWAR lowering (which stays a capped-64 refusal regression) and NOT a performance claim. Rationale: resource-fit (18/16 ops vs 71), one physical JVM op, exactness by construction from `Long.reverse`.

Frozen contract (exact names; writers/consumers MUST NOT widen):
- Haskell `planGateV112 = "native-plan-v1.12"` (`PlanModel`), Java `Plan.GATE_V112 = "native-plan-v1.12"` (`plan/Plan.java`). V1.12 inherits ONLY the existing v1.2 WORD vocabulary plus `lreverse`; NO FP/tail/frame ops. No JSTG schema, RTS ABI, carrier, bank, slot, RETURN2, or limit change (hard 64 stays). No ordinal->= gate comparison anywhere; every old gate keeps byte-identical accept/refuse meaning.
- Op: Haskell constructor `OLReverse`, exact zero-operand JSON `{"op":"lreverse"}`, LONG->LONG stack accounting. Rejected on EVERY other gate before early returns (Haskell `checkGateOp` + `gateVocabulary` global guard mirroring the frame-op pattern; Java `gateOps` early-return arms + typed verify).
- Replay: fixed `invokestatic java/lang/Long.reverse(J)J`, EXACT one physical op — no caller owner/method/descriptor fields, no arbitrary calls (dsqrt/`Math.sqrt` precedent).
- Canonical 32 plan 18 ops (6 load prologue + lload/lreverse/ldc_int32/lushr/lstore + 7 terminal), max JVM stack width 4; 64 plan 16 ops (6 + lload/lreverse/lstore + 7). `Long.reverse(x)>>>32` reverses the exact low 32 and zeroes high bits regardless of upper poison; full-64 is direct. The 32 observer keeps low-defined-bits, the 64 keeps full word64.
- Integration traps carried forward: `PlanBridge.validateBytes` gains v1.12 EXPLICITLY (no blanket broadening of later gates); `PlanCollection.RETURN_GATES` unchanged (refuses v1.12; separate 32/64 programs, no incidental collection admission). Old 8/16 lanes untouched; no NEGATEWORD#; no 71-op cap change.
- Delivered first (this turn, parent): Haskell constructor/codec/gate/admission + Java constant only. Then 3 isolated writers (family helper+check; Java focused test; compiled Haskell E2E), then parent serializes remaining Java decode/verify/replay/bridge + Make hooks. GHC/native/JAR qualification of the assembled batch stays UNRUN pending fresh host resources + existing scope.

## v1.12 parent integration landed, 3 writers active (Muse148 integrator, 2026-10-20; source-only, UNRUN heavy, no push)

Parent API (fact, `17b2a2e7f`, no execution): `OLReverse` + `{"op":"lreverse"}` codec + `reverseOpName` family + `checkGateOp` pre-early-return refusal + `planGateV112` admission (protected gate message byte-identical) + `gateVocabulary` global guard/V112 clause/admitV112 + LONG->LONG step + Java `Plan.GATE_V112`. Exhaustiveness reviewed: only `PlanModel` matches `Op` exhaustively (all arms added); lane/check files emit or wildcard-match; `expandedEmissions` counts specific constructors only.

Parent Java replay (fact, `83ec610e8`, no execution): `PlanDecode` refuses `lreverse` on every other gate before early returns and admits v1.2 WORD vocab + `lreverse` under exact v1.12; `PlanVerify.requireV112` exact-gate + LONG->LONG; `PlanReplay` fixed `Long.reverse(J)J` (new `CD_LONG`/`J_J`, dsqrt precedent); `PlanBridge.validateBytes` gains v1.12 explicitly, message extended honestly; `PlanCollection.RETURN_GATES` verified unchanged (v1.12 refused by omission).

Active writers (5/6: Root + Muse148 + 3): (1) wide-v112 family, ONLY `native-hs/plan-word-bit-reverse-wide/` (18-op 32 + 16-op 64, 71-op refusal + 8/16 refusals preserved); (2) Java focused test, ONLY NEW `PlanWordReverseCheck.java`; (3) E2E, ONLY NEW `test_native_word_bit_reverse_wide_pipeline.py` + own fixtures dir (all transitive helpers bound). Next runnable: intake each delivery with review, then parent-owned focused Make hooks; assembled GHC/native/JAR qualification UNRUN pending fresh resources + existing scope. Old author branches preserved; no live handles existed for the wide author. No push/full-compat/goal-complete claim.

Intake (fact, `e165b1d5f`, source-only): family writer delivery reviewed coherent (18/16-op `lreverse` lowers, `admissionV12` re-gated to v1.12, validating projector, retired 71-op SWAR pinned as cap refusal, 8/16 refusals, new word64 fixture; only owned paths touched). Intaken as-is. Java focused test + E2E still authoring (2 writers active).

Intake (fact, `9dd2e51b7`, source-only, UNRUN): Java writer delivered ONLY NEW `PlanWordReverseCheck.java` (462 lines, independent BigInteger oracle + `Long.reverse` cross-check, per-gate decode/typed refusals incl. future gate, fixed-call opcode/owner/descriptor/count, 64/65 boundary, high-poison corpus). Reviewed coherent with the frozen contract; intaken as-is. E2E still authoring (1 writer active).

Intake (fact, `842bb9630` + hook `6e5b4ceb3`, source-only, UNRUN heavy): E2E writer delivered ONLY NEW `test_native_word_bit_reverse_wide_pipeline.py` (812 lines) + OWN `fixtures/native-bit-reverse-wide/{word32,word64}/Main.hs` — separate 32/64 NOINLINE programs, three-level transitive helper binding (`reused`/`reused.reused`/`reused.reused.reused` + runtime) with an explicit live-module regression test, independent math oracle, fail-before-children gating. 14/14 pure checks pass in-worktree (no children launched); heavy `test_Word32/64` NOT run. Parent hook `native-word-bit-reverse-wide-check-build` added (mirrored closure, `make -n` parses; Java check auto-globbed into `compiler-test-build-fast`, execution deferred to a heavy cohort). All 3 writers released; active Root + Muse148 only. Assembled GHC/native/JAR qualification UNRUN pending fresh resources + existing scope. No push/full-compat/goal-complete claim.

## H1/J1/J2/J3 delta fixes + regression writers (Muse149 integrator, 2026-10-20; source-only, UNRUN heavy, no push)

Review findings (all verified against code, complete-delta semantics): H1 — `checkGateOp` bit/shift arms omitted v1.12, so typed vocabulary admitted inherited `land`/`lushr` while raw decode refused them; J1 — `KNOWN_OPS` + bare-op switch omitted `lreverse`, failing every real v1.12 sidecar pre-gate; J2 — scalar whitelist omitted `GATE_V112`; J3 — bitwise/shift verify arms omitted it. Shared fix `374b4d040` (parent-owned, `diff --check` clean): bit/shift decode +V112 only (conv `L2I` excluded), `lreverse` in both schema paths (zero-operand), scalar whitelist +V112 (message extended honestly), bit/shift verify +V112 (terse messages per file convention). Untouched: FP/L2I/tail/frame, `PlanCollection.RETURN_GATES` (v1.12 refused by omission), l2i/i2l template checks (gate-neutral; canonical 32-plan carries `ldc_int 32` before `lushr`), protected Haskell gate message.

Regression writers (4/6: Root + Muse149 + 2 others; no live prior-author handles existed — single work-list check, no repeated probes; lineage preserved via author commits + branch retention): (1) wide roundtrip, ONLY `native-hs/plan-word-bit-reverse-wide/` — encode/decode roundtrip 32/64, inherited bits/shifts, 71-cap refusal; (2) Java bit/shift discrimination, ONLY `PlanWordReverseCheck.java` — v1.12 raw+typed positives, old-guard negatives. Next: intake with review, then assembled qualification stays UNRUN. Third writer slot held: harness queue shows no genuine ready seam (all adapter branches intaken, TODO scan clean) — concrete limitation, not idle capacity. No push/full-compat/goal-complete claim. R4/R3 notes carried: R4 helper PASS/route build stopped exit-15 UNRUN, cleanup terminal physical accepted, FINAL SEAL RED, no retry; R3 approval spent, second launch incomplete.

Intake (fact, `29f3715b4`, source-only, UNRUN): Java writer delivered the bit/shift discrimination extension (+85/-1, one file): v1.12 `land`/`lushr` decode + typed-verify positives, per-guard negatives preserving old-gate behavior. Reviewed coherent; intaken as-is. Wide roundtrip writer still authoring (3/6: Root + Muse149 + 1 other).

Intake (fact, `900f1af18`, source-only, UNRUN): roundtrip writer delivered in the owned Check only (+58/-1): `rawDecoded` (projector encode → parseJson → decodePlan → validatePlan), identical-code roundtrips for the 18-op 32 and 16-op 64 plans, inherited `lushr`/`land` validation under exact v1.12, re-pinned 71-op SWAR + 8/16 refusals. Reviewed coherent; intaken as-is. All writers released; active Root + Muse149 only (2/6). Assembled qualification (Haskell 32/64 family roundtrip + real Java class check, then fresh installed native FIRST + two copied JARs) stays UNRUN pending Root diagnosis, fresh resources, and the existing scope. No push/full-compat/goal-complete claim.
Intake (fact, `c129dc272`/`a0dea9ea3`/`39a5ac1e6`, source-only, UNRUN): two defects found by independent review are fixed and intaken. (A) The wide projector pinned closure/body result reps to `word` before the width dispatch, so genuine all-`word64` `bitReverse64#` workers refused while mixed-rep synthetic 64 documents wrongly projected; reps are now width-specific after the primop dispatch, the synthetic 64 document is all-`word64`, with a real full-64 edge-math positive plus word body/closure negatives (`c129dc272`, owned family paths only, 71-cap/8-16 refusals intact). (B) The 842-line E2E model still demanded retired 71/83-op SWAR plans with cap 96 and a `Word#->Word#` word64 fixture; remodeled to exact 18-op/32 + 16-op/64 fixed `lreverse`, cap 64, exact `Word64#->Word64#` + `W64#` observer, width-aware math oracle, TWO copied-JAR launches, bound transitive helpers (`a0dea9ea3`, owned E2E paths only). Intake correction (parent, disclosed): closure/body/link result reps and typed-doc refusal mutants are width-parametrized, otherwise the 64-bit heavy path would assert stale `word` shapes; 14/14 pure mock checks pass (`0.326s`). (N1, parent-owned) `PlanRoute.classifyWorkerDoc` admits the wide projector, `-i plan-word-bit-reverse-wide` added to every closure compiling `PlanRoute`, new `native-hs/plan-word-bit-reverse-wide-route/` check pins 18/16-op admission, 32-only `lushr`, wrong-primop/rep refusals and sibling clz admission with a dedicated `native-word-bit-reverse-wide-route-check-build` target (`39a5ac1e6`; `PlanCollection.RETURN_GATES` unchanged, `make -n` clean). SDK Luna Java fix (`PlanWordReverseCheck.java` only) still Root-owned, not intaken here. All writers released; active Root + Muse only (2/6). Assembled NEW-milestone qualification — true pinned 64+32 dispatch, actual Haskell focused checks, actual Java `Long.reverse` class checks, fresh installed compile + two copied JARs — stays UNRUN pending Root's first V112 qualification run with fresh dynamic admission. No push/full-compat/goal-complete claim.

## FIRST V112 native CLI build scope adopted (Muse161 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

Scope/order record for the first current V112 native CLI executable construction. Source: fixed `b8f7356ff` cohort ONLY (159 inputs / 158 Hs / 2380233 bytes, staged immutable at `/private/tmp/jvm-ghc-native-v112-cli-source-20261020-a`; every Git blob/SHA/size/readonly Root-verified) — this EXCLUDES all later Char integration, which stays integrated-separately and UNQUALIFIED; no silent source switch. Accepted HOST bootstrap `fddf91` GHC 9.8.4; pinned frontend / native oracle 9.14, base 4.22, Java 25 unchanged. One `native-jar-build` phase, max 420s, inside NEW default 600 total / 510 work / 90 cleanup, CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL physical / no-out 120 / query 5 + cleanup 1 / one heavy; no cache, no automatic retry, no install / target frontend / native oracle / JVM / JAR in THIS operation (next functional follow-ons). Actual scope ONLY build plus binary binding/cleanup; helper/route/frontend/oracle/JVM/JAR/install all UNRUN. No source or compatibility claim from binary presence. Genuinely new first V112 executable source qualification: R6 scope explicitly excluded CLI/install and all R6/R8 helper-600 is EXHAUSTED/CLOSED; R2/R3/remote4/prune/S1 caps/failures unchanged, no reset/borrow/retry/cap raise. R5 Java 54/254 accepted evidence carries exact unchanged; no Java rebuild, no repeated broad/helper suites. Root may narrow its self-imposed local qualification hold ONLY for this exact operation after committed scope + reviewed exact source/controls + NEW complete dynamic host/marginal-swap/disk/ownership/FREE-lease admission with adequate deadlines/cleanup. Old full-ps timeout cause UNKNOWN; idle paired probe is not stability proof. Same unknown-STOP guard preserved: any census/resource failure stops and is investigated, no retry loop. Within authorized BUILD/normal caps; no new goal/approval packet/framework. Next functional result: actual current install + source-to-standalone-JAR wide32/64 acceptance. No Goals 29/30 completion claim. Root performs final binding and actual GO (READYGO=false, scope-adoption=false until then).

## Install + wide32/64 acceptance scope adopted (Muse163 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

Scope/order record for actual maintained install + wide32/64 native-FIRST/JAR acceptance. Prefix staging READY at `/private/tmp/jvm-ghc-native-v112-install-prep-20261020-a` (prefix subdir; `preparation-receipt.json` 658 source/dest bindings, 257646939 bytes, 207 boot docs, no symlinks; SDK RO source-clean). Relocated pinned frontend SHA `830f1a5c…9bee4a9d0ce63e`, new index `4592d704…f21c6b8`. Original provenance + old validation receipt `8cfaa4c3` preserved historical/STALE; old R2 whole-prefix RESOURCE_FAIL is NOT blanket qualification. No new semantic validation is claimed: nativeSourceToJar does NOT consult the Python validation receipt or revalidate boot index docs; nativeFullValidation covers fresh Main/sibling JSTG ONLY. All 658 staging bindings independently verified (source/dest SHA, mode, size, nonsymlink); all 207 doc bytes, seven validator files, frontend SHA `830f1a5c` and pinned interpreter/jsonschema closure match protected receipt `8cfaa4c3`. Root ran maintained read-only `demo_bootlib_index.py` reuse against the ORIGINAL protected index with current staged frontend + validator home + interpreter/deps: EXIT0, stdout exactly `receipt: FRESH (207 docs)`, empty err (controls: `inherited-boot-evidence.json`, `inherited-boot-reuse.stdout/stderr`); current doc rows == old 207 and profile equal except frontend path. The protected receipt's prior semantic 207-doc pass is thus carried by exact relevant bytes/tool bindings — fresh binding verification of unchanged accepted historical evidence, NOT a new validation run (no original minting runlog found). The relocated index `4592d704` path differs, so its copied receipt stays STALE and unusable for direct current-index reuse; no editing/migrating/spoofing the historical receipt, no new-receipt/boot-FullValidation/production-validation claim. Current wide acceptance stays narrow; the current normal driver's boot-validation obligation is explicitly OUTSTANDING (identify the standing criterion explicitly if it genuinely requires new semantic validation, rather than declaring obligations clear). Actual R5 compiler `9bede506` / RTS `e4c7b973` / validator `d4bdb466` + licenses/native assets used; no old compiler jar, no rebuild. Native binary: `/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-native-v112-cli-build-20261020-hdg0o1e2/build/native-cli/bin/jvm-unknown-java25-ghc-native`; supervisor stage root/tools/supervisor. Acceptance source: detached immutable `/private/tmp/jvm-ghc-v112-acceptance-source-20261020-b8f` at b8f compiler/test closure PLUS the accepted test-only gate-attribution delta (`44f340c59`) explicitly bound; excludes Char/literal source. Existing `install-native-cli` with `PREFIX=.../prefix`, `NATIVE_CMD_NAME=jvm-unknown-java25-ghc`, `NATIVE_JAR_BIN` + `SUPERVISOR_BIN` as above; then existing `native-word-bit-reverse-wide-pipeline-check` `test_Word32` + `test_Word64` (47 obs each, pinned native GHC 9.14 -O1 FIRST + math, exact v1.12 18/16 ops, actual compiler entry/receipt/class, TWO copied-JAR launches each, stdout/empty-err/process/cleanup). No skipped case as PASS. Bounds: root default 600 / 510 work / 90 cleanup / phase 390, CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL physical / no-out 120 / query 5 + cleanup 1 / one heavy / zero automatic retry; original build scope closed, unused not credit, no cap raise/old credit/helper retry. Strict controller algorithms reused with changed command/path bindings + fresh host/ownership/FREE-lease admission. No Java/native compiler rebuild, no repeated passed broad/helper suite. No packet/framework/new approval. Root executes after independent staging verification; Muse performs no heavy/GHC/JVM/native-oracle/javap/SSH and touches no new prefix, Root controls/leases, old qualified roots, or owned source snapshots.

## Boot large-document validator dependency (Muse166 contract note, 2026-10-20; research, no code, no push)

Production boot validation is blocked pending a bounded large-document validator contract/representation decision — NOT a cap raise. Facts: retained boot corpus is 207 docs / 89,417,719 bytes; 19 documents exceed 1MiB (largest: GHC.Internal.Classes 12,426,420B, Types 11,866,709B, Data.Data 4,652,056B). Exact native hard bounds (code-evident, unchanged): canonical preflight text ≤ 1048576 bytes, token/comma fuel 65536, depth ≤ 256 open containers (`CanonicalValidate`); schema `DocumentBounds` phase plus string values ≤ 1048576 chars with no surrogates (`SchemaValidate`); AST decode ≤ 65537 JVal nodes with decoded key/string chars ≤ 1048576 (`Jstg.Ast`). Current `BootValidation` therefore cannot qualify all 207 docs under any caller cap — the pipeline hard preflight refuses first. Do not raise hard bounds, reinterpret `Uncovered` as PASS, or claim boot validation complete. The 19 large docs need a concrete contract (streaming/chunked validation, higher-bounded representation with measured budgets, or a documented exclusion with criterion reference) before production integration; instrument before optimizing, no parser/perf rewrite from intuition. This does NOT block narrow b8f source/JAR acceptance, which rides the bound historical 207 receipt. Technical criteria unchanged. Check + fixtures under `native-hs/boot-validation/` reserved to SDK Luna (positive argv path + safe scratch); parent keeps `BootValidation.hs`/shared paths.

## Proposal: Java ValidatorCli as supervised large-doc backend (Muse167 research, 2026-10-20; no code, no push)

Genuine current-API seam found (read-only inspection, no execution). The pinned Java validator library already exists and passed R5: `Validator.validate(bytes)` in-process API plus compiler-owned `ValidatorCli --deadline-ms D doc...` (TSV `VALID`/`REFUSED` per doc, exit 0/refused/usage), built pure-JDK via `validator-build-fast`; no Python, no receipts, input bytes snapshotted. Caps cover the corpus: `MAX_DOC_BYTES` 64MiB (largest boot doc 12.4MB), iterative reader, `Depth.MAX_DEPTH` 100000 on a bounded-stack thread, per-document deadline + supervisor watchdog. Coverage claimed: V1.3 bundle gate, V1.1 canonical, V1.2 keys/versions, structure vs bound contract, sections 2-9 semantics. Proposed contract (NOT implemented): envelope dispatch, not fallback — docs within the native 1MiB envelope stay on native `FullValidation`; docs above it go to supervised `ValidatorCli` (owned process, TSV parsed to `BootSemantic` path/stage); a native verdict is never overridden by Java, and Java is never consulted when native passes or fails within envelope. Open before any use: (a) contract-version alignment (Java tracks `jstg-v2.schema.json` SHA `28acda…`; native handles 2.0/2.1/2.2-draft); (b) validator-jar path binding inside the native sandbox; (c) TSV/deadline plumbing in Haskell (parent-owned `SourceToJar`/shared paths only); (d) Java↔native verdict parity differential by Root. Retains the Java helper as intermediate per Goal29 direction; Goal30 native-only path waits. If alignment fails, keep the 19-doc dependency explicit instead of rewriting the parser. Narrow b8f acceptance unaffected either way.

## One fresh install/acceptance continuation after the expired setup window (proposed; not adopted)

The 600-second original window (03:51:06.286698Z to 04:01:06.286698Z) is CLOSED for new work. Its actual failed installation and cleanup consumed 21.657122 seconds; waiting and preparation consumed the remaining reserved wall window. The attempted manual1 GO scripts failed before admission (a prepared-delta filename typo, then the minimum-time guard); no GO claim, lease, installer, compiler or test child was created by either. Preserve those failures and the original absolute deadline; do not reinterpret the remaining window as credit.

Permit ONE fresh window of at most 600 seconds, including 90 seconds cleanup, for the already-diagnosed manual infrastructure retry: existing install-native-cli and the two maintained Word32/Word64 native-FIRST/copied-JAR cases only. This explicitly increases this install/acceptance cohort's cumulative reserved wall allowance from 600 to 1200 seconds; it is not a silent reset. The single project-default infrastructure retry remains 1/1 and is spent only on actual admission; no automatic retry or further continuation follows. Preserve all earlier failures and count all original/diagnostic physical capture bytes within the unchanged aggregate 32 MiB cap. Fresh ownership/lease/host/resource admission is mandatory.

The correction is only the exact process-exec permission for the already-passed b8f native CLI source binary in the installation sandbox. The focused exact-CWD before/after read-and-execute probe returned 0/1 before and 0/0 after, with empty stderr and no native program execution. Compilation uses the read-only installed prefix. Reuse the passed b8f compiler binary, R5 Java artifacts, accepted test-attribution delta and exactly bound historical boot evidence; no rebuild, repeated broad suite, new receipt, weakened oracle or compatibility claim. Preserve CPU60/tree4GiB/24 processes/4 cores/no-output120/query5+cleanup1, default work510/cleanup90, source/native/JAR acceptance and cleanup meaning. No push. Adoption requires the operator's approval of this precise additional wall allowance before Root GO.

ADOPTED (Muse169, 2026-10-20; approval arrived, no execution by Muse): operator answer "Approve one fresh window" to async question `call_ec3e01d7af234785856bbc85e5bc4b0d`, durable record `native-v112-fresh-window-operator-answer.json` SHA `2268d033…549bb2`; proposal diff `native-v112-install-one-fresh-acceptance-window.diff` SHA `61564ebb…491f6ea3a`. One fresh max 600 (510 work / 90 cleanup), cumulative reserved 600→1200, manual retry 1/1, all old capture within 32MiB, no further retry. No other criteria/caps/goal-completion change.

Fixture-capture binding assumption (recorded beside adoption, not a budget change): all 3 existing `is_link_artifact` classifiers now bind the actual native Haskell driver fresh work `word-clz16-installed-[a-z0-9_]{8}/program.jar.stage`, `ghcjvm-assemble[0-9]+`, `hs/.../*.link.json` — replacing the old `int-nontail/Main.jar.stage` fixture path. Source test output = work `installed/program.jar`; native `JarMain388` calls Haskell `SourceToJar` auto; fresh `StageDir515` uses `.stage`; fresh work empty guarantees unsuffixed; `JavaDriverPipeline.staging-*` is NOT this candidate. Same original artifact/log distinction; ownership/canonical/regular/nonsymlink proofs retained; all other logs JSON counted; 32MiB unchanged. Six bounded failing-first/positive/wrong-path/symlink controls PASS. Root full changed-delta + SDK RO source CLEAN; reviewer withdrew the wrong Java-route finding. Explicit assumption recorded before GO. No oracle/cap weakening, no protected-expectation changes.

## ValidatorCli contract assessment + helper interface (Muse168, 2026-10-20; read-only assessment, no execution)

Assessment (all code-evident): (1) Versions 2.0/2.1/2.2-draft accepted by both engines; Java schema compiled into `JstgSchema.java`, pinned by `SCHEMA_SHA256`, no schema file to bind at call time. (2) Contract bound per invocation via `--version` line (engine/version/schema-id/sha). (3) TSV fully escaped (`\` TAB LF CR), exactly one line per doc in argv order, first finding only (rule/path/msg); absolute paths enforced (`CLI-ARGS` refusal otherwise). (4) Deadline checked pre- and post-doc with `TIMEOUT` findings; watchdog self-`exit(1)` after deadline+10s grace — exit 1 is ambiguous with refusal, disambiguated by parsing the `TIMEOUT` line; supervisor kill stays outer bound; Haskell side must enforce its own tighter timeout. (5) R5 validator-jar path binding stays Root-owned open item (`validator-build-fast` output; no Haskell caller exists anywhere). Agreed SMALL helper interface (no consumers yet, no process spawning — that stays future parent-owned `SourceToJar` work): `CliContract` record (java path, deadline, expected engine/version/schema-id/sha) + `pinnedContract` constant; `buildArgv` (absolute-path gate, exact flag order); `parseVersionLine` (pins schema hash or refuses); `parseResultLine` (strict 2-/5-field TSV with unescaping, first-finding rule carried); `interpretExit` (0/1/2/unexpected with `TIMEOUT`-line disambiguation to a distinct `ExitTimeout`; empty or contradictory output is `ExitNoEvidence`, never a verdict — exit 1 with only valid rows is `ExitNoEvidence` too); `aggregateResults` (exact one-to-one ordered path coverage before any PASS, refusing missing/duplicate/reordered/unexpected rows). Launch interface agreed and implemented pure-only (`BootValidatorLaunch`: `LaunchSpec` with caller-bound java/heap/classpath, pinned `ghcjvm.compiler.driver.ValidatorCli`, exact argv sharing contract admission, unix `:` separator, no hardcoded historical paths); R5 jar path binding stays Root-owned. No spawning, no consumer, no qualification claim. Findings map to `BootSemantic` path/rule only at a future consumer; native in-envelope verdicts stay authoritative and Java is never tried after a native failure. All-boot-Java vs byte-envelope dispatch stays an explicit open choice; native final direction and outstanding independent oracles unchanged.

Bounded risks (SDK fresh read-only assessment, recorded without delaying adoption): Java 64MiB is PER-DOC, not aggregate/heap — staged corpus is 89,417,719B total with largest doc 12,426,420B (a reviewer's 17.39/47.02MB figures were a different input; do not carry them); `JavaCanonical.decode` materializes boxed offset/codepoint lists then arrays plus `Validator` byte clones, so heap fit and deadline behavior are UNKNOWN. Native depth 256 vs Java 100000 are different resource-admission envelopes, and stage order differs — no equal-verdict/first-refusal claim without controls. Explicit all-boot-Java CURRENT INTERMEDIATE route is safer than an ambiguous resource-byte split or fallback; immutable bounded snapshots with pre/post hashes required (CLI TSV emits no evidence digest); exact ordered TSV plus escaped paths/status/deadline outputs. Goal29 native-equivalent validation and Goal30 stay UNSATISFIED; the interim Java helper is not final completion. No native-failed/`Uncovered` override, no Python wrapper.

## Manual infra retry in same window after install denial (Muse165 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

First install attempt actual37984 failed in 0.504s BEFORE copy/compiler/Haskell: Make `test -x` denied the passed source binary despite mode 755 and outside `X_OK` true — sandbox had literal file READ but missing process-exec on the passed native binary. Exact-CWD bounded shell diagnostic proves old read/exec 0/1 and corrected literal exec 0/0, empty err, nothing native executed (`diagnosed-permission/permission-diagnostic.json`). First cleanup `8500aabb…48c9bc05b8e4eae` CLOSED/FREE with 2056 bindings, no drift/survivors/scratch, within hard. Current native/JAR cases UNRUN; old failure immutable. ONE diagnosed MANUAL infrastructure retry is adopted within project DEFAULT/HARDCAP1 (RESOURCE-BUDGETS; routine tested setup fix in BUILD, no cap increase): initial retry cap 0 becomes 1 MANUAL ONLY, no auto-loop. SAME ORIGINAL 600 window from 03:51:06.286698Z, work cut 03:59:36.286698Z, hard end 04:01:06.286698Z, 90 cleanup; no reset/extension/new 600/unused-old-scope credit — prep/wait consumes original wall. Prior 22 charged. All original 38 physical capture files including diagnostics retained and counted within the SAME 32MiB; RSS 4GiB / 24 proc / CPU60 / 4 cores / no-out 120 / query 5+1 unchanged. Only change: corrected exact literal exec grant for the passed source binary in INSTALL build.sb; compiler.sb stays prefix-READONLY with no `.new`/original-B exec required. Passed b8f + R5 artifacts, accepted `44f340c59` test delta and 207-bound historical semantic receipt carry; no rebuild/repeated suite. Install + wide32/64 selectors, native FIRST, two JARs each and acceptance meaning unchanged. Fresh complete host/ownership/FREE-lease admission + binding checks; Root GO one manual retry, no further retry after it. If remaining work time is inadequate at actual admission, DO NOT run — authorization does not extend deadline. Continuation prepared at `jvm-ghc-native-v112-installed-wide-manual1-20261020-rbx8mgc3`, changed control `c5e574be…`, SDK RO reviewing. Old failed scope + cleanup state stay historical, no qualification claim. No packet/approval cycle/new framework.

## FIRST literal-family source check adopted (Muse176 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

Adopted under standing BUILD authorization for routine focused checks (no new approval, no cap raise): FIRST strict GHC compilation + pure checker run of the genuinely new sized-int literal family (Int8/16/32 plus/sub/times literal lanes), which the CLOSED R6/R8 six-target cohort (wide32/64 + generic bit-reverse + typed route) never contained. Exact assembled source at adoption: LIVE `4aec4ea34` `native-hs/plan-sized-int-arithmetic-literal/SizedIntArithmeticLiteral.hs` + `SizedIntArithmeticLiteralCheck.hs` (fixtures/E2E are evidence, not compiled inputs). Targets: existing `native-sized-int-arithmetic-literal-check-build` + the built check binary's pure legs. NEW default envelope (not a reinterpretation of spent caps): 600 total / 510 work / 90 cleanup, 420 per phase, CPU60, tree 4GiB RSS, 24 proc, 4 core, 32MiB physical, no-output 120, query 5+1, single heavy, fresh dynamic admission, no automatic retry. No old-helper/R6/R8 rerun, no cache credit, no CLI/install/frontend/native-oracle/JVM/JAR; all spent caps unchanged. Source qualification only, not native/JVM acceptance. Root freezes/binds/GOs after scope+control review; Muse runs no heavy. No GLOBAL acceptance-ordering question identified: the R6/R8 closure covers its six named targets only, and no goal text found bans later routine checks on new source.

## AMENDMENT: corrected-source Int-literal qualification after proven repro (Muse179 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

Attempt actual35897 (manual DEFAULT1 within the ORIGINAL window) COMPILED 10 modules including the literal projector but FAILED the check Main at `SizedIntArithmeticLiteralCheck.hs:149:48` (GHC-58481 parse error, extra `)` in the inline extra-formal fixture) after 14.83s/RSS 242663424, no resource STOP; checker/oracle/JVM/JAR UNRUN; terminal CLOSED/FREE within the ORIGINAL hard end; manual infra-1 SPENT; old failure immutable; original window EXPIRED, no replay. The proven compiler repro is a product source defect, and the retained author fixed it (`9e096ee0…`, intaken author-preserving as `7a2ea5917` -- named `extraFormalDocument`, byte-identical refusal, balanced).

ONE SMALL corrected-source qualification is adopted under standing BUILD for routine corrected-slice checks, with the RESOURCE-BUDGETS hard-cap rule satisfied by THIS committed revision before any run (no operator packet inferred; the only approval-gated wall item found is install 90b85, still PENDING -- and if a CURRENT specific operator instruction requiring approval for this precise increase is later quoted, execution waits for it): cumulative RESERVED 600 -> 780 (old 600 fully charged, CLOSED, no credit); ONE fresh 180 seconds total = 90 work + 90 cleanup, after fresh admission and NOT before the old 05:42:04 hard end; strict source build phase <= 60, check binary <= 20 only if remaining time fits; ZERO additional infrastructure-retry allowance (explicit, no silent reset). CPU60 / tree 4GiB RSS / 24 proc / 4 core / 32MiB physical all OLD+NEW, no-output 120, query 5+1, one heavy, unknown-STOP and all invariants unchanged. EXACT same forty-file family closure at LIVE `7a2ea5917` (1259 sources + 9e IntCheck fix); no later Word/consumer modules, no CLI/install/frontend/oracle/JVM/JAR/cache. Passed unchanged source evidence and bindings are reused; no new numeric runtime primop or compatibility claim. Root freezes/binds/reviews the fresh owned controller and executes ONCE only after this committed revision; Muse runs no heavy. No new goal, approval packet, or framework.

## AMENDMENT: ONE manual default retry within the ORIGINAL literal-check window (Muse177 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

First attempt actual6200 FAILED PRE-CHILD: fresh admission 05:32:04.610663Z (free 33, disk 50GB), then the FIRST guard memory_pressure-Q timed out at 3s BEFORE make/GHC/checker Popen -- no product execution, no results, cause UNKNOWN (original sealer wrongly asserted nonempty worker-query records for NO workload; original failure preserved). Narrow cleanup `962f3c8…` (no start/outputs/RSS/counters + actual complete/reaped-closed admission + old/fresh terminal queries) executed CLEAN actual76492 EXIT0/FREE 05:34:10.996487Z (`b11c91cc…`, 1257 bindings no drift, 1 id/1 group absent, scratch empty, within original hard end 05:42:04.610663Z). One bounded diagnostic (Q 0.01267s / vm 0.00961s / EXIT0) is NOT stability or root-cause proof.

ONE MANUAL DEFAULT1 retry for the SAME source check is adopted within the ORIGINAL window under BUILD/project infra-retry-1 (explicit bounded revision, not an automatic repeat; no new 600, no cap raise, no approval packet): cumulative 600 RESERVED from ORIGINAL start 05:32:04.610663Z, work cut 05:40:34.610663Z, hard end 05:42:04.610663Z including 90 cleanup; all prep/wait charged against original time. Remaining work is the first compile phase ONLY, capped at min(420, remaining-work-minus-safety-margin), then check-30 only if it fits, else UNRUN. Retry 1/1 spent on admission; fresh complete host/lease/census required; unknown-STOP/caps query discipline unchanged (3 host / 5 census); old failure preserved; all old+new physical captures within 32MiB. Control reuses exact `1259`/`4aec` family 40 files, no cache, no later consumer/Word16 source; tests unchanged. No source/compiler-bug claim, no silent timeout increase. If original remaining time is inadequate, DO NOT GO and do NOT extend. R6/R8 stay closed; 90b85 install-extra stays pending/unadopted. Root prepares the reviewed fresh owned control; Root GO; Muse runs no heavy.

## RESULT: corrected Int-literal check PASSED (Muse182 recorder, 2026-10-20; record only, no rerun, no push)

Actual10323 EXIT0 on the exact 40 sources at `7a2ea5917` (9e fix included): strict GHC9.8.4 HOST build PASS 18.0548535s/RSS361824256/max8; checker 1030/1030 PASS 2.13840467s/RSS11780096/max1/empty-stderr 0. Admission 05:49:05.550454Z, FREE 05:49:40.247159Z (34.696705s); terminal `2e298e3f…`; 1338 hashes + 121 capture sizes exact, no drift/survivors/scratch/query-fail, physical 5916374/33554432; verification `CLIcoord/native-int-literal-corrected-pass-verification.json` SHA `2971f3bc…`. Target GHC9.14/native differential/JVM/JAR/install remain UNRUN; no new overall JVM primop count. Old host-query+parse failures preserved; old 780/infra1 CLOSED with no unused-time credit. FIRST functional source milestone for the Int8/16/32 literal family.

## SCOPE: FIRST Word8/16/32 literal-family strict build+checker (Muse182 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

Adopted under existing BUILD authorization for routine focused checks (no new approval, no cap raise): FIRST strict GHC compilation + checker run of the distinct Word8/16/32 literal family on the fixed current integrated closure (`761b67dc4` sources + `78c37edbf` wiring/USAGE) via the existing `native-sized-word-arithmetic-literal-check-build` target plus its check binary legs. Not a closed R6/R8 six-target helper rerun, not an Int-budget reset. ONE default-small envelope: 180 total = 90 work + 90 cleanup, build <= 60, check <= 20 only if remaining time fits; CPU60 / tree 4GiB RSS / 24 proc / 4 core / 32MiB physical, no-output 120, query 5+1, fresh dynamic admission, FREE lease, zero automatic/infrastructure retry. No CLI/install/frontend/native-oracle/JVM/JAR/old-helper, no repeated Java suite. Root freezes the exact source, carries unchanged controls, binds/reviews, and executes the one heavy; Muse runs no heavy. Old cohorts and install 90b85 (still PENDING) preserved. No new goal, approval packet, or framework.

## AMENDMENT: corrected-source Word-literal qualification after proven repro (Muse183 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

First Word attempt actual27745 TERMINAL SOURCE-COMPILE-FAIL, not a resource stop: strict GHC compiled 11 modules including projector/Word8/Word1632, then Main Check `494:83` malformed nested JVal `)` after 8.72s/RSS241745920/max6; no checker/native/JVM/JAR. Terminal CLOSED/FREE 06:03:27 (`6ace3c0c…`), 1265 bindings + 35 capture sizes exact, no drift/survivors/scratch/query-fail, within 06:06:16 hard; physical 1547800/33554432; verification `CLIcoord/native-word-literal-first-compile-failure-verification.json` SHA `e2ae591a…`. Original 180 window CLOSED; no old-time credit, no replay. The proven repro is a product source defect of the same nested-fixture error class as Int (Word `wordSizedDoc` duplicated deep entry; Word16/32 var-var `alter` surgery); the retained author diagnosed whole-family and fixed it (`1c3cf549…`, intaken author-preserving as `1debe3641` -- shared `wordSizedFormal`/`wordSizedEntry`, all arities routed through it, assertions/oracles/refusals preserved; no blind single-paren loop).

ONE SMALL corrected-source Word qualification is adopted under existing BUILD + the RESOURCE-BUDGETS committed-revision rule (same treatment as the Int correction; no automatic approval packet): explicit cumulative RESERVED 180 -> 360 (old 180 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup; strict source build phase <= 60, check binary <= 20 only if remaining time fits; ZERO additional infrastructure-retry allowance. CPU60 / tree 4GiB RSS / 24 proc / 4 core / 32MiB physical all OLD+NEW, no-output 120, query 5+1, single heavy, unknown-STOP unchanged. EXACT earlier 78c 44-file source closure plus ONLY the corrected WordCheck 1c3; no unrelated newer product modules, no CLI/install/frontend/oracle/JVM/JAR. Changed product source, no old-cap reset; all failed bytes retained. Root binds the exact source and runs once after review/adoption/fresh admission; Muse runs no heavy. Install 90b85 stays explicitly approval-gated/PENDING and is NOT folded in. No new goal or framework.

## AMENDMENT: second corrected-source Word qualification after warning repro (Muse184 integrator, 2026-10-20; prose-only, UNRUN heavy, no push)

Corrected Word attempt actual4974 TERMINAL on a strict WARNING, not resources: all parsing and typechecking now complete (projector/deps compiled), and GHC emits ONLY -Wunused-top-binds for the old unused `global` alias at WordCheck50; Main -Werror stops the build after 5.52s/RSS249577472/max6 with no resource STOP. Terminal CLOSED/FREE 06:13:27 (`121e0bb8…`); 1301 bindings no drift, 27 ids / 3 groups; within 06:16:20 hard. Checker/native/JVM/JAR UNRUN; prior 360 charged/closed. The repro is again product source (latent behind the prior parse error; whole-Main warning collection reports no other issue); the retained author removed ONLY the alias (`af061df2…`, intaken author-preserving as `af50ec2aa`; `globalFor` and every test/oracle preserved). -Wall/-Werror NOT weakened.

ONE SMALL second corrected-source Word qualification is adopted under existing BUILD + the RESOURCE-BUDGETS committed-revision rule (no automatic approval packet): explicit cumulative RESERVED 360 -> 540 (old 360 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup; strict source build phase <= 60, check binary <= 20 only if remaining time fits; ZERO additional infrastructure-retry allowance. CPU60 / tree 4GiB RSS / 24 proc / 4 core / 32MiB physical all OLD+NEW, no-output 120, query 5+1, single heavy, unknown-STOP unchanged. EXACT original 78c 44-file closure plus final WordCheck blob af061 (includes reviewed 1c3 builder fix); no other new product module, no CLI/install/frontend/native-oracle/JVM/JAR, no old R6/R8 or Int rerun. Committed revision before run; no automatic retry. Root final-binds, reviews fresh owned controls, and runs once after fresh admission; Muse runs no heavy. Both failures preserved. Install 90b85 stays explicitly pending/approval-gated, not folded in. No new goal or framework.
FIRST NEW small assembled consumer+policy batch is adopted under existing BUILD as a routine first-new slice (no approval packet, no cap raise): exact current committed Run/Sandbox/Policy modules (incl sandboxPlan/sandboxedArgv fix + new pure legs) + SourceToJar boot-Java integration (BootJavaValidation gate, runSourceToJarBootJava entry, JarBootJava) + SDK Java-readonly regression + carried R5 JDK/jars. NEW 180 = 90 work + 90 cleanup; strict build phases <= 60, check binaries <= 20, actual Java regression <= 20 if work remains; CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL physical / no-out 120 / query 5+1 / one heavy / zero retry. No 207-all-boot run, no CLI install, no native oracle/JAR, no old R6/R8/Int/Word rerun. Word 59696 pre-admission STOP preserved with no replay and no silent scope change. Root final-binds the exact scope commit and runs once after fresh admission; Muse runs no heavy. 90b85 install still approval-PENDING; frozen wide 0/2 unchanged.
ONE concise corrected-SOURCE batch revision is adopted before the next GO (routine changed-source BUILD within a committed cap revision, no operator packet): explicit cumulative RESERVED 180 -> 360 (old 180 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero extra infra; build phases <= 60, check binaries <= 20, actual Java regression <= 20; CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW physical / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. Exact first-23-source closure at tip `6d8c3e94e` plus ONLY the corrected PolicyFile (`eb0c0d7`), Snapshot (onException/openFd-creat), RunCheck writer-mode leg, and the Run no-caller doc correction (the Run/Sandbox/Policy checks compile whole, sandbox legs included). Excluded from this tiny batch: the SourceToJar/InstalledResources/SourceToJarCheck/InstalledResourcesCheck changes. Same SDK `ad255` actual-Java regression and carried R5 JDK/jars. Nothing here claims the excluded code passed; its qualification is owed separately. Root runs the 3 independent Java OS probes FIRST on carried R5 artifacts (no Haskell dependency), then the 3 strict host checks in the one leased window, recording per-component results separately. No full-207/CLI-install/native-oracle/JAR/old-R6R8/Int/Word rerun.
ONE tested setup-fix revision is adopted after actual19020 ended SETUP-SKIP (controller env sanitizer stripped all 4 task vars; 0.187s trusted-test SKIP, zero JVM/builds, CLEAN/FREE terminal; bounded pinned-Python equality probe PASS 4/4 confirmed the argv/env diagnosis, no Java): explicit manual INFRA 0 -> 1 (project default hardcap 1), cumulative RESERVED 360 -> 540 (old 360 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup. Same 3-Java-FIRST + 3-HOST suites with independent per-component results, exact corrected-23-source closure at `5b72c3996`, same SDK `ad255` regression and carried R5 JDK/jars; CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. Prior window expired, no reset/credit, no further retry. No source/test/oracle/sanitizer weakening, no passed-broad-Java rebuild, no 207/SourceToJar/CLI-install/JAR/native-oracle/old-R6R8/Int/Word rerun. No operator packet for one project-default tested BUILD setup fix; old install 90b85 stays explicit operator-PENDING, not folded in. Root re-preps owned controls with argv-injection + manual budget bindings only, then executes once after fresh dynamic admission.
ONE corrected-source HOST-ONLY reservation follows actual51772 (REAL JAVA PASS carried: 1 unittest, 3 pinned invocations, 1.682s, receipt `ee303d90`; then strict Run build FAIL at the decoder upper-bound application, 9 modules in, no Java rerun): cumulative RESERVED 540 -> 720 (old 540 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero additional INFRA. Same exact-23-source closure plus the decoder fix below, 3 HOST build/checks only, no Java/broad/207/CLI/JAR rerun; CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. This is a new corrected-source check, no infrastructure replay/credit. Routine BUILD, no operator packet. Old 90b85 install approval still PENDING, distinct. RunCheck leg count for the control assertion is now 47 pure + 12 IO = 59 (6 new decoder edge legs).
ONE concise cumulative corrected-SOURCE reservation follows actual95078 (corrected HOST build FAIL on the unused `contract` argument in `interpretValidation`, 3.5s in, strict flags intact; decoder type errors fixed; other 2 builds and all checks UNRUN; Java 3 PASS carried, no Java rerun): cumulative RESERVED 720 -> 900 (old 720 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero additional INFRA. Exact 23-source closure at `5b72c3996` plus ONLY `1d373f5a3` (decoder fix), `e73040930` (strict Left), `4fa4165e3` (adapter margin), and the `_contract` warning fix below; HOST Run/Sandbox/Policy 3 strict builds + checks only, no Java/broad/207/SourceToJar/CLI/JAR rerun (SourceToJar `4fa4165e3` correction outside HOST closure, separate qual owed). RunCheck leg count for the control assertion is now 52 pure + 12 IO = 64 (5 new adapter legs, counted from actual source). CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. Manual INFRA 1 spent, no additional retry. Routine BUILD, no operator packet. Old install 90b85 approval still PENDING, distinct.
ONE concise committed cumulative corrected-SOURCE reservation follows actual35176 (Run production module compiled clean; test module failed ONLY 2 ambiguous-`Eq` `Left` types at RunCheck 237/240, fixture/setup annotation owed, strict flags intact; other 2 builds and all checks UNRUN; Java 3 PASS carried, no Java rerun): cumulative RESERVED 900 -> 1080 (old 900 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero additional INFRA. Exact same e17 HOST 23-source closure plus ONLY the typed fixture correction below; 3 HOST strict builds + checks (64 + 11 + 6 legs), no 207/SourceToJar/CLI/JAR/old-frozen rerun. CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. Manual INFRA 1 spent, no extra. No operator packet; old 90b85 approval distinct PENDING.
ONE explicit manual-INFRA goal revision follows actual31716 PRE-ADMISSION TIMING STOP (Root launched 07:29:06.454Z before inherited not_before 07:29:55.953899Z; controller correctly held the prior phase unclosed — avoidable scheduling mistake, zero compiler/guest/lease, no product verdict; time guard kept, no weakening): explicit manual INFRA 1 -> 2 (MAX, no further infra retry), cumulative RESERVED 1080 -> 1260 (old 1080 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup. Same EXACT 23-source closure at `07fe46767`, no source/test/oracle/control semantics change except budget/owned paths. Fresh dynamic admission only after not_before 07:29:55.953899Z elapsed. 3 HOST strict builds + checks (64 + 11 + 6), no Java rerun (3 PASS carried); CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. Tested timing-only relaunch, not old 90b85 install approval. No operator packet per resource policy, only this committed revision; old 90b85 explicit operator-PENDING separate. All previous fails and Java 3 PASS carry preserved.
ONE concise corrected-SOURCE reservation follows actual3474 PARTIAL (Run strict build NOW PASS 5.887s, binary SHA `ebef2fc5…f3e7` carried — do NOT rebuild it next; SandboxCheck.hs:33 `-Werror=x-partial` on `tail` over the known-nonempty tool vector; Policy build and all 3 check executions UNRUN): cumulative RESERVED 1260 -> 1440 (old 1260 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero additional INFRA. Exact same 23-source closure at `07fe46767` plus ONLY this `tail` -> `drop 1` fixture fix. Build ONLY Sandbox + Policy, then execute all 3 checks (64 + 11 + 6), reusing the hash-bound Run binary/source/tool/flags. No Java rerun (3 PASS carried); no broad/207/SourceToJar/CLI/JAR. CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged. Manual INFRA 2 MAX spent, no further infra. New window not_before binds previous ACTUAL CLEAN/FREE 07:32:07.487573Z (terminal `cccb644d…` verified) — closed phase, new fully-charged reservation, no credit; existing not_before guard, fresh census, host/disk, FREE-lease CAS unchanged. No extra operator packet/framework/review round. Old 90b85 install approval distinct PENDING.
FIRST-NEW current-source strict native CLI build SCOPE (routine BUILD, no operator packet): exact current pinned source/tools at bind time; `native-jar-build` incl SourceToJar/InstalledResources/JarMain auto opt-in + adapter fix, plus affected existing driver/resource/normal-CLI checks. Reconciled BEFORE this scope: `native-jar-build` closure already carries `-inative-hs/boot-validator-sandbox`, `-inative-hs/installed-resources`, `-inative-hs/native-driver`, `-inative-hs/native-jar-cli`, `-package filepath` (covers the new `splitDirectories` import); the 5 dirs absent from `-i` lists are check-only/accept dirs with no product importer in the CLI closure (`prune-core` only reached from `MetadataReachability.hs`, which has no build target and no CLI importer); `InstalledLayout` single constructor binds `validatorJar` positionally and `SourceToJar` uses it for classpath + digest — no declaration fix needed, no old-source fallback found. Fresh 180 = 90 work + 90 cleanup (sufficient for the known ~71s baseline build); CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB / no-out 120 / query 5+1 / one heavy / unknown-STOP / default zero autoretry. This is a genuinely NEW current-source CLI build — NOT the old frozen-b8 install/90b85 held attempt, nor a helper retry. Root binds the full minimal needed source closure, fresh admission, executes the build once; no install/full-207/frontend/JAR under this first compile check. Passed R5 jars + Java 54/254 carry, no broad Java rebuild. After the compiler build + focused check result, the next actual functional milestone is fresh Main source-to-standalone-JAR/Hello stdout with all required boot validation under current native compiled orchestration; native-validation full parity (Goal29/30) owed, Java intermediate, pin-auth UNMET explicit.
ONE concise corrected-SOURCE revision follows actual70377 (first current CLI build FAIL at 166/170 PlanRoute: shared route imported/called `projectSizedIntArithmeticLiteralPlan` but the module exports `projectSizedIntArithmeticLiteral` — consumer integration bug, local projector tests passed; 165 modules compiled in 68.9s, no resource STOP, no binary/install/frontend/JAR): cumulative RESERVED current-CLI 180 -> 360 (old 180 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero additional INFRA. Exact `03694cc66` 632-source closure plus ONLY the PlanRoute export fix (2 use sites; adjacent new route imports — SizedWord/Char/CharLiteral siblings — audited matching, no alias framework). Reuse the earlier 165 compiled .hi/.o caches copied hash-verified into the new owned build (same unchanged source/tool/package/flags; GHC --make revalidates; changed PlanRoute + dependents recompile, no forced full rebuild); old objects/source/timestamps/receipts preserved, new cache-preimages MAP matches the existing seal schema, no original-artifact writes. Cache use is partial compiler-build reuse, NOT whole-CLI PASS or cached Hello. CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP, no automatic retry; not_before binds ACTUAL CLEAN/FREE 07:54:15.394721Z (terminal `ec14ba60…` verified) + fresh dynamic admission. Native-jar-build only; no install/full-207/frontend/JAR yet. No helper/broad-Java rerun, no old-b8 install retry. Old 90b85 operator approval still PENDING distinct.
ONE explicit manual-INFRA goal revision follows actual47997 (all 3 strict builds NOW PASS — Run carried, Sandbox 1.925s, Policy 2.472s; checks blocked by setup, not product: reused Run binary sat OUTSIDE the current profile's permitted build root, sandbox-exec EPERM before Haskell start; Policy/Sandbox checks not reached): explicit manual INFRA 2 -> 3 (MAX, no further infra retry), cumulative RESERVED 1440 -> 1620 (old 1440 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup. Same EXACT 23-source closure at `725e25b75`, TESTS-ONLY: copy all 3 exact passed binaries hash-verified into the fresh owned build root (Run `ebef2fc5…f3e7`, Sandbox `a6c7ae1a…0d9af`, Policy `1dc95ed5…45398`), execute 3 checks (64 + 11 + 6) through the same unchanged rebased profile; ZERO compilers/Java/new code, no permission widening, no rebuild, no oracle change. CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged; not_before binds actual FREE 07:35:05.496394Z (terminal `4ee3e23d…` verified) + fresh dynamic admission. This explicitly changes the retry cap per RESOURCE-BUDGETS 3 BEFORE the run; all previous denials remain. No further automatic retry. No new packet/framework per BUILD. Old 90b85 explicit operator-PENDING distinct, not reused approval.
ONE concise corrected-SOURCE reservation follows actual71839 (Run 64/64 PASS at `725e`/`ebef` binding, kept as OLD binding; Sandbox 10 PASS + 1 REAL FAIL on existing "noncanonical profile rejected" — `normalise` retains parent components so `/tmp/validator/../profile.sb` passed the lexical gate; Policy UNRUN on stop-first-failure): cumulative RESERVED 1620 -> 1800 (old 1620 fully charged, CLOSED, no credit); ONE fresh 180 = 90 work + 90 cleanup, zero additional INFRA. Exact 23-source closure at `725e25b75` plus ONLY the `canonicalAbsolute` parent-component refusal below and 3 focused legs (`.` refusal, repeated-separator refusal, `..`-substring sibling positive). Product `canonicalAbsolute` now rejects any `..` component via `splitDirectories`, keeping existing normalise/isAbsolute/NUL/caps and exact argv; lexical only — no OS-realpath ownership claim, caller keeps resolved-bound-policy responsibility. Next builds ALL 3 strict HOST targets (all import Sandbox) and runs 64 + new Sandbox 14 + Policy 6; no cargo-cult broadsuite, affected-dependency rerun only. No Java rerun (actual 3 PASS carried; Java source/policy bytes unchanged, test bindings distinguish the new helper). CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown-STOP unchanged; not_before binds ACTUAL CLEAN/FREE 07:38:20.089448Z (terminal `b6f8af90…` verified) + fresh dynamic admission. Manual INFRA 3 spent, no additional. No 207/SourceToJar/CLI/JAR/new framework/operator packet. Old 90b85 explicit operator-PENDING distinct.

## CANDIDATE (NOT ACTIVE): automatic boot-Java profile plumbing (Muse, 2026-10-20; CORRECTED 2026-10-20 after Root RO review; SOURCE ONLY, UNRUN, no push)

Smallest explicit installed-profile/interface choice for the
compiler-owned slice (no new framework, no ceremony). CORRECTION
2026-10-20: Root's bounded RO review of fe949 found a consequential
error -- the fe949 activation bound absent flags to constants that
are NOT installed-profile facts (`JavaBinding` records executable
choice only), and the positive unit/config checks prove parsing, not
installed profile or full-207 qualification. That activation is
REVERTED below; the typed plumbing is retained as an UNWIRED
candidate. The candidate triple is deadline 60000ms / heap 512m /
PATH /usr/bin:/bin (the exact triple already accepted by the focused
`validateBootJava` positive leg and the supervised-run contract:
contract deadline 60000, launch heap 512m, env prefix
PATH=/usr/bin:/bin) -- a candidate default, NOT a qualified installed
profile. The Java executable and validator classpath stay install-bound
from the EXISTING `DiscoveredResources` (`AmbientJava`/`RecordedJava`
only; `SearchPathJava` refuses loudly, same refusal the downstream
`javaExeOf` gate already makes). The explicit all-or-nothing triple
still overrides byte-for-byte, and the all-or-nothing parser gate is
unchanged. Library entries (`runSourceToJar*` with `Nothing`) keep the
legacy unwired behavior; the CLI passes the parsed `Maybe` through
unchanged (absent stays legacy-off). The new `resolveCliBootJava`
(`JavaBinding -> Maybe BootJavaValidation -> Either String
BootJavaValidation`) in `SourceToJar` is retained as an UNWIRED
candidate seam, NOT called from `JarMain.runJar`, until a genuinely
qualified installed profile is bound.
Pre/post tool snapshots stay OBSERVED digests, never expected-pin
authentication: the install boundary is trusted immutable and the
expected-pin obligation for tool jars is UNMET and named, never
claimed. A native validation failure never falls back to Java.
Pinned Java25 profile declares the INTERMEDIATE Java validator route
only; native final Goal29/30 direction is unchanged. Qualified
producer/source freshness/entry/runMainIO/stacks/full-export/library
behavior and all oracles are untouched; no unqualified profile is
enabled and no all-207/normal-CLI acceptance is claimed from source.
Real automatic installed source-to-JAR behavior is NOT complete; it
is the next milestone, with actual qualification queued behind the
resource hold. Candidate legs added to `SourceToJarCheck.bootJavaLegs`
(8 -> 15: candidate triple, validates, absent-binds over
ambient/recorded, search-path refuses, explicit wins, invalid explicit
refuses -- unit/config behavior of the candidate seam, NOT installed
profile or corpus qualification); the existing
`boot-java-absent-by-default` parser leg is preserved (`bootJavaOf`
still parses absent to `Nothing`; the thin argv layer is untouched).
Strict GHC typecheck, focused-leg execution, and any fresh
source-to-JAR qualification are owed to a Root strict window (HOLD
stands; no heavy/toolchain smoke/207/JAR here). Root's bounded RO
review found the fe949 activation error (corrected here); a fresh
review of the corrected delta is owed before parallel consumers
depend. Owner reconciliation for this
slice: no active Luna writer on `InstalledResources`/`JarMain`/
`SourceToJar`/`DriverBinding`/install publisher (Luna retained on
prune-helper/FP/stdio/parity lanes only); Upstream normal5/normal6
branches hold owned execution slices with no new writes since Oct 17
(retained, not counted as active implementation). Active writers stay
Root+Muse (2/6); one heavy HELD/FREE with no new cohort. Helper84
(64+14+6) PASS and Java 3 PASS carried unchanged; old 90b85 operator
approval stays PENDING distinct; old frozen-b8 acceptance stays 0/2.

## Integrated SOURCE ONLY: Char# unary chr# family, direct identity lane (SDK source slice)

Routine existing-goal integration (no new goal/approval/framework):
direct unary `chr# :: Int# -> Char#` lowering via the existing typed
whole-method IR, no new opcode/carrier/public ABI. Bounded READ-ONLY
feasibility/ownership check by retained SDK numeric author
(native_clz16_source) reported: no existing owner found, CharOrd
explicitly excludes `chr#`, PlanRoute had no Chr lane. Author pins now
bound in the delivered source header: GHC PrimOps line 841,
StgToCmm/Prim.hs 1162 `ChrOp` is `opNop` because the representations
agree, JVM Primops.java:638-644, IntFamily.java:123, and the GHC safe
`Char` guard at libraries/ghc-internal/src/GHC/Internal/Char.hs:17-21
-- recorded from the author source, NOT independently verified here.
FIRST source-shape prerequisite stays explicit and UNMET: a fresh
pinned FIRST capture must confirm the actual retained worker shape
after GHC optimization before any compiled acceptance; no synthetic
replacement. Source implementation plus focused check/fixture/E2E are
delivered honestly UNRUN.

Author delivery (author-preserved, no shared/oracle/ABI edits):
`282012b6` (599 initial lines) plus correction `02f53c23`
(traversal/mutation asserts, ccs current/dont-care with refusals,
duplicate worker, ordinal, actual PlanRoute checks); 5 NEW
allowlisted files only:
`native-hs/plan-char-chr/{CharChr.hs, CharChrCheck.hs,
CharChrRouteCheck.hs, fixtures/chr/Main.hs}` plus
`tests/e2e/test_native_char_chr_pipeline.py`. Check counts: 23
projector legs + 6 route legs, all UNRUN (Root-accepted source
semantics). E2E adapter reuses the char-ord driver; Python
fixture/adapter 3 controls plus `pycompile` are author-reported PASS
only, not qualification; no GHC/FIRST/native/JAR. Fixture SHA256
`f111fdbbc1c5a8684a511b898f03d791cf09f8a69cbecca52fa3bdf76db93bbb`
is the author-reported bound source, not a result. Author retained
through fixes and original commits; Muse integrates.

Muse wiring (this commit): `CharChr` registered append-only in
`PlanRoute.laneOutcomes` as `("CharChr", admitWith Right
(projectChrPlan ...))` with the exact frozen API (direct MethodSpec
call, banks enforced in-lane like CharPredicate); `-inative-hs/plan-char-chr`
spread across all 42 full Route closures (pair-audited, no other
closure text changed); new `native-char-chr-check-build`,
`native-char-chr-route-check-build`, and admitted-controller
`native-char-chr-pipeline-check` (`NativeCharChrPipeline.test_chr`)
targets; USAGE Char paragraph updated (`chr#` no longer out of
scope, source-only). Shared Spec/Java/ABI/PlanModel untouched; no new
IR. Make is legitimately no longer byte-identical to the old roots:
new sha256 `2400029b2fa82cf1…` (full hash in the commit record),
changed solely by the chr wiring. Dry-run recipe GHC shows the
Makefile default oracle path; actual qualification GHC is the
Root-bound host `fddf…9.8.4`, never mixed. Route smoke stays QUEUED
for the pending admitted timing build (fits only if inside the
reserved 90 work; otherwise a separate scope, never a silent
expansion).

Frozen seam (stable interface): `projectChrPlan :: WantedWorker ->
MethodSpec -> String -> String -> JVal -> Either String Plan`,
mirroring the sibling unary lane contract (selected qualified
identity, full operand identity, closed reentrant, source hash,
canonical validation). Gate: direct exact identity body, exactly one
`Int#` formal, expected word-rep result, no captures/non-tail/freerefs;
existing opcode set and 64-limit only. Input-definedness and Char
range claims must match the pins and the existing emitter exactly; no
broad out-of-range compatibility claim.

Source runnable milestone (qualification HELD): the same actual
compiled Haskell `rawChr` identity/`ord` roundtrip case through fresh
export, the installed native compiler and a copied JAR, with native
differential -- owed to a resource-admitted window, not this slice.
No new heavy/retry/smoke/GHC/Java/network here; old 360 stays
CLOSED, recovery observation is not admission, old 90b85 stays
distinct pending. Chr author completed/retained (waiting
qualification/fixes), not active implementation during integration.
No duplicates.

## Reserved: Float# literal-addition family, additive source envelope (SDK lane)

Routine existing-goal reservation under the broader active Goal29
(no accepted-ADR rewrite, no new framework, no approval packet):
`plusFloat#` with ONE exact literal, additive to (never replacing)
the existing `projectFloatAddPlan`/`DoubleAdd` and their v1.4
literal-refusal bytes, which are preserved byte for byte. READ-ONLY
feasibility by SDK v112_java_check_fixes found it possible using the
ALREADY-EXISTING native-plan-v1.10 vocabulary: Root independently
read ADR0028, PlanModel/PlanLower and Java PlanVerify/Collection and
confirms the existing exact physical vocabulary covers `ldc_int`,
`int_bits_to_float`, `fadd` plus unchanged float raw-bit return
(`i2l` with the `4294967295` mask); no new op/gate/Java template or
carrier is needed. Frozen seam: module `FloatAddLiteral`,
`projectFloatAddLiteralPlan :: WantedWorker -> MethodSpec -> String
-> String -> JVal -> Either String Plan`, mirroring the sibling lane
contract. Gate: exactly closed reentrant unary `Float#` formal;
direct `plusFloat#` with ONE exact full formal var and ONE canonical
Float literal in either position; the literal is 8 lowercase hex bits
decoded as exact signed Int32 (subtract 2^32 when bit31 is set) --
never decimal or host-FP parsing. `emitAdmissionV110`/`validatePlan`,
same MethodSpec X0/Y1 with owner/canonical method, wordbank 0, long
locals, 64-op/16-slot/16-label caps, RETURN 2. Source order and the
exact float raw-bit return mask are preserved. Refusals: two
literals, mixed reps, captures/calls/cases/non-tail/extra ops are all
out. Native differential covers ties, subnormals, plus/minus zero,
overflow, infinity and NaN classification; no signaling-NaN payload
claim is made. Fresh FIRST capture prerequisite is explicit and
UNRUN; synthetic unit docs are not runnable proof.

Owner on dispatch: SDK v112_java_check_fixes (Root direct SDK task
only AFTER this reservation commit). Original clean isolated author
worktree `/private/tmp/jvm-ghc-v112-java-check-fixes-20261020` at
`eb0c0d7b5`; NEW branch from this reservation, old branch
preserved. Writer owns ONLY NEW
`native-hs/plan-float-add-literal/{FloatAddLiteral.hs,
FloatAddLiteralCheck.hs, FloatAddLiteralRouteCheck.hs,
fixtures/float-add-literal/Main.hs}` plus
`tests/e2e/test_native_float_add_literal_pipeline.py`; shared
`PlanRoute`/Make/USAGE/PlanModel/PlanLower/Java/ADRs/goals/manifests/
oracles stay with Muse integration, no worker edits. Writer is
source-only. SDK capacity permits two retained authors plus Root;
`unavailable pending_init` is closed. Root inspects the bounded
complete source envelope before dispatch. Status RESERVED, not
dispatched. No duplicates.

INTEGRATED (author-preserving cherry-pick `b3ecfff78`, 5 NEW files,
zero deletions): `FloatAddLiteral` is append-only in
`PlanRoute.laneOutcomes`; `-i plan-float-add-literal` added across
the 42 full route closures; new `native-float-add-literal-check-build`,
`native-float-add-literal-route-check-build`, and admitted-controller
`native-float-add-literal-pipeline-check`
(`test_native_first_two_literal_workers`) targets. Legacy v1.4
`projectFloatAddPlan` bytes untouched. UNRUN: projector (30 legs)
+ route (7 legs) + E2E (3 fixture + 1 pipeline) checks;
fixture/first-capture/native/JAR pending.

## Continuation reservation: current native CLI 360 -> 540 (BEFORE Root prep)

One concise continuation reservation under the existing Goal29 (Root
owns prep and actual execution; a fresh admission may still refuse --
on refusal STOP and diagnose, no replay). Budget: current CLI
360 -> 540 total; old 360 fully charged, CLOSED, no credit; ONE new
180 = 90 work + 90 cleanup; explicit manual INFRA 0 -> 1 max, and no
further automatic retry for the previous resource STOP (the
PipelineTiming BootJava fix and the PlanRoute fix are both bound as
source prerequisites). Scope: the existing strict `native-jar-build`
plus the affected tiny native pipeline timing check build/run, and
the run happens only if the existing targets resolve (verified in
dry-run: `native-pipeline-timing-check-build` resolves with the
pinned toolchain; `make -n native-jar-build` resolves). Explicitly
out: install, frontend, full-207, JAR emission, native oracles.
Sources: current chosen sources at this reservation commit plus only
Root-bound deltas; Make is byte-identical to both old attempts
(sha256 `630f46b2…`, 477199 B); recipe dry-run resolves the pinned
GHC oracle 9.14 path (the recorded closure also contains GHC 9.8.4 --
Root binds the exact pin at prep). FRESH build: do NOT copy the
invalidated `.hi`/`.o` caches (the cache-reuse hypothesis failed;
the `Flags changed` root cause is not established). Resource envelope
unchanged: CPU60/tree4GiB/24proc/4cores/32MiB ALL, OLD+NEW, noout120,
query5+1, one heavy, unknownSTOP. The new `not_before` binds the
prior actual CLEAN FREE 08:00:59.410178Z plus the present committed
scope, a fresh dynamic lease, and fresh process/resource/disk/cleanup
gates; the recovery-1147 observation (13 samples, free 29-46%, zero
swapouts, max bidirectional 0) is OBSERVATION ONLY, not admission,
and the declining-free trend is retained, not certainty. Carried
unchanged: helper84, R5Java3+54/254; no broad reruns, no old frozen
install retry. Next functional milestone: the current native CLI
binary plus the corrected timing regression, then a fresh
Main-to-standalone-JAR only once proper explicit
validation/install-qualification scope is ready. No default-automatic
and no broad-compatibility claims are made or complete.

## MILESTONE: current native CLI strict build PASS + 25/25 timing (Root qualified 99041, EXIT0)

Recorded from Root's qualification evidence (authoritative component
proof: CLI coord `current-native-cli-timing-pass-verification.json`
SHA `1abe2230374e…`); Muse performed no build and makes no
independent claim. Sources at `0f6480ecc0977aca7a0176b65e5fc31b2177dc84`;
receipt `675bf9ea…` (636 sources / 135 dirs). Strict `native-jar-build`:
171 modules PASS, 66.489316290 s wall, RSS 656490496, max 8
processes, empty err, no STOP. Binary
`ROOT/build/native-cli/bin/jvm-unknown-java25-ghc-native` SHA
`df2d704ec7b7e3b4edadf79e3081d966fdcd2d29b1d262f064e2f88e77595821`,
ROOT
`/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-current-native-cli-timing-20261020-668oe_d8`.
PipelineTiming strict build 3.109594959 s / RSS 320684032, then 25/25
checks PASS in 0.274218543 s / RSS 5079040 / max 1 / empty err;
timing binary
`775b8b6d29481e0c61ade0b136adb8ca13395939c447c582d085bc35d6afeb8f`.
CLEAN FREE 08:51:09.593633Z terminal `e7732ac9…` (334 IDs / 8 groups /
1956 bindings / 153 captures; rehash/size exact, no drift/survivors/
scratch/query fails, within hard); physical 24731064/33554432 SHA
`bb5381ed…`. Scope actually qualified: builds + 25 timing checks
ONLY -- NOT the 23 Chr / 6 route checks, full-207, install, FIRST,
native GHC, JAR, Hello, or native-validator parity. Budget: current
CLI 540 fully charged CLOSED, manual INFRA 1 MAX, zero auto. Passed
helper84 / R5Java3+54/254 carry unchanged. Do not rebuild this passed
compiler or the R5 Java jars for unchanged inputs.

## Reserved: new current-candidate install + fresh Hello first attempt (BEFORE Root prep)

Genuinely new version qualification, NOT a replay: the candidate
binary is built from `0f6480ecc` (PlanRoute export fix + BootJava
phase rendering + chr wiring on top of the d41f line), while the old
failures belong to `03694cc66`-era sources (usage/config errors) and
the d41f-era swap STOP. The old frozen-b8 / 90b85 install attempt
stays operator-PENDING NO-GO: never relabeled, never replayed, no
retry laundering. R5 reconciliation: reuse the passed Java/native
assets, licenses and frontend pins unchanged (R5 compiler `9bede506`,
RTS `e4c7b973`, validator `d4bdb466`; frontend `830f1a5c…`;
protected receipt `8cfaa4c3`; 207-doc boot index bindings) -- new
owned COPY prefix only, no old-prefix/index/receipt modification and
no arbitrary cached Hello.

Install (exact shape; Root binds absolute paths at prep):
`make install-native-cli PREFIX=<new-owned-COPY-prefix>
NATIVE_CMD_NAME=jvm-unknown-java25-ghc
NATIVE_JAR_BIN=<99041-qualified binary df2d704e…>
SUPERVISOR_BIN=<qualified supervisor from the same Root build>`.
PREFIX must be a staged copy carrying the validated install records
(`jdk-home.txt`, schema, `frontend-tools-path.txt`,
`supervisor-path.txt`, `sha256sum-path.txt`) as in the R5 prep
pattern. The install sandbox profile must include the already-tested
literal exec grant for the exact passed binary path (the 90b85 exact-CWD
diagnosis: read/exec 0/1 before, 0/0 after) -- bound in INSTALL
build.sb by Root, never the old failed profile.

Boot-validation behavior, from current code (no execution): with an
explicit triple, `gateBootJava` runs `validateBootDocsJava` BEFORE
any compile -- ONE bulk supervised JVM launch (`LaunchSpec`: exact
bound java, `-Xmx` ++ caller heap, `compiler:rts:bcprov:validator`
classpath from discovery) covering ALL installed boot docs at once,
never per-doc; policy dir is private under staging; pre/post OBSERVED
digest snapshots must be equal or the build refuses; the deadline
gate is `deadlineFits` (deadline strictly below supervisor timeout;
CLI defaults timeout 600 s / cpu 60 s unless flagged); SearchPath
java refuses; a native failure never falls back to Java. No env
override exists anywhere in the CLI (`JarMain` reads no environment
for boot facts), so explicit flags are the ONLY validation route and
plain no-flags UX stays pending until automatic selection is proven
wired -- the old 60000 ms / 512 m triple was parsing-only UNWIRED
and no 512 m claim is made.

Chosen explicit profile for the FIRST bulk-207 validation,
recorded BEFORE any run (CORRECTED: the 2000 ms bound covered only
a small Java fixture and is NOT reused here): deadline 60000 ms,
heap `2g` (becomes `-Xmx2g` verbatim; code imposes no heap cap, only
nonempty), PATH `/usr/bin:/bin` (the minimal env-prefix convention
from the focused checks). The 60000 ms bound sits inside the
existing CPU60 / tree-4GiB / overall-600 s caps. Provenance: heap
2 g is the exact bound of Root's real component Java probes -- but
proven ONLY on one small fixture, never on 207 docs including the
12.4 MB largest (per Root evidence), so the first full-corpus run
is an explicitly unqualified bounded attempt, not a performance,
compatibility, or qualification claim.
Honesty bounds kept: the native 1 MiB source / 256-depth envelope
(`Jstg/Ast.hs`) means docs above envelope can only ever pass via the
supervised Java route, never native FullValidation; expected-pin
authentication stays UNMET; no performance claim, no hard-cap bypass,
no fallback. If the supervisor kills the attempt (timeout or memory),
that is a finding, not a hidden failure.

Hello acceptance (maintained, unmodified): `make
native-installed-hello-check` runs
`tests/e2e/test_native_installed_cli_basics.py
NativeInstalledCliBasics.test_01_fresh_hello_outside_checkout`
under the admitted controller. Code-evident behavior: fresh `Main.hs`
(`main = putStrLn "Hello JVM!"`) written to a fresh workdir outside
the checkout; plain `[cli, "Main.hs"]` compile (no flags, so no boot
validation under legacy-off); hash-equal copy of ONLY the result JAR
to an unrelated owned dir; one sandboxed `java -jar` launch
(deny-default profile, cpu60, sealed clean env: TMPDIR/HOME sealed,
HELLO_*/CLASSPATH/JAVA_TOOL_OPTIONS refused, GHCRTS absent);
assertions are exit 0, stdout exactly `Hello JVM!\n` (11 B), stderr
empty. `test_02_changed_greeting_rerun_output` in the same file
provides the second launch (changed greeting, recompile, rerun) with
no new code. First-attempt scope: maintained `test_01` unchanged,
plus `test_02` in the same admitted run (direct unittest invocation
under identical controller bindings, no Makefile change); the
explicit-flag 207 validation leg above runs only if admission and
the 600 s bound permit, otherwise it queues separately with no
silent expansion. No generated name guesses, no cached program. Fresh
source, real entry point and RTS run/shutdown behavior ride on the
carried oracles, not re-proven here.

Bounds: ONE scope, work + cleanup <= 600 s total, zero auto; existing
limits preserved (CPU60 / tree 4 GiB / 24 proc / 4 cores / 32MiB ALL
OLD+NEW / no-out 120 / query 5+1 / one heavy / unknown STOP) unless
an existing qualified stage is stricter. Reuse original accepted
unchanged evidence; refresh dynamic admission only at Root GO. Root
prep/execution owner; Muse runs no compiler/JVM/tests here and
touches no prefix, old roots, or owned snapshots. If an FP delivery
arrives first, its owned files stay untouched and `0f64` is NOT
rebuilt before Hello; small approved slices integrate later. No extra
approvals for routine BUILD; old specifically-held 90b85 is never
overridden. Next functional milestone after this scope: the installed
current binary plus fresh Hello, then explicit-validation/full-corpus
qualification in its own scope.

Scope revision (diagnosed infrastructure repair, SAME original window;
committed BEFORE Root re-GOs): actual 84968 admitted
09:34:23.789101Z with absolute hard end 09:44:23.789101Z and work cut
09:42:53.789101Z -- the SAME original absolute 600 s window
including the 90 s cleanup, no reset, extension, new 600, or old-scope
credit; waiting and preparation count against it. Observed: install
of the native CLI PASSED in 0.166729 s with the exact `df2d704e`
binary binding; the selected acceptance case then SKIPPED BEFORE any
compiler/Java child because the guard `sanitize_env` strips all three
caller-bound vars (`GHC_JVM_NATIVE_PLAN_LEASED`,
`GHC_JVM_DEMO_CMD`, `GHC_JVM_TEST_COMPILER_PROFILE`) -- the guard
correctly refused, so no Hello is claimed. CLEAN/FREE terminal
09:34:31.165238Z (`32db3359…`), 2923 bindings, no drift/survivor;
physical 6338067/32MiB; proof
`CLIcoord/current-install-84968-skip-verification.json`. Original P
and all captures immutable. Root diagnosis with the actual sanitizer
plus pure controls: all 3 vars removed; the fix keeps the exact 3
caller-bound values AFTER sanitization only (lease 1 plus the exact
installed command/profile equal to the bound plan) while auth/unknown
vars stay removed, with no global sanitizer change. The passed
installation is reused read-only: no reinstall, rebuild, or Java
broadsuite. Adopted: default manual INFRA 0 -> 1 ONLY, project
default hardcap 1, routine diagnosed repair under BUILD -- no new
approval packet and no operator question. All prior failures and
captures carried within the same aggregate 32MiB across both phases;
same CPU60 / tree 4GiB / 24 proc / 4 cores / no-out 120 / query 5+1;
fresh dynamic admission at Root GO. Old 90b85 frozen-b8 manual 2
remains separately PENDING/NO-GO and is not conflated with this
scope.

Actual 79352 (fact; Root evidence only, no Muse execution): the
manual-1 ENVFIX worked -- the selected acceptance case admitted and
the native CLI began the schema/JDK/bootJava phases. First install
84968 PASS carried, no reinstall. The actual boot-validation
workload then STOPPED on sustained bidirectional swap after
57.741147 s, exit -15, tree peak 1259257856 B, max 4; last host
free 22-23% with five consecutive positive marginal swap samples.
This does NOT establish the origin or cause of the host swap. No
full-207 PASS, no fresh Main emission/JAR/Hello, no plain cases.
Compiler captured stderr ends with BEGIN boot-java-validation and
no END; raw tee duplicates are not actual stderr duplicates. All
prior failures preserved. CLEAN/FREE 09:40:17.603718Z (terminal
`f4d325c6…`): 217 IDs / 87 groups / 2954 bindings, no drift,
survivors, or query failures; physical 10568542/33554432 including
prior. Proof
`CLIcoord/current-install-79352-resource-stop-verification.json`.
Current 600 cohort CLOSED, manual INFRA 1 SPENT, no further retry;
no GO and no blanket clearance. Old 90b85 distinct PENDING NO-GO.
Carried PASS unchanged: compiler 171 + timing 25 + installed
`df2d704e`; actual boot-207 UNQUALIFIED. Inference bounds from the
captured stream: outer BEGIN proves the BootJava interval was
entered (lines flush); a missing END is incomplete evidence, never
success; the running sub-step is unattributable from the outer-only
interval -- the committed inner-phase timers below address exactly
this gap for the next legitimate probe. Swap origin is
unattributable from these data.

Inner boot-validation instrumentation, CORRECTED (source-only,
committed BEFORE any optimization; Haskell builds/checks UNRUN;
Root read the first delta and found the defect): the first version
timed `makeOwnedDir` as "snapshot" and wrapped the whole
`runBootValidation` as "validator", so it could NOT split
preparation from Java -- those labels are removed, never measured
against. The corrected timers reuse the existing
`--timings`/default-off mechanism with zero semantic change
(order, caps, validation, refusals, hashes, policy lifecycle,
cleanup untouched; `TimingOff` is the identity): at the
`SourceToJar` level, `boot-java-pre-digest` and
`boot-java-post-digest` bracket the tool jar digests and
`boot-java-dir-setup` brackets the two trivial owned-dir creations;
inside `BootValidatorRun`, new additive `runBootValidationTimed`
(old `runBootValidation` = timed `noTiming`, API preserved) times
exactly the actual `snapshotDocuments` (`boot-validator-snapshot`)
and each supervised tool invocation (`boot-validator-version-tool`,
`boot-validator-validation-tool`). Each tool interval INCLUDES its
sandbox-policy setup plus the supervised launch (callback
lifecycle untouched, not split) -- never pure Java time, never
claimed as such; snapshot digest checks stay OUTSIDE the tool
intervals and lock/cleanup fall in untimed gaps. `Timing` is
threaded explicitly (`validateBootDocsJava`,
`runSnapped`/`runVersionPin`/`runValidation`; no global, env flag,
or framework). New `Phase` constructors with exact kebab renderings
keep `-Werror=incomplete-patterns` satisfied; the b226 acceptance
fullmatch on the outer `boot-java-validation` lines is unaffected
(inner names never match it). `PipelineTimingCheck` now proves the
corrected shape: outer nesting plus the sequential validator order
plus six BEGIN renderings -- total 33 (25 carried PASS + 8 new
UNRUN). What the next legitimate probe would yield: the last
flushed inner BEGIN before a stop identifies the entered-but-
unclosed sub-step (tool pre-digest vs dir setup vs snapshot
creation vs version tool vs validation tool vs post-digest), and
on a clean return the interval elapsed values bound preparation
against the tool runs. No root-cause or speedup claim is made from
code inspection.

Timed-handoff ownership fix (source-only, same slice; Haskell
builds/checks UNRUN): Root read the 586 delta and found the timed
path introduced a reachable I/O interruption point -- phase-END
clock/sink I/O fires AFTER `snapshotDocuments` succeeded but
BEFORE the `case` armed the `finally` cleanup, so cancellation
there strands owned snapshot files (the old untimed path had only
the narrow return-to-finally gap). Fix BEFORE any measurement:
masked ownership transfer -- the staged set is recorded in a local
reference INSIDE the timed snapshot action (before any END can
throw) with an outer `onException` removing exactly that set;
`mask` + `restore` keeps snapshot creation, END diagnostics, stage
lock, and supervised runs interruptible, so genuine async still
propagates and original errors/refusals are untouched (cleanup is
best-effort idempotent, so a late duplicate removal is harmless).
`BootValidatorRunCheck` gains 4 child-free legs with owned temp
fixtures: END-thrown genuine async (`AsyncCancelled`) propagates
unwrapped with snapshots removed; END-thrown sync diagnostic
(`ExitFailure 7`) likewise; pure gates keep exact refusals under
both entries with no phase run; snapshot refusal closes a Returned
interval and stages nothing. Old helper-84 proof `06` remains the
historical exact source only, NOT qualification of the newly
changed `BootValidatorRun`/Timing code; affected run checks UNRUN
and carry only the unchanged Policy/Sandbox claims under their
exact deps. Install 600/79352 CLOSED, manual 1 SPENT, resource hold,
old 90b85 separately pending NO-GO; no GO, cap reset, probe, retry,
or new packet. Source-only divide lanes preserved untouched.

Timed-handoff correction (source-only, same slice; Haskell
builds/checks UNRUN): Root read 37d and found four defects, fixed
before execution. (1) The async leg used `AsyncCancelled`, which
base does not provide (base async is `ThreadKilled`/`UserInterrupt`/
stack/heap overflow; `AsyncCancelled` needs the async package, not
declared) -- corrected to `UserInterrupt`, testing that exact
exception, no new dependency. (2) The new `Returned` expectation did
not import the `TimingExit` constructor -- added to the actual
`PipelineTiming` import. (3) The new synchronous END leg was WRONG:
`withPhase` wraps clock and sink in `diagnostic`, which swallows
synchronous failures and propagates ONLY genuine
`SomeAsyncException` (the protected best-effort contract, which is
NOT changed to make the test pass). The leg is replaced with the
meaningful assertion the contract supports: a sync-faulting snapshot
END sink (non-empty stage, owned decoy, no tool reachable) leaves
the original `RunSnapshot` refusal verdict intact -- exact refusal
returned, BEGIN recorded, decoy kept. The async leg still pins
unwrapped `UserInterrupt` propagation with owned snapshots removed.
(4) The handoff was still not fully masked: the outer `restore`
unmasks the whole timed action including the
snapshot-success-to-slot write. An inner mask now restores ONLY
snapshot creation (interruptible, keeps its own discard discipline)
while recording a Right result stays masked before returning, so the
success-to-slot handoff has no unmasked gap; outer `onException`
cleanup, modes, digests, and refusals unchanged. Divide lanes
delivered source-only, NOT integrated: FloatDiv `5b754f4d` (5 NEW
paths, 5 pure PASS carried) + DoubleDiv `5d1dba16` (5 NEW paths, 6
pure PASS carried, FP fresh read-only source CLEAN with 1
integration-SKIP that is not acceptance); both authors
delivered/retained, NOT active implementation; intake only after
Root review completes, author stays available for fixes.

HOST scope (ONE FIRST changed-source focused module-check batch;
UNRUN; routine BUILD, no new goal/packet/framework, no cap raise):
strict build + run of exactly the two changed check binaries --
`native-pipeline-timing-check-build` (33 legs) and
`native-boot-validator-run-check-build` (the 4 new timed-handoff
legs among its existing suite) -- with pinned HOST GHC 9.8.4 argv
and separate owned obj/dumps. NEW default envelope 600 total / 510
work / 90 cleanup, CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL
physical / noout 120 / query 5+1 / one heavy / zero auto / fresh
dynamic admission. Qualifier is genuinely changed inputs (37d +
this correction + new Timing intervals); NOT a repeat of unchanged
old helper-06, NOT a reset of closed install-600; no full-CLI
rebuild, no frontend/Java/JVM/Hello/old-b8 retry. Old 0f64
compiler, 171+25, df2d carries are historical only; old helper-84
carries only while its exact inputs are unchanged. Root owns
controls/admission/actual execution; Muse runs no heavy. If a
specific existing cap forbids this new changed-input check scope,
that exact technical rule is named instead of silently resetting or
vaguely holding.

Continuation after genuine changed-source build failure (actual
68658, admitted 10:15:49.703896Z): the original absolute 600 window
is RETAINED (work cut 10:24:19.703896Z, hard end 10:25:49.703896Z
including 90 cleanup). The strict timing build found a real source
syntax error in 2.088740s (PipelineTimingCheck.hs:115, illegal
final `_ <-` bind in the inner do; PipelineTiming module itself
compiled), NOT a resource/infrastructure failure; old captures are
charged and the original deadline stands. ONE manual
source-correction continuation is allowed WITHIN the remaining
window only: the one-line expression fix above plus a fresh
rebind/execution of this same scope by Root. No new 600, no reset,
no extension, no credit, no infrastructure allowance, no cap raise,
no autoretry; infra stays 0. SAME CPU60/tree4GiB/24proc/4cores/
32MiB across both, noout120, query5+1, one heavy, fresh admission;
passed builds are not repeated except this 3-module fresh check the
changed source requires; Run still UNRUN. This is normal BUILD
edit/retest of a genuinely changed failing test, not an
infrastructure retry and not a closed-install-600 retry.

Actual continuation 61369: NO heavy lease acquired, NO make/GHC/
checker launched -- fresh admission REFUSED on sustained host
bidirectional swap (six samples free 23%; five positive marginal
swap-in/out deltas). This is a pre-admission refusal, not a product
failure and not a cause diagnosis. Timing33 and Run68 remain UNRUN;
the window and source-correction1 are SPENT (original hard end
10:25:49.703896Z; closure 10:25:15.152555Z, before hard end).
infra0/auto0; no unchanged retry, no silent new window. Root
verified: no admitted workload, build/dispatch empty, scratch no
files, 1264 exact bindings/no drift/no scoped process, lease FREE;
the admitted terminal sealer is NOT used (admission never
happened, original lease not claimed). Proof
`CLIcoord/timed-snapshot-61369-preadmission-refusal-verification.json`
SHA `2d8ff66e2f671238906365d6ff7bf53d1bf8981beef73da32ec64c17c569e468`;
old+new physical 1572930/32MiB. U68658 source-compile fail
retained; `a7315378c` corrected source still uncompiled. Install
79352 swap-STOP/600 CLOSED/manual1 SPENT stays distinct; 90b85
stays operator-PENDING/NO-GO.

Reconciliation after 61369 (source-only inspection, no execution):
all delivered-branch deltas already in tip -- policy OpenFileFlags
fix, word-literal shared-builder refactor, readonly-test phase
budget (5/5/2000), traversal-mode + bounded schema loader, sandbox
wrapper -- verified by content, no duplicates, nothing pending from
those branches. All author lanes integrated; systematic projector
check finds no unwired lane (remaining unwired modules are separate
seams by design: auto/collection/encoder/nontail). TargetAccept
corpus is sampling by design (a1990c348 added four representative
rows), not a per-lane backlog. No unowned clearly-authorized
disjoint source slice exists; dispatching a new family now would be
saturation, not product work (fix/intake queue drained).
CORRECTION: the Clz32 E2E proposal above is FALSE -- Clz32 E2E is
ALREADY IMPLEMENTED AND WIRED (`38b836a98` E2E, pipeline target
`native-word-clz32-pipeline-check` at Makefile 3498-3504, Clz16
runtime reused, fixture102 pinned). Not ready new work; do not
duplicate or dispatch. The only forward slice is the HOST
re-qualification below.

Operational amendment (routine focused BUILD check; standing BUILD
and project RESOURCE-BUDGETS ownership; no new goal, packet,
framework, or user-approval cycle -- no ACTUAL current operator
rule requiring user approval for this precise change was found;
old 90b85 approval is explicitly NOT inferred): the corrected
checks at `a7315378c` have never been executable-qualified --
U68658 source-compile FAIL, then V61369 pre-admission host
REFUSAL; old 600 window EXPIRED and fully charged,
source-correction1 SPENT, infra0/auto0. A new bounded recovery
observation is recorded PASS
(`CLIcoord/timed-snapshot-host-recovery-20261020.json`: 13
samples/60.02596054s, min free 39%, max 1 consecutive
bidirectional interval, 0 errors) -- it is NOT current admission,
retry authorization, or root-cause proof. Adopted EXACTLY: ONE
manual resource-recovery re-admission (infra0->1, project default
MAX1, no further retry) and cumulative RESERVED 600->780 (old 600
fully charged, no credit); ONE fresh 180 total = 90 work + 90
cleanup starting ONLY after freeze + review + fresh admission.
SAME exact corrected production/test source closure
(timing33+Run68 at `a7315378c`); no later family/CLI/install/
frontend/JVM/JAR/Hello/broad suite. Build/run exactly the two
focused HOST checker binaries with strict pinned GHC 9.8.4,
build<=60/check<=20 clipped to remaining work. SAME CPU60/tree
4GiB/24proc/4cores/32MiB ALL old+new, noout120, query5+1, one
heavy, unknownSTOP, 0auto. No cache copy, no repeated passed
binary (timing binary never completed, Run new source unrun).
This EXPLICITLY changes reserved wall/re-admission under the
committed-revision rule; no silent reset, extension, or misuse of
old approvals. Existing source/infra failures preserved; install
79352 and old 90b85 holds stay DISTINCT and untouched. Root
prepares, freezes, reviews controls + admission and executes once;
Muse NO heavy. This scope amendment does not qualify the checks;
next functional Hello remains the actual current native pipeline /
boot207 / supplied Main / JAR work, and these checks are not
labeled as that.

Actual 22224 (fact): BOTH strict HOST builds+checks finished at
exact `a731` source with NO resource stop. Timing33 PASS (stdout,
0.316254s; build 4.737671s). Run68 PASS (stderr, 0.342413s; build
9.754622s). The top controller exited 1 ONLY because Root's
generic line112 wrongly assumed all PASS on stdout+empty err --
the existing RunCheck writes PASS lines to stderr (`check`
hPutStrLns stderr) and its `main` calls `exitFailure` unless all
results hold (bound source
`c11e46518799673e63a2768588789a63c4a176ea32034545c5b79c61e3c948dc`).
Run stderr is 2793B with exactly 68 PASS / 0 FAIL / 0 extra, SHA
`4287657c95f45c314a9211279f4572d3cedd110cd748a0ead6f901a19d1ef131`;
stdout EMPTY; checker binary
`9d38cff289c1694c55fb355d2e296876ecf5e4127d3e0bd429483453856e9b94`.
Fresh retained FP read-only review independently verified
source/raw/exit/guard: the actual 68-checker PASS is valid, NOT a
controller PASS. NO rerun, NO test change, NO oracle
normalization; the original controller FAIL and the batch outcome
(one suite only) are preserved. Proof
`CLIcoord/timed-snapshot-22224-binary-pass-controller-stream-failure-verification.json`
SHA `4917acc87206e023501b9ebdf4cd16c8ce108f0cd29f27e3f1485f7dfa81e1ed`;
Root verified all 1379 bound inputs/raws. CLEAN FREE
10:36:58.999793Z terminal
`e46fca89f6d1447985599aa9cdbe4c5b9930e1b2ad3c44ec0e41d15948df3299`
(55 IDs / 10 groups / 56 closed queries / physical 6161778,
+proof 6164228 / 32MiB / no drift / survivors / scratch / within
hard). Scope `X=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-timed-snapshot-recovery1-20261020-e_p89ugs`;
780/manual1 CLOSED, no retry. Carry 101 actual checks under exact
bound inputs; no Hello / full207 / updated-CLI PASS claimed.

FIRST BUILD scope for genuinely changed current instrumented
native CLI (routine BUILD; no new goal/packet/approval cycle):
old `0f64` compiler 171 PASS / `df2d` is still old source and is
NOT rerun. Current production source contains the corrected actual
inner boot-Java / snapshot / tool timers plus the async ownership
fix and the integrated Add/Mul/Div families and route wiring,
which the old `0f64` binary lacks. Exact source is the current
fixed tip AFTER this committed scope (all `native-hs` Hs files +
Makefile + relevant declared scripts bound); no future worker
writes under this scope. ONE strict `native-jar-build` ONLY via
existing Make / pinned GHC 9.8.4: no cache copy, 0auto, infra0;
normal NEW scope 240 total = 150 work + 90 cleanup, build<=120
clipped to work. SAME CPU60 / tree 4GiB / 24 proc / 4 cores /
32MiB ALL physical, noout120, query5+1, unknownSTOP, one heavy,
fresh dynamic admission. This is the FIRST new changed-source CLI
build -- NOT a retry or reset of old current-CLI540, old
install600, helper780, or 90b85. Old failures and budgets remain
closed, no borrowed unused time. Carry unchanged Timing33/Run68/
sandbox/policy/R5Java54+254/actualJava3 evidence; DO NOT rerun
passed checks or broad Java. No install / full207 / frontend /
native oracle / JAR under this build scope. Root uses existing
controls without new framework, freezes actual source, GO /
review / admits / runs one heavy; Muse NO heavy. No source
product edit in this turn, scope + actuals record only. Next
functional result after BUILD remains actual full207 boot
validation + fresh supplied-Main source-to-JAR/Hello with the new
phase split; a full207 retry is NOT authorized by this build
scope -- a separate concrete changed-candidate qualification
remains needed, old 79352 manual1 closed and 90b85 PENDING stay
untouched.

Actual 1082 (fact): the current instrumented CLI build STOPPED at
38/177 after 18.009672s (RSS-sampling unknown, -15) with NO
compiler error and NO full binary. Scope
`B=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-instrumented-cli-first-20261020-nukv8p2m`
(exact `3b0190ff5` source, 709 files, 7270052B). The actual failed
full census PID30532: Popen 4.9296663329s / communicate
0.0735599585s / total 5.004927s; 5s requested, 0.0702187084s
remaining after spawn, 0 raw, TimeoutExpired, -9, reaped closed.
One failed query of 76 persists RED; the cap failed closed
correctly. Peak owned RSS 367673344B / max6; NO OOM, host swap,
or product-cause claim. Scoped processes absent, lease FREE at
10:43:36.986520Z terminal
`5bc6954c3ae2dc42e727ef195fc7e7bdf45404c2866f580f1c4d8cf880701cee`
(62 IDs / 3 groups / 1922 bound inputs / no drift / scratch /
survivor / within hard); physical 3701385 (+proof 3704786) /
32MiB. Cleanup of the owned process is proven, but census
qualification is RED, not CLEAN/PASS. Proof
`CLIcoord/instrumented-cli-1082-census-spawn-stop-verification.json`
SHA `6e37b54121a32b8ba73c1965dd1d827f2554dd995dd0542a48d901a5677955d9`.
240 CLOSED, infra0, noauto, NO further attempt until concrete
investigation + explicit revision. Carry Timing33+Run68 PASS 101;
original controller stream FAIL preserved; old df2d 171-build +
install PASS are still old source. Read-only FP diagnosis:
pinned Python 3.12.14 fixed `close_fds=True` excludes the
posix_spawn fast path and calls fork_exec with USE_VFORK=True
(native branch not proven); the Popen stage bound includes pipe
creation + exec-error wait and cannot attribute to FD scan / fork
/ exec from that row. `close_fds=False` would leak inheritable
fds; no simple safe fix proved; no cap raise, weakening, or
near-identical compiler retry. Root investigates the bounded seam;
no generic framework.

CNF remaining-inventory/backlog (read-only Chr findings, concise
record only, NO implementation across the unfrozen seam):
`CompactBlockOps` 341-359 refuses allocated live import chain and
clears both refs -- no Compact publication. Pinned
primops 3556-3579 / CNF.c 862-1172 need native info-table pointer
maps, tags, block mapping, root/static refs, GC publication;
current opaque Addr / NativeSegment + ordinary Con do not
represent that. Existing CompactGraphOp copies evaluated Con
sharing. No accepted wire-format ADR found; Goal24 fixup /
serialization hold + Goal12 logical-serialization work match.
Next actual dependency is the format + producer/import decision
preserving cycles/sharing, OR portable layout metadata for raw
native CNF. Do not invent a format and claim native
compatibility.

Exclusive small source loan to ROOT (reserved, isolated
worktree at `/private/tmp/jvm-ghc-census-clean-env-20261020`,
branch `agent/grok/0029-census-clean-environment-20261020` from
`a00c22aa0`, clean): `scripts/agent_supervisor.py` + NEW
`tests/foundation/test_agent_census_environment.py` + ONLY these
three existing mock-test paths --
`tests/foundation/test_census_phase_diagnostics.py`,
`tests/foundation/test_full_census_deadline.py`,
`tests/foundation/test_supervisor.py` -- whose three existing
exact Popen-kwargs fixtures MUST gain `env={'LC_ALL':'C'}` with
the one production Popen env fix. Each fixture change is an exact
env expected-keyword addition; all old query argv/stdin/streams/
timeout/lifecycle/assertions retained. Purpose:
the current fixed census Popen inherits the entire parent
environment implicitly; under the standing no-child-credentials
rule the census should receive an explicit minimal C-locale env
rather than potential API/SSH secrets. This is a small
correctness/security repair of the existing helper -- NOT a
performance fix, and NOT permission to change FD handling,
queries, deadlines, or caps. Root retains previous census
authorship and will implement pure mock canary regressions and
commit; Muse is integration owner. No other paths reserved, no
shared edits by Root; no built bindings changed and no
retroactive X/B mutation. Frozen acceptance: env LC_ALL=C only,
fixed absolute ps, no PATH lookup, no auth vars; failing-first
mock test plus adjacent positive and bad-query / failure-lifecycle
controls as needed. Existing Popen/cleanup semantics unchanged
except the explicit env. No heavy, trace, retry, cap change, or
SSH by Muse or children. Do not dispatch duplicate Root/SDK
workers; both SDK authors idle after research.

Census-env fix INTAKEN (`d983cc81f`, author-preserving
cherry-pick of Root `55b69e473`; loan returns): all 5 files
byte-identical to the delivery (sha256 verified), pycompile
clean. Root evidence carried on unchanged bytes: 8 new controls
failing-first (7 FAIL on env None/missing + 1 bad-query PASS
before the fix; 8 PASS 0.010s after) and the affected pure-mock
selection 44 PASS 0.051s (pinned 3.12.14, no host queries or
children); no broad repeat, no packet. Fresh Chr read-only review
SOURCE CLEAN (env fresh / parent unchanged / absolute ps / no
PATH lookup / C-locale / host-default zone; no host or
performance claim). This records the ACTUAL SOURCE FIX (child
inherits only `LC_ALL=C`, never parent credentials) versus the
UNFIXED spawn-latency problem: the 1082 census RED (Popen stage
4.93s, TimeoutExpired) is NOT solved by this change and no
performance claim is made.

ONE minimal actual smoke of the NEW helper authorized (Root
ONLY, after this intake; minimal real-system check of the
security fix, not another compilation or synthetic framework):
fixed full query, 5s job cut + 1s cleanup, outer 12s
process-group backstop; input hashes bound; sanitized numeric /
hash / lifecycle / phase metadata ONLY retained, no host argv
raws; no perf claim, no loop, no FD trace, no build, no old-cohort
retry. Spawn-latency problem stays UNSOLVED; B240 / old540 /
install600 / helper780 / 90b85 holds unchanged; no budget reset
and no new compiler retry yet. No further general supervisor
expansion. Next functional Hello still needs the current native
CLI build + boot207 + fresh Main/JAR; these checks are not
labeled as that.

Actual ONE new-helper security smoke: PASS, no retries. Root ran
the fixed full query (5s + 1s cleanup, outer 12s), no raw host
argv persisted. Scope
`S=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-census-env-smoke-20261020-3l7fig0j`,
outcome SHA
`4f4030da73cea2b5310de1c68255015a2bd1a91dc58e940084a917cf50418ad3`,
source
`608d697e9d9aa67c45ef5cb2baa89c226cb2685b20103545ba10a87ba1214120`;
actual env `{'LC_ALL':'C'}`, complete 833 rows / 0.074301s /
exit 0 / reaped closed. NOT a performance, speedup, proof that
the 1082 stall is fixed, or current resource admission. Capture
only counts / hash / lifecycle / phases. Source fix `d983cc81f`
+ 44 mocks carry; loan returned.

Operational selection (standing BUILD ownership; existing
user-offered runners 1/3/4/5, local/source preferred): runner1
PREFERRED for prospective host-only build readiness. Authorized:
ONE fresh READ-ONLY tool/resource readiness SSH, bounded 30s
total, ConnectTimeout 5, BatchMode yes, StrictHostKeyChecking
yes, no agent forward, no auto, NO failed-auth reconnect. Root
ONLY. Collect: public OS/arch, host CPU / memory / swap / disk,
and presence + hash of the EXACT already-declared GHC 9.8.4 /
make / Python / timeout / JDK paths, Nix version if safe. No env,
no secrets, no raw unrelated process args; no fetch, copy,
install, or build. This is NEW-task readiness after the prior
reconnect SUCCEEDED -- not a renaming of failed transport and
not a reuse of old caps; the existing user-offered host
authorization persists. The older "no more SSH needed" note was
operational old-cohort closure plus local preference (164), NOT
an operator ban: no exact standing operator instruction banning
THIS new read-only check was found (AGENTS.md constrains only
credential stripping, which this check respects; RESOURCE-BUDGETS
names no remote ban), so no new packet or user-approval cycle is
opened for this authorized read-only action; if such an exact ban
is produced, hold for input rather than inferring approval.
Prospective provisioning stays HOLD until concrete deps: ONLY the
48 GHC closure is authorized; pinned Make 531 was absent
historically -- do NOT fetch more tools outside the allowance;
remote Nix-daemon transfer must remain owned and bounded after
disconnect (cancellation not proven), no shared unbounded daemon
jobs. Existing Make driver required, no second pipeline. This
readiness does NOT authorize official-cache fetch or remote
compile, and does NOT reopen B240 / old540 / install600 /
helper780 / 90b85 / SSH retry. No new network job by Muse; no
framework; no source edits except these goal/status notes.

Runner1 metadata actual 55178: CLOSED, no retry. Outcome
`Rm=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-runner1-readiness-20261020-yvhg2lpt/outcome.json`
SHA
`4a3e6026ef071659628596426e96bb6745b02cf677907b56ca1e134f098ef7d5`:
15.440173s, no-output STOP (-15), local group cleanup true,
stdout 0 / stderr 0. Cause, auth, server, and remote execution are
UNKNOWN; no readiness or qualification resulted. The remote
command had NO fetch/copy/install/build; if reached, a GNU
24s/HUP-ignore watchdog bounded the read-only metadata. No
connection retry; official-cache GHC48 allowance UNSPENT, and
Make/daemon issues stay HOLD.

Chr source read-only path assessment (record only): plain
`JarMain` `bootJavaOf Nothing` reaches `gateBootJava Right`
without FullValidation; `JavaMainReader` + Admission does NOT
call Validator/FullValidation. No cached Hello and no Python on
the small ordinary route obscure this -- the boot prestage is
SKIPPED there. The later Goal29 full207 requirement (REQUIRED
before copied libs) and the explicit validated-Hello FIRST then
plain cases stay binding. Preserve ORDER; no acceptance shortcut
and no default plain-Hello bypass. The runtime/main actual
`runMainIO` milestone is still owed.

Concrete diagnosis after 1082 is DONE: exact failed Popen phase
4.929666s / 0.073560s with 5s requested and 0.071s remaining
after spawn; pinned CPython `close_fds` -> fork/exec identified,
but the actual internal cause is unproven and no safe fast path
is proved; `close_fds=False` REJECTED (would leak inheritable
fds), no FD cap weakening. The safe credential fix `d983cc81f`
is independently reviewed: 44 pure mocks PASS plus ONE actual
new-helper 833-row query PASS (0.074301s, reaped closed, source
`608d697e`, outcome `4f4030da`). This is NOT a performance repair
and NOT proof the stall is solved; no improvement claimed.

LOCAL manual retry revision (BUILD normal manual infrastructure
1 default; explicit committed operational revision per
RESOURCE-BUDGETS; no current operator approval requirement for
this precise DEFAULT 1 found; old 90b85 PENDING distinct, not
reused; no new approval packet/goal/framework): adopt ONE
explicit LOCAL manual retry for the SAME unfinished instrumented
CLI cohort -- not a new family and not a cohort renaming. B240
EXPIRED and fully charged; cumulative RESERVED 240->480, ONE
fresh 240 = 150 work + 90 cleanup, build<=120. infra0->1 MAX, no
further local retry, 0auto. EXACT SAME compiled 709-Hs/Makefile
source `3b0190ff5`; the ONLY controlled supervisor-module input
change accepted is old helper -> `d983` clean env. New owned
root, source hashes verified identical, no copied invalidated
cache, no repeated passed checkers/Java. SAME CPU60 / tree 4GiB /
24 proc / 4 cores / 32MiB ALL old-B + new, noout120, query5+1,
unknownSTOP, one heavy; fresh dynamic admission required. This
is the LAST permitted manual attempt, win or lose: NO automatic
next cohort, reset, or cause-fixed claim. All old B raws + 1922
bindings / census RED / scoped cleanup `5bc6` stay immutable and
charged; updated control inputs hash the new tested `608d`.
Any further failure STOPS and investigates external capacity
instead of another near-identical retry. Root owns freeze / GO /
review / execution; Muse NO heavy. Local-preferred user
direction after the remote check yielded no readiness. No
install / full207 / frontend / oracle / JAR / Hello in THIS
build retry. Carry 101 exact focused checks + `d983` 44 mocks /
actual query; no rerun.

Actual 34437 PASS (fact): current instrumented native CLI strict
`native-jar-build`, all 177 modules + link. Scope
`D=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-instrumented-cli-env-manual1-20261020-kn3a6koz`:
exit 0, 67.316904792s, empty stderr, peak owned RSS 761249792,
max 8, no stop. Exact `3b0190ff5` source (709 files / 7270052B;
short `19f5f6745eced96676cf9c997e8c8c4`), source receipt
`a88d9ad27d41326aba3cd9c72ee9b0829d5d1a12693458fc950b79f8a77a4840`.
Binary `D/build/native-cli/bin/jvm-unknown-java25-ghc-native`
SHA
`3f9236ed5a09b6b4d617d8995af86ba42b094090cae2c25d5462f6451ae71710`.
Terminal cleanup SHA
`c5d7ce4b36c7a987004a5c1610022f7fcb43d3e387ca283ea3de0b800a040245`,
FREE 11:18:20.642705Z: 346 IDs / 3 groups / 2679 bindings all
rehashed by Root, no drift / survivors / scratch / within hard,
all queries reaped closed, zero failed. Physical 14337620 /
33554432 includes old B. Cumulative 480 manual1 CLOSED / SPENT /
NO rerun. Old B census RED history unchanged. This is compiler
BUILD only -- not install, full207, Hello, JAR, or speedup.

FIRST qualification scope (routine BUILD; no new goal/packet/
approval): use THIS exact PASS binary (`3f9236ed…`, new
genuinely changed native candidate 177 with actual phase
instrumentation -- not a renamed retry of the unchanged old
binary). Install via the existing Make target into an owned
prefix; then full207 Java boot validation FIRST with default-off
timing enabled; then freshly supplied source -> standalone JAR /
runMainIO / actual Hello. No plain `bootJavaOf Nothing`
acceptance bypass. Old install600 / old 61564 SPENT and `b890b85` PENDING remain
distinct CLOSED/HOLD. Use existing
install/acceptance machinery plus qualified unchanged Java /
native resource inputs; no rebuild, no repeated passed 101 / 44 /
Java. Same prior install resources/caps with bounded work +
cleanup (600 total incl 90 cleanup, CPU60 / tree 4GiB / 24 proc /
4 cores / 32MiB ALL physical, noout120, query5+1, one heavy,
fresh dynamic admission, 0auto). Root freezes exact source /
resource / profile bindings, reviews, admits, and runs one
heavy; Muse NO heavy / SSH. Carry old failed swap and observer
diagnoses, do not claim solved; actual timings should localize
the next blocker. Preserve full207 and refusals; do not alter
validation acceptance.

Actual 40079 install FIRST: FAILED before any validation or
frontend. Scope
`E=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-instrumented-installed-hello-first-20261020-54movgfy`:
`make install-native-cli test-x` says the passed D binary is not
executable (.198655s, exit 2, no resource stop), but the actual D
exact `3f9236ed` binary is mode 0755 / X_OK true, unchanged.
Concrete Root composition bug: E `build.sb` copied the accepted N
acceptance-only profile, omitting 3 process-exec allowances
present in the accepted P install profile -- the exact D source
binary, the exact new prefix `bin/...new`, and the exact new
tools supervisor. N intentionally did not reinstall, so the N
profile is wrong for install. Fix: restore the accepted P
`build.sb` with root/D-path rebase, no invented wider
permission. Failed E terminal
`469afe41480774269bbfcec819463e8a17786464ad0a072e9df89150368d0f0a`,
CLEAN FREE 11:28:17.101344Z (2 IDs / 2 groups / 2910 bindings /
no drift / scratch / within hard); no full207 / Hello. The
existing P install .1667s PASS carries, meaning this failing-first
E shows omitted permissions.

ONE diagnosed manual infra1MAX continuation WITHIN the SAME
original 600 (routine BUILD default-1 explicit operational
revision; no approval packet; old 61564 SPENT / 90b85 PENDING
distinct): start 11:28:12.730234Z, work cut 11:36:42.730234Z,
hard end 11:38:12.730234Z with 90 cleanup. NO fresh window,
reset, credit, cap change, auto, or further retry. New owned
controller root preserves frozen E and charges ALL E + new
physical 32MiB; uses SAME 381 test / resources207 / `3f9236ed`
binary / current Make and the EXACT P installation-profile
restoration. Fresh admission after delta static review; then
install, then full207 explicit timed Hello, copied JAR twice;
optional plain/changed cases only if time remains. All other
caps unchanged: CPU60 / tree 4GiB / 24 proc / 4 cores / query5+1 /
noout120 / one heavy. Root prepares, freezes, reviews, runs.
Retain old E raw failure and all bindings. If the timer expires,
do NOT make another window.

Actual 32702 (fact): M scope CLOSED, original 600 / manual1MAX,
NO FURTHER RUN.
`M=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-instrumented-installed-hello-manual1-20261020-126dwhxr`.
Install PASS (.222522750s, exit 0, exact `3f9236ed`).
Explicit 207+Hello FAILED (99.469231417s, exit 1, NO resource
stop, peak 1837989888 / max4). Error: RunExecutor supervisor126
generic usage/launch/toolExec/protocol/drain/reap -- NOT proof
of which cause. Version tool END .165119s, but NO validation-tool
BEGIN. Full207 / JAR / Hello UNRUN = failed acceptance; plain /
changed UNRUN. Terminal
`e68a68a0b3ab571d89052254f886d6d88f33c9c353af02cef5a2f669acfa9eba`,
FREE 11:33:41.737625Z: 514 IDs / 208 groups / 4014 bindings
rehashed by Root, no drift / survivors / scratch, all census
reaped closed, zero failed, within hard, physical 13485528 of
32MiB incl old E. Wording correction: the 40079 profile failure
(failing-first: omitted permissions) is preserved; the actual P
install 84968 is POSITIVE, not failing-first (the contrary 229
summary wording is corrected here, history otherwise untouched).

Default-off instrument-first data now ACTUAL (no speedup claim):
BootJavaPreDigest 34.242924s; Snapshot 32.309474s; DirSetup
.004538 + .000256; VersionTool .165119s; whole BootJava
98.410640s. NO validation-tool interval exists: do NOT assign
the remainder (~31.7s) to Java validation. Source shows the
version step's mandatory post-digest checks run OUTSIDE the
version-tool interval.

FP diagnosis (read-only, no children/probes/writes, 5min bound):
retained FP SDK author `v112_java_check_fixes` diagnoses 126 from
M retained scratch + BootValidatorRun / SupervisedCapture. Wait
for the actual diagnosis before changing any semantic cause;
Root relays. Most raw inner stderr may not be retained: do not
invent. A ready defect/source fix must preserve protected
refusals, resources, and oracles. NO new run or window now:
diagnosis, then source fix, then focused source checks first; do
not rename the closed retry.

READY measured source lane (independent of 126; Chr SDK retained
author `native_clz16_source`, idle after diagnosis): LOAN
reserved to Chr in an isolated worktree -- Root tasks the author
after this loan; Muse does NOT duplicate via workflow. Exact
paths: `native-hs/native-driver/SourceToJar.hs` (production
slice ONLY) + NEW focused test file (proposed
`native-hs/native-driver/SourceToJarVerifierCheck.hs`; Root
confirms the name at tasking). Slice: thread the EXISTING
`ResourceVerifier` (batched; already constructed at JarMain
374-377 and threaded as `Maybe` through the `*WithVerifier`
workers) into the BootJava pre/post digest steps when supplied.
Small interface reconciled: call site 624 (`runStagesWorker`)
has `verifier` in scope; call site 1860 (`gateBootJava`) has
none -- its library legacy unwired-`Nothing` behavior stays
unless Root's tasking says otherwise. Preserve: legacy
`validateBootDocsJava` wrapper + provider path, missing-provider
refusal, cancellation, immutability, BootJavaPre/Post phase
labels, existing `PipelineDigestBatch` / `ResourceDigestBatch`
ordered cardinality / NUL echo / hash / expectedSHA / refusal /
EOF / caps; no cache, no new crypto, no new protocol or
framework. Acceptance (source): complete callback/snapshot
parity tests -- pre AND post fresh (not memoized),
mismatch/refusal, legacy provider, default-off timing. The new
acceptance measurement afterward determines benefit; snapshot
32s untouched for now. Muse owns shared Make/API integration on
delivery; FP diagnosis (BootValidatorRun/policy) stays a
disjoint lane. Writers on tasking: Root + Muse + Chr = 3/6, SDK
cap respected, one heavy Root, no heavy Muse; FP idle retained,
Upstream idle, no Muse descendants. No approval packet, goal,
framework, or repeated broad checks; no push.

Chr lane now ACTIVE IMPLEMENTATION under the `d1fb571fe` loan:
fresh WT `/private/tmp/jvm-ghc-boot-resource-verifier-20261020`,
branch `agent/grok/0029-boot-resource-verifier-20261020`, base
`d1fb571fe`, author `native_clz16_source`. ONLY
`SourceToJar.hs` + NEW same-directory
`SourceToJarVerifierCheck.hs`. Existing `ResourceVerifier`
through the actual boot gates / all `WithVerifier` routes;
legacy wrapper + `bootJava` Nothing unchanged; no snapshot
optimization. Root clarified: do not leave actual auto / prune /
pair unwired; shared Make at intake by Muse; no heavy by the
writer; source + regressions commit pending.

FP 126 read-only diagnosis COMPLETED: the actual failure is the
version-pin LAUNCH path, not validation; exact cause UNKNOWN.
Critical correction: `ProcAdapter.mapSupervisorExit126`
UNCONDITIONALLY contains the literal `[0x52,0x45]` generic
text. That does NOT prove an actual RE protocol was observed or
that execv failed -- retraction requested; no separate protocol
record found so far. Do NOT record RE / READY / execv as fact.
Captured compiler stderr (1470B) plus M retained inputs / outer
argv do NOT record internal tool argv or streams.
`BootValidatorRun.launchTool` (~414-429) discards coStderr /
coStdout when coProc is ProcRefused and returns only the generic
reason -- so the inner diagnostic is irretrievably lost in M.

NEXT small runnable diagnostic source slice, independent of Chr:
LOAN reserved to retained FP author `v112_java_check_fixes` --
Root creates the fresh isolated worktree and tasks after this
loan. Exact paths: ONLY
`native-hs/boot-validator-cli/BootValidatorRun.hs` + one NEW
focused diagnostic-check file (proposed
`native-hs/boot-validator-cli/BootValidatorDiagCheck.hs`; Root
confirms the name at tasking -- narrow existing RunCheck test
additions are the alternative only if Root so tasks). Slice:
preserve ALL generic ProcAdapter maps / protocol / status /
refusal meaning / strict stream EOF / tail / caps / UTF8 /
cancellation / post-digest precedence. On ProcRefused keep the
HARD refusal, and add bounded escaped diagnostic context from
already-captured stderr ONLY when its completeness is valid;
report unavailable / incomplete without pretending a prefix is
complete. No argv / env dump, no secrets; known outer tool path
may be fine but is not required. Keep the original exact message
when no extra context is feasible. Tests (failing-first):
new-context-missing, then positive / error / invalid-UTF8 /
capped-tail / non-EOF / long / control-chars, plus unchanged
ProcOk / Exit gates. Reuse `requireStream` / decodeUTF8; no new
process framework and no C protocol change. A pure helper
exposed at the test boundary is acceptable ONLY if the actual
`launchTool` case uses it; tests must hit the live conversion
boundary, not a detached mirror. Actual 127/126 cause stays
UNKNOWN until a future authorized run captures it; no
source-fix claim beyond the diagnostic loss. This is a concrete
producer gap / user-diagnostics goal, not an infrastructure
packet. No C supervisor changes NOW; do not expand a new errno
channel or protocol before needed. No new heavy, window, or
probe while original 600 / manual1 stays closed: source-only
work plus the existing focused later batch at Root. Two
independent writers (SourceToJar vs BootValidatorRun) with Muse
integrating only shared Make. Total Root + Muse + 2 SDK = 4/6;
unavailable pending_init CLOSED, no reset. No history, full
review, approval packet, new goal, framework, or push.

Chr verifier slice INTAKEN (`5b1737330`, author-preserving
cherry-pick of `1d79e0248`; exactly 2 loaned paths, 151+/8-;
production hunk threads the existing verifier through direct +
auto + pruned gates with legacy `validateBootDocsJava` =
`...WithVerifier Nothing`, `bootJava` Nothing still skips, and
pre/post labels, provider requirement, cancellation, and
post-compare untouched; new 126-line check holds 4 seam cases
with no tool launches). Shared wiring by Muse: ONE normal
documented `native-boot-resource-verifier-check-build` mirroring
the verifier-check strict closure/flags/packages with the new
entry and separate owned obj/dumps/bin (dry-run resolves; own
`.PHONY`/`.NOTPARALLEL`, aggregate list untouched per template).
Haskell compile/check/measurement UNRUN; default-off timing
module unchanged; no improvement claim. Root batches affected
checks with the next diagnostic slice, then CLI qualification
as warranted; no per-commit broad gates or approval packets.
Carry 101/44/Java unchanged. FP diagnostic lane stays ACTIVE and
disjoint (delivery awaited before its Make target). Original M600
/ manual1 CLOSED, no repeat. Active: FP implementation + Muse
integration; Chr completed source, integrated, awaiting
Root review with the batch. Writers Root + Muse + 2 SDK = 4/6
max, heavy FREE. No push.

FP diagnostic slice INTAKEN in order (`406029c9e` then
`dc5b9e1e5`, author-preserving; exactly 2 loaned paths, 93+/2-
then the followup `results <- sequence` monadic-binding fix with
all 8 assertions preserved; no prior build/test). Production
adds exported `refusalDiagnostic`: HARD ProcRefused refusal kept
(`supervisor refused: ` + take 256), bounded escaped stderr
context (<=256 after escaping) ONLY when `requireStream`
succeeds AND local `decodeUtf8` strictly decodes AND text is
non-empty; incomplete / capped / malformed / empty preserve the
old generic message exactly. Success, nonzero-exit, post-digest,
lifetimes, cancellation, ProcAdapter text/protocol unchanged; no
argv/env/C changes; cause stays UNKNOWN with the RE/execv claim
explicitly retracted. Shared wiring by Muse: ONE documented
`native-boot-validator-diag-check-build` (same base/directory/
filepath/unix closure + native-pipeline as the run check, entry
`-main-is BootValidatorDiagCheck.main`, separate owned
obj/dumps/bin; test prints 8 PASS + footer to STDERR
intentionally, empty stdout, exit 0 iff 8 true; Chr check 4 PASS
stdout/empty err; RunCheck68 stderr unchanged). Wiring review
fix by Muse: the verifier target gains `-inative-hs/resource-
digest-batch` (SourceToJarVerifierCheck imports
PipelineDigestBatch, which imports ResourceDigestBatch);
existing default-off timing module unchanged. Test counts: new 4
+ new 8 + affected existing Run68 = 80 controls.

Routine FIRST changed-source focused batch (normal BUILD; no new
goal/packet/framework; no per-commit broad gates): ONE Make
sequential build of the 3 targets
(`native-boot-resource-verifier-check-build`,
`native-boot-validator-diag-check-build`,
`native-boot-validator-run-check-build`) then the 3 native check
binaries. FIRST new helper 360 total = 270 work + 90 cleanup,
build<=120 / check 20 each, 0infra 0auto, no other cap change:
CPU60 / tree 4GiB / 24 proc / 4 cores / 32MiB ALL, noout120,
query5+1, unknownSTOP, fresh dynamic admission, single heavy
Root. New actual product source + tests -- NOT a reset of old
M600/manual1 or D480. No CLI / install / full207 / JAR / Hello
under THIS focused batch; a future full candidate only after the
checks. No repeated unchanged broad gates (Timing33, env44,
Java, oracles carry). Root freezes bounds/inputs and executes;
Muse NO heavy. Both authors completed source awaiting
qualification, Muse integration, Root batch prep; no queued or
idle work counted as active. Authors retained through fixes. No
push.

Actual 13484 (fact): P FIRST 80-helper batch STOPPED before any
suite. Scope
`P=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-boot-helpers-first-20261020-wyfeffg5`:
the full-177 verifier build reached 135/177, then phase-deadline
-15 at 115.259840s; peak 375455744 / max6, NO compiler error.
The guard explicitly stops when job-deadline-now <= 5.25s with a
120s job, so ~115s is expected; no CPU / RSS / census failure is
established. 134 `.o` + 135 `.hi` remain; the last module has no
`.o` -- normal GHC dependency handling must rebuild the
incomplete one. The original single Make grouped all 3 build
targets under ONE 120s job (too short for the measured cold
closure); no checker or binary qualified. P terminal
`952a55cc8d7e8c279b90a214c9ad607cfbf6f2a56581e655fac8c5895e270758`,
FREE 11:58:11.344021Z (271 IDs / 3 groups / 1921 bindings / no
drift / survivors / scratch / all queries closed). Root is
verifying full hashes / physical now. Original 360 0infra CLOSED
/ fully charged, no relaunch.

ONE precise manual continuation (BUILD normal default manual1;
explicit committed operational revision per RESOURCE-BUDGETS; no
operator approval required for this precise default found;
unrelated 90b85 / 61564 not reused; no approval packet, new
goal, framework, or old whole-packet review): cumulative
reserved 360->720, fresh 360 = 270 work + 90 cleanup, 0auto, NO
further retry. No other cap change: CPU60 / tree 4GiB / 24 proc /
4 cores / 32MiB ALL old-P + new, noout120, query5+1,
unknownSTOP, one heavy, fresh dynamic admission. THREE
SEQUENTIAL per-target Make build jobs, each <=120, with the
overall 270 work clamp remaining; then the 3 check binaries
(4+8+68). SAME exact `c24114dd5` source, toolchain, packages,
flags, Make. Reuse IN PLACE the owned P source + P build partial
objects -- NOT copying or moving cache: same absolute cwd /
BUILD_ROOT / dump / obj paths keep GHC fingerprints intact, no
flags / environment / package change. New owned controller /
raw / scratch; frozen P control / raw / source untouched, only
P build explicitly mutable continuation outputs. Hash / source /
tool / argv and paired 134 `.o` / `.hi` preimages bind before
continuation; the unpaired incomplete 135 `.hi` is NOT claimed
complete and GHC --make handles the missing object. Preserve
originals and all old P physical charged 32MiB. The earlier
copied-cache FlagsChanged failure stays retracted -- this is an
exact in-place resume, no cache copy. If assumptions fail or
anything else fails, STOP: do not relabel the cohort or open a
further window. No performance or speedup claim; no CLI /
install / 207 / JAR / Hello. Root prepares, reviews, censuses,
GOs, and executes; Muse NO heavy. This is not new semantic
implementation; authors retained for compiler/test fixes if
needed. Read-only partial-cache / scheduler checks may overlap,
but no heavy or raw source writes. No push.

Actual 78475 SUCCESS (fact): c241 helper 80 -- 4 resource
verifier + 8 diagnostic + 68 affected Run, exact stream checks /
hashes PASS. Scope
`Q=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-boot-helpers-manual1-20261020-vy26xkhd`,
`focused-helpers-outcome.json` SHA
`a8cae2cc1c8274455af4e5bb70e29c9f5f71113ab882a1b3179f7523b446310a`.
Builds 28.117238 / 5.630954 / 9.128561s; tests .458401 /
.364962 / .430434s; exit 0, no stop. Normal GHC resumed the 135
in place (no copy, no skip); all 268 preimages. Terminal
`5ded85758f2eca442a62e523f5b5bb1eb38ac4df1da24212dcb3b6f844f4b552`,
FREE 12:10:53.244438Z (158 IDs / 13 groups / 2010 bindings / no
drift / scratch EMPTY / fd 4). Q720 manual1MAX CLOSED / SPENT /
no further retry; P original 360 fully charged, failure
preserved. No CLI / full207 / JAR / Hello or speedup claim.

Current-candidate build adopted (routine BUILD; no new goal /
packet / framework): Root prepares the existing bounded wrapper
for ONE actual `native-jar-build` of current `c241` source (new
source has batching + refusal diagnostics -- this is changed-
candidate qualification, not a retry of unchanged M). Proposed
300 total = 210 work + 90 cleanup, build 180 (previous cold
helper ~143s showed the first 120 too short; latest CLI 67s).
0auto 0infra for this FIRST current candidate; SAME CPU60 / tree
4GiB / 24 proc / 4 cores / 32MiB ALL, noout120, query5+1,
unknownSTOP, fresh dynamic admission, one heavy. Preserve prior
D480 / M600 / helper720 closed, 90b85 PENDING, and all holds; no
budget reset. No source / Make change needed. Root will run;
Muse NO heavy. Installation / full207 acceptance can follow
normal current-BUILD candidate qualification after the exact
binary, with its own bounded run -- not under old closed M. Do
not claim the 126 cause fixed by diagnostics.

Actual 58821 CLI PASS (fact): current `c241` native CLI, ALL 177
modules + link. Scope
`Z=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-batched-diagnostic-cli-first-20261020-y5jrcmaz`:
exit 0, 103.64415454212576s, empty err, no stop, peak
678051840 / max8. Binary
`Z/build/native-cli/bin/jvm-unknown-java25-ghc-native` SHA
`8b5d0473af8dd25a5c7fe417de15b4881a9564dd0b3a0e87903e745c6f377dfd`.
Source 711 / `c241` / receipt
`cc4ac6cc0c598c5798f174399319aeae51d2bcb03a6a220dccbb84c6cf45ad05`.
Terminal
`e1756db51e3b07203051b3a57edeed3e8a467781dab713b3ab26833bb5b00901`,
FREE 12:18:37.459627Z (353 IDs / 3 groups / 1924 bindings / no
drift / survivors / scratch / all queries reaped closed).
CLI300 / 0infra CLOSED, no rerun. This is build PASS only: no
207, Hello, compat, or performance claim.

FIRST changed-candidate install/full207/Hello qualification
(routine BUILD; no approval packet, new goal, framework, or
review clock): install the EXACT passed `8b5d` binary via the
existing `install-native-cli` Make target into a NEW owned prefix
with the EXACT accepted M install profile rebase (source binary
/ `.new` / tools-supervisor exec rules preserved). SAME existing
381 source controls / resources207 / pinned tool bindings /
actual test
`NativeBootJavaInstalledHelloPipeline.test_explicit_boot_java_hello_twice`
FIRST, with `--timings` / `--boot-java-deadline-ms 60000` /
heap 2g / path `/usr/bin:/bin`. The old copied receipt remains
path-STALE; actual full207 is REQUIRED before library use.
Then optional plain Hello01 / changed-greeting02 ONLY if work
time remains. Actual JAR / runMainIO / copied-outside-checkout /
two launches / cleanup assertions unchanged. No auto validation
or native-parity claim. Bounded scope: 600 total / 510 work / 90
cleanup; install 60 / primary 390 / plain 120 / changed 180,
CLAMPED to the overall cut. 0auto 0infra. SAME CPU60 / tree 4GiB
/ 24 proc / 4 cores / 32MiB ALL, noout120, query5+1,
unknownSTOP, one heavy, fresh dynamic admission. No rebuild /
check reruns / network. Current candidate changes batching +
refusal diagnostics: this is changed-candidate qualification,
NOT a reset of old D480 / M600 / helper720. Prior failures,
caps, 90b85 PENDING, and 61564 SPENT preserved. Root prep /
review / census / GO / execution; Muse NO heavy.

Actual 90929 FIRST (fact): changed-`8b5d` install600 STOPPED
BEFORE any install or test child. Concrete Root prep bug: the
current M guard requires `p['installed_native_binary']` and
`p['compiler_profile']`; Root reused the older P plan missing
BOTH. Guard `KeyError: installed_native_binary` -- NO
installer, compiler, or validator ran. NOT a product 126
failure. Scope
`F=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-batched-diagnostic-installed-hello-first-20261020-mv7_mdpm`.
Terminal
`9208962402436a9ff88fef2cfcae334a83b8e8b71835f95ed61da82b775c5127`,
FREE 12:21:49.787666Z (1 ID / 1 group / 2907 bindings / no
drift / scratch EMPTY / queries closed). Physical 3930249B.
Exact 600 ORIGINAL: start 12:21:43.974222Z, work cut
12:30:13.974222Z, hard end 12:31:43.974222Z, 90 cleanup.

Precise tested manual infra0->1MAX continuation WITHIN the SAME
fixed original 600 (normal default-one infra correction after
concrete diagnosis; not frozen 90b85 or user 61564 retry; no new
goal, approval packet, or framework): NO time or cap reset, NO
further retry. Restore the 2 required fields to the owned
installed command / compiler profile using the exact accepted M
roles. Check ALL literal `guard p[key]` fields via AST plus the
known runtime-injection keys before GO, with exact
env-command==installed and env-profile==profile assertions; no
weakening the guard. New owned G control / raw / scratch /
prefix; SAME `8b5d` binary / 381 source at `151f733f1` / 207
resources / test assertions / all caps. All old F physical
charged 32MiB and input bindings preserved. Dynamic fresh
admission still mandatory; remaining original work >110s else
STOP unrun. Current 80 checks + 177 CLI build PASS retained; no
rebuild. Root prepares (full schema check + FP fresh read-only
delta), GOs, and executes; Muse NO heavy.

Actual 51153 (fact): G install PASS (.617663s, exact `8b5d`);
primary full207 Hello FAILED (106.3478796s, exit 1, NO resource
stop, peak 1849327616 / max4). New diagnostics exposed the EXACT
failure: `env: /usr/bin/sandbox-exec: Operation not
permitted` + `supervisor: tool-terminal si_code si_status 1
126`. Version tool .167945s, NO validation-tool BEGIN. The exact
outer compiler `.sb` has NO sandbox-exec process-exec rule (all
rules read); env + java allowed. Thus the observed denied exec
stage is `/usr/bin/sandbox-exec`; the prior unobserved RE
inference stays RETRACTED. No full207 / JAR / Hello; optional
UNRUN. G terminal
`cd0447e3e4dfa662f7cb2ae37df8b67d901eb1bb09f23169964d5ee13868fd73`,
FREE 12:27:36.736278Z (174 IDs / 75 groups / 4006 bindings, all
rehash PASS, no drift / survivors / scratch, all queries
closed, physical 12941939B). SAME 600 / manual1MAX CLOSED /
SPENT, NO further full attempt under it. F schema RED and both
historical failures preserved. Current compiler + 80 checks PASS
carried.

Actual timers, new run: predigest 2.065579s, snapshot
68.975018s, version .167945s, whole 104.532827s; remainder
post-hash ~33s. Old: predigest 34.24 / snapshot 32.31 / whole
98.41. Different host/cache conditions; NO controlled speedup
claim, snapshot worse; no end-to-end improvement established.

Actual 58683 focused nested probe (fact): retained FP ran ONLY
the new selector once through the existing 8s/CPU3 helper
(pinned Python, 35s timeout): FAIL exit 1, wall .410791958s,
empty stdout. Negative omission behaved as expected; positive
exact-exec reached inner sandbox-exec but failed 71:
`sandbox-exec: sandbox_apply: Operation not permitted`.
Evidence
`/private/tmp/jvm-boot-validator-nested-selector-20261020-6047/
{stdout.txt,stderr.txt}`. NO rerun / edit / skip / PASS. Failed
positive preserved; no oracle weakening. Old 9 write checks not
run this leg.

PRIMARY proof, exact pinned Apple SDK 14.4 header
(`/nix/store/v73qn1...-apple-sdk-14.4/.../MacOSX14.4.sdk/usr/
include/sandbox.h`, lines 23-26): sandbox_init says if already
in a sandbox the new profile is IGNORED and it returns ERROR
(same in host 26.5 SDK). Thus the nested apply cannot be
qualified by adding an exec permission -- this is a concrete
launch-boundary architecture bug in our test/driver
composition, not a host OOM/auth cause. Do not invent one.
Fresh read-only adversarial review commissioned BEFORE any
decision (workflow, one read-only child): smallest viable flat
/ per-stage sandbox boundary preserving the actual validator
global write-deny + network-deny + all 9 negative oracles,
bounded children, owned outputs, and the real full207 +
installed-CLI user path. Trusted compiler-owned orchestration
vs untrusted frontend/codegen/validator/program-child roles
explicit; never silently skip the inner policy, trust an env
assertion, or bypass FullValidation. No unsandboxed-compiler
acceptance or receipt shortcut without a real explicit goal
revision preserving acceptance meaning. Interface / owner /
path map first; writers depend on it only after the reviewed
decision is committed. No further full attempt, no approval
request; G600/manual1 CLOSED.

Snapshot lane clarification: the conditional-clear obligation
"cost is alloc-bound" is NOT proven by the 69s phase time or
the 1.849GiB RSS -- hypothesis only. Source implementation
must FIRST add default-off capture/write/compare timing (or
use a bounded HOST RTS allocation measurement) BEFORE any
storage change; no optimization from code intuition. This
instrument-first lane proceeds independently without
displacing the launch-boundary fix. FP retained for correction
+ flat-boundary regression; the failed nested positive will
NOT become PASS by weakened expectations.

Flat-boundary review COMPLETE (workflow 01a15959, one
read-only child, 27 tool calls, complete:true). Verdict:
REJECT-AS-ACCEPTANCE-PATH, with the shape confirmed. The
flat single-level chain (supervisor -> env -> sandbox-exec ->
java, fixed policy, owned outputs, digest pins) is correctly
formed: trust roles explicit (orchestrator trusted, Java
ValidatorCli+JVM untrusted child), inner policy unweakened (9
negatives hold, Darwin-without-policy refuses), no
FullValidation bypass (digest-break dominates, env never a
verdict input), children bounded, outputs owned. Interface map:
BootValidatorSandbox.hs (fixed policy + argv) +
BootValidatorPolicyFile.hs (materialize) +
BootValidatorSnapshot.hs (snapshots) + BootValidatorRun.hs
(plan + flat argv + supervised launch) +
SourceToJar.hs:1894-1950 (caller binding); no broker /
framework / Nix change. REJECT reason: the real-user leg is
unwired and never executed -- installed CLI does not call the
opt-in leg and both sides self-report UNRUN -- so wire +
execute before acceptance. Three items unresolved (207 count
unconfirmed in scoped reads; SDK header absent from checkout;
JVM under deny-write unobserved). Noted tension: the
committed FP nested positive (test:259-264) asserts a nested
launch that the SDK premise says cannot work -- that positive
leg IS the failing-first evidence (58683 exit 71), preserved
as failure, not a passing claim.

CORRECTED DECISION (240): the older "concrete next small
seam" nested-probe proposal is SUPERSEDED -- historical only
(original text preserved in git history), must not be
implemented. The nested composition is abandoned AND the
nested positive will never be re-run or "fixed" -- the
pinned SDK forbids re-init, so no sandbox-reinit workaround
exists. Correction to the review wording: the opt-in leg is
NOT unwired -- G51153 proved the current installed CLI with
the explicit triple DOES enter BootJava, snapshot all 207,
and run the version tool before the env exec denial. What is
UNQUALIFIED is full validation + the flat caller topology,
not opt-in entry presence. The exact G207 index / source /
tool bindings already read carry forward; no re-read. The SDK
header being outside the checkout is evidence provenance, not
a new gate. Reject-as-acceptance (unrun) does not reject a
design safe enough to implement.

ACTIVE next step -- minimal flat/per-stage launch, using only
existing seams (no new broker/framework/Nix, no acceptance-
meaning change hence no scope revision):
- Trusted orchestrator: installed native CLI driver; owned /
atomic file ops (makeOwnedDir 0700, O_EXCL 0400 snapshots,
discard-on-failure). Each untrusted tool/program child gets
its required policy ONCE from outside that child: env -i
outer, exactly ONE sandbox-exec level wrapping the absolute
Java tool argv (sandboxedArgv/runToolArgs), fixed deny-write
+ deny-network policy staged OUTSIDE the snapshot stage
(sandboxPlan refuses Darwin-without-policy and
policy-inside-stage), supervised launch with timeout+cpu+caps
and cancel grace. No silent policy bypass, no env trust, no
FullValidation skip, no broad network/write exception.
- Frontend/codegen/assembler: arbitrary Haskell/TH/plugins
stay inside the existing pinned frontend/tool bindings (HOST
GHC 9.8.4, qualified frontend pins carried); no new subset
claimed here, no escape from the documented child
restrictions.
- The REAL one-line outer fix (distinct from the disproven
nested-test fix): the Root-owned outer test/compiler profile
permits exec of `/usr/bin/sandbox-exec` for the single flat
level; all deny/network/write/resource rules preserved.
- FP loan (replaces the nested loan): the SAME single test
file (+ one disjoint per-stage helper ONLY if disjoint and
needed) for a FLAT-boundary regression + focused runtime
probe -- single-level supervisor->env->sandbox-exec->java on
the version shape first: exact argv order pinned, 9
write-path negatives + network-deny preserved, policy-
outside-stage asserted, NO nesting anywhere in the launch
path. The committed failing nested positive stays untouched
as historical failing-first evidence; the new flat positive
is a separate case. Integrator (Muse) owns ONLY shared
SourceToJar/JarMain/Pipeline/Make wiring if the probe
requires it; helpers stay disjoint; seam frozen before
consumers.
- Full Hello stays CLOSED under exhausted 600/manual1; no
further full window until a real change + probe passes.

SHARED SEAM IMPLEMENTED (241, source-only, UNRUN): 4 finite
phases BootSnapshotRead/Write/Reread/Compare + labels
boot-snapshot-read/write/reread/compare in PipelineTiming
(phaseName total, no other matcher); 5 focused controls in
PipelineTimingCheck (4 render + ordered nesting inside the
outer snapshot interval, count 33->38); standalone Make
target native-boot-validator-snapshot-timing-check-build
(closure boot-validator-cli + native-pipeline,
base/directory/filepath/unix, separate obj/dumps, NOT wired
into aggregates until the loaned source lands). BootValidatorRun
wiring to snapshotDocumentsTimed deliberately NOT touched:
the symbol does not exist in-tree (lands with Chr intake);
referencing it now would break the build. Wiring stays
scheduled with intake, preserving the outer interval and
cancel handoff.

CALLER BOUNDARY -- exact unresolved semantic decision (no
patch written, no recital): the nesting lives ONLY in the
acceptance harness (basics._compile/_run_compiler wraps the
WHOLE CLI in the outer profile; BootValidatorRun then adds
the inner level -> 71). The product path (user runs the CLI
directly) is already flat. Allowing sandbox-exec in the outer
profile does NOT flatten anything. No in-CLI flag or env
sniff can distinguish nested-vs-top (env is untrusted; a
--no-sandbox flag is a bypass footgun), and merging the two
policies still re-inits. Two honest options, decision owed
before execution: (a) sibling-stage protocol -- validation
leaves the CLI process (new entry, controller runs the java
stage single-level, digests connect stages; needs explicit
Goal29 revision); (b) trusted-CLI revision -- boot legs run
the CLI unsandboxed-but-supervised (single inner level only),
explicitly accepting in-process TH/plugins unbounded in the
revision while keeping every other oracle. FP's flat-component
probe qualifies the component only, never the user path.

DECIDED DIRECTION (242, pending seam review before
execution): local PER-STAGE POLICIES through the existing
typed request route -- no new worker, broker, serialized IPC,
or acceptance waiver. Trusted native CLI orchestrator owns
atomic stage/publication and binds the exact original tool
paths; the actual wrapper argv stays recorded. General
compiler policy applies ONCE to frontend/TH/codegen/assembler
children; the validator fixed global readonly policy applies
ONCE to the java child; each via existing typed
Pipeline/ProcAdapter requests (SupervisedRequest, RunInput,
sandboxPlan). The caller harness supervises and bounds the
orchestrator but never wraps the WHOLE orchestrator in an
outer sandbox. The normal installed command auto-discovers and
renders compatible policies from installed tools plus
source/owned output paths -- no manual profile arg, no user
knowledge required; bounded untrusted children and deny-network
preserved. If the existing request route cannot carry this,
the implementer names the EXACT API obstacle -- no false
choice between a broker and unbounded TH, no waiver.
FROZEN CONTRACT for the seam: a small private policy/argv
helper if needed (FP authors helper + tests in the loaned
file; integrator owns shared SourceToJar/JarMain/Pipeline/
Make wiring only). Order: freeze -> fresh read-only
adversarial review of ONLY the consequential changed seam ->
helper/tests -> meaningful probes. If acceptance execution
ordering needs revision, an explicit Goal29 revision lands
BEFORE execution. Closed 600 untouched: no full attempt until
a real change + probes pass.

SEAM REVIEW VERDICT (workflow 01a15972, complete:true):
REJECT with a precise fix (strongest defect: ambient env
inheritance on the Pipeline frontend path -- executeFile
inherits env, no env -i unlike the validator prefix -- lets
TMPDIR/GHC_* redirect compiler/TH writes around any
argv-prefix policy). CLEAR requires the corrected shape
below; no other design change. Findings carried: wrapping
targets the SupervisedRequest BEFORE runCaptured (never the
:253 receipt call); TH confinement reduces to allowlist
breadth (new surface, stated honestly); roots come ONLY
from plJstgOut/plPublish, never argv parsing (confused
deputy); refusals owed are non-Darwin, canonical root
(canonicalizePath + resolved==path, lexical check is
symlink-blind), policy-outside-owned-root, staging failure,
root symlink/ownership/emptiness/mode-0700, TMPDIR/GHC_*
pinning. Unresolved carried: exact GHC-needed writable paths
(package db, tmp, caches) and future driver spawn sites.

CORRECTED FROZEN CONTRACT (CLEAR condition, FP loan scope):
new private helper module + one check file ONLY (suggested
native-hs/boot-validator-sandbox/CompilerPolicy.hs +
CompilerPolicyCheck.hs; no shared edits):
  compilerPolicy :: [FilePath] -> String
  wrapCompilerArgv :: [FilePath] -> FilePath -> [String]
    -> Either String [String]
ownedRoots -> profilePath -> toolArgv -> env -i prefix +
sandbox-exec + TMPDIR forced inside owned roots, fail-closed
otherwise. Deny-network; writes confined to owned roots;
policy file staged outside child-writable roots (validator
precedent). Integrator (Muse) owns shared Pipeline call-site
wrap + Make wiring ONLY after delivery + intake review. FP
implements + tests; intake re-reviewed normally. No broker,
no IPC, no waiver, no TH-bounding claim beyond the
allowlist.

TECHNICAL REVISION (245, genuine -- FP's real blocker, not
a new packet): the pure helper as frozen CANNOT grant reads.
Under deny-default the compiler cannot read its
dependencies, package DB, source/JSTG roots, headers, or
toolchain without caller-bound READABLE paths; granting
ownedRoots as reads would make inputs WRITABLE, and
allow-default + deny network/writes would grant arbitrary
user reads (loan violation). REVISED frozen types --
separate explicit lists, all from caller request/install
fields canonicalized ONCE by integrator-owned IO (pure
function proves no symlink/uid/0700/emptiness; those checks
stay in the shared IO staging discipline):
  data StageInputs = StageInputs
    { readablePaths :: ![FilePath]  -- caller-bound inputs, read-only
    , writableRoots :: ![FilePath]  -- caller-owned outputs/stages
    , allowedExecs  :: ![FilePath]  -- tool + supervisor + env/sandbox-exec literals
    , pinnedEnv     :: ![(String, String)]  -- exact env incl. TMPDIR forced inside owned roots
    }
  compilerPolicy :: StageInputs -> String
  wrapStageArgv :: StageInputs -> FilePath -> [String] -> Either String [String]
profile bytes rendered from all three lists (deny default,
deny network, reads confined to readablePaths, writes to
writableRoots, exec to allowedExecs); argv wrapped
env -i + pinned env + single sandbox-exec level, fail-closed
otherwise. Spawn-site rule (verified against actual
callers): bindTool ORIGINAL frontend first; wrap the
SupervisedRequest BEFORE runCaptured at every site
(Pipeline frontend, prune invocation x2, driver
checkJava25/runStage, digest batches; validator already
done); receipt keeps ORIGINAL tool plus actual wrapper argv
reported, never mismatched identity. Policy-file staging
lifetimes reuse the existing validator-policy discipline.
No manual policy arg, no ambient GHC_*/HOME/TMPDIR escapes,
no arbitrary-arg derivation (confused deputy). IO
canonicalize/symlink/uid/0700/empty checks are
integrator-owned shared code, NOT the pure helper.

READ/EXEC/ENV SEAM REVIEW (workflow 01a15979,
complete:false -- verdict is "not yet implemented," which
is exactly the FP loan scope, not a block): the delta
helper is absent from the tree, so every caller today
passes attacker-influenced paths and arbitrary absolute
tools as unscoped argv (strongest instance PruneStage
argv embedding; srTool accepts any absolute path; no
pinnedEnv exists repo-wide). Minimal fix per review: land
the pure three-list renderer above, wire invocation /
runChunk / runStage / checkJava25 through it, then re-run
this review. Corrected line numbers carried: Pipeline
runStages :207-212, PruneStage invocation :150-153,
SourceToJar checkJava25 :1709 / runStage :1972.
Unresolved carried: GHC-needed writable paths and future
driver spawn sites.
allowlist.

HOST BATCH SCOPE ADOPTED (243, FIRST new assembled batch --
commit before Root snapshots/runs): native-pipeline-timing-
check-build THEN native-boot-validator-snapshot-timing-check-
build THEN native-boot-validator-run-check-build; expect 38
stdout + footer pipeline-timing-checks 38, 3 snapshot stdout
with no footer, 68 Run stderr with no footer = 109 total.
BOUNDS: 240 total = 150 work + 90 cleanup; each Make <= 60
clipped to the shared work cut; each check <= 20; CPU60 /
tree 4GiB / 24 proc / 4 cores / 32MiB physical / noout120 /
query5+1 / fresh admission / one heavy / zero auto / zero
infra. Exact current sources bound (e873c15ca + adopted
scope); this is a NEW small slice, not an old-600 retry and
not an 80-rerun; no CLI / full207 / JAR / Hello. Root owns
guard execution; Muse NO heavy. No packet.

FIX BATCH ADOPTED (244, genuinely changed RunCheck fixture
+ SnapshotCheck -- carry unchanged 38-timing binary, all
prod sources, and 41 evidence where relevant): ONE new
FIRST batch 240 total = 150 work + 90 cleanup; each Make
<= 60, each check <= 20; zero auto / zero infra / same
caps as 243. NOT a 109 rerun, NOT an old-600 retry. Changed
inputs: RunCheck corrected expected trace (9-event reverse
trace) + SnapshotCheck (intaken). Root prepares once this
source exists (it does -- commit follows); Root owns guard
execution; Muse NO heavy. No fresh CLI / full207 / Hello
attempt yet. No broad qualification, no packet.

SHARED RunCheck FIX (244, integrator-owned, no approval
needed): the 109 batch's single failure is an expected
trace fixture outdated by the requested additive
instrumentation -- NOT a cleanup bug (no evidence for one;
UserInterrupt propagation + snap-gone assertions untouched
and essential). Expected trace corrected to the COMPLETE
reverse record (four inner BEGIN/END Returned in exact
read/write/reread/compare order, then outer BEGIN, all at
clock 0); no inner-phase filtering, no weakening; original
failed bytes/logs preserved in the batch terminal record.

Second useful independent opportunity, from the actual measured
snapshot 69s (no optimization from intuition): retained Chr
author may READ-ONLY propose a narrow
`BootValidatorSnapshot` internal bounded copy / re-read
implementation that avoids giant `[Word8]` staging while
preserving exact captured-byte comparison, the 64MiB cap,
O_EXCL, symlink refusals, async cleanup, modes, and post-hash
guarantees; public `readBounded` / `exclusiveWriteBytes` API
unchanged, no crypto, no new dependency. Source proposal plus
fresh adversarial review BEFORE any decision; NOT active
implementation until approved and loaned. No speculative format,
no Goal30 boundary. Muse NO heavy, no children; authors
retained; up to 6 all, one heavy. No push.

Fresh read-only adversarial review of the revised Chr chunked-
capture proposal COMPLETE (workflow 01a15952, one read-only
child, shared checkout, no writes/builds). Verdict: CONDITIONAL
CLEAR -- no defect in the stated design on any of 8 targets:
end-of-copy compare sound iff double-EOF checked; cap holds via
byte-exact totals with the single bounded overshoot chunk;
mask+onCreate async wiring retained; no new TOCTOU window;
callers see unchanged signatures. Three obligations carried
into implementation (no code exists yet): streaming-compare
chunk alignment through EOF; ForeignPtr retention across the
compare; proof the cost is alloc- vs I/O-bound (I/O count is
identical, so this is at most a micro-opt -- NO speedup claim).
LOAN AUTHORIZED to retained Chr author, isolated worktree:
BootValidatorSnapshot.hs + ONE new focused check-helper file
only; public readBounded/exclusiveWriteBytes signatures and all
other files denied; guarantees from the proposal (O_EXCL,
masked register, modes, 64MiB cap, async cleanup, no hash
substitution, no spool, no new dep) are acceptance conditions.
Author retains authorship through fixes; no new framework.

INSTRUMENT-FIRST FREEZE (240, enum/API frozen for dispatch --
no storage change yet):
- Integrator (Muse) owns: append exactly 4 finite phases
`BootSnapshotRead | BootSnapshotWrite | BootSnapshotReread |
BootSnapshotCompare` to the Phase enum in
native-hs/native-pipeline/PipelineTiming.hs with render +
BEGIN/END positive+raised regressions in PipelineTimingCheck;
existing Timing object untouched, no new framework.
- Chr loan implements, in the loaned files only:
`snapshotDocumentsTimed :: Timing -> FilePath ->
[(FilePath, String)] -> IO (Either SnapshotRefusal
[(FilePath, FilePath, String)])` timing the original
readBounded, exclusiveWriteBytes, re-read, and forced
equality stages; `snapshotDocuments` kept as the
`= snapshotDocumentsTimed noTiming` wrapper with identical
signature and exact semantics; default OFF.
- Muse wires BootValidatorRun's existing timing handle to the
optional entry ONLY after the stable enum/API commit;
outer snapshot interval, cancellation, and cleanup preserved.
- Then: narrow checks compile (one heavy, Root or allocated
author), then bounded HOST allocation measurement to locate
the cost BEFORE any ForeignPtr change. No doc/log secret
names in timings, no speedup claim. No new goal / packet /
orchestration framework. No push.

Source-work status (reconciled this turn, no dispatch): no new
deliveries since the last reconciliation; all author lanes remain
integrated with checks, route, and pipeline targets. The Div
"integration-SKIP" was a review-process artifact, not a code gap
-- no skip markers exist in either Div lane. No unwired
projector, no failing check awaiting a fix, no authorized
unowned slice. ACTIVE implementation: none (Root prepares
qualification acceptance; Muse records/integrates). Completed:
all literal/chr/clz32/convert/policy/sandbox/census-env lanes
(authors retained for fixes). Queued: none unowned -- Clz32 E2E
exists, Upstream harness owned by Upstream authors
(heavy-gated), frame/v1.11 qualification Root-owned
(heavy-gated). Research: CNF backlog recorded, no cross-seam
implementation. Exact blockers instead of a Hello default: (a)
interface -- every remaining product path (FIRST capture, HOST
checks, Hello/JAR) requires admitted heavy execution, which only
Root runs; (b) ownership -- the two retained SDK authors have no
unowned disjoint slice, Upstream lanes are owned, and shared
paths (Make/SourceToJar/PlanRoute/metadata) serialize through
Muse. Dispatching now would be ghost counts. Writers stand at
Root + Muse = 2/6 with zero active implementation and zero
descendants; FP/Chr idle retained, native_installed_resources
CLOSED, no reset.

Divide-literal batch integrated source-only (Haskell/route/FIRST/
native/JAR UNRUN): author commits `fb119ff60` (Float, 5 NEW files/
1147L) + `c7820f556` (Double, 5 NEW files/1074L) cherry-picked
author-preserving, zero shared edits, authors retained. Root
review complete with SOURCE ONLY intake approval: Float is exact
code-equivalence to reviewed FloatMul after names/op `OFDiv` and
correct legacy-v1.8 substitution, new direct-fraction to binary32
integer-nearest ties-even sound for normal/subnormal/overflow/
signed-zero/NaN, E2E pair/profile/oracle/Java/post-bindings reuse
the proven 2f70 contract with exact 2 workers; 0/0 is PURE ONLY and
explicitly uncovered by compiled artifact. Double carries correct
`/##`, raw64, source order, legacy v1.8, 2 workers at 1.5; FP fresh
read-only source CLEAN (6 pure PASS carried + 1 integration-SKIP
that is not acceptance); both compiles stay profile-bound before
any child. Shared wiring `923c9ff2c` (Muse): 2 append-only
`laneOutcomes` entries, `-i` dirs across the 46 full route
closures (minimal single-lane check closures untouched), 4
check/route build targets + 2 admitted pipeline targets, USAGE
divide paragraphs. Verified source-only: diff-check, 6 Make
dry-runs resolve, pycompile, 11 pure fixture controls PASS (5+6,
0.029s, no child). No compat/new-JVM-registry claim. Both authors
delivered/retained, NOT active implementation; Root+Muse = 2/6.
No further ready slice is claimed: pending FIRST capture and
admitted qualification are the binding constraint, and no invented
source fills the remaining capacity.

### Trial corrections and bindings (committed BEFORE Root runs it)

Supervisor: the 99041 build produced ONLY the Haskell compiler, so
no supervisor is invented from current sources and none is rebuilt.
SUPERVISOR_BIN binds the existing compatible qualified R5 supervisor
artifact, bytes verified by Root with no original writes or
execution: regular executable, 35288 B, SHA
`e403fba92957ad11c97bf27b118dafc86b7fbf9352cfd177e91d6e9a74e037ee`,
at the original path
`/private/tmp/jvm-ghc-native-v112-install-prep-20261020-a/prefix`
(the install record points to that same original path). Frozen C
source `jvm/compiler/native/supervisor.c` built with the recorded
clang, speaking the `SupervisedRequest` argv contract (`sup tool
args…`, timeout/124/empty/capped-stream semantics) that current
`SourceToJar`/`BootValidatorRun` still call. Root copies/binds the
actual artifacts and exact profiles; no supervisor is rebuilt and
none is claimed from 99041 (which produced only the Haskell
compiler). Install sandbox keeps the tested literal exec grant for
the exact passed paths.

Receipts: a copied prefix cannot inherit a path-sensitive stale
validation receipt. Root rehashes the original source/tool/doc
bindings at prep, and the current full-207 validation path above is
REQUIRED before relying on copied library data -- observed hashes
are evidence, never trusted expected pins. R5 originals
(`8cfaa4c3`, original prefix/index) are preserved untouched.

New maintained acceptance source (no execution by Muse; static
syntax gate only): `tests/e2e/test_native_boot_java_installed_hello_pipeline.py`
(`NativeBootJavaInstalledHelloPipeline.test_explicit_boot_java_hello_twice`),
reusing the CLI-basics helpers (`_prologue` admission/gating,
`_compile` as the only compiler call site, `_record_inputs` exact
argv/input bindings, `_stable_files`, `_place_only_jar` copy-only
rule, `_run_jar` as the only run call site, `_assert_file_bindings`
end-of-leg stability) plus `demo.fresh_work` / `demo.retain_build`.
It compiles fresh `Main.hs` with the explicit triple
(`--boot-java-deadline-ms 60000 --boot-java-heap 2g
--boot-java-path /usr/bin:/bin`) plus `--timings` (default-off
preserved), requires rc 0 with `Main.jar` present, requires
exactly one fullmatch-anchored BootJava BEGIN then END-returned line
in compiler stderr in order (substring/prefixed lines do not count;
an END line alone is NOT PASS; the passing compile through the gate
binds the route), copies ONLY the JAR to an unrelated owned dir,
and runs it twice with exact `Hello JVM!\n`, empty runtime stderr,
exit 0. The file map holds raw Paths only (`_record_inputs` binds
them itself), the bootlib index is bound with the complete-207 shape
asserts, owned tmp/home snapshots are relative-recursive, and a
no-child `test_pure_setup_controls` leg exercises the map builder
through the actual logger/stability check plus the anchored-pattern
reject cases (prefixed/duplicate/reversed). That leg is a setup
check only, never runtime qualification.
Exact test command (under the admitted controller, same guard env
as `native-installed-hello-check`):
`python3 -B -u tests/e2e/test_native_boot_java_installed_hello_pipeline.py
NativeBootJavaInstalledHelloPipeline.test_explicit_boot_java_hello_twice -v`.
This case runs FIRST in the trial; after it passes, unchanged plain
`test_01` and changed-greeting `test_02` may reuse the exact
validated prefix/doc/tool bindings, each result recorded
separately. This still does NOT qualify automatic normal-CLI boot
selection: no wiring or behavior for it exists.

## Reserved: Double# literal-addition family, additive source envelope (retained FP author lane)

Routine existing-goal reservation (no accepted-ADR rewrite, no new
framework, no approval packet): `+##` with ONE exact literal,
additive to (never replacing) the existing `projectDoubleAddPlan`
v1.4 and its literal refusals, which stay byte for byte. Uses the
existing v1.10 vocabulary ONLY: `OLdcLong` with a canonical 16-hex
signed-64 double literal -> `OLongBitsToDouble` -> `ODAdd` -> raw
long-bits return; no new op/gate/Java path/ABI. Frozen seam:
module `DoubleAddLiteral`,
`projectDoubleAddLiteralPlan :: WantedWorker -> MethodSpec -> String
-> String -> JVal -> Either String Plan`, mirroring the Float family
contract (selected qualified identity, full operand identity,
closed reentrant, source hash, canonical validation). Gate: exactly
closed reentrant unary `Double#` formal; direct `+##` with
ONE exact full formal var and ONE canonical 16-hex double literal in
either operand position (hex decoded as exact signed Int64, never
decimal or host-FP parsing); `emitAdmissionV110`/`validatePlan`,
same MethodSpec X0/Y1 with owner/canonical method, wordbank 0, long
locals, 64-op/16-slot/16-label caps, RETURN 2. Source order
preserved; the double raw-bit result is all 64 bits (no Float-style
mask). Refusals: two literals,
mixed reps, captures/calls/cases/non-tail/extra ops are all out.
Native differential covers ties, subnormals, plus/minus zero,
overflow, infinity and NaN classification; NaN class only, no
signaling-NaN payload claim. Fresh FIRST capture prerequisite is
explicit and UNRUN; synthetic unit docs are not runnable proof.

Owner on dispatch: retained SDK FP author (the Float author;
v112_java_check_fixes worktree verified present; Root dispatches
this lane AFTER reading this envelope). Writer owns ONLY NEW
`native-hs/plan-double-add-literal/{DoubleAddLiteral.hs,
DoubleAddLiteralCheck.hs, DoubleAddLiteralRouteCheck.hs,
fixtures/double-add-literal/Main.hs}` plus
`tests/e2e/test_native_double_add_literal_pipeline.py`. Shared
`PlanRoute`/Make/USAGE/PlanModel/PlanLower/Java/ADRs/goals/manifests/
oracles stay with Muse integration, no worker edits. No existing
owner or physical-interface conflict found (`plan-double-add-literal`
and `DoubleAddLiteral` match nothing in tree). Status RESERVED, not
dispatched. No duplicates.

FP delivery status (inspected, NOT integrated this turn):
`0058835d` on `agent/grok/0029-float-add-literal-20261020`, 5 NEW
files / 945 added lines / zero deletions, no shared/oracle/ABI
edits; isolated WT verified present at
`/private/tmp/jvm-ghc-v112-java-check-fixes-20261020`. Retained
SDK Chr author independently reviewed the complete delta plus exact
v1.10 IR, literal parser, binary32 oracle, raw route/classifier and
native-first/copy-JAR driver assumptions: SOURCE CLEAN, pure Python3
controls pass, Haskell/FIRST/native/JAR UNRUN. Intake stays
serialized after the Hello trial (frozen `0f64` is NOT rebuilt for
FP); retained authorship preserved on intake.

Double delivery status (inspected, then integrated this turn):
`714a032d5` on `agent/grok/0029-double-add-literal-20261020`, 5 NEW
files / 980 added lines / zero deletions, no shared/oracle/ABI
edits. Correct `+##` (no `plusDouble#` phantom) with
`OLdcLong`/`OLongBitsToDouble`/`ODAdd`/`ODoubleToRawLongBits` and
raw 64-bit return (no `OI2L`/`OLAnd` mask); verified signed-64
constants (`3ff0000000000000` -> 4607182418800017408,
`7fefffffffffffff` -> 9218868437227405311,
`fff8123456789abc` -> -2231783815341380). Retained Chr author review
complete (not active implementation). INTEGRATED (author-preserving
cherry-pick `9a032641b`): `DoubleAddLiteral` append-only in
`PlanRoute.laneOutcomes`; `-i plan-double-add-literal` across the 42
full route closures; new `native-double-add-literal-check-build`,
`native-double-add-literal-route-check-build`, and
admitted-controller `native-double-add-literal-pipeline-check`
(`test_native_first_two_literal_workers`) targets. Legacy v1.4
`projectDoubleAddPlan` bytes untouched. UNRUN: projector (33 legs)
+ route (8 legs) + E2E (4 fixture + 1 pipeline) checks;
fixture/first-capture/native/JAR pending.

## Reserved: Float/Double multiply-literal families (one slice per retained author)

Routine existing-goal reservation; Root dispatches the retained SDK
authors NOW on `45df1ca1c` (Muse spawns no child writers): two
disjoint additive source families mirroring the integrated
add-literal envelope file-for-file, with `OFMul`/`ODMul` in place of
`OFAdd`/`ODAdd` and no other vocabulary change. Each author owns
ONLY its new family/check/route/fixture/E2E paths below, no shared
edits; Muse owns the shared `PlanRoute`/Make/USAGE integration
later. Legacy v1.4 multiply refusals unchanged; no new op/gate/ABI.
Current `0f64`/P/b226 snapshot untouched.

- FP author (retained v112_java_check_fixes): `timesFloat#` with ONE
  canonical 8-hex raw-bits literal, either operand position.
  Allowlist ONLY: NEW
  `native-hs/plan-float-mul-literal/{FloatMulLiteral.hs,
  FloatMulLiteralCheck.hs, FloatMulLiteralRouteCheck.hs,
  fixtures/float-mul-literal/Main.hs}` plus
  `tests/e2e/test_native_float_mul_literal_pipeline.py`.
  API: `projectFloatMulLiteralPlan :: WantedWorker -> MethodSpec
  -> String -> String -> JVal -> Either String Plan`.
- Chr author (retained native_clz16_source): `*##` with ONE
  canonical 16-hex raw-bits literal, either operand position
  (`timesDouble#` is a phantom name and is explicitly refused).
  Allowlist ONLY: NEW
  `native-hs/plan-double-mul-literal/{DoubleMulLiteral.hs,
  DoubleMulLiteralCheck.hs, DoubleMulLiteralRouteCheck.hs,
  fixtures/double-mul-literal/Main.hs}` plus
  `tests/e2e/test_native_double_mul_literal_pipeline.py`.
  API: `projectDoubleMulLiteralPlan :: WantedWorker -> MethodSpec
  -> String -> String -> JVal -> Either String Plan`.

Grounded readiness (bounded source reads, no new framework): `OFMul`/
`ODMul` with `fmul`/`dmul` encode/decode already in `PlanModel`;
existing v1.1 `plan-fp-multiply` lane uses them
(`DoubleMul.hs`, checks); `PlanVerify.java` already names
`fmul`/`dmul` (and `fdiv`/`ddiv`) alongside `fadd`/`dadd`; no
`MulLiteral`/`mul-literal` names exist in tree (no owner or
interface conflict); legacy v1.4 two-formal multiply projectors and
their literal refusals stay byte for byte. Shared `PlanRoute`/Make/
USAGE/PlanModel/Java/ADRs/goals/manifests/oracles stay with Muse
integration; writers source-only, no shared edits; authors retained
through fixes via Root. Falsifiable next result per family: 5 NEW
files, projector + route + E2E pure controls passing, 3 new Make
targets resolving in dry-run, Haskell/FIRST/native/JAR UNRUN.

INTEGRATED (author-preserving cherry-picks, all 7 commits): Float
`31efee20` (5 NEW) + boundary `86fbb826` + context `2f70c62a`
(same 3 E2E files: FloatMul plus corrective to both AddE2E
adapters, all through the caller-bound compiler profile before any
child); Double `44e86a07` (5 NEW) + `2a776235` + `ba728159` +
`2fd01160` (NEW DoubleMul E2E only). Correct pinned Double primop
is `*##` (my earlier `timesDouble#` label was wrong; the product
author caught it and the delivered checks refuse the phantom by
name). Wiring: `FloatMulLiteral` + `DoubleMulLiteral` append-only
in `PlanRoute.laneOutcomes`; `-i` dirs across the 44 full route
closures; 4 check/route + 2 pipeline targets; USAGE paragraphs.
UNRUN: Float projector (30) + route (7) + E2E (5 pure + 1
pipeline); Double projector (33) + route (8) + E2E (6 pure + 1
pipeline); Haskell/FIRST/native/JAR pending. Legacy v1.x multiply
projectors/refusals byte-identical.

## Reserved: Float/Double divide-literal families (one slice per retained author)

Next ready disjoint pair IF Root dispatches (Muse spawns nothing;
no busywork if qualification/resource wait is the binding
constraint): `divideFloat#` with ONE canonical 8-hex raw-bits
literal and `/##` with ONE canonical 16-hex raw-bits literal,
either operand position, using existing v1.10 `OFDiv`/`ODDiv`
(`PlanVerify.java` names `fdiv`/`ddiv`; existing
`plan-fp-divide` lane with `projectFloatDivPlan`/
`projectDoubleDivPlan`). Same envelope: unary rep formal, raw-bits
decoding (signed 32/64), no decimal/host FP, legacy v1.x
two-formal divide projectors and their literal refusals unchanged,
no new op/gate/ABI; zero-division, infinities, NaN, signed zero,
underflow, and ties stay native-FIRST differential matter with an
independent proper rational round32 oracle (no blind host
`Fraction`/`Double` round trip). Allowlist ONLY per family: NEW
`native-hs/plan-{float,double}-div-literal/{DivLiteral sources,
checks, fixtures}` + 1 E2E file; shared `PlanRoute`/Make/USAGE
stay with Muse integration. Falsifiable result per family: 5 NEW
files, projector + route + E2E pure controls passing, 3 new Make
targets resolving in dry-run, Haskell/FIRST/native/JAR UNRUN.

## Stage-policy intake + shared IO/callsite patch (247; SOURCE ONLY, UNRUN)

FP compiler-policy loan DELIVERED and intaken author-preserving
(Moritz Angermann throughout): `f73b8f884` Add deny-default
compiler policy helper, `0ee674510` Fix compiler policy check and
total path guards, `1ce53d873` Derive Show for compiler stage
inputs (ONLY `CompilerPolicy.hs` + `CompilerPolicyCheck.hs`).
FP exports ONLY `StageInputs` 4 fields / `compilerPolicy` /
`wrapStageArgv`; no `toolchainReads`/`stagePolicyEnv` was ever
exported and none is awaited. Author retained, idle, available
for fixes.

Integrator-owned shared patch (this commit, UNRUN): new
`StagePolicyIO.hs` (canonicalize-once data paths, owned-0700
writable validation, exec alias-to-target resolution, PATH pinned
from recorded install tool records never ambient, O_EXCL 0400
profile fully masked with inode-pinned removal, masked
create-lock-verify policy dirs, policy-outside-writables,
effective-inputs callback) + new `StagePolicyIOCheck.hs` (14
no-process checks) + callsite threading (Pipeline frontend wrap,
driver checkJava25/runStage/compiler inputs, prune attest+filter
under one bracket, digest runChunk, JarMain verifier bind) +
`LC_ALL` (was invalid `LC_ALL_C`) + `checkJava25` paren fix +
`native-stage-policy-io-check-build` target. All four Root
early-draft hazards fixed (sequence not mapM, creat 0400 in
flags, no restore-before-registration, masked handoff).
Legacy `Nothing` launches keep prior behavior modulo
canonical-target exec spelling (documented in-module).

Root one-heavy qualification batch (routine, GO only on fresh
admission + lease + resources): `native-compiler-policy-check`
(17) + `native-stage-policy-io-check-build` + run (20) +
`native-stage-policy-os-probe-check-build` + run OS controls (all on
changed assembled inputs once) +
targeted Darwin allow/deny probes; exact counts from actual
source. Bounds: normal 240 (150 work + 90 cleanup) / Make60 /
check20 / CPU60 / tree4GiB / 24proc / 4cores / 32MiB / noout120 /
query5+1 / one heavy / zero auto / zero infra. Never just drop
whole-CLI sandbox before per-stage policies land.

Chr `--measure` loan status: no acceptance observed by Muse;
default helper (no args, 7 checks) unchanged. Same-author
optional extension stays frozen until Root dispatches it.
No flat2 rework: recorded JDK alias resolves to its canonical
target with the alias kept in discovery (announced when
different), not refused.

UNRUN: all new Haskell (helper 17 + IO 20 + staged OS probe + affected
Pipeline/Prune/Digest/Driver/CLI modules), FIRST/native/JAR,
full207/Hello. Legacy per-file `shaProvider` path stays
non-sandboxed and is never presented as policy-covered.

## FROZEN StagePolicyIO contract + Chr OS-probe loan + shaProvider coverage (248)

FROZEN contract (e809 plus the identity/mask followup; no consumer
until Root admits the batch): `withStagedPolicy ::
FilePath -> StageInputs -> ((StageInputs, FilePath) -> IO a)
-> IO (Either String a)` hands the callback the EFFECTIVE inputs
(resolved reads: original + canonical target, granted execs added
as read literals, canonical writables, execs resolved to targets)
plus the profile path outside every child-writable root.
`canonicalStagePaths` is strict (aliases refused on data paths);
`resolveExecTarget` keeps the alias recorded and puts the target
in argv/allowlist; `validateWritableRoots` demands exact canonical
owned-0700 directories; `withFreshPolicyRoot` is masked with
PID-unique names, a protected parent (owned-non-world-writable
or sticky), and identity-pinned removal; `wrapRequestArgv` is the
authorization gate (staging alone never authorizes); every refusal
is a value before any launch. Granted binaries are readable as
literals (derived from the allowlist); wider loader/dylib closure
stays an explicit residual for OS probes, never guessed.

Chr OS-probe loan envelope (Root dispatches the retained Chr
author; Muse owns Make/shared wiring, no consumer binds the
helper until the batch passes). Allowlist ONLY, isolated WT,
source-only, no heavy: NEW
`native-hs/stage-policy-os-probe/{StagePolicyOsProbe.hs,
StagePolicyOsProbeCheck.hs, fixtures/os-probe/}`. The helper
runs REAL staged children through the frozen contract using only
existing `ProcAdapter`/`SupervisedCapture` plus pinned declared
devtools (supervisor, sha256sum, install-bound java), bounded
owned children with cleanup, no new broker/protocol/framework.
Required behaviors: positive declared read (allowed doc), write
(a pinned declared writer the author justifies from the install
closure, else a reported finding, never an added tool), and exec;
negative outside-read / outside-write / network, each paired
with an outside-policy positive control proving the fixture
works; denials must quote exact sandbox evidence
(EPERM/EACCES-shaped, never a generic error). If a negative is
indistinguishable from offline failure, report it unproven, do
not pass it. Optional `--measure`-style timing stays frozen.
Falsifiable result: helper + check sources, exact EPERM/EACCES
bytes for every negative, loader-closure gaps named with
evidence. Muse adds `native-stage-policy-os-probe-check-build`
on intake.

LEGACY shaProvider COVERAGE (not complete, stated honestly): the
normal installed production path uses BOTH. Policy-covered: the
Pipeline `ResourceDigests` stage via the batched
`verifyResourceDigestsBatched` verifier (one fresh policy per
chunk). UNSANDBOXED legacy per-file `shaProvider` still serves:
prune attestation digest (`finishAssembly` Just-branch), `digestSource`,
`autoBindings` record digests, boot-Java doc digests
(`validateBootDocsJavaWithVerifier`), schema binding, and the
`plDigestProvider` fallback entries. Followup (not this slice):
thread `PolicyBind` into `DriverBinding.shaProvider` or route
those sites through `digestPaths`; no coverage claim until then.

## FROZEN FP loan: SourceToJar policy-callable repairs (249; FP-owned to intake)

Retained FP repairs ONLY `native-hs/native-driver/SourceToJar.hs`
(+ optionally ONE new private focused check
`native-hs/native-driver/SourceToJarStageCheck.hs`; Muse wires
Make on intake) in an isolated 40ca worktree, source-only, no
heavy. Shared files stay untouched by FP: `StagePolicyIO.hs`,
`CompilerPolicy.hs`, `Pipeline.hs`, `PruneStage.hs`,
`ResourceDigestBatch.hs`, `PipelineDigestBatch.hs`, `JarMain.hs`,
`Makefile`, goals, oracles, install records. Muse (integration
owner) does NOT edit `SourceToJar.hs` until FP delivery; Root
dispatches FP on this read committed loan. Existing `StageInputs`
/ `PolicyBind` / staging signatures stay frozen.

Concrete defects to repair (line numbers at 40ca; required end
states, FP chooses exact edits):

1. `finishAssembly` prune branch (~711-725): `runPruneStage
   (PruneRequest {...}) penv` passes request first; the signature
   is `PolicyBind -> PruneRequest -> ...`. Swap to `runPruneStage
   penv (PruneRequest {...})`.
2. `autoAfterDocs` (978-979): body stages `runStage ... stage
   penv` at ~997/~1028 but the signature binds neither `stage`
   nor `penv`. Thread both through the signature and the two
   call sites (~957/~966, both in scope in
   `runStagesAutoWorker`).
3. `runStagedPipeline` (~1811-1812): `staged :: Either String
   (Either PipelineFailure PipelineSuccess)`; `Right outcome ->
   pure (Right outcome)` nests and mismatches the declared
   return. Flatten both layers to `Either PipelineFailure
   PipelineSuccess`.
4. `checkJava25` (1817-~1875): the `where probeStaged` block is
   followed by top-level `case staged of` (malformed); `outcome`
   is bound inside `Right request -> do` but cased outside;
   recheck the `firstNonBlank` paren balance; `withFreshPolicyRoot
   parent "jdk-probe"` is missing its callback argument.
   Restructure: resolve the supervisor, stage the policy in a
   fresh root with the probe TMPDIR in a `child-tmp` subdir
   (never `writableRoots = [policyDir]`; `checkPolicyDir`
   refuses), and run the capture INSIDE the `withStagedPolicy`
   callback, keeping the unit return and the cap/EOF/major-25
   verdict logic.
5. `runStage` (~2111-2160): same two lifetime defects —
   `withFreshPolicyRoot parent stageName` lacks its callback,
   and the callback returns a request while `runCaptured` runs
   outside after the profile is deleted. Run capture plus the
   caps/EOF/exit verdict INSIDE the callback, keeping `IO
   (Either String ())`.
6. `javaStageInputs` (~1767): `readablePaths` omits the stage
   and JSTG inputs while `compileCommand` consumes fresh JSTG
   (~676: `bootPaths resources ++ files` from `collectDocs
   jstgDir`) and `assembleCommand` consumes `programJar` plus
   the rts/native/licenses install roots (~366-375). Bind the
   exact request/layout input roots (stage dir, a new `jstgDir`
   parameter, JDK home derived from the bound java target); no
   broad grants. Keep `LC_ALL`/`PATH`/`TMPDIR` pinned and the
   `Nothing`-legacy request shapes byte-identical.
7. `freshStageDir` (584), jstg/ghc creation (~547-548,
   ~885-886), `makeOwnedDir` (2093): umask-default modes with
   no owned-0700 verification or fresh/empty provenance.
   Create and verify owned-0700-empty at creation (mirror the
   `makePolicyDir` discipline), preserving exclusive-create
   semantics; `validateWritableRoots` requires exactly this.
8. `JarSuccess` (308-314; constructions at 710/742/1183/1383):
   `jsCompileArgv`/`jsAssembleArgv` hold original argv only.
   Add actual-wrapper argv fields (`Maybe`, set inside the
   staging callbacks while the profile exists, `Nothing` for
   legacy; never mislabel originals), update all four
   constructions, keep `SourceToJarLiveCheck`'s existing
   original-argv assertions passing.

Root+Muse+FP+Chr = 4 writers within 6 (all SDK, incl.
descendants); readonly reviewers don't count. No new
opcode/carrier/ABI/framework/goal/packet. Buildable tree after
intake; FP retains authorship through corrections.

## NEXT RESULT + probe intake + IO corrections (251; SOURCE ONLY)

Next runnable result: genuine installed source->JAR Hello through
`runMainIO` (fresh source, real entry, exact `Hello JVM!\n` on two
launches), owner Muse integration, depends on corrected per-child
stage policies (FP SourceToJar loan in flight), the staged OS
probe controls, and current resource admission. No compatibility
or whole-path sandbox claim: legacy per-file `shaProvider`
remains unsandboxed at its recorded sites; no parent-sandbox
removal before child controls qualify.

Chr OS-probe intake, author-preserving, byte-verified identical:
`3da7bc87` Add bounded stage policy OS probe,
`4d74fab1` Use owned root helper for policy probe,
`5d010979` Bind wrapper tools in policy probe (actual SHAs;
the brief's quoted tails did not resolve — messages and
authorship match, WT clean). Intake review found two blocking
defects already corrected inside the delivered `5d010979`:
allowedExecs gains `/usr/bin/env` + `/usr/bin/sandbox-exec`
(without which every wrap refuses) and readablePaths gains the
work root (the inside control reads back what it writes);
stderr expectation corrected to the supervised terminal marker.
Retained Chr stays available for corrections, currently idle.
`native-stage-policy-os-probe-check-build` documents the exact
declared closure (stage-policy-os-probe + boot-validator-sandbox
+ proc-adapter + native-driver + installed-resources + jstg-input
+ jstg-reader; base/directory/filepath/unix only); the built check
takes bound tool/hash argv from the harness, no tools baked in.

StagePolicyIO corrections (this turn, per independent review):
ReadWrite descriptor for the seek-back byte verification (a
WriteOnly fd fails every valid profile); strict trusted-parent
rule (euid-owned without group/other write, or root-owned
sticky — untrusted-owner sticky and owner-0770 both refuse);
post-create cleanup on every failure path with close-then-remove
via onException; regular-file enforcement for resolved exec
targets (searchable directories refuse, closing the
exec-subpath widening); explicit existence stats before
canonicalization (the directory docs allow nonexistent tails —
the earlier contrary assertion was wrong, and refusal meaning
is preserved deterministically); unused Handle import dropped;
system-temp-alias parents canonicalized once instead of
refusing. IO checks grow to 20 (alias-parent acceptance,
directory-exec refusal).

## Stage-policy corrections + FP/SourceToJar loan intake (252; SOURCE ONLY, UNRUN)

Corrected independent-review findings (Muse shared files only;
SourceToJar.hs frozen for FP until intake, now intaken):
`makePolicyDir` splits mkdir from post-create setup — a failed
mkdir NEVER deletes (EEXIST names someone else's directory; uid
is not creation identity), the created dev/ino pins at creation
and is retained through chmod/verification, and all failure
cleanup is identity-guarded via new internal
`makePolicyDirPinned` (public `makePolicyDir` signature
unchanged; unsafe `removeIfOurs` deleted). Fresh roots reuse the
creation identity instead of re-statting (no failed-pin path).
Close-then-remove on acquisition-failure paths uses `finally`
(the old `onException` stranded the file exactly when the close
succeeded); `OpenMode` import corrected to `ReadWrite`;
`resolveReadPaths` `Right actual` re-indented under the inner
case. Digest chunks use sibling `root/policy` +
`root/child-tmp` (nesting the tmp dir inside the policy dir made
every chunk refuse on non-empty). Prune stages the policy file
directly in the empty fresh root — no sibling bug there. IO
fixtures now provide the RTS/native/licenses trees the env
grants; IO checks grow 20 -> 21 (preexisting-dir + sentinel
survive a refused create; adjacent fresh dir cleans up).

FP delivery `96c05d6` intaken author-preserving and byte-verified
identical (intake `3c44e981`). Full review: no compile defects
(imports/binders/all four JarSuccess constructions/flags check
out by inspection; no positional consumers in checks). One named
followup stays with FP: `verifyOwnedDir` demands a canonical
stage path, but `freshStageDir` derives from raw `jrOutput`, so
aliased outputs (macOS /tmp, /var) refuse — canonicalize the
stage base's parent inside `freshStageDir` before the Hello
trial. `JarSuccess` gains `jsCompileStageArgv` /
`jsAssembleStageArgv` (Nothing on legacy paths); wrapped-argv
capture runs INSIDE the staging callback in every loaned site.

Counts (all UNRUN, owed to a Root batch after fresh admission):
helper 17 + IO 21 + OS-probe 8. Occupancy: Root + Muse + FP
active writers (3/6); Chr delivered/retained, idle. Next
runnable result: Root batch (17+21+OS probes), then native CLI
strict build, then fresh 207 source->JAR->Hello.

## Followup intake + fixture setup-once fix (253; SOURCE ONLY, UNRUN)

FP followups intaken author-preserving, byte-verified identical:
`fd6b3d7` (autoAfterDocs 17-argument order), `5befcef` (`mask_`
import, `runStage` drops unused `toolReads`), `987c98a`
(`freshStageDir` canonicalizes only the staging parent, basename
unchanged, same exclusive bounded search; F1 alias refusal
fixed at the single choke point, final artifact never
dereferenced). Intake commits `e482ac2a`/`8dabeb405`/`da7afaf77`;
SourceToJar.hs never touched by integrator. FP completed idle,
retained for corrections.

Fixture bug from the 090 review fixed in the check only: the
RTS/native/licenses trees are now created once in scratch
setup instead of inside `fakeResources`, which main calls twice
on the same root (the exclusive create threw EEXIST on the
second call, before any verdict). All 21 assertions preserved.
Counts unchanged: helper 17 + IO 21 + OS-probe 8, all UNRUN.
Occupancy: Root + Muse (2/6); FP/Chr delivered/retained, idle.
Next: Root's 090 review result, then the changed-assembled
focused batch after fresh dynamic admission, then native CLI
and fresh 207/Hello acceptance.

Residual (carried honestly, UNRUN): if the first lstat fails
after a successful `makePolicyDirPinned` mkdir, the code
refuses with no child launch but may leave the created empty
directory behind — the identity is unknown at that point, and
no UID-guessing delete is permitted. The earlier blanket
post-create cleanup guarantee is therefore too strong; the
refusal is verified in source, the cleanup of that narrow path
is not. No new framework; qualification must not claim it.

Parent boundary (existing accepted per-child architecture,
flat-2 route, no wording change to the policy itself): the
OS-probe Haskell harness parent runs as a guard-supervised
trusted host process without a whole-parent sandbox (macOS
nested sandboxing is forbidden); only the staged children run
under per-child sandbox profiles, and the outside positive
loopback is an explicit owned test. No child policy is dropped
and no cap is weakened.

## FIRST46 source failure + corrected-source next scope (259; SOURCE ONLY, UNRUN)

Root FIRST46 on source 413117 (fresh full admission, one
heavy): policy strict build PASS 4.31s; IO strict build
FAIL on `StagePolicyIO.hs:284` — ambiguous `try`/`show`
type at the single unannotated `try` site in the file
(audited: all other `try` sites carry explicit
`IOException` annotations; GHC reported exactly one
error). FP one-line fix intaken author-preserving and
byte-verified identical (`e2102542` -> `a776a5984`):
`show (err :: IOException)`; no `ScopedTypeVariables`
needed, still `IOException` (never `SomeException`).
OS build and all 46 runtime checks UNRUN (0 executed) —
not a resource failure; HOST113 evidence carries
unchanged. Old 240 scope: admitted, CLOSED_FREE, cut and
hard end all expired; no credit replay; 1938 bindings no
drift, 35 queries closed, Pold terminal-cleanup bytes
preserved. Recorded GO spent: SOURCE_COMPILE_FAILURE_IO.

Next is a SOURCE-CORRECTED helper qualification, not an
infrastructure retry: same 17+21+8 checks with the same
caps (normal 240 = 150 work + 90 cleanup, CPU60, tree
4GiB, 24proc/4cores, 32MiB, noout120, query5+1, one
heavy, zero auto, zero infra). Changed-source generation
is the one-line fix on the recorded old failure binding;
no old-scope credit, no cosmetic rename. Carry the passed
CompilerPolicy build/binary from Pold unchanged (same 2
sources/Make/tool closure); runtime runs 17 policy checks
first-time plus 21 IO + 8 OS — only IO/OS need new
builds, no broad passed-suite repeat. Root prepares and
GOes after this committed source/scope plus fresh dynamic
admission; integrator stops here. No old-approval reuse,
no frozen-batch or unrelated-runner reuse.

## P1/P2 failures + P3 pending (261; SOURCE ONLY, UNRUN)

P1 (source 413117): policy strict build PASS, IO strict
build FAIL on the ambiguous `try`/`show` type (single
unannotated site). P2 (source 8c9553, fix `a776a5984`):
ambiguity cleared, IO strict build FAIL on
`-Wname-shadowing` (`reads` vs Prelude.reads at two
`StagePolicyIO.hs` sites). OS build and all 46 runtime
checks UNRUN in both — resource-failure-free, HOST113
carries. FP shadowing fix (`reads` -> `readPaths`, two
sites plus the check pattern) and diagnostic alignment
(OS helper drops the `PASS ` prefix the Check adds)
intaken author-preserving and file-verified identical
(`85d4293` -> `626b60632`, `4028f3c3` -> `64fe57a2e`);
no assertions or strict flags changed. This tree now
carries the P3 source content. P3 (Root heavy, source
4028f3c-generation): 2 strict builds + 17/21/8 runtime
checks FIRST TIME — integrator records it PENDING/UNRUN;
source-qualified only on an actual outcome-file PASS
plus terminal-cleanup CLOSED, verified by Root, never by
claim here. Native/shared files freeze after this intake
for the qualification window; FP/Chr retain ownership
through fixes.

## AMENDMENT ADOPTED: bounded staged-policy harness correction + ONE manual infrastructure retry (261; SOURCE ONLY, UNRUN, no push)

Source: `C/stage-policy-runtime-one-manual-retry-proposed.txt`
SHA `afe8def9ba44f273ea65b6adcbc2cd6e366d24621451e9705f4fcf9211832b7d`;
title changed proposed -> adopted here, substantive limits retained.

P3 record (Root62797 exit1; Root heavy):
`P3=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-stage-policy-compilefix-first-20261020-nvnb5kek`.
IO strict build PASS 5.220957s, OS strict build PASS 6.562664s,
pure17 runtime PASS; IO18 PASS / 3 FAIL (all three failed
labels depend on `stagedHappy`); OS runtime UNRUN.
P3 CLOSED/FREE 16:16:10.522041Z, terminal
`694c563466759f24c37c2cbc7c6baaf778441297049d071d1b6a63a42e17419b`;
1965 bindings, no drift/scratch, within caps. Product code
unchanged; failure is harness setup, not demonstrated defect.

P4 record (Root70559 exit1; Root heavy, diagnostic source):
`P4=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-stage-policy-io-diagnostic-first-20261020-jsc2xea6`.
Source `13acecd27db7d20a9bbf1fb5eb99902bc5b77506` (retained FP
author WT) adds failure-only refusal/effective-value
diagnostics in `StagePolicyIOCheck`; every assertion, label,
and product-code line preserved. Intaken author-preserving
as `3805b9ba5`, affected-file bytes verified identical.
Strict IO build PASS 6.113076s with the diagnostic source;
IO18 PASS / 3 FAIL with the exact initiating refusal
`bound executable is not executable: /usr/bin/sandbox-exec`.
P4 CLOSED/FREE 16:20:45.647905Z, terminal
`52b2022f8ed04942f4112d8a0bc96a6857291b4db3aa2b65e5e30251c3e07efe`;
1947 bindings, no drift/scratch, within caps.

Narrow cause is a strong inference, NOT runtime proof:
installed directory-1.3.8.5 `getAccessPermissions` probes
`X_OK` via `Posix.fileAccess`; the P4 outer build.sb grants
`/usr/bin/env` exec/read but omits `/usr/bin/sandbox-exec`
(HOST regular/executable observed). Product
`resolveExecTarget` is NOT weakened. The adopted external
harness correction is ONLY these two IO-parent additions:
`(allow process-exec (literal "/usr/bin/sandbox-exec"))`
and `(allow file-read* (literal "/usr/bin/sandbox-exec"))`,
binding the canonical system binary/hash; all 18 existing
negatives unchanged. A two-rule retry confirms the missing
access prerequisite but cannot isolate which rule mattered —
recorded honestly. OS8 parent stays guarded HOST as
adopted; children keep single-stage policies with owned
outside-positive controls including loopback; no nested parent.

Adopted scope: EXACTLY ONE manual infrastructure retry of
the unchanged IO21, batched FIRST with OS8. Reuse P4's
passed IO binary and P3's passed OS binary under exact
source/Make/flags/tool/binary bindings (source `13ace`
generation, `3805b9ba5` in-tree); carry passed pure17 plus
113HOST without rerunning. No GHC/build. Cohort cap 0 -> 1
manual (project default/hard 1, RESOURCE-BUDGETS table14);
cumulative reserved 240 -> 480 with the original 240 CLOSED
and charged, no credit; one fresh window at most
240 = 150 work + 90 cleanup, automatic retries 0. All other
caps unchanged: CPU60 / tree4GiB / 24 processes / 4 cores /
32MiB / noout120 / query5+1 / one heavy / dynamic
ownership-leases / host resources / cleanup. No further
retry, time increase, old-window credit, or spent-approval
reuse; no source-family relabel; no failure erasure.
Root prepared P5 GOFALSE at
`/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-stage-policy-runtime-manual1-20261020-6hl2_ifz`
(719 files / 1933 pre-bindings / two read-only carried
binaries); full final bindings, adoption hash, and fresh
dynamic admission are Root's at GO — this committed
revision satisfies RESOURCE-BUDGETS 3 BEFORE any increase.
Current8c narrow0 is explicitly amended, not bypassed; no
new approval packet (Chr found no exact rule requiring
one; within existing user-authorized BUILD work).

No other native product/harness change beyond the `13ace`
diagnostics; Root owns the external harness and execution.
Next native milestone: Root29 controls -> nativeCLI build
-> installed fresh207 / standalone Hello. No installed
compiler, full207, Hello, JAR, or compatibility claim from
this check; no claim from S0 prep either.

## P5 result + native writer roster (262; SOURCE ONLY, UNRUN, no push)

P5 (Root19923 exit1; Root heavy) at
`P5=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-stage-policy-runtime-manual1-20261020-6hl2_ifz`:
IO21 runtime PASS 0.243109916s with EMPTY stdout. The
two-rule parent-tool access prerequisite is confirmed; which
of the two rules alone mattered is NOT isolated. OS first
run FAILED 0.729s BEFORE any of the 8 controls: supervisor
SHA256 mismatch. Census: the recorded `sha256sum` symlink
canonicalized to `/nix/store/...coreutils-9.11/bin/coreutils`
(a multicall fixture that loses argv0 selection); fresh FP
read-only full-source review confirms an OS `resolveBindings`
plus `ResourceDigestBatch` defect and a target-only StageIO
effective-allowlist gap. Seed tokens on stdout are now
explained: actual `batch-os-os.stdout` is 0 bytes with a 71-byte
stderr; `guard-template.py:83` captures all `scratch/tmp/*.txt`
via `capture_paths`, `tee:116` echoes their contents, and
`batch-os-os-rss-result.json:93-95` maps the three seed files
and tokens under `output_tails` (`run-os.py` controller log
concatenates the same). The tokens are therefore an observer
tee of owned fixture files, not unexpected OS stdout; the
original observation and its provenance are preserved, and no
product or observer fix is needed. P5 CLOSED/FREE
16:29:55.231089Z, terminal
`86ae3eea5753226cb82c32b81ac136aa9f0b95aed777d0f3be82298e362568ce`,
1955 bindings, no drift/scratch, within caps; outcome
`512a19d3...`. ONLY manual infra1 is now SPENT: no unchanged
retry, no old credit or reset, no 61564 reuse. Real source
correction will require new bounded changed-source
qualification after code review; the old case is not
relabeled. OS parent remains HOST with the full guard and
per-child policies; no nested sandbox.

Correction to the 261 note above: its "18 negatives" is
restated as "18 other checks" (mixed positives and
negatives). The cause inference recorded at that time stays
historical; P5 supersedes it only as the spent outcome.

Two actual native implementation writers are now active
(not queued); Muse integrates, Root controls:
- FP `/root/v112_java_check_fixes`, WT
  `/private/tmp/jvm-ghc-stage-exec-alias-20261020`, branch
  `agent/grok/0029-stage-exec-alias-20261020` at `297dc`.
  Owns `StagePolicyIO.hs`/`Check`,
  `ResourceDigestBatch.hs`/check, `SourceToJar.hs`/
  regression: invocation argv0 preserved separately from the
  verified canonical target, both allowlist spellings,
  alias-target revalidation, alias refusal under mutable
  child writable roots; existing callback API stable.
- Chr `/root/compiler_policy_review`, WT
  `/private/tmp/jvm-ghc-stage-policy-os-probe-20261020`,
  branch `agent/grok/0029-stage-policy-os-probe-20261020`
  at `297dc`. Owns `native-hs/stage-policy-os-probe` only:
  original bound invocation paths preserved after separate
  canonical validation / JDK containment, bounded
  `CapturedOutcome` diagnostics on refusal.
Both retain original native authorships; no GHC/tests/push/
integration by writers, and Muse does not duplicate or edit
their owned paths. Root+Muse+2 writers = 4 of 6 including
descendants, SDK capacity 4; no other active worker. Both
previous Muse261 authors are completed; the 262 run denied S0
edits and reconciled the loans, so lineage stays honest:
completed work is retained, not counted as active.

## Native alias decision (263; existing scope, no new framework)

Recorded invocation argv0 is semantic: multicall tools select
their applet from argv0, so the probe preserves both verified
literal grants and the original argv spellings. The canonical
target is verification/policy data: separate canonical
validation plus hash/executable checks decide admission, and
the canonical target (not the alias) carries JDK containment.
Child-writable alias path, physical parent, and target all
refuse independently; pre/post alias checks detect ordinary
retargeting. The residual same-UID race stays inside the
caller/readonly-bound-tool model — fexecve-level atomicity is
explicitly NOT claimed. FP fresh read-only source preceded
this decision; Root read the full delta. The callback API is
unchanged. Existing HOST/per-child topology, all caps, and
all oracles are preserved.

Next Root qualification builds the changed IO/OS modules with
25 + 8 controls (carrying pure17/113HOST) on the final exact
assembled source — one heavy, fresh admission — then
nativeCLI / install FRESH207 / standalone Hello. The P5 old
manual scope stays CLOSED with no reset and no approval
reuse; the real changed-source iteration runs bounded under
normal BUILD, not as another unchanged infra retry. A small
current-source qualification record lands only when the final
FP commit is ready; no new goal or packet.

## Accepted alias source + next changed-source qualification (264; SOURCE ONLY, UNRUN, no push)

Accepted (Root full original + complete correction deltas read;
Chr independent changed-delta review CLEAR on the final tip):
the 4-commit alias lane `2f64529e` -> `20b705d8` -> `78ab4afcf`
-> `0c96ba40`, intaken author-preserving; production
import/layout/immediate-whole-body-finally fixed, the
physical-parent-only regression uses a unique path, 25 checks
UNRUN (never claimed PASS). The code preserves original argv
plus both verified grants, refuses direct lexical /
physical-parent / target child-writable cases, and runs
pre/post target-pathname checks; the entire executable
symlink/component closure must be caller-bound read-only —
no complete intermediate-symlink graph, inode/hash,
transient, or atomic-exec guarantee is claimed. Current Root
qualification is limited to the exact pinned Nix aliases and
direct copied installed binaries; no arbitrary mutable-alias
qualification. The existing trusted-tool model prerequisite
is genuine, never waived.

Next (Root-owned, BEFORE GO): one normal changed-source
qualification — 2 strict IO/OS builds + 25 IO / 8 OS
controls, carrying pure17 and 113HOST by unchanged relevant
module/recipe/tool bindings. Normal 240 = 150 work + 90
cleanup; CPU60 / tree4GiB / 24 processes / 4 cores / 32MiB /
noout120 / query5+1 / auto0 / infra0 / one heavy / fresh
admission. Old P5 manual infra1 stays CLOSED and SPENT and
cumulative 480 remains; no old credit, retry reset, or
approval reuse. This is real source-bug repair with increased
regression coverage, not an unchanged-infrastructure retry.
No new goal or packet. Only actual outcomes can qualify the
CLI, full207, or Hello.

## P6 result + discriminating diagnostic scope (266; SOURCE ONLY, UNRUN, no push)

P6 (Root6096 exit1; Root heavy) at
`P6=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-stage-policy-alias-first-20261020-34arh4t6`:
both strict IO+OS builds PASS (22.836886s / 24.086531s);
IO25 runtime PASS 0.359087s (binary
`ddde953a023ea4c5c6527c1195df3ad5323e6dbd17cc55a80e53736600e8d684`).
The alias argv0 repair is qualified for the 25 IO checks —
no further IO rerun while unchanged. OS runtime FAILED
3.865526s on the first reported positive: child ProcExit 134
with supervisor si_code 2, status 6, stdout 0; all 8 OS
controls stay unqualified. `runControls` attempts every row
and then selects the first Left — later controls are
attempted, not skipped. Owned crash report
`java-2026-10-21-020438.000.ips` (pid 5891, parent 5888)
shows a pre-JVM dyld `ignition_halt` / CacheFinder abort
with no specific denial. The established Goal5
`jvm_sandbox.py` rules carry known sysctl-read / mach* /
global-metadata / root-literal / CoreServices prerequisites;
the generated stage policy has none of them. The exact pid
log query returns no rows, and the established docs say
`sandbox-exec` cannot report denied paths. Missing-baseline
is a hypothesis, NOT a root-cause finding. Windows: admit
17:03:17.083239Z, cut 17:05:47.083239Z, hard
17:07:17.083239Z; CLOSED/FREE 17:04:39.212548Z with 1973
bindings, no drift, 71 ids / 13 groups absent, scratch empty,
within hard. Terminal
`1f649912d9ba52939c31c3c7cb33b126b57c387f0b7aa2c012eda09da76fbe93`,
outcome
`e92e8a9033c10e66edf10bbf395c6ee789651bd0e26607822669ee13c3043561`,
cleanup
`1a5652560bc28aa6516b5f6da40b14bb3026e226fd19c9502c6d7deba6724314`.
This GO is SPENT/CLOSED: never replayed, no old-retry
borrowing. Old P3/P4/P5 failures, holds, caps, and the
history map carry unchanged.

Adopted next (Root-owned, BEFORE GO): one normal bounded NEW
discriminating diagnostic, not an unchanged retry. Reuse the
existing Goal5 `jvm_sandbox` rules/`launch` with the same
pinned Java25, source fixture + argv, and owned data;
wall8/CPU3 unchanged. Run the established complete profile,
then omit the root-only control, recording exact metadata of
every profile/env difference. Scope is causal
group/root-dependency only — not specific-denial proof and
not product-policy qualification. Bounds: Root single heavy,
fresh host/census/lease/cleanup; normal 240 = 150 work + 90
cleanup; CPU60 / tree4GiB / 24 processes / 4 cores / 32MiB /
noout120 / query5+1 / auto0 / infra0. No build, no full
suite, no S0/CLI execution, no old time/approval reset. Root
retained Chr+FP read the API and independently review the
diagnostic. Native compile profile is current 9.14
base/Java25; helper compiler 9.8.4 only.

No policy capability changes on signal alone. If the
experiment demonstrates the baseline gap, the concrete fix
lands in the existing `CompilerPolicy` module under Muse
integration ownership: the seam is `renderPolicy`
(`native-hs/boot-validator-sandbox/CompilerPolicy.hs`,
lines 222-230), where a small named baseline-rule list
would splice after the deny lines — with focused tests and
unchanged negative controls, no new framework. Then prompt
native CLI build / install / fresh207 / Hello.

## Discriminating diagnostic outcome + bounded product fix (267; SOURCE ONLY, UNRUN, no push)

D (Root10929 EXIT0; Root heavy) at
`D=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-java-system-baseline-diagnostic-20261020-yreyhlig`:
existing Goal5 `jvm_sandbox` launch, same pinned Java25,
`--source25` fixture inside plus owned input, wall8/CPU3,
cap 4096. Complete profile => status 0 with the exact
INSIDE text: read+write+exec newline, empty stderr.
Omit-root-only => status -6, no stdout, no stderr. No
timeout, no cap hit. Runtime 1.534875s; fresh admit
17:13:15.002269Z, CLOSED/FREE 17:13:20.567487Z, 1218
bindings, no drift, 4 ids / 4 groups absent, scratch empty,
within hard. `diagnostic-results.json`
SHA `078aa62a29317c0bec5647fe64d5e7aae06d6170d3677060f6727686a0a8055b`,
`terminal-physical-capture.json`
SHA `54e926e811c4836d572a81ce70e45042a03ec4a7fd8ba2c408b16add64971a0d`,
`terminal-cleanup.json`
SHA `aa93b710b7632a0dcfec9979457c9425e46f179a63386ebef62147edfebb2041`,
`batch-outcome.json`
SHA `1112f3ba185b3a16939b7b2da32170096db4f8f5f163f81baefdf5ba7d61327e`.
This GO is SPENT/CLOSED. The outcome establishes root
necessity within the established profile — not the specific
denied syscall, and not that root alone fixes the current
policy. The group baseline pass supports using the
existing documented platform prerequisites. Exact env/cwd
differences stay in the retained `D/*launch.json`
metadata; exact P6 same-argv claimed nowhere.

Bounded product fix committed here (Muse integration
ownership, source only): `CompilerPolicy` gains the named
companion `compilerPolicyWithDarwinRuntime` with the FIXED
established baseline (sysctl-read, later kern.proc deny,
mach*, global file-read-metadata, literal-`/` file-read*,
CoreServices subpath) spliced after the deny lines; SAME
`validStageInputs` validation and SAME deny-only fallback
(shared constants, byte-identical generic outputs — the
existing 17 pure checks pin them). `StagePolicyIO`
production staging (only call site) renders through the
named companion; the generic `compilerPolicy` stays the
separate baseline-free strict seam. Root literal is never a
readable path: validation refuses `/` fail-closed and no
subpath-`/` grant is rendered. Bounds from the established
profile are documented on the new renderer; outside-named
content reads still refuse; writes, network, and pinned-exec
denials unchanged. No confinement or release claim.
Known limitations (no overclaim): the pair measurement proves
root necessity within the whole established profile, not each
baseline line individually; the kern.proc deny covers the JDK
ProcessHandle route only, with other process and
command-line visibility still observed; broad mach reach is
UNQUALIFIED for native frontend/TH/plugin children and the
historical Loader allowlist rationale does not carry over;
the fixed root listing and CoreServices reads are content
reads the profile intentionally permits.
Focused pure checks added (existing 17 intact): baseline
exact, darwin fallback, root inadmissible, no subpath root,
no allow default, unchanged write/exec/network boundaries —
23 pure checks total. IO25/OS8 assertions and caps
unchanged; no tool, API, version, runtime, or loopback
change. Chr independent read-only adversarial review of the
seam is owed before Root GO and final adoption.

Next (Root-owned, BEFORE GO): normal changed-source
qualification — strict pure/IO/OS helper builds as
affected, focused pure 17 existing + 6 new, IO25 + OS8.
Pure17 is NOT carried as-is (StagePolicyIO changed, so the
affected rerun is legitimate); 113HOST carries by unchanged
relevant recipe. normal 240 = 150 work + 90 cleanup, each
build 60; CPU60 / tree4GiB / 24 processes / 4 cores / 32MiB /
noout120 / query5+1 / auto0 / infra0 / one heavy / fresh
admission. P6 IO25 historical carry is superseded for the
changed source (affected rerun); P1-P6 plus the diagnostic
stay CLOSED/SPENT with no old time or credit. No new goal
or packet. Only actual outcomes qualify the CLI, full207,
or Hello.

## P7 result + frozen CWD API/ownership/next scope (268; SOURCE ONLY, UNRUN, no push)

P7 (Root33851 exit1; Root heavy) at
`P7=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-darwin-policy-first-20261020-fknptfu3`:
all 3 strict builds PASS (3.5707s / 4.3069s / 5.9041s),
pure23 PASS, IO25 PASS on 617 source. OS runtime FAILED
2.7377s: exact child stdout `VMProperties init: Could not
determine current working directory`, ProcExit 1. The P6
dyld abort is resolved; the JVM now starts but inherits no
usable cwd. All 8 OS controls unqualified, every row
attempted. CLOSED/FREE 17:26:15.364030Z, 1985 bindings, no
drift, 87 ids / 19 groups absent, scratch empty, within
cap. `terminal-cleanup.json`
SHA `9ae8f43a833e6652cd6f1e426a03b96eb450bf8626f9b9b33ba0f59de3cdb80e`,
`terminal-physical-capture.json`
SHA `ddb13b7286802ad967e973a72f2ee2b4843fd97298e988aabdc8e018f0d05b38`,
`batch-outcome.json`
SHA `38d7c8204a0f57c3060dca963c1a077ee919b112d6eae443f926b54892db5ac0`
(all recomputed with hashlib, never retyped). This GO is
SPENT: no replay, no unchanged retry, no time credit.
P1-P7 plus the diagnostic stay CLOSED with old caps and
failures preserved.

Frozen additive seams (Chr adversarial review CLEAR,
recorded Goal28 CURRENT/handoff 17:33; no framework, no
global chdir, no new C supervisor flags):
`runCapturedIn :: FilePath -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome`,
`runPipelineTimedIn :: FilePath -> Timing -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)`,
`runPipelineTimedWithVerifierIn :: FilePath -> Timing -> ResourceVerifier -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)`.
Old `runCaptured` and old pipeline entries keep the shared
Nothing path unchanged; no constructor changes. Validation
(absolute/NUL/existing-directory) runs before pipe/fork
inside the synchronous refusal converter; canonical/owned/
policy-readable binding is the caller precondition with an
honest path race bound; the chdir happens ONLY in the
forked child after fd dup/close before exec; async/refusal/
cancel/reap/never-signal-after-reap/fd-ownership/control-
stdin/caps behavior preserved; pipeline In wrappers thread
MaybeCwd ONLY to the existing sole capture.

Ownership reconciled: Muse owns shared `SupervisedCapture.hs`,
`Pipeline.hs`, focused capture checks, root Make targets,
Goal29 integration — no edits in consumer loan paths. Chr
original OS author already delivered `22ce7c2` (only
`StagePolicyOsProbe.hs`, explicit cwd passed `runArgv`/
`runCapturedIn`); inspect/intake after this API, author
preserved, no tests ran. FP retained native author ACTIVE
on SourceToJar/ResourceDigestBatch/PruneStage plus adjacent
checks; will report commit, then intake. No duplicate or
respawn of these authors.

Next (Root-owned): assembled capture cwd checks + necessary
legacy capture cancel/fd probes + OS8; strict affected
helper builds. One 240 = 150 work + 90 cleanup, each build
60; CPU60 / tree4GiB / 24 processes / 4 cores / 32MiB /
noout120 / query5+1 / auto0 / infra0 / fresh admission.
Carry passed unchanged components by source-dependency
record: pure23/IO25 binaries link no changed module;
PipelineCheck links the changed Pipeline module but old
entries delegate Nothing (behavior identical, covered by
the legacy worker probes) — no repeated pure23/IO25
ceremony. This is a real CWD-defect iteration, not an old
infra retry. No full native CLI by Muse; Root runs prompt
native-jar-build / current install / fresh207 / Hello after
the OS pass. The CWD interface stays exact unless a
concrete blocker is reported before consumer changes.

## CWD first-run RED + fixture repair (272; SOURCE ONLY, UNRUN, no push)

First run (Root20821 exit1; Root heavy) at
`P=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-child-cwd-first-20261020-vpxc0twb`:
strict capture build PASS 3.52s, OS build PASS 5.36s,
12 refusal PASS; machinery 3 FAIL (exact raw retained:
BSD `/usr/bin/yes` repeats only `--timeout-ms\n`,
`ProcKilled 13` — fixture defect, not runtime defect);
live7/OS8 UNRUN. CLOSED/FREE 18:01:27.972428Z, 1965
bindings, no drift, 65 ids / 10 groups absent, scratch
empty, within cap; `batch-outcome.json` sha256
`0ab7b0b6901ee21a…`, machinery stderr `fee89fd171a87cc6…`
(all recomputed with hashlib, never retyped). This GO is
SPENT: no replay, no old time credit; original RED
immutable.

FP independent read-only diagnosis confirmed: BSD yes
repeats its first operand only (argv-modelled expectation
wrong), and the drain-bound close naturally SIGPIPE-kills
yes, which the runtime contractually maps to ProcKilled
13 — no production runtime fix indicated; protected
verdicts (exact prefix/caps/EOF, real async cancel, 20
fd cycles) stand, no verdict weakening or skips.

Repair (Muse `2353f0284`, test-only, runtime untouched):
the check binary re-executes as its own burst child —
exact frozen-builder argv only (wrong argv stays usage
error), fixed `burst-line-ok\n` literal, 1ms pacing
(~300ms to the 4096 bound so the 100ms kill is intended
to land mid-run; the scheduler guarantees nothing, so the
verdict rests on the actual ThreadKilled assertion, not on
timing), SIGPIPE ignored in the fixture child only,
EPIPE parks until the adapter-deadline SIGTERM, own 12s
wall bound, other write errors fail closed. The abandon
probe now asserts genuine ThreadKilled propagation via
typed try/fromException instead of a finally fill. Still
12 + 3 + 7 rows; base+unix only; changed file is outside
the OS probe's compiled closure (its Main never imports
the capture check).

Next (Root-owned, normal 240 = 150 + 90, all caps):
capture strict build + machinery3/live7/OS8. Reuse the
exact passed P OS binary
(`.../build/native-cli/bin/stage-policy-os-probe-check`,
sha256 `d2bd7bd0f0ae6a4ec089c8921743ddfbc69a700e9efca60904bc120bcb99533c`;
sources unchanged, Muse repair outside its closure) —
no OS rebuild, no pure23/IO25 rerun. Carry 12 refusal by
exact unchanged source branch/inputs at Root's call.
Prune staged branches still owed. After OS PASS: prompt
native CLI / current install / fresh207 / Hello.
Criteria and caps unchanged.

## Native CLI first build RED: unused import (SOURCE RECORD, no qualification claim)

Root94146 exit2 at
`Z=/private/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jvm-ghc-cwd-native-cli-first-20261020-z5a37jg9`:
176 objects built, then `native-jar-build` failed at
`SourceToJar.hs:247:1 [GHC-66111] -Wunused-imports`
(`System.Environment (lookupEnv)`), wall 69.51s.
CLOSED/SPENT/FREE 18:17:04.105100Z, 1934 bindings, no
drift, 345 ids / 3 groups absent, scratch empty, within
cap. Original RED preserved; this GO spent, no old
time/retry credit. Intaken fix `4e0c91d3` (in-tree
`75c030956`, FP author, one-line import removal, file
sha256 `241df057…` verified) is SOURCE ONLY — the
corrected candidate builds next under a new
`native-jar-build` scope (normal 300 = 210 + 90, build
180, all caps, 0 auto / 0 infra), carrying proven
paired .o/.hi and exact unchanged source/tool/flags
through normal GHC dependency checking in NEW writable
owned copies; closed Z never mutated. Install /
fresh207 / Hello only after the candidate build;
cancellation qualification still held.

## CLI build PASS + abandon diagnostic result (276; SOURCE RECORD, no qualification claim)

Corrected candidate (Root31914): strict `native-jar-build`
PASS, all 179 steps + link, wall 73.01s; binary
`.../build/native-cli/bin/jvm-unknown-java25-ghc-native`
sha256 `5b360d98…` (recomputed) from source `d0980850`
(native-hs/Make identical `2f978613`). CLOSED/FREE
18:28:03.270741Z, 2296 bindings, no drift. All `.o/.hi`
cache copies rejected [Flags changed]; normal rebuild, no
speedup/reuse claim. Install / fresh207 / Hello next;
old G600/manual1/61564 spent untouched.

Abandon diagnostic (Root24350 exit0; D outcome
`DIAGNOSTIC_COMPLETED`, original-assertion False —
diagnostic exit 0 is NOT semantic PASS): strict capture
build PASS 4.97s; one diagnostic case 22.30s. Parent
trace: kill at +101ms, box-take hit the 10s bound with
Nothing; repeat run shows drain-bound flood with refusal
carrying cancel `SIGTERM`/`SIGKILL` `signalProcess:
permission denied`. Both fixture children logged
`sigterm-blocked=False`. Cause: the reused test outer
`build.sb` denies signal permission by default — test
harness omission, not a production runtime mask/TERM
bug (FP scoped review CLEAR narrow: allow signal for
target children only; header already documents the
requirement; no production grant/assertion/timeout
changes). CLOSED/FREE 18:38:22.613505Z, 1234 bindings,
no drift. Original machinery3 stays RED; no 20-loop
rerun before the fix.

Adopted: ONE bounded test-profile repair manual retry
(infra 0→1 manual MAX, project hard 1; no auto/further
retry), normal 240 = 150 + 90, machinery3 + live7 only,
35/45 phase ceilings, all other caps unchanged; reuse
the passed exact D check binary, no rebuild; no OS8 /
refusal12 / pure23 / IO25 rerun; P/Q/D windows stay
spent (720 reserved; 960 total if adopted). Also
authorized under existing CWD scope: current-code native
install / fresh207 Hello as a NEW FIRST normal 600 =
510 + 90 (auto0/infra0; install60/primary390/plain120/
changed180 clamped to 510), exact passed build plus
validated boot assets, new owned prefix, fresh dynamic
admission, one heavy, no rebuild — a genuine changed
product path, not an old-scope replay. Full criteria
preserved; no UX claim until plain no-flags passes.

## Manual-1 signal window + installed-route helper (277; SOURCE RECORD)

Signal-profile repair window R (Root41697 exit1):
CLOSED/FREE 18:48:54.328008Z, 1235 bindings, no drift,
scratch clean. Reused exact D binary; the
signal(target-children)-only profile fix succeeded:
machinery3 PASS 13.77s including 20-cycle cleanup —
cancellation machinery resolved. live7 RED 17.83s:
/bin/echo lacked exec permission; the successful shell
supervisor injects a 48B `tool-terminal si_code
si_status 1 0` stderr record into the exact capture.
No test filter or expectation changes. Manual1 MAX
SPENT; no further retry. Live-capture qualification
still FAIL; no full runtime claim.

CORRECTION (278; the `aa7c641d9` "SUP e403 needs a
bounded real fix" and "next supervisor delta" lines
were a premature hypothesis and are retracted; the R
finding itself stays historical): FP source/protocol
read establishes the 48B terminal record is DOCUMENTED
FROZEN supervisor behavior — tracked
`jvm/compiler/native/supervisor.c` unconditionally
diagnoses normal terminal via `diag_fmt`, the live
check asserts exact `errPrefix ++ terminal`, and the
fixture README defines the expected bytes. No C
supervisor product change or contract change is needed;
the older `SupervisedCaptureCheck` live7 expectations
are stale/mismatched against that documented protocol.
Remedy is TEST-ONLY (retained FP author): fixed exact
stderr plus totals, never filter/drop; Root test
profile grants exact /bin/echo and /bin/sleep, no
broad signal grant; all other runtime policy untouched.
R machinery3 PASS stands, live7 FAIL preserved,
manual1 MAX closed. The fixture correction is
independent of Hello — no debug-build claim, no
direct-binary-to-source provenance claim unless
receipt-verified.

Flat installed-route helper intaken (`2ccd91d1`,
in-tree `805874db9`, Chr author, blob-identical):
`test_native_fp_negate_pipeline.py` runs the admitted
installed CLI direct (canonical leased binary, pinned
GHC priority, native-magic/exec checks) while GHC and
all other tools keep the caller profile wrapper;
per-stage policies are product-generated, so the old
whole-CLI outer sandbox is dropped as stale
double-sandbox. The five mocked route controls PASS in
the author worktree (Root-reviewed; carried here by the
exact identical blob) — earlier "UNRUN" referred to an
integrated rerun only, which has not occurred.

Install prep is READY_GO_FALSE at
`.../jvm-ghc-current-installed-hello-first-20261020-frs9pz_8`
(2239 bindings; 654 immutable assets / 207 docs;
exact Z FIX `5b360d98…` binary; corrected flat helper
`805874db9`; SUP e403 as an unchanged accepted asset).
The FIRST normal-600 install / fresh207-Hello scope
adopted in `d47f6a64` already covers this — NO new
budget, retry, or approval. CLI 179-build PASS stands;
old G600 never replayed.

## Fixture exact-repair intaken (279; SOURCE ONLY, no qualification claim)

Intaken `a232cec97` (in-tree `3b8f4b345`, retained FP
author, blob-identical): live `SupervisedCaptureCheck`
now expects the frozen 48B `terminalDiagnostic` in
stderr — successful devnull/late/pwd cases require the
exact bytes AND exact `doTotal`; burst stderr is full
tool bytes plus terminal with exact total. Nothing
filtered or ignored; machinery/refusal/control APIs
unchanged; C source, fixture README, and maintained
live check already defined the protocol. UNRUN.

Next (Root-owned, after Hello while the lease is free):
7-live check under a FIRST normal 240 = 150 + 90
(auto0/infra0; strict capture build 60 + live7 45;
CPU60/4GiB/24proc/4cores/32MiB/noout120/query5+1).
machinery3 PASS 13.77s carries by exact body/runtime
(no repeat). New test profile grants exact /bin/echo
plus resolved target and /bin/sleep plus resolved
target (read+exec) and signal(target-children) only —
no production grants, no unscoped signal. Fixture
change is genuinely current test scope, not an R GO
replay. P/Q/D/R 960 stays reserved; plus the new 240
is 1200 aggregate if prepared; no old time credit;
Root guard physical-cohort precheck before GO.

## Tool-runtime read-roots product slice intaken (SOURCE ONLY, no qualification claim)

Blocker: fresh-install Hello failed at BootJava predigest —
sandboxed sha256sum dyld-refused
`/nix/store/xm36788bm9i0s7fd2x24ny6r215mf59p-gmp-with-cxx-6.3.0/lib/libgmp.10.dylib`
(Root98650). Missing transitive Nix closure is a sandbox
scoping defect, not a loader bug.

Decision: install-bound finite closure record, not blanket
`/nix/store`/PATH/exec/network changes. `install-tool-runtime-roots`
(pinned `nix path-info --recursive`, read-only offline,
declared seeds only) writes
`tool-runtime-read-roots.txt` + `tool-runtime-read-seeds.txt`;
discovery requires/validates/existence-checks/digest-binds
both and appends ONLY roots to the read-only tool set.
Bounds 1MiB/4096 lines/512B, store charset, fail-closed.
Old prefixes without the records refuse — fresh install
must generate them. No unqualified-profile activation;
expected-pin auth stays UNMET.

Commits (branch `agent/muse/0028-standalone-adopt-probe-20261019`,
no push): `b60c15bee` slice (InstalledResources +78,
StagePolicyIO +9, Makefile +41, UNRUN), `25065d4bd`
intake: `ToolRuntimeRootsCheck.hs` (10 checks, GHC UNRUN),
`test_tool_runtime_roots_format.py` (9/9 stdlib PASS in-tree),
`tool-runtime-roots-check` Make target (dry-run only).
Roster: Root6820 capture7 ACTIVE; Root98650 Hello CLOSED;
Muse sole integrator. No heavy/GHC/Java by Muse.

Open (Root-owned qualification): frontendExe transitive
closure via seeded-closure overlap; supervisor store-dylib-free
status; seed recipes for sha256sum/java verified source-only.
Next runnable: Root strict builds + pinned hasher/denial probes,
then fresh Hello on a prefix with generated records:
`make tool-runtime-roots-check` (format) then install/Hello scope.

## Tool-runtime-roots critical-defect FIX (SOURCE ONLY, all Haskell/JAR acceptance UNRUN)

Root FULL 3-file review + independent FP review CONFIRMED 5
source defects in `b60c15bee`; fixed in `481ab440d` (Muse product
files: InstalledResources.hs, Makefile, doc-mirror) and intaken in
`045a41d3d` (7 loan files, byte-identical, authors retained):
(1) seeds file now records the actual queried TOP-LEVEL roots in
the same strict format (subpath query operands not relied on;
executable provenance stays in the digest-bound sha/jdk/tools
records); (2) nix exit is captured BEFORE sort/publication —
failure/non-store/count violations exit 2, preserve old records,
leave no `.raw`/`.new`; `TOOL_RUNTIME_NIX` test override agreed
(production always resolves pinned nix); (3) ALL constructors
updated — ResourceAdmissionCheck positional 13->15/6->8, six
record fakes gain the 2 frozen layout + 2 frozen discovery
fields, sweep confirms zero other sites; (4) parser is strict —
no stripping, whitespace/CR/Unicode rejected up front,
ASCII-only charset, exact 32-char nix-base32 hash + dash + name,
duplicates rejected, blank-line vs NUL codes preserved;
discovery enforces seeds-covered-by-roots; (5) Python file is a
labeled doc-mirror (16 cases, 16/16 stdlib PASS in-tree — NOT
parser qualification); real pin is ToolRuntimeRootsCheck (20
checks, GHC UNRUN) built via new
`native-tool-runtime-roots-check-build` (stage-policy-io flags).
Installer failure regression added with ambient-store fixture —
owned-symlink design rejected as vacuous (seed-subpath gate fires
first); fake-nix legs assert rc 2 + sentinel byte-identity +
anti-vacuity marker guards, loud skips; Root executes.
No compat claim, no unqualified-profile activation, expected-pin
auth still UNMET.

## Installer nix bootstrap preflight + S0 status + next batch (2026-10-20; SOURCE ONLY, UNRUN)

`44375c659` (Muse, 2 files): `command -v nix` can return a
bootstrap alias (`/run/current-system/sw/bin/nix`) that failed the
`/nix/store` pin before canonicalization (OLD/H controlled env has
no nix on PATH at all). The recipe now resolves symlink chains
textually (POSIX readlink/dirname loop, 16-hop cap), then pins and
executable-checks the canonical target; absent nix refuses loudly
with the pkgs.nix pointer. `TOOL_RUNTIME_NIX` stays an explicit
fixture-only override — normal installs never read it. `pkgs.nix`
declared in the devShell (same pinned input, no lock change);
USAGE needed no change (no install section; dev-shell line covers
setup). Pure-shell legs probed (chain resolution, absence
refusal); recipe `sh -n` clean; no nix/GHC/Java execution.

S0 status: follow-up `9605` intaken (`7919029a2`, byte-identical);
S trial exit 1 preserved the ocLen fterm failure (evidence for the
correction); F trial exit 0 — 9 pure PASS + changed reader on 3
hash-bound docs PASS, authoritative
`PASS_NATIVE_HEADER_EXPORT_SHAPES`. Native-header milestone
reached (Goal31); no further S0 claims.

Next Root qualification (routine build policy, explicit unchanged
normal caps, ONE serialized batch, 0 auto): strict
`native-tool-runtime-roots-check-build` (new parser cases) +
`native-stage-policy-io-check-build` (updated fakes) +
`native-jar-build`; then the maintained 2 installer-failure legs
(no real nix/Java/GHC in those legs). Only after PASS: real
offline closure query (already-realized canonical nix bootstrap,
explicit bound path/version/hash under declared setup role),
pinned-hasher + denial probes, fresh Hello on records-generated
prefix. Carry capture7/native16/S0-docs/passed-bound evidence, no
reruns; all closed H600/61564/manual windows stay spent. One heavy
FREE. Still SOURCE-ONLY product candidate until actual build/test.

## Missing-root negative E2E intaken + wired; writers held (2026-10-20; SOURCE ONLY, UNRUN)

`17978cb60` intakes `51c889eb` author-preserving (ONLY NEW 244L
`tests/e2e/test_native_tool_runtime_roots_pipeline.py`): clones the
installed prefix, removes exactly the Root-bound
`GHC_JVM_TEST_HASHER_DEP_ROOT` (canonical 32-char store root) from
the clone record, and requires the REAL staged refusal (`tool
digest snapshot refused:` / `DigestUnavailable`, one ordered BEGIN
then END, no JAR, original byte-identical). Review: refusal strings
verified in-tree, all helpers/signatures verified, loud skips never
acceptance, `py_compile` clean; test UNRUN (Root admitted
controller binds the dep root; no skip-as-acceptance).
`52e5393ca` wires `native-tool-runtime-roots-pipeline-check`
(lease/CMD/profile/dep-root guards, exit 2 pre-child proven) +
USAGE fourth-group paragraph.
Writer reconciliation: S0 tip intaken/author idle; E2E author
delivered-retained-for-fixes; FP div still awaiting Root review,
SourceToJar frozen for Muse; upstream normal5/6 idle-owned
(dispatch = duplicate); pending_init CLOSED. No verified-ready
disjoint slice exists, and compiler-closure edits must wait for
Root 31943 outcome — slots deliberately held (Root+Muse 2/6),
no invented work. Next functional result stays Root-owned:
real-records install → full207 BootJava → fresh Hello twice
(realized nix `/nix/store/rxmlyqhsm1g36x33rcwckcqlfn1c2ix5-nix-2.35.3/bin/nix`,
v2.35.3, SHA `f79228580…709c20cf`, setup-only PATH bind);
flake unevaluated honestly; alias-loop cleanup deferred (exact
store binary works). No push.

## Root runtime-roots test-profile correction

Root31943 exit 1 CLOSED/FREE `2026-10-20T19:42:32.309148Z`
(`.../jvm-ghc-runtime-roots-strict-first-20261020-65aasi25`,
1962 bindings nodrift, 386 ids / 10 groups absent, scratch clean,
within hard). Actual three strict builds PASS and CARRY EXACT
(no recompilation): roots 7.833657084s, StageIO 5.320735625s,
native179 61.901517125s, CLI
`90899b35dfa01d31f2528f493dcf9c1273a4d18ecc9bc6595eed21d9904b26de`,
real 20/20 parser PASS (no rerun). StageIO25 yielded 20 PASS /
5 FAIL solely because Root's outer `build.sb` omits the literal
read+exec grants for `/usr/bin/sandbox-exec` (exact stderr `bound
executable is not executable: /usr/bin/sandbox-exec`), while
`StagePolicyIOCheck.validInputs` intentionally includes it and no
nested child executes it. Verdict: Root test-profile fixture
omission, NOT a product bug; original failed B closed retained.

Adopted correction: Root-prepared
`C/prepare-runtime-roots-profile-manual1-20261020.py` (unexecuted
at amendment time; exact path bound here, Root supplies and runs
it). Scope is ONLY adding the exact Root test-profile read+exec
literal `/usr/bin/sandbox-exec` to the Qualified V profile's
existing exact two grants. No production grant, no nested test,
no product change — candidate stays SOURCE `209`, profile fix is
test-fixture only.

Authorized: ONE manual infra 0->1/1 correction (normal project
hard 1; no operator approval round), additional 120 = 30 work +
90 cleanup, cumulative 480 with B360 charged SPENT (no old time
credit). No auto, no further retry; all other caps unchanged.
Run ONLY StageIO25 and the maintained 2 installer-failure legs.
Installer2 stays UNRUN until this correction passes. Full207 /
Hello stay UNRUN; real offline nix query (setup-only explicit
canonical path) stays queued after checks PASS. Negative E2E
`17978` and its target stay intact. No push.

## Div literal -Wall blockers fixed in author trees (Muse integrator, 2026-10-20; SOURCE ONLY, UNRUN, no push)

Two retained authors, continued via workflow in their own isolated
WTs (uncommitted, nothing intaken — compiler-closure integration
still waits for Root's complete review): Float-div
(`/private/tmp/jvm-ghc-v112-java-check-fixes-20261020`,
`5b754f4d0`) and Double-div
(`/private/tmp/jvm-ghc-native-clz64-e2e-20261020`, `5d1dba16f`).
Each applied exactly the two SDK-reviewer blockers in their
`*RouteCheck.hs` (verified `git diff` in both trees, 1 file each,
`diff --check` clean): dropped unused
`import Control.Monad (unless)`; validation-only
`(Right ast, …)` → `(Right _, …)` with the used `route` binding
untouched. Oracles/normalizers/expectations unchanged. No shared
edits, no heavy, no duplicates. Next: Root forwards the reviewer's
complete semantic/oracle verdict, then intake/integration.

## Div families integrated source+wire, qualification pending; P pre-admission held (2026-10-20; SOURCE ONLY, UNRUN, no push)

CORRECTION of the note above: the div families were never
"not integrated". Both five-file trees in LIVE are byte-identical
to `5b754f4d`/`5d1dba16` (verified file-by-file; delivery SHAs are
not ancestors only due to metadata-remap intake); PlanRoute
already imports/registers both (`plan-model/PlanRoute.hs`
456/457 + 585/586); all 6 Make targets exist (2 projector builds
+ 2 route builds + 2 E2E). What remains UNRUN is Haskell/native
qualification — source and wiring are complete.

Repairs intaken in `a6967a8d7` (byte-identical from retained
authors, nothing else): both `*RouteCheck.hs` blocker fixes
(unused `unless` import dropped, `Right ast` → `Right _`) plus
the additional Double `Check.hs:34` signature
`String->JVal->JVal`; Muse-owned Make gains the missing
`-inative-hs/jstg-ast` in both projector recipes + closure
comments (Ast lives only there; route recipes already had it).
SDK full review otherwise CLEAR (no other consequential
projector/oracle defect; native-FIRST Float proper rational
round32 subnormal ties, Double exact rational binary64, NaN
class only; pure fixture checks 5/6 PASS, no children).
Authors idle-retained; Float E2E `resolve_java` must be explicitly
bound Java25 in a later Root run.

P `.../jvm-ghc-runtime-roots-installed-hello-first-20261020-yi25grh8`
(FIRST600) NOT admitted: Root31791 exit 1 PRE-CHILD
(`2026-10-20T19:55:15`), 7 admission-host samples, sustained
bidirectional swap 5 intervals / free 23%, NO admission.json, NO
phase-start, NO lease/reserved timestamps, NO Nix/compiler/test
child; heavy FREE. This is a preserved pre-admission resource
failure, NOT a product failure; no guard weakened, no general
Nix infra expansion. Standing permission: ONE fresh manual
resource admission ONLY AFTER 60s recovery evidence reads clear,
same pending 600 (510+90), 0 auto, 0 infra, no extra reserved
time, no old-GO replay.

Bootstrap installer-query review (source read-only) CLEAR:
bound Nix 2.35.3 own root in setup seeds, `local?read-only=true`
+ offline via NIX_REMOTE with exact argv, sanitized same-env
second query, network denied, exact Nix exec only, owned writes;
store+DB read grant is trusted-install-metadata-query only.
Compiler StagePolicyIO unchanged; Nix/Python are not compilation
deps. Fresh real query UNRUN; `C/...-installed-hello-first-....py`
and P source/plan ready and exactly bound.

Float/Double subtraction-with-one-literal source slices dispatched
(2026-10-20; routine envelope, SOURCE ONLY, UNRUN, no push):
useful ordinary-Haskell gap, independent of Hello/FD/asset setup,
no Goal13 activation, no new primop count. Frozen blocks:
`FpSubtract.hs` two-formal signflip-right (`2147483648` /
`-9223372036854775808`) + `OFAdd`/`ODAdd` tails; v1.10 direct
unary-formal + raw-bits envelopes from the integrated
add/mul/div-literal families (reference only, no duplication).
Envelope per family: `projectFloatSubLiteralPlan` /
`projectDoubleSubLiteralPlan :: WantedWorker -> MethodSpec ->
docHash -> sourceHash -> JVal -> Either String Plan` in NEW
`FloatSubLiteral` / `DoubleSubLiteral`; EXACT `minusFloat#` /
`-##`, one canonical 8/16-hex raw-bits literal + one exact unary
formal in either operand position, ordered subtraction preserved
(no commute), bitcast/long-bank/RETURN2, no decimal/host-FP
parse, no new PlanModel/gate/ABI; legacy two-formal FpSubtract
unchanged. Allowlist per author: NEW
`native-hs/plan-{float,double}-sub-literal/**` (projector,
projector check, route check, actual Haskell fixture) + ONE NEW
E2E. No shared edits/ADRs/criteria/oracles. Owners: Float-sub →
retained float-div author
(`/private/tmp/jvm-ghc-v112-java-check-fixes-20261020`, new
branch `agent/grok/0029-float-sub-literal-20261020`); Double-sub
→ retained double-div author
(`/private/tmp/jvm-ghc-native-clz64-e2e-20261020`, new branch
`agent/grok/0029-double-sub-literal-20261020`). Bounds:
source-only, no GHC/JVM/Nix/heavy; `py_compile`/`diff --check`
and pure process-free controls only; authors commit coherently
and stay for fixes; no self-integration/push/descendants.
Muse-only shared PlanRoute/Make/USAGE wiring after review.
Muse+2+Root=4 writers (max 6). Qualification queued UNRUN
(admitted controller + Java25; both operand orders, signed
zero/subnormal/ties/overflow/infinity/NaN-class; no weakening,
no compat claims).

Float/Double subtract-literal families integrated (2026-10-20; SOURCE ONLY, UNRUN, no push): both author deliveries (`bc0556c7f` float, `54b3e3275` double, each with its div-fix commit `ff1ea97f4`/`f383c7e36` on the div branches) reviewed file-by-file — exact primops, 8/16-hex raw-bits either position, ordered subtraction via signflip+add, no decimal parse, no shared edits (exactly 5 NEW files each), no child-spawning in E2E (static scan + `py_compile` clean). Intaken byte-identical in `b09a99234` (10 files) + Muse wiring: PlanRoute imports/registrations, 6 Make targets (projector builds carry `jstg-ast` from the start; route chains word-verified = div closure + one new dir each; E2E selectors refuse pre-child without admission), USAGE paragraphs. Qualification queued UNRUN (strict builds via Root; FIRST/native/JVM/differential via admitted controller + Java25; signed zero/subnormal/ties/overflow/infinity/NaN-class; no weakening). Authors delivered/retained for fixes. Next genuine source work: none specified — slots held, no invented work.

Sub-literal review corrections intaken (2026-10-20; SOURCE ONLY, UNRUN, no push): Root's complete review of both delivered sub families found 4 source-test blockers; both retained family authors fixed in-lane (float commits `14b79e2c` sub-branch + `3101f722` div-branch; double commits `78673463` sub-branch + `c4d7976` div-branch; pure controls only, no GHC/JVM). (1) Float E2E `Fiber.w` descriptors `"[J]"` → `"[J"` at both getfield sites; double E2E confirmed zero occurrences. (2) Both SubRouteChecks: divide-mutant cases now assert own-projector Left plus dispatcher UniqueAdmitted exactly equal to the existing Div projector plan (truly-unknown primops keep outside cases). (3) Reciprocal: both DivRouteChecks' minus-mutant cases now assert Div-projector Left plus dispatcher UniqueAdmitted exactly equal to the Sub projector plan (test-only cross imports, leaf modules, no cycle; no oracle weakening — requested dispatch behavior). (4) Coverage honesty + 2 genuine normal halfway rows each (float 2.0: `0x4C000001`→`0x4C000000`, `0x4C000002`→`0x4C000002`; double 1.5: `0x433FFFFFFFFFFFFF`/`0x4340000000000000`→`0x433FFFFFFFFFFFFE`; exact rational arithmetic verified; all original rows kept; fixture+Python arrays+hash/count updated truthfully: float 30 rows, double 29 rows; finite-overflow/subnormal-result/negative-zero-result remain owed; no x-0 rows). Muse reviewed all four commits file-by-file, verified parents/bases and 8-file byte-carry, intaken, and ran the pure intake gate: `py_compile` clean + 13/13 fixture checks (7 float + 6 double) in 0.022s. Haskell/FIRST/native/JVM/differential remain UNRUN. Writers during fix: Root+Muse+2 authors = 4/6; both authors delivered/retained for qualification fixes, not active implementation now.

Active counts corrected: 285's "4/6" counted completed/idle
retained authors as writers. ACTUAL active now: Root
(qualification/admission) + Muse (integration) = 2/6; div authors
done and idle-retained; upstream normal5/6 idle-owned, NOT
inflight (retained, no duplicates). Refill review: no genuinely
ready independent source fix remains — div review found nothing
further, shared paths are frozen pending Root's candidate
outcome, and everything else specified is done or qual-blocked.
Slots deliberately held; no invented work while swap stops heavy
qualification. Next functional result stays Root-owned:
real install → full207 → fresh Hello after recovery clear.

## Root read-only-local-store feature correction

Root fresh manual resource admission PASSED after the 60s
recovery evidence read clear. Run
R `.../jvm-ghc-runtime-roots-installed-hello-first-20261020-8n7vqaot`:
Root74712 exit 1 collected/CLOSED/FREE
`2026-10-20T20:01:48.495589Z`, 2261 bindings nodrift, 2 ids /
2 groups absent, scratch clean. Original fixed600 stands:
START `20:01:41.301288Z`, WORKCUT `20:10:11.301288Z`, HARD
`20:11:41.301288Z`. The trusted setup Nix query failed at
0.430311s — before any install, compiler, or Hello work — with
the exact stderr `experimental Nix feature read-only-local-store
is disabled; add --extra-experimental-features
read-only-local-store`. Verdict: missing Root setup flag, NOT a
product failure; no product change.

Authorized: ONE MANUAL infrastructure retry 0->1/1 (normal
project hard 1) under the SAME ORIGINAL fixed600
start/workcut/hard-end above — NO extra reserved time, NO new
600, NO auto, NO further retry. Charge elapsed prep plus prior
physical captures; fresh resources/ownership/lease/cleanup are
rebound at GO. If insufficient time remains or the host holds,
STOP. Fix ONLY the setup `NIX_CONFIG` and the explicit bootstrap
argv experimental-feature list to `nix-command
read-only-local-store`; preserve `local?read-only=true`, offline,
no network, no other exec/fork, owned writes, trusted setup role,
finite product profile. The same feature env must reach the
maintained Make query. All prior failures/windows are immutable;
no empty terminal counts as DONE.

Root prepares the fresh owned continuation from
`C/prepare-runtime-roots-installed-hello-first-20261020.py` with
the fixed original deadlines, all prior raw capture charges, and
the exact candidate/assets — no rebuild, no broad suites.
Carries unchanged: capture7, native16, S0 docs, parser20, IO25,
installer2 (N25 + installer2 PASS, candidate `90899b35…`).
Maintained install → full207 → fresh Hello JAR twice
(plain/changed) still UNRUN; the FIRST real query failed, not the
product. Source fix unchanged (3 div checks + Make already
integrated); Haskell/native qualification queues after Hello on
the one heavy. No new approval packet, framework, or user
question needed for normal cap 1 within the remaining original
budget. No push.

Make closure repair (2026-10-20; SOURCE ONLY, UNRUN, no push): Root RO review overturned the 289 integration claim — exactly 51 full-closure Make recipes lacked one or more of FloatSubLiteral/DoubleSubLiteral/DoubleMulLiteral (including native-jar-build and both old DivLiteralRouteCheck targets). Muse verified PlanRoute's actual lane imports plus Div↔Sub cross-imports and patched mechanically (47 full-shape + 2 div-route + float-sub-route + double-sub-route); 4 narrow projector checks untouched; static proof 51/51 complete, zero duplicate flags in patched lanes, `git diff --check` clean, `make -n` resolves on jar + 4 route builds. Haskell/native UNRUN. Writers Root + Muse = 2/6; sub authors idle-retained.

FIRST assembled-source qualification scope adopted (routine existing-goal scope, no new goal/packet/approval cycle; Root executes ONLY, Muse no heavy; Root control scripts/GO/profiles/lease untouched): ONE bounded first-qualification of the genuinely changed assembled source (div/sub projectors + dispatch + corrections + closure repair; exact bound sources = fix tip + Makefile + pinned HOST GHC 9.8.4 on `agent/muse/0028-standalone-adopt-probe-20261019`). NOT a replay/reset/extension of closed 60947/B/N/P/R/F cohorts or old windows — all old failures, costs, window caps, and old candidate evidence stay unchanged; 47 focused PASS carried for unchanged roots/parser/IO/setup, changed div/sub/dispatch/closure lanes qualify fresh. Bounds: 1800s total incl 90 cleanup; CPU60/tree4GiB/24proc/4cores/32MiB/noout120/query5+1/one heavy/fresh host+ownership+lease; at most ONE manual infra retry INSIDE the same original window, zero auto. Priority order with clamps: current native build ≤180, maintained readonly setup/install ≤60 each, full207 + fresh Hello JAR twice ≤390, plain ≤120, changed-greeting ≤180; then the 8 strict div/sub projector/route check builds+binaries as batch permits (per build ≤120, per check ≤20). If the remaining actual wall cannot fit, stop untested jobs — never silently extend. Fresh dynamic admission at Root GO; owned COPY prefix created by Root at prep (no old-prefix/index/receipt writes). Carried context, not admission: Root resource observation C (short 8-sample, ~23% free, no bidirectional swap/zero swapouts — a change, not a GO); tested Nix flag fix (`nix-command read-only-local-store`, `local?read-only=true`, offline) plus finite post-query install profile must ride Root's new snapshot; original feature manual F expired/spent, no GO replay; operator capacity/SSH question still pending, nothing assumed. Next: Root prep/admission/execution, then report. No push.

Root55835 actual (first assembled-source qualification attempt, CLOSED/FREE 20:49:54Z, 3009 bindings no drift): strict 181-module native CLI PASS 68.4185s SHA `9c43f83d…3dfe`; readonly setup Nix PASS .19957s 97 roots; maintained install second Nix ABORT 134 .3877s BEFORE full207/Hello (no validation BEGIN, no JAR). Discriminating probe D (baseline-6 .250s / corrected-0 .245s, 44 stage roots, SAME canonical Nix/argv/env, only 8 standard read clauses + SystemLibrary + /usr/lib + random devices + passwd/group): finite Nix closure/exec/write/network unchanged, supports read-GROUP remedy, no individual-path cause claim; compiler/program profiles unchanged. Pending: ONE manual infra1/1 continuation in the SAME original 1800 (start 20:48:34.531538, workcut 21:17:04.531538, hard 21:18:34.531538; old captures + diag charged to 32MiB; no new time/rebuild/auto/further retry) — already-adopted max-manual1 covers it, no new goal/packet. Concurrent regression-prep: overflow/subnormal-RESULT acceptance for both SubLiteral lanes dispatched to the 2 retained family authors (source-only, owned family paths; Root+Muse+2 = 4/6 during implementation). Hello priority unchanged (full207 + fresh JAR twice, then plain + changed) inside remaining time/caps. No push.

SOURCE-CORRECTED installer acceptance scope (2026-10-20; existing Goal29 routine product fix, no new goal/packet/approval cycle, no acceptance weakening): real Make bugfix (explicit `--store local?read-only=true` + `--extra-experimental-features 'nix-command read-only-local-store'` globals before `path-info`; sanitizer untouched, canonical binary/seeds/validation/errors/cleanup/oracles unchanged) + author regression `test_install_tool_runtime_roots_query_argv.py` intaken author-preserving (722594f7 exact-argv/seed/env-absent/failure-control + b1ae0103 pinned-coreutils/grep followup; SDK adversarial review CLEAR). Reuses passed 9c43 compiler source 07d — NO rebuild. Bounds: SAME ORIGINAL 1800 (absolute start 20:48:34.531538, workcut 21:17:04.531538, hard 21:18:34.531538, 90 cleanup inside; all R+P+D/new-raw charged to 32MiB; CPU60/tree4GiB/24proc/4cores/noout120/query5+1/one heavy/fresh admission). Infrastructure 1/1 remains SPENT — NOT reset, NOT a second infra. Permits exactly ONE explicitly named source-correction qualification (new Make candidate after failing-first fixture), ZERO further retry; no new reserved time, no old GO replay. Root executes ONLY: install ≤60, full207 + fresh Hello JAR twice ≤390, clamped to remaining wall; plain/changed only with time + capture headroom; if insufficient, STOP with jobs UNRUN. Root control scripts/GO/profiles/lease off-limits. Verified pre-commit (Muse, fake-Make light only, no real Nix/GHC/JVM): new 2 argv cases PASS (exact argv incl. both flags + env-absent + failure preservation) + existing 2 failure cases PASS, 4/4 in 0.531s, zero skips; old failing-first (FAIL pre-fix) preserved via Root run. No push.

Overflow/subnormal-RESULT prep intaken (2026-10-20; SOURCE ONLY, UNRUN, no push): both authors delivered (float `896a1b95` +79/-0 fixture, +99/-8 E2E; double `1578e0a4` +72 fixture, +83/-17 E2E), one coherent commit each on owned sub branches, no shared/div edits. Muse reviewed both complete deltas: 4 new NOINLINE direct-unary workers per family (x−(−maxFinite), (−maxFinite)−x, x−minNormal, minNormal−x, truthful names); exact rows verified by independent rational arithmetic (float ±inf + bits 1/80000001 both orders; double ±inf + bits 1/8000000000000001 both orders); all original 2.0/1.5 + halfway rows/assertions byte-identical; decimal fixture spellings follow the float-add maxFinite precedent, prefix-minus/parenthesized-negate folding proven at FIRST (fail-loud at runtime stdout comparison, never silent); negative-zero RESULT stays owed, no x-0 rows, no completeness claim. E2E divergence noted honestly: double launches all six workers through the same protocol (receipts/selected count 2→len(WORKERS), exact six-plan claim); float launches the original two, new rows pure-oracle + whole-binary stdout only. Intake gate: py_compile clean + 15/15 fixture checks (9 float + 6 double, incl. new SHA pins) in 0.024s. Native FIRST + two copied-JAR launches remain OWED (runtime-controller-gated); Haskell/JVM UNRUN. Writers during prep Root+Muse+2 authors = 4/6; both authors delivered/retained for qualification fixes, not active implementation now.

Float six-worker plan selection intaken (2026-10-20; SOURCE ONLY, UNRUN, no push): retained Float author `90aa3632a` (parent `896a1b95` exact, 1 owned E2E file, +28/-16) mirrors the delivered Double shape — launched pipeline now selects all six Float workers (WORKERS gains the 4 NEW_WORKERS tuples verbatim with per-worker equality check; plans/member_bytes/receipts/selected counts 2→len(WORKERS) with exact six-plan claim). No oracle/expectation/fixture bodies touched. Docstring honest: new-four native-backend plan qualification OWED (runtime-controller-gated, not the ordinary Java runtime path), no completeness beyond six selected workers. Intake gate: py_compile clean + 9/9 pure fixture controls in 0.015s. Float author delivered/retained, not active. Both sub families now launch six workers each at qualification time.

Zero-literal projector pin intaken (2026-10-20; SOURCE ONLY, UNRUN, no push): both retained family authors delivered one coherent commit each on owned RouteCheck files only (float `7d80a44f` +2 rows; double `fffd89df` +5/-1), no fixture/E2E/plan/div/shared edits. Float pins b10/00000000 (+0.0) and b11/80000000 (true −0.0) on the real worker name. Double pins b10/0000000000000000 (+0.0) and b11/8000000000000001 with truthful least-magnitude-negative-subnormal naming (ldc_long −9223372036854775807); true −0.0 was already covered by the pre-existing b9 row, and the coordinator's dispatch gloss mislabeling those bits as −0.0 was caught by the author — the committed source is truthful. Muse verified the invented double worker names are sound from source: dispatch is shape-based (`classifyWorkerDoc` runs every projector over the AST) and `selectWorker` matches unit/module/name/ns present in the synthetic doc, so lookup is name-consistent; `unique` asserts projector-Right equals dispatcher-UniqueAdmitted plus gate and exact code. No new wiring needed (both sub lanes registered since `b09a99234`). Intake gate: byte-carry exact on both files, full-delta review, `git diff --check` clean; Haskell execution owed to Root qualification, negative-zero runtime rows stay owed. Writers during pin Root+Muse+2 = 4; authors delivered/retained for qualification fixes, not active now.

Prospective acceptance-continuation 1/1 adopted (2026-10-20; existing Goal29, no new packet/framework/approval cycle): S run (Root31526 EXIT1; lease FAILED-CAPTURE-BUDGET-AND-STANDARD-SEAL, now FREE) proved installer PASS 21:12:27Z / 0.778614s with 44 valid runtime roots, then full207 STOP 140.243s on capture-budget closing headroom (30,152,259B/32MiB — approaching, not breaching); seal failed on readonly scratch dirs while Root's independent census proved all 424 identities/166 groups absent 21:17:50.958261Z; scratch late-cleanup 21:18:49.318335Z retained as FAILED/late, never a within-hard PASS. CORRECTION of this paragraph's prior revision: PID 72727 / CLOSED/FREE 21:00:53Z / 2343 bindings no-drift belong to the PRIOR R installer-FAIL run (no nix-command), not to S; prior commit preserved, this correction is cosmetic per Root (T history metadata already correct) and gates nothing. Sources: S `root-safety-recovery.json` and `root-filesystem-safety-recovery.json` (213 retained files; only 9 canonical owned nonsymlink DIR owner-writes restored). P/R/S original 1800 (hard 21:18:34.531538) EXPIRED; infra1/1 SPENT; source-correction1/1 SPENT; no old GO replay. ONE fresh 600 window (510 work + 90 cleanup), cumulative 1800→2400, aggregate capture 32→64MiB prospectively including all old raw plus late seal/recovery bytes — this committed revision satisfies the RESOURCE-BUDGETS committed-revision-before-execution rule (SDK review CLEAR; no policy-doc edit, no new operator approval under existing BUILD). Exactly acceptance-continuation1/1; zero further retry/auto/extra infrastructure. Reuse read-only, no rebuild/reinstall/new Nix query: binary `9c43f83d…3dfe` (181-module strict PASS 68.42s), compiler-source `07d2756d1`, test `6eb14ac`, S prefix + 44 runtime roots + 207 documents (post-fix tree deltas are install-recipe/regression/E2E/fixture/goal-text only, never compiler inputs). New outputs owned; dynamic ownership/lease/resources refreshed at GO. Unchanged: CPU60/tree4GiB/24proc/4cores/noout120/query5+1/sandbox/oracles/entry/runMainIO/stack/shutdown. Root executes ONLY: rerun failed full207 + fresh Hello JAR twice, then plain/changed only with time + capture headroom; if insufficient, STOP with jobs UNRUN. No compatibility or new-primop claims. Cleanup remedy only after verified retention AND all-process-group absence: owner-write ONLY verified canonical owned nonsymlink scratch DIRECTORY inodes; refuse identity/owner/symlink/ancestor mismatches; never files/retained/source/install; old failed seal retained as evidence. Next: Root guard adaptation + independent delta review, then execution. No push.

Next SOURCE-CANDIDATE qualification scope (2026-10-20; existing Goal29 routine scope, no new goal/packet/approval cycle): the frontend-producer seed record slice changes native-hs resource code, so a FRESH candidate compiler build is required — never claim the 9c43 binary was built from the new tip. ONE fresh 1200 window (1110 work + 90 cleanup), cumulative 2400->3600, aggregate capture 64->128MiB including all old raw/failures/recovery; this committed revision satisfies the RESOURCE-BUDGETS committed-revision-before-execution rule under existing BUILD (no operator approval cycle). Bound inputs: new candidate tip (producer-record shared 134c2545b + verbatim intake f375fa30c) + Makefile + pinned HOST GHC; changed-module focused checks, then native CLI build, then maintained fresh install (new owned COPY prefix) / full207 / fresh Hello JAR twice / optional plain+changed. Prior P/R/S/T all SPENT/FAILED; infra1/source1/acceptance1 NOT reset. Zero automatic/further infra retry; fresh candidate only, no old GO replay. Unchanged: CPU60/tree4GiB/24proc/4cores/noout120/query5+1/oneheavy, sandboxes/invariants/oracles/entry/runMainIO/stacks, S/T. Fresh dynamic admission at Root GO; Root executes ONLY, Muse no heavy. No push.

Correction note (2026-10-20; existing scope, no new budget/approval/packet): the 134c2545b/f375fa30c slice was SOURCE INCOMPLETE — pre-build review found missing fixture constructor fields, a -Wtype-defaults default, an imagined helper CLI in Make, weak shell validation, glob exposure on `?` roots, a PHONY-frontend rebuild coupling, and an unverified emit label. All seven findings are corrected on the new tip (verbatim retained-author helper intake with real-byte SHA binding, atomic writes, and a native-exact --validate mode; shared fixture/Make/USAGE corrections; 13/13 mock-Make acceptance with refusal-before-query; independent cgrun017 intake). The unspent adopted 827dd scope (ONE fresh 1200, cumulative 2400->3600, aggregate 64->128MiB, zero auto retry, fresh candidate only) now covers this corrected tip with no term changes; still NOT executed/SPENT. Final helper corrections (bounded 65537-byte validate read; --validate rejects any explicit emit flag incl bare --roots; 2 focused regressions; 34/34 + 13/13 green) are intaken verbatim as ca2c31efe — the 134c2545b/f375fa30c slice was SOURCE INCOMPLETE, the ca2c31efe tip is the FINAL corrected source, still with no correctness claim before actual GHC/JVM qualification. Final setup blockers corrected on f73bdcd32 (declared-tool frontend hashing, fixture query reach with assertions preserved, stage auto-emit wiring), same unspent 827dd scope, no new budget. Next: Root scoped review of the complete correction delta, then fresh admission. No push.

Infrastructure-correction amendment (2026-10-20; doc-only, no new packet/goal/approval cycle/framework): Root's U run failed on a ROOT INFRASTRUCTURE snapshot mistake (reused S test-source selection covering only 2 native-hs modules, so the helper build could not find InstalledResources), NOT a product/Make defect — U is immutable, closed, and all old P/R/S/T/U failures stay spent with no relabeling. The existing 827dd ONE-1200 allocation keeps its ORIGINAL START 2026-10-20T22:35:04.889893Z / WORKCUT 22:53:34.889893Z / HARD 22:55:04.889893Z including 90 cleanup, cumulative 3600 and aggregate 128MiB UNCHANGED, and explicitly permits ONE manual SOURCE-CANDIDATE-INFRASTRUCTURE-CORRECTION 1/1 for this diagnosed missing-snapshot error; prior infra1/source1/acceptance1 remain SPENT, zero auto or further retry. This is a prospective limited-retry permission, not a reclassified product error or a new window. Root stages a new owned COPY U2 snapshotting ALL tracked native-hs files from EXACT c4f0b96d4 (no product changes), verifies the Make import closure before the child, and applies a correct source binding plus fresh dynamic admission. The passed 830 record f6010a1a1ccddd481dd1f03d2b728446b323e3c2eb89a61184b40615878e45f7 and unchanged helper objects are reused ONLY if bindings permit; no migration or unchanged Python 34+13+4 rerun. The original focused checks, new native build, install, full207, and Hello JAR twice plus plain/changed continue within actual remaining original work time; STOP UNRUN if it does not fit, with no reset, new time, or cap. Root is sole heavy; source c4 product review CLEAR is carried. No push.

Infra2 retry-cap revision (2026-10-20; doc-only, no new packet/goal/approval cycle/framework): U2 failed on a second Root staging error (missing precreated -o/-outputdir for the direct GHC resource check; helper build and controls passed), independently investigated by a fresh read-only adversarial review that proved the missing owned output dir with existing write+exec profile sufficient and found no other concrete setup blocker — U1/U2 immutable, both spent. This explicitly permits a FINAL manual candidate-infra2/2 (prior 1/1 closed FAILED, not reset or hidden), conditional on independent complete U3 delta/preflight review plus fresh dynamic admission: same c4 source, explicit precreated canonical owned resource-outputdir with identity preflight, carrying passed helper binary, 830 record, and static controls with no repeats. SAME ORIGINAL 827dd ONE-1200 window (START 2026-10-20T22:35:04.889893Z / WORKCUT 22:53:34.889893Z / HARD 22:55:04.889893Z incl 90 cleanup, cumulative 3600, aggregate 128MiB) unchanged; NO new time, cap, automatic, or further retry. If insufficient remaining time, STOP UNRUN with no reset. Source product files stay c4 byte-identical; Make/product untouched. No push.

Prospective source-changed qualification scope (2026-10-20; ordinary BUILD under existing authorization, no permission packet): the old 827dd 1200 and infra1/2 windows are PERMANENTLY CLOSED with remaining time forfeited and failures unchanged — not extended or replayed. ONE new source-fixture-corrected 600 (510 work + 90 cleanup), cumulative 3600->4200, aggregate capture 128->192MiB PROSPECTIVE including all old 62,938,984B, failures, and recovery. Rationale: the newly observed fixture SOURCE warning (partial head, now exhaustively cased) must be fixed before fresh qualification, and old complete-input plans/logs already near 63MB need measured headroom for 207 retention. No prior breach relabeled, no automatic or infra retry. Requires: actual new-candidate source/test/Make bindings, exact source completeness and directory guards, SDK complete changed-delta review, and FRESH dynamic ownership/lease/host/swap/disk/cleanup. Carry the PASSED producer record f601, helper binary and outputs unchanged with no repeat of Python 34+13+4 or passed helper steps. Remaining path if headroom permits: maintained resource-check build/run, then FRESH current native CLI build, maintained fresh prefix install, full207, and fresh Hello JAR twice plus plain/changed. Same CPU60/tree4GiB/24proc4cores/noout120/query5+1/network/oneheavy/invariants/oracles. This explicit committed revision BEFORE the new scope GO satisfies resource policy; no self-claimed PASS or compatibility. Root will shrink next qualification to the actual critical path using the maintained leaf; no new supervisor framework. Source-only preparation until review/admission. No push.

Installer-correction continuation (2026-10-20; prospective, ordinary BUILD authorization): U4 ran the passed A6 compiler (180 modules, maintained resource check green, truthful --version) and failed ONLY on the new undeclared sed extraction in install-tool-runtime-roots — an actual installer SOURCE dependency fix (POSIX builtins), not another staging bug; U4 preserved, all old P/R/S/T/U1-U3 closed spent. SAME b766 600 window applies unchanged (START 2026-10-20T22:57:55.824589Z / WORKCUT 23:06:25.824589Z / HARD 23:07:55.824589Z incl 90 cleanup, cumulative 4200, cap 192MiB; no fresh window/time/cap/reset/auto/infra retry) and explicitly permits ONE manual source-corrected installer continuation after this fix plus changed-delta SDK review and fresh dynamic admission. Carry the exact passed A6 compiler built from b766 producer source with maintained resource check, helper, and migration unchanged — NO rebuild, recheck, or re-migration. Bind compiler-source b766 DISTINCT from new installer/test source; demonstrate Haskell/NativeJarBuild inputs byte-identical without claiming A6 as a new source build. Fresh owned COPY prefix work continues: maintained install, then full207 and fresh Hello JAR twice plus plain/changed if remaining headroom allows, else STOP UNRUN with no reset. All CPU60/4GiB/24proc4cores/noout120/query5+1/network/oracles/oneheavy unchanged. Root preps in parallel as sole heavy. No push.

Acceptance-only scope revision (2026-10-20; prospective, existing operator BUILD authority, no new goal/packet/permission cycle): U5 stopped UNRUN for insufficient remaining time with GO FALSE; U4/U5 closed spent and forfeited, no reset. ONE new 600 starting ONLY at fresh dynamic admission after prep/review ready (510 work + 90 cleanup), cumulative 4200->4800; capture cap 192MiB unchanged including all prior 80,176,412B and new prep. Carry the exact A6 compiler b766 plus resource check, helper, migration, and installer/test 3e3ba004e byte-identical with NO rebuild, focused rechecks, or re-migration. Path: one fresh owned prefix copy/install, then full207 and fresh Hello JAR twice, then plain CLI/changed greeting if headroom allows. No auto, infra, or source retry in this scope. Same CPU60/4GiB/24proc4cores/noout120/query5+1/no-network/oracles/invariants/oneheavy. Old failed and successful bytes preserved. Actual CLI/JAR Hello owed; no compatibility claim. Root builds the new U6 capsule in parallel; source review carries unchanged code/bindings with only fresh path/time/scope and dynamic-check delta. No push.

Manual infra1/1 in same window (2026-10-20; prospective, no new time/cap/reset/auto retry): U6 failed on a Root staging error — copied immutable file assets but omitted the empty prefix bin directory the maintained install recipe correctly expects; NOT a product defect, U6 closed. SAME 7cad 600 applies unchanged (START 2026-10-20T23:09:45.034970Z / WORKCUT 23:18:15.034970Z / HARD 23:19:45.034970Z, cumulative 4800, cap 192MiB) and permits ONE manual infra1/1: stage by copying the EXACT qualified U4 prefix directory shape including empty bin, verify canonical owned writable parents plus dev/ino before install, preserve the 655 immutable file hashes with six install outputs absent, after whole-recipe/directory-precondition inspection, SDK changed-delta review, and fresh dynamic admission. Carry the A6 compiler b766, resource check, helper, migration, and installer/test 3e3ba004e with NO rebuild or rechecks. Only remaining original worktime until 23:18:15.034970Z; STOP UNRUN if insufficient, never reset. No further infra, source, or auto retry. Root preps the new U7 in parallel, heavy free until admission. Source unchanged. No push.

Hermeticity-fix qualification scope (2026-10-20; prospective, existing BUILD authority): U7 failed on a genuine product defect — the frontend read the ambient user package DB inside the stage sandbox. Source fix cc8afa0b6 adds unconditional -no-user-package-db to the native caller argv (pinned 9.14.1 guide semantics; genuine GHC passthrough; unrefused), updates all five argv expectations, and adds package-stack guard controls. Completeness delta: the fixed pair is -no-user-package-db plus -package-env - (parseDynamicFlags would otherwise probe ambient/local .ghc.environment files via interpretPackageEnv); the guard requires the exact pair once and refuses the single-flag old argv and any foreign package-db/env/path flag. This needs a NEW source-changed 600 (510 work + 90 cleanup) from fresh admission only, cumulative 4800->5400; aggregate cap 192MiB unchanged CONDITIONAL on U7 physical charges plus forecast holding at admission — Root verifies then, and records any exact measured revision BEFORE running, never after. All old windows closed; no auto, infra, or source retry. A6 is NOT carried as a build input (SourceToJar changed, so a fresh native CLI build ~54s is required); carry installer/test 3e3, helper, and migration unchanged with no Python reruns. Minimal path: maintained native-cli-frontend-checks-check-build (plus the two sibling expectation files as affected inputs at Root's discretion), then new native CLI build, maintained install, full207, and fresh Hello JAR twice plus plain/changed if headroom allows, else STOP UNRUN with no reset. Same CPU60/tree4GiB/24proc4cores/noout120/query5+1/network/oneheavy/invariants/oracles. This explicit committed revision BEFORE the new scope GO satisfies resource policy; no self-claimed compatibility. Root preps independently as sole heavy. No push.

Manual infrastructure-recovery qualification scope (2026-10-20; prospective, existing BUILD authority, no new goal/packet/permission cycle): U8 stopped on a guard-closed transient — the full pre-build 5+1 process census query for pid77276 timed out (6.0030758s, output 0, reaped FALSE), halting the build at module 72; NOT a compiler error. U8's 600 window (START 23:25:38.054620Z / workcut 23:34:08.054620Z / hard 23:35:38.054620Z) is closed with remaining time forfeited; root cause of the individual ps stall is UNKNOWN, no OOM/swap claim (host samples 29..31% free, swapout delta 0). Root ran one separately reviewed bounded recovery with a fresh complete 5+1 census (77276 absent, bindings stable, terminal-recovery-cleanup.json 17af09c4 bound); sealer behavior unchanged, old reaped FALSE never rewritten. ONE new 600 ONLY after prep/review AND a bounded 60s fresh host plus marginal swap/census recovery check followed by fresh dynamic admission: 510 work + 90 cleanup, cumulative 5400->6000; all old windows closed spent, failures preserved. Explicit ONE manual retry for the observed transient query failure with cause UNRESOLVED and current fresh queries recovered; no sampler code/timeout/cap weakening, no automatic or further infra/source retry. Rebuild SAME a240 SOURCE exactly — source pin fixed at a240 even with LIVE additive e8 present; the e8 default-off timer helper is source-only, unused here, NOT claimed included or qualified; compiler/source/test/scope provenance stays honestly separate. Carry unaffected resource/helper/migration/installer plus source/control review unchanged, no repeats. Minimal path: focused checks, then new native CLI build, maintained install, full207, and fresh Hello JAR twice plus plain/changed if headroom allows, else STOP UNRUN with no reset. Capture cap 192MiB unchanged ONLY if the fresh physical forecast fits; any needed measured cap revision is committed BEFORE the run, never after a breach. Same CPU60/tree4GiB/24proc4cores/noout120/query5+1/network/oneheavy/invariants/oracles. If the new 5+1 query fails again, STOP and investigate before anything else; the budget does not keep rolling. Root preps new U9 in parallel; no heavy until review/recovery complete. No push.

Assembler-chain source-candidate qualification scope (2026-10-20; prospective, existing BUILD authority, no new goal/packet/permission cycle): U9 closed the U8 window spent on a genuine product defect — the accepted frontend's pinned clang assembler died with posix_spawnp EPERM inside the stage sandbox because the stage allowedExecs never granted the finite tool-plus-interpreter chain (the pinned clang is a store script with an absolute store-bash bang line). New source tip (this slice, UNRUN): pure FrontendExecBinding policy (pinned clang name, depth bound 4, first-line chain-step parse with all refusal shapes) + 14-row focused check + Makefile check-build target; SourceToJar caller-owned IO (first PATH-order hit probe, bounded 2048B head reads, canonicalization through resolveExecTarget, invocation/target pairing, fail-closed refusals) wired through both staged-pipeline call sites; timer fallback corrections and the fixed -no-user-package-db/-package-env- pair carried unchanged; no PATH/exec/write widening, no ambient lookup, no oracle weakening. ONE fresh 900 (810 work + 90 cleanup) ONLY after changed-delta review and fresh dynamic admission, cumulative 6000->6900, aggregate capture 192->256MiB prospective including all old raw/failures/recovery; this committed revision satisfies the RESOURCE-BUDGETS committed-revision-before-execution rule under existing BUILD. Prior U8 window closed spent, all older windows closed; zero auto/infra/source retry, no old GO replay. Minimal path: maintained frontend-exec-binding-check-build plus affected native checks (incl. 25 timing legs), then fresh native CLI build from the new tip (no prior binary carried as a build input), maintained install to a new owned COPY prefix, full207, and fresh Hello JAR twice plus plain/changed only if headroom allows, else STOP UNRUN with no reset. Same CPU60/tree4GiB/24proc4cores/noout120/query5+1/network/oneheavy/invariants/oracles/entry/runMainIO/stacks. Expected-pin authentication stays UNMET (observed/pre-post hashes are not trusted pins; installer/discovery obligation unchanged). Root executes ONLY as sole heavy; Muse no heavy. Actual Haskell/JVM qualification owed. No push.

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). No ledger IDs are currently
owned here — all 48 defects predate the native backend; product
scope and qualification order unchanged. Pointer only. No product
change.

## Native-plan v1.13 interface freeze (2026-10-21, Goal29 step 5, routine)

Reviewed contract (Root + v1.12 source-seam review CLEAR, no new
architecture): new gate `native-plan-v1.13` = existing v1.2 WORD
vocabulary PLUS ONLY the two bare ops `"ludiv"` / `"lurem"`.
Haskell `planGateV113`, constructors `OLUDiv` / `OLURem`; Java
`GATE_V113`. Each new op pops LONG, LONG and pushes LONG via the
exact fixed `Long.divideUnsigned` / `Long.remainderUnsigned`
`(JJ)J` calls — no generic calls, no carrier/limit/new-ABI
change. All old gates, accepted sets, and refusals unchanged;
old readers/gates refuse the new ops and the new gate. v1.13
rejects FP/tail/frame/`lreverse` and every other newer family.
Projector API:
`WordQuotRem.projectWordQuotRemPlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan`
— exact 2-Word closed reentrant form, direct `quotWord#` /
`remWord#` only, actual AST operand order (division is
noncommutative; duplicates/reversals preserved, never guessed),
full identity/banks-X0Y1/raw-hash prereqs, all strict validation
retained. `quotRemWord#` (multi-result) is OUT of this slice. No
approval packet; authors depend on this text. No push.

## Adopted generic collection profile (additive, 2026-10-24)

Adopted: additive generic module profile `finished-collection-v1`
geometry plus placed `FUNCTION`/`THUNK` infos with VOID-erased banks
over the unchanged `mplan-module-v2`/finished-method wires. Admits
pure bodies and first-order sibling/import tail transfers with
placement-resolved targets (`nativeUniqueAdmitted` full identities,
module-global labels, declared Info); v1.11 frames, multi/zero-CAF
populations, and entry-less libraries refuse loudly on their owning
seams. Single-CAF modules with a recorded `:Main.main` entry join
today. Haskell owns joining (no re-lowering in Java); the envelope
binding for the collection path is still open. Interfaces:
`ModuleCollection.collectEntryMethods/verifyEntrySelection`,
`ModuleScaffold.assembleCollection`. Exact-Hello behavior and all
acceptance criteria unchanged. No push.

## Entry+continuation seam note (2026-10-24, additive, honesty record)

ENTRY+RETURN_POINT continuation lowering is built up to a precisely
reported wall, not claimed complete: import wrappers lower through
new `checkImportWrapper` (mirror of the frozen `validatePlan` top
checks with strictly resolving `resolveWrapperTargets`; frozen
`validatePlan`/`checkTargetBindings` untouched, no target rewritten).
The continuation path (`continueOrRefuse`) replays the pure entry
prefix then refuses loudly at the first frame op — the five
frame-stack carriers (`reserve`, `reserve_failed`, `push_w`,
`pop_info`, `pop_w`) have no `FinishedOp` vocabulary, print-string
data bindings have no read carrier, and placements can never carry
RETURN_POINT infos per the model's own fence. No vocabulary was
extended; pure-adapter and v1.11 refusals are unweakened and
byte-identical. A called NOINLINE worker with result-to-IO branching
remains unexecutable until those carriers exist; the fixture
predictions stay UNVERIFIED. No push.

## Closed frame-carrier seam (2026-10-24, additive, vocabulary frozen)

Private closed frame operations ride the EXISTING `FInvokeVirtual`
carrier gated by exact-triple allowlists — no new `FinishedOp`
constructors, closed vocabulary untouched. Haskell
`admittedVirtuals` and Java `ADMITTED_VIRTUAL` each admit exactly
these six (owner `ghcjvm.rts.Fiber`):
`pushInfo (Lghcjvm/rts/Info;)V` (existing),
`reserve (II)Z`, `reserveFailed ()I`, `pushW (J)V`,
`popR ()Ljava/lang/Object;`, `popW ()J`.
Replay is verbatim per the PlanFrame111 precedent (operands arrive
via preceding stack ops; only the consuming invoke is emitted;
PopInfo shape is `popR` followed by `pop`). Stack discipline:
reserve-before-mutation, untouched failure return, saved layout
excluding the return Info, balanced resume pops, native-resolved
FUNCTION geometry, unique RETURN_POINT allocation. Method identity
is full binding plus role/global label: `validateFinishedMethod`
matches any `(binding, "b"++label)` entry (signature frozen; the
collection passes multi-entry placement contexts). cgData indexes
are metadata identities only: strings materialize as kind=`addr`
statics through the Linker and read through the existing statics
window — no runtime data ABI is invented. Wrapper/continuation
profiles stay additive and exact; frozen `validatePlan`,
pure-adapter, and v1.5/v1.11 gates are untouched. Java never
re-lowers Haskell. No push.


Adopted from R commit d91136a76a6570a96a2a105be79acdc7d73edd70 (exact section; criteria/history otherwise unchanged):

### Closed REF/VOID tail-body extension decision (2026-10-25)

Fresh bounded source reviews at b755232a4295f326620791ec51a848f32970dd22
identify a useful independent lowering lane on existing FinishedMethod
operations. This does not add a JSTG/RTS ABI or widen generic replay.
Muse retains the whole native outcome, author corrections and shared joins.

A new disjoint ModuleRefTailLower helper/check may lower capture-free
top-level closures with VOID-only formals and direct, exactly saturated
global tail applications. Resolve full binding identities, owning document,
arity, representations, labels/Infos, imports and static-value kinds from
the actual validated AST/request and authoritative placement. Refuse unknown
representations, captures, local targets, nested control flow, partial or
oversaturated calls, and unproven operands. Owned positive-arity FUNCTION
values may use the existing validated Pap.ofFunction pattern; imported
function values remain refused. Existing imported direct calls, r-bank
writes, Fiber.next and CONTINUE keep explicit Haskell dispatch unchanged.

PlanModel's word-oriented vocabulary cannot represent these operands.
Do not counterfeit a scalar Plan or accept caller-supplied finished methods.
The integrator first establishes an explicit AST-derived body alternative
at the collection join. Assembly re-derives the helper output from the same
validated source and resolved context and compares exact methods, retaining
existing FinishedMethod validation. Preserve pure/frame admission and the
original f914 frame-pair/descriptor decision unchanged. A shared request
must be the exact validated produced request, or equivalently revalidated;
an unchecked caller request is insufficient provenance.

Constructor statics, CAF thunk cells and string-address cells differ.
Never treat an arbitrary statics slot as an evaluated closure. Admit only
source-proven values with established existing kind/lifetime semantics;
otherwise refuse explicitly. Arbitrary incoming REF formals/Fiber.takeR,
heap/case lowering and new CAF/blackhole behavior are outside this slice.

Muse may assign only the new helper/check and owned fixtures to a separate
writer once this context interface is stable with the current frame owner;
Muse owns shared Scaffold/Produce/Make integration. Use available capacity
for this alongside retained boot and acceptance corrections, within six
total writers and one heavy job. Do not duplicate A's frame implementation.

The first narrow result proves real compiler-recorded root/runMainIO tail
wrappers by AST identity, independent of Hello names/table positions.
The functional milestone remains a fresh external changed-greeting program
with a renamed owned action helper, copied standalone JAR and exact output.
That milestone also requires actual string/CAF/static/IO dependencies to be
implemented and qualified; this helper alone does not prove printing,
I#/boxing, general static payloads or the noinline worker case. Positive
and refusal checks cover actual AST-to-method production and the assembly
join, including wrong arity/identity/kind and supplied-method mismatch.
All execution is currently UNRUN; host/retry/sandbox/oracle safeguards,
full-export library behavior and acceptance criteria remain unchanged.
No new goal, approval packet, broader compatibility claim or push.


Adopted from R commit c26cc0e8fac0c280fa10a1d99a80850ed8301f22 (exact section; criteria/history otherwise unchanged):

### Frozen-pair formal-arity field clarification (2026-10-25)

The f914 decision's arity1/factory1 is literal: the frozen pair must carry
MethodInfo.miFormalArity = 1, independently of miIncomingW = 1 and
miIncomingR = 0. A generic formal0/incoming1 record does not preserve this
descriptor. IntNonTailCallFrame's idArity and idWords are distinct fields.
Current frozen Java Codegen carries resumeInfo.arity()1 and its Info.block
factory yields formal1; Info.blockWithFormal passes an explicit formal0
unchanged. Calling the latter physical1 does not retain the required field.

This clarifies the existing decision; it does not change acceptance or the
RTS/wire ABI. Preserve generic0 through its existing closed profile. Complete
the coordinated pair-specific native record, finished-method admission and
Java mechanical consumer/factory path as one outcome, with exact positive
metadata/factory1 and refusal controls plus unchanged generic0 coverage.
Muse owns the required shared consumer edits; a writer allowlist limited
to native files is not a reason to substitute0. Keep author corrections
within the same outcome. Do not broadly admit arbitrary RETURN_POINT arity1.

At immutable0a075792311ee0727c22d6729c3a0442fc4e738d, the native helper and
consumer still use0; this is a source contract mismatch, not a demonstrated
runtime failure. The per-half bounds and old combined-plan routing fixes
are separately source-coherent and need not be undone or re-proved.
Execution remains UNRUN; no protected oracle, resource cap or goal criterion
is changed. No approval packet or push.


Adopted from R commit 940be6e0843c57ed1d50e96012d8c89232393456 (exact section; criteria/history otherwise unchanged):

### Installed boot-library artifact reuse: bootstrap milestone (2026-10-25)

A scoped fresh read-only assessment of current SourceToJar/InstalledResources,
Goal29 criteria and accepted ADR0006/0012 identified the remaining ordinary
boot-only Java semantic compile at compileCommandNoEntry. Native validation
and Python-free driver code do not remove that lowering dependency.

Adopt an installed, validated library-only archive as an intermediate
fresh-user compilation milestone. An ordinary invocation may copy/reuse
those exact bound library classes, then lower every fresh user/local module
through native Haskell and the existing mechanical API writer/envelope and
assembler. This is ordinary installed-library reuse, never a cached Hello
or a substitute user program. Native decline must remain explicit on this
milestone, not silently invoke Java semantic lowering for fresh source.

The resource interface must bind archive bytes, complete ordered boot index
and document hashes, source/frontend/compiler/writer identities, source
profile/JSTG/RTS ABI/JDK/machine/native OS-architecture profile, feature
manifest and licenses. SHA integrity alone is not semantic provenance.
Keep native boot semantic validation/reuse and original validation receipts;
establish the setup producer's actual source-to-class provenance. Refuse
stale/mismatched/incomplete inputs, executable entry metadata, cached user
modules or unexpected archive entries. Preserve full-export library data,
classfile restrictions, Loader/Linker checks and duplicate/collision refusal.

Reuse only an owned verified copy; recheck resource/manifest at use and
bind the copied bytes. Preserve cleanup and atomic publication. Extend
typed success evidence with an explicit archive-reuse receipt; never
fabricate observed compile argv for a stage that did not run. Reuse the
existing ModuleEnvelopeMain appendOwned and AssembleExecutable path.

A reference-Java-produced library during setup is explicitly a BOOTSTRAP
artifact. It cannot prove native boot-source compilation, whole207 native
lowering or Goal29 completion. Criteria1-8 and the whole-supported-binding
requirement remain unchanged; native family implementation continues.
Replacing the setup library producer with Haskell remains required for the
whole-backend claim. Do not relabel a Java semantic producer as mechanical.

Muse owns the small resource/receipt interface, shared integration and
parallel installer/helper/refusal/consumer work once that interface is
stable. Retain current authors, source fixes and actual fresh IO lowering.
This creates no new pipeline, ABI, goal or approval packet, and changes no
execution/resource/retry authority. All setup/build/run is still subject
to fresh admission and the single heavy lease. No artifact is qualified
by this decision, and no performance or compatibility expansion is claimed.
No push.


Adopted from R commit 63437a555d91778bc7a1cbf3c76f6acb0b8ba4f0 (exact section; criteria/history otherwise unchanged):


### One source-journal recovery window109 (2026-10-25)

Source108 stopped EXIT1 at07:30:42.082258Z after1905.8267958750948s;
the owned journal-growth guard raised its64MiB limit. Last emitted growth
was66985912B; the failing sample's exact highwater was not emitted.
Cleanup proved reaped/group-gone/anchor-closed. Preserve that failure and
all partial code. All309722 reserved seconds are CLOSED without credit;
ordinary107-108 is exhausted and infrastructure4/4 remains SPENT.

Under the standing operator direction to size source-agent allowances for
sustained work, prospectively authorize exactly ONE manually initiated
source-only recovery window109,309722->316922. This is the explicit
source108 journal-cap recovery exception1/1, not an ordinary clean-terminal
continuation, infrastructure retry reset or automatic retry. No110 follows.
Muse retains the same large native source-to-JAR outcome, authors and
shared integration; reconcile incomplete tasks/partials before delegation.

The observed66985912B/1905.8267958750948s scales to about239.3MiB over
7140s. This is a source-capture sizing forecast, not a performance result.
Set the prospective per-window owned evidence-growth cap to384MiB, giving
headroom above that forecast, and the cumulative source-capture ceiling
to1536MiB. Raw16MiB, record8MiB and query4MiB+128KiB stay unchanged.
Reserve the full404.125MiB before launch. Fresh accounting charges at least
the ENTIRE old1024MiB ceiling, or the observed cumulative amount if larger,
without deletion credit. This charge floor is conservative budgeting, not
a measurement or proof that the unreported failing sample stayed within
the old ceiling. Record that uncertainty; do not rewrite historical bytes
or claim an exact source108 final highwater. New evidence remains bounded.

Keep7140work/58cleanup/2evidence,512modelsteps,CPU1800observer/600Muse-
descendants,tree4GiB/24process/progress600,owned-path8192 and existing
source-only sandbox/SDK/numeric controls. Fresh FULL ownership must prove
no live project Muse/unknown process before launch and bind the failed108
outcome, diagnosed guard assertion and successful cleanup. The new guard
must require that explicit failure shape rather than relabel it NORMAL0.

This changes source-work wall/capture authority only. Compiler/test CPU,
heap, capture, retry/native reservations, disk floor, host recovery,
single-heavy lease, network/sandbox, independent oracles and no-push rules
remain unchanged. No compilation is admitted by this decision. Useful
source corrections and production joins continue while heavy work waits.

### Adopted R scope be96f988: windows110-111 + runner3 readiness (2026-10-25)

Exact section from /private/tmp/jvm-ghc-muse-source12-scope-20261022 commit be96f988ceb8f2afce389a50916c1058d78ece43 ("Continue native source outcome and one unlocked-runner inventory"); no older criteria, history or unrelated work touched. Execution UNRUN in source sandbox.


### Continuing source outcome windows110-111 (2026-10-25)

Source109 ended NORMAL0 at08:36:49.222700Z after2630.6840755s;
pid70403 reaped/group-gone/anchorclosed. All316922 reserved seconds are
CLOSED without credit. Its claim of a source-complete production join is
not accepted: the upstream scalar selection and generic assembly still
precede/reject REF lowering; body-alternative records remain unwired.
Investigate that actual call graph before the next attempt, retain all
partials/authors, then complete the same LARGE outcome. Qualification is
not a prerequisite to these source corrections. Do not end with active
author workflows or label a partial method hook a completed producer.

Prospectively reserve TWO ordinary source-only7200s windows110-111,
316922->331322 (current110->324122). Any next window needs the preceding
NORMAL0/reaped/group-gone plus fresh FULL ownership and complete capture
accounting. No failed retry/reset; infrastructure4/4 and source108's
manual exception remain SPENT. Muse keeps decomposition, shared
integration, retained-author fixes and delivery across these calls.

Observed source109 capture charge1148180090B leaves insufficient room
for two full404.125MiB reservations under1536MiB. Set the prospective
cumulative source ceiling to2048MiB; two reservations total847511552B
fit with151792006B remaining. Keep journal384MiB/raw16/record8/query4MiB+
128KiB per window. No deletion/time credit; source108's unreported final
sample and conservative old1GiB debit remain explicitly preserved.

Owned session paths rose from7301 to7644 across the last terminal
observations, approaching8192. Set the prospective source-only path cap
to12288 for these windows; the progress adapter changes exactly that
constant. Check8193/12288 acceptance and12289 refusal; carry unchanged
traversal/owner/no-deletion/record controls. Fresh actual census checks
the real tree. This is bounded source-capture sizing, not speedup evidence.

Keep7140work58cleanup2evidence/512steps/CPU1800observer600Muse-desc/
tree4GiB24process/progress600, sixTOTAL/disjoint stable ownership and
ONEheavy. Compiler/test CPU/heap/capture, native reservations/retries,
host recovery, disk floor, sandbox/network/oracles remain unchanged.
No GHC/JVM/make/generated-helper/SSH in Muse's source sandbox. No112,
approval packet, new orchestration framework or push.


### Runner3 readiness after the operator unlock (2026-10-25)

The operator now reports 'Unlocked; request approved'. This is a changed
external signing state, not evidence authentication or tools passed.
Reserve exactly ONE fresh runner3 watchdog-bootstrap/readiness attempt,
6729->6799 (70s fully charged), using the existing hash-bound v3 protocol,
artifact/plan/tool manifest and carried controls. No reset of old retries.
Keep local60s work plus bounded cleanup within70s/clientCPU10/64KiB per
stream128KiB total; remote watchdog24s/CPU5/64KiB capture and the fixed
35288-byte supervisor upload into an owned700 directory with verified
hash and existing cleanup/refusal protocol. DEBUG1 is local protocol
evidence only. Strict host keys/no forwarding/proxy/multiplexing/passwords.
No project or Nix-store copy, fetch, build, install, qualification or
automatic reconnect. A successful inventory still needs fresh sustained
remote admission and a separately bound implementation batch before a
heavy run. Preserve unknowns and earlier failures. Source work is
independent; no current build cap or lease changes.

## Producer/consumer provenance decision (2026-10-28, sole integrator; acceptance criteria UNCHANGED)

Context. The retained boot closure (207 JSTG docs, index
`a0b6d3977c18ce892c0383dbabdf30d005af85bcc0e3c8b990f244aa084f14e1`)
was produced by frontend `830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e`
(all 207 doc hashes re-verified byte-equal in
`jvm-ghc-wt-0029-recovery-20261028/.build/demo-bootlib/docs`).
The current pinned frontend is
`2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5`,
which adds `--discover-sources` (required: the native driver runs it
unconditionally for every fresh compile). Regenerating the 207 library
docs with the current frontend is not responsibly feasible here: the
exact per-module export flags for the base 204 are not recorded
in-repo (only DynFlags names survive inside the docs), so byte-identical
reproduction cannot be established by construction, only by unbounded
trial. The `prepare-demo-stage` seed-build branch over the staged list
(which names foreign-worktree absolute paths) would record the new
frontend SHA over old bytes; that branch is NOT used for any provenance
claim (source-path ABA stays explicit: staged docs are byte-copies of
830f-produced retained docs, never products of 2cde).

Decision. Keep producer truth byte-for-byte (retained index + docs
reused, never rebuilt via seed-build) and add an explicit
producer/consumer separation: new snapshot companion record
`bootlib.consumer.json` (schema 1) binding producer
(frontend 830f, index a0b6) to consumer frontend 2cde plus the ordered
207 doc rows, minted only after full `jstg2` re-validation of all 207
installed copies. The native boot gate keeps its exact-equality default
(index frontend must equal the installed frontend); on mismatch it
accepts ONLY with a strictly validated consumer record (live index
bytes, live frontend snapshot, ordered docs, pins all exactly equal),
otherwise it refuses exactly as today. No equality is weakened, no hash
spoofed; the alternative path is more evidenced, never less. Validity
of the boot docs is re-established per compile by the native
BootValidation gate over snapshot bytes (frontend-independent; the
frontend never reads boot docs). Recorded here; criteria 1-8 unchanged.
Requires a fresh read-only adversarial review of scheme plus diff
before the rebuilt native command is accepted for the Hello outcome.

## Queued boot lanes qualified (2026-11-02, tree `79d80c88b`)

The previously source-only boot lanes now compile `-Wall -Werror` clean
and execute PASS with zero source changes (one job at a time,
`nix develop --offline -c`):

- `make native-boot-archive-reuse-check`: 176 PASS legs,
  `boot archive reuse checks passed`.
- `make native-boot-native-receipt-check`:
  `boot-native-receipt-check: 38 legs passed`.
- `make native-boot-validation-check-build && timeout -k 10 120 .build/native-cli/bin/boot-validation-check`:
  16 PASS legs, `BootValidationCheck: 16 checks passed`.
- `make native-boot-native-gate-check-build && timeout -k 10 120 .build/native-cli/bin/boot-native-gate-check`:
  `BootNativeGateCheck: automatic-boot gate checks passed`.

No test or assertion was weakened. This covers the
`BootNativeGate.hs` / `BootNativeGateCheck.hs` automatic boot gate plus
the `bootlib.consumer.json` producer/consumer snapshot separation gate's
native Haskell side; the Python `boot-consumer-record-check` audit is
unchanged and is not part of this qualification.
