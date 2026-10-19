<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0026: Whole-method typed plan v1 (Haskell-produced method plans)

- **Status:** Accepted (2026-10-17, by the integrator on the
  completed bounded read-only delta review of `5b9e7a79`
  (wire-shape correction of `33355018`); operator may revise
  or retract)
- **Date:** 2026-10-17
- **Goals:** 0029 (native Haskell backend); 0028 (bridge wave, carried)
- **Amends:** nothing yet; **extends beyond ADR 0025**, whose scope
  stays the 3-node v0 `+1` worker. ADR 0025 and the T1 path are
  preserved, not rewritten: the legacy `+1` route keeps its
  gate, its wrong-literal refusal, and the frozen 7-key receipt.
- **Does not cover:** any other rep, Force/eval machinery,
  allocator/scheduler design, goal activation, performance claims

**Labels.** FACT = read from pinned sources or cited evidence.
DECISION = this record (proposed). INFERENCE is marked.

## Context

FACT (pinned Java and Haskell sources): Java still chooses slots
and opcodes — `IrBodyEmitter.emitInline` hardcodes the `IntFamily`
`+#` emitter with an opcode switch and per-node word locals via
the caller `m` allocator; entry/branch/bank/return shape lives in
`Codegen` (prologue, `goto_`/`areturn`, result-bank delivery) —
while `Jstg.Model` is a shape summary only (bind name/reps/
rhs-kind/nargs/body-tag/primops; no slots, labels, or typed
instructions). Every literal/operator flag re-pays this
interpretation cost in Java.

DECISION (proposed): the scalable seam is a HASKELL-PRODUCED
TYPED WHOLE-METHOD PLAN alongside the unchanged T1 — never a new
public flag per operator or literal, and never a second JSTG
lowerer in Java.

## Trust boundary (normative)

DECISION (proposed): `source_sha256`/`plan_sha256` bind inputs;
they do NOT prove semantic equivalence by themselves. Semantics
are owned by native Haskell admission (gate over JSTG) and
lowering, evidenced by independent oracles (native-GHC
differential on every MVP branch/input/overflow leg). The Java
adapter replays typed API calls against the checked plan only
(labels, scopes, hierarchy, exception translation, verify
bytes); it must not reinterpret JSTG, choose opcodes, allocate
slots, or smuggle a second lowering through replay.

## Contract: PLAN v1 (separately versioned, small, exact)

DECISION (proposed, revised against actual `Codegen`/*Fiber*
sources after blocking review of the first draft — the static
`(JJ)J` ABI, the intrinsics, the T1 coupling, and the dense
slot rule below are all corrected here; the first draft is
superseded, not amended in place): one versioned object,
canonical JSON V1.1 (sorted keys), embedded as
`META-INF/ghcjvm/method-plan.json`. Top-level keys, exactly:

- `plan_schema`: must be `1`.
- `worker`: full identity `{unit, module, name, ns}` (strings).
- `method`: `{owner, name}` binding the emitted method. The
  owner is the generated `Code` subclass `hs/<unit>/<module
  slash>` (NOT `Closure`); the method is private instance
  `b<label>(Fiber)I`.
- `source_sha256`, `doc_sha256`: hex of the compiled source file
  and of the input JSTG document bytes (same binding discipline
  as the sidecar gate).
- `profile`: must be `"mplan-blockInt-v1"`.
- `descriptor`: JVM method descriptor string; must equal
  `"(Lghcjvm/rts/Fiber;)I"` — the actual block shape
  (`Codegen.MT_BLOCK`, `withMethodBody("b"+label, MT_BLOCK,
  ACC_PRIVATE)`): INSTANCE method, `this` receiver, one
  `Fiber` parameter, `int` return, `ireturn` exit.
- `reserved`: must equal exactly `[{slot:0, cat:1, type:"ref",
  role:"receiver"}, {slot:1, cat:1, type:"ref", role:"fiber"}]`
  — the slots the entry path actually addresses (`aload(1)` in
  `loadW`/`loadTakeR`). Slot 0's class is the plan's
  `method.owner` type; slot 1's class is `ghcjvm/rts/Fiber`.
- `slots`: array of `{start, cat, type}` NONOVERLAPPING physical
  intervals with `type` in `{"long","int","ref"}`, `cat`
  matching width (`long`→2, `int`/`ref`→1); a cat-2 interval
  occupies `start` and `start+1` (upper-half TOP: addressable
  only as the pair, never split or overlapped). Haskell slots
  start at 2 (`Method.next=2` after reserved 0/1);
  `max_slots` is the highest occupied index + 1 including
  reserved. Long args start at 2/4 covering `[2,4)`, `[4,6)`;
  mixed longs need not be even — only nonoverlap is checked.
- `code`: array of physical JVM ops (grammar below), executed
  in array order; first instruction is the single entry state.
- `admission`: attached producer ASSERTION with EXACT 4 keys
  `{worker, doc_sha256, source_sha256, gate}` (no extra keys):
  `worker` is the exact 4 identity strings
  `{unit, module, name, ns}`; `doc_sha256`/`source_sha256` are
  hex; `gate` is the literal `"native-plan-v1"`. Bindings must
  equal the plan's own — an assertion plus bindings, NOT a
  semantic proof. Trusted Haskell admission/lowering establish
  semantics; hashes are provenance only. Java checks presence
  and equality (structural/bindings/ABI/member validation)
  only. Independent native differential evidence is required
  alongside.
- `regions`: must be `[]`. `source_meta`: must be `{}`.
  Nonempty either refuses (explicit future scope, closed now).
- `limits`: `{max_slots:16, max_instructions:64, max_labels:16}`;
  exceeding any refuses.

Wire shapes v1 (exact keys per record — no extra keys
anywhere; value encodings fixed; Java selects NOTHING):

| op | exact keys | value encoding |
|---|---|---|
| `aload`, `lload`, `iload` | `op`, `slot` | `slot`: JSON integer, a declared interval start matching the op (`long`→lload, `int`→iload, `ref`→aload); mismatch refuses |
| `lstore`, `istore` | `op`, `slot` | same slot rule (`long`→lstore, `int`→istore); these are the only store ops in v1 |
| `ldc_long` | `op`, `value` | `value`: canonical-int64 decimal STRING (LowerAddLiteral form) |
| `ldc_int` | `op`, `value` | `value`: JSON integer, `-2^31..2^31-1` |
| `getfield` | `op`, `owner`, `name`, `descriptor` | strings; must equal `ghcjvm/rts/Fiber`, `w`, `[J` (sole v1 field). No `invoke*` of any kind exists in v1 |
| `laload`, `lastore` | `op` | no operands (stack-implicit long bank words) |
| `ladd`, `lsub`, `lmul` | `op` | no operands; two's-complement long wrap (== GHC wrap) |
| `lcmp` | `op` | no operands; signed compare consumed by the next branch |
| `ifeq`, `iflt` | `op`, `target` | `target`: string label name |
| `goto` | `op`, `target` | `target`: string label name |
| `label` | `op`, `name`, `initialized` | `name`: unique nonempty string; `initialized`: sorted array of unique slot starts (JSON integers) |
| `ireturn` | `op` | no operands; exactly one, terminal, last |

No T1 cross-coupling: the plan is independent of T1 (old T1
cannot cover branch/sub/mul and stays untouched).

Initialization as data (checked on EVERY path): entry locals
are exactly the generated owner + `Fiber`; all other slots
start UNINITIALIZED (TOP) and reserved 0/1 are immutable. Slot
types derive from `reserved`+`slots`; every unlisted slot is
TOP. A `label`'s `initialized` set must EQUAL the
predecessor definite-initialization INTERSECTION (join over all
incoming paths); every subsequent load's slot must be
initialized. Block-entry locals are typed and the operand
stack is EMPTY at every label. Cat-2 intervals keep
upper-half TOP with nonoverlapping occupied ranges.

Canonical bank sequences (Haskell spells every op above; Java
replays byte-for-byte against the template — deviation
refuses). Read word: `aload 1; getfield Fiber.w:[J; ldc_int
index; laload; lstore dst`. Write word: `aload 1; getfield
Fiber.w; ldc_int 0; lload src; lastore`. Exit: `ldc_int 2;
ireturn` (`Abi.RETURN(=2)` contract-fixed, never Java-chosen).
The bank indices are Haskell-chosen immediates; their input
binding is proven by admission plus differential legs, never
by Java.

Deterministic order: array order is execution order; labels are
symbolic (no numeric addresses). Refuse the module whole on:
duplicate/undefined labels, type/cat/interval/init mismatches,
`initialized` ≠ predecessor intersection, uninitialized load,
descriptor/reserved/profile/method-binding mismatch, unknown
ops/shapes, extra keys, template mismatch, backward branches,
nonempty stack at labels, falloff or unreachable malformed
endings, limit breaches, any source/proof mismatch
(fail-closed, same as the bridge). Every reachable exit stores
the result word to `w[0]` then the status `2`; a common
terminal tail is acceptable.

## Receipt and version scope (normative)

DECISION (proposed): a NEW protocol receipt resource
`META-INF/ghcjvm/method-plan-receipt.json` with its own version
(`plan_receipt_schema: 1`); keys: `plan_receipt_schema`,
`worker`, `source_sha256`, `plan_sha256` (hash of the embedded
plan bytes), `emitted_class`, `class_sha256`. The plan is
independent of T1: NO `t1` field, NO const cross-coupling (old
T1 cannot cover branch/sub/mul and stays untouched), and
`lowering-receipt.json` with its frozen 7 keys is untouched.

## Consequences

- The general `+#`-literal (`+2`) is demonstrated as the FIRST
  plan instance, not as a family-selector flag; the legacy `+1`
  T1 route and its refusals stand.
- After adopt/freeze: three disjoint writers — (a) native
  plan/types/layout/lowering, (b) Java decoder/replay/verifier,
  (c) maintained Haskell accept fixture/tests; parent owns
  shared Main/Codegen/receipt/install only.
- MVP evidence (later goal work, not this record): actual closed
  reentrant two-rawInt worker with a surviving branch and
  several primops; native/JAR legs on both branches, distinct
  inputs, overflow; malformed label/type/cat-2-interval/
  member/descriptor/source-binding refusals.

## Additive BUILD candidate: two-method collection transport

**Candidate decision (2026-10-19).** The accepted single-plan contract above,
all individual Plan versions/gates and the six-key receipt remain unchanged.
This extension is prepared in an isolated candidate for Muse's live adoption;
it establishes no compiled qualification or Goal0029 completion. A fresh
read-only source review precedes dependent candidate implementation.

The first collection profile is exactly TWO independently admitted,
closed, return-only methods in the SAME validated entry document and generated
class. This is a migration slice, not a general Haskell backend. Zero/one
eligible methods keep their existing behavior; more than two keep ordinary
`MultipleEligible`. A valid plan outside this collection profile also keeps
ordinary compilation. Invalid bindings/plans/router ambiguity retain hard
refusal. Never select a subset of an oversized or unsupported eligible set.
No CAF, capture, scheduler, continuation/frame or coupled tail-call admission
is added. A member may use an existing accepted return-only gate, excluding
v1.5 own-info/put-next transport; it must retain terminal RETURN2.

### Collection wire and bindings

A distinct per-document sidecar replaces suffix `.jstg.json` with
`.plans.json` (otherwise appends `.plans.json`). A single-plan and collection
sidecar may never coexist. Confirmed absence preserves ordinary compilation;
a present invalid/symlink/unreadable/over-budget sidecar fails closed.
Read at most 1MiB TOTAL bytes, the existing single-plan decoder byte bound,
before parsing or allocation beyond that bound. Individual plan limits
remain16slots/64physical instructions/16labels; no host cap changes.

The collection is canonical sorted-key JSON with EXACT keys:
`{"method_plan_collection_schema":1,"plans":[PLAN_TEXT,PLAN_TEXT]}`.
Each PLAN_TEXT is a JSON STRING whose decoded strict UTF-8 bytes are an
unchanged individual canonical Plan document, not an embedded object.
This preserves exact member-byte hashing and existing PlanDecode/PlanVerify.
A NEW collection-only lexical canonicality check is also required: the old
PlanDecode accepts whitespace/alternate escapes and stays unchanged. Reject
member leading/trailing/inter-token whitespace, -0/alternate number spelling,
escaped slash/letters and nonminimal control escapes. Use PlanModel encoding:
raw noncontrol Unicode scalars (including non-BMP), raw slash, quote/backslash
and b/f/n/r/t short escapes, other controls lowercase four-hex Unicode escape.
Compare without normalizing accepted bytes; hashing uses the ORIGINAL member. Require exactly two members,
strict UTF-8 without replacement/unpaired surrogates, and existing per-plan
decoding, gate, admission, original-document hash and top-binding presence
checks. The wrapper itself also requires canonical sorted-key encoding.

Both members have the same source/document hashes and method owner. The native
constructor validates canonical b<label>, then SORTS by ascending numeric label
(b2 BEFORE b10), independent of full-ID/record order. Java rejects unordered
WIRE members. Do not sort lexically or guess labels; final recorded targets
determine them. Reversed native input must construct the same ordered pair.
Reject duplicate methods, duplicate four-field Plan worker identities and
any ambiguity introduced by optional ord dropping. The full target-record
schema2 identities/optional parent/ordinal presence, ALL-row ghost/duplicate
coverage and archive/link-map checks remain authoritative and unfiltered.
Each plan binds its own actual recorded worker and method; shared source/doc
hashes alone are not semantic proof.

Embed exact collection bytes at
`META-INF/ghcjvm/method-plan-collection.json` and one canonical receipt wrapper
at `META-INF/ghcjvm/method-plan-collection-receipt.json`:
`{"method_plan_collection_receipt_schema":1,"receipts":[RECEIPT,RECEIPT]}`.
Each RECEIPT is the EXISTING six-key receipt object, in member order; its
plan_sha256 hashes that member's decoded exact Plan UTF-8 bytes, and its
class_sha256 hashes the same final emitted class. No single-plan resource
is emitted for this profile; the assembler preserves only these two
additional exact resource names. Existing single-plan archives stay unchanged.

All members validate before emission. Every Codegen attempt/retry resets
its consumed-member state; BOTH recorded targets must resolve uniquely to
their final entry blocks and replay exactly once in the successful class.
Reject missing/duplicate/mismatched targets, failed member replay, partial
consumption and member/resource collision. Preserve the all-target archive
check before substitution and after recompile. Any post-selection error
fails the whole compilation and preserves atomic publication; never publish
a partial collection or fall back to an ordinary successful JAR.

### Native ownership and implementation boundary

Use a NEW private `native-hs/plan-collection/PlanCollection.hs` for
`PlanPair`, `makePlanPair :: [Plan] -> Either String PlanPair`,
`pairPlans :: PlanPair -> [Plan]`, and
`encodePlanPair :: PlanPair -> Either String String`. Construction verifies
each existing validatePlan and the two-member return-only/profile/hash/worker/
method rules, sorts by numeric method label, and PREFLIGHTS the entire escaped
wrapper STRICT UTF-8 byte count <=1MiB before producing opaque PlanPair.
Use PlanModel/base only, rejecting surrogate Char values and counting actual
UTF-8 bytes, not Haskell String length/per-member sizes. Store the validated
ordered members and canonical wrapper so encoding cannot first discover an
ordinary profile/budget failure after selection. Encoding reuses encodePlan
for individual bytes and renders only wrapper/string escaping; no crypto.

Reuse the existing NativePlanAuto reconciliation once. The additive API is
`decideAutoPairDoc :: ExpectedBindings -> AstDoc -> TargetRecord ->
[(Ident,MethodSpec,LaneVerdict)] -> PairAutoDecision`, with
`PairAutoDecision = ExistingAuto AutoDecision | RecompilePair PlanPair`.
Old decideAuto/decideAutoDoc behavior stays unchanged. Exact-two eligible
plans can form a pair only after full reconciliation; unsupported profile
keeps its original MultipleEligible (all constructor Left outcomes after the
existing complete reconciliation/validation mean outside collection profile;
never branch on diagnostic text). Invalid existing tuples/plans still refuse
BEFORE constructor use. Any unexpected encoding error AFTER RecompilePair is
fatal. There is no second relaxed identity validator. Optional-ord document
projection uniqueness is checked at the selector/Java boundary, not claimed
from [Plan]. Compare BOTH selected exact recorded class-entry keys against
actual archives; do not substitute owner-derived names for those keys. Native SourceToJar
gets an additive caller path; do not change old public entry signatures or
activate it by default before assembled qualification.

The Java collection bridge may call an extracted SAME per-plan validator
from PlanBridge. PlanReplay/individual PlanModel/gates stay unchanged.
The adapter selects/replays checked plans and validates member resolution;
it does not inspect JSTG bodies to choose instructions or slots. General
ordinary program lowering remains Java and is not counted as migrated.

### Runnable evidence and ownership

Use one new original NOINLINE +#/-# two-worker Haskell source, frozen before
its expected tests. Both workers must survive fresh pinned compilation,
be the exact two eligible full IDs in the record and be reached by main;
do not guess names/labels or replace the source with a hand-built document.
Fresh native differential observations include asymmetric inputs, signs and
overflow. Check both exact embedded plans/receipts/emitted methods, original
doc/source bindings, compiler-recorded IO entry and runMainIO reachability.
Run two copied-only standalone JARs, requiring exact raw output/status,
empty runtime stderr and owned-process/extracted-asset cleanup.

Focused controls cover zero/one/two/three eligibility, unsupported member,
full-identity/ordinal collisions, wrong count/order/hash/target, canonical
encoding (member whitespace/alternate slash-letter escapes/non-BMP/surrogates),
b2/b10/reversed-input ordering, escaped aggregate-byte overflow, oversized
input, dual sidecars, malformed UTF-8, retry state and
failure of the second member with no partial publication. Carry unchanged
single-plan/refusal evidence; broader checks run once on the assembled batch.

Retain original native selector/driver authors for corrections. Root only
prepares isolated shared edits; Muse retains live shared integration. A
bounded native writer owns the explicitly loaned selector/check plus NEW
collection module/check, while Root owns Java bridge/Main/Codegen/assembly
and SourceToJar/build wiring serially. Separate original-program acceptance
may proceed after fixture/interface freeze. No recursive agents, new
orchestration, heavy-job overlap, cap increase or push.

### Installed candidate opt-in

The native installed CLI spelling is `--native-plan-pair`, accepted before
or after the source, default FALSE and never passed to GHC. Help describes
this experimental two-method route. Repeating it is idempotent; combining it
with `--prune` refuses clearly before children, since that combined route is
not implemented. Existing no-flag and pruning behavior remain unchanged.

Root owns JarMain's flag/parser/caller tests and the additive SourceToJar
entry `runSourceToJarPairAnnouncedTimed`. It preserves old entry signatures;
its result is `Either JarFailure (JarSuccess, Maybe [AutoApplied])` (IO),
where Nothing is ordinary, a singleton carries unchanged single selection,
and exactly two carries the collection. It uses the existing supervised
staging/validation/assembly/atomic publication path. The acceptance writer
invokes the real installed command with this exact flag, not a forced-worker
test driver. Default activation is a separate change after actual acceptance.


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
