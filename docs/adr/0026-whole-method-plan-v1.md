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
