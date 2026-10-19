# v1.11 non-tail production interface (frozen, source-only)

Scope: single-word non-tail seam at gate `native-plan-v1.11`, kind
`non-tail-call-frame-v1`. Haskell owns both bodies, capture layout,
physical locals, branch init, descriptor metadata. Java mechanically
binds the fresh resume label, builds supplied descriptors, replays
checked ops. No `Codegen.returnBlock` for resume, no binder/method
guessing, no JSTG interpretation on the Java side.

## Haskell worker payload (child1, NEW disjoint paths only)

New files ONLY under `native-hs/plan-int-nontail-frame/`:

- `IntNonTailCallFrameFamily.hs` (new module `IntNonTailCallFrameFamily`)
- `IntNonTailCallFrameFamilyCheck.hs` (new `Main`, focused check only)

Frozen imports only: `IntNonTailCallFrame`, `IntNonTailCallShape`,
`Jstg.Ast`, `PlanAdmission`, `PlanModel`. No new IR, no route wiring,
no `classifyWorkerDoc` entry, no edits to shared files.

Public function (exact):

```haskell
projectIntNonTailCallFrameSidecar
  :: WantedWorker -> MethodSpec -> String -> String
  -> (AstIdent -> Either String TargetBinding)
  -> AstDoc -> Either String String
```

Semantics: run `projectIntNonTailCallFrame` with the same arguments,
then return `encodeNonTailCallPlan` of the resulting `NonTailCallPlan`.
The returned text is the canonical sidecar wrapper with exact sorted
keys `entry, entry_info, kind, resume, resume_info`; both halves are
canonical `encodePlan` outputs; both descriptors are canonical
`encodeInfoDescriptor` outputs. Entry descriptor is frozen
`FUNCTION arity2/W2/R0/savedW0/savedR0`; resume descriptor is frozen
`RETURN_POINT arity1(incomingW1/R0)/savedW1/savedR0`. Any refusal from
the projector propagates unchanged; the helper adds no fallback and no
name guessing.

Focused check (exact): `IntNonTailCallFrameFamilyCheck` binds the
retained capture (`Main.hs` SHA256
`c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed`,
JSTG SHA256
`05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea`)
with the check-scoped callee stub
(`hs/main/Main` / `b0` / `hs/main/Main.class`, unary FUNCTION W1/R0),
asserts the sidecar text decodes via `decodeNonTailCallPlan`, asserts
both descriptors equal the frozen values, asserts the wrapper kind and
5-key shape, and asserts at least one negative (foreign identity
refuses). Bounded pure check only.

## Java Codegen consumer (parent-owned, concurrent)

Parent-owned files: `Codegen.java` (consumer + receipt wiring) and
`jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java` (additive
half-replay split only: `entryTarget`, `replayEntry`, `replayResume`,
plus a behavior-preserving `checkContext` refactor of `replay`; no
vocabulary, gate, template, or tally change). New Codegen method
(exact shape):

```java
void entryFrame(Ident fn, Closure cl, String sidecarJson) throws Failure
```

Semantics (all must hold, else `Failure`, never fallback):

1. `PlanFrame111.decode(sidecarJson)` + `verify(pair)` pass.
2. Caller closure carries exactly two formals (the frozen arity);
   entry method owner equals the emitted `className`; entry method
   name equals `b<callerLabel>` from the final entry map (same
   order-independence as v1.5).
3. Callee resolved against the FINAL entry map after renumbering via
   `PlanFrame111.entryTarget(pair)`: exactly-one `get_callee_info`
   hashed target, non-self method and worker, `owner.class` entry,
   canonical `bN` equals `b<infoLabel>`, target block exists with kind
   FUNCTION, formalArity 1, wordArgs 1, refArgs 0 (final exact callee
   FUNCTION arity1/W1/R0/identity); caller and callee both refuse when
   recursive-top.
4. Entry block lanes set from the supplied entry descriptor
   (`FUNCTION arity2/W2/R0/savedW0/R0`); a fresh resume `BlockSpec`
   allocated via `newBlock(Abi.RETURN_POINT, ...)` with incoming W1/R0
   and saved W1/R0 from the supplied resume descriptor; the resume
   infos-table index (`resumeSpec.label`) is allocated BEFORE dependent
   replay and passed as `resumeInfoLabel`.
5. Entry body replays via `PlanFrame111.replayEntry` into the caller
   entry block; resume body replays via `PlanFrame111.replayResume`
   into the fresh RETURN_POINT block; each half re-runs whole-pair
   verification (reserve operands once, hard-64 expanded limits,
   explicit Haskell stack/capture). Never `returnBlock` for resume,
   never guess `bN`.
6. `Codegen.frameReceipt(cls)` (exact shape `byte[] frameReceipt(byte[]
   cls)`, same visibility as `planReceipt`) specified under
   "Native ownership/replay receipt" below.

## Native ownership/replay receipt (both bodies, compile route)

Existing `PlanFrame111.receipt(pair)` alone is NOT compile-route
evidence. The compile route records a NEW receipt only after a real
replay through `replayNonTailFrame`:

- Top-level object (keys sorted, bare integers, no extra keys):
  `class_sha256`, `emitted_class`, `entry_info`,
  `non-tail-call-replay-receipt-v1` (nested exact `PlanFrame111.receipt`
  text covering BOTH Haskell-owned bodies: `callee{classEntry,method,
  owner}`, `docHash`, `gate` = `native-plan-v1.11`, `kind` =
  `non-tail-call-ownership-v1`, `method{name,owner}`, `reserve{refs:1,
  words:1}`, `resume{label:return_point,result:2}`, `srcHash`,
  `worker{module,name,ns,unit}`), `plan_sha256` (exact sidecar bytes
  the assembler embeds, same binding rule as `planReceipt`),
  `replay{entry_block,resume_block}` (both integers), `resume_info`.
  `entry_info`/`resume_info` are the exact supplied Haskell-owned
  descriptors the consumer built the block metadata from (frozen
  `Codegen.frameReceipt` 7-key schema, owned by the Goal29 E2E author
  from here on).
- `Codegen.frameReceipt(cls)` returns non-null only after BOTH halves
  replayed through `Codegen.entryFrame` (entry into the caller entry
  block, resume into the fresh RETURN_POINT block); single-body or
  helper-only receipts yield null, never a receipt.

## Ownership / non-goals

- Child1 writes ONLY the two new files above in its isolated worktree
  `agent/muse/0029-v111-framefamily-20261020`; no shared files, no
  whole-CLI/GHC/frontend/native-oracle/JAR, no recursive writers.
- Parent owns `Codegen.java`, all shared plan/route/encoder/SourceToJar/
  Main/Spec/Make/goals/manifests, and the helper import coordination.
- Luna's existing E2E file is NOT duplicated; Root may use this
  interface to release the original Luna E2E author later.
- `runMainIO`, CAF/static init, Loader/Linker/refusals/shutdown, older
  gates, full library export preserved. Goals 29/30 native-Haskell
  direction unchanged; Java adapter intermediate.
