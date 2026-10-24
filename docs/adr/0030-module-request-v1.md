# ADR 0030: Finished-module request v2 (Haskell-owned whole-module emission)

Status: PROPOSED as v2, superseding the v1 draft (consequential seam;
Root review required before dependent parallel writers build on it).
v1 gaps (reviewed 2026-10-24): scalar-Plan-per-binding cannot carry
ordinary multi-block bodies; string imports/link_refs lack per-binding
dependencies; WorkerIdent omits ord/parent; program entry conflated
with module entries; coverage string alone cannot detect omission;
constructors/literals lack typed meanings.

## Context

`SourceToJar.autoAfterDocs` first invokes Java
`ghcjvm.compiler.Main --require-entry --record-targets` on all bound
boot and fresh JSTG documents. Java reads and admits JSTG, lowers
closure bodies through `Codegen.expr`, and `KeepOrdinary` publishes
that result. Selected Haskell worker/pair/frame sidecars (`Plan`,
`PlanPair`, frame sidecars via `encodePlan`/`encodePlanPair`) replace
only their selected bindings; every other binding still uses Java
lowering. Native entry/orchestration and Python absence are therefore
not a whole Haskell backend (Goal 0029 step-5 gap note, adopted
`fc84a4947`).

The existing whole-method plan (ADR 0026, amendments 0027-0029) is a
per-binding contract: one worker, one method, slots, closed physical
`Op`s, admission gate. Java already replays it mechanically. What was
missing is the module envelope: which bindings form one finished
module, their identities/tables, imports, statics, CAFs, constructors,
literals, the exact entry, and a fail-closed rule for anything not
covered.

## Decision

Adopt a versioned finished-module request, `ModuleRequest` v2
(`native-hs/plan-model/ModuleRequest.hs`):

- One request covers exactly ONE module, completely (`coverage` is
  always the literal `"full"`; anything else refuses at decode, and
  the refusal lists must be empty under it).
- Every supported binding ships as a complete `Plan` in the exact ADR
  0026 wire shape, embedded as a nested object (additive `PlanModel`
  staging exports: `PJson`, `renderJson`, plan-object encoding; plus a
  `PBool` renderer case for the manifest's `null_addr` shape, which the
  plan wire never previously needed; `encodePlan` output is
  byte-identical).
- Full identities everywhere: `LinkMetadata.Identity` with `ord` and
  `parent`, never the four-field worker. The wire mirrors the manifest
  key shapes (`entity/module/name/ns/[ord]/[parent]/unit`,
  `import{id,arity,arg_reps,[result_reps]}`, `static{id,kind}`,
  `staticDef{id,con,args}` with `word|null_addr|label|kind+static`
  arguments, `constructor{id,tag,field_reps}`). Static references
  resolve against kind-matching pools, labels against the interned
  literal table, constructor uses against declared constructors.
- Per-binding keys mirror the manifest `bindingKeys` discipline plus
  the owned additions: planned kinds (function, caf, static) carry the
  body plan and a `BodyInfo` header (descriptor, formal reps, saved
  captures, optional resume owner); addresses carry even-hex bytes;
  refused bindings carry only the reason. Kind and field presence
  agree, or the request refuses.
- Module identity and document/source hashes bind every embedded plan
  (a plan whose worker or hashes disagree refuses); method names are
  unique across the module; label values unique when present.
- Module block entries resolve to bindings; the optional program
  entry is the exact compiler-recorded worker plus its declaring
  module (ordinarily `:Main.main`), never a guessed entry; libraries
  omit it.
- `inventory` is the validated JSTG binding inventory and must be
  covered by bindings, statics and constructors; binding references
  resolve to provided bindings, statics, constructors or imports.
  Explicit refusal rows exist on the wire but must be empty while
  coverage is `"full"`, so omission is always detectable.
- Literals use closed kinds with label identity refs; the value may be
  empty (an empty string literal is valid).
- Canonical JSON with sorted keys at every level; the decoder refuses
  any extra, missing or duplicated key, mirroring the manifest codec
  (no nulls on the wire; absent optionals are omitted).
- `validateModuleRequest` checks every cross-record agreement above;
  `ModuleRequestCheck` pins canonical bytes, round-trips, the positive
  path and every refusal shape.

The Java side replays each binding with the EXISTING single-plan
consumer and emits only fixed CodeABI constructor/run/info boilerplate
plus the tables. It must never infer STG semantics, call the reader/
admission/codegen, or use opaque callbacks to fill gaps. A covered-set
gate is required: when a module is claimed fully covered, any STG
lowering request for a covered worker refuses loudly.

## Consequences

- Producer work (Haskell JSTG lowering to `ModuleRequest`) and Java
  writer work (mechanical replay + covered-set gate) proceed on this
  frozen seam; the wire shape needs Root review before changing.
- First acceptance: one ordinary module (Hello + changed greeting)
  compiled via Haskell lowering + mechanical writer with no initial
  Java STG lowering for that module, preserved entry/runMainIO, copied
  JAR checks. Reference-generated boot objects stay PARTIAL-only.
- No new runtime ABI for plans, no second pipeline, no Goal 0030
  activation, no compatibility claim beyond the qualified module.
- Independent oracles stay read-only.
