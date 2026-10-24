# ADR 0030: Finished-module request v1 (Haskell-owned whole-module emission)

Status: PROPOSED (consequential seam; Root review required before
dependent parallel writers build on it).

## Context

`SourceToJar.autoAfterDocs` first invokes Java
`ghcjvm.compiler.Main --require-entry --record-targets` on all boot and
fresh JSTG documents. Java reads and admits JSTG, lowers closure bodies
through `Codegen.expr`, and `KeepOrdinary` publishes that result.
Selected Haskell worker/pair/frame sidecars (`Plan`, `PlanPair`,
frame sidecars via `encodePlan`/`encodePlanPair`) replace only their
selected bindings; every other binding still uses Java lowering. Native
entry/orchestration and Python absence are therefore not a whole
Haskell backend (Goal 0029 step-5 gap note, adopted `fc84a4947`).

The existing whole-method plan (ADR 0026, amendments 0027-0029) is a
per-binding contract: one worker, one method, slots, closed physical
`Op`s, admission gate. Java already replays it mechanically. What is
missing is the module envelope: which bindings form one finished
module, their identities/tables, imports, statics, CAFs, constructors,
literals, the exact entry, and a fail-closed rule for anything not
covered.

## Decision

Adopt a versioned finished-module request, `ModuleRequest` v1
(`native-hs/plan-model/ModuleRequest.hs`):

- One request covers exactly ONE module, completely (`coverage` is
  always the literal `"full"`; anything else refuses at decode).
- Every supported binding ships as a complete `Plan` in the exact ADR
  0026 wire shape, embedded as a nested object (new additive
  `PlanModel` exports: `PJson`, `renderJson`, `encodePlanValue`,
  strict-decode kit, worker codec; `encodePlan` is byte-identical).
- Closed tables: `statics`/`cafs` (worker + body plan, worker must
  equal the body plan's worker), `constructors` (unit/module/name/
  non-negative tag/arity, fields-reps or unboxed-spelling layout),
  `literals` (closed kinds string/number/char/addr/float-bits/
  double-bits/label, non-empty values), `imports`/`link_refs`
  (non-empty strings).
- `entry` must resolve to a binding or CAF worker; worker identities
  are unique across bindings, statics and CAFs; every embedded plan
  must `validatePlan`.
- Canonical JSON with sorted keys at every level; the decoder refuses
  any extra, missing or duplicated key, mirroring the plan contract.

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
- `ModuleRequestCheck` pins canonical bytes, round-trips, validation
  and every refusal shape; independent oracles stay read-only.
