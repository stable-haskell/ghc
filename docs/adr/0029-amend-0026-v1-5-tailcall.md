<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0029: Amendment to ADR 0026 — scoped saturated tail-call seam

- **Status:** Adopted SOURCE contract; Goal 0029 stage active. No goal
  completion and no runtime/qualification claims.
- **Date:** 2026-10-18
- **Goal:** 0029 (native Haskell backend)
- **Amends:** ADR 0026's case/call refusal only, for exactly the shape below.
- **Does not amend in place:** accepted ADRs 0026–0028, which stay
  byte-unchanged. Existing v1–v1.4 byte/refusal semantics unchanged.

## Frozen scope

One Haskell-owned unary Int# caller application in tail position with a
single saturated tail App, e.g. caller `use x = divide3 (x +# 2#)`
against the same-doc entries for Haskell-owned callee `divide3` whose
body is exactly `quotInt# <its own formal> <canonical 3#>`. This proves
caller application lowering only — not native-to-native calls, not a
full backend. The callee is applied to the caller sum only; applying
`quotInt#` directly to `(caller-sum, 3#)` at the caller would erase the
callee transfer and is outside this profile (`quotInt#` is itself
binary). The callee bytecode remains Java-lowered; only the caller
lowering is Haskell-owned.

Bounds (all required, all refuse otherwise):

- Same validated raw document and already-decoded Ast; full target
  identity with required parent absence (`ns=v`) and optional `ord`
  presence; same record owner, bank label, and class.
- Actual `FUNCTION` closed/reentrant unary `[int] -> [int]`; no captures,
  self/mutual/imported calls, PAPs, or unknown callees.
- Target re-resolved against the FINAL successful Codegen `BlockSpec`
  entry map (after any retry/renumbering), yielding the `int infoLabel`,
  plus `BlockSpec` kind, `formalArity`, `wordArgs = 1`, `refArgs = 0` —
  never the stale target-record label alone.
- `CONTINUE = 0`; `RETURN2` unchanged.

## Frozen template (new separately versioned gate only)

`w0` write, fixed own-Info reference from the exact resolved target, fixed
`Fiber.next` store, empty operand stack, `ldc0`/`ireturn`. No generic
invoke, no Info fabrication, no frame/push/pop, no new reference state.

## Frozen interfaces

- Plan-hashed target tuple plus the existing emitted-class receipt suffices;
  the receipt schema is unchanged.
- Additive classifier accepting an opaque exact-ID `TargetBinding` lookup;
  the legacy classifier API is preserved.
- Additive replay entry carrying the Codegen-resolved target context; the
  legacy replay entry is preserved.

## Frozen budget

No new budget class and no new allocation: the single saturated tail App
lowers inside the existing per-method code and resource caps, whose exact
numbers are unchanged by this amendment.

## Evidence gate (open, owed before qualification)

Fresh JSTG must prove an actual arithmetic `DEFAULT` to single saturated
tail App; the source shape above is currently a bet, not evidence. Link
references keep the callee and dispatcher live extents and the
async/explicit-stack path intact.

## Concrete contract delta (adopted SOURCE contract)

New gate `native-plan-v1.5` (`Plan.GATE_V15` alongside `GATE_V14` in
`PlanBridge`); same plan schema, profile, and existing top keys.

Two dedicated wire ops (never generic `getfield`/`putfield`):

- `get_own_info` with exactly one operand object `target`:
  `{identity: <5 required keys, parent required-absent for ns=v,
  optional ord>, method: {owner, name}, class_entry}`.
- `put_next` with `{op only}` and no operands.

Haskell surface (in `PlanModel`, following `OI2L` style; no module cycle
— `PlanAdmission` already imports `PlanModel`, so the binding uses
`PlanModel`'s existing `MethodRef`, never `MethodSpec`):

- `OGetOwnInfo TargetBinding` / `OPutNext` with `encodeOp`,
  `decodeOpBody`, and `fpOpName` entries for `"get_own_info"` /
  `"put_next"`; the `get_own_info` decoder parses the `target` object
  exactly, key for key.
- `data TargetBinding = TargetBinding { tbEntity :: String, tbUnit ::
  String, tbModule :: String, tbName :: String, tbNs :: String,
  tbParent :: Maybe String, tbOrd :: Maybe Integer, tbMethod ::
  MethodRef, tbClassEntry :: String }`.
- Opaque resolved lookup adapter in `NativePlanAuto` (already importing
  `PlanModel` acyclically, never the reverse):
  `lookupTargetBinding :: TargetRecord -> AstIdent -> Either RecordError
  TargetBinding` consuming the full validated value ID and converting to
  the existing six-field `Ident` projection only after proving `ns=v`
  and `parent` is `Nothing` (the `Ident` API already rejects parent on
  `v`); returns the existing `RecordError`, never an undefined
  `Refusal`. Binds BOTH the method row (converted to `MethodRef`) and
  the class row (`targetClasses`) by exact full identity from the SAME
  verified record. Anything less than exact match refuses.
- The SourceToJar/Route callback is `AstIdent -> Either String
  TargetBinding` — the SAME `AstIdent` type the lookup takes, so no
  conversion or reconstruction is needed — keeping the
  Auto→Route→projector→Auto edge acyclic.
- Family projector API:
  `projectIntTailCallPlan :: WantedWorker -> MethodSpec -> String ->
  String -> (AstIdent -> Either String TargetBinding) -> AstDoc ->
  Either String Plan`.
- Additive `classifyWorkerDocWithTargets` threads this callback plus the
  SAME admitted Ast and raw document; legacy `classifyWorkerDoc` is
  preserved unchanged.

Wire `target.identity` key rules (enforced at decode, no generic
receiver/field/index strings taken from the plan):

- Required keys exactly `entity`, `unit`, `module`, `name`, `ns`;
  `entity` is `"binding"`, `ns` is `"v"`, all strings nonempty.
- Schema (`readIdent`) admits `parent` if and only if `ns=f`; this seam
  requires `ns=v`, so `parent` MUST be absent and any present `parent`
  refuses. `tbParent` exists only to represent and refuse malformed
  input — a `Just` parent is never admitted for `v`.
- `ord` is OPTIONAL with presence preserved (absent vs `0` distinct);
  when present, a bounded canonical `int` (`0`–`2147483647`, no leading
  zeros).
- The full seven-field provenance comparison includes required parent
  absence as a checked condition; it never erases it.
- Extra, missing, null, or duplicated keys refuse.

Java surface (in `PlanReplay`, legacy `replay` preserved and refusing
v1.5 plans without context):

- `replayResolved(CodeBuilder cb, Plan.PlanData plan, ResolvedTarget
  target)` where `ResolvedTarget` carries the concrete resolved-target
  context: full identity fields, `MethodRef` `{owner, name}`,
  `classEntry`, actual owner binary name, and `int infoLabel`
  constructed only after the final Codegen `BlockSpec`/entry-map
  checks. Replay verifies the context matches the plan-hashed target
  exactly.

Exact terminal adjacency (only template admitted):

- Existing `lastore` to `w[0]` from the initialized LONG; `aload1`;
  `aload0`; `get_own_info`; `put_next`; `ldc_int 0`; `ireturn`.
- `get_own_info` consumes THIS `Code` and produces `Info`, emitted as
  exactly three physical instructions: `actualOwner.infos :
  [Lghcjvm/rts/Info;`, `ldc <entry label>`, `aaload`.
- `put_next` consumes `Fiber` + `Info` and emits the fixed store
  `Fiber.next : Lghcjvm/rts/Info;`.
- No `Info` locals, stores, or escape outside this terminal template.

Frozen refusal rules (each refuses loudly, none falls through):

- Caller not unary `[int] -> [int]` closed/reentrant `FUNCTION` whose
  body is exactly a saturated unary App `callee (formal +# 2#)` with
  canonical literal two.
- Callee ID not resolved from the actual `AstApp` callee position to an
  exact full identity; no generated-name guessing (`divide3` is an
  illustrative source name only).
- Callee not Haskell-owned unary closed/reentrant, or its body not
  exactly the bounded `quotInt# <its own formal> <canonical 3#>`.
- `target.method` without exact keys `owner`/`name`; `owner` not equal
  to the caller's emitted owner; `name` not the canonical bank label
  (bounded int, final-checked).
- `target.class_entry` not exactly `owner ++ ".class"`, or not the
  recorded caller class.
- Target not re-resolved against the FINAL successful Codegen
  `BlockSpec` entry map yielding the `int infoLabel` (`formalArity`,
  `wordArgs = 1`, `refArgs = 0`); stale record label alone never
  suffices.
- `CONTINUE /= 0`; operand stack nonempty at the terminal template.
- Captures, self/mutual/imported calls, PAPs, unknown callees.

Frozen budget: budgets count expanded emitted instructions, which must
remain `<= 64`. Macro work is never hidden inside an op.
