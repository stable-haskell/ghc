<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0029: Amendment to ADR 0026 — scoped saturated tail-call seam

- **Status:** Proposed freeze for Root review; no writer dispatch until frozen.
- **Date:** 2026-10-18
- **Goal:** 0029 (native Haskell backend)
- **Amends:** ADR 0026's case/call refusal only, for exactly the shape below.
- **Does not amend in place:** accepted ADRs 0026–0028, which stay
  byte-unchanged. Existing v1–v1.4 byte/refusal semantics unchanged.

## Frozen scope

One Haskell-owned unary Int# caller application in tail position with a
single saturated tail App, e.g. `use x = divide3 (x +# 2#)` against the
same-doc Java-lowered exact pure `quotInt# x 3#` leaf. This proves caller
application lowering only — not native-to-native calls, not a full backend.

Bounds (all required, all refuse otherwise):

- Same validated raw document and already-decoded Ast; full 7-field target
  identity with optional presence; same record owner, bank label, and class.
- Actual `FUNCTION` closed/reentrant unary `[int] -> [int]`; no captures,
  self/mutual/imported calls, PAPs, or unknown callees.
- Target re-resolved against the FINAL successful Codegen `entryLabel` plus
  `BlockSpec` kind, `formalArity`, `wordArgs = 1`, `refArgs = 0` after any
  retry/renumbering — never the stale target-record label alone.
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

## Concrete contract delta (proposal, reviewable — not frozen)

New gate `native-plan-v1.5` (`Plan.GATE_V15` alongside `GATE_V14` in
`PlanBridge`); same plan schema, profile, and existing top keys.

Two dedicated wire ops (never generic `getfield`/`putfield`):

- `get_own_info` with exactly one operand object `target`:
  `{identity: <full 7-field identity with optional presence>, method:
  {owner, name}, class_entry}`.
- `put_next` with `{op only}` and no operands.

Haskell surface (in `PlanModel`, following `OI2L` style):

- `OGetOwnInfo TargetBinding` / `OPutNext` with `encodeOp`,
  `decodeOpBody`, and `fpOpName` entries for `"get_own_info"` /
  `"put_next"`; the `get_own_info` decoder parses the `target` object
  exactly, key for key.
- `data TargetBinding = TargetBinding { tbIdent :: Ident, tbMethod ::
  MethodSpec, tbClassEntry :: String }` where `tbIdent` is the full
  7-field identity including optional parent and ordinal presence.
- `lookupTargetBinding :: Ident -> MethodSpec -> [(Ident, String)] ->
  Either String TargetBinding` resolving by exact full-identity match
  (name, namespace, unit, module, parent presence and value, ordinal
  presence and value); the class list is `targetClasses` of the same
  verified record. Anything less than exact match refuses.

Java surface (in `PlanReplay`, legacy `replay` preserved):

- `replayResolved(CodeBuilder cb, Plan.PlanData plan, String infoOwner,
  String entryLabel)` carrying the Codegen-resolved target context:
  `infoOwner` is the actual owner binary name, `entryLabel` the
  recorded and final-checked entry label.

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

- Caller not unary `[int] -> [int]` closed/reentrant `FUNCTION`.
- Caller arithmetic not exactly `formal +# 2#` (canonical literal two).
- Callee outside the whitelist `["quotInt#"]`, or not applied to exactly
  (caller-sum, canonical literal `3#`).
- Target not re-resolved against the FINAL successful Codegen
  `entryLabel` + `BlockSpec` (`formalArity`, `wordArgs = 1`,
  `refArgs = 0`); stale record label alone never suffices.
- `CONTINUE /= 0`; operand stack nonempty at the terminal template.
- Captures, self/mutual/imported calls, PAPs, unknown callees.

Frozen budget: budgets count expanded emitted instructions, which must
remain `<= 64`. Macro work is never hidden inside an op.
