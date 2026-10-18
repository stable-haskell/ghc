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
