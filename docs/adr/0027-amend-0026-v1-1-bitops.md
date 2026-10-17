<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0027: Amend ADR 0026 — additive `native-plan-v1.1` gate for `land`/`lor`/`lxor`

- **Status:** Accepted (2026-10-17, standing Goal-0029 GO; fresh
  read-only adversarial review completed, no findings against this
  contract)
- **Date:** 2026-10-17
- **Goal:** Goal 0029 (native Haskell backend coverage: Word bitwise ops)
- **Amends:** ADR 0026 only — §94 (the admission `gate` literal) and
  the §§114-120 opcode table (`ladd`/`lsub`/`lmul`/`lcmp` rows)
- **Does not amend in place:** the accepted ADR 0026 body
  (`docs/adr/0026-whole-method-plan-v1.md`, frozen); this document is
  the sole normative admission of the v1.1 dialect
- **Implements:** standing operator GO on the concrete gate-versioned
  extension with the required per-gate correction (membership-only
  gate checks plus a global `KNOWN_OPS` would silently admit the new
  ops under the old gate)

## Decision

One additive wire dialect, `native-plan-v1.1`: exactly the v1 grammar
plus three operand-free ops, `land`/`lor`/`lxor` (two's-complement
64-bit bitwise AND/OR/XOR, `LONG,LONG→LONG`, the existing JVM `long`
physical ops — no new RTS carrier, no new RTS registration; the
three wire opcodes themselves are the additive IR delta).

- v1 admits exactly the frozen v1 opcodes; v1 carrying
  `land`/`lor`/`lxor` is a hard refusal at every validated-use path.
- v1.1 admits the v1 opcodes plus the three bitwise ops.
- Unknown/future gates admit nothing and refuse with any code.
- A v1.1 old-ops-only plan round-trips with its gate RETAINED, never
  inferred from opcodes.
- Receipt stays 6 keys (the plan digest binds the version); caps,
  typed flow, cat2 slot model, initialization, forward control, and
  exact-keys discipline are unchanged. Old v1 emitters, goldens, and
  protected refusals are byte-unchanged.

## Back-compat statement (corrected)

Raw decode on both sides is STRUCTURAL: historical `decodePlan` /
`PlanDecode.decode` retain an arbitrary `admission.gate` and refuse
only unknown opcodes. Refusal of v1.1 lives in VALIDATED consumption:
`validatePlan`, `PlanVerify.verify`, and `PlanBridge.select` refuse
`gate != native-plan-v1` — including v1.1 old-ops-only plans. Net
effect: no historical validated path accepts or executes a v1.1 plan
(v1.1 old-ops-only decodes structurally on old readers but is refused
at every validated use; v1.1 with new ops is refused at old decode).
Decode order is unchanged (code parses before admission on both
sides: Hs `decodePlan`, Java `PlanDecode`); enforcement is therefore
per-gate validation, not decode reordering, and old v1 acceptance is
not widened.

## Enforcement points (all in this amendment's commit)

- Haskell: `PlanModel.planGateV11`, constructors `OLAnd`/`OLOr`/`OLXor`
  with `encodeOp`/`decodeOpBody` rows and `checkFlow` shape equations
  (same `arithOp` class as `ladd`); `checkTop` gate membership plus
  `gateVocabulary` (v1 refuses bitwise ops, unknown gates refuse all
  code); `PlanLower.emitAdmissionV11` (same 4 keys/bindings, v1.1 gate;
  the v1 emitter is unchanged).
- Java: `Plan.GATE_V11`; `PlanDecode` `KNOWN_OPS` plus structural arms
  (still unchecked-against-contract by documented contract);
  `PlanVerify` gate membership plus a `land`/`lor`/`lxor` arm that
  refuses under any other gate; `PlanReplay` `cb.land()`/`lor()`/`lxor()`
  arms (`replay` re-verifies first, so no separate replay gate);
  `PlanBridge.select` gate membership (without this, v1.1 remains
  unusable: decode and verify pass, then the bridge refuses).

## Required test matrix (both sides)

Decode plus typed validate/verify legs, including MANUALLY-BUILT typed
plans (not only golden-file decode): v1+bitwise refuses;
v1.1+bitwise accepts; unknown-future-gate+old-ops refuses; v1.1
old-ops-only round-trips with its gate retained; exact bare keys;
`LONG` underflow; wrong `INT` operand; caps preserved; live replay
executes `21&13=5`, `21|13=29`, `21^13=24`. Haskell legs live in
`PlanModelCheck.checkGateV11`; Java legs in `plan/PlanCheck` (new
`runWorkerDoc` admission-aware replay path; existing `runWorker`
delegates unchanged).

## Consumer-2 note (helper, frozen)

`native-hs/plan-model/PlanTargetAcceptCheck.hs:833` asserts
`gate=protected.PLAN_GATE` (v1) for existing families — FROZEN, with
the old oracle, old families, and 6 receipt keys. New Word-bit family
receipt expectations assert explicit v1.1 through a VERSIONED test
extension with strict per-family expectations (separate helper loan at
dispatch). No monkeypatching the global protected gate, no broadening
the old oracle to suit.

## Family dispatch surface (frozen for refill)

Op constructors `OLAnd`/`OLOr`/`OLXor`, emitter `emitAdmissionV11`,
physical ops `land`/`lor`/`lxor`, shape class binary-`LONG` workers
(same lane class as `ladd`/`lsub`/`lmul`); NEW family module paths
only; shared Route/Make stays integrator-owned; fresh direct-envelope
capture plus per-op planned-JAR actuals required before any claim.
Shifts are OUT (amount-semantics proof owed separately). No v1
widening and no Goal-29-completion claim follow from this amendment.
