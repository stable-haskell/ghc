<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0017: Carry the result type constructor at enumeration primop sites

- **Status:** Accepted (2026-09-29, verdict `TAGTOENUM-ADR-b1915efe`
  over the adversarial delta review `TAGTOENUM-ADR-b1915efe-REVIEW`;
  F1..F6 revisions applied)
- **Date:** 2026-09-29
- **Goal:** Hello `tagToEnum#` conformance slice (unblocks HELLO-TAGTOENUM)
- **Refines:** ADR 0010 (JSTG v2 contract), INV-COMP-001/002 (stable versioned handoff)
- **Implements operator decision:** items 1–2 in
  `coord/verdicts/OPERATOR-DECISION-TAGTOENUM-2026-09-29.md`,
  plus OD-1 (catchable `ErrorCall`) and OD-2 (`jstg_abi` bump)

## Context

Facts at `6e9f33db`:

- `StgOpApp` carries the operation, its arguments, and its result type.
  The frontend exports the first two plus `result_reps` and drops the
  result type (`docs/spec/JSTG-V2.md` §10: `StgOpApp` operation,
  arguments, result type → `op`, `args`, `result_reps`).
- `tagToEnum# n :: Bool` and `tagToEnum# n :: Ordering` therefore export
  byte-identical JSTG: same `primop` name, same argument, same
  `result_reps` (`["lifted"]`). No backend-only work package can map the
  tag to the right constructor, so HELLO-TAGTOENUM is blocked.
- Fact: GHC's own code generator reads the result type at these sites
  (pinned `ghc-src`, `GHC/StgToCmm/Prim.hs`: `tyConAppTyCon_maybe
  res_ty`, asserted `isEnumerationTyCon`). Carrying the head type
  constructor mirrors that read through the stable §3 identity, not a
  GHC-datatype dump.
- JSTG v2 is a draft (`2.0-draft`); its `## Revisions` section is the
  versioned extension mechanism. Revision 1 (2026-09-27) relaxed a rule
  and kept the version string. Revision 2 narrows a rule, so per OD-2 it
  bumps the version to `2.1-draft` (`jstg-2.1-draft`).

## Decision

1. **New key on a closed primop list.** An `op` expression carries
   `result_tycon`, a `TYCON` identity (§3), exactly when its `op` is
   `{"k": "primop", "name": "tagToEnum#"}` — the closed list, today one
   name. It MUST be absent on every other `op`: `primcall`, `foreign`,
   and every other `primop`, even one whose instantiated result type is
   an enumeration. Fact: `raise# e :: Bool` has an enumeration result
   type, so keying on the type would force a field no consumer reads and
   no validator could check in both directions. Naming another primop
   here requires a numbered Revision.
2. **Enumeration means GHC's `isEnumerationTyCon`.** The named type
   constructor MUST satisfy GHC's `isEnumerationTyCon`, observed through
   the tables without GHC datatypes: its `tycons` entry lists n ≥ 1
   constructors, and every listed constructor has a `constructors` entry
   with `"rep_arity": 0` and `"field_reps": []`. Fact: GHC excludes the
   empty type, `(# #)`, newtypes, GADTs and existentials. The table rule
   approximates that boundary (`Void`-like empty lists fail n ≥ 1;
   unboxed entries carry `unboxed` instead of `field_reps`); the
   remaining cases (field-less existential or GADT (equality-spec) constructors) are refused by
   the typechecker (`tcTagToEnum`) and by the R9 frontend `failWith`.
3. **Completeness.** Every constructor of a type constructor named by
   `result_tycon` MUST have a `constructors` entry (V9.1 "used"
   extended; the frontend emits `conRef` for each), so the validator's
   nullary check and the reader's tag resolution always have entries to
   read. For a data family instance `result_tycon` names the
   representation tycon, whose identity is whatever the existing
   `tycons` identity rule gives.
4. **Tag map.** `tagToEnum#` tags count from 0 (GHC `dataConTagZ`) while
   JSTG `tag` is GHC's one-based `dataConTag`. Tag *t* denotes the
   constructor with `"tag": t+1`. The range is 0 ≤ *t* < *n*, where *t*
   is the signed 64-bit `Int#` value; negative values are out of range.
5. **Fail closed on old documents.** A document whose `tagToEnum#` `op`
   site lacks `result_tycon` is refused by the validator and the reader,
   including every pre-Revision 2 document with such a site. It is never
   repaired by defaulting (in particular, never by assuming `Bool`).
   Documents without `tagToEnum#` sites are unaffected, at either
   accepted version.
6. **Out-of-range tags [Target-defined].** A `tagToEnum#` application
   whose tag argument is outside 0 ≤ *t* < *n* MUST throw the catchable
   Haskell exception `ErrorCall "tagToEnum: Argument out of range"`.
   Fact: native GHC leaves this undefined — at `-O` a literal
   out-of-range tag folds to an `impossibleError` carrying this message
   (pinned `ghc-src`, `GHC/Core/Opt/ConstantFold.hs`, `tagToEnumRule`),
   while `-O0` codegen indexes the closure table unchecked. Decision
   OD-1: catchable, not fatal, knowing native has no such behavior; the
   message matches the `-O` literal path so differential runs agree
   there. The compatibility profile records the class and message under
   `target_defined.tagtoenum_out_of_range`, so differential runs match on
   the profile rather than on native GHC. A literal out-of-range tag is
   NOT a validator refusal: valid `-O0` STG can hold one in dead code;
   the failure happens only at runtime.
7. **Version.** Revision 2 bumps the document version to `2.1-draft` and
   `jstg_abi` to `jstg-2.1-draft` (OD-2; the pending XU-D6 bump has not
   landed, so this is a Revision-2-only bump). Readers accept
   `2.1-draft` and pre-Revision-2 `2.0-draft`; V6.6 is enforced on both,
   so old documents with `tagToEnum#` sites are refused for the missing
   field, not for the version. Producers write `2.1-draft`.
8. **Normative text.** The exact conformance rules are JSTG-V2 Revision 2
   (`docs/spec/JSTG-V2.md`, `## Revisions`), which amends V1.2, the §6
   `op` key row, adds rule V6.6, extends V9.1's definition of "used",
   and amends the §10 `StgOpApp` row. This ADR records the rationale;
   the spec revision is the contract a code work package implements from.

## Consequences

- The four conformance sites implement Revision 2 without re-deciding:
  frontend export emits the field from the `StgOpApp` operation and
  result type (plus `conRef` for each constructor of the named tycon);
  the spec states it; the jstg2 validator refuses violations; the reader
  and validator resolve tags through the named type constructor, and the
  reader throws `ErrorCall` on out-of-range tags.
- Old documents (pre-Revision 2) with `tagToEnum#` sites become invalid
  and are refused; producers must re-export. Documents without
  `tagToEnum#` sites are unaffected.
- Out-of-range `tagToEnum#` is specified target-defined behavior (a
  catchable `ErrorCall`), recorded in the profile's `target_defined`
  register — a deliberate divergence risk from native GHC (undefined
  there), not a compatibility claim.
- This batch lands the ADR, the spec revision, the schema `opExpr`
  shape, the jstg2 validator rule, the fixtures, and both freeze pins.
  The follow-on code work package brings frontend emission, reader
  resolution (including the runtime `jstg_abi` constant), re-captured
  documents, and the R9 `failWith`: the frontend refuses to export a
  `tagToEnum#` whose result type is not a `TyConApp` of an
  `isEnumerationTyCon` tycon, mirroring GHC's own panic. A wrong-tycon
  (M2) export — a `Bool` site naming `Ordering` — cannot be decided by
  the validator; the follow-on covers it with frontend tests plus
  differential tests.
- Mutants and counter-cases the draft must survive (for the adversarial
  review): M1 stale field (named tycon renamed or absent from `tycons`);
  M2 wrong tycon (`Bool` document naming `Ordering`; frontend tests plus
  differential tests, not the validator); M3 field present on a
  non-`tagToEnum#` site (`+#`, `raise#`, `dataToTagSmall#`, `foreign`);
  M4 old document without the field; M5 named tycon that is not an
  enumeration (e.g. `Maybe`, `Int`); M6 tag outside the constructor range
  at runtime (literal or computed); M7 field naming a tycon whose table
  entry disagrees on constructors or tags. Revision 2 refuses M1, M3–M5
  and M7 statically (M1 under V9.2, M7 under V9.3) and throws `ErrorCall`
  on M6.
