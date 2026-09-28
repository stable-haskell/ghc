<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0017: Carry the result type constructor at enumeration primop sites

- **Status:** Draft for fresh adversarial review (per operator decision
  `OPERATOR-DECISION-TAGTOENUM-2026-09-29` item 1; not accepted)
- **Date:** 2026-09-29
- **Goal:** Hello `tagToEnum#` conformance slice (unblocks HELLO-TAGTOENUM)
- **Refines:** ADR 0010 (JSTG v2 contract), INV-COMP-001/002 (stable versioned handoff)
- **Implements operator decision:** items 1–2 in
  `coord/verdicts/OPERATOR-DECISION-TAGTOENUM-2026-09-29.md`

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
- JSTG v2 is a draft (`2.0-draft`); its `## Revisions` section is the
  versioned extension mechanism. Revision 1 (2026-09-27) set the
  precedent: amend named rules, keep the version string, re-pin the
  frozen digest in the same batch.

## Decision

1. **New optional key.** An `op` expression MAY carry `result_tycon`, a
   `TYCON` identity (§3). It MUST be present exactly when the primop's
   result type is an enumeration type, and MUST be absent otherwise.
2. **Enumeration result sites.** The result type is an enumeration type
   when its head is a `TyCon` all of whose constructors are nullary.
   `tagToEnum#` is the only such primop in the pinned GHC; the rule is
   stated generally so a future enumeration-returning primop needs no
   new contract.
3. **Fail closed on old documents.** A document whose enumeration-result
   `op` site lacks `result_tycon` is refused by the validator and the
   reader. It is never repaired by defaulting (in particular, never by
   assuming `Bool`).
4. **Out-of-range tags.** A `tagToEnum#` application whose tag argument
   is outside the constructor range of the named result type constructor
   fails closed with a thrown error. The error's class and message are
   target-defined in the compatibility profile. (Native GHC leaves this
   undefined, and `-O0` and `-O1` differ there; see Consequences.)
5. **Normative text.** The exact conformance rules are JSTG-V2 Revision 2
   (`docs/spec/JSTG-V2.md`, `## Revisions`), which amends the §6 `op`
   key row, adds rule V6.6, extends V9.2's definition of "used", and
   amends the §10 `StgOpApp` row. This ADR records the rationale; the
   spec revision is the contract a code work package implements from.

## Consequences

- The four conformance sites implement Revision 2 without re-deciding:
  frontend export emits the field from the `StgOpApp` result type; the
  spec states it; the jstg2 validator refuses violations; the reader
  resolves tags through the named type constructor and throws on
  out-of-range tags.
- Old documents (pre-Revision 2) with enumeration-result `op` sites
  become invalid and are refused; producers must re-export. Documents
  without enumeration-result `op` sites are unaffected.
- Out-of-range `tagToEnum#` becomes a specified divergence risk from
  native GHC (undefined there, thrown error here), recorded as
  target-defined behavior in the profile per ADR 0006, not as a
  compatibility claim.
- The acceptance batch re-pins the frozen `docs/spec/JSTG-V2.md` digest
  in `tests/foundation/test_normative_documents_frozen.py` in the same
  commit (this draft does not touch that pin). One code work package
  follows acceptance: frontend emission, schema `opExpr` shape,
  validator rules, reader resolution, fixtures, re-captured documents.
- Mutants and counter-cases the draft must survive (for the adversarial
  review): M1 stale field (named tycon renamed or absent from `tycons`);
  M2 wrong tycon (`Bool` document naming `Ordering`); M3 field present
  on a non-enumeration result (`+#`, `dataToTag#`); M4 old document
  without the field; M5 named tycon that is not an enumeration
  (e.g. `Maybe`); M6 tag outside the constructor range at runtime;
  M7 field naming a tycon whose table entry disagrees on constructors
  or tags. Revision 2 refuses M1–M5 and M7 statically and throws on M6.
