<!-- SPDX-License-Identifier: Apache-2.0 -->
# FpCompare seam note (Goal 0029, pre-freeze, source-UNRUN)

## Status

Helpers plus focused checks committed as NEW disjoint files only. Nothing
here is built, executed, or wired: `Makefile`, `PlanModel`, the decoder,
the adapter and the route stay frozen and byte-identical. All claims below
about JVM/native behavior are source-UNRUN proposals until the real
pinned-GHC capture plus native/JAR differential runs.

## Files (new, disjoint)

- `native-hs/plan-fp-compare/FpCompare.hs` — source-envelope admission
  (`projectFpCompareSpec`) plus the emission/semantics spec as pure data.
- `native-hs/plan-fp-compare/FpCompareCheck.hs` (`module Main`) —
  admission positives/refusals plus literal truth-table cross-checks.
- `native-hs/plan-fp-compare/fixtures/fp-compare/Main.hs` — real
  pinned-GHC fixture (12 NOINLINE workers, bit-driven probes) for the
  later differential. Compiles for real later; uncompiled today.

## Grounding facts verified in-repo at base 4f2a69ca3

- Frozen `PlanModel` vocabulary is FP bitcasts (`int_bits_to_float`,
  `float_to_raw_int_bits`, `long_bits_to_double`,
  `double_to_raw_long_bits`) plus `fadd`/`dadd`/`i2l` only. Case-insensitive
  search for `fcmp`/`dcmp` in
  `native-hs/plan-model/PlanModel.hs` finds nothing: no comparison op
  exists, so no comparison plan can be emitted without a gate/opcode
  addition (proposed below, not made).
- ADR 0028 (`docs/adr/0028-amend-0026-v1-4-fp.md`, adopted as the frozen v1.4 contract in `e741635cf`)
  restricts the FloatAdd/DoubleAdd projectors to direct addition
  (`plusFloat#`, `+##`). Those modules, their IR and their v1.4
  admission are untouched by this slice.
- Pinned spellings come from `primops/vendor/primops.txt.pp` only:
  `gtFloat#`/`geFloat#`/`eqFloat#`/`neFloat#`/`ltFloat#`/`leFloat#`
  (lines 1301-1313) and `>##`/`>=##`/`==##`/`/=##`/`<##`/`<=##`
  (lines 1111-1130). Raw bit-level `lcmp`/integer comparison is not
  admitted anywhere: it cannot reproduce unordered (NaN) or signed-zero
  semantics.
- `$w$catan`: a whole-tree search for `catan` over `*.md`/`*.hs`/`*.json`
  at this base finds no reference, so no verified in-repo claim about
  those workers is made here. Per task direction they are out of scope:
  nothing in this slice assumes a case-tree shape for them, and no
  call/division lowering is attempted.
- Int#-returning worker contract (`type_reps`/`result_reps` `[int]`,
  banks (0,1), `b<label>` method, Fiber word-lane 0/1 result) is mirrored
  from the sibling `native-hs/plan-int-predicate/IntPredicate.hs`.
  Operand slots (first formal slot 2, second slot 4) and the
  closed/reentrant/lifted-binder envelope mirror `FloatAdd.hs`.

## Semantics chosen (exact IEEE 754, lane-independent)

- NaN is unordered: every relation reads 0 (false) except Ne, which
  reads 1 (true) — including NaN-vs-NaN and NaN in either position.
- +0 and -0 compare equal under Eq/Le/Ge and ordered under none.
- Infinities extend the finite order; denormals order between zero and
  the smallest normal of their sign.
- No signaling-NaN payload claim (ADR 0028); the fixture's sNaN probes
  observe the 0/1 outcome only.

## Emission spec (proposed, not implemented)

Per relation and lane, one three-way comparison plus a
complement-free cascade over the existing ifeq/iflt-shaped tests
(ordered-relation complements such as LE-as-NOT-LT are wrong for NaN):

| relation | comparison (NaN strands) | cascade over cmp int |
|---|---|---|
| lt | fcmpg/dcmpg (NaN to +1) | `<0 -> 1` else `0` |
| le | fcmpg/dcmpg | `<0 -> 1`; `==0 -> 1` else `0` |
| eq | fcmpg/dcmpg | `==0 -> 1` else `0` |
| ne | fcmpg/dcmpg | `==0 -> 0` else `1` |
| ge | fcmpl/dcmpl (NaN to -1) | `<0 -> 0` else `1` |
| gt | fcmpl/dcmpl | `<0 -> 0`; `==0 -> 0` else `1` |

Loads mirror the sibling add projectors through the existing Fiber `w`
banks and long locals (float: long word, `J->I->F`; double: long word,
`J->D`); the Int# result returns through the existing `w[0]` word-bank
store and `RETURN2`. Intended instruction budget stays within the
existing 64-instruction/16-slot/16-label limits.

## Explicit seam dependency (integrator-owned, NOT changed here)

Promoting this seam to emission requires all of the following, each an
integrator decision under a later goal/ADR — proposed, not made:

1. New gate literal (proposed name `native-plan-v1.6`) plus four typed
   plan ops with single-key wire records `fcmpg`, `fcmpl`, `dcmpg`,
   `dcmpl` (stack `F,F -> I` / `D,D -> I`), each replaying as one fixed
   `CodeBuilder` fcmpg/fcmpl/dcmpg/dcmpl call. No new branch ops: the
   cascade reuses ifeq/iflt/goto/labels.
2. Raw decoder + typed verifier + encoder support for the four ops,
   including unknown-gate raw-refusal in the historical unknown-op class
   and per-gate decode-before-validation, mirroring the ADR 0028 gate
   discipline.
3. Java writer support for the four call sites plus route admission for
   the twelve comparison workers.
4. `Makefile` wiring for the `plan-fp-compare` check build (same
   qualified argv/package pattern as the sibling checks; `-i`
   plan-fp-compare, plan-model for `PlanAdmission`, jstg-reader,
   jstg-lowerer, worker-encoder) and for the fixture capture/run.
5. Real pinned-GHC capture of `fixtures/fp-compare/Main.hs`, full
   worker identity binding, JAR inspection, and native-vs-JVM
   differential over every probe pair and relation, preserving the
   native oracle and normalizers.

## Truth-table coverage (in `FpCompareCheck`, source-UNRUN)

- 12 admission positives (six relations x two lanes) with exact spec
  equality, plus operand-order swap and same-formal-twice, plus the
  `proposedGate` pin and five extra-dont-care admission pins (formal,
  rhs, body, binding, op).
- Strictness pins: single-field literal operand refusal, non-`JNum`
  ordinal refusal, partial-identity refusal, formal-rep
  missing/multi/non-list refusal, extended cross-lane op-name refusals
  (integer `<=#`/`>=#`/`/=#`, `-##`/`*##`/`/##`), and the
  no-match worker-name refusal. Envelope objects other than operands
  are lookup-lenient by design (dont-care annotations); only operands
  demand the exact single-var shape.
- Envelope refusal mutants: mixed/cross-lane reps, all twelve
  cross-lane spellings, `plusFloat#`/`+##`/integer predicates/invented
  compare names/`fcmp`/`dcmp`/`lcmp`, body tags, captures, arity,
  identity/ordinal/hash/bank/method mutants.
- Full class grid per relation: 9 classes x 9 classes x 6 relations =
  486 cells, each asserted twice (`decide` vs literal table,
  `simulate` vs literal table), plus table-shape checks. NaN-vs-every
  class (both positions, incl. NaN-vs-NaN), unordered-only-Ne, +0-vs--0,
  infinities, normals/denormals per relation are all covered.
- The literal tables and the `decide` ordering encoding are two
  independent writings of the same semantics; their agreement guards
  transcription only. The real differential (item 5 above) is the true
  oracle: any divergence there is a failure, never a normalization.
