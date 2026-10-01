<!-- SPDX-License-Identifier: Apache-2.0 -->
# JSTG-V2 empty-alternatives draft (direction A1, Revision 3 proposal)

- **Status:** draft for a fresh adversarial review BEFORE any code slice.
  Not normative; `docs/spec/JSTG-V2.md` is unchanged by this file.
- **Authority:** operator verdict `SHOW-ROOTCAUSE-78041f1f.md` (ACCEPTED
  diagnosis; fix A1: the exporter keeps the empty-case divergence
  marker) over findings `SHOW-ROOTCAUSE-78041f1f-FINDINGS.md`, as
  revised by operator verdict `SHOW-A1-SPEC-DRAFT-ee12deb9.md`
  (ACCEPT-WITH-REVISIONS, decisions F1..F5 below), as revised by
  operator verdict `SHOW-A1-SPEC-REV-5aed2b7f.md`
  (ACCEPT-WITH-REVISIONS over delta review
  `SHOW-A1-SPEC-REV-5aed2b7f-REVIEW.md`: F1 refined to an explicit
  JSTG field, ADR 0015 allowlist unchanged with a tracked residual).
- **Base:** `78041f1f`; `Codegen.java` citations re-anchored to master
  `8d10ee4a` (SDR-8). Every other cited file is byte-identical between
  base and master except `Admission.java` (batch-4 insertions at `:929+`
  only — every other cited line is unchanged; `concrete()` moved and
  is cited at its master line) and the single-line `RTS_ABI` value
  bumps in `Abi.java`/`initial-profile.json` (cited `JSTG_ABI` lines
  unaffected).
- **This revision:** addresses SDR-1..SDR-11 from the delta review plus
  the two operator decisions (corpus scan
  `coord/reviews/scan_erasure.py`: 208 docs, 5 would-be
  `callResult` refusals), then SDA-1..SDA-10 from the second delta
  review (`SHOW-A1-SDR-REV-9be549c3-REVIEW.md`) under operator verdict
  `SHOW-A1-SDR-REV-9be549c3.md` (SDA-2: the `externals[]` copy feeds a
  per-document validator check, no cross-document comparison; SDA-5:
  V6.4'b refuses per binding). SA1→section, SDR→section, and
  SDA→section maps close the draft.
- **Problem (FACT, per findings):** GHC CoreToStg erases the empty case
  `case intToDigit1 ww of {}`, leaving result-rep-inconsistent STG. The
  exporter maps `StgCase` 1-1
  (`frontend/src/GhcJvm/Frontend/Export.hs:639-644`), so the JSTG `$j1`
  (`type_reps: [word]`) gets a bare `app` body. Backend admission
  fail-closes in `callResult`
  (`jvm/compiler/src/ghcjvm/compiler/Admission.java:857-870`, throw at
  867-868); `Main.java:74-76` maps the refusal to exit 3.
- **Fix shape (A1):** the exporter reconstructs the erased marker as
  `case <call> of <binder> { alts: [] }`. A2 (fabricated
  `default -> error`) stays rejected: it needs a cross-doc call that
  per-doc admission refuses.

## Operator decisions F1..F5 (2026-10-01) and where each is applied

- **F1 detection (refined per `SHOW-A1-SPEC-REV-5aed2b7f.md`):** rep
  mismatch AND GHC dead-end demand signature for the callee, carried
  as an EXPLICIT JSTG 2.2 field: `dead_end` on FUNCTION closure
  right-hand sides and on `externals[]` entries. Admission re-checks
  the field and refuses when it is absent or inconsistent
  (fail-closed); "inconsistent" is defined in D4 (SDA-2) and the
  `externals[]` copy feeds the per-document validator rule V6.4'd,
  never a cross-document comparison. Mismatch alone is not proof
  (`unsafeCoerce#` is an ordinary function at the pin). Applied in D1
  (schema), D3 (P5 + field emission), D4 (V6.4'a/b/c/d + admission
  walk), D6c/D6d/D6e (negatives + goldens).
- **F2 scope:** ALL tail positions now, all 5 of 5 corpus sites,
  including the two `Stack.Decode` sites (case alternatives, one
  cross-module). No deferral. Applied in D3 (scope) and D6f (census).
- **F3 lowering:** tail evaluation exactly like GHC CoreToStg (Note
  [Empty case alternatives]); no return frame, no saved locals.
  Applied in D5.
- **F4 versioning:** `alts: []` accepted only from `jstg-2.2-draft`,
  enforced by V6.4'c at named points in both readers; the existing
  2.0-draft empty-alts negative stays byte-identical untouched, and a
  NEW 2.1 synthetic negative pins the gate (SDA-4; version policy, not
  a fork). The `dead_end` key is version-gated the same way (SDA-3).
  Applied in D1, D2, D4, D6d.
- **F5 record:** spec-only revision (Revision 1 precedent). No
  accepted-ADR change, no OD-A event; the ADR 0015 allowlist JSON
  stays unchanged with a tracked residual for the next ADR event
  (operator decision). Applied in D2, D7-N6.

## D1 — Numbered revision statement + exact schema diff

**Revision 3 — 2026-10-01 (proposed) — empty case alternatives,
version `2.2-draft`.** A `case` expression in a `2.2-draft` (or later)
document may carry `"alts": []`, meaning "enter the scrutinee and
never return" (D4). The producer emits this shape only through the A1
reconstruction rule (D3); readers accept it only on documents whose
`version` is `2.2-draft` or later (F4; D2, D4). Per
`docs/policy/JSTG-VERSION-POLICY.md` ("Making a previously accepted
document invalid (or the reverse) is a version bump"), uniform
acceptance on `2.0/2.1-draft` would change the meaning of those
versions (SA1-5): a `2.1-draft` document with `alts: []` is refused
today and stays refused.

Why a revision: the erased divergence marker is unrepresentable today
— schema `minItems: 1` plus spec V6.4 "`alts` is non-empty" — so the
only faithful exporter output (the bare `app`) is correctly refused by
`callResult`. The contract, not the check, changes: `callResult` stays
fail-closed for every other mismatch (D4).

Exact schema diff (`schemas/jstg-v2.schema.json`) — two semantic
changes (the F1 refinement retires the "sole semantic schema change"
claim):

- line 296: `"alts": {"type": "array", "minItems": 1, ...}` →
  `"minItems": 0`.
- the `closure` definition (line 221, beside `type_reps`) and
  `externalEntry` (line 471, beside `reps`): optional
  `"dead_end": {"const": true}` — the F1 dead-end fact, present only
  when GHC's demand signature dead-ends at the callee's saturated
  RepArity (D3-P5). Both definitions set
  `additionalProperties: false` (`:212`, `:464`), so the key needs
  this explicit addition. The schema addition is NOT version-gated by
  itself: a `dead_end` key on a `2.0/2.1-draft` document is refused by
  the V6.4'c version gate in both readers (SDA-3, D4), so the widened
  acceptance the note's own D1 policy forbids never materialises.
- line 11: `"version": {"enum": ["2.0-draft", "2.1-draft"]}` gains
  `"2.2-draft"`.
- line 51: `"jstg_abi": {"enum": ["jstg-2.0-draft", "jstg-2.1-draft"]}`
  gains `"jstg-2.2-draft"`.
- line 4: the `title` ("versions 2.0-draft and 2.1-draft (Revision
  2)") gains `2.2-draft` (Revision 3).

Companion spec text (same batch, D2): `docs/spec/JSTG-V2.md`
Revisions section gains the Revision 3 paragraph; V6.4
(`docs/spec/JSTG-V2.md:277`, "`alts` is non-empty") is revised to
admit `[]` on `2.2-draft`+ with the D4 semantics; the §5 `case` row
(`docs/spec/JSTG-V2.md:253`) notes the empty form; the §1 version
sentence (`docs/spec/JSTG-V2.md:71-73`, "`version` is `"2.1-draft"` …
refuses any other version") moves to `2.2-draft` with the accepted
predecessors listed; the §10 completeness row `StgApp → app`
(`docs/spec/JSTG-V2.md:433`) becomes "`app`, or `case` with empty
alts under the reconstruction rule" (SA1-9). Housekeeping in the
same batch: the status header (`docs/spec/JSTG-V2.md:4`) still says
`2.0-draft` after Revision 2 moved the version to `2.1-draft`
(`docs/spec/JSTG-V2.md:29-46`); correct it to avoid version confusion.

Out of this draft but owned by the code slice (cited so the reviewer
can check completeness): the validator's V6.4 `case()` —
`_Semantics.case` (`jstg2/validate.py:763-807`, no explicit non-empty
finding — the refusal today comes from the schema `minItems` plus
fixtures; the slice adds the V6.4'a/c/d findings there, D4), the
`EXPR_KEY_RULES` comment ("alts non-empty (V6.4)",
`jstg2/validate.py:190-191`), the validator module docstring version
text (`jstg2/validate.py:2`), the `empty-alternatives` negative
fixture generator (`jstg2/make_fixtures.py:961-963`): that fixture is
a `2.0-draft` mutation of the captured frontend output
`pos.C5Unar-O1.json` — NOT a 2.1 document — and it stays
byte-identical untouched with no special handling (SDA-4: all
`pos.*.json` are sha-pinned captures the generator never re-captures,
module docstring `:7-9`; `make_fixtures.py:316-319` is the V1.2
SYNTHETIC POSITIVE, not a base version, so the earlier "pin the base
at 2.1, never regenerate" instruction was pointless and is withdrawn).
A NEW 2.1 synthetic empty-alts negative
(`V6.4.neg.empty-alternatives-2-1.json`, shipped beside this draft)
plus a 2.2 synthetic positive are added by the slice; all V6.4'
findings report rule id exactly `V6.4` (`refused_only_for`, D6d).
Regeneration of committed fixtures under `jstg2/fixtures/` and
`jstg2/fixtures/INDEX.json` (the negatives are listed there) needs no
exemption, and `jstg2/header.py:30` (`VERSION`) / `:34`
(`ACCEPTED_VERSIONS`).
`docs/spec/` and the schema are source paths under
`docs/testing/GOAL-0005-FREEZE.md:63`, which the batch plan names
(SA1-9).

## D2 — `jstg_abi` bump decision + atomic file list + re-pin plan

**Decision: bump, `jstg-2.1-draft` → `jstg-2.2-draft`.** The header
derives `jstg_abi` as `"jstg-" + version` on both readers
(`jstg2/header.py:118`, `jvm/compiler/src/ghcjvm/compiler/Reader.java:96-101`),
so Revision 3's `2.2-draft` (D1) forces the ABI string. This is
lockstep, not inflation: Revision 2 did exactly this (`2.0-draft` →
`2.1-draft`, `docs/spec/JSTG-V2.md:29-46`).

Atomic file list, per the TAGTOENUM precedent commit `ebcdba38`
("TAGTOENUM-CODE TC-1: atomic jstg_abi 2.0-draft -> 2.1-draft bump
(profile + Abi.java + Export.hs)"), which moved three version sites
in one commit:

1. `profiles/initial-profile.json:5` (`"jstg_abi"`).
2. `jvm/rts/src/ghcjvm/rts/Abi.java:13` (`JSTG_ABI`).
3. `frontend/src/GhcJvm/Frontend/Export.hs:154` (`profileJ`) **and**
   `Export.hs:176` (document `"version"`) — the precedent touched both
   Export.hs sites in the same commit.

No change needed: `schemas/profile.schema.json:34-37` constrains
`jstg_abi` by pattern (`^jstg-[0-9]+\.[0-9]+(-draft)?$`), which already
admits `jstg-2.2-draft`.

ADR 0015 allowlist (operator decision, SDR-10):
`docs/adr/0015-allowlist-v3.json:7` states `"jstg_abi":
"jstg-2.1-draft"` as an INV-COMP-003 profile claim (master
`8d10ee4a`). It stays UNCHANGED in this batch — `docs/adr/` is
protected and F5 forbids an ADR change. Tracked residual: update the
claim to `jstg-2.2-draft` at the next ADR event; the code slice must
not edit the file. This draft note is not a register, so the residual
is ALSO filed in coord (goal record or review queue) by the governor
at integration (SDA-10). The stale claim is historical data, not a
reader input: no row is admitted from it until the ADR amendment
lands, per the file's own note at `:4`.

Re-pin plan (same batch; F5: a spec-only revision, so the revision
counts as the event review only if an ADR changes — none does, D7):

- schema enums (D1: lines 11, 51) in the same commit as the spec text;
- profile↔runtime-constant agreement
  (`tests/e2e/test_profile.py:98`,
  `test_the_profile_equals_the_runtime_constants`, cited by the
  precedent commit message) re-pinned with the bump;
- `jstg2/header.py:30,34` (`VERSION`, `ACCEPTED_VERSIONS`) move with
  the validator slice.

Reader acceptance (F4): accept `2.0-draft`, `2.1-draft`, and
`2.2-draft` monotonically, but the empty-alts shape is valid only on
`2.2-draft`+. The current compiler reader accepts
`Abi.JSTG_ABI`-derived plus hardcoded `2.0-draft`
(`Reader.java:89-94`); after the bump that set becomes
`{2.2-draft, 2.0-draft}` unless `2.1-draft` is kept explicitly — keep
it, mirroring Revision 2's "accepts `2.1-draft` and pre-Revision-2
`2.0-draft`" (`docs/spec/JSTG-V2.md:39-40`). Unlike Revision 2's V6.6
(a new rule enforced on both versions, which only narrows), empty-alts
acceptance widens, so it must be version-gated (SA1-5): the gate is
V6.4'c with named enforcement points in both readers (D4), and the
retained 2.0 negative plus the NEW 2.1 negative pin it (D6d).

## D3 — Exporter reconstruction rule

Predicate. At a tail position with known expected reps — the
`StgRhsClosure` branch of `rhs`
(`frontend/src/GhcJvm/Frontend/Export.hs:591-605`), which has both
the STG `body` and the result type `ty`, PLUS every other tail
position where admission computes an expected rep list (F2, SA1-3):
LNE body, alternative rhs, and let body, with the expected reps
threaded down to the tail call — reconstruct iff ALL of P1–P5 hold:

- **P1 (tail call):** `body` is `StgApp f args` (exported today as a
  bare `app`, `Export.hs:621-624`).
- **P2 (known function):** `f` is a top-level Id whose type and arity
  are known AND which has the admission FUNCTION shape: arity ≥ 1 and
  reentrant (SDA-9 — a bottoming lifted CAF at a `[word]` tail
  otherwise satisfies P1/P3/P4/P5, and the exporter would emit a shape
  V6.4'b refuses, against D4's "MUST NOT emit any other empty-alts
  shape"). Intra-doc via the exporter's top map (`stTop`,
  `Export.hs:109`, assigned by `assignTop`, `Export.hs:191-213`, read
  by `topRef`, `Export.hs:241` and the use-site check `Export.hs:301`),
  or imported via its interface type/arity plus P5 (F2; the
  cross-module derivation is P3/P4 below). Local join/function
  binders are excluded (not in `stTop`).
- **P3 (saturated, post-unarise count):** `length args` equals the
  callee's post-unarise formal count — the same count the callee's
  emitted JSTG formals carry, which is what admission compares against
  (`Admission.java:129-130`, `:862`). NOT bare `idArity`: after
  unarisation the formal count is the RepArity
  (`GHC/Stg/Unarise.hs:360-366`, Note [Unarisation and arity]), and
  the two disagree for unboxed-tuple/sum arguments (SA1-6).
  Cross-module, the count is `idFunRepArity` (`Id.hs:727-728`,
  `countFunRepArgs (idArity f) (idType f)`): it equals the defining
  doc's JSTG formal count (INFERENCE: void formals count 1,
  `RepType.hs:118-126`), which is the arity program-wide admission
  reads (`Admission.java:862`). Bare `idArity` is wrong for the same
  reasons D3 already gives. Under-saturated applications stay
  unreconstructed (PAP path; negative test D6c).
- **P4 (concrete rep mismatch on emitted reps):** the callee's emitted
  `type_reps` (its `StgRhsClosure` result type through
  `closureTypeReps`, `Export.hs:556-565`, including the `laneTypes`
  path for types with free variables) and the expected tail
  `type_reps` are both present, non-empty, `boxed`-free, and differ
  (SA1-6). Representation-polymorphic results (either side absent)
  and void (`[]`) closure results never fire — admission's
  `concrete()` requires a non-empty `boxed`-free list
  (`Admission.java:1011-1013`, master), so P1–P4 IMPLY the
  `callResult` refusal condition (SDR-9: "equal by construction" was
  overstated — `callResult` also refuses a `boxed`-containing `want`,
  which P4 excludes; the gap stays refused, fail-closed). Computed
  by the same functions that emit JSTG (pre-scan `eiBinds` for local
  callees). Cross-module, the callee result type comes from stripping
  `forall`s and `idArity` arrows (Core arity, not RepArity) from the
  interface `idType f`, then `closureTypeReps`; equality with the
  defining doc's emitted `type_reps` (the `have` program-wide
  admission reads, `Admission.java:865`) is INFERENCE, and the D6f
  census catches any drift (SDR-4).
- **P5 (GHC confirms divergence, F1/SA1-2):** the callee's demand
  signature is dead-ending at this arity, normatively
  `isDeadEndAppSig (idDmdSig f) (length args)` with `args` the
  post-unarise STG args (SDR-5: `n` is pinned; the `isDeadEndId`
  alternative is dropped — it ignores arity). This never undercounts
  the Core arity (void counts 1), and P3 already ensures saturation.
  GHC API at the pin: `isDeadEndAppSig`
  (`GHC/Types/Demand.hs:2285-2287`), `idDmdSig`/`idFunRepArity`
  (`GHC/Types/Id.hs:727-739`). If P1–P4 hold and P5 fails, keep the
  bare `app` (the backend refuses, as today).

  The exporter ALSO emits the F1 verdict as data (operator F1
  refinement): every top-level FUNCTION closure it emits whose
  `isDeadEndAppSig (idDmdSig f)` holds at its own saturated RepArity
  carries `"dead_end": true` (D1), as does each `externals[]` entry
  derived from an interface Id with a dead-ending signature. Absent
  field = no claim. The closure copy is re-checked by admission
  (V6.4'b, D4); the `externals[]` copy feeds the per-document
  validator rule V6.4'd (SDA-2: admission trusts only the defining
  doc, and there is deliberately NO cross-document comparison of the
  two copies — at `-O0` the importer ignores interface pragmas, so
  such disagreement is legitimate and must not abort a link). A
  document that breaks the producer rule is refused, not compiled to
  a mis-typed call.

  P5 availability (SDR-4): intra-module, `tidyTopIdInfo` sets `DmdSig`
  on every top-level Id at any optimisation level, falling back to
  `exprBotStrictness_maybe` without demand analysis
  (`GHC/Iface/Tidy.hs:1257-1297`) — intra-doc P5 works at `-O0` too.
  Cross-module, the importer at `-O0` ignores interface pragmas
  (`Opt_IgnoreInterfacePragmas`, `GHC/Driver/DynFlags.hs:1294`;
  `tcIdInfo` drops pragmas, `IfaceToCore.hs:1812-1825`), as does a
  defining module that omits pragmas (`:1295`) — so cross-module
  sites never reconstruct at `-O0` and stay refused (fail-closed).
  D6b/D6e at `-O0` must expect this. INFERENCE: the simplifier then
  lacks the same bottoming knowledge, so the erasure is unlikely to
  arise there either.

Why P5 (SA1-2, SDR-11): the previous draft claimed "`unsafeCoerce#` is
`StgOpApp` … so it can never satisfy P1". That fact is FALSE at the
pin: `unsafeCoerce#` is an ordinary Id
(`libraries/ghc-internal/src/GHC/Internal/Unsafe/Coerce.hs:343-346`)
with a compulsory unfolding (the `patchMagicDefns` comment at
`Unsafe/Coerce.hs:347-349`). After inlining and the
`isUnsafeEqualityCase` erasure (`CoreToStg.hs:458-460`), the STG tail
call is `f x` — the representation-changing coercion is gone — and
P5 is evaluated on `f`: it fails for a non-bottoming `f`, so the site
keeps its bare `app` and the backend refuses exactly as today.
R1's "if a second producer is found" condition is already met; P5
replaces the inference with GHC's own evidence and also covers
imported callees (F1). The remaining P1 exclusion stands corrected:
primops, `primcall`, foreign calls, and `raise#` are `StgOpApp`, not
`StgApp` (`Export.hs:633-638` vs `Export.hs:621-624`), so they can
never satisfy P1; only the `unsafeCoerce#`-erased call moves from
"excluded by P1" to "excluded by P5" (negative test D6c, written as
"`unsafeCoerce# (f x)` with non-bottoming `f`, expect bare `app`").

Emission on P1–P5: wrap the already-built `app` JSON as

```json
{"e": "case", "scrut": <app>, "binder": <synthetic>,
 "alt_type": <rep-derived, below>, "alts": []}
```

- **Binder (normative scheme, SA1-8/SDR-1):** a synthesized local binder
  `{"entity": "binding", "ns": "v", "name": "$jvm_empty_case",
  "ord": N}` — the local-binder id shape of spec §4
  (`docs/spec/JSTG-V2.md:145`) — where `N` is the PER-TOP-LEVEL-BINDING
  pre-order ordinal for this reserved name, allocated through
  `stLocalOrd` exactly like `introLocal` (`Export.hs:287-295`): 0 for
  the first reconstructed case in the binding (the exporter resets
  locals per top-level binding — `resetLocals` call `Export.hs:234`,
  def `:283-284`), as the validator's V3.4 rule requires
  (`jstg2/validate.py:568-587`, checked per bind at `:515`). The
  previous "module-unique ordinal … incrementing in document order"
  scheme VIOLATED V3.4 whenever two bindings each held a site (the
  second binding's first site got `ord: 1` where pre-order gives 0).
  Determinism follows from document order within each binding. The
  name is reserved: GHC never emits a `$jvm_`-prefixed OccName
  (INFERENCE; pinned by the exporter golden D6e), and per-name
  ordinals keep it disjoint from GHC binders. `reps` are exactly the
  callee's concrete result reps (this equality is what admission
  checks, D4).
- **`alt_type` (rep-derived, normative, purely length-based —
  SDA-8):** let `rs` be the scrutinee's concrete result reps (which
  equal `binder.reps` by the binder rule). `length rs ≥ 2` →
  `{"t": "multi", "arity": n}` with `n = length binder.reps`,
  mirroring GHC `MultiValAlt (length prim_reps)`
  (`CoreToStg.hs:486`, `Stg/Utils.hs:60`); `length rs == 1` and the
  lane is `lifted` → `{"t": "poly"}`; `length rs == 1` and any other
  rep `r` (including boxed-unlifted `unlifted`) → `{"t": "prim",
  "rep": r}`. (A 1-lane tuple is therefore `prim`, and a single
  `unlifted` lane is `prim` — the exporter sees only reps.) The
  source `AltType` was erased with the case, so the exporter chooses
  by scrutinee reps; V6.4'a checks this rule mechanically and the
  validator enforces shape only (D7-R3).

Where in `Export.hs`: match on the STG `body` inside the
`StgRhsClosure` branch (`Export.hs:591-605`), after `b <- expr body`
and `tyReps <- closureTypeReps ty`, with the predicate/emission helper
placed next to `closureTypeReps` (`Export.hs:556-565`); and at each
further F2 tail position (LNE body, alternative rhs, let body) with
the expected reps threaded down from the enclosing closure type —
for `let-no-escape` closures the expected reps are the ENCLOSING
tail, never the closure's own `ty` (SDR-6; admission checks LNE
bodies against the outer tail, `Admission.java:831`). For imported
callees the callee side comes from the interface `idType`/`IdInfo`
via the P3/P4 derivation above (`idFunRepArity`, Core-arity result
stripping, interface demand signature for P5 and the `dead_end`
field).

Why well-typed Core cannot otherwise produce the shape intra-doc
(INFERENCE, flagged for the adversarial review; cf. the findings'
Uncertainty section): in well-typed Core/STG a tail call's result type
agrees with the enclosing closure's result type up to representation,
and PrimReps are a pure function of type — so concrete-vs-concrete
reps agree. Mismatch alone is NOT proof of erasure (F1: the
`unsafeCoerce#` counterexample); the proof is mismatch AND the GHC
dead-end demand signature (P5). The only known producer of P1–P5 STG
from well-typed Core at this pin is CoreToStg's empty-case erasure
(FACT: the Show trace, findings steps 1–7; `CoreToStg.hs:447-456`;
`GHC/Core.hs:712-758` Note [Empty case alternatives]).

Scope note (F2/SA1-3, SDR-6): the previous "closure bodies only" scope
covers 3 of the 5 measured corpus sites. The scan
(`coord/reviews/scan_erasure.py` over the AC15 corpus, 208 docs)
finds: `GHC.Internal.Show.$wintToDigit` → `intToDigit1`
(`top-body/lne-body/lne-body`, intra-doc, the known case); two
`GHC.Internal.Event.Thread.threadWaitReadSTM1` →
`ensureIOManagerIsRunning8` sites (`lne-body`, intra-doc); and
two `GHC.Internal.Stack.Decode.$wdecodeStackWithFrameUnpack` sites in
**alternative position** (one intra-doc, one cross-module) — the last
four masked today by earlier per-binding refusals, and admission is
program-wide in multi-doc runs (`Main.java:95-116` builds one
`program` map; `Admission.top`, `Admission.java:113-120`, resolves
any module in it), so a cross-doc erasure is an `Inconsistent`
whole-program abort once its masking refusal is fixed. No deferral:
all 5 sites are specified now, with the census check D6f. (For all 3
census joins the LNE own `ty` equals the outer tail —
`[word]`/`[word]`, `[lifted,lifted]`/`[lifted,lifted]` — so the SDR-6
expected-reps rule diverges from the old readings nowhere today.)

## D4 — Empty-alts semantics (for `docs/spec/JSTG-V2.md`)

Evaluation: enter the scrutinee; the case never returns. The
scrutinee is evaluated to WHNF per its reps; no alternative can match,
so control never reaches the case continuation. A producer MUST emit
`alts: []` only through the D3 reconstruction; it MUST set binder
reps to the scrutinee's concrete result reps; it MUST choose
`alt_type` by the D3 rep rule; it MUST emit the `dead_end` fact on
the callee (D3-P5); it MUST NOT emit any other empty-alts shape.
Readers MUST NOT repair old documents: a bare `app` body with rep
mismatch is still refused exactly as today. Readers MUST refuse
`alts: []` on any document whose `version` is older than `2.2-draft`
(F4, V6.4'c below).

Binder reps rule (normative): `binder.reps` MUST equal the
scrutinee's concrete result reps.

Normative reader rules for `alts: []` (V6.4', SA1-4 — this is a small
admission change, stated as such): the previous "no admission change"
claim contradicts the D6c negatives, because two empty-alts shapes
pass base admission unchecked (FACT): for `alt_type` `multi` with no
`data` alternative, `continuationReps` returns `List.of()` and
`callResult` returns at the `want.isEmpty()` guard
(`Admission.java:841-858`); for an under-saturated scrutinee,
`callResult` returns at the arity guard (`:862`); and `CaseE`
admission (`:544-589`) has no rule tying empty alts to a saturated
call. So:

- V6.4'a (validator, shape — enforced in `Validator.case()`,
  i.e. `_Semantics.case`, `jstg2/validate.py:763-807`): `scrut.e ==
  "app"`; `fun` is a non-local identity; binder reps non-empty and
  without `boxed`; `alt_type` follows the D3 length rule mechanically
  (SDA-8: `length ≥ 2` → `multi` with arity `n = length
  binder.reps`; length 1 + `lifted` → `poly`; length 1 + any other
  rep → `prim` with that rep). Each rule gets ± fixtures (D6c/D6d).
- V6.4'b (Admission, callee-known — a per-binding `Refusal` in the
  `CaseE` arm of `Check.expr()`, `Admission.java:544`, which throws
  `Refusal`; SDA-5): for EVERY `alts: []` case, for every alt type
  including `multi` (closing the `want.isEmpty()` skip for this
  shape), require ALL of: the scrutinee is a saturated `app` to a
  resolved FUNCTION callee; the callee carries `"dead_end": true`
  (absent field → refuse); the callee `type_reps` are present and
  concrete (absent or non-concrete → refuse; a resolved non-FUNCTION
  callee → refuse); `binder.reps == callee type_reps`. A wrapped
  under-saturated PAP call, a missing `dead_end` fact, and a `multi`
  binder mismatch are therefore refused — newly admittable shapes
  stay fail-closed rather than FAULTing at runtime. `callResult`'s
  `Inconsistent` (`:866-867`) is KEPT for real cross-doc rep
  conflicts only; V6.4'b never throws it, so a per-doc run with an
  absent defining document refuses ONE binding (caught in `admitBind`,
  `:209-210`, rc unchanged) instead of aborting the program.
  "Inconsistent" (F1) means exactly: `dead_end` on a resolved
  non-FUNCTION callee, or on a callee whose `type_reps` are
  absent/non-concrete (SDA-2) — the cases this rule already lists.
- V6.4'c (version gate, F4/SDR-2/SDA-3): `version` older than
  `2.2-draft` AND (`alts == []` OR `dead_end` present anywhere) →
  V6.4 finding (refuse). The `dead_end` half is required because the
  D1 schema addition is unversioned: without it a `2.0/2.1-draft`
  document carrying the key would be widened into acceptance.
  Enforcement points (named): `Validator.case()` for the `alts` half
  and the closure/external-entry walks for the `dead_end` half (same
  walks as V6.4'd; `jstg2/validate.py:763-807` with the document
  version threaded in) and the `case` arm of `Reader.expr()`
  (`Reader.java:428-455`, refusing when the document version accepted
  in `Reader.read()`, `:89-94`, is older than `2.2-draft`) plus the
  closure-rhs and externals parsing (`Reader.java:301`, `:150-155`).
  The 2.0 negative keeps expected rule `V6.4` (today attributed via
  `EXPR_KEY_RULES`, `validate.py:192-196`); after the schema change
  the finding comes from V6.4'c instead of `minItems`. Tests: the 2.0
  AND the NEW 2.1 negatives are refused by BOTH readers, the 2.2
  positive is accepted (D6d).
- V6.4'd (validator, `dead_end` placement and presence — SDA-1,
  enforced in `Validator.case()` and the closure/external-entry
  walks): (i) `dead_end` appears ONLY on a top-level `reentrant`
  closure with non-empty `args`, or on an `externals[]` entry with
  `lf: "function"` (the schema allows the key on every closure and
  every external entry, including thunks and let/LNE closures — this
  rule narrows it to the emission sites); (ii) for `alts: []` whose
  `fun` is a top-level binder of THIS document, that closure carries
  `dead_end: true`; (iii) whose `fun` is an external, that
  `externals[]` entry carries `dead_end: true` (this is the
  `externals[]` copy's consumer, SDA-2). Schema-error ownership for
  the new key follows the existing checks: `check("closure", …,
  "V5.3")` (`jstg2/validate.py:295-296`) and `external_entry`'s
  `check("externalEntry", …, "V9.4")` (`:420-421`).

Admission interplay for the admitted shape. Walk against base (equal
to master through line 928):

- `results()` on `CaseE` with an `App` scrutinee calls
  `callResult(app, continuationReps(c), ...)`
  (`Admission.java:818-826`).
- Non-`multi`: `continuationReps` returns the binder reps
  (`Admission.java:841-844`), which equal the callee reps by the
  binder rule → `have.equals(want)` → admits
  (`Admission.java:865-869`).
- `multi`: admitted via V6.4'b's explicit equality check (replacing
  the `want.isEmpty()` skip for this shape).
- `dead_end`: V6.4'b reads the callee's `dead_end` fact from the
  resolved `Top` (intra-doc closure or program-wide defining doc)
  and refuses when absent or inconsistent — so a hand-written
  empty-alts case over a callee WITHOUT the claim never reaches
  codegen. Admission checks that the CLAIM is PRESENT; it cannot
  check that the claim is TRUE (SDA-7): a `dead_end` claim is trusted
  producer evidence, and behaviour when a `dead_end`-marked callee
  returns is target-defined UNDEFINED (GHC's "may seg-fault" parity,
  D7-R3). Admission never reads `doc.externals()` for this purpose
  and never compares the caller's `externals[]` copy against the
  defining doc (SDA-2). In a per-doc run where the defining document
  is absent, the callee does not resolve and the shape is refused as
  ONE binding (per-binding `Refusal`, rc unchanged — not an
  `Inconsistent` abort).
- The per-alternative loops (`Admission.java:824-826`, `:572-589`)
  over zero alternatives are no-ops, and the `CaseE` structural check
  (`Admission.java:542-589`) imposes no non-emptiness.
- `callResult` itself (`Admission.java:857-870`) is untouched apart
  from V6.4'b and stays fail-closed for every other mismatch.

Reader tolerance (FACT, already true): the compiler reader parses
`alts` by iterating the JSON array with no size check
(`Reader.java:428-455`; loop at `:439-454`, `CaseE` built at `:455`),
so `[]` already yields a `CaseE` with an empty alternative list —
which is exactly why V6.4'c names the `case` arm of `Reader.expr()`
(def `:379`) as an enforcement point: without it a `2.1-draft`
document with `alts: []` would compile through the version gate
(`Reader.java:89-94`) unchecked.

Reader and record edits for `dead_end` (SDA-6, all required — without
the key check the note's own emission rule would make every 2.2
document with a bottoming function unreadable): (1) `Reader.java:301`
`allowedKeys(… "type_reps", "update" …)` gains `"dead_end"` (a V6.1
refusal otherwise); (2) the externals loop (`Reader.java:150-155`,
which today has NO key check and would drop the key silently) reads
the optional key; (3) `Jstg.Closure` (`Jstg.java:193`) gains the
field; (4) `Jstg.External` (`Jstg.java:276`) gains the field. Field
type: `boolean deadEnd`, false when the key is absent. The three
constructor sites move together: `Reader.java:155` (External),
`Reader.java:310` (Closure), and the test constructor
`CompilerAbiCheck.java:1262` (Closure).

## D5 — Codegen lowering (F3: tail evaluation, exactly like GHC)

Lowering (F3/SA1-7): in `expr`'s `CaseE` branch
(`Codegen.java:552`, master, `case CaseE c -> expr(c.scrut(), new
Scrut(c, k), m)`), if `c.alts().isEmpty()`, emit `expr(c.scrut(), k,
m)` — the scrutinee lowered in the case's OWN continuation. No `Scrut`
is built, no return frame is pushed, no locals are saved. This is exactly
GHC (`CoreToStg.hs:447-456` lowers `Case scrut _ _ []` to
`coreToStgExpr scrut`: "the scrutinee must diverge or raise an
exception, so we can just dive into it"). The previous draft's return
frame was the belt-and-braces variant GHC's own comment leaves
optional; it is removed: while a long-running bottoming callee runs,
the extra frame would keep outer values reachable that GHC drops
(`freeCont`'s `Scrut` arm recurses into the outer continuation,
`Codegen.java:2559-2577`, master), and deep divergent recursion would grow
the Haskell stack where GHC loops in constant stack — bearing on
INV-HEAP-002 and on observable "hang" vs "stack overflow" (SA1-7).
The previous `enterThenCase` ordering rationale is dropped: it is moot
for an `app` scrutinee (the call-return path passes `entered = true`;
no ENTER forces the scrutinee). If the outer continuation `k` is
`Tail`, the scrutinee call is a true tail call (constant stack, GHC
parity); if `k` is non-tail, the pushed frame belongs to the OUTER
continuation, whose locals are genuinely live — the removed frame was
for the dead empty-case continuation.

The marker's value is therefore purely upstream: the exporter
reconstructs the divergence marker so admission/validation see an
explicit, checkable shape (D4) instead of an accidental mismatch;
codegen erases it again exactly as CoreToStg does. No FAULT trap, no
status code, no dispatcher or RTS change.

`valueReps` reachability (SA1-1): the tail lowering never presents the
empty case to `valueReps`. Exhaustive walk of every `valueReps(`
call site on master `8d10ee4a` (grep-verified; definition
`Codegen.java:3132`, multi indexing at `:3139`):

- `:1337` (`oversatCall`'s non-tail branch), `:1475`
  (`genericApply`), `:1525` (`call`), `:2028`
  (`pushReturnFrameIfNeeded`): each computes `valueReps(k)` for the
  case's own OUTER continuation `k` — never for the empty case, since
  no `Scrut` wrapping it is ever built.
- `:2470` (`materialize`): reached solely when `c.alts().size() > 1`
  (`Codegen.java:2333-2334`, master), which excludes `[]`.
- Hardening (defense in depth): `valueReps(Scrut)` returns the binder
  reps when `alts` is empty, for ALL alt types — so the `:3139`
  `c.alts().get(c.alts().size() - 1)` indexing can never throw
  `IndexOutOfBoundsException` (a compiler crash, not a `Failure`) on
  this shape however it is reached. Likewise `bindAndDispatch`'s
  `multi` branch (`Codegen.java:2341-2342`, master) never sees `[]`
  (the interception precedes it); a fail-closed `alts().isEmpty()`
  guard throwing `Failure` there converts any hypothetical future
  path from a compiler crash into a clean refusal.
- Superseded text: the previous claim ("`valueReps`'s only caller is
  `materialize`", multi "stays unreachable") was FALSE — under the
  old frame-based lowering a saturated known call compiled through
  `call` (`:1525`, master), which takes `valueReps(k)` for the outer
  continuation. It is replaced by the walk above. (Also noted: with
  `alts: []`, the `prim` and `alg` arms of `switch (t)` already fall
  to `otherwise(…)` and emit the fault, while only `poly` throws
  `Failure` (`Codegen.java:2381-2387`, master) and `multi` would
  IOOBE — all moot under F3 interception, which precedes dispatch.)

Verifier/classfile consequences (no new machinery):

- No new labels, join blocks, or stack shapes (the size->1 guard is
  false → no `materialize`); the scrutinee call is compiled by the
  existing call paths, so the ClassFile API output verifies by the
  same argument as any call. `vals` need not be bound — the result
  is never observed.
- `LocalFunctions`'s alt loop (`LocalFunctions.java:144-149`) is a
  no-op on `[]`; no change there.

## D6 — Test plan

Failing-first anchor (repo rule): item (a) fails on the parent today
(exit 3 via `Main.java:74-76`) and passes after the code slice.

- (a) **The Show module compiles.** The failing Show document from the
  SHOW-ROOTCAUSE trace (census line 7334; `$wintToDigit`/`$j1`
  `callResult` refusal) compiles through Reader+Admission+Codegen with
  no refusal. Acceptance is rc=0 and no `Inconsistent`/`Failure`
  (SA1-11) — per-doc cross-doc refusals elsewhere in Show remain, so
  "no refusal" anywhere is too strong. The code slice pins module, GHC
  flags, seed, and expected outputs. Out of scope, unchanged: the
  Hello link still stops at the independent
  `main1->stdout->getLocaleEncoding` call-of-thunk refusal (findings
  Scope; AC15 verdict unaffected). Positive companion: the in-range
  `intToDigit` path executes correctly end-to-end.
- (b) **Native differential on the out-of-range `intToDigit` path.**
  Pinned native GHC vs JVM on an out-of-range input: both must raise
  the same catchable error (same exception class/message modulo the
  documented target-defined rendering). Retain source, flags, both
  outputs, normalization record, seed, and runtime config per the
  test policy. Run at `-O0` and `-O1` (erasure behavior may vary by
  opt level, D7-R2). At `-O0` cross-module sites stay refused
  fail-closed (SDR-4, D3-P5): the `-O0` differential expects the
  refusal, not compilation. Harness note (SA1-11): the full differential
  WAITS ON LINK — the path calls cross-doc `errorWithoutStackTrace`
  and the Hello link stops at CALL-OF-THUNK — so the code slice runs
  it when linking lands, or specifies a hermetic single-unit fixture
  reproducing the shape at `-O1` that runs without linking.
- (c) **Negatives** (findings follow-up; SA1-2/SA1-4, SDR-7/SDR-11).
  Per-stage expectations (pinned — no "NEW finding" escape for the
  bare form): the BARE under-saturated `app` body with rep mismatch
  is ADMITTED today (`callResult` returns at the arity guard,
  `Admission.java:862`, and `app()` admits PAPs; N2 forbids a new
  refusal) — pin that as a characterisation test linked to R4. The
  WRAPPED form (`case <pap-call> of <binder> { alts: [] }`) is
  refused by V6.4'b, and the exporter MUST NOT reconstruct there
  (P3). Per-stage expected outcomes (SDA-5, pinned): the validator
  stage reports a V6.4 finding naming the violated V6.4' sub-rule;
  the compiler stage records a per-binding refusal for exactly that
  binding (`Check.expr()` `CaseE` arm throws `Refusal`, caught in
  `admitBind` — rc unchanged, NO `Inconsistent` abort, other bindings
  unaffected). Companion negatives, all refused fail-closed with the
  same per-stage shape: empty alts with binder reps ≠ scrutinee reps
  (including the `multi` lane); with an `alt_type` violating the D3
  length rule (including a `multi` arity ≠ `length binder.reps`, a
  1-lane tuple not typed `prim`, a single `unlifted` lane not typed
  `prim`); with a missing `dead_end` fact on the callee (V6.4'd (ii)
  intra-doc, V6.4'd (iii) for externals); with `dead_end` present but
  absent/non-concrete callee `type_reps` or a non-FUNCTION callee
  ("inconsistent", V6.4'b); with `dead_end` on a thunk or let/LNE
  closure (V6.4'd (i)); and — the SA1-2 case — "`unsafeCoerce# (f x)`
  with non-bottoming `f`", which stays a refused bare `app` (P5 fails
  on `f`, SDR-11). If the wrapped shape is admitted anywhere, that is
  a NEW finding for a later slice — A1 must not newly admit it.
  (Relabeled per SA1-4: the wrapped-`multi`/PAP shapes are newly
  admittable by A1, hence in A1 scope via V6.4'b — not "pre-existing
  gaps".)
- (d) **Schema-conformance + unit tests.** Schema: `alts: []`
  validates under the revised schema; `2.2-draft` / `jstg-2.2-draft`
  enums accept, unknown versions refuse. `jstg2` (SDA-4): the V6.4
  `empty-alternatives` negative (`make_fixtures.py:961-963`) is the
  2.0-draft empty-alts refusal and stays byte-identical untouched —
  no pinning, no regeneration exemption; its expected rule stays
  `V6.4` (now via V6.4'c instead of `minItems`). The NEW
  `V6.4.neg.empty-alternatives-2-1.json` (shipped beside this draft)
  is the 2.1 refusal; add the 2.2 positive plus the (c) negatives
  (every rule keeps ± fixtures per the spec header), including
  `dead_end` ± fixtures (missing fact refused per V6.4'd (ii)/(iii),
  inconsistent fact refused per V6.4'b, misplaced key refused per
  V6.4'd (i)) and a 2.1 `dead_end`-present refusal (V6.4'c version
  gate, SDA-3). Every V6.4' finding reports rule id exactly `V6.4`.
  Units: Reader parses `[]` to an empty `CaseE` on `2.2-draft` and
  refuses it on older versions (`Reader.java:439-455` + V6.4'c gate),
  and reads the `dead_end` key into the records (SDA-6); Admission
  admits the reconstructed shape (incl. `multi` via V6.4'b) and still
  refuses neighboring mismatches (`Admission.java:857-870`); Codegen
  tail-lowers the shape and the classfile verifies
  (verifier/classfile tests), including a multi-lane positive
  (callee returning two lanes, SA1-1) and `prim` + `multi`
  empty-case positives (SA1-11).
- (e) **Exporter goldens (SA1-11).** Fires on Show `$wintToDigit`;
  fires on both Stack.Decode alternative-position sites (incl. the
  cross-module one, F2); does NOT fire on an under-saturated call, a
  matching-rep bottoming tail call, or "`unsafeCoerce# (f x)` with
  non-bottoming `f`" (P5 fails on `f`, SDR-11). At `-O0` the
  cross-module golden expects NO reconstruction (SDR-4, D3-P5).
  Goldens pin the exact JSON including the `$jvm_empty_case` binder
  (D3/SA1-8) and the `dead_end` facts; one golden holds two bindings
  that each reconstruct one site (both `ord: 0`), plus a validator ±
  fixture for the per-binding ordinal (SDR-1).
- (f) **Census assertion (SA1-11).** Re-export the corpus and assert
  the exact set of reconstructed sites (all 5 of the SA1-3 scan hits
  under F2 scope) and no other JSTG byte change beyond the version
  strings and the new `dead_end` facts. The census is also the check
  on the cross-module P3/P4 derivation INFERENCEs (SDR-4): any drift
  between interface-derived and defining-doc JSTG arities/reps shows
  up here.
- **Gates:** `make check` + `make ready` (no waiver; INV-TEST-003 —
  no threshold/normalizer weakening to pass).

## D7 — Non-goals + risks

Non-goals (this revision does NOT authorize):

- N1: A2 (fabricated `default -> error`) in any form.
- N2: any relaxation of `callResult` (`Admission.java:857-870`) or of
  per-doc admission generally beyond the stated V6.4'b rule — it stays
  fail-closed.
- N3: reconstruction at non-tail positions (tail positions only, D3).
- N4: repair or re-admission of old documents: pre-Revision-3 docs
  with a bare mismatched `app` are still refused, and `alts: []` on a
  `2.1-draft` document is still refused (F4).
- N5: RTS/dispatcher/new-status/ABI-constant changes beyond the D2
  `jstg_abi` string bump (`RTS_ABI`, `Abi.java:14`, untouched).
- N6: any ADR change — this is a spec-only revision (F5), so per the
  verdict it does not count as the event review; JSTG-V2 is re-pinned
  in the same batch (D2). The ADR 0015 allowlist JSON stays unchanged
  with the tracked residual recorded in D2 AND filed in coord by the
  governor at integration (operator decision, SDA-10).
- N7: Java interop, new roots/handles, GC or reachability semantics
  (no new references escape; INV-HEAP/INV-FFI untouched).

Risks (from the findings' Uncertainty section):

- R1 (inference risk): the D3 predicate assumes intra-doc concrete
  mismatch + dead-end signature ⟺ erasure. The "second producer"
  condition is already met (`unsafeCoerce#`) and handled by P5 (F1);
  mitigations: P2–P5 tightness (known function, saturated,
  concrete-only, GHC-confirmed), the (c) negatives, `-O0`/`-O1`
  differentials. If a THIRD producer of such STG is found, the
  predicate must be narrowed, not the admission widened.
- R2 (GHC drift): CoreToStg erasure may vary by GHC pin or flags.
  Mitigation: frontend tests at the pinned `ghc_rev` across opt
  levels; any new erasure shape is a new finding.
- R3 (unverifiable choice): the source `AltType` is erased, so the
  validator can check the D3 rep rule's shape but not its faithfulness
  to the original Core. Accepted: the choice is semantically inert
  (no alternative can match). Unlike the erased `AltType`, the P5
  verdict IS present as data: it travels as the explicit `dead_end`
  field (F1 refinement) — but admission checks only that the claim is
  PRESENT, never that it is TRUE (SDA-7). A forged `dead_end: true`
  on a returning function passes V6.4'b and compiles, under F3, to a
  call whose return lands in a continuation typed by the outer `k`:
  target-defined UNDEFINED behaviour (GHC's "may seg-fault" parity),
  documented here as a residual, not a checkable rule.
- R4 (follow-up hole): the under-saturated path (D6c) reveals a
  pre-existing admit gap (the bare PAP `app` is admitted today). It
  is out of A1 scope: the D6c characterisation pins it; record, do
  not fix, do not widen.
- R5 (version skew): the stale `2.0-draft` status header
  (`docs/spec/JSTG-V2.md:4`) is corrected in this batch (D1) so the
  live version strings stay unambiguous.

## SA1 finding map (each item quoted by section)

- SA1-1 (HIGH): D5 "`valueReps` reachability" (all call sites
  `Codegen.java:1337/1475/1525/2028/2470`, master, def `:3132`,
  indexing `:3139`; tail lowering reaches none; hardening rule) +
  D6d multi-lane positive.
- SA1-2 (MEDIUM): D3-P5 (dead-end signature; false `unsafeCoerce#`
  claim corrected with pin citations; verdict now explicit as the
  `dead_end` field, F1 refinement) + D6c/D6e negatives/goldens.
- SA1-3 (MEDIUM): D3 scope (all tail positions, 5/5 sites incl. both
  Stack.Decode) + D6f census. No deferral (F2).
- SA1-4 (MEDIUM): D4 V6.4'a/V6.4'b/V6.4'c (validator + Admission +
  version-gate rules with named enforcement points; small admission
  change stated) + D6c negatives.
- SA1-5 (MEDIUM): D1/D2/D4/D6d (2.2-only gating via V6.4'c; 2.0
  negative byte-identical untouched, NEW 2.1 negative — SDA-4
  correction). F4.
- SA1-6 (MEDIUM): D3-P3 (post-unarise formal count;
  cross-module `idFunRepArity`) + D3-P4 (emitted `type_reps`,
  present/non-empty/boxed-free/differ; void excluded; cross-module
  Core-arity result stripping, census-checked).
- SA1-7 (LOW): D5 (F3 tail evaluation; frame removed; `enterThenCase`
  rationale dropped with reason).
- SA1-8 (LOW): D3 binder (`$jvm_empty_case`, per-top-level-binding
  pre-order ord per V3.4) + D6e golden pin.
- SA1-9 (LOW): D1 (spec §1 `:71-73`, §10 row `:433`,
  `validate.py:2`, fixtures + `INDEX.json:605`, FREEZE `:63`) + D2
  (`tests/e2e/test_profile.py:98`).
- SA1-10 (LOW): citations corrected — `header.py:30` (was `:31`),
  `Export.hs:591-605` (was `:589-603`), `Export.hs:621-624` (was
  `:620-623`), `Export.hs:633-638` (was `:632-636`); all other
  citations re-verified on base; `Codegen.java` re-anchored to master
  `8d10ee4a` (SDR-8).
- SA1-11 (LOW): D6a (rc=0 + no `Inconsistent`/`Failure`), D6b
  (differential waits on link / hermetic fixture), D6d (`prim` +
  `multi` positives), D6e (exporter goldens), D6f (census assertion).

## SDR finding map (each item quoted by section)

- SDR-1 (MEDIUM): D3 binder (per-top-level-binding pre-order ordinal
  via `stLocalOrd`, `Export.hs:234` / `validate.py:568-587`) + D6e
  two-binding golden and validator ± fixture.
- SDR-2 (MEDIUM): D4 V6.4'c (named enforcement: `Validator.case()`,
  `Reader.expr()` case arm) + D1/D6d (SDA-4 correction: the existing
  negative is 2.0-draft and stays byte-identical untouched; NEW 2.1
  negative; expected rule stays `V6.4`) + D6d (2.0 and 2.1 refused by
  both readers, 2.2 accepted).
- SDR-3 (operator fork, decided): F1 refinement — explicit `dead_end`
  field on FUNCTION closures and externs (D1 schema, D3-P5 emission),
  re-checked by admission, refused when absent/inconsistent (V6.4'b,
  D4; "inconsistent" defined per SDA-2, validator rule V6.4'd per
  SDA-1); D6c/D6d negatives. ADR 0015 allowlist unchanged + tracked
  residual (D2, D7-N6, coord filing per SDA-10).
- SDR-4 (MEDIUM): D3-P3 (`idFunRepArity`), D3-P4 (Core-arity result
  stripping; census catches drift, D6f), D3-P5/`dead_end` availability
  (`-O0` ignores interface pragmas → cross-module sites stay refused;
  D6b/D6e `-O0` expectations).
- SDR-5 (LOW): D3-P5 (`isDeadEndAppSig (idDmdSig f) (length args)`;
  `isDeadEndId` dropped).
- SDR-6 (LOW): D3 scope (three `lne-body` labels corrected) + LNE
  expected-reps rule (enclosing tail, `Admission.java:831`).
- SDR-7 (LOW): D6c (bare form pinned as admitted characterisation
  linked to R4; wrapped form refused by V6.4'b).
- SDR-8 (LOW): all `Codegen.java` citations re-anchored to master
  `8d10ee4a` (D5); `:1337`/`:1475` labels corrected; superseded-text
  claim fixed (`call`, `:1525`).
- SDR-9 (LOW): D3-P4 ("P1–P4 IMPLY the `callResult` refusal"; boxed
  `want` gap noted as fail-closed).
- SDR-10 (LOW): D1 (schema title `:4`, `validate.py:190-191`
  comment), D2 (ADR 0015 residual), D3 (`multi` arity `n = length
  binder.reps`), D4 (V6.4'b refuses absent/non-concrete `type_reps`
  and non-FUNCTION callees).
- SDR-11 (LOW): D3-P5 rationale (compulsory unfolding; P5 evaluated
  on `f`) + D6c/D6e ("`unsafeCoerce# (f x)` with non-bottoming `f`,
  expect bare `app`").

## SDA finding map (each item quoted by section)

- SDA-1 (MEDIUM): D4 V6.4'd (validator placement + presence rule
  (i)/(ii)/(iii); schema-error owners `check("closure", …, "V5.3")`
  and `external_entry`'s `check("externalEntry", …, "V9.4")`) + D6c/D6d
  ± fixtures.
- SDA-2 (MEDIUM, operator decision): D3-P5 emission (the `externals[]`
  copy feeds V6.4'd (iii); no cross-document comparison) + D4 V6.4'b
  ("inconsistent" = `dead_end` on a non-FUNCTION callee or on a
  callee with absent/non-concrete `type_reps`; admission trusts only
  the defining doc).
- SDA-3 (MEDIUM): D1 (schema addition is unversioned) + D4 V6.4'c
  (`dead_end` present AND `version` < `2.2-draft` → refuse, both
  readers) + D6d (2.1 `dead_end`-present refusal).
- SDA-4 (MEDIUM): D1/D6d/SDR-2/SA1-5 (existing negative is 2.0-draft,
  stays byte-identical untouched; "pin the base at 2.1" withdrawn;
  `make_fixtures.py:316-319` is the V1.2 synthetic positive) + NEW
  `V6.4.neg.empty-alternatives-2-1.json` shipped beside this draft +
  rule-id `V6.4` for every V6.4' finding.
- SDA-5 (LOW-MEDIUM): D4 V6.4'b (per-binding `Refusal` in the `CaseE`
  arm of `Check.expr()`, `Admission.java:544`; `callResult` keeps
  `Inconsistent` for cross-doc rep conflicts) + D6c per-stage
  outcomes (validator V6.4 finding; one binding refused, rc
  unchanged).
- SDA-6 (LOW): D4 "Reader and record edits" (`Reader.java:301`
  `allowedKeys` + `:150-155` externals loop; `Jstg.Closure :193` and
  `Jstg.External :276`; `boolean deadEnd`, false when absent; three
  constructor sites) + D6d unit.
- SDA-7 (LOW): D4 `dead_end` walk ("PRESENT, never TRUE"; forged claim
  = target-defined UB) + D7-R3 residual.
- SDA-8 (LOW): D3 `alt_type` (purely length-based: `≥ 2` → `multi`,
  1 + `lifted` → `poly`, 1 + other → `prim`) + D4 V6.4'a mechanical
  check + D6c negatives.
- SDA-9 (LOW): D3-P2 (arity ≥ 1, reentrant — the admission FUNCTION
  shape).
- SDA-10 (LOW): D2 + D7-N6 (governor files the ADR 0015 residual in
  coord at integration; this note is not a register).

## SDRA-8 residual — demand signature longer than arity (2026-10-01)

Recorded against D3-P5 / SDR-5 by the SHOW-A1-SDR-EXPORT-A delta
review (SDRA-8, INFO/LOW). Append-only: no note text above is revised.

- FACT (pinned GHC, per the EXPORT-A review): `isDeadEndAppSig
  (DmdSig (DmdType env ds)) n = isDeadEndDiv (de_div env) && not
  (lengthExceeds ds n)` (`GHC/Types/Demand.hs:2285-2287`). The `Note
  [idArity varies independently of dmdTypeDepth]`
  (`GHC/Core/Opt/DmdAnal.hs:1411ff`) says the demand-signature depth
  may EXCEED `idArity`, and Lint no longer checks it
  (`GHC/Core/Lint.hs:626`). Not re-verified in this slice (no GHC
  source checkout in the worktree).
- FACT (EXPORT-A exporter, verified at this tip):
  `deadEndFieldTop` counts post-unarise formals (`length args` on
  the `StgRhsClosure` formals); `deadEndFieldExt` and
  `importTrigger` saturation use `idFunRepArity` (D3-P5 / SDR-5:
  never undercounts the Core arity). Both copies agree with each
  other.
- HYPOTHESIS (PLAUSIBLE, not executed): a function with Core arity
  k, an unboxed-tuple argument (RepArity > k), and demand depth in
  (k, RepArity] would be claimed `dead_end` although a saturated
  call returns a PAP. Such a callee is not an erasure site
  (CoreToStg decides on Core args), so no reconstruction follows —
  but the claim is false data, and SDA-7 makes a false claim
  target-defined UB if any site consumes it.
- Disposition: record, do not fix in this slice. Either keep the
  post-unarise count (current, note-conformant) or move P5 and the
  emitted claim to the Core-arity count under a note revision.
